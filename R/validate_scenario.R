## Pre-flight validation of a generated LANDIS-II scenario directory.
##
## LANDIS-II fails on bad inputs in the worst possible way: the run dies a few seconds into extension
## initialisation, the R-side runner reports only a non-zero exit with EMPTY stderr, and the real
## message is buried in `Landis-log.txt` inside a scratch directory. Under a calibration warm pool
## that failure is multiplied by the pool size and can burn hours before anyone reads a log. Worse,
## one whole class of defect (a vertically mirrored map) produces no error at all -- the run completes
## and the answer is wrong.
##
## This validates the scenario DIRECTORY rather than the R6 extension objects, because the two
## scenario-assembly entry points do not share a code path: [scenario()] builds from a list of
## [LandisExtension] objects, while [write_landis_scenario_file()] takes already-written paths and is
## what the Dynamic Fire calibration uses (it bulk-copies a template directory and swaps files, so no
## extension object ever describes the copied-in initial-communities map -- which is exactly the file
## the mirroring defect landed in).

#' Read a directive's value from a LANDIS-II configuration file
#'
#' LANDIS-II config files are `Directive  value` lines with `>>` starting a
#' comment that runs to end of line, and values quoted only when they contain
#' whitespace. This returns the first value found for `directive`, unquoted.
#'
#' @param file Character path to the configuration file.
#' @param directive Character. The directive name to look up.
#' @param default Value to return when the file is missing or the directive is
#'   absent. Defaults to `NA_character_`.
#' @param unquote Logical. Remove the double quotes around the value, as
#'   LANDIS-II does for text values. `FALSE` keeps them, as LANDIS-II does for
#'   yes/no values.
#'
#' @return A length-1 character value, or `default`.
#'
#' @keywords internal
landis_directive <- function(file, directive, default = NA_character_, unquote = TRUE) {
  if (!fs::file_exists(file)) {
    return(default)
  }
  hit <- grep(
    paste0("^[[:space:]]*", directive, "[[:space:]]"),
    readLines(file, warn = FALSE),
    value = TRUE
  )
  if (length(hit) == 0L) {
    return(default)
  }
  value <- trimws(sub(
    ">>.*$",
    "",
    sub(paste0("^[[:space:]]*", directive, "[[:space:]]+"), "", hit[[1L]])
  ))
  if (unquote) .unquote(value) else value
}

#' @keywords internal
.unquote <- function(x) {
  sub('^"(.*)"$', "\\1", trimws(x))
}

## Extensions treated as maps. LANDIS-II reads rasters through GDAL and accepts whatever GDAL
## opens, so this is deliberately not just GeoTIFF: the upstream Core8 reference scenarios use
## ERDAS IMAGINE (`.img`) for ecoregion and ignition maps, and `.gis` appears in others.
##
## Getting this list wrong is not a cosmetic problem. When it held only "tif", every scenario whose
## ecoregion map was an `.img` had no map to find, `EcoregionsMap` resolved to nothing, and the
## resulting complaint failed the whole scenario -- which silently cut the integration harness from
## 9 scenarios to 2 while it went on reporting success. Prefer adding an extension here over
## rejecting a scenario this package simply did not recognise.
.LANDIS_RASTER_EXTENSIONS <- c(
  "asc",
  "bil",
  "bin",
  "bip",
  "bsq",
  "gis",
  "grd",
  "img",
  "tif",
  "tiff",
  "vrt"
)

#' @keywords internal
.landis_is_raster <- function(paths) {
  tolower(tools::file_ext(paths)) %in% .LANDIS_RASTER_EXTENSIONS
}

## Map directives whose raster is a CODE map: 0 means inactive, non-zero means an active cell
## carrying a category (ecoregion, community, fire region). Only these can be compared against the
## ecoregion active mask -- see .landis_check_orientation().
.LANDIS_CODE_MAP_DIRECTIVES <- c(
  "EcoregionsMap",
  "InitialCommunitiesMap",
  "InitialFireEcoregionsMap",
  "InitialFireRegionsMap"
)

## Map directives whose raster is CONTINUOUS: 0 is a legitimate value on an active cell, so the
## non-zero mask is not a footprint and comparing it against the ecoregion mask says nothing.
## Measured on one production landscape, uphill slope azimuth agrees with the ecoregion mask on
## 0.5929 of cells as-is and 0.5929 flipped -- no discrimination whatsoever. These are checked for
## existence, pixel type and dimensions, but deliberately not for orientation.
.LANDIS_CONTINUOUS_MAP_DIRECTIVES <- c(
  "AccidentalIgnitionsMap",
  "AccidentalSuppressionMap",
  "ClayMap",
  "GroundSlopeFile",
  "GroundSlopeMap",
  "InputMap",
  "LightningIgnitionsMap",
  "LightningSuppressionMap",
  "LitterMap",
  "RxIgnitionsMap",
  "RxSuppressionMap",
  "RxZonesMap",
  "UphillSlopeAzimuthMap",
  "WoodyDebrisMap",
  "ZoneMap"
)

## Directives naming files LANDIS-II WRITES. These must not be checked for existence: at validation
## time the run has not happened yet. `output_manifest.txt` covers the fixed-name outputs; this
## covers the templated ones and anything not in the manifest.
.LANDIS_OUTPUT_DIRECTIVES <- c(
  "BiomassMaps",
  "BDPMapNames",
  "CalibrateMode",
  "EventLog",
  "LogFile",
  "MapFileNames",
  "MapNames",
  "NRDMapNames",
  "OutputMapName",
  "OutputsOfRoadLog",
  "OutputsOfRoadNetworkMaps",
  "PctConiferFileName",
  "PctDeadFirFileName",
  "PrescriptionMaps",
  "SiteLog",
  "SRDMapNames",
  "SummaryLog",
  "SummaryLogFile"
)

## Directives whose value LANDIS-II reads but never uses as a file name, so neither an input to look
## for nor an output name to check. NECN writes its maps to fixed paths every succession timestep,
## and these only add a metadata entry (Extension-NECN-Succession@2b3aa3e, src/PlugIn.cs:224,
## src/Outputs.cs:591-720, src/metadata/MetadataHandler.cs:123-200).
.LANDIS_UNUSED_NAME_DIRECTIVES <- c(
  "ANPPMapName",
  "ANEEMapName",
  "SoilCarbonMapName",
  "SoilNitrogenMapName",
  "TotalCMapName"
)

#' Validate a generated LANDIS-II scenario directory before running it
#'
#' Checks a fully assembled scenario directory for the input defects that
#' LANDIS-II either reports unhelpfully or does not report at all. It is a pure-R
#' guard: no Docker, no simulation. Run it once per scenario, not once per
#' replicate -- replicates copy an already-validated directory.
#'
#' Checks performed:
#'
#' \itemize{
#'   \item **Existence and non-emptiness** of every input file referenced by
#'     `scenario.txt` and by each extension configuration it names. Files
#'     LANDIS-II will *write* are excluded, via `output_manifest.txt` and an
#'     internal list of output-naming directives.
#'   \item **Pixel type** of every map: LANDIS-II opens rasters through
#'     `Landis.RasterIO.Gdal.GdalInputRaster.NewInputBand`, which accepts only
#'     GDAL `Byte`, `Int16`, `Int32`, `Float32` and `Float64`. See
#'     [landis_datatype()].
#'   \item **Dimensions**: every map must match the ecoregions map.
#'   \item **Orientation**: a map stored in the wrong row order relative to the
#'     ecoregions map is detected by comparing per-cell mask agreement against
#'     the agreement its vertically flipped self would achieve. See below.
#'   \item **Ecoregions file**, as LANDIS-II reads it: four columns per row, an
#'     unquoted `Active` value of yes, y, no, n or - (in any case), unquoted map
#'     codes that are whole numbers from 0 to 65535, no map code or name used
#'     twice, no blank name, no quote without an end quote, and a row for every
#'     value on the ecoregions map, inactive cells included.
#'   \item **Initial-communities integrity**: every map code present in the
#'     raster resolves to rows in the initial-communities CSV, allowing the one
#'     deliberately row-less empty-community code that
#'     [dedup_community_snapshot()] creates; and the CSV is small enough that the
#'     LANDIS-II parser will not exhaust the container's memory reading it.
#'   \item **Output map names**: LANDIS-II creates output maps only with the
#'     file extensions `.bin`, `.bmp`, `.gis`, `.img`, `.ingr`, `.tif` and
#'     `.vrt`, in lower case, so a map template ending in `.tiff` or `.TIF`
#'     would stop the run at its first output step.
#'   \item **Succession tables**: for Biomass, NECN and DGS Succession, the
#'     species, ecoregion, fire-reduction and harvest-reduction tables against
#'     the core species and ecoregions files and the scenario's fire and harvest
#'     extensions. For NECN and DGS, also the columns and values of the species
#'     file (and NECN's drought-mortality file), and the soil (and NECN's
#'     climate) map values on active cells. For DGS, also that the scenario
#'     includes Output Biomass Reclass, and that the SHAW/GIPL config names its
#'     five input files and they exist. Some findings are warnings rather than
#'     problems, as LANDIS-II runs on: a Biomass Succession or DGS harvest
#'     prescription with no reduction row, and a NECN or DGS file column that
#'     the extension does not read.
#'   \item **Harvest**: for Biomass Harvest, the species in its tables against
#'     the core species file; a `FireHazard` ranking without Dynamic Fuels;
#'     implementation years against `Duration`, and repeated implementations;
#'     stands that span two management areas; and percentage thinning that a
#'     Land Use Plus `InsectDefoliation` change would turn into whole-cohort
#'     removal. For Magic Harvest, that the scenario has a Biomass Harvest and
#'     that the file it re-reads is one. Prescriptions that would never harvest
#'     are warnings. For Land Use Plus, the species it names, and a land-use
#'     map for every year it runs: there, readable, the size of the ecoregions
#'     map, and holding only its map codes on active cells. For Forest Roads,
#'     an exit road in the initial road network, and elevation cost tables
#'     that cover the slopes and fine elevations of buildable cells; no Biomass
#'     Harvest, and road codes in neither road table, are warnings.
#'   \item **Wind and hurricanes**: for Original Wind and Linear Wind, the
#'     ecoregions their tables name, each once, and for Original Wind a row for
#'     every active ecoregion on the ecoregions map. For Hurricane, the species
#'     in its vulnerability table (a species with no row is a warning), exposure
#'     maps holding 0-9 on active cells, and the two columns of its
#'     wind-reduction table.
#'   \item **Yes/no settings**: Biomass Succession `SpinupCohorts`, Dynamic Fire
#'     `BuildUpIndex`, Hurricane `InputUnitsEnglish`, and Forest Roads
#'     `LoopingBehavior`, `SimulationOfRoadAging` and `SimulationOfWoodFlux`
#'     must be an unquoted yes, y, no, n or - (in any case), the only values
#'     LANDIS-II reads as yes or no.
#' }
#'
#' @section Detecting a mirrored map:
#'
#' A map written in the wrong row order is the most dangerous defect in this set,
#' because nothing rejects it: dimensions, values and totals are all correct, and
#' the run completes with the vegetation displaced relative to the ecoregion,
#' fire-region and topography maps. It cost a 25-generation Dynamic Fire
#' calibration.
#'
#' Orientation metadata cannot catch it. The mirrored map is written back by
#' `terra` and is north-up; only its *content* is reversed. So the check compares
#' content: for each code map, the fraction of cells whose active/inactive state
#' matches the ecoregions map, against the same fraction for the map's flipped
#' self. A correctly oriented map scores higher as-is; a mirrored one scores
#' higher flipped, and flipping swaps the pair exactly. No absolute threshold is
#' involved, which is what makes this robust: it is two measurements of the same
#' landscape rather than a tuned constant.
#'
#' Measured on two assembled production scenarios, as-is versus flipped:
#' initial communities 0.9720/0.7605 and 0.9798/0.4945; fire ecoregions
#' 1.0000/0.7799 and 1.0000/0.4940.
#'
#' Note this is deliberately NOT the stricter "every active cell carries a map
#' code". Measured on those same working scenarios, 10,897 and 95,063 active
#' ecoregion cells carry no initial-communities code -- they are cells with no
#' cohorts, which Biomass Succession handles -- so the strict form would reject
#' valid production input.
#'
#' Maps read through [read_landis_raster()], never `terra::rast()`, so the
#' comparison is made in the row order LANDIS-II itself will read.
#'
#' @param path Character. Path to the assembled scenario directory.
#' @param scenario_file Character. Name of the master scenario file within
#'   `path`. Defaults to `"scenario.txt"`.
#' @param error Logical. When `TRUE` (default), stop with every problem found.
#'   When `FALSE`, return them instead -- use this to survey scenarios without
#'   failing, e.g. when introducing a new check.
#' @param max_ic_csv_mb Numeric. Size above which an initial-communities CSV is
#'   reported. The LANDIS-II parser builds one `ExpandoObject` per row and costs
#'   a large multiple of the file size, so a per-pixel (undeduplicated) snapshot
#'   aborts with `System.OutOfMemoryException` before the simulation starts.
#'
#' @return Invisibly, a character vector of problems -- empty when the scenario
#'   is clean. With `error = TRUE` a non-empty result is raised instead.
#'
#' @family LANDIS-II execution helpers
#' @seealso [scenario()], [write_landis_scenario_file()], [landis_datatype()],
#'   [read_landis_raster()], [dedup_community_snapshot()]
#'
#' @export
#'
#' @examples
#' \dontrun{
#' validate_landis_scenario("LANDIS-II/hrv_biomass_fire/Chine")
#'
#' ## survey without failing, when introducing a new check
#' validate_landis_scenario(scenario_dir, error = FALSE)
#' }
validate_landis_scenario <- function(
  path,
  scenario_file = "scenario.txt",
  error = TRUE,
  max_ic_csv_mb = 200
) {
  stopifnot(is.character(path), length(path) == 1L)
  problems <- character(0)
  add <- function(...) problems <<- c(problems, paste0(...))

  if (!fs::dir_exists(path)) {
    return(.landis_validation_result(paste0("scenario directory not found: ", path), error, path))
  }
  scen <- fs::path(path, scenario_file)
  if (!fs::file_exists(scen)) {
    return(.landis_validation_result(paste0("no ", scenario_file, " in ", path), error, path))
  }

  ## Config files named by scenario.txt: the extension init files, plus the species and ecoregions
  ## files the core itself reads.
  configs <- .landis_scenario_configs(path, scenario_file)
  refs <- .landis_referenced_inputs(path, c(scenario_file, configs))

  ## --- existence and non-emptiness ---------------------------------------------------------------
  for (i in seq_len(nrow(refs))) {
    f <- refs$abs[[i]]
    where <- paste0(refs$config[[i]], " [", refs$directive[[i]], "]")
    if (!fs::file_exists(f)) {
      ## Backstop for output directives not named in .LANDIS_OUTPUT_DIRECTIVES. In a freshly built
      ## scenario every INPUT has been staged, so its parent directory exists; a referenced path
      ## whose parent directory does not exist yet is somewhere LANDIS-II will create at run time
      ## (`output/disturbances/roads/roadNetwork.tif` and the like).
      ##
      ## Enumerating directive names alone proved too brittle: a single unlisted one
      ## (OutputsOfRoadNetworkMaps) failed an entire scenario and took it out of the integration
      ## harness. Missing a real absent input is the lesser error -- LANDIS-II reports that one
      ## clearly, which is more than it does for anything else this function checks.
      if (!fs::dir_exists(fs::path_dir(f))) {
        next
      }
      add(where, ": file not found: ", refs$value[[i]])
    } else if (fs::file_size(f) == 0) {
      add(where, ": file is empty: ", refs$value[[i]])
    }
  }

  maps <- refs[.landis_is_raster(refs$abs) & fs::file_exists(refs$abs), ]

  ## --- pixel type --------------------------------------------------------------------------------
  for (i in seq_len(nrow(maps))) {
    ## suppressWarnings: an unopenable file makes terra warn before it errors, and the error is
    ## what we report -- the warning just doubles it up in the log.
    dt <- suppressWarnings(tryCatch(
      terra::datatype(terra::rast(maps$abs[[i]])),
      error = function(e) NA_character_
    ))
    if (is.na(dt[[1L]])) {
      add(maps$config[[i]], " [", maps$directive[[i]], "]: cannot open map: ", maps$value[[i]])
    } else if (!dt[[1L]] %in% .LANDIS_DATATYPES) {
      add(
        maps$config[[i]],
        " [",
        maps$directive[[i]],
        "]: pixel type ",
        dt[[1L]],
        " is not one LANDIS-II can read (",
        paste(.LANDIS_DATATYPES, collapse = ", "),
        "); see landis_datatype(): ",
        maps$value[[i]]
      )
    }
  }

  ## Read each map's active mask once: several checks need them and the largest production landscape
  ## so far is 4.7M cells per map.
  masks <- stats::setNames(lapply(maps$abs, .landis_cell_mask), maps$abs)

  ## --- dimensions and orientation, against the ecoregions map ------------------------------------
  eco <- maps[maps$directive == "EcoregionsMap", ]
  if (nrow(eco) == 0L) {
    ## NOT a problem: this is a gap in what this function can see, not evidence that the scenario is
    ## wrong, and treating it as a failure is what broke the integration harness. Say so and skip
    ## the checks that need a reference map; the existence and pixel-type checks above still ran.
    message(
      "validate_landis_scenario(): no readable ecoregions map in ",
      path,
      "; geometry and orientation checks skipped."
    )
  } else {
    problems <- c(problems, .landis_check_geometry(maps, eco$abs[[1L]], masks))
  }

  ## --- the ecoregions file -----------------------------------------------------------------------
  problems <- c(
    problems,
    .landis_check_ecoregions(refs, scenario_file, if (nrow(eco) > 0L) eco$abs[[1L]])
  )

  ## --- initial communities -----------------------------------------------------------------------
  ## The ecoregion mask scopes the map-code check to cells LANDIS-II will actually initialise.
  .eco_mask <- if (nrow(eco) > 0L) masks[[eco$abs[[1L]]]] else NULL
  problems <- c(
    problems,
    .landis_check_initial_communities(
      path,
      refs,
      max_ic_csv_mb,
      .eco_mask,
      species_file = refs$abs[refs$config == scenario_file & refs$directive == "Species"][1],
      succession = .landis_succession(path, scenario_file)
    )
  )

  ## --- climate files -----------------------------------------------------------------------------
  problems <- c(problems, .landis_check_climate(path, refs, scenario_file))

  ## --- output map names --------------------------------------------------------------------------
  problems <- c(problems, .landis_check_output_maps(path, configs))

  ## --- per-extension contracts -------------------------------------------------------------------
  problems <- c(problems, .landis_check_extensions(path, configs, refs, masks, scenario_file))

  .landis_validation_result(problems, error, path)
}

#' @keywords internal
.landis_validation_result <- function(problems, error, path) {
  if (length(problems) > 0L && isTRUE(error)) {
    stop(
      "LANDIS-II scenario failed pre-flight validation: ",
      path,
      "\n",
      paste0("  - ", problems, collapse = "\n"),
      call. = FALSE
    )
  }
  invisible(problems)
}

## The extension configuration files (and core input files) named by scenario.txt. The extension
## tables are `   "Extension Name"        file.txt` rows, so pick the token ending in .txt after the
## quoted name rather than parsing the table structure.
#' @keywords internal
.landis_scenario_configs <- function(path, scenario_file) {
  lines <- .landis_config_lines(fs::path(path, scenario_file))
  ## an init file path is quoted when it contains whitespace (see .quotePath())
  ext <- regmatches(
    lines,
    regexpr('"[^"]+"[[:space:]]+("[^"]+\\.txt"|[^[:space:]"]+\\.txt)', lines)
  )
  ext <- .unquote(sub('^"[^"]+"[[:space:]]+', "", ext))
  unique(ext[nzchar(ext)])
}

## Strip `>>` comments and blank lines from a config file. Bytes that are not UTF-8 (a Latin-1
## name or description) are kept as `<xx>` text, as sub() stops on them and LANDIS-II reads past.
#' @keywords internal
.landis_config_lines <- function(file) {
  if (!fs::file_exists(file)) {
    return(character(0))
  }
  lines <- iconv(readLines(file, warn = FALSE), "UTF-8", "UTF-8", sub = "byte")
  lines <- sub(">>.*$", "", lines)
  lines[nzchar(trimws(lines))]
}

## Every INPUT file referenced from the given config files, as a data.frame of
## config / directive / value / abs. Grammar-agnostic on purpose: it scans for path-shaped tokens
## rather than knowing each of the 31 extensions' parameter names, so it covers extensions this
## package has no opinion about, and hand-assembled scenario directories.
#' @keywords internal
.landis_referenced_inputs <- function(path, configs) {
  manifest <- fs::path(path, "output_manifest.txt")
  produced <- if (fs::file_exists(manifest)) {
    fs::path_tidy(readLines(manifest, warn = FALSE))
  } else {
    character(0)
  }

  out <- list()
  for (cfg in unique(configs)) {
    for (line in .landis_config_lines(fs::path(path, cfg))) {
      tokens <- strsplit(trimws(line), "[[:space:]]+")[[1L]]
      if (length(tokens) < 2L) {
        next
      }
      directive <- .unquote(tokens[[1L]])
      if (directive %in% c(.LANDIS_OUTPUT_DIRECTIVES, .LANDIS_UNUSED_NAME_DIRECTIVES)) {
        next
      }
      for (tok in .unquote(tokens[-1L])) {
        ## `{timestep}`-style templates name files LANDIS-II writes, not inputs. Maps in every
        ## format in .LANDIS_RASTER_EXTENSIONS count, not only GeoTIFF and IMAGINE.
        ext <- tolower(tools::file_ext(tok))
        if (!(ext %in% c("csv", "txt", .LANDIS_RASTER_EXTENSIONS)) || grepl("[{}]", tok)) {
          next
        }
        if (fs::path_tidy(tok) %in% produced) {
          next
        }
        out[[length(out) + 1L]] <- data.frame(
          config = cfg,
          directive = directive,
          value = tok,
          abs = as.character(fs::path(path, tok)),
          stringsAsFactors = FALSE
        )
      }
    }
  }
  if (length(out) == 0L) {
    return(data.frame(
      config = character(0),
      directive = character(0),
      value = character(0),
      abs = character(0),
      stringsAsFactors = FALSE
    ))
  }
  refs <- do.call(rbind, out)
  refs[!duplicated(refs$abs), , drop = FALSE]
}

## Dimension + orientation checks for every map against the ecoregions map.
#' @keywords internal
.landis_check_geometry <- function(maps, eco_path, masks) {
  problems <- character(0)
  ref <- masks[[eco_path]]
  if (is.null(ref)) {
    return(paste0("scenario.txt [EcoregionsMap]: cannot read ecoregions map: ", eco_path))
  }

  for (i in seq_len(nrow(maps))) {
    if (identical(as.character(maps$abs[[i]]), as.character(eco_path))) {
      next
    }
    m <- masks[[maps$abs[[i]]]]
    where <- paste0(maps$config[[i]], " [", maps$directive[[i]], "]")
    if (is.null(m)) {
      problems <- c(problems, paste0(where, ": cannot read map: ", maps$value[[i]]))
      next
    }
    if (m$nrow != ref$nrow || m$ncol != ref$ncol) {
      problems <- c(
        problems,
        sprintf(
          "%s: map is %dx%d but the ecoregions map is %dx%d: %s",
          where,
          m$nrow,
          m$ncol,
          ref$nrow,
          ref$ncol,
          maps$value[[i]]
        )
      )
      next
    }
    if (!maps$directive[[i]] %in% .LANDIS_CODE_MAP_DIRECTIVES) {
      next ## continuous or unclassified: the non-zero mask is not a footprint
    }
    asis <- mean(m$mask == ref$mask)
    flipped <- mean(.landis_flip_mask(m$mask, m$nrow, m$ncol) == ref$mask)
    if (flipped > asis) {
      problems <- c(
        problems,
        sprintf(
          paste0(
            "%s: map appears VERTICALLY MIRRORED relative to the ecoregions map ",
            "(active-cell agreement %.4f as stored, %.4f flipped): %s. ",
            "A map derived from LANDIS-II output must be read with read_landis_raster(), ",
            "not terra::rast()."
          ),
          where,
          asis,
          flipped,
          maps$value[[i]]
        )
      )
    }
  }
  problems
}

## The active/inactive mask in the row order LANDIS-II will read the file, plus its dimensions.
## read_landis_raster() returns STORED row order for both north-up and geotransform-less files, which
## is exactly what LANDIS-II sees.
#' @keywords internal
.landis_cell_mask <- function(file) {
  r <- tryCatch(read_landis_raster(file), error = function(e) NULL)
  if (is.null(r)) {
    return(NULL)
  }
  v <- terra::values(r, mat = FALSE)
  v[is.na(v)] <- 0
  list(mask = v != 0, nrow = terra::nrow(r), ncol = terra::ncol(r))
}

#' @keywords internal
.landis_flip_mask <- function(mask, nr, nc) {
  m <- matrix(mask, nrow = nr, ncol = nc, byrow = TRUE)
  as.vector(t(m[nr:1L, , drop = FALSE]))
}

## Initial-communities map/CSV integrity.
#' @keywords internal
.landis_check_initial_communities <- function(
  path,
  refs,
  max_ic_csv_mb,
  eco_mask = NULL,
  species_file = NA,
  succession = NULL
) {
  problems <- character(0)
  tif <- refs[refs$directive == "InitialCommunitiesMap", ]
  csv <- refs[refs$directive %in% c("InitialCommunities", "InitialCommunitiesCSV"), ]
  if (nrow(tif) == 0L || nrow(csv) == 0L) {
    return(problems)
  }
  tif <- tif$abs[[1L]]
  csv <- csv$abs[[1L]]
  if (!fs::file_exists(tif) || !fs::file_exists(csv)) {
    return(problems) ## already reported as missing
  }

  size_mb <- as.numeric(fs::file_size(csv)) / 1048576
  if (size_mb > max_ic_csv_mb) {
    problems <- c(
      problems,
      sprintf(
        paste0(
          "initial-communities CSV is %.0f MB (limit %.0f MB): %s. The LANDIS-II parser builds one ",
          "ExpandoObject per row and costs a large multiple of the file size, so a per-pixel ",
          "snapshot aborts with System.OutOfMemoryException before the simulation starts. ",
          "Collapse duplicate communities with dedup_community_snapshot()."
        ),
        size_mb,
        max_ic_csv_mb,
        basename(csv)
      )
    )
  }

  d <- tryCatch(data.table::fread(csv, fill = TRUE, showProgress = FALSE), error = function(e) NULL)
  if (is.null(d) || !("MapCode" %in% names(d))) {
    return(c(problems, paste0("initial-communities CSV has no MapCode column: ", basename(csv))))
  }
  ## LANDIS-II reads the first line as the header and every later line as a row, a blank one
  ## included, and converts each map code to a whole number: an empty or text code stops the run
  ## and a fraction is rounded (Library-Initial-Community@5dc6dd2, CSVParser.cs:74-76, 170-182;
  ## DatasetParser.cs:100-103). As with whole-number columns elsewhere, a fraction is refused.
  ## fread keeps a blank line inside the file as a row with no values and drops blank lines before
  ## the header, but keeps only some of those at the end: they are counted from the file, and any
  ## empty last rows set aside.
  edge <- .landis_csv_edge_blank_lines(csv)
  empty <- function(i) all(vapply(d[i], \(v) is.na(v) || !nzchar(trimws(v)), logical(1)))
  n <- nrow(d)
  while (n > 0L && n > nrow(d) - edge[["trail"]] && empty(n)) {
    n <- n - 1L
  }
  x <- d[["MapCode"]][seq_len(n)]
  bad <- which(if (is.character(x)) !grepl("^-?[0-9]+$", trimws(x)) else is.na(x) | x != round(x))
  p <- .landisProblems()
  p$add(
    rep(TRUE, length(bad) + edge[["lead"]] + edge[["trail"]]),
    paste0(
      "initial-communities CSV ",
      basename(csv),
      ": blank lines or rows with no whole-number map code, which LANDIS-II stops on or rounds"
    ),
    c(
      seq_len(edge[["lead"]]),
      edge[["lead"]] + 1L + bad,
      edge[["lead"]] + 1L + n + seq_len(edge[["trail"]])
    )
  )
  problems <- c(problems, p$messages())
  keep <- setdiff(seq_len(n), bad)
  if (length(keep) < nrow(d)) {
    d <- d[keep]
  }
  r <- tryCatch(read_landis_raster(tif), error = function(e) NULL)
  if (is.null(r)) {
    return(problems) ## already reported as unreadable
  }
  ## A map code is only REACHABLE where the ecoregion map says the cell is active: LANDIS-II never
  ## resolves a community for an inactive cell. Scoping the test to active cells is what lets a
  ## landscape carry several deliberate non-vegetated land-cover codes without their being read as
  ## missing communities -- land-cover data preparation can write herb / shrub / bryoid / exposed /
  ## water codes into the initial-communities map, and none of them has CSV rows because none of
  ## them is a community. Measured on an 890,400-cell BC landscape, 140,597 cells carry four such
  ## codes and not one is ecoregion-active; both scenarios staged from that map run to completion.
  ##
  ## Without the mask (no readable ecoregions map) this falls back to testing the whole raster,
  ## which is the conservative direction: it can over-report, never under-report.
  v <- terra::values(r, mat = FALSE)
  v[is.na(v)] <- 0
  if (!is.null(eco_mask) && length(eco_mask$mask) == length(v)) {
    v <- v[eco_mask$mask]
  }
  present <- unique(v[v > 0])
  unresolved <- setdiff(present, unique(d[["MapCode"]]))
  succ <- succession$name %||% NA_character_
  if (
    length(unresolved) > 0L && succ %in% c("DGS Succession", "ForC Succession", "PnET-Succession")
  ) {
    ## Biomass and NECN leave such a site empty; DGS returns from its site loop at the first one
    ## (PlugIn.cs:608-613), ForC and PnET throw (PlugIn.cs:493-495, :767-769)
    problems <- c(
      problems,
      sprintf(
        paste0(
          "%d initial-communities map code(s) have no rows in %s (e.g. %s). %s. Write one NA row ",
          "per empty map code, as prepInitialCommunities() and dedup_community_snapshot() do."
        ),
        length(unresolved),
        basename(csv),
        paste(utils::head(sort(unresolved), 5L), collapse = ", "),
        if (succ == "DGS Succession") {
          "DGS Succession stops initialising sites at the first such code, with no error"
        } else {
          paste0(succ, " aborts with \"Unknown map code for initial community\"")
        }
      )
    )
  } else if (length(unresolved) > 1L) {
    ## One unresolved code is tolerated for Biomass and NECN, which leave the site empty: older
    ## dedup_community_snapshot() output gave cells with no cohorts one shared code with no rows.
    problems <- c(
      problems,
      sprintf(
        paste0(
          "%d initial-communities map code(s) have no rows in %s (e.g. %s). LANDIS-II aborts on ",
          "load with \"Unknown map code\". At most one such code is allowed (the shared ",
          "empty-community code)."
        ),
        length(unresolved),
        basename(csv),
        paste(utils::head(sort(unresolved), 5L), collapse = ", ")
      )
    )
  }

  ## Map codes are packed into 16 bits by ForC (InitialBiomass.cs:89-92), PnET (PlugIn.cs:773) and
  ## Biomass Succession with spin-up (InitialBiomass.cs:168-171), so codes 65536 apart share
  ## cohorts.
  packs16 <- succ %in%
    c("ForC Succession", "PnET-Succession") ||
    (identical(succ, "Biomass Succession") && .landis_is_yes(succession$config, "SpinupCohorts"))
  if (packs16 && length(present) > 0L && max(present) > 65535) {
    problems <- c(
      problems,
      sprintf(
        "initial-communities map codes above 65535 (largest %s): %s keeps only their low 16 bits, so codes 65536 apart get the same cohorts.",
        format(max(present), scientific = FALSE),
        succ
      )
    )
  }

  ## Species names and ages against the core species file (Library-Initial-Community 5dc6dd2,
  ## DatasetParser.cs:120-129: an unknown name aborts the load; an age above Longevity is reset to
  ## Longevity minus the succession time step, with only a console warning).
  lon <- if (!is.na(species_file)) .landis_species_longevity(species_file) else numeric(0)
  if (length(lon) > 0L && all(c("SpeciesName", "CohortAge") %in% names(d))) {
    sp <- as.character(d[["SpeciesName"]])
    cohort <- !is.na(sp) & sp != "NA"
    unknown <- setdiff(unique(sp[cohort]), names(lon))
    if (length(unknown) > 0L) {
      problems <- c(
        problems,
        sprintf(
          "initial-communities species not in %s: %s",
          basename(species_file),
          paste(utils::head(sort(unknown), 10L), collapse = ", ")
        )
      )
    }
    age <- d[["CohortAge"]]
    old <- cohort & sp %in% names(lon) & age > lon[sp]
    if (any(old, na.rm = TRUE)) {
      old <- which(old)
      problems <- c(
        problems,
        sprintf(
          paste0(
            "%d initial-communities cohort(s) older than the species' Longevity: %s. LANDIS-II resets ",
            "such an age to Longevity minus the succession time step, with only a console warning."
          ),
          length(old),
          paste(
            utils::head(sprintf("%s %s > %s", sp[old], age[old], lon[sp[old]]), 5L),
            collapse = ", "
          )
        )
      )
    }
  }
  problems
}

## The scenario's succession extension: its name and the absolute path of its configuration file,
## or NULL when no listed extension is one landisutils knows to be a succession extension.
#' @keywords internal
.landis_succession <- function(path, scenario_file) {
  lines <- .landis_config_lines(fs::path(path, scenario_file))
  m <- regmatches(
    lines,
    regexec('^[[:space:]]*"([^"]+)"[[:space:]]+"?([^"]*[^"[:space:]])"?[[:space:]]*$', lines)
  )
  m <- Filter(function(x) length(x) == 3L, m)
  succ <- names(.landisExtensionTypes)[.landisExtensionTypes == "succession"]
  hit <- Filter(function(x) x[[2L]] %in% succ, m)
  if (length(hit) == 0L) {
    return(NULL)
  }
  list(name = hit[[1L]][[2L]], config = fs::path(path, hit[[1L]][[3L]]))
}

## Climate files against the ecoregions and the climate config (Library-Climate 39a520c,
## src/ClimateDataParser.cs): the header fits the time series (:54-59); every column after the keys
## names an active ecoregion (:61-67; the v5 build also fails on an inactive one), and every active
## ecoregion has a column, or the run fails with an index error naming none (:113-118,
## AnnualClimate.cs:95); specific humidity without relative humidity needs AtmosphericPressure, or
## relative humidity is computed from a pressure of 0 (:326-340, InputParameters.cs:29).
#' @keywords internal
.landis_check_climate <- function(path, refs, scenario_file) {
  problems <- character(0)
  cfg <- refs$abs[refs$directive == "ClimateConfigFile"]
  eco_file <- refs$abs[refs$config == scenario_file & refs$directive == "Ecoregions"]
  if (length(cfg) == 0L || length(eco_file) == 0L) {
    return(problems)
  }
  cfg <- cfg[[1L]]
  eco_file <- eco_file[[1L]]
  if (!fs::file_exists(cfg) || !fs::file_exists(eco_file)) {
    return(problems) ## already reported as missing
  }
  eco <- .landis_active_ecoregions(eco_file)
  atm <- landis_directive(cfg, "AtmosphericPressure")

  for (pair in list(
    c("ClimateTimeSeries", "ClimateFile"),
    c("SpinUpClimateTimeSeries", "SpinUpClimateFile")
  )) {
    series <- landis_directive(cfg, pair[[1L]])
    file <- landis_directive(cfg, pair[[2L]])
    f <- fs::path(path, file)
    if (is.na(series) || is.na(file) || !fs::file_exists(f) || fs::file_size(f) == 0) {
      next
    }
    header <- gsub("[[:space:]]", "", strsplit(readLines(f, n = 1L, warn = FALSE), ",")[[1L]])
    keys <- if (startsWith(tolower(series), "daily")) {
      c("Year", "Month", "Day", "Variable")
    } else {
      c("Year", "Month", "Variable")
    }
    if (!identical(tolower(header[seq_along(keys)]), tolower(keys))) {
      problems <- c(
        problems,
        sprintf(
          "%s: %s needs columns %s first, not %s",
          basename(f),
          series,
          paste(keys, collapse = ","),
          paste(utils::head(header, length(keys)), collapse = ",")
        )
      )
      next
    }
    cols <- header[-seq_along(keys)]
    miss <- setdiff(eco, cols)
    if (length(miss) > 0L) {
      problems <- c(
        problems,
        sprintf(
          "%s has no column for active ecoregion(s): %s",
          basename(f),
          paste(miss, collapse = ", ")
        )
      )
    }
    extra <- setdiff(cols, eco)
    if (length(extra) > 0L) {
      problems <- c(
        problems,
        sprintf(
          "%s columns that are not active ecoregions: %s",
          basename(f),
          paste(extra, collapse = ", ")
        )
      )
    }
    vars <- data.table::fread(f, select = length(keys), showProgress = FALSE)[[1L]]
    vars <- tolower(gsub("_", "", unique(vars)))
    has_rh <- "rh" %in% vars || all(c("minrh", "maxrh") %in% vars)
    if (any(vars %in% c("sh", "specifichumidity")) && !has_rh && is.na(atm)) {
      problems <- c(
        problems,
        sprintf(
          paste0(
            "%s gives specific humidity but no relative humidity, and %s sets no ",
            "AtmosphericPressure: the Climate Library then computes relative humidity from a ",
            "pressure of 0. Set AtmosphericPressure in prepClimateConfig()."
          ),
          basename(f),
          basename(cfg)
        )
      )
    }
  }
  unique(problems)
}

## Names of the active ecoregions in a core `LandisData "Ecoregions"` file: rows are Active,
## MapCode, Name, Description, with names possibly quoted.
#' @keywords internal
.landis_active_ecoregions <- function(file) {
  eco <- .landis_ecoregion_table(file)
  names(eco)[eco]
}

## Every ecoregion in a core `LandisData "Ecoregions"` file, as a logical vector named by ecoregion
## and TRUE where the ecoregion is active: where Active reads y or yes, in any case, as
## Library-Utilities' Bool.ParseYesNo reads it. The tokens are unquoted, so a quoted "yes", which
## LANDIS-II stops on, counts as active here; .landis_check_ecoregions() reports it.
.landis_ecoregion_table <- function(file) {
  tok <- .landis_ecoregion_rows(file)
  stats::setNames(
    vapply(tok, function(x) isTRUE(.landis_yes_no(x[[1L]])), logical(1)),
    vapply(tok, `[[`, "", 3L)
  )
}

## Map codes of the active ecoregions in a core `LandisData "Ecoregions"` file.
.landis_active_codes <- function(file) {
  tok <- .landis_ecoregion_rows(file)
  active <- vapply(tok, function(x) isTRUE(.landis_yes_no(x[[1L]])), logical(1))
  .landis_map_code(vapply(tok, `[[`, "", 2L))[active]
}

## Token rows (Active, MapCode, Name, Description) of a core `LandisData "Ecoregions"` file.
.landis_ecoregion_rows <- function(file) {
  lines <- .landis_config_lines(file)
  lines <- lines[!grepl("^[[:space:]]*LandisData", lines)]
  ## an open quote makes scan() warn; .landis_check_ecoregions() reports it. A Name of NA is text.
  tok <- lapply(lines, function(l) {
    suppressWarnings(scan(text = l, what = "", quiet = TRUE, na.strings = character(0)))
  })
  Filter(function(x) length(x) >= 3L, tok)
}

## Map codes as LANDIS-II reads them into a ushort, with NumberStyles.Integer and AllowThousands
## (Library-Utilities src/input/InputValues.cs): a whole number from 0 to 65535, which may have a sign
## and thousands commas. NA for any other word.
.landis_map_code <- function(x) {
  num <- suppressWarnings(as.numeric(gsub(",", "", x, fixed = TRUE)))
  ok <- grepl("^[+-]?[0-9][0-9,]*$", x) & !is.na(num) & num >= 0 & num <= 65535
  ifelse(ok, num, NA_real_)
}

## A yes/no value as Library-Utilities' Bool.ParseYesNo reads it: TRUE for y or yes, FALSE for n, no
## or -, in any case. NA for anything else, `true` and a quoted "yes" included, which stops the run.
.landis_yes_no <- function(x) {
  x <- tolower(x)
  ifelse(x %in% c("y", "yes"), TRUE, ifelse(x %in% c("n", "no", "-"), FALSE, NA))
}

## The value of a yes/no `directive` in `file` as LANDIS-II reads it (Library-Utilities 1293ebe):
## one word with its quotes kept (ParseMethodWrapper.cs:37-44 reads it with TextReader.ReadWord), on
## a line cut at `<<` (LineReader). NA where the directive is absent.
.landis_yes_no_word <- function(file, directive) {
  trimws(sub("<<.*$", "", landis_directive(file, directive, unquote = FALSE)))
}

## TRUE where a yes/no `directive` in `file` is yes. An absent or invalid value is FALSE.
.landis_is_yes <- function(file, directive) {
  isTRUE(.landis_yes_no(.landis_yes_no_word(file, directive)))
}

## Adds to the .landisProblems() `p` each of `directives` in `file` whose value is blank or not a
## yes/no value. An absent directive is not checked here, nor a blank one where `blank` is FALSE
## because the caller reports it.
.landis_add_yes_no <- function(p, file, directives, ext, blank = TRUE) {
  v <- vapply(directives, function(d) .landis_yes_no_word(file, d), "", USE.NAMES = FALSE)
  if (blank) {
    p$add(!is.na(v) & !nzchar(v), paste0("no value given, which ", ext, " stops on"), directives)
  }
  p$add(
    !is.na(v) & nzchar(v) & is.na(.landis_yes_no(v)),
    paste0("must be yes, y, no, n or - (", ext, " stops on anything else)"),
    directives,
    v
  )
}

## The core `LandisData "Ecoregions"` file as LANDIS-II reads it (Library-Core branch v8, 6da4194,
## src/Implementation/ecoregions/):
## - DatasetParser.cs:49-77: four columns, Active, MapCode, Name and Description, after the core
##   cuts each line at its first `<<`, then skips a line left blank or starting with `>>`
##   (Library-Utilities LineReader.cs:157-170). Only this check reads lines that way:
##   .landis_config_lines() keeps `<<` and cuts at `>>` anywhere on a line;
## - Active and MapCode are read as words, quotes included (Library-Utilities
##   src/input/ParseMethodWrapper.cs, TextReader.cs ReadWord); Name and Description as strings, which
##   may be quoted and then need an end quote (src/String.cs);
## - Active is a yes/no value, which Library-Utilities' Bool.ParseYesNo reads as y, yes, n, no or -,
##   in any case;
## - MapCode is a ushort (.landis_map_code()), and each MapCode and Name is used once
##   (DatasetParser.cs:54-67);
## - EditableParameters.cs:26-29: Name is not blank;
## - InputGrid.cs:49-57: every value on the ecoregions map, on active and inactive cells alike, has a
##   row. The value is cast to a ushort, which wraps it modulo 65536. `eco_map` is NULL when there is
##   no readable map.
## .ecoregionsTable() checks the same when it writes the file.
.landis_check_ecoregions <- function(refs, scenario_file, eco_map = NULL) {
  i <- which(refs$config == scenario_file & refs$directive == "Ecoregions")
  if (length(i) == 0L) {
    return(character(0))
  }
  file <- refs$abs[[i[[1L]]]]
  if (!fs::file_exists(file) || fs::file_size(file) == 0) {
    return(character(0))
  }
  ## bytes that are not UTF-8 (a Latin-1 Description) would stop sub(); LANDIS-II reads past them
  lines <- iconv(readLines(file, warn = FALSE), "UTF-8", "UTF-8", sub = "byte")
  lines <- sub("<<.*$", "", lines)
  lines <- lines[!grepl("^[[:space:]]*(>>|LandisData|$)", lines)]
  ## scan() reads quotes as the core's String.Read does, and a Name of NA as text. A quote with no
  ## end quote leaves the line's end in the last word; scan() also warns, but in the session's
  ## language.
  tok <- lapply(lines, function(l) {
    suppressWarnings(scan(text = l, what = "", quiet = TRUE, na.strings = character(0)))
  })
  open <- vapply(tok, function(x) any(grepl("\n", x, fixed = TRUE)), logical(1))
  words <- strsplit(trimws(lines), "[[:space:]]+")
  word <- function(x, k) vapply(x, function(y) if (length(y) >= k) y[[k]] else NA_character_, "")
  active <- word(words, 1L)
  code <- word(words, 2L)
  name <- word(tok, 3L)
  row <- gsub("[[:space:]]+", " ", trimws(lines))
  fmt <- function(x) vapply(x, format, "", trim = TRUE, scientific = FALSE)
  id <- ifelse(is.na(name), row, name)
  num <- .landis_map_code(code)
  ok_code <- !is.na(num)
  dup_code <- ok_code & duplicated(num)

  p <- .landisProblems()
  p$add(
    lengths(tok) < 4L,
    "rows with fewer than 4 columns (Active, MapCode, Name, Description)",
    row
  )
  p$add(
    lengths(tok) > 4L,
    "words after the Description column (quote a Description that has spaces)",
    row
  )
  p$add(open, "quoted values with no end quote", row)
  p$add(
    !is.na(active) & is.na(.landis_yes_no(active)),
    "Active must be yes, y, no, n or -",
    id,
    active
  )
  p$add(!is.na(code) & !ok_code, "MapCode must be a whole number from 0 to 65535", id, code)
  p$add(dup_code, "MapCode is duplicated", fmt(num))
  p$add(!is.na(name) & !nzchar(trimws(name)), "Name must not be blank", row)
  p$add(!is.na(name) & duplicated(name) & nzchar(trimws(name)), "Name is duplicated", name)
  v <- if (!is.null(eco_map)) .landis_raw_values(eco_map)
  if (!is.null(v)) {
    u <- unique(v[!is.na(v)])
    unknown <- sort(u[!u %% 65536 %in% num[ok_code]])
    read <- unknown %% 65536
    p$add(
      rep(TRUE, length(unknown)),
      paste0(
        "codes on the ecoregions map with no row ",
        "(LANDIS-II stops with \"Unknown map code for ecoregion\")"
      ),
      ifelse(read == unknown, fmt(unknown), paste0(fmt(unknown), " (read as ", fmt(read), ")"))
    )
  }
  paste0(refs$value[[i[[1L]]]], ": ", p$messages(), recycle0 = TRUE)
}

## Longevity by species from a core `LandisData "Species"` file: the first two tokens of each row.
#' @keywords internal
.landis_species_longevity <- function(file) {
  lines <- .landis_config_lines(file)
  lines <- lines[!grepl("^[[:space:]]*LandisData", lines)]
  tok <- strsplit(trimws(lines), "[[:space:]]+")
  tok <- Filter(function(x) length(x) >= 2L, tok)
  lon <- suppressWarnings(as.numeric(gsub(",", "", vapply(tok, `[[`, "", 2L))))
  stats::setNames(lon, vapply(tok, `[[`, "", 1L))[!is.na(lon)]
}

## --- per-extension contracts --------------------------------------------------------------------
##
## These read the WRITTEN configuration rather than the R6 objects that produced it, so they also
## cover the Dynamic Fire calibration: its DEoptim workers copy a template directory and PATCH
## dynamic-fire.txt with candidate parameters, so by the time a trial runs, no extension object
## describes the file that will actually be parsed.

#' @keywords internal
.landis_check_extensions <- function(path, configs, refs, masks, scenario_file = "scenario.txt") {
  ## the extension each config file belongs to, named by file
  exts <- vapply(configs, function(cfg) landis_directive(fs::path(path, cfg), "LandisData"), "")
  core <- function(directive) {
    f <- refs$abs[refs$config == scenario_file & refs$directive == directive]
    if (length(f) == 0L) NA_character_ else f[[1L]]
  }
  problems <- character(0)
  for (cfg in configs) {
    ext <- exts[[cfg]]
    if (is.na(ext)) {
      next
    }
    if (ext == "Dynamic Fire System") {
      problems <- c(
        problems,
        .landis_check_dynamic_fire(
          path,
          cfg,
          refs,
          masks,
          core("Species"),
          fs::path(path, scenario_file),
          exts
        )
      )
    } else if (ext == "Original Fire") {
      problems <- c(
        problems,
        .landis_check_original_fire(
          path,
          cfg,
          refs,
          masks,
          core("Species"),
          fs::path(path, scenario_file)
        )
      )
    } else if (ext == "Social Climate Fire") {
      problems <- c(
        problems,
        .landis_check_social_climate_fire(
          path,
          cfg,
          refs,
          masks,
          core("Species"),
          fs::path(path, scenario_file)
        )
      )
    } else if (ext == "Dynamic Fuel System") {
      problems <- c(problems, .landis_check_dynamic_fuels(path, cfg, exts))
    } else if (ext == "Biomass Harvest") {
      problems <- c(
        problems,
        .landis_check_biomass_harvest(
          path,
          cfg,
          refs,
          masks,
          core("Species"),
          fs::path(path, scenario_file),
          exts
        )
      )
    } else if (ext == "Magic Harvest") {
      problems <- c(problems, .landis_check_magic_harvest(path, cfg, exts))
    } else if (ext == "Land Use") {
      problems <- c(
        problems,
        .landis_check_land_use(
          path,
          cfg,
          refs,
          masks,
          core("Species"),
          fs::path(path, scenario_file)
        )
      )
    } else if (ext == "Original Wind") {
      problems <- c(
        problems,
        .landis_check_original_wind(path, cfg, refs, masks, core("Ecoregions"))
      )
    } else if (ext == "Linear Wind") {
      problems <- c(problems, .landis_check_linear_wind(path, cfg, core("Ecoregions")))
    } else if (ext == "Hurricane") {
      problems <- c(problems, .landis_check_hurricane(path, cfg, refs, masks, core("Species")))
    } else if (ext == "Forest Roads Simulation") {
      problems <- c(
        problems,
        .landis_check_forest_roads(path, cfg, refs, masks, fs::path(path, scenario_file), exts)
      )
    } else if (ext == "Biomass Succession") {
      problems <- c(
        problems,
        .landis_check_biomass_succession(path, cfg, exts, core("Species"), core("Ecoregions"))
      )
    } else if (ext == "NECN Succession") {
      problems <- c(
        problems,
        .landis_check_necn_succession(
          path,
          cfg,
          exts,
          core("Species"),
          core("Ecoregions"),
          core("EcoregionsMap")
        )
      )
    } else if (ext == "ForC Succession") {
      problems <- c(
        problems,
        .landis_check_forc_succession(path, cfg, core("Species"), core("Ecoregions"))
      )
    } else if (ext == "PnET-Succession") {
      problems <- c(
        problems,
        .landis_check_pnet_succession(
          path,
          cfg,
          fs::path(path, scenario_file),
          core("Species"),
          core("Ecoregions"),
          core("EcoregionsMap"),
          exts
        )
      )
    } else if (ext == "DGS Succession") {
      problems <- c(
        problems,
        .landis_check_dgs_succession(
          path,
          cfg,
          exts,
          core("Species"),
          core("Ecoregions"),
          core("EcoregionsMap")
        )
      )
    }
    if (ext %in% names(.LANDIS_SUCCESSION_FIRE_SEVERITY_MAX)) {
      problems <- c(problems, .landis_check_fire_severity_max(cfg, ext, exts))
    }
  }
  problems
}

#' @keywords internal
.landis_check_dynamic_fire <- function(
  path,
  cfg,
  refs,
  masks,
  species_file = NA_character_,
  scenario = NA_character_,
  exts = character(0)
) {
  problems <- .landis_check_fire_species(path, cfg, "Dynamic Fire System", species_file)
  file <- fs::path(path, cfg)
  ## InputParameterParser.cs:73; a blank value is reported below
  yn <- .landisProblems()
  .landis_add_yes_no(yn, file, "BuildUpIndex", "Dynamic Fire", blank = FALSE)
  problems <- c(problems, paste0(cfg, ": ", yn$messages(), recycle0 = TRUE))

  ## Season proportions. The Dynamic Fire parser reads ProportionFire as SINGLE-precision floats and
  ## rejects the table with "Season Probabilities don't add to 1.0" unless they sum to exactly 1.
  ## Arbitrary decimal proportions (e.g. observed counts / total) only sum to 1 in double arithmetic
  ## and fail the float check unpredictably, so insertSeasonTable() quantises to dyadic fractions --
  ## exactly representable in float, and order-independent when summed. This checks what actually
  ## landed in the file, which a calibration patch can change after the writer has run.
  season <- .landis_config_block(file, "SeasonTable")
  if (length(season) > 0L) {
    pf <- suppressWarnings(as.numeric(vapply(season, function(x) x[[3L]], character(1))))
    if (anyNA(pf)) {
      problems <- c(problems, paste0(cfg, " [SeasonTable]: ProportionFire is not numeric"))
    } else {
      scaled <- pf * 2^23 ## the float32 mantissa: a dyadic fraction at or below this is exact
      if (any(abs(scaled - round(scaled)) > 1e-6) || sum(pf) != 1) {
        problems <- c(
          problems,
          sprintf(
            paste0(
              "%s [SeasonTable]: ProportionFire values (%s) are not dyadic fractions summing to 1. ",
              "The parser checks the sum in single precision and aborts with \"Season Probabilities ",
              "don't add to 1.0\". Generate the table with insertSeasonTable(), which quantises to ",
              "k/128."
            ),
            cfg,
            paste(format(pf), collapse = ", ")
          )
        )
      }
    }
  }

  ## The fire-ecoregions map must cover every cell the core considers active. LANDIS-II reads raw
  ## cell values and rejects any fire-region code that is not in the fire-size table, so a
  ## core-active cell sitting outside the fire-region polygons aborts the run with "Unknown map
  ## code". align_fire_to_core() is what guarantees this; the check is that it was applied. Code 0
  ## is a fire region too where the FireSizesTable lists it (FireRegions.cs:36-52).
  fire_map <- refs[refs$directive == "InitialFireEcoregionsMap", ]
  em <- .landis_eco_mask(refs, masks)
  sizes <- .landis_dynamic_fire_sizes(file)
  gap_reported <- FALSE
  if (nrow(fire_map) > 0L && !is.null(em) && !(is.data.frame(sizes) && 0 %in% sizes$EcoCode)) {
    fm <- masks[[fire_map$abs[[1L]]]]
    if (!is.null(fm) && length(fm$mask) == length(em$mask)) {
      gaps <- sum(em$mask & !fm$mask)
      gap_reported <- gaps > 0L
      if (gaps > 0L) {
        problems <- c(
          problems,
          sprintf(
            paste0(
              "%s [InitialFireEcoregionsMap]: %s cell(s) are active in the ecoregions map but have ",
              "no fire region. LANDIS-II aborts with \"Unknown map code\". Align the fire map to the ",
              "core active mask."
            ),
            cfg,
            format(gaps, big.mark = ",")
          )
        )
      }
    }
  }

  problems <- c(
    problems,
    .landis_check_topography(path, cfg, em, .LANDIS_DYNAMIC_FIRE_TOPOGRAPHY, "Dynamic Fire")
  )
  ## the parser reads both with ReadVar (InputParameterParser.cs:73-75, 201-203), and the FireSizes
  ## rows lie between them
  for (d in c("BuildUpIndex", "InitialFireEcoregionsMap")) {
    v <- if (d == "BuildUpIndex") .landis_yes_no_word(file, d) else landis_directive(file, d)
    if (is.na(v) || !nzchar(v)) {
      return(c(problems, sprintf("%s [%s]: no value given, which Dynamic Fire stops on", cfg, d)))
    }
  }
  if (!is.data.frame(sizes)) {
    return(c(problems, paste0(cfg, " [FireSizesTable]: ", sizes, recycle0 = TRUE)))
  }
  ## the codes on ecoregion-active cells: each must be a fire region (FireRegions.cs:41-52), and
  ## only these regions have sites to ignite. The map is read from the config, since the reference
  ## list drops a path the ecoregions map already uses. A 0 there is the gap reported above.
  fire_file <- fs::path(path, landis_directive(file, "InitialFireEcoregionsMap"))
  codes <- .landis_fire_codes(fire_file, em)
  unlisted <- !codes %in% sizes$EcoCode & !(gap_reported & codes == 0)
  p <- .landisProblems()
  p$add(
    unlisted,
    "codes on active cells with no FireSizesTable row (LANDIS-II stops with \"Unknown map code\")",
    codes
  )
  problems <- c(
    problems,
    paste0(cfg, " [InitialFireEcoregionsMap]: ", p$messages(), recycle0 = TRUE)
  )

  problems <- c(problems, .landis_check_fire_weather(path, cfg, sizes, scenario))
  .landis_check_fire_fuels(path, cfg, sizes, exts)

  ## each dynamic fire map, read in its year (PlugIn.cs:178-189), must hold only listed codes too
  eco <- .landis_dynamic_files(file, "DynamicEcoregionTable", c("GroundSlopeFile", "SeasonTable"))
  reached <- .landis_dynamic_reached(
    eco,
    cfg,
    file,
    scenario,
    "DynamicEcoregionTable",
    "Dynamic Fire"
  )
  for (f in reached) {
    codes_f <- .landis_fire_codes(fs::path(path, f), em)
    p <- .landisProblems()
    p$add(
      !codes_f %in% sizes$EcoCode,
      "codes on active cells with no FireSizesTable row (LANDIS-II stops with \"Unknown map code\")",
      codes_f
    )
    problems <- c(
      problems,
      paste0(cfg, " [DynamicEcoregionTable]: ", f, ": ", p$messages(), recycle0 = TRUE)
    )
  }

  ## A fire's size is redrawn from the lognormal until it is Max or less (Event.cs:466-479), which
  ## takes 1 / plnorm(Max, Mu, Sigma) draws: with Max 0, forever. Below one draw in 1e9 (a minute or
  ## more per fire) the run is as good as hung, which reports nothing, so it stops.
  burns <- sizes$NumFires > 0 & (is.null(codes) | sizes$EcoCode %in% codes)
  hit <- stats::plnorm(sizes$Max, sizes$Mu, pmax(sizes$Sigma, 0))
  p <- .landisProblems()
  p$add(
    burns & hit < 1e-9,
    paste0(
      "fire regions where a size of Max or less is drawn less than once in 1e9 tries, so the run ",
      "hangs at their first fire"
    ),
    sizes$EcoName,
    paste("Max", sizes$Max)
  )
  problems <- c(problems, paste0(cfg, " [FireSizesTable]: ", p$messages(), recycle0 = TRUE))
  slow <- burns & hit >= 1e-9 & hit < 1e-6
  if (any(slow, na.rm = TRUE)) {
    warning(
      cfg,
      " [FireSizesTable]: fire regions where a size of Max or less is drawn less than once in a ",
      "million tries, so each fire there takes that many draws: ",
      paste0(sizes$EcoName, " (Max ", sizes$Max, ")")[which(slow)],
      call. = FALSE
    )
  }
  problems
}

## Original Fire's species CSV, and the codes on ecoregion-active cells of its initial fire-region
## map and of each dynamic map the run reaches. Each code, 0 included, must be the MapCode of a
## region row, the rows between Species_CSV_File and InitialFireRegionsMap (Extension-Base-Fire
## InputParameterParser.cs:55-140); FireRegions.cs:36-52 stops on any other with "mapCode = <code>".
## The maps are read from the config, since the reference list drops a path the ecoregions map
## already uses, as Core8's does.
#' @keywords internal
.landis_check_original_fire <- function(path, cfg, refs, masks, species_file, scenario) {
  problems <- .landis_check_fire_species(path, cfg, "Original Fire", species_file)
  file <- fs::path(path, cfg)
  ## the parser reads both with ReadVar (InputParameterParser.cs:55-56, 148-149)
  for (d in c("Species_CSV_File", "InitialFireRegionsMap")) {
    if (!nzchar(landis_directive(file, d, default = ""))) {
      return(c(problems, sprintf("%s [%s]: no value given, which Original Fire stops on", cfg, d)))
    }
  }
  rows <- .landis_config_section(file, "Species_CSV_File", "InitialFireRegionsMap")
  mapcodes <- suppressWarnings(as.numeric(vapply(rows, function(x) x[2L], "")))
  em <- .landis_eco_mask(refs, masks)
  check <- function(f, where, prefix = "") {
    codes <- .landis_fire_codes(fs::path(path, f), em)
    p <- .landisProblems()
    p$add(
      !codes %in% mapcodes,
      paste0(
        "codes on active cells that are no fire region's MapCode (Original Fire stops with ",
        "\"mapCode = <code>\")"
      ),
      codes
    )
    paste0(cfg, " [", where, "]: ", prefix, p$messages(), recycle0 = TRUE)
  }
  init <- landis_directive(file, "InitialFireRegionsMap")
  problems <- c(problems, check(init, "InitialFireRegionsMap"))
  dyn <- .landis_dynamic_files(file, "DynamicFireRegionTable", "FuelCurveTable")
  header <- "DynamicFireRegionTable"
  for (f in .landis_dynamic_reached(dyn, cfg, file, scenario, header, "Original Fire")) {
    problems <- c(problems, check(f, header, paste0(f, ": ")))
  }
  problems
}

## Social Climate Fire's species CSV, topography maps, ladder-fuel and dead-wood species, and
## suppression table, and the ignition and suppression maps (initial, and each dynamic one the run
## reaches) on ecoregion-active cells. A dynamic suppression map replaces only the accidental one
## (Extension-Social-Climate-Fire@a79e742, PlugIn.cs:157-191). Prescribed fires start only when
## NumberRxAnnualFires is above 0 (PlugIn.cs:313-321), so the Rx maps are checked only then.
#' @keywords internal
.landis_check_social_climate_fire <- function(path, cfg, refs, masks, species_file, scenario) {
  ext <- "Social Climate Fire"
  file <- fs::path(path, cfg)
  em <- .landis_eco_mask(refs, masks)
  problems <- c(
    .landis_check_fire_species(path, cfg, ext, species_file),
    .landis_check_topography(path, cfg, em, .LANDIS_SCF_TOPOGRAPHY, ext),
    .landis_check_scf_species(file, cfg, species_file)
  )
  supp <- .landis_check_scf_suppression(path, cfg)
  problems <- c(problems, supp$problems)

  ## each dynamic table runs to the keyword after it (InputParameterParser.cs:92, 135, 178, 229)
  until <- c(
    DynamicAccidentalIgnitionMaps = "LightningIgnitionsMap",
    DynamicLightningIgnitionMaps = "RxIgnitionsMap",
    DynamicRxIgnitionMaps = "AccidentalSuppressionMap",
    DynamicAccidentalSuppressionMaps = "GroundSlopeMap"
  )
  reached <- lapply(stats::setNames(nm = names(until)), function(h) {
    .landis_dynamic_reached(.landis_dynamic_files(file, h, until[[h]]), cfg, file, scenario, h, ext)
  })
  rx <- suppressWarnings(as.numeric(landis_directive(file, "NumberRxAnnualFires")))
  types <- c(Accidental = "accidental", Lightning = "lightning", Rx = "prescribed")
  if (!is.na(rx) && rx <= 0) {
    types <- types[-3L]
  }
  ## the initial map and the reached dynamic ones (none for a table that does not exist), named by
  ## the prefix of their messages
  maps <- function(directive, dyn) {
    f <- reached[[dyn]]
    stats::setNames(
      c(landis_directive(file, directive), f),
      paste0(
        cfg,
        " [",
        c(directive, rep(dyn, length(f))),
        "]: ",
        c("", paste0(f, ": ", recycle0 = TRUE))
      )
    )
  }
  for (type in names(types)) {
    ign <- maps(paste0(type, "IgnitionsMap"), paste0("Dynamic", type, "IgnitionMaps"))
    for (i in seq_along(ign)) {
      .landis_scf_weights(path, ign[[i]], em, names(ign)[[i]], types[[type]])
    }
    sup <- maps(paste0(type, "SuppressionMap"), paste0("Dynamic", type, "SuppressionMaps"))
    for (i in seq_along(sup)) {
      .landis_scf_suppression_codes(path, sup[[i]], em, supp$keys, type, names(sup)[[i]])
    }
  }
  problems
}

## Dynamic Fuels' tables against the core species and ecoregions files, and against the scenario's
## harvest prescriptions (Extension-Dynamic-Biomass-Fuels@3a45afa, InputParametersParser.cs and
## PlugIn.cs). `exts` names the scenario's extensions by config file.
#' @keywords internal
.landis_check_dynamic_fuels <- function(path, cfg, exts = character(0)) {
  file <- fs::path(path, cfg)
  scen <- fs::path(path, "scenario.txt")
  core <- function(directive, read) {
    f <- landis_directive(scen, directive)
    if (is.na(f) || !fs::file_exists(fs::path(path, f))) character(0) else read(fs::path(path, f))
  }
  species <- core("Species", .landis_species_codes)
  ecoregions <- core("Ecoregions", function(f) names(.landis_ecoregion_table(f)))
  kw <- vapply(strsplit(trimws(.landis_config_lines(file)), "[[:space:]]+"), `[[`, "", 1L)
  ## the rows of a table that the parser ends at `until`; without `until` in the file (`need`) the
  ## table's end is unknown, so it is not read
  table <- function(header, until, need = TRUE) {
    if (need && !any(kw %in% until)) {
      return(list())
    }
    .landis_config_section(file, header, until) %||% list()
  }
  ## a row with a `<<` comment is left out of the name checks
  commented <- function(rows) vapply(rows, function(x) any(startsWith(x, "<<")), logical(1))
  problems <- character(0)
  out <- function(table, what, bad) {
    bad <- unique(bad)
    if (length(bad) > 0L) {
      problems <<- c(
        problems,
        paste0(cfg, " [", table, "]: ", what, ": ", paste(bad, collapse = ", "))
      )
    }
  }
  not_species <- "not in the core species file (Dynamic Fuels stops with \"is not a species name\")"

  ## species coefficients, before HardwoodMaximum (:45-65)
  coef <- table("Timestep", "HardwoodMaximum")
  coef <- vapply(coef[!commented(coef)], `[[`, "", 1L)
  if (length(species) > 0L) {
    out("species fuel coefficients", not_species, setdiff(coef, species))
  }

  ## FuelTypes: `<index> <base type> <min> to <max> <species>...` (:87-159), a leading `-` on a
  ## species marking a negative multiplier; an index of 100 overruns `new double[100]` (PlugIn.cs:160)
  types <- table("FuelTypes", c("EcoregionTable", "DisturbanceConversionTable"), need = FALSE)
  type_species <- lapply(types, function(tok) {
    at <- match("to", tok)
    if (is.na(at) || length(tok) < at + 2L) {
      return(character(0))
    }
    sub("^-", "", tok[seq(at + 2L, length(tok))])
  })
  if (length(species) > 0L) {
    out("FuelTypes", not_species, setdiff(unlist(type_species[!commented(types)]), species))
  }
  index <- suppressWarnings(as.numeric(vapply(types, `[[`, "", 1L)))
  out(
    "FuelTypes",
    "fuel types above 99, which Dynamic Fuels stops on at its first time step (it holds 0 to 99)",
    sort(index[!is.na(index) & index > 99])
  )

  ## EcoregionTable: `<index> <ecoregion>...` (:163-206)
  eco <- table("EcoregionTable", "DisturbanceConversionTable")
  if (length(ecoregions) > 0L) {
    out(
      "EcoregionTable",
      "not in the core ecoregions file (Dynamic Fuels stops with \"is not an ecoregion name\")",
      setdiff(unlist(lapply(eco[!commented(eco)], `[`, -1L)), ecoregions)
    )
  }

  ## A token of a conversion row matches a site's harvest prescription by name, or a fire or wind
  ## severity by its last character (PlugIn.cs:368-422). One that does neither never converts a site,
  ## and nothing says so, so it warns.
  conv <- table("DisturbanceConversionTable", "MapFileNames")
  tokens <- unlist(lapply(conv[!commented(conv)], `[`, -(1:2)))
  rx <- unlist(lapply(names(exts)[exts %in% c("Biomass Harvest", "Base Harvest")], function(h) {
    .landis_prescriptions(fs::path(path, h))
  }))
  never <- unique(tokens[!grepl("^(Fire|Wind)Severity.*[1-9]$", tokens) & !tokens %in% rx])
  if (length(never) > 0L) {
    warning(
      cfg,
      " [DisturbanceConversionTable]: neither a fire or wind severity nor a prescription of a ",
      "harvest extension in the scenario, so they never convert a site: ",
      paste(never, collapse = ", "),
      call. = FALSE
    )
  }

  ## Every modelled species needs a row in the FuelTypes table. The table is keyed by species, and a
  ## species that appears in none of its rows is simply absent from the fuels model -- silently, with
  ## nothing in the logs. The same defect put red alder in a fir fuel group in a sibling project.
  missing <- setdiff(species, unique(unlist(type_species)))
  if (length(types) > 0L && length(missing) > 0L) {
    problems <- c(
      problems,
      sprintf(
        paste0(
          "%s [FuelTypes]: %d modelled species have no fuel type (%s). They are absent from the ",
          "fuels model, with nothing in the logs to say so."
        ),
        cfg,
        length(missing),
        paste(sort(missing), collapse = ", ")
      )
    )
  }
  problems
}

## Species codes from a core `LandisData "Species"` file: the first token of each data row.
#' @keywords internal
.landis_species_codes <- function(file) {
  lines <- .landis_config_lines(file)
  lines <- lines[!grepl("^[[:space:]]*LandisData", lines)]
  codes <- vapply(lines, function(l) strsplit(trimws(l), "[[:space:]]+")[[1L]][[1L]], character(1))
  unique(unname(codes))
}

## Rows of a named table block in a LANDIS-II config file, as token vectors.
##
## The blocks are `<Header>` followed by `>>` column captions, the rows, and a blank line. Comment
## and blank lines BEFORE the first row are captions; the first blank line AFTER a row ends the
## block. Returns a list of character vectors, empty when the header is absent.
#' @keywords internal
.landis_config_block <- function(file, header) {
  if (!fs::file_exists(file)) {
    return(list())
  }
  raw <- readLines(file, warn = FALSE)
  start <- which(trimws(raw) == header)
  if (length(start) == 0L || start[[1L]] >= length(raw)) {
    return(list())
  }
  rows <- list()
  for (j in seq(start[[1L]] + 1L, length(raw))) {
    line <- trimws(sub(">>.*$", "", raw[[j]]))
    if (!nzchar(line)) {
      if (length(rows) > 0L) {
        break
      }
      next
    }
    tok <- strsplit(line, "[[:space:]]+")[[1L]]
    rows[[length(rows) + 1L]] <- tok[nzchar(tok)]
  }
  rows
}

## Rows of a table that runs from a keyword line to the next keyword in `until`, as token vectors.
## The LANDIS-II parsers end a table at the next keyword they expect, not at a blank line. NULL when
## the keyword is absent, an empty list when the table has no rows.
.landis_config_section <- function(file, header, until = character(0)) {
  tok <- lapply(strsplit(trimws(.landis_config_lines(file)), "[[:space:]]+"), .unquote)
  first <- vapply(tok, `[[`, "", 1L)
  start <- match(header, first)
  if (is.na(start)) {
    return(NULL)
  }
  rest <- seq_along(tok)[-seq_len(start)]
  tok[rest[cumsum(first[rest] %in% until) == 0L]]
}

## A CSV named by a config file, every column as text, split as LANDIS-II's CSVParser splits it:
## names from the first line, a byte-order mark dropped, and one trailing comma on a line ending its
## last field (Library-Initial-Community@5dc6dd2, CSVParser.cs:18-35; NECN's copy is the same). Text
## that is not UTF-8 keeps its bytes as <xx>. NULL when it is not there to read (a missing or empty
## file is reported by the existence checks), or with a warning when R cannot read it. A file of
## only blank lines has no columns. `verbatim` keeps the spaces around names and values and reads
## "NA" as text, as the CSVParser does.
.landis_read_csv <- function(path, file, verbatim = FALSE) {
  if (is.na(file)) {
    return(NULL)
  }
  f <- fs::path(path, file)
  if (!fs::file_exists(f) || fs::file_size(f) == 0) {
    return(NULL)
  }
  tryCatch(
    {
      lines <- suppressWarnings(readLines(f, warn = FALSE))
      lines <- iconv(lines, "UTF-8", "UTF-8", sub = "byte")
      lines[1L] <- sub("^\ufeff", "", lines[1L])
      blank <- !nzchar(trimws(lines))
      lines <- lines[!blank]
      if (length(lines) == 0L) {
        return(data.frame())
      }
      n <- max(utils::count.fields(textConnection(lines), sep = ",", quote = "\""), na.rm = TRUE)
      df <- utils::read.csv(
        text = lines,
        header = FALSE,
        col.names = paste0("V", seq_len(n)),
        colClasses = "character",
        fill = TRUE,
        strip.white = !verbatim,
        na.strings = if (verbatim) character(0) else "NA"
      )
      hdr <- as.character(df[1L, ])
      df <- df[-1L, , drop = FALSE]
      ## the last field when every line ends in a comma, or only the data lines or only the header
      last <- c(hdr[[n]], df[[n]])
      if (n > 1L && all(is.na(last) | last == "")) {
        hdr <- hdr[-n]
        df <- df[-n]
      }
      names(df) <- ifelse(is.na(hdr), "", hdr)
      rownames(df) <- NULL
      attr(df, "blank_lines") <- which(blank)
      df
    },
    error = function(e) {
      warning(file, ": cannot read as CSV (", conditionMessage(e), "); not checked", call. = FALSE)
      NULL
    }
  )
}

## A column of a CSV read by .landis_read_csv(), by name. A .NET DataTable finds a column by its
## exact name, then ignoring case. NULL when there is no such column.
.landis_csv_column <- function(df, name) {
  i <- match(name, names(df))
  if (is.na(i)) {
    i <- match(tolower(name), tolower(names(df)))
  }
  if (is.na(i)) NULL else df[[i]]
}

## Checks the columns of a CSV that a LANDIS-II CSVParser reads against `spec`: a data.frame of
## column, type ("int", "num" or "bool"), lo, hi and required. `ids` names the column that
## identifies each row in the messages. Returns the problems, and the columns that are neither `ids`
## nor in `spec`.
##
## The parser types each column from its first 5 rows: the widest of whole number < number <
## TRUE/FALSE that any of them converts to, else text (NECN Succession, src/utility/CSVParser.cs:
## 70-156). A later value of another type cannot be stored and stops the run, so a column whose
## first 5 rows are whole numbers cannot hold 0.25 in its sixth. A whole-number parameter read from
## a column of numbers is rounded silently (Convert.ToInt32), so it must be a whole number whatever
## the column's type. `bools = FALSE` is the parser DGS Succession uses (Library-Initial-Community
## @5dc6dd2, CSVParser.cs:60-110), which has no TRUE/FALSE type: such a column is text. `read` marks
## the rows the extension reads (all by default): values are checked on those, while a value its
## column cannot store stops the run in any row.
.landis_check_csv_columns <- function(df, spec, ids, bools = TRUE, read = NULL) {
  if (is.null(read)) {
    read <- rep(TRUE, nrow(df))
  }
  p <- .landisProblems()
  .landis_add_blank_lines(p, df)
  want <- c(ids, spec$column[spec$required])
  p$add(
    vapply(want, function(x) is.null(.landis_csv_column(df, x)), logical(1)),
    "columns missing",
    want
  )
  id <- .landis_csv_column(df, ids)
  if (is.null(id)) {
    id <- paste("row", seq_len(nrow(df)))
  }
  is_int <- function(v) grepl("^[+-]?[0-9]+$", v) & abs(suppressWarnings(as.numeric(v))) < 2^31
  is_num <- function(v) grepl("^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?$", v)
  is_bool <- function(v) tolower(v) %in% c("true", "false")
  read_as <- c("whole numbers", "numbers", "TRUE or FALSE")

  for (i in seq_len(nrow(spec))) {
    x <- .landis_csv_column(df, spec$column[[i]])
    if (is.null(x)) {
      next
    }
    v <- trimws(x)
    lo <- spec$lo[[i]]
    hi <- spec$hi[[i]]
    num <- ifelse(is_num(v), suppressWarnings(as.numeric(v)), NA_real_)
    ok <- switch(
      spec$type[[i]],
      bool = is_bool(v) | !is.na(num), ## Convert.ToBoolean takes a number too
      int = !is.na(num) & num == round(num) & num >= lo & num <= hi,
      num = !is.na(num) & num >= lo & num <= hi
    )
    what <- switch(
      spec$type[[i]],
      bool = "must be TRUE or FALSE",
      int = paste0("must be a whole number", .rangeText(lo, hi)),
      num = paste0("must be a number", .rangeText(lo, hi))
    )
    p$add(!ok & read, paste(spec$column[[i]], what), id, x)

    first <- utils::head(v, 5L)
    first <- first[nzchar(first)]
    type <- max(c(
      0L,
      ifelse(is_int(first), 2L, ifelse(is_num(first), 3L, ifelse(bools & is_bool(first), 4L, 1L)))
    ))
    if (type >= 2L) {
      stored <- switch(type - 1L, is_int(v), is_num(v), is_bool(v))
      p$add(
        !stored & (ok | !read),
        paste0(
          spec$column[[i]],
          " is read as ",
          read_as[[type - 1L]],
          ", the type of its first 5 rows, so these cannot be stored"
        ),
        id,
        x
      )
    } else if (type == 1L && spec$type[[i]] == "bool") {
      ## Convert.ToBoolean reads text only as TRUE or FALSE
      p$add(
        ok & !is_bool(v) & read,
        paste0(
          spec$column[[i]],
          " is read as text, the type of its first 5 rows, so these cannot be read as TRUE or FALSE"
        ),
        id,
        x
      )
    }
  }
  known <- tolower(c(ids, spec$column))
  list(problems = p$messages(), unknown = names(df)[!tolower(names(df)) %in% known])
}

## File extensions the core can create output maps with. Model.CreateRaster looks the extension up,
## case-sensitively, among the ones bound to a GDAL driver and otherwise throws "Unknown file
## extension" at the first output step (Library-Core v8 6da4194,
## src/Implementation/main/Model.cs:97-103; Library-Spatial 5f0a7ee,
## src/RasterIO.Gdal/RasterFactory.cs:76-92). Input maps open by content (GdalInputRaster.cs:38),
## so only names LANDIS-II writes are checked.
.LANDIS_OUTPUT_MAP_EXTENSIONS <- c(".bin", ".bmp", ".gis", ".img", ".ingr", ".tif", ".vrt")

## Output map names (an output directive's value, or a `{...}` template) that end in a raster
## extension LANDIS-II cannot create.
.landis_check_output_maps <- function(path, configs) {
  rasterish <- unique(c(paste0(".", .LANDIS_RASTER_EXTENSIONS), .LANDIS_OUTPUT_MAP_EXTENSIONS))
  problems <- character(0)
  for (cfg in unique(configs)) {
    for (line in .landis_config_lines(fs::path(path, cfg))) {
      tokens <- .unquote(strsplit(trimws(line), "[[:space:]]+")[[1L]])
      if (length(tokens) < 2L) {
        next
      }
      directive <- tokens[[1L]]
      for (tok in tokens[-1L]) {
        ext <- regmatches(tok, regexpr("\\.[^./\\\\]*$", tok))
        if (
          length(ext) == 0L ||
            directive %in% .LANDIS_UNUSED_NAME_DIRECTIVES ||
            !(tolower(ext) %in% rasterish) ||
            ext %in% .LANDIS_OUTPUT_MAP_EXTENSIONS ||
            !(directive %in% .LANDIS_OUTPUT_DIRECTIVES || grepl("[{}]", tok))
        ) {
          next
        }
        problems <- c(
          problems,
          paste0(
            cfg,
            " [",
            directive,
            "]: output map ",
            tok,
            " ends in ",
            ext,
            "; LANDIS-II creates maps only as ",
            ".bin, .bmp, .gis, .img, .ingr, .tif or .vrt (lower case)"
          )
        )
      }
    }
  }
  problems
}

## --- Biomass Succession -------------------------------------------------------------------------
##
## Extension-Biomass-Succession@7802869; line numbers are src/utility/InputParameterParser.cs unless
## noted. The writer checks each table on its own (R/ext_biomass_succession.R); these check the
## tables against the core species and ecoregions files and the scenario's other extensions.

## Keywords that open each table or file name after the scalar parameters, in the parser's order
## (:111, :145, :209, :227, :251, :286, :325). Each table ends where the next keyword begins.
.BIOMASS_SECTIONS <- c(
  "MinRelativeBiomass",
  "SufficientLight",
  "SpeciesDataFile",
  "EcoregionParameters",
  "SpeciesEcoregionDataFile",
  "FireReductionParameters",
  "HarvestReductionParameters"
)

## Columns read by name from the two CSV files (:211-220, :263-275).
.BIOMASS_SPECIES_COLUMNS <- c(
  "SpeciesCode",
  "LeafLongevity",
  "WoodDecayRate",
  "MortalityCurve",
  "GrowthCurve",
  "LeafLignin",
  "ShadeTolerance",
  "FireTolerance"
)
.BIOMASS_SPP_ECO_COLUMNS <- c(
  "Year",
  "EcoregionName",
  "SpeciesCode",
  "ProbEstablish",
  "ProbMortality",
  "ANPPmax",
  "BiomassMax"
)

## Extensions that set the "Fire.Severity" site variable the succession extensions read, and the
## highest severity each writes. Original Fire and Dynamic Fire write 1 to 5
## (Extension-Base-Fire@59a3f9a, src/FireEvent.cs:366-378; Extension-Dynamic-Fire-System@6c62e31,
## src/FireSeverity.cs:86-90); SCRPPLE writes 1 to 10 (Extension-Social-Climate-Fire@a79e742,
## src/FireEvent.cs:349-350), past the 5 rows Biomass Succession can hold (InputParameters.cs:404).
.LANDIS_FIRE_SEVERITY_MAX <- c(
  "Original Fire" = 5L,
  "Dynamic Fire System" = 5L,
  "Social Climate Fire" = 10L
)

.landis_check_biomass_succession <- function(path, cfg, exts, species_file, eco_file) {
  file <- fs::path(path, cfg)
  section <- function(header) .landis_config_section(file, header, .BIOMASS_SECTIONS)
  have <- function(f) !is.na(f) && fs::file_exists(f)
  species <- if (have(species_file)) .landis_species_codes(species_file) else character(0)
  eco <- if (have(eco_file)) .landis_ecoregion_table(eco_file) else logical(0)
  active <- names(eco)[eco]
  dups <- function(x) unique(x[duplicated(x)])
  ## SpinupCohorts, optional (Extension-Biomass-Succession e94a034,
  ## src/utility/InputParameterParser.cs:96-100)
  yn <- .landisProblems()
  .landis_add_yes_no(yn, file, "SpinupCohorts", "Biomass Succession")
  out <- paste0(cfg, ": ", yn$messages(), recycle0 = TRUE)
  report <- function(table, p) {
    out <<- c(out, paste0(cfg, " [", table, "]: ", p$messages(), recycle0 = TRUE))
  }

  ## MinRelativeBiomass header: names of active ecoregions, each once (:410-440), and every active
  ## ecoregion, or the first cohort on it stops the run (PlugIn.cs:201-205).
  mrb <- section("MinRelativeBiomass")
  if (length(mrb) > 0L && length(eco) > 0L) {
    hdr <- mrb[[1L]]
    p <- .landisProblems()
    p$add(!hdr %in% names(eco), "not in the ecoregions file", hdr)
    p$add(hdr %in% names(eco) & !hdr %in% active, "inactive ecoregion", hdr)
    p$add(rep(TRUE, length(dups(hdr))), "ecoregion named twice", dups(hdr))
    p$add(!active %in% hdr, "no column for active ecoregion", active)
    report("MinRelativeBiomass", p)
  }

  ## Species data: codes must be core species (:455-463). A repeated row silently replaces the
  ## first, and a species with no row keeps parameters of 0. A ShadeTolerance with no
  ## SufficientLight row has no light data, so the species never establishes (PlugIn.cs:347-386).
  spp <- .landis_read_csv(path, landis_directive(file, "SpeciesDataFile"))
  if (!is.null(spp) && length(species) > 0L) {
    p <- .landisProblems()
    .landis_add_blank_lines(p, spp)
    col <- function(x) .landis_csv_column(spp, x)
    p$add(
      vapply(.BIOMASS_SPECIES_COLUMNS, \(x) is.null(col(x)), logical(1)),
      "columns missing",
      .BIOMASS_SPECIES_COLUMNS
    )
    if (!is.null(col("SpeciesCode"))) {
      code <- trimws(col("SpeciesCode"))
      p$add(!code %in% species, "not in the core species file", code)
      p$add(rep(TRUE, length(dups(code))), "species listed twice", dups(code))
      p$add(!species %in% code, "core species with no row (their parameters default to 0)", species)
      classes <- vapply(section("SufficientLight"), `[[`, "", 1L)
      if (length(classes) > 0L && !is.null(col("ShadeTolerance"))) {
        p$add(
          !col("ShadeTolerance") %in% classes,
          "ShadeTolerance is not a SufficientLight shade class, so the species never establishes",
          code,
          col("ShadeTolerance")
        )
      }
    }
    report("SpeciesDataFile", p)
  }

  ## Ecoregion parameters: names in the ecoregions file, each once (:387-404). An active ecoregion
  ## with AET 0, or no row, only draws a caution (EcoregionData.cs:41-44), but at AET 0 the litter
  ## decay rate is negative for most species and litter grows every year (ForestFloor.cs:42,
  ## Pool.cs:135).
  ep <- section("EcoregionParameters")
  if (length(ep) > 0L && length(eco) > 0L) {
    nm <- vapply(ep, `[[`, "", 1L)
    aet <- vapply(ep, function(x) x[2L], "")
    at <- match(active, nm)
    value <- suppressWarnings(as.numeric(aet[at]))
    p <- .landisProblems()
    p$add(!nm %in% names(eco), "not in the ecoregions file", nm)
    p$add(rep(TRUE, length(dups(nm))), "ecoregion listed twice", dups(nm))
    p$add(
      is.na(value) | value <= 0,
      "AET must be above 0 for every active ecoregion (at 0, litter grows instead of decaying)",
      active,
      ifelse(is.na(aet[at]), "missing", aet[at])
    )
    report("EcoregionParameters", p)
  }

  ## Species-ecoregion data: known species and ecoregions (:263-264). Each year listed replaces the
  ## whole table, and a species x active-ecoregion pair with no row for that year gets no
  ## establishment, growth or maximum biomass, with only a log line (SpeciesData.cs:53-88).
  se <- .landis_read_csv(path, landis_directive(file, "SpeciesEcoregionDataFile"))
  if (!is.null(se) && length(species) > 0L && length(eco) > 0L) {
    p <- .landisProblems()
    .landis_add_blank_lines(p, se)
    col <- function(x) .landis_csv_column(se, x)
    p$add(
      vapply(.BIOMASS_SPP_ECO_COLUMNS, \(x) is.null(col(x)), logical(1)),
      "columns missing",
      .BIOMASS_SPP_ECO_COLUMNS
    )
    if (all(!vapply(c("Year", "EcoregionName", "SpeciesCode"), \(x) is.null(col(x)), logical(1)))) {
      sp <- unique(trimws(col("SpeciesCode")))
      ec <- unique(col("EcoregionName"))
      p$add(!sp %in% species, "species not in the core species file", sp)
      p$add(!ec %in% names(eco), "ecoregion not in the ecoregions file", ec)
      years <- unique(trimws(col("Year")))
      years <- years[order(suppressWarnings(as.numeric(years)))]
      want <- expand.grid(e = active, s = species, y = years, stringsAsFactors = FALSE)
      want <- paste("Year", want$y, want$s, want$e)
      got <- paste("Year", trimws(col("Year")), trimws(col("SpeciesCode")), col("EcoregionName"))
      p$add(
        !want %in% got,
        "species x active ecoregion with no row; LANDIS-II gives it no establishment or growth",
        want
      )
    }
    report("SpeciesEcoregionDataFile", p)
  }

  ## Fire reductions (PlugIn.cs:251-265): a fire at a severity with no row stops the run when it
  ## burns (FireEffects.cs:86-87), which can be far into it.
  fire <- unname(exts[exts %in% names(.LANDIS_FIRE_SEVERITY_MAX)])
  fr <- section("FireReductionParameters")
  if (length(fire) > 0L && !is.null(fr)) {
    p <- .landisProblems()
    p$add(
      !1:5 %in% vapply(fr, `[[`, "", 1L),
      paste0("no row for fire severity, which ", paste(fire, collapse = " and "), " can write"),
      1:5
    )
    report("FireReductionParameters", p)
  }

  ## Harvest reductions: a prescription with no row only draws a warning when it harvests, and the
  ## defaults apply. A row matches a prescription by its exact name, or, when it ends in `*`, by
  ## the text before the `*` anywhere in the name (HarvestEffects.cs:122, :187-191, :204-220).
  hr <- section("HarvestReductionParameters")
  if (!is.null(hr)) {
    rows <- vapply(hr, `[[`, "", 1L)
    for (h in names(exts)[exts %in% c("Biomass Harvest", "Base Harvest")]) {
      rx <- .landis_prescriptions(fs::path(path, h))
      hit <- vapply(rx, \(r) any(.landis_prescription_match(rows, r)), logical(1))
      if (any(!hit)) {
        warning(
          cfg,
          " [HarvestReductionParameters]: no row for prescriptions in ",
          h,
          "; LANDIS-II only warns when they harvest and uses its default reductions: ",
          paste(rx[!hit], collapse = ", "),
          call. = FALSE
        )
      }
    }
  }

  out
}

## The prescriptions a harvest extension applies: the second column of its HarvestImplementations
## table, which ends at the next section the Biomass and Base Harvest configs can hold. A
## prescription defined but not implemented never harvests, so no succession extension meets it.
.landis_prescriptions <- function(file) {
  rows <- .landis_config_section(
    file,
    "HarvestImplementations",
    c("PrescriptionMaps", "BiomassMaps", "EventLog", "SummaryLog")
  )
  rows <- Filter(function(x) length(x) >= 2L, rows)
  unique(vapply(rows, `[[`, "", 2L))
}

## Which harvest-reduction rows match a prescription, by Biomass Succession's rule
## (HarvestEffects.cs:204-220): the same name, or a row ending in `*` whose text before the `*`
## appears in the prescription's name.
.landis_prescription_match <- function(rows, prescription) {
  wild <- endsWith(rows, "*")
  stem <- sub("[*]+$", "", rows)
  rows == prescription | (wild & vapply(stem, grepl, logical(1), prescription, fixed = TRUE))
}

## --- NECN Succession ----------------------------------------------------------------------------
##
## Extension-NECN-Succession@2b3aa3e (release image) and @8ed5e10 (UCL2 image); line numbers are
## 2b3aa3e. The writer checks the scalars and the fire and harvest tables on their own
## (R/ext_necn_succession.R); these check the CSV files, the maps, and the tables against the core
## species file and the scenario's other extensions.

## Species parameter columns (src/utility/InputParameterParser.cs:428-485) with the bounds of each
## setter's VerifyRange (src/utility/InputParameters.cs:853-1338). The optional columns are read in
## a try/catch that falls back to a default when the column is absent or its value does not
## convert (InputParameterParser.cs:746-880), so a typo there changes the model silently.
## TemperatureCurve1 is 10-40 in the release image and 5-40 in UCL2; CompetitionIndex is read only
## by UCL2.
.NECN_SPECIES_COLUMNS <- utils::read.table(
  header = TRUE,
  text = "
column                  type  lo    hi      required
NitrogenFixer           bool  -Inf  Inf     TRUE
GDDMinimum              int   1     4000    TRUE
GDDMaximum              int   500   7000    TRUE
MinJanuaryT             int   -60   20      TRUE
MaxDrought              num   0     1       TRUE
LeafLongevity           num   1     10      TRUE
Epicormic               bool  -Inf  Inf     TRUE
LeafLignin              num   0     0.4     TRUE
FineRootLignin          num   0     0.4     TRUE
WoodLignin              num   0     0.4     TRUE
CoarseRootLignin        num   0     0.4     TRUE
LeafCN                  num   5     100     TRUE
FineRootCN              num   5     100     TRUE
WoodCN                  num   5     900     TRUE
CoarseRootCN            num   5     500     TRUE
FoliageLitterCN         num   5     100     TRUE
MaximumANPP             int   2     1000    TRUE
MaximumBiomass          int   2     300000  TRUE
Grass                   bool  -Inf  Inf     FALSE
Nlog_depend             bool  -Inf  Inf     FALSE
LightLAIShape           num   0     10      TRUE
LightLAIScale           num   0     1000    TRUE
LightLAILocation        num   0     1       TRUE
LightLAIAdjust          num   0     100     FALSE
GrowthLAI               num   0     1       FALSE
MinSoilDrain            num   -Inf  Inf     FALSE
CWDBeginLimit           int   0     5000    FALSE
CWDMax                  int   0     5000    FALSE
TemperatureCurve1       num   10    40      TRUE
TemperatureCurve2       num   20    100     TRUE
TemperatureCurve3       num   -Inf  Inf     TRUE
TemperatureCurve4       num   -Inf  Inf     TRUE
FractionANPPtoLeaf      num   0     1       TRUE
LeafBiomassToLAI        num   -3    1000    TRUE
KLAI                    num   1     50000   TRUE
MaximumLAI              num   0     20      TRUE
MinLAI                  num   0     5       FALSE
MoistureCurve1          num   -Inf  Inf     TRUE
MoistureCurve2          num   -Inf  Inf     TRUE
MoistureCurve3          num   -Inf  Inf     TRUE
MoistureCurve4          num   -Inf  Inf     TRUE
WoodDecayRate           num   0     2       TRUE
MonthlyWoodMortality    num   0     1       TRUE
LongevityMortalityShape num   2     25      TRUE
FoliageDropMonth        int   1     12      TRUE
CoarseRootFraction      num   0     1       TRUE
FineRootFraction        num   0     1       TRUE
CompetitionIndex        num   0     1       FALSE
"
)

## Drought mortality columns, all required (InputParameterParser.cs:553-573;
## InputParameters.cs:1138-1225).
.NECN_DROUGHT_COLUMNS <- utils::read.table(
  header = TRUE,
  text = "
column                   type  lo   hi      required
CWDThreshold             int   0    100000  TRUE
MortalityAboveThreshold  num   0    1       TRUE
CWDThreshold2            int   0    100000  TRUE
MortalityAboveThreshold2 num   0    1       TRUE
Intercept                num   -10  10      TRUE
BetaAge                  num   -10  10      TRUE
BetaTempAnom             num   -10  10      TRUE
BetaSWAAnom              num   -10  10      TRUE
BetaBiomass              num   -10  10      TRUE
BetaCWDAnom              num   -10  10      TRUE
BetaNormCWD              num   -10  10      TRUE
BetaNormTemp             num   -10  10      TRUE
IntxnCWD_Biomass         num   -10  10      TRUE
LagTemp                  int   0    10      TRUE
LagCWD                   int   0    10      TRUE
LagSWA                   int   0    10      TRUE
"
)

## The values NECN accepts on an active cell of each soil and climate map (src/utility/ReadMaps.cs).
## `open` excludes `lo`; soil depth is cut to a whole number before its check (:30).
.NECN_MAP_RANGES <- utils::read.table(
  header = TRUE,
  text = "
key                            lo      hi      open   whole
SoilDepthMapName               0       300     TRUE   TRUE
SoilDrainMapName               0       1       FALSE  FALSE
SoilBaseFlowMapName            0       1       FALSE  FALSE
SoilStormFlowMapName           0       1       FALSE  FALSE
SoilFieldCapacityMapName       0.0001  0.75    FALSE  FALSE
SoilWiltingPointMapName        0       0.75    FALSE  FALSE
SoilPercentSandMapName         0       1       FALSE  FALSE
SoilPercentClayMapName         0       1       FALSE  FALSE
InitialSOM1CsurfMapName        0       10000   TRUE   FALSE
InitialSOM1NsurfMapName        0       500     TRUE   FALSE
InitialSOM1CsoilMapName        1       15000   TRUE   FALSE
InitialSOM1NsoilMapName        0       500     TRUE   FALSE
InitialSOM2CMapName            1       100000  TRUE   FALSE
InitialSOM2NMapName            0       5000    TRUE   FALSE
InitialSOM3CMapName            1       100000  TRUE   FALSE
InitialSOM3NMapName            0       10000   TRUE   FALSE
InitialDeadWoodSurfaceMapName  0       75000   FALSE  FALSE
InitialDeadCoarseRootsMapName  0       50000   FALSE  FALSE
NormalSWAMapName               0       1000    FALSE  FALSE
NormalCWDMapName               0       5000    FALSE  FALSE
NormalTempMapName              -1000   1000    FALSE  FALSE
SlopeMapName                   -90     90      FALSE  FALSE
AspectMapName                  0       360     FALSE  FALSE
"
)

.landis_check_necn_succession <- function(path, cfg, exts, species_file, eco_file, eco_map) {
  file <- fs::path(path, cfg)
  species <- if (!is.na(species_file) && fs::file_exists(species_file)) {
    .landis_species_codes(species_file)
  } else {
    character(0)
  }
  dups <- function(x) unique(x[duplicated(x)])
  out <- character(0)
  report <- function(table, msgs) {
    out <<- c(out, paste0(cfg, " [", table, "]: ", msgs, recycle0 = TRUE))
  }
  unread <- function(table, cols) {
    if (length(cols) > 0L) {
      warning(
        cfg,
        " [",
        table,
        "]: columns NECN does not read: ",
        paste(cols, collapse = ", "),
        call. = FALSE
      )
    }
  }

  ## Species parameters (InputParameterParser.cs:713-728)
  spp <- .landis_check_species_csv(path, cfg, .NECN_SPECIES_COLUMNS, species, "NECN")
  out <- spp$problems
  spp_codes <- spp$codes

  ## Drought mortality: each species must be in the species parameters (:729-745). LANDIS-II does
  ## not check for a species listed twice; the later row replaces the earlier.
  dr <- .landis_read_csv(
    path,
    landis_directive(file, "DroughtMortalityParameters"),
    verbatim = TRUE
  )
  if (!is.null(dr)) {
    chk <- .landis_check_csv_columns(dr, .NECN_DROUGHT_COLUMNS, "SpeciesCode")
    p <- .landisProblems()
    code <- .landis_csv_column(dr, "SpeciesCode")
    if (!is.null(code)) {
      if (!is.null(spp_codes) && length(species) > 0L) {
        p$add(!code %in% intersect(spp_codes, species), "not in the species parameters", code)
      }
      p$add(rep(TRUE, length(dups(code))), "species listed twice", dups(code))
    }
    report("DroughtMortalityParameters", c(chk$problems, p$messages()))
    unread("DroughtMortalityParameters", chk$unknown)
  }

  ## Fire reductions: a fire at a severity with no row logs a note, then stops the run
  ## (FireEffects.cs:130-145; PlugIn.cs:298-299).
  out <- c(out, .landis_check_fire_rows(path, cfg, exts))

  ## Harvest reductions: a prescription with no row stops the run when it first harvests. Names
  ## match once spaces and `*` are trimmed from both ends of each (HarvestEffects.cs:197-211).
  hr <- .landis_config_section(file, "HarvestReductionParameters")
  if (!is.null(hr)) {
    key <- function(x) sub("[*]+$", "", sub("^[*]+", "", trimws(x)))
    rows <- key(vapply(hr, `[[`, "", 1L))
    for (h in names(exts)[exts %in% c("Biomass Harvest", "Base Harvest")]) {
      rx <- .landis_prescriptions(fs::path(path, h))
      p <- .landisProblems()
      p$add(
        !key(rx) %in% rows,
        paste0("no row for prescriptions in ", h, ", which NECN stops the run on"),
        rx
      )
      report("HarvestReductionParameters", p$messages())
    }
  }

  ## Maps: a StormFlowOverride above 0 replaces the storm flow map, which is not read
  ## (ReadMaps.cs:94). NECN needs the wilting point below field capacity (ReadMaps.cs:165-166;
  ## SoilWater.cs:100-103).
  ranges <- .NECN_MAP_RANGES
  storm <- suppressWarnings(as.numeric(landis_directive(file, "StormFlowOverride")))
  if (!is.na(storm) && storm > 0) {
    ranges <- ranges[ranges$key != "SoilStormFlowMapName", ]
  }
  c(out, .landis_check_soil_maps(path, cfg, eco_file, eco_map, ranges, wp_at_fc = FALSE))
}

## Checks that NECN's or DGS's soil and climate maps hold values within `ranges` (as
## .NECN_MAP_RANGES) on every active cell. LANDIS-II reads the stored values and ignores a map's
## NoData flag, so these do too; a float NaN is a problem, as it passes the range checks and runs on
## as NaN. The wilting point must also be below field capacity, or with `wp_at_fc` not above it.
## Maps that do not match the ecoregions map in size are left to the geometry checks.
.landis_check_soil_maps <- function(path, cfg, eco_file, eco_map, ranges, wp_at_fc) {
  ok <- function(f) !is.na(f) && fs::file_exists(f)
  read <- .landis_raw_values
  if (!ok(eco_file) || !ok(eco_map) || is.null(eco <- read(eco_map))) {
    return(character(0))
  }
  active <- !is.na(eco) & eco %in% .landis_active_codes(eco_file)
  file <- fs::path(path, cfg)
  num <- function(x) format(x, scientific = FALSE, trim = TRUE)
  out <- character(0)
  water <- list()
  for (i in seq_len(nrow(ranges))) {
    key <- ranges$key[[i]]
    f <- landis_directive(file, key)
    v <- if (!is.na(f) && fs::file_exists(fs::path(path, f))) read(fs::path(path, f))
    if (is.null(v) || length(v) != length(active)) {
      next
    }
    v <- v[active]
    if (key %in% c("SoilFieldCapacityMapName", "SoilWiltingPointMapName")) {
      water[[key]] <- v
    }
    x <- if (ranges$whole[[i]]) trunc(v) else v
    lo <- ranges$lo[[i]]
    hi <- ranges$hi[[i]]
    bad <- is.na(x) | x > hi | (if (ranges$open[[i]]) x <= lo else x < lo)
    if (any(bad)) {
      shown <- unique(ifelse(is.na(v[bad]), "NaN", as.character(signif(v[bad], 7))))
      if (length(shown) > 10L) {
        shown <- c(shown[1:10], "...")
      }
      out <- c(
        out,
        sprintf(
          "%s [%s]: %d active cell(s) outside %s%s, %s]%s: %s",
          cfg,
          key,
          sum(bad),
          if (ranges$open[[i]]) "(" else "[",
          num(lo),
          num(hi),
          if (ranges$whole[[i]]) " (LANDIS-II drops the fraction first)" else "",
          paste(shown, collapse = ", ")
        )
      )
    }
  }
  if (length(water) == 2L) {
    wp <- water$SoilWiltingPointMapName
    fc <- water$SoilFieldCapacityMapName
    n <- sum(if (wp_at_fc) wp > fc else wp >= fc, na.rm = TRUE)
    if (n > 0L) {
      out <- c(
        out,
        paste0(
          cfg,
          " [SoilWiltingPointMapName]: wilting point is ",
          if (wp_at_fc) "above" else "not below",
          " field capacity on ",
          n,
          " active cell(s)"
        )
      )
    }
  }
  out
}

## The species parameters CSV of an extension (`ext`) named by `directive`, read by a CSVParser that
## types its columns (`bools`, see .landis_check_csv_columns()): its columns against `spec`, and its
## codes against the core `species`. NECN, DGS and the fire extensions look each code up untrimmed
## and stop on one listed twice (NECN InputParameterParser.cs:713-728, DGS :853-864,
## Dynamic-Fire-System :682-697, Base-Fire :398-413, Social-Climate-Fire :720-735); a core species
## with no row keeps parameters of 0, a problem where `unlisted` is "stop" and a warning where it is
## "warn". Warns of columns the extension does not read, other than `ignore`. Returns the problems
## and the file's species codes.
.landis_check_species_csv <- function(
  path,
  cfg,
  spec,
  species,
  ext,
  bools = TRUE,
  directive = "SpeciesParameters",
  unlisted = c("stop", "warn"),
  ignore = character(0)
) {
  unlisted <- match.arg(unlisted)
  file <- landis_directive(fs::path(path, cfg), directive)
  spp <- .landis_read_csv(path, file, verbatim = TRUE)
  if (is.null(spp)) {
    return(list(problems = character(0), codes = NULL))
  }
  chk <- .landis_check_csv_columns(spp, spec, "SpeciesCode", bools = bools)
  p <- .landisProblems()
  codes <- .landis_csv_column(spp, "SpeciesCode")
  if (!is.null(codes) && length(species) > 0L) {
    dups <- unique(codes[duplicated(codes)])
    p$add(!codes %in% species, "not in the core species file", codes)
    p$add(rep(TRUE, length(dups)), "species listed twice", dups)
    if (unlisted == "stop") {
      p$add(
        !species %in% codes,
        "core species with no row (their parameters default to 0)",
        species
      )
    } else if (any(!species %in% codes)) {
      warning(
        cfg,
        " [",
        directive,
        "]: core species with no row, which ",
        ext,
        " gives values of 0: ",
        paste(setdiff(species, codes), collapse = ", "),
        call. = FALSE
      )
    }
  }
  unread <- chk$unknown[!tolower(chk$unknown) %in% tolower(ignore)]
  if (length(unread) > 0L) {
    warning(
      cfg,
      " [",
      directive,
      "]: columns ",
      ext,
      " does not read: ",
      paste(unread, collapse = ", "),
      call. = FALSE
    )
  }
  list(
    problems = paste0(cfg, " [", directive, "]: ", c(chk$problems, p$messages()), recycle0 = TRUE),
    codes = codes
  )
}

## The FireReductionParameters table of NECN or DGS Succession needs a row for every severity from 1
## to the highest the scenario's fire extensions write: NECN and DGS log a note for a severity with
## no row and then stop the run (NECN FireEffects.cs:130-145; DGS FireEffects.cs:135).
.landis_check_fire_rows <- function(path, cfg, exts) {
  fire <- exts[exts %in% names(.LANDIS_FIRE_SEVERITY_MAX)]
  fr <- .landis_config_section(
    fs::path(path, cfg),
    "FireReductionParameters",
    "HarvestReductionParameters"
  )
  if (length(fire) == 0L || is.null(fr)) {
    return(character(0))
  }
  need <- seq_len(max(.LANDIS_FIRE_SEVERITY_MAX[fire]))
  p <- .landisProblems()
  p$add(
    !need %in% vapply(fr, `[[`, "", 1L),
    paste0(
      "no row for fire severity, which ",
      paste(unname(fire), collapse = " and "),
      " can write"
    ),
    need
  )
  paste0(cfg, " [FireReductionParameters]: ", p$messages(), recycle0 = TRUE)
}

## --- DGS Succession -----------------------------------------------------------------------------
##
## Extension-DGS-Succession@dde2677. The writer checks the scalar parameters and the reduction
## tables (R/ext_dgs_succession.R); these check the species CSV, the SHAW/GIPL config, the soil maps
## and the tables against the core files and the scenario's other extensions.

## Species CSV columns, in the order DGS reads them (src/utility/InputParameterParser.cs:428-478),
## with the ranges InputParameters.cs checks (VerifyRange, inclusive, :276-640). MoistureCurve1-4
## are not checked. LightLAIAdjust may be left out, and is then 1 (:867).
.DGS_SPECIES_COLUMNS <- utils::read.table(
  header = TRUE,
  text = "
column                   type  lo      hi      required
GDDMinimum               int   1       4000    TRUE
GDDMaximum               int   500     7000    TRUE
MinJanuaryT              int   -60     20      TRUE
MaxDrought               num   0       1       TRUE
LightLAIShape            num   0       10      TRUE
LightLAIScale            num   0       1000    TRUE
LightLAILocation         num   0       1       TRUE
LightLAIAdjust           num   0       100     FALSE
AdvRoots                 bool  -Inf    Inf     TRUE
NitrogenFixer            bool  -Inf    Inf     TRUE
Epicormic                bool  -Inf    Inf     TRUE
KLAI                     num   1       50000   TRUE
MaximumLAI               num   0       50      TRUE
CompLimit                num   1e-8    5       TRUE
LeafBiomassToLAI         num   -3      1000    TRUE
LeafLongevity            num   1       10      TRUE
FoliageDropMonth         int   1       12      TRUE
MaximumANPP              int   2       1000    TRUE
MaximumBiomass           int   2       300000  TRUE
TemperatureCurve1        num   8       40      TRUE
TemperatureCurve2        num   20      500     TRUE
TemperatureCurve3        num   0       500     TRUE
TemperatureCurve4        num   0       500     TRUE
MoistureCurve1           num   -Inf    Inf     TRUE
MoistureCurve2           num   -Inf    Inf     TRUE
MoistureCurve3           num   -Inf    Inf     TRUE
MoistureCurve4           num   -Inf    Inf     TRUE
FractionANPPtoLeaf       num   0.1     1       TRUE
CoarseRootFraction       num   0       1       TRUE
FineRootFraction         num   0       1       TRUE
RootDepth                int   0       5000    TRUE
LongevityMortalityShape  num   2       25      TRUE
LeafLignin               num   0       0.4     TRUE
FineRootLignin           num   0       0.4     TRUE
WoodLignin               num   0       0.4     TRUE
CoarseRootLignin         num   0       0.4     TRUE
LeafCN                   num   5       100     TRUE
FineRootCN               num   5       100     TRUE
WoodCN                   num   5       900     TRUE
CoarseRootCN             num   5       500     TRUE
FoliageLitterCN          num   5       100     TRUE
WoodDecayRate            num   0       2       TRUE
MonthlyWoodMortality     num   0       1       TRUE
"
)

## The values DGS accepts on an active cell of each soil map (src/utility/ReadMaps.cs). `open`
## excludes `lo`; soil depth is cut to a whole number before its check (:44-47).
.DGS_MAP_RANGES <- utils::read.table(
  header = TRUE,
  text = "
key                            lo      hi      open   whole
SoilDepthMapName               0       300     TRUE   TRUE
SoilDrainMapName               0       1       FALSE  FALSE
SoilBaseFlowMapName            0       1       FALSE  FALSE
SoilStormFlowMapName           0       1       FALSE  FALSE
SoilFieldCapacityMapName       0.0001  0.75    FALSE  FALSE
SoilWiltingPointMapName        0       0.75    FALSE  FALSE
SoilPercentSandMapName         0       1       FALSE  FALSE
SoilPercentClayMapName         0       1       FALSE  FALSE
SoilBulkDensityMapName         0       10      FALSE  FALSE
SoilParticleDensityMapName     0       10      FALSE  FALSE
InitialSOC_PrimaryMapName      1       100000  TRUE   FALSE
InitialSON_PrimaryMapName      0       50000   TRUE   FALSE
InitialDeadWoodSurfaceMapName  0       50000   FALSE  FALSE
InitialDeadCoarseRootsMapName  0       50000   FALSE  FALSE
"
)

## The five keys DGS reads from its SHAW/GIPL config, each followed by a file path (src/PlugIn.cs:
## 942-966).
.DGS_SHAW_GIPL_KEYS <- c(
  "ListThus",
  "ShawGeneralInputs",
  "ShawPlantTypes",
  "ShawSoilTypes",
  "GiplProperties"
)

.landis_check_dgs_succession <- function(path, cfg, exts, species_file, eco_file, eco_map) {
  file <- fs::path(path, cfg)
  species <- if (!is.na(species_file) && fs::file_exists(species_file)) {
    .landis_species_codes(species_file)
  } else {
    character(0)
  }
  out <- character(0)

  ## DGS reads each site's forest type from the "Output.ForestType" site variable with no null
  ## check (src/PlugIn.cs:400-412); only Output Biomass Reclass registers it.
  if (!"Output Biomass Reclass" %in% exts) {
    out <- paste0(
      cfg,
      ": DGS Succession reads each site's forest type from Output Biomass Reclass, which is not ",
      "in the scenario"
    )
  }

  out <- c(
    out,
    .landis_check_species_csv(
      path,
      cfg,
      .DGS_SPECIES_COLUMNS,
      species,
      "DGS",
      bools = FALSE
    )$problems,
    .landis_check_fire_rows(path, cfg, exts)
  )

  ## Harvest reductions: names match exactly once trimmed of spaces. A prescription with no row
  ## logs a line when it harvests and gets no reductions (src/HarvestEffects.cs:178-191).
  hr <- .landis_config_section(file, "HarvestReductionParameters")
  rows <- trimws(vapply(hr, `[[`, "", 1L))
  for (h in names(exts)[!is.null(hr) & exts %in% c("Biomass Harvest", "Base Harvest")]) {
    rx <- .landis_prescriptions(fs::path(path, h))
    miss <- rx[!trimws(rx) %in% rows]
    if (length(miss) > 0L) {
      warning(
        cfg,
        " [HarvestReductionParameters]: no row for prescriptions in ",
        h,
        "; DGS only logs a line when they harvest and applies no reductions: ",
        paste(miss, collapse = ", "),
        call. = FALSE
      )
    }
  }

  ## SHAW/GIPL config: `<key> <path>` lines, `#` comments; a missing key stops the run at
  ## initialization (src/PlugIn.cs:942-966). Paths are read from the scenario directory.
  shaw <- landis_directive(file, "ShawGiplConfigFile")
  if (!is.na(shaw) && fs::file_exists(fs::path(path, shaw))) {
    lines <- trimws(readLines(fs::path(path, shaw), warn = FALSE))
    tok <- strsplit(lines[nzchar(lines) & !startsWith(lines, "#")], "[[:space:]]+")
    val <- stats::setNames(
      vapply(tok, \(x) if (length(x) >= 2L) x[[2L]] else NA_character_, ""),
      vapply(tok, `[[`, "", 1L)
    )
    keys <- .DGS_SHAW_GIPL_KEYS
    found <- keys[keys %in% names(val)]
    paths <- unname(val[found])
    there <- !is.na(paths) &
      fs::file_exists(fs::path_abs(ifelse(is.na(paths), "", paths), start = path))
    p <- .landisProblems()
    p$add(!keys %in% names(val), "keys missing", keys)
    p$add(!there, "files not found", found, ifelse(is.na(paths), "no path given", paths))
    out <- c(out, paste0(cfg, " [ShawGiplConfigFile]: ", p$messages(), recycle0 = TRUE))
  }

  ## Maps: DGS stops only when the wilting point is above field capacity (ReadMaps.cs:219-221).
  c(out, .landis_check_soil_maps(path, cfg, eco_file, eco_map, .DGS_MAP_RANGES, wp_at_fc = TRUE))
}

## A map's cell values as LANDIS-II reads them: band 1 in file order, the stored numbers with any
## NoData flag ignored. NULL when it cannot be read. It reads through a VRT written here, with a
## north-up geotransform and no NoData value, as terra::vrt() cannot wrap a south-up file.
.landis_raw_values <- function(file) {
  vrt <- tempfile(fileext = ".vrt")
  on.exit(unlink(vrt), add = TRUE)
  tryCatch(
    {
      d <- dim(suppressWarnings(terra::rast(as.character(file))))
      src <- gsub("<", "&lt;", gsub("&", "&amp;", fs::path_abs(file), fixed = TRUE), fixed = TRUE)
      writeLines(
        c(
          sprintf('<VRTDataset rasterXSize="%d" rasterYSize="%d">', d[[2L]], d[[1L]]),
          "  <GeoTransform>0, 1, 0, 0, 0, -1</GeoTransform>",
          '  <VRTRasterBand dataType="Float64" band="1">',
          "    <SimpleSource>",
          sprintf('      <SourceFilename relativeToVRT="0">%s</SourceFilename>', src),
          "      <SourceBand>1</SourceBand>",
          "    </SimpleSource>",
          "  </VRTRasterBand>",
          "</VRTDataset>"
        ),
        vrt
      )
      terra::values(terra::rast(vrt), mat = FALSE)
    },
    error = function(e) NULL
  )
}

## Adds to the .landisProblems() `p` the blank lines of a CSV read by .landis_read_csv().
## LANDIS-II's CSVParser reads every line after the first as a row, a blank one included (NECN
## Succession, src/utility/CSVParser.cs:89-101, 170-182), and the run stops on the row's empty
## species code (InputParameterParser.cs:429-431, 713-719) or year (Biomass Succession, :258-260).
.landis_add_blank_lines <- function(p, df) {
  b <- attr(df, "blank_lines")
  p$add(rep(TRUE, length(b)), "blank lines, which LANDIS-II stops on", b)
}


## The highest fire severity a succession extension holds fire effects for, where that is below
## what a fire extension can write. Biomass Succession's table holds 1 to 5 (InputParameters.cs:404)
## and ForC Succession's 5 intensities (FireEffects.cs:15); a site that burns above that is an
## index error (Biomass PlugIn.cs:261-265; ForC Soil.cs:879-892). NECN and DGS hold 1 to 10.
.LANDIS_SUCCESSION_FIRE_SEVERITY_MAX <- c("Biomass Succession" = 5L, "ForC Succession" = 5L)

## The scenario's fire extensions that write severities above what succession extension `ext`
## (configured in `cfg`) holds, as problems: Social Climate Fire writes up to 10 (FireEvent.cs:
## 349-350), so the run stops at the first site that burns above 5.
.landis_check_fire_severity_max <- function(cfg, ext, exts) {
  max <- .LANDIS_SUCCESSION_FIRE_SEVERITY_MAX[[ext]]
  fire <- unname(exts[exts %in% names(.LANDIS_FIRE_SEVERITY_MAX)])
  over <- fire[.LANDIS_FIRE_SEVERITY_MAX[fire] > max]
  p <- .landisProblems()
  p$add(
    rep(TRUE, length(over)),
    sprintf(
      paste0(
        "fire extensions that write severities above %d, which %s cannot read (the run stops at ",
        "the first site that burns above %d; NECN and DGS Succession read 1 to 10)"
      ),
      max,
      ext,
      max
    ),
    over
  )
  paste0(cfg, ": ", p$messages(), recycle0 = TRUE)
}

## The number of blank lines before the first line of text in `file` ("lead") and after the last
## ("trail"), from its first 100 lines and last `bytes` bytes, so a large file is not read whole. A
## line of spaces counts as blank.
.landis_csv_edge_blank_lines <- function(file, bytes = 4096L) {
  head <- readLines(file, n = 100L, warn = FALSE)
  lead <- match(TRUE, grepl("[^[:space:]]", head, useBytes = TRUE), nomatch = length(head) + 1L)
  con <- file(file, "rb")
  on.exit(close(con))
  seek(con, max(0, as.numeric(fs::file_size(file)) - bytes))
  b <- readBin(con, "raw", bytes)
  text <- which(!as.integer(b) %in% c(9L, 10L, 13L, 32L))
  ws <- rawToChar(b[seq_along(b) > max(c(0L, text))])
  ## the first line break ends the last line of text and each later one a blank line; spaces after
  ## the last line break are one more blank line
  breaks <- lengths(regmatches(ws, gregexpr("\r\n|\n|\r", ws)))
  rest <- sub("^.*(\r\n|\n|\r)", "", ws)
  trail <- max(breaks - 1L, 0L) + (breaks > 0L && nzchar(rest))
  list(lead = lead - 1L, trail = as.integer(trail))
}

## ForC Succession keywords, in the order its parser reads them (Extension-ForCS-Succession@ca3d760,
## src/utility/InputParameterParser.cs): each ends the table before it.
.FORCS_SECTIONS <- c(
  "ForCSClimateFile",
  "InitialCommunities",
  "InitialCommunitiesMap",
  "DisturbanceMatrixFile",
  "SnagFile",
  "SpinupMortalityFraction",
  "ForCSOutput",
  "ForCSMapControl",
  "MapOutputInterval",
  "SpinUp",
  "SpinUpReturnIntervals",
  "SpinUpLastDisturbanceMap",
  "AvailableLightBiomass",
  "LightEstablishmentTable",
  "SpeciesParameters",
  "DOMPools",
  "EcoSppDOMParameters",
  "ForCSProportions",
  "ANPPTimeSeries",
  "MaxBiomassTimeSeries",
  "EstablishProbabilities",
  "RootDynamics"
)

## The value columns of the four ForCS CSV tables, read by name with Convert.ToInt32 or ToDouble
## (InputParameterParser.cs:486-662), with the ranges the parser and ANPP.cs enforce.
.FORCS_CSV_COLUMNS <- list(
  EcoSppDOMParameters = data.frame(
    column = c("DOMPool", "DecayRate", "AmountT0", "Q10"),
    type = c("int", "num", "num", "num"),
    lo = c(1, 0, 0, 1),
    hi = c(10, 1, Inf, 5),
    required = TRUE
  ),
  ANPPTimeSeries = data.frame(
    column = c("Year", "ANPP", "ANPP-Std"),
    type = c("int", "num", "num"),
    lo = c(-Inf, 0, 0),
    hi = Inf,
    required = TRUE
  ),
  MaxBiomassTimeSeries = data.frame(
    column = c("Year", "MaxBiomass"),
    type = c("int", "num"),
    lo = c(-Inf, 0),
    hi = Inf,
    required = TRUE
  ),
  EstablishProbabilities = data.frame(
    column = c("Year", "Probability"),
    type = c("int", "num"),
    lo = 0,
    hi = c(Inf, 1),
    required = TRUE
  )
)

## ForC Succession inputs against the core species and ecoregion files. ForCS counts rows to decide
## whether a table is complete, so a repeated row can hide a missing one, and a table that covers
## only some ecoregions or species either stops the run or leaves values at their defaults with no
## message; each check below says which.
.landis_check_forc_succession <- function(path, cfg, species_file, eco_file) {
  file <- fs::path(path, cfg)
  have <- function(f) !is.na(f) && fs::file_exists(f)
  if (!have(species_file) || !have(eco_file)) {
    return(character(0))
  }
  species <- .landis_species_codes(species_file)
  longevity <- .landis_species_longevity(species_file)
  eco <- .landis_ecoregion_table(eco_file)
  active <- names(eco)[eco]
  section <- function(header) .landis_config_section(file, header, .FORCS_SECTIONS)
  dups <- function(x) unique(x[duplicated(x)])
  pairs <- function() {
    g <- expand.grid(e = active, s = species, stringsAsFactors = FALSE)
    paste(g$e, g$s)
  }
  out <- character(0)
  report <- function(table, p, more = character(0)) {
    out <<- c(out, paste0(cfg, " [", table, "]: ", c(more, p$messages()), recycle0 = TRUE))
  }
  known <- function(p, ec, sp) {
    p$add(!unique(ec) %in% names(eco), "ecoregion not in the ecoregions file", unique(ec))
    p$add(!unique(sp) %in% species, "species not in the core species file", unique(sp))
  }

  ## AvailableLightBiomass: its first row names active ecoregions, each once (:856-869), and an
  ## active ecoregion with no column stops the run at its first cohort (PlugIn.cs:428-433).
  alb <- section("AvailableLightBiomass")
  if (length(alb) > 0L) {
    hdr <- alb[[1L]]
    p <- .landisProblems()
    p$add(!hdr %in% names(eco), "not in the ecoregions file", hdr)
    p$add(hdr %in% names(eco) & !hdr %in% active, "inactive ecoregion", hdr)
    p$add(rep(TRUE, length(dups(hdr))), "ecoregion named twice", dups(hdr))
    p$add(!active %in% hdr, "no column for active ecoregion", active)
    report("AvailableLightBiomass", p)
  }

  ## SpeciesParameters: core species, one row each and none missing (:367-425, :792-806). ForCS only
  ## prints a line when MerchMinAge is above the species' longevity (InputParameters.cs:558-559).
  sp <- section("SpeciesParameters")
  if (length(sp) > 0L) {
    code <- vapply(sp, `[[`, "", 1L)
    p <- .landisProblems()
    p$add(!code %in% species, "not in the core species file", code)
    p$add(rep(TRUE, length(dups(code))), "species listed twice", dups(code))
    p$add(!species %in% code, "core species with no row", species)
    report("SpeciesParameters", p)
    age <- suppressWarnings(as.numeric(vapply(sp, function(x) x[4L], "")))
    lon <- unname(longevity[code])
    late <- !is.na(age) & !is.na(lon) & age > lon
    if (any(late)) {
      warning(
        cfg,
        " [SpeciesParameters]: MerchMinAge above the species' longevity, so no stems become ",
        "merchantable: ",
        paste0(code[late], " (", age[late], " > ", lon[late], ")", collapse = ", "),
        call. = FALSE
      )
    }
  }

  ## The four CSV tables. EcoSppDOMParameters needs a row for every active ecoregion, species and
  ## pool (:486-507); the time series a Year 0 row for every active ecoregion and species (:574-583,
  ## :618-627), and EstablishProbabilities one too, or a pair keeps the previous pair's probability
  ## (SpeciesData.cs:207-211).
  for (table in names(.FORCS_CSV_COLUMNS)) {
    df <- .landis_read_csv(path, landis_directive(file, table))
    if (is.null(df)) {
      next
    }
    chk <- .landis_check_csv_columns(df, .FORCS_CSV_COLUMNS[[table]], "Species")
    p <- .landisProblems()
    ec <- .landis_csv_column(df, "Ecoregion")
    sp <- .landis_csv_column(df, "Species")
    p$add(is.null(ec), "columns missing", "Ecoregion")
    unknown <- setdiff(chk$unknown, "Ecoregion")
    if (length(unknown) > 0L) {
      warning(
        cfg,
        " [",
        table,
        "]: columns ForC Succession does not read: ",
        paste(unknown, collapse = ", "),
        call. = FALSE
      )
    }
    if (!is.null(ec) && !is.null(sp)) {
      ec <- trimws(ec)
      sp <- trimws(sp)
      known(p, ec, sp)
      if (table == "EcoSppDOMParameters") {
        pool <- suppressWarnings(as.numeric(trimws(.landis_csv_column(df, "DOMPool") %||% "")))
        g <- expand.grid(e = active, s = species, d = 1:10, stringsAsFactors = FALSE)
        got <- paste(ec, sp, "pool", pool)
        p$add(rep(TRUE, length(dups(got))), "listed twice", dups(got))
        p$add(
          !paste(g$e, g$s, "pool", g$d) %in% got,
          "active ecoregion, species and pool with no row",
          paste(g$e, g$s, "pool", g$d)
        )
      } else {
        year <- suppressWarnings(as.numeric(trimws(.landis_csv_column(df, "Year") %||% "")))
        got <- paste(ec, sp)[!is.na(year) & year == 0]
        p$add(!pairs() %in% got, "active ecoregion and species with no Year 0 row", pairs())
      }
    }
    report(table, p, chk$problems)
  }

  ## RootDynamics: a MinABio 0 row for every active ecoregion and species (:665-710).
  rd <- section("RootDynamics")
  if (length(rd) > 0L) {
    ec <- vapply(rd, `[[`, "", 1L)
    sp <- vapply(rd, function(x) x[2L], "")
    zero <- suppressWarnings(as.numeric(vapply(rd, function(x) x[3L], ""))) == 0
    p <- .landisProblems()
    known(p, ec, sp)
    p$add(
      !pairs() %in% paste(ec, sp)[zero %in% TRUE],
      "active ecoregion and species with no MinABio 0 row",
      pairs()
    )
    report("RootDynamics", p)
  }

  ## The climate file: known ecoregions (InputClimateParser.cs:87-94), and a Year 0 row for each
  ## active one, or it keeps no temperature, with no message (EcoregionData.cs:182-213).
  clim <- landis_directive(file, "ForCSClimateFile")
  if (!is.na(clim) && fs::file_exists(fs::path(path, clim))) {
    ct <- .landis_config_section(fs::path(path, clim), "ClimateTable")
    ec <- vapply(ct, function(x) x[2L], "")
    year <- suppressWarnings(as.numeric(vapply(ct, `[[`, "", 1L)))
    p <- .landisProblems()
    p$add(!unique(ec) %in% names(eco), "ecoregion not in the ecoregions file", unique(ec))
    p$add(!active %in% ec[year %in% 0], "active ecoregion with no Year 0 row", active)
    report(paste("ForCSClimateFile", clim), p)
  }

  ## The snag file: core species (InputSnagParser.cs:80-82).
  snag <- landis_directive(file, "SnagFile")
  if (!is.na(snag) && fs::file_exists(fs::path(path, snag))) {
    sp <- vapply(.landis_config_section(fs::path(path, snag), "SnagData"), `[[`, "", 1L)
    p <- .landisProblems()
    p$add(!unique(sp) %in% species, "not in the core species file", unique(sp))
    report(paste("SnagFile", snag), p)
  }

  out
}

## Value ranges PnET-Succession enforces on its litter and woody-debris maps, after casting each value
## to int (Extension-PnET-Succession a1b02ac, src/MapReader.cs:17-20, 35-38, 59-62).
.PNET_MAP_RANGES <- data.frame(
  key = c("LitterMap", "WoodyDebrisMap"),
  lo = 0,
  hi = c(5176.124, 95007.64),
  open = FALSE,
  whole = TRUE
)

## PnET-Succession inputs against the core species and ecoregion files, the maps and the years of the
## run (Extension-PnET-Succession a1b02ac, Library-PnET-Cohort b45008f). The parameter files go
## through check_pnet_parameters() first, since a hand-edited or patched file has not been checked.
## `exts` names the scenario's extensions by config file, as .landis_check_extensions() has them.
.landis_check_pnet_succession <- function(
  path,
  cfg,
  scenario,
  species_file,
  eco_file,
  eco_map,
  exts = NULL
) {
  file <- fs::path(path, cfg)
  have <- function(f) !is.na(f) && fs::file_exists(f)
  given <- function(key) landis_directive(file, key)
  at <- function(key) {
    v <- given(key)
    if (is.na(v)) NA_character_ else fs::path(path, v)
  }
  read <- function(f) if (have(f)) tryCatch(read_pnet_parameters(f), error = function(e) NULL)
  num <- function(x) format(x, scientific = FALSE, trim = TRUE)
  dups <- function(x) unique(x[duplicated(x)])
  out <- character(0)
  report <- function(where, p) {
    out <<- c(out, paste0(cfg, " [", where, "]: ", p$messages(), recycle0 = TRUE))
  }
  climate_config <- !is.na(given("ClimateConfigFile"))

  ## the parameter files together
  f <- lapply(
    c(
      species = "PnETSpeciesParameters",
      generic = "PnETGenericParameters",
      eco = "EcoregionParameters"
    ),
    function(k) if (have(at(k))) at(k)
  )
  err <- tryCatch(
    {
      check_pnet_parameters(file, f$species, f$generic, f$eco, climate_config)
      NULL
    },
    error = conditionMessage
  )
  if (!is.null(err)) {
    out <- c(out, paste0(cfg, ": ", err))
  }

  if (!have(species_file) || !have(eco_file)) {
    return(out)
  }
  species <- .landis_species_codes(species_file)
  eco <- .landis_ecoregion_table(eco_file)
  active <- names(eco)[eco]
  main <- read(file)
  spp <- read(at("PnETSpeciesParameters"))
  gen <- read(at("PnETGenericParameters"))
  ecop <- read(at("EcoregionParameters"))
  ## a name and value parameter from the main or generic file
  single <- function(key) {
    for (x in list(main, gen)) {
      i <- which(tolower(x$table$name) == tolower(key))
      if (length(i) > 0L) {
        return(x$table$value[[i[[1L]]]])
      }
    }
    NA_character_
  }

  ## Row labels are matched to names ignoring case, then each value is looked up as written; a
  ## one-row table applies to all (PlugIn.cs:118-131; Parameter.cs:159-212;
  ## ParameterTableParser.cs:122-147).
  labels <- function(x, key, known, needed, file_what, all_what, needed_what) {
    where <- paste(key, given(key))
    rows <- as.character(x$table[[1L]])
    p <- .landisProblems()
    p$add(!tolower(rows) %in% tolower(known), paste("not in the", file_what), rows)
    p$add(rep(TRUE, length(dups(rows))), "listed twice", dups(rows))
    if (length(rows) != 1L) {
      p$add(!needed %in% rows, paste(needed_what, "with no row, in matching case"), needed)
    } else if (length(needed) > 1L) {
      warning(
        cfg,
        " [",
        where,
        "]: ",
        given(key),
        " has one row, which PnET-Succession applies to all ",
        length(needed),
        " ",
        all_what,
        call. = FALSE
      )
    }
    report(where, p)
  }
  if (!is.null(spp)) {
    labels(
      spp,
      "PnETSpeciesParameters",
      species,
      species,
      "core species file",
      "species",
      "core species"
    )
  }
  if (!is.null(ecop)) {
    labels(
      ecop,
      "EcoregionParameters",
      names(eco),
      active,
      "ecoregions file",
      "active ecoregions",
      "active ecoregions"
    )
  }

  ## SoilType names a soil code of the Saxton and Rawls table in use, case included; a table given
  ## replaces the default one (PlugIn.cs:137-147; PressureHeadSaxton_Rawls.cs:100-124).
  j <- which(tolower(names(ecop$table)) == "soiltype")
  if (length(j) > 0L) {
    sr <- given("SaxtonAndRawlsParameters")
    codes <- if (is.na(sr)) {
      defaultPnETSaxtonRawls()$SoilCode
    } else {
      read(at("SaxtonAndRawlsParameters"))$table[[1L]]
    }
    rows <- as.character(ecop$table[[1L]])
    soil <- as.character(ecop$table[[j[[1L]]]])
    if (!is.null(codes)) {
      p <- .landisProblems()
      p$add(
        (rows %in% active | length(rows) == 1L) & !soil %in% codes,
        paste0(
          "SoilType is not a SoilCode of ",
          if (is.na(sr)) "the default Saxton and Rawls table" else sr,
          ", in matching case"
        ),
        rows,
        soil
      )
      report(paste("EcoregionParameters", given("EcoregionParameters")), p)
    }
  }

  ## Climate files, unless the climate library is used: each active ecoregion's is read at start-up,
  ## inactive ones skipped (ObservedClimate.cs:107-118), and every month read needs a row, the first
  ## that matches being used (:129-165). Spin-up reads from StartYear - (oldest cohort - 1), the
  ## oldest cohort on each site (SiteCohorts.cs:1110-1142); a DateTime year below 1 is not possible.
  ## A succession step at time t reads Timestep years from StartYear + t - Timestep
  ## (PlugIn.cs:544-545).
  if (!climate_config) {
    ## the climate file of each active ecoregion
    cf <- stats::setNames(rep(NA_character_, length(active)), active)
    one <- .pnetClimateFileNames(list(main, gen))
    if (length(one) > 0L) {
      cf[] <- one[[1L]]
    }
    j <- which(tolower(names(ecop$table)) == "climatefilename")
    if (length(j) > 0L) {
      rows <- as.character(ecop$table[[1L]])
      v <- as.character(ecop$table[[j[[1L]]]])
      cf[] <- if (length(rows) == 1L) v else v[match(active, rows)]
    }
    named <- unique(cf[!is.na(cf)])
    absent <- named[!fs::file_exists(fs::path(path, named))]
    p <- .landisProblems()
    p$add(rep(TRUE, length(absent)), "climate files not found", absent)
    report("ClimateFileName", p)
    clim <- lapply(stats::setNames(nm = named), function(x) {
      if (have(fs::path(path, x))) .landis_pnet_climate(fs::path(path, x))
    })

    step <- suppressWarnings(as.numeric(given("Timestep")))
    start <- suppressWarnings(as.numeric(given("StartYear")))
    duration <- suppressWarnings(as.numeric(landis_directive(scenario, "Duration")))
    age <- .landis_pnet_oldest(
      at("InitialCommunities"),
      at("InitialCommunitiesMap"),
      eco_file,
      eco_map,
      species_file,
      step,
      identical(tolower(single("InitialCommunitiesSpinup")), "nospinup")
    )[active]
    top <- function(a) if (any(!is.na(a))) max(a, na.rm = TRUE) else NA_real_
    oldest <- top(age)
    span <- list()

    if (!is.na(oldest) && !is.na(start) && start < oldest) {
      out <- c(
        out,
        paste0(
          cfg,
          " [StartYear]: ",
          num(start),
          " is below the oldest initial cohort age, ",
          num(oldest),
          ", so spin-up would start before year 1"
        )
      )
    } else if (!is.na(start) && !is.na(step) && !is.na(duration) && step > 0) {
      last <- max(start, start + floor(duration / step) * step - 1)
      ## The extensions that may disturb: all but the output ones, by name. A disturbance step
      ## between succession steps grows only the sites it disturbed (Library-Succession f554d8d,
      ## ExtensionBase.cs:116-131), which can read months no succession step reads.
      others <- exts[!is.na(exts) & names(exts) != cfg & !grepl("output", exts, ignore.case = TRUE)]
      td <- vapply(
        names(others),
        function(f) suppressWarnings(as.numeric(landis_directive(fs::path(path, f), "Timestep"))),
        numeric(1)
      )
      td[is.na(td)] <- 1 ## an extension with no Timestep line: assume every year
      maybe <- .landis_pnet_disturbance_years(start, step, duration, td)
      for (x in names(clim)) {
        cl <- clim[[x]]
        if (is.null(cl)) {
          next
        }
        a <- top(age[names(cf)[cf %in% x]])
        first <- if (!is.na(a) && a > 1) start - (a - 1) else start
        years <- seq(first, last)
        need <- expand.grid(month = 1:12, year = sort(union(years, maybe)))
        span[[x]] <- range(need$year)
        hits <- vapply(
          seq_len(nrow(need)),
          function(i) {
            sum(
              cl$month == need$month[[i]] & cl$lo <= need$year[[i]] & need$year[[i]] <= cl$hi,
              na.rm = TRUE
            )
          },
          integer(1)
        )
        id <- sprintf("%d-%02d", as.integer(need$year), need$month)
        sure <- need$year %in% years
        p <- .landisProblems()
        p$add(
          hits == 0L & sure,
          sprintf("months with no climate row (spin-up from %s, run to %s)", num(first), num(last)),
          id
        )
        report(paste("ClimateFileName", x), p)
        w <- .landisProblems()
        w$add(
          hits == 0L & !sure,
          paste(
            "months with no climate row that PnET-Succession reads only if a disturbance regrows",
            "a site then"
          ),
          id
        )
        w$add(hits > 1L, "rows overlap, and PnET-Succession uses the first that matches", id)
        for (m in w$messages()) {
          warning(cfg, " [ClimateFileName ", x, "]: ", m, call. = FALSE)
        }
      }
    }

    ## ozone above 0 in a year read needs an O3StomataSens for every species (Cohort.cs:1324-1343)
    oz <- names(clim)[vapply(
      names(clim),
      function(x) {
        cl <- clim[[x]]
        if (is.null(cl) || length(cl$o3) == 0L) {
          return(FALSE)
        }
        used <- if (is.null(span[[x]])) {
          TRUE
        } else {
          cl$hi >= span[[x]][[1L]] & cl$lo <= span[[x]][[2L]]
        }
        any(cl$o3 > 0 & used, na.rm = TRUE)
      },
      logical(1)
    )]
    if (length(oz) > 0L && !is.null(spp)) {
      rows <- as.character(spp$table[[1L]])
      v <- .pnetSpeciesValue(spp, gen, "O3StomataSens")
      v <- if (length(rows) == 1L) rep(v, length(species)) else v[match(species, rows)]
      p <- .landisProblems()
      p$add(
        !v %in% .pnetO3StomataSens,
        paste(
          paste(oz, collapse = ", "),
          "has ozone, so each species needs",
          .pnetOr(.pnetO3StomataSens)
        ),
        species,
        v
      )
      report("O3StomataSens", p)
    }
  }

  ## Output sites (AssignOutputFiles.cs:80-129): placed by MapCoordinatesX and MapCoordinatesY when
  ## both are columns, else by Row and Column, the headers matched in case; names are matched
  ## ignoring case (Library-PnET-Cohort ParameterTableParser.cs:67). Each must be an active cell,
  ## one site to a cell.
  sites <- read(at("PNEToutputsites"))
  if (!is.null(sites)) {
    where <- paste("PNEToutputsites", given("PNEToutputsites"))
    st <- sites$table
    site <- as.character(st[[1L]])
    has <- function(k) all(k %in% names(st))
    colv <- function(k) suppressWarnings(as.numeric(st[[k]]))
    twice <- unique(site[duplicated(tolower(site))])
    p <- .landisProblems()
    p$add(rep(TRUE, length(twice)), "site names listed twice, ignoring case", twice)
    map <- has(c("MapCoordinatesX", "MapCoordinatesY"))
    if (!has(if (map) c("MapCoordinatesMaxX", "MapCoordinatesMaxY") else c("Row", "Column"))) {
      out <- c(
        out,
        paste0(
          cfg,
          " [",
          where,
          "]: needs columns Row and Column, or MapCoordinatesX, MapCoordinatesY, ",
          "MapCoordinatesMaxX and MapCoordinatesMaxY, in matching case"
        )
      )
    } else if (have(eco_map)) {
      ev <- .landis_raw_values(eco_map)
      d <- tryCatch(dim(terra::rast(as.character(eco_map))), error = function(e) NULL)
      cell <- suppressWarnings(as.numeric(landis_directive(scenario, "CellLength")))
      row <- column <- NULL
      if (!map) {
        row <- colv("Row")
        column <- colv("Column")
      } else if (!is.null(d) && !is.na(cell)) {
        xy <- lapply(c(x = "X", y = "Y", mx = "MaxX", my = "MaxY"), function(k) {
          colv(paste0("MapCoordinates", k))
        })
        p$add(
          xy$x >= xy$mx | xy$y >= xy$my,
          "MapCoordinatesX and MapCoordinatesY must be below their maxima",
          site
        )
        column <- trunc(d[[2L]] + xy$x / cell - xy$mx / cell) + 1
        row <- trunc(abs(xy$my - xy$y) / cell + 1)
      }
      if (!is.null(ev) && !is.null(d) && !is.null(row)) {
        nr <- d[[1L]]
        nc <- d[[2L]]
        at_cell <- paste0("row ", row, ", column ", column)
        inside <- !is.na(row) & !is.na(column) & row >= 1 & row <= nr & column >= 1 & column <= nc
        idx <- ifelse(inside, (row - 1) * nc + column, NA)
        on <- inside & ev[idx] %in% .landis_active_codes(eco_file)
        groups <- split(site[on], at_cell[on])
        groups <- groups[lengths(groups) > 1L]
        p$add(!inside, sprintf("outside the %d x %d map", nr, nc), site, at_cell)
        p$add(inside & !on, "not an active cell", site, at_cell)
        p$add(
          rep(TRUE, length(groups)),
          "sites on one cell, which PnET-Succession refuses",
          paste0(vapply(groups, paste, "", collapse = ", "), " (", names(groups), ")")
        )
      }
    }
    report(where, p)
  }

  ## litter and woody-debris maps
  c(out, .landis_check_soil_maps(path, cfg, eco_file, eco_map, .PNET_MAP_RANGES, wp_at_fc = FALSE))
}

## Rows of a PnET-Succession climate file (ObservedClimate.cs:206-260) as the first and last year
## each covers (a year or an `a-b` range), its month and its ozone (empty without an O3 column).
## NULL without a Year or Month column.
.landis_pnet_climate <- function(file) {
  lines <- readLines(file, warn = FALSE)
  tok <- strsplit(trimws(lines[nzchar(trimws(lines))]), "[[:space:]]+")
  if (length(tok) < 2L) {
    return(NULL)
  }
  hdr <- tolower(tok[[1L]])
  rows <- tok[-1L]
  get <- function(k) {
    i <- match(k, hdr)
    vapply(rows, function(r) if (!is.na(i) && length(r) >= i) r[[i]] else NA_character_, "")
  }
  if (!all(c("year", "month") %in% hdr)) {
    return(NULL)
  }
  ends <- strsplit(get("year"), "-", fixed = TRUE)
  list(
    lo = suppressWarnings(as.numeric(vapply(ends, `[`, "", 1L))),
    hi = suppressWarnings(as.numeric(vapply(ends, function(e) e[[length(e)]], ""))),
    month = suppressWarnings(as.numeric(get("month"))),
    o3 = if ("o3" %in% hdr) suppressWarnings(as.numeric(get("o3"))) else numeric(0)
  )
}

## Age of the oldest initial cohort PnET-Succession spins up on the active sites of each ecoregion,
## named by ecoregion: NA for every ecoregion when the communities or maps cannot be read or differ
## in size, 0 for one with none. An age above the species' longevity in `species_file` is read as
## that longevity less the succession time step `step` (Library-Initial-Community 5dc6dd2,
## DatasetParser.cs:125-129). With `nospinup`, a community with a cohort of biomass above 0 is not
## spun up (SiteCohorts.cs:379-405), so its cohorts are left out.
.landis_pnet_oldest <- function(
  ic_csv,
  ic_map,
  eco_file,
  eco_map,
  species_file = NA,
  step = NA,
  nospinup = FALSE
) {
  rows <- .landis_ecoregion_rows(eco_file)
  name <- vapply(rows, `[[`, "", 3L)
  code <- .landis_map_code(vapply(rows, `[[`, "", 2L))
  age <- stats::setNames(rep(NA_real_, length(name)), name)
  ok <- function(f) !is.na(f) && fs::file_exists(f)
  if (!ok(ic_csv) || !ok(ic_map) || !ok(eco_map)) {
    return(age)
  }
  ic <- tryCatch(
    {
      hdr <- names(data.table::fread(ic_csv, nrows = 0L, showProgress = FALSE))
      sel <- intersect(c("MapCode", "SpeciesName", "CohortAge", "CohortBiomass"), hdr)
      data.table::fread(ic_csv, select = sel, showProgress = FALSE)
    },
    error = function(e) NULL
  )
  icv <- .landis_raw_values(ic_map)
  ev <- .landis_raw_values(eco_map)
  if (
    is.null(ic) || !all(c("MapCode", "CohortAge") %in% names(ic)) || is.null(icv) || is.null(ev)
  ) {
    return(age)
  }
  if (length(icv) != length(ev)) {
    return(age)
  }
  a_all <- suppressWarnings(as.numeric(ic$CohortAge))
  if (!is.na(species_file) && fs::file_exists(species_file) && "SpeciesName" %in% names(ic)) {
    lon <- unname(.landis_species_longevity(species_file)[as.character(ic$SpeciesName)])
    cap <- !is.na(step) & !is.na(lon) & !is.na(a_all) & a_all > lon
    a_all[cap] <- lon[cap] - step
  }
  keep <- rep(TRUE, nrow(ic))
  if (isTRUE(nospinup) && "CohortBiomass" %in% names(ic)) {
    b <- suppressWarnings(as.numeric(ic$CohortBiomass))
    keep <- !ic$MapCode %in% unique(ic$MapCode[!is.na(b) & b > 0])
  }
  for (i in seq_along(name)) {
    a <- a_all[keep & ic$MapCode %in% unique(icv[!is.na(ev) & ev == code[[i]]])]
    a <- a[!is.na(a)]
    age[[i]] <- if (length(a) > 0L) max(a) else 0
  }
  age
}

## Years whose climate PnET-Succession may read in a disturbance step between succession steps: one
## at time t grows each site it disturbed from StartYear + t - Timestep, for t less the time of the
## site's last step years (PlugIn.cs:544-545), most when that was the last succession step. `td`
## holds the time steps of the extensions that may disturb; the core runs one at each multiple of
## its time step (Library-Core 6da4194, src/Implementation/main/Model.cs:378-410, 637-640).
.landis_pnet_disturbance_years <- function(start, step, duration, td) {
  td <- td[!is.na(td) & td > 0 & td <= duration]
  if (length(td) == 0L) {
    return(numeric(0))
  }
  t <- unique(unlist(lapply(td, function(d) seq(d, duration, by = d))))
  t <- t[t %% step != 0]
  prev <- floor(t / step) * step
  years <- unlist(Map(seq, start + t - step, start + 2 * t - step - prev - 1))
  sort(unique(years[years >= 1]))
}

## The columns each fire extension reads from its Species_CSV_File: FireTolerance with
## Convert.ToInt32 (Dynamic-Fire-System InputParameterParser.cs:65, Base-Fire :63), AgeDBH and
## MaximumBarkThickness with Convert.ToDouble (Social-Climate-Fire :68-75). prepSpeciesData(type =
## "fire") writes whichever of the three a table has, so the others are not reported as unread.
.LANDIS_FIRE_SPECIES_COLUMNS <- list(
  "Dynamic Fire System" = data.frame(
    column = "FireTolerance",
    type = "int",
    lo = -Inf,
    hi = Inf,
    required = TRUE
  ),
  "Original Fire" = data.frame(
    column = "FireTolerance",
    type = "int",
    lo = -Inf,
    hi = Inf,
    required = TRUE
  ),
  "Social Climate Fire" = data.frame(
    column = c("AgeDBH", "MaximumBarkThickness"),
    type = "num",
    lo = 0,
    hi = Inf,
    required = TRUE
  )
)

## The Species_CSV_File of fire extension `ext` (configured in `cfg`) against the core species file.
## A core species it leaves out gets values of 0 with no message, and the run goes on, so that warns.
.landis_check_fire_species <- function(path, cfg, ext, species_file) {
  species <- if (!is.na(species_file) && fs::file_exists(species_file)) {
    .landis_species_codes(species_file)
  } else {
    character(0)
  }
  .landis_check_species_csv(
    path,
    cfg,
    .LANDIS_FIRE_SPECIES_COLUMNS[[ext]],
    species,
    ext,
    directive = "Species_CSV_File",
    unlisted = "warn",
    ignore = c("FireTolerance", "AgeDBH", "MaximumBarkThickness")
  )$problems
}

## Dynamic Fire's FireSizes rows as written, as a data.frame: the lines between BuildUpIndex (and the
## optional WeatherRandomizer) and InitialFireEcoregionsMap, 16 fields each
## (InputParameterParser.cs:96-199). A row of another length stops the parser (ReadValue, and
## CheckNoDataAfter at :192), and the problem message is returned instead. A row with a `<<` comment
## cannot be counted, so the table is not read and the result is character(0).
.landis_dynamic_fire_sizes <- function(file) {
  rows <- .landis_config_section(file, "BuildUpIndex", "InitialFireEcoregionsMap")
  rows <- Filter(function(x) x[[1L]] != "WeatherRandomizer", rows)
  if (any(vapply(rows, function(x) any(startsWith(x, "<<")), logical(1)))) {
    return(character(0))
  }
  n <- lengths(rows)
  p <- .landisProblems()
  p$add(
    n != 16L,
    "rows without 16 values, which Dynamic Fire stops on",
    sprintf("row %d", seq_along(rows)),
    sprintf("%d values", n)
  )
  if (length(p$messages()) > 0L) {
    return(p$messages())
  }
  m <- matrix(as.character(unlist(rows)), ncol = 16L, byrow = TRUE)
  df <- as.data.frame(suppressWarnings(matrix(as.numeric(m), nrow = nrow(m), ncol = 16L)))
  names(df) <- names(prepFireSizesTable())
  df$EcoName <- m[, 2L]
  df
}

## The distinct codes of fire map `file` on the cells active in ecoregion mask `em`, 0 included, as
## the fire extensions read a code on every active cell (Dynamic Fire and Original Fire
## FireRegions.cs:36-52). Without `em`, the non-zero codes of the map. NULL when the map cannot be
## read or does not match `em`.
.landis_fire_codes <- function(file, em) {
  r <- tryCatch(read_landis_raster(file), error = function(e) NULL)
  if (is.null(r)) {
    return(NULL)
  }
  v <- terra::values(r, mat = FALSE)
  v[is.na(v)] <- 0
  active <- if (is.null(em)) v != 0 else em$mask
  if (length(active) != length(v)) {
    return(NULL)
  }
  sort(unique(v[active]))
}

## The Year and FileName rows of dynamic table `header` in config `file`, which runs to the first
## keyword in `until`, as a data.frame (zero rows without the table).
.landis_dynamic_files <- function(file, header, until) {
  rows <- Filter(function(x) length(x) >= 2L, .landis_config_section(file, header, until))
  data.frame(
    Year = suppressWarnings(as.numeric(vapply(rows, `[[`, "", 1L))),
    FileName = vapply(rows, `[[`, "", 2L)
  )
}

## The files of dynamic table `tbl` (from .landis_dynamic_files()) that extension `ext`, configured
## in `file`, reads. Each is swapped in only when its Year equals the current time at one of the
## extension's time steps (Dynamic-Fire-System PlugIn.cs:178-199, Base-Fire PlugIn.cs:92-99), so a
## Year that is not a multiple of Timestep, or beyond the scenario's Duration, is never read; that
## warns.
.landis_dynamic_reached <- function(tbl, cfg, file, scenario, header, ext) {
  if (nrow(tbl) == 0L) {
    return(character(0))
  }
  step <- suppressWarnings(as.numeric(landis_directive(file, "Timestep")))
  duration <- suppressWarnings(as.numeric(landis_directive(scenario, "Duration")))
  never <- (!is.na(step) & step > 0 & tbl$Year %% step != 0) |
    (!is.na(duration) & tbl$Year > duration)
  never <- !is.na(never) & never
  if (any(never)) {
    warning(
      cfg,
      " [",
      header,
      "]: years ",
      ext,
      " never reaches (Timestep ",
      step,
      ", Duration ",
      duration,
      "), so their files are never read: ",
      paste(tbl$Year[never], collapse = ", "),
      call. = FALSE
    )
  }
  tbl$FileName[!never]
}

## The slope, azimuth and soil maps of fire extension `ext`, configured in `cfg`, on the cells
## active in ecoregion mask `em`, with the values LANDIS-II reads (.landis_raw_values(), the NoData
## flag ignored). `maps` is a data.frame of directive, lo, hi, what (the values out of range, for the
## message), says (the parser's message) and nan: what a NaN cell does, for a map read as doubles,
## whose `< 0` check NaN passes; NA where NaN is not checked.
.landis_check_topography <- function(path, cfg, em, maps, ext) {
  file <- fs::path(path, cfg)
  out <- character(0)
  for (i in seq_len(nrow(maps))) {
    directive <- maps$directive[[i]]
    m <- landis_directive(file, directive)
    if (is.na(m) || !fs::file_exists(fs::path(path, m))) {
      next
    }
    v <- .landis_raw_values(fs::path(path, m))
    if (is.null(v)) {
      next
    }
    active <- !is.null(em) && length(em$mask) == length(v)
    if (active) {
      v <- v[em$mask]
    }
    bad <- sort(unique(v[!is.na(v) & (v < maps$lo[[i]] | v > maps$hi[[i]])]))
    p <- .landisProblems()
    p$add(
      rep(TRUE, length(bad)),
      sprintf("%s on active cells (%s stops with \"%s\")", maps$what[[i]], ext, maps$says[[i]]),
      bad
    )
    msgs <- p$messages()
    if (active && !is.na(maps$nan[[i]]) && anyNA(v)) {
      msgs <- c(
        msgs,
        sprintf(
          "NaN on %d active cell(s), which passes %s's check and %s",
          sum(is.na(v)),
          ext,
          maps$nan[[i]]
        )
      )
    }
    out <- c(out, paste0(cfg, " [", directive, "]: ", msgs, recycle0 = TRUE))
  }
  out
}

## Dynamic Fire reads its slope and azimuth maps as short integers and stops on a slope below 0 or an
## azimuth outside 0 to 360 (Topography.cs:15-86).
.LANDIS_DYNAMIC_FIRE_TOPOGRAPHY <- data.frame(
  directive = c("GroundSlopeFile", "UphillSlopeAzimuthMap"),
  lo = 0,
  hi = c(Inf, 360),
  what = c("values below 0", "values outside 0 to 360"),
  says = c("Ground Slope invalid map code", "Uphill slope azimuth invalid map code"),
  nan = NA_character_
)

## Social Climate Fire stops on a slope or clay value below 0 (both with the slope's message) or an
## azimuth outside 0 to 360 (TopographySoils.cs:13-134). It reads clay as a double, so a NaN cell
## passes, and the site mortality it computes from clay is then NaN (FireEvent.cs:296-336).
.LANDIS_SCF_TOPOGRAPHY <- data.frame(
  directive = c("GroundSlopeMap", "UphillSlopeAzimuthMap", "ClayMap"),
  lo = 0,
  hi = c(Inf, 360, Inf),
  what = c("values below 0", "values outside 0 to 360", "values below 0"),
  says = c(
    "Ground Slope invalid map code",
    "Uphill slope azimuth invalid map code (<0 or >360)",
    "Ground Slope invalid map code"
  ),
  nan = c(NA, NA, "makes its site mortality NaN")
)

## The mask of the scenario's EcoregionsMap among `masks` (from .landis_cell_mask()), by the
## references `refs`; NULL without one.
.landis_eco_mask <- function(refs, masks) {
  f <- refs$abs[refs$directive == "EcoregionsMap"]
  if (length(f) > 0L) masks[[f[[1L]]]] else NULL
}

## The values of map `m` (a path relative to `path`) on the cells active in ecoregion mask `em`, as
## LANDIS-II reads them, NaN dropped. NULL when the map is not there, cannot be read, or does not
## match `em`.
.landis_active_values <- function(path, m, em) {
  if (is.na(m) || is.null(em) || !fs::file_exists(fs::path(path, m))) {
    return(NULL)
  }
  v <- .landis_raw_values(fs::path(path, m))
  if (is.null(v) || length(v) != length(em$mask)) {
    return(NULL)
  }
  v <- v[em$mask]
  v[!is.na(v)]
}

## Warns, with prefix `at`, when the weights of Social Climate Fire ignition map `m` on active cells
## are all below 1 and some above 0. It reads a weight as (int) of the cell value (MapUtility.cs:
## 26-60) and draws ignitions only from sites whose weight is above 0 (PlugIn.cs:859-872), so a
## probability surface starts no `word` fires, with no message. A map of zeros switches the type off
## and does not warn.
.landis_scf_weights <- function(path, m, em, at, word) {
  v <- .landis_active_values(path, m, em)
  top <- if (length(v) > 0L) max(v) else 0
  if (top > 0 && top < 1) {
    warning(
      at,
      "weights on active cells are all below 1 (at most ",
      signif(top, 3L),
      "), and Social Climate Fire truncates them to whole numbers, so no ",
      word,
      " fires start",
      call. = FALSE
    )
  }
  invisible(NULL)
}

## Warns, with prefix `at`, about the codes of Social Climate Fire suppression map `m`, for ignition
## type `type`, on active cells that find no row of the suppression table, whose row keys are `keys`
## (NULL: not checked). A site is looked up by its code + 10 x the type, and with no row the fire
## gets no suppression and the log says "DEFAULT NO SUPPRESSION" (FireEvent.cs:490-518), so a code
## outside 0 to 3 can also find another type's row.
.landis_scf_suppression_codes <- function(path, m, em, keys, type, at) {
  if (is.null(keys)) {
    return(invisible(NULL))
  }
  codes <- sort(unique(trunc(.landis_active_values(path, m, em))))
  types <- c("Accidental", "Lightning", "Rx")
  key <- codes + 10 * (match(type, types) - 1L)
  p <- .landisProblems()
  p$add(
    !key %in% keys,
    paste0(
      "codes on active cells with no ",
      type,
      " row in Suppression_CSV_File, so Social Climate Fire applies no suppression to ",
      c(Accidental = "accidental", Lightning = "lightning", Rx = "prescribed")[[type]],
      " fires there (it logs \"DEFAULT NO SUPPRESSION\")"
    ),
    codes
  )
  p$add(
    key %in% keys & (codes < 0 | codes > 3),
    paste0(
      "codes on active cells that Social Climate Fire reads as another ignition type's row of ",
      "Suppression_CSV_File (it keys rows by MapCode + 10 x ignition type)"
    ),
    codes,
    paste(types[key %/% 10 + 1], key %% 10)
  )
  for (msg in p$messages()) {
    warning(at, msg, call. = FALSE)
  }
  invisible(NULL)
}

## The columns of Social Climate Fire's Suppression_CSV_File besides IgnitionType, which it reads by
## name with Convert.ToInt32 and Convert.ToDouble (InputParameterParser.cs:486-496), with the ranges
## prepSuppression_CSV_File() checks: map codes 0 to 3 and suppression percentages 0 to 100.
.LANDIS_SCF_SUPPRESSION_COLUMNS <- data.frame(
  column = c("MapCode", "FWI_Break_1", "FWI_Break_2", paste0("Suppress_Category_", 0:2)),
  type = c("int", "num", "num", "int", "int", "int"),
  lo = 0,
  hi = c(3, Inf, Inf, 100, 100, 100),
  required = TRUE
)

## Social Climate Fire's Suppression_CSV_File as the parser reads it: the columns as
## .landis_check_csv_columns() checks them, and the rows as .suppressionRowChecks() checks them for
## prepSuppression_CSV_File(). Returns the problems, and the rows' keys (MapCode + 10 x ignition
## type), or NULL when the table has problems, as map codes cannot then be matched to its rows.
.landis_check_scf_suppression <- function(path, cfg) {
  out <- list(problems = character(0), keys = NULL)
  csv <- landis_directive(fs::path(path, cfg), "Suppression_CSV_File")
  df <- .landis_read_csv(path, csv, verbatim = TRUE)
  if (is.null(df)) {
    return(out)
  }
  at <- paste0(cfg, " [Suppression_CSV_File]: ")
  spec <- .LANDIS_SCF_SUPPRESSION_COLUMNS
  chk <- .landis_check_csv_columns(df, spec, "IgnitionType")
  out$problems <- paste0(at, chk$problems, recycle0 = TRUE)
  col <- function(x) .landis_csv_column(df, x)
  if (any(vapply(c("IgnitionType", spec$column), function(x) is.null(col(x)), logical(1)))) {
    return(out)
  }
  val <- function(x) suppressWarnings(as.numeric(trimws(col(x))))
  code <- val("MapCode")
  code[!code %in% 0:3] <- NA
  rows <- .suppressionRowChecks(
    col("IgnitionType"),
    code,
    val("FWI_Break_1"),
    val("FWI_Break_2"),
    paste("row", seq_len(nrow(df))),
    col("MapCode")
  )
  for (w in rows$warnings) {
    warning(at, w, call. = FALSE)
  }
  out$problems <- c(out$problems, paste0(at, rows$problems, recycle0 = TRUE))
  if (length(out$problems) == 0L) {
    out$keys <- rows$keys
  }
  out
}

## Social Climate Fire's LadderFuelSpeciesList and DeadWoodTable (configured in `cfg`, at `file`)
## against the core species file. The ladder list runs to SuppressionMaxWindSpeed, and each name on
## it must be a core species, once (InputParameterParser.cs:450-472, 664-672). The DeadWoodTable runs
## to the end of the file; each row's species must be a core species (:525-541), and its minimum age
## a whole number below that species' longevity (DeadWood.cs:61-76). A row with a `<<` comment is
## not checked.
.landis_check_scf_species <- function(file, cfg, species_file) {
  if (is.na(species_file) || !fs::file_exists(species_file)) {
    return(character(0))
  }
  species <- .landis_species_codes(species_file)
  longevity <- .landis_species_longevity(species_file)
  rows <- function(header, until = character(0)) {
    Filter(function(x) !any(startsWith(x, "<<")), .landis_config_section(file, header, until))
  }
  unknown <- "not in the core species file (Social Climate Fire stops with \"is not a species name\")"

  ladder <- unlist(rows("LadderFuelSpeciesList", "SuppressionMaxWindSpeed"))
  p <- .landisProblems()
  p$add(!ladder %in% species, unknown, ladder)
  p$add(
    duplicated(ladder),
    "species listed more than once (Social Climate Fire stops with \"appears more than once\")",
    ladder
  )
  out <- paste0(cfg, " [LadderFuelSpeciesList]: ", p$messages(), recycle0 = TRUE)

  dead <- rows("DeadWoodTable")
  sp <- vapply(dead, `[[`, "", 1L)
  age <- vapply(dead, function(x) if (length(x) >= 2L) x[[2L]] else NA_character_, "")
  whole <- grepl("^[+-]?[0-9]+$", age)
  lon <- unname(longevity[sp])
  p <- .landisProblems()
  p$add(!sp %in% species, unknown, sp)
  p$add(
    !whole,
    "minimum ages that are not whole numbers, which Social Climate Fire stops on",
    sp,
    ifelse(is.na(age), "none", age)
  )
  p$add(
    whole & !is.na(lon) & suppressWarnings(as.numeric(age)) >= lon,
    paste0(
      "ages not below the species' longevity (Social Climate Fire stops with \"Value must be < ",
      "species longevity\")"
    ),
    sp,
    paste0(age, ", longevity ", lon)
  )
  c(out, paste0(cfg, " [DeadWoodTable]: ", p$messages(), recycle0 = TRUE))
}

## Fuel indices Dynamic Fire's FuelTypeTable lacks. A site whose fuel type has no row gets the default
## FuelType (BaseFuel NoFuel, no coefficients), which becomes its region's OpenFuelIndex where no fir
## has died (PlugIn.cs:205-221); an OpenFuelIndex with no row is a fuel that never ignites (Event.cs:
## 212-220). Dynamic Fuels assigns its FuelTypes indices and its DisturbanceConversionTable fuels
## (Extension-Dynamic-Biomass-Fuels PlugIn.cs). Neither stops the run, so both warn.
.landis_check_fire_fuels <- function(path, cfg, sizes, exts) {
  file <- fs::path(path, cfg)
  rows <- .landis_config_section(file, "FuelTypeTable", "SeverityCalibrationFactor")
  have <- suppressWarnings(as.numeric(vapply(rows %||% list(), `[[`, "", 1L)))
  first <- function(f, header) {
    suppressWarnings(as.numeric(vapply(.landis_config_block(f, header), `[[`, "", 1L)))
  }
  for (fuels in names(exts)[exts == "Dynamic Fuel System"]) {
    f <- fs::path(path, fuels)
    conv <- first(f, "DisturbanceConversionTable")
    ## Dynamic Fire holds fuel types 0 to 99 (InputParameters.cs:141) and looks up every site's at
    ## each time step (PlugIn.cs:203-213); a conversion to 100 needs a disturbance first, so it warns
    big <- sort(unique(conv[!is.na(conv) & conv > 99]))
    if (length(big) > 0L) {
      warning(
        cfg,
        " [FuelTypeTable]: fuel types ",
        fuels,
        " converts sites to that Dynamic Fire cannot hold (it holds 0 to 99), so the run stops at ",
        "its next time step after such a conversion: ",
        paste(big, collapse = ", "),
        call. = FALSE
      )
    }
    if (length(rows) == 0L) {
      next
    }
    assigned <- unique(c(first(f, "FuelTypes"), conv))
    lacks <- sort(setdiff(assigned[!is.na(assigned) & assigned <= 99], have))
    if (length(lacks) > 0L) {
      warning(
        cfg,
        " [FuelTypeTable]: fuel types ",
        fuels,
        " assigns that the table lacks (Dynamic Fire gives such a site no fuel, or its region's ",
        "OpenFuelIndex): ",
        paste(lacks, collapse = ", "),
        call. = FALSE
      )
    }
  }
  if (length(rows) == 0L) {
    return(invisible(NULL))
  }
  open <- sort(unique(setdiff(sizes$OpenFuelIndex[!is.na(sizes$OpenFuelIndex)], have)))
  if (length(open) > 0L) {
    warning(
      cfg,
      " [FuelTypeTable]: OpenFuelIndex values the table lacks (a fuel that never ignites): ",
      paste(open, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(NULL)
}

## The weather columns Dynamic Fire reads, with the ranges it checks (Weather.cs:362-413). FFMC above
## 100 has a message of its own.
.LANDIS_FIRE_WEATHER_COLUMNS <- data.frame(
  column = c("WSV", "FFMC", "BUI", "WindDir", "FWIBin"),
  type = c("num", "num", "num", "int", "int"),
  lo = c(0, 0, 0, 0, 1),
  hi = c(Inf, Inf, Inf, 360, 5),
  required = TRUE
)

## Dynamic Fire's weather databases: the initial one, and each dynamic one it reads in its year
## (PlugIn.cs:74, 192-199). `sizes` is the FireSizes table, from .landis_dynamic_fire_sizes().
.landis_check_fire_weather <- function(path, cfg, sizes, scenario) {
  file <- fs::path(path, cfg)
  season <- .landis_config_section(file, "SeasonTable", "InitialWeatherDatabase")
  season <- Filter(function(x) length(x) >= 3L, season)
  pf <- suppressWarnings(as.numeric(vapply(season, `[[`, "", 3L)))
  pf <- pf[match(c("spring", "summer", "fall"), tolower(vapply(season, `[[`, "", 1L)))]
  bui <- .landis_is_yes(file, "BuildUpIndex")
  dyn <- .landis_dynamic_files(file, "DynamicWeatherTable", "FuelTypeTable")
  reached <- .landis_dynamic_reached(
    dyn,
    cfg,
    file,
    scenario,
    "DynamicWeatherTable",
    "Dynamic Fire"
  )
  files <- c(landis_directive(file, "InitialWeatherDatabase"), reached)
  at <- c(
    paste0(cfg, " [InitialWeatherDatabase]: "),
    paste0(cfg, " [DynamicWeatherTable]: ", reached, ": ", recycle0 = TRUE)
  )
  out <- character(0)
  for (i in seq_along(files)) {
    df <- .landis_read_csv(path, files[[i]], verbatim = TRUE)
    if (is.null(df)) {
      next
    }
    chk <- .landis_fire_weather_problems(df, sizes, pf, bui)
    out <- c(out, paste0(at[[i]], chk$problems, recycle0 = TRUE))
    for (w in chk$warnings) {
      warning(at[[i]], w, call. = FALSE)
    }
  }
  out
}

## One weather database, read by .landis_read_csv(verbatim = TRUE), as Weather.ReadWeatherFile()
## reads it (Weather.cs:335-424). For each fire region in `sizes` and each season it takes the
## region's rows, or else the `All` rows, matching names ignoring case as DataTable.Select() does,
## and stops on a value out of range there; a region with fires and a season with fire (`pf`, the
## seasons' ProportionFire) that have no rows stop it too. Every row is stored, in columns typed from
## the first 5 rows (CSVParser.cs:42-152), so a value its column cannot hold stops the run in any
## row. With `bui` (BuildUpIndex yes), a BUI that rounds to 0 (Weather.cs:100-104) makes the
## build-up effect divide by 0 (EventRegion.cs:322-338); that needs a fire, so it warns.
.landis_fire_weather_problems <- function(df, sizes, pf, bui) {
  attr(df, "blank_lines") <- NULL ## a blank line is a row of no values, which no Select() matches
  p <- .landisProblems()
  want <- c("Ecoregion", "Season", .LANDIS_FIRE_WEATHER_COLUMNS$column)
  p$add(
    vapply(want, function(x) is.null(.landis_csv_column(df, x)), logical(1)),
    "columns missing",
    want
  )
  if (length(p$messages()) > 0L) {
    return(list(problems = p$messages(), warnings = character(0)))
  }
  eco <- tolower(trimws(.landis_csv_column(df, "Ecoregion")))
  sea <- tolower(trimws(.landis_csv_column(df, "Season")))
  seasons <- c("Spring", "Summer", "Fall") ## SeasonParameters.cs:9
  read <- burning <- rep(FALSE, nrow(df))
  empty <- character(0)
  for (r in seq_len(nrow(sizes))) {
    for (s in seq_along(seasons)) {
      rows <- eco %in% tolower(sizes$EcoName[[r]]) & sea %in% tolower(seasons[[s]])
      if (!any(rows)) {
        rows <- eco %in% "all" & sea %in% tolower(seasons[[s]])
      }
      read <- read | rows
      fire <- isTRUE(sizes$NumFires[[r]] > 0 && pf[[s]] > 0)
      if (fire && !any(rows)) {
        empty <- c(empty, paste(sizes$EcoName[[r]], "in", seasons[[s]]))
      }
      if (fire) {
        burning <- burning | rows
      }
    }
  }
  df[[".row"]] <- sprintf("row %d", seq_len(nrow(df)))
  chk <- .landis_check_csv_columns(df, .LANDIS_FIRE_WEATHER_COLUMNS, ".row", read = read)
  ffmc <- .landis_csv_column(df, "FFMC")
  p$add(
    read & suppressWarnings(as.numeric(ffmc)) > 100,
    paste0(
      "FFMC above 100, where Dynamic Fire stops (the scale runs to 101; cap it with ",
      "pmin(FFMC, 100))"
    ),
    df$.row,
    ffmc
  )
  p$add(
    rep(TRUE, length(empty)),
    paste0(
      "fire regions and seasons with fire but no weather rows of their own or All (Dynamic Fire ",
      "stops with \"has fire probability > 0, but 0 weather records\")"
    ),
    empty
  )
  w <- .landisProblems()
  if (bui) {
    b <- .landis_csv_column(df, "BUI")
    v <- suppressWarnings(as.numeric(b))
    w$add(
      burning & v >= 0 & round(v) == 0,
      paste0(
        "BUI values that round to 0 where BuildUpIndex is yes, so the build-up effect divides by 0 ",
        "and fires in this weather spread at a rate of 0 or NaN"
      ),
      df$.row,
      b
    )
  }
  list(problems = c(chk$problems, p$messages()), warnings = w$messages())
}

## --- Biomass Harvest and Magic Harvest ----------------------------------------------------------
##
## Library-Harvest-Mgmt 49c6f81 (HM) parses a Biomass Harvest config (src/InputParametersParser.cs),
## Library-Site-Harvest 525e886 (SH) its species lists; their parse code is the same in the release
## and UCL2 images.

## Keywords of a Biomass Harvest config. Each ends the table above it.
.LANDIS_HARVEST_KEYWORDS <- c(
  "LandisData",
  "Timestep",
  "ManagementAreas",
  "Stands",
  "Prescription",
  "StandRanking",
  "PresalvageYears",
  "MinimumAge",
  "MaximumAge",
  "TimeSinceLastFire",
  "TimeSinceLastWind",
  "StandAdjacency",
  "AdjacencyType",
  "AdjacencyNeighborSetAside",
  "MinimumTimeSinceLastHarvest",
  "ForestTypeTable",
  "SiteSelection",
  "MinTimeSinceDamage",
  "PreventEstablishment",
  "CohortsRemoved",
  "Plant",
  "SingleRepeat",
  "MultipleRepeat",
  "TimesToRepeat",
  "RepeatExactCells",
  "HarvestImplementations",
  "PrescriptionMaps",
  "BiomassMaps",
  "EventLog",
  "SummaryLog"
)

## A Biomass Harvest config as the checks below need it: its `timestep`; per prescription its
## `name`, `ranking`, the values after each keyword's first line (`kw`), the species named in its
## tables and Plant lines (`species`, by table) and whether a species-list row thins by percentage
## (`thins`); and the HarvestImplementations rows (`impl`, token vectors). Lines with a `<<` comment
## are skipped.
.landis_harvest_config <- function(file) {
  lines <- .landis_config_lines(file)
  tok <- lapply(
    strsplit(trimws(lines[!grepl("<<", lines, fixed = TRUE)]), "[[:space:]]+"),
    .unquote
  )
  out <- list(timestep = NA_real_, rx = list(), impl = list())
  cur <- NULL
  table <- NULL
  push <- function() {
    if (!is.null(cur)) {
      out$rx[[length(out$rx) + 1L]] <<- cur
    }
  }
  for (t in tok) {
    k <- t[[1L]]
    if (k %in% .LANDIS_HARVEST_KEYWORDS) {
      table <- NULL
      if (k == "Timestep") {
        out$timestep <- suppressWarnings(as.numeric(t[2L]))
      } else if (k == "Prescription") {
        push()
        cur <- list(
          name = t[2L],
          ranking = NA_character_,
          kw = list(),
          species = list(),
          thins = FALSE
        )
      } else if (k == "HarvestImplementations") {
        push()
        cur <- NULL
        table <- "impl"
      } else if (!is.null(cur)) {
        cur$kw[[k]] <- cur$kw[[k]] %||% t[-1L]
        if (k == "StandRanking") {
          cur$ranking <- t[2L]
          table <- if (identical(t[2L], "Economic")) "EconomicRankTable"
        } else if (k == "ForestTypeTable") {
          table <- "ForestTypeTable"
        } else if (k == "CohortsRemoved" && identical(t[2L], "SpeciesList")) {
          table <- "SpeciesList"
        } else if (k == "Plant") {
          cur$species$Plant <- c(cur$species$Plant, t[-1L])
        }
      }
    } else if (identical(table, "impl")) {
      out$impl[[length(out$impl) + 1L]] <- t
    } else if (!is.null(cur) && !is.null(table)) {
      sp <- if (table == "ForestTypeTable") t[-(1:3)] else t[1L]
      cur$species[[table]] <- c(cur$species[[table]], sp)
      cur$thins <- cur$thins || (table == "SpeciesList" && any(grepl("(", t, fixed = TRUE)))
    }
  }
  push()
  out
}

## Biomass Harvest against the rest of the scenario. Stops: a species not in the species file (SH
## src/BasicParameterParser.cs:89-98; HM :500-536, :599-688); a FireHazard ranking without Dynamic
## Fuels, whose fuel-type site variable it reads with no null check (HM src/stand-ranking/
## FireRiskRank.cs:27-42); an EndTime after Duration, or an implementation repeated once the years
## default to 0 and Duration (HM :967-1039); a stand in two management areas that both have
## implementations (HM src/Stands.cs:46-61); percentage thinning that Land Use Plus turns into
## whole-cohort cuts (below). Warns where a prescription runs but never harvests: a time since the
## last fire or wind no extension sets, or presalvage without Climate BDA's next-outbreak year (HM
## src/stand-ranking/TimeSinceLastFire.cs:24-46, TimeSinceLastWind.cs:27-45, Presalvage.cs:22-44);
## a MinimumAge above every longevity (MinimumAge.cs:23-26); an implementation whose years hold no
## harvest step, a multiple of Timestep from Timestep to Duration (Library-Core Model.cs:637-640;
## HM src/ManagementArea.cs:232-233); and a management area on no active cell
## (ManagementAreas.cs:52-63).
#' @keywords internal
.landis_check_biomass_harvest <- function(path, cfg, refs, masks, species_file, scenario, exts) {
  file <- fs::path(path, cfg)
  h <- .landis_harvest_config(file)
  p <- .landisProblems()
  warn <- function(...) warning(cfg, ": ", ..., call. = FALSE)
  rx <- vapply(h$rx, `[[`, "", "name")
  has <- function(kw) rx[vapply(h$rx, function(r) !is.null(r$kw[[kw]]), NA)]

  if (!is.na(species_file)) {
    known <- .landis_species_codes(species_file)
    for (r in h$rx) {
      for (tbl in names(r$species)) {
        sp <- unique(r$species[[tbl]])
        p$add(
          !sp %in% known,
          sprintf("Prescription %s [%s]: species not in the species file", r$name, tbl),
          sp
        )
      }
    }
  }

  fh <- rx[vapply(h$rx, function(r) identical(r$ranking, "FireHazard"), NA)]
  p$add(
    rep(!"Dynamic Fuel System" %in% exts, length(fh)),
    "FireHazard ranking without Dynamic Fuel System, which LANDIS-II stops on at its first ranking",
    fh
  )

  never <- "so they never harvest"
  if (length(x <- has("TimeSinceLastFire")) > 0L && !any(.LANDIS_FIRE_EXTENSIONS %in% exts)) {
    warn("prescriptions with TimeSinceLastFire but no fire extension, ", never, ": ", toString(x))
  }
  if (length(x <- has("TimeSinceLastWind")) > 0L && !any(.LANDIS_WIND_EXTENSIONS %in% exts)) {
    warn("prescriptions with TimeSinceLastWind but no wind extension, ", never, ": ", toString(x))
  }
  if (length(x <- has("PresalvageYears")) > 0L && !"Climate BDA" %in% exts) {
    warn("prescriptions with PresalvageYears but no Climate BDA, ", never, ": ", toString(x))
  }
  lon <- if (!is.na(species_file)) .landis_species_longevity(species_file)
  if (length(lon) > 0L) {
    age <- vapply(h$rx, function(r) suppressWarnings(as.numeric((r$kw$MinimumAge %||% NA)[1L])), 0)
    old <- !is.na(age) & age > max(lon)
    if (any(old)) {
      warn(
        "prescriptions with a MinimumAge above every species' longevity (",
        max(lon),
        "), ",
        never,
        ": ",
        toString(paste0(rx[old], " (", age[old], ")"))
      )
    }
  }

  duration <- suppressWarnings(as.numeric(landis_directive(scenario, "Duration")))
  ts <- h$timestep
  imp <- Filter(function(x) length(x) >= 2L, h$impl)
  if (length(imp) > 0L && !is.na(duration)) {
    col <- function(i) {
      suppressWarnings(as.numeric(vapply(imp, function(x) x[i], "")))
    }
    area <- vapply(imp, `[[`, "", 1L)
    name <- vapply(imp, `[[`, "", 2L)
    begin <- col(4L)
    begin[is.na(begin)] <- 0
    end <- col(5L)
    end[is.na(end)] <- duration
    id <- paste0("row ", seq_along(imp), " (", name, ")")
    p$add(
      end > duration,
      sprintf("HarvestImplementations: EndTime after the scenario's Duration (%s)", duration),
      id,
      end
    )
    p$add(
      duplicated(paste(area, name, begin, end)),
      paste(
        "HarvestImplementations: a prescription applied twice to a management area for the",
        "same years"
      ),
      id
    )
    if (!is.na(ts) && ts > 0) {
      lo <- pmax(begin, ts)
      none <- ceiling(lo / ts) * ts > pmin(end, duration)
      if (any(none)) {
        warn(
          "implementations with no harvest step (a multiple of Timestep ",
          ts,
          " up to Duration ",
          duration,
          ") in their years, ",
          never,
          ": ",
          toString(paste0(
            "row ",
            which(none),
            " (",
            name[none],
            ", ",
            begin[none],
            "-",
            end[none],
            ")"
          ))
        )
      }
    }

    em <- .landis_eco_mask(refs, masks)
    values <- function(d) {
      m <- landis_directive(file, d)
      f <- if (!is.na(m)) fs::path(path, m)
      v <- if (!is.null(f) && !is.null(em) && fs::file_exists(f)) .landis_raw_values(f)
      if (length(v) > 0L && length(v) == length(em$mask)) v[em$mask]
    }
    ma <- values("ManagementAreas")
    if (!is.null(ma)) {
      codes <- unique(suppressWarnings(as.numeric(area)))
      gone <- codes[!is.na(codes) & !codes %in% ma]
      if (length(gone) > 0L) {
        warn(
          "management areas in HarvestImplementations on no active cell of the ManagementAreas ",
          "map, ",
          never,
          ": ",
          toString(gone)
        )
      }
      st <- values("Stands")
      if (!is.null(st)) {
        keep <- ma %in% codes & !is.na(st)
        pairs <- unique(data.frame(s = st[keep], m = ma[keep]))
        split <- sort(unique(pairs$s[duplicated(pairs$s)]))
        areas <- vapply(
          split,
          function(s) paste(sort(pairs$m[pairs$s == s]), collapse = " and "),
          ""
        )
        p$add(
          rep(TRUE, length(split)),
          "stands in more than one management area with implementations, which LANDIS-II stops on",
          split,
          areas
        )
      }
    }
  }

  ## The age reader is process-wide, and Library-Biomass-Harvest db57937 src/PartialThinning.cs:
  ## 22-31, 212-224 needs its own, which keeps the `(p%)` values. Land Use Plus registers its
  ## InsectDefoliation reader, which keeps them elsewhere, before each such change and never
  ## restores it (src/ParameterParser.cs:187, 202). If its last tree change is InsectDefoliation
  ## and it loads before Biomass Harvest (extensions load in table order, Library-Core
  ## Model.cs:652-666), or Magic Harvest re-reads this file after every load (its
  ## src/PlugIn.cs:186-195), the thinning prescriptions get whole-cohort cutters.
  thins <- rx[vapply(h$rx, `[[`, NA, "thins")]
  if (length(thins) > 0L) {
    for (lu in names(exts)[exts == "Land Use"]) {
      chg <- .landis_config_section(fs::path(path, lu), "LandisData")
      chg <- vapply(Filter(function(x) x[1L] == "LandCoverChange", chg), `[`, "", 2L)
      chg <- chg[chg %in% c("RemoveTrees", "InsectDefoliation")]
      if (length(chg) == 0L || chg[[length(chg)]] != "InsectDefoliation") {
        next
      }
      reread <- vapply(
        names(exts)[exts == "Magic Harvest"],
        function(m) {
          f <- fs::path(path, m)
          again <- !identical(
            tolower(landis_directive(f, "NoHarvestReInitialization", "false")),
            "true"
          )
          hf <- landis_directive(f, "HarvestExtensionParameterFile")
          again && !is.na(hf) && fs::path_norm(hf) == fs::path_norm(cfg)
        },
        NA
      )
      why <- if (match(lu, names(exts)) < match(cfg, names(exts))) {
        sprintf(
          "%s, whose last tree change is InsectDefoliation, loads first: %s",
          lu,
          "list it after Biomass Harvest"
        )
      } else if (any(reread)) {
        sprintf(
          "Magic Harvest re-reads this file after %s, whose last tree change is InsectDefoliation",
          lu
        )
      }
      p$add(
        rep(!is.null(why), length(thins)),
        paste0(
          "prescriptions that thin by percentage, which would remove whole cohorts because ",
          why
        ),
        thins
      )
    }
  }

  paste0(cfg, ": ", p$messages(), recycle0 = TRUE)
}

## Extensions that set the site variables Biomass Harvest's time-since-disturbance requirements read
## (`Fire.TimeOfLastEvent`, `Wind.TimeOfLastEvent`): the SiteVars.cs of Extension-Base-Fire,
## Extension-Social-Climate-Fire, Extension-Dynamic-Fire-System, Extension-Base-Wind and
## Extension-LinearWind. Climate BDA (the Extension-Base-BDA repository) sets `BDA.TimeOfNext`.
.LANDIS_FIRE_EXTENSIONS <- c("Original Fire", "Social Climate Fire", "Dynamic Fire System")
.LANDIS_WIND_EXTENSIONS <- c("Original Wind", "Linear Wind")

## Magic Harvest (LANDIS-II-Magic-Harvest 4def8fc) runs the scenario's harvest extension, failing at
## its first step without one (src/PlugIn.cs:94-100), and unless NoHarvestReInitialization is true
## re-reads its HarvestExtensionParameterFile with Biomass Harvest's parser (:186-240), which needs
## Biomass Harvest itself and stops on any other LandisData.
#' @keywords internal
.landis_check_magic_harvest <- function(path, cfg, exts) {
  file <- fs::path(path, cfg)
  reinit <- !identical(
    tolower(landis_directive(file, "NoHarvestReInitialization", "false")),
    "true"
  )
  out <- character(0)
  if (!any((if (reinit) "Biomass Harvest" else c("Biomass Harvest", "Base Harvest")) %in% exts)) {
    out <- sprintf("%s: no Biomass Harvest in the scenario, which Magic Harvest stops on", cfg)
  }
  hf <- landis_directive(file, "HarvestExtensionParameterFile")
  if (reinit && !is.na(hf) && fs::file_exists(fs::path(path, hf))) {
    ld <- landis_directive(fs::path(path, hf), "LandisData")
    if (!identical(ld, "Biomass Harvest")) {
      out <- c(
        out,
        sprintf(
          paste(
            "%s [HarvestExtensionParameterFile]: %s is not a Biomass Harvest file (LandisData %s),",
            "which Magic Harvest stops on when it re-reads it"
          ),
          cfg,
          hf,
          ld
        )
      )
    }
  }
  out
}

## Land Use Plus (LUP 48bd05c) against the rest of the scenario. The species its cohort and Plant
## lines name must be core species (Library-Site-Harvest 525e886 src/BasicParameterParser.cs:89-98,
## 377-415). src/Main.cs:152-176 reads the `InputMaps` map for year 0 and each Timestep up to
## Duration: each must be there, readable, the size of the ecoregions map, and hold only declared
## map codes on active cells. A `<<` comment and what follows it on a line is left out.
.landis_check_land_use <- function(path, cfg, refs, masks, species_file, scenario) {
  p <- .landisProblems()
  file <- fs::path(path, cfg)
  rows <- lapply(.landis_config_section(file, "LandisData") %||% list(), function(x) {
    x[seq_len(match(TRUE, startsWith(x, "<<"), nomatch = length(x) + 1L) - 1L)]
  })
  keys <- c(
    "Timestep",
    "InputMaps",
    "SiteLog",
    "ExternalScript",
    "ExternalExecutable",
    "LandUse",
    "MapCode",
    "AllowHarvest?",
    "PreventEstablishment",
    "LandCoverChange",
    "RepeatHarvest?",
    "Plant"
  )
  codes <- numeric(0)
  spp <- character(0)
  in_list <- FALSE
  for (x in Filter(length, rows)) {
    k <- x[[1L]]
    if (k == "LandCoverChange") {
      in_list <- isTRUE(x[2L] %in% c("RemoveTrees", "InsectDefoliation"))
    } else if (k == "Plant") {
      spp <- c(spp, x[-1L])
      in_list <- FALSE
    } else if (k == "MapCode") {
      codes <- c(codes, suppressWarnings(as.numeric(x[2L])))
      in_list <- FALSE
    } else if (k %in% keys) {
      in_list <- in_list && k == "RepeatHarvest?"
    } else if (in_list) {
      spp <- c(spp, k)
    }
  }
  if (!is.na(species_file)) {
    bad <- unique(setdiff(spp, .landis_species_codes(species_file)))
    p$add(rep(TRUE, length(bad)), "species not in the species file", bad)
  }

  template <- landis_directive(file, "InputMaps")
  ts <- suppressWarnings(as.numeric(landis_directive(file, "Timestep")))
  duration <- suppressWarnings(as.numeric(landis_directive(scenario, "Duration")))
  em <- .landis_eco_mask(refs, masks)
  if (!is.na(template) && isTRUE(ts >= 1 && duration >= 0)) {
    years <- seq(0, duration, by = ts)
    maps <- vapply(
      years,
      function(y) gsub("{timestep}", format(y, scientific = FALSE), template, fixed = TRUE),
      ""
    )
    here <- fs::file_exists(fs::path(path, maps))
    p$add(!here, "land-use maps not found", maps, paste("year", years))
    type <- size <- unknown <- rep(NA_character_, length(maps))
    for (i in which(here)) {
      f <- fs::path(path, maps[[i]])
      r <- suppressWarnings(tryCatch(terra::rast(f), error = function(e) NULL))
      if (is.null(r)) {
        type[[i]] <- "cannot be opened"
        next
      }
      dt <- terra::datatype(r)[[1L]]
      if (!dt %in% .LANDIS_DATATYPES) {
        type[[i]] <- dt
      }
      if (is.null(em)) {
        next
      }
      if (terra::nrow(r) != em$nrow || terra::ncol(r) != em$ncol) {
        size[[i]] <- paste0(terra::nrow(r), "x", terra::ncol(r))
        next
      }
      v <- .landis_raw_values(f)
      if (!is.null(v) && length(v) == length(em$mask)) {
        u <- unique(v[em$mask])
        u <- u[!u %in% codes]
        if (length(u) > 0L) unknown[[i]] <- toString(u[order(u)])
      }
    }
    p$add(!is.na(type), "land-use maps of a pixel type LANDIS-II cannot read", maps, type)
    ## Main.cs:162-166 reads one value per site in row order, with no size check: a map of another
    ## size runs to the end, with land uses taken from the wrong cells or from no cell at all.
    p$add(
      !is.na(size),
      paste0(
        "land-use maps whose size differs from the ecoregions map (",
        em$nrow,
        "x",
        em$ncol,
        "; LANDIS-II does not check and reads land uses for the wrong cells)"
      ),
      maps,
      size
    )
    p$add(!is.na(unknown), "codes on active cells that no land use has", maps, unknown)
  }
  paste0(cfg, ": ", p$messages(), recycle0 = TRUE)
}

## Forest Roads (FRS b2f1345) against the rest of the scenario.
## - Without Biomass Harvest, which registers Harvest.TimeOfLastEvent when it loads (Library-
##   Harvest-Mgmt src/SiteVars.cs:98), Forest Roads builds no roads and says so (PlugIn.cs:97-103).
## - Initialize stops when no cell of the initial road network holds an exit road ID (PlugIn.cs:
##   105-111, RoadType.cs:21-27); a code in neither road table is no road.
## - The cost lookup stops on a slope or fine elevation outside every range (ElevationCostRanges.cs:
##   69-76), computed as MapManager.cs:277-345 does on buildable cells that are not coarse water,
##   with negative raster values read as 0 (:133-136). Only active cells are checked. The slope to
##   an inactive neighbour cannot be known here, so a cell with one is checked only for a slope
##   that is already above every range.
.landis_check_forest_roads <- function(path, cfg, refs, masks, scenario, exts) {
  p <- .landisProblems()
  file <- fs::path(path, cfg)
  warn <- function(...) warning(cfg, ": ", ..., call. = FALSE)
  done <- function() paste0(cfg, ": ", p$messages(), recycle0 = TRUE)
  ## InputParametersParser.cs (fa1af33) :66, 235, 238
  .landis_add_yes_no(
    p,
    file,
    c("LoopingBehavior", "SimulationOfRoadAging", "SimulationOfWoodFlux"),
    "Forest Roads"
  )
  if (!"Biomass Harvest" %in% exts) {
    warn("no Biomass Harvest, so Forest Roads builds no roads")
  }
  em <- .landis_eco_mask(refs, masks)
  if (is.null(em)) {
    return(done())
  }
  given <- function(directive) {
    m <- landis_directive(file, directive)
    !is.na(m) && toupper(m) != "NONE"
  }
  read <- function(directive) {
    m <- landis_directive(file, directive)
    if (!given(directive) || !fs::file_exists(fs::path(path, m))) {
      return(NULL)
    }
    v <- .landis_raw_values(fs::path(path, m))
    if (is.null(v) || length(v) != length(em$mask)) {
      return(NULL)
    }
    v[!is.na(v) & v < 0] <- 0
    v
  }

  ## road IDs: the ID is the third column of RoadTypes with wood flux, else the first
  flux <- .landis_is_yes(file, "SimulationOfWoodFlux")
  rt <- .landis_config_section(file, "RoadTypes", "RoadTypesForExitingWood") %||% list()
  ids <- suppressWarnings(as.numeric(vapply(rt, `[`, "", if (flux) 3L else 1L)))
  ex <- .landis_config_section(file, "RoadTypesForExitingWood") %||% list()
  ex <- suppressWarnings(as.numeric(vapply(ex, `[`, "", 1L)))
  roads <- read("InitialRoadNetworkMap")
  if (!is.null(roads) && length(ex) > 0L) {
    p$add(
      !any(roads %in% ex),
      "no cell of the initial road network holds an exit road ID (RoadTypesForExitingWood)",
      paste("exit IDs", toString(ex))
    )
    a <- roads[em$mask]
    other <- unique(a[which(a != 0 & !a %in% c(ids, ex))])
    if (length(other) > 0L) {
      warn(
        "road codes on active cells in neither RoadTypes nor RoadTypesForExitingWood, which ",
        "Forest Roads reads as no road: ",
        toString(sort(other))
      )
    }
  }

  zones <- read("RasterOfBuildableZones")
  water <- if (given("CoarseWaterRaster")) read("CoarseWaterRaster") else 0
  if (is.null(zones) || is.null(water)) {
    return(done())
  }
  target <- em$mask & zones != 0 & water == 0
  target <- !is.na(target) & target
  covered <- function(x, tbl) {
    lo <- suppressWarnings(as.numeric(vapply(tbl, `[`, "", 1L)))
    hi <- suppressWarnings(as.numeric(vapply(tbl, `[`, "", 2L)))
    if (length(lo) == 0L || anyNA(c(lo, hi))) {
      return(NULL)
    }
    ok <- rep(FALSE, length(x))
    for (j in seq_along(lo)) {
      ok <- ok | (x >= lo[[j]] & x < hi[[j]])
    }
    list(ok = ok, top = max(hi))
  }
  ## a raster with fractions or NaN is not checked: how LANDIS-II rounds them is not known here
  whole <- function(v) !is.null(v) && !anyNA(v) && all(v == round(v))
  report <- function(bad, what) {
    u <- unique(signif(sort(bad), 4L))
    p$add(rep(TRUE, length(u)), what, format(u, trim = TRUE, scientific = FALSE))
  }

  z <- if (given("CoarseElevationRaster")) read("CoarseElevationRaster")
  cl <- suppressWarnings(as.numeric(landis_directive(scenario, "CellLength")))
  tbl <- .landis_config_section(file, "CoarseElevationCosts", "FineElevationRaster")
  if (whole(z) && isTRUE(cl > 0) && length(tbl) > 0L) {
    nr <- em$nrow
    nc <- em$ncol
    zm <- matrix(z, nr, nc, byrow = TRUE)
    am <- matrix(em$mask, nr, nc, byrow = TRUE)
    lb <- matrix(0, nr, nc) ## highest slope to an active neighbour
    open <- matrix(FALSE, nr, nc) ## has an inactive neighbour in the grid
    for (dr in -1:1) {
      for (dc in -1:1) {
        r0 <- max(1L, 1L - dr)
        r1 <- min(nr, nr - dr)
        c0 <- max(1L, 1L - dc)
        c1 <- min(nc, nc - dc)
        if ((dr == 0L && dc == 0L) || r0 > r1 || c0 > c1) {
          next
        }
        nz <- na <- matrix(NA, nr, nc)
        nz[r0:r1, c0:c1] <- zm[(r0:r1) + dr, (c0:c1) + dc]
        na[r0:r1, c0:c1] <- am[(r0:r1) + dr, (c0:c1) + dc]
        s <- (abs(zm - nz) / (sqrt(dr^2 + dc^2) * cl)) * 100
        use <- !is.na(na) & na
        lb[use] <- pmax(lb[use], s[use])
        open <- open | (!is.na(na) & !na)
      }
    }
    lb <- as.vector(t(lb))
    open <- as.vector(t(open))
    cov <- covered(lb, tbl)
    if (!is.null(cov)) {
      bad <- target & ifelse(open, lb >= cov$top, !cov$ok)
      report(lb[bad], "CoarseElevationCosts: slopes (%) on buildable cells outside every range")
    }
  }
  fz <- if (given("FineElevationRaster")) read("FineElevationRaster")
  tbl <- .landis_config_section(file, "FineElevationCosts", "CoarseWaterRaster")
  if (whole(fz) && length(tbl) > 0L) {
    cov <- covered(fz, tbl)
    if (!is.null(cov)) {
      report(
        fz[target & !cov$ok],
        "FineElevationCosts: fine elevations on buildable cells outside every range"
      )
    }
  }
  done()
}

## Wind ecoregion names: in the ecoregions file and each once (Extension-Base-Wind 84ab061
## src/InputParameterParser.cs:54-66; Extension-LinearWind fde2947 src/InputParameterParser.cs:
## 172-189). `what` names the table in the messages.
.landis_wind_ecoregions <- function(p, rows, eco, what) {
  nm <- vapply(rows, `[[`, "", 1L)
  bad <- unique(nm[!nm %in% names(eco)])
  p$add(rep(TRUE, length(bad)), paste(what, "not in the ecoregions file"), bad)
  dup <- unique(nm[duplicated(nm)])
  p$add(rep(TRUE, length(dup)), paste(what, "listed more than once"), dup)
  nm
}

## Original Wind (Extension-Base-Wind 84ab061) against the ecoregions file and map. The event table
## runs from Timestep to WindSeverities, with no keyword of its own. An active ecoregion on the map
## with no row stops the run at the first wind timestep: Event.Initiate reads the parameters of
## every active site's ecoregion, and those of an ecoregion with no row are null (Event.cs:139-145).
## An active ecoregion with no cells has no site, and is not checked; nor is any when the map cannot
## be read (the map checks report that).
.landis_check_original_wind <- function(path, cfg, refs, masks, eco_file) {
  p <- .landisProblems()
  if (!is.na(eco_file)) {
    eco <- .landis_ecoregion_table(eco_file)
    rows <- .landis_config_section(fs::path(path, cfg), "Timestep", "WindSeverities") %||% list()
    nm <- .landis_wind_ecoregions(p, Filter(length, rows), eco, "event-table ecoregions")
    m <- refs$value[refs$directive == "EcoregionsMap"]
    on_map <- if (length(m) > 0L) {
      .landis_active_values(path, m[[1L]], .landis_eco_mask(refs, masks))
    }
    if (!is.null(on_map)) {
      tok <- .landis_ecoregion_rows(eco_file)
      code <- .landis_map_code(vapply(tok, `[[`, "", 2L))
      mapped <- vapply(tok, `[[`, "", 3L)[eco & code %in% on_map]
      p$add(
        !mapped %in% nm,
        "no event-table row for active ecoregions on the map (the run stops at the first wind timestep)",
        mapped
      )
    }
  }
  paste0(cfg, ": ", p$messages(), recycle0 = TRUE)
}

## Linear Wind (Extension-LinearWind fde2947): its optional EcoregionModifiers table, which runs to
## WindSeverities, against the ecoregions file.
.landis_check_linear_wind <- function(path, cfg, eco_file) {
  p <- .landisProblems()
  rows <- .landis_config_section(fs::path(path, cfg), "EcoregionModifiers", "WindSeverities")
  if (!is.na(eco_file) && length(rows) > 0L) {
    .landis_wind_ecoregions(
      p,
      Filter(length, rows),
      .landis_ecoregion_table(eco_file),
      "ecoregions"
    )
  }
  paste0(cfg, " [EcoregionModifiers]: ", p$messages(), recycle0 = TRUE)
}

## Hurricane (Extension-Biomass-Hurricane a6afe3f) against the rest of the scenario. The generic map
## checks cover each exposure map's file, pixel type and size; the CSV existence check covers
## WindReductionTableCSV.
## - The landfall wind speeds, as Hurricane$write() checks them (.checkLandfallWindSpeeds()).
##   InputUnitsEnglish is read as y/yes in any case (Library-Utilities Bool.cs ParseYesNo).
## - WindSpeedVulnerabilities species are in the species file (InputParameterParser.cs:175,
##   :250-258). A species with no row stops the run at the first damaging storm if any of its
##   cohorts is on the landscape: that storm looks up every cohort on every active site
##   (HurricaneEvent.cs:167-179, HurricaneWindMortalityTable.cs:23). The run may never see such a
##   storm, so that warns. A row applies only to cohorts older than its age, and a row aged 0 to
##   none (HurricaneWindMortalityTable.cs:36-48); no cohort outlives its species' longevity, so a
##   species with no row aged above 0 and below it loses no cohorts to storms, which warns.
## - Exposure maps hold 0-9 on active sites (PlugIn.cs:256-268), read as whole numbers. How a
##   fraction is made whole is not known here, so a value is reported only when it is outside 0-9
##   whether rounded or truncated.
## - WindReductionTableCSV has RangeMaximum and FractionWindReduction, numbers of 0 or more
##   (InputParameterParser.cs:225-238, WindSpeedModificationTable.cs:35-55), read by a CSVParser
##   that types each column from its first 5 rows (CSVParser.cs). Hurricane multiplies every
##   site's wind speed by the FractionWindReduction of the last row with RangeMaximum above 0, or by
##   0 without one (HurricaneEvent.cs:155-171, :211-226); 0 means no storm does damage, which warns.
.landis_check_hurricane <- function(path, cfg, refs, masks, species_file) {
  file <- fs::path(path, cfg)
  ## InputParameterParser.cs (d6451fd) :53-55
  yn <- .landisProblems()
  .landis_add_yes_no(yn, file, "InputUnitsEnglish", "Hurricane")
  out <- paste0(cfg, ": ", yn$messages(), recycle0 = TRUE)
  ## with a bad InputUnitsEnglish the run stops before any storm, and the units are unknown
  units_known <- length(out) == 0L
  report <- function(table, p) {
    out <<- c(out, paste0(cfg, " [", table, "]: ", p, recycle0 = TRUE))
  }

  speeds <- suppressWarnings(as.numeric(vapply(
    paste0(c("LowBound", "Mode", "HighBound"), "LandfallWindSpeed"),
    function(d) landis_directive(file, d),
    ""
  )))
  if (units_known && all(is.finite(speeds))) {
    english <- .landis_is_yes(file, "InputUnitsEnglish")
    hang <- tryCatch(
      withCallingHandlers(
        {
          .checkLandfallWindSpeeds(speeds[[1L]], speeds[[2L]], speeds[[3L]], english)
          character(0)
        },
        warning = function(w) {
          warning(cfg, ": ", conditionMessage(w), call. = FALSE)
          invokeRestart("muffleWarning")
        }
      ),
      error = conditionMessage
    )
    out <- c(out, paste0(cfg, ": ", hang, recycle0 = TRUE))
  }

  p <- .landisProblems()
  rows <- .landis_config_section(file, "WindSpeedVulnerabilities", "MapNames") %||% list()
  spp <- unique(vapply(Filter(length, rows), `[[`, "", 1L))
  if (!is.na(species_file)) {
    codes <- .landis_species_codes(species_file)
    bad <- spp[!spp %in% codes]
    p$add(rep(TRUE, length(bad)), "species not in the species file", bad)
    missing <- setdiff(codes, spp)
    if (length(missing) > 0L) {
      warning(
        cfg,
        " [WindSpeedVulnerabilities]: no row for species ",
        paste(missing, collapse = ", "),
        "; Hurricane stops at the first damaging storm if any of their cohorts is on the landscape",
        call. = FALSE
      )
    }
    lon <- .landis_species_longevity(species_file)
    rows <- Filter(function(x) length(x) >= 2L, rows)
    sp <- vapply(rows, `[[`, "", 1L)
    age <- suppressWarnings(as.numeric(vapply(rows, `[[`, "", 2L)))
    kills <- sp[which(age > 0 & age < lon[sp])]
    none <- setdiff(intersect(sp, names(lon)), kills)
    if (length(none) > 0L) {
      warning(
        cfg,
        " [WindSpeedVulnerabilities]: species ",
        toString(none),
        " have no row aged above 0 and below their longevity; a row applies only to cohorts older ",
        "than its age (and one aged 0 to none), so Hurricane kills none of their cohorts",
        call. = FALSE
      )
    }
  }
  report("WindSpeedVulnerabilities", p$messages())

  p <- .landisProblems()
  em <- .landis_eco_mask(refs, masks)
  ex <- Filter(
    function(x) length(x) >= 2L,
    .landis_config_section(file, "ExposureMaps", "WindSpeedVulnerabilities") %||% list()
  )
  maps <- vapply(ex, `[[`, "", 2L)
  vals <- vapply(
    maps,
    function(m) {
      v <- .landis_active_values(path, m, em)
      v <- sort(unique(signif(v[v <= -1 | v >= 10], 4L)))
      if (length(v) > 0L) toString(format(v, trim = TRUE, scientific = FALSE)) else NA_character_
    },
    ""
  )
  p$add(!is.na(vals), "values outside 0-9 on active cells", maps, vals)
  report("ExposureMaps", p$messages())

  df <- .landis_read_csv(path, landis_directive(file, "WindReductionTableCSV"))
  if (!is.null(df)) {
    chk <- .landis_check_csv_columns(df, .HURRICANE_REDUCTION_COLUMNS, "RangeMaximum")
    report("WindReductionTableCSV", chk$problems)
    if (length(chk$problems) == 0L) {
      range_max <- as.numeric(.landis_csv_column(df, "RangeMaximum"))
      fraction <- as.numeric(.landis_csv_column(df, "FractionWindReduction"))
      last <- utils::tail(which(range_max > 0), 1L)
      if (length(last) == 0L || fraction[[last]] == 0) {
        warning(
          cfg,
          " [WindReductionTableCSV]: Hurricane multiplies every site's wind speed by the ",
          "FractionWindReduction of the last row with RangeMaximum above 0, or by 0 if there is ",
          "none; here that is 0, so no storm does damage",
          call. = FALSE
        )
      }
    }
  }
  out
}

## The columns of Hurricane's WindReductionTableCSV (see .landis_check_hurricane()); RangeMaximum is
## required as the row identifier.
.HURRICANE_REDUCTION_COLUMNS <- data.frame(
  column = c("RangeMaximum", "FractionWindReduction"),
  type = "num",
  lo = 0,
  hi = Inf,
  required = c(FALSE, TRUE)
)
