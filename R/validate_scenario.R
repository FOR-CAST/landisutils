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
#'
#' @return A length-1 character value, or `default`.
#'
#' @keywords internal
landis_directive <- function(file, directive, default = NA_character_) {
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
  .unquote(value)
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
#'   \item **Initial-communities integrity**: every map code present in the
#'     raster resolves to rows in the initial-communities CSV, allowing the one
#'     deliberately row-less empty-community code that
#'     [dedup_community_snapshot()] creates; and the CSV is small enough that the
#'     LANDIS-II parser will not exhaust the container's memory reading it.
#'   \item **Output map names**: LANDIS-II creates output maps only with the
#'     file extensions `.bin`, `.bmp`, `.gis`, `.img`, `.ingr`, `.tif` and
#'     `.vrt`, in lower case, so a map template ending in `.tiff` or `.TIF`
#'     would stop the run at its first output step.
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
  problems <- c(problems, .landis_check_extensions(path, configs, refs, masks))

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

## Strip `>>` comments and blank lines from a config file.
#' @keywords internal
.landis_config_lines <- function(file) {
  if (!fs::file_exists(file)) {
    return(character(0))
  }
  lines <- sub(">>.*$", "", readLines(file, warn = FALSE))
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
      if (directive %in% .LANDIS_OUTPUT_DIRECTIVES) {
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
    (identical(succ, "Biomass Succession") &&
      identical(tolower(landis_directive(succession$config, "SpinupCohorts")), "yes"))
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
  lines <- .landis_config_lines(file)
  lines <- lines[!grepl("^[[:space:]]*LandisData", lines)]
  tok <- lapply(lines, function(l) scan(text = l, what = "", quiet = TRUE))
  tok <- Filter(function(x) length(x) >= 3L, tok)
  active <- vapply(tok, function(x) tolower(x[[1L]]) %in% c("yes", "true"), logical(1))
  vapply(tok[active], `[[`, "", 3L)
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
.landis_check_extensions <- function(path, configs, refs, masks) {
  problems <- character(0)
  for (cfg in configs) {
    ext <- landis_directive(fs::path(path, cfg), "LandisData")
    if (is.na(ext)) {
      next
    }
    if (ext == "Dynamic Fire System") {
      problems <- c(problems, .landis_check_dynamic_fire(path, cfg, refs, masks))
    } else if (ext == "Dynamic Fuel System") {
      problems <- c(problems, .landis_check_dynamic_fuels(path, cfg))
    }
  }
  problems
}

#' @keywords internal
.landis_check_dynamic_fire <- function(path, cfg, refs, masks) {
  problems <- character(0)
  file <- fs::path(path, cfg)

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
  ## code". align_fire_to_core() is what guarantees this; the check is that it was applied.
  fire_map <- refs[refs$directive == "InitialFireEcoregionsMap", ]
  eco_map <- refs[refs$directive == "EcoregionsMap", ]
  if (nrow(fire_map) > 0L && nrow(eco_map) > 0L) {
    fm <- masks[[fire_map$abs[[1L]]]]
    em <- masks[[eco_map$abs[[1L]]]]
    if (!is.null(fm) && !is.null(em) && length(fm$mask) == length(em$mask)) {
      gaps <- sum(em$mask & !fm$mask)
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
  problems
}

#' @keywords internal
.landis_check_dynamic_fuels <- function(path, cfg) {
  ## Every modelled species needs a row in the FuelTypes table. The table is keyed by species, and a
  ## species that appears in none of its rows is simply absent from the fuels model -- silently, with
  ## nothing in the logs. The same defect put red alder in a fir fuel group in a sibling project.
  species_file <- landis_directive(fs::path(path, "scenario.txt"), "Species")
  if (is.na(species_file)) {
    return(character(0))
  }
  modelled <- .landis_species_codes(fs::path(path, species_file))
  rows <- .landis_config_block(fs::path(path, cfg), "FuelTypes")
  if (length(modelled) == 0L || length(rows) == 0L) {
    return(character(0))
  }
  covered <- unique(unlist(lapply(rows, function(tok) {
    ## `<index> <base type> <min> to <max> <species>...`
    at <- which(tok == "to")
    if (length(at) == 0L || length(tok) < at[[1L]] + 2L) {
      return(character(0))
    }
    tok[seq(at[[1L]] + 2L, length(tok))]
  })))
  missing <- setdiff(modelled, covered)
  if (length(missing) == 0L) {
    return(character(0))
  }
  sprintf(
    paste0(
      "%s [FuelTypes]: %d modelled species have no fuel type (%s). They are absent from the fuels ",
      "model, with nothing in the logs to say so."
    ),
    cfg,
    length(missing),
    paste(sort(missing), collapse = ", ")
  )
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
