.exts_by_type <- function(extlist, type) {
  lapply(extlist, function(ext) {
    if (ext$type %in% type) ext$scenarioName else NULL
  }) |>
    unlist() |>
    as.list()
}

.exts_files_by_type <- function(extlist, type) {
  lapply(extlist, function(ext) {
    if (ext$type %in% type) ext$files[1] else NULL
  }) |>
    unlist() |>
    as.list()
}

## Scenario-file names of the extensions this package writes, and the table each belongs in. A
## test reads `LandisData`, `scenarioName` and `type` from R/ext_*.R to keep this in step.
.landisExtensionTypes <- c(
  "Biomass Succession" = "succession",
  "DGS Succession" = "succession",
  "ForC Succession" = "succession",
  "NECN Succession" = "succession",
  "PnET-Succession" = "succession",
  "Biomass Browse" = "disturbance",
  "Biomass Harvest" = "disturbance",
  "Climate BDA" = "disturbance",
  "Dynamic Fire System" = "disturbance",
  "Dynamic Fuel System" = "disturbance",
  "EDA" = "disturbance",
  "Forest Roads Simulation" = "disturbance",
  "Hurricane" = "disturbance",
  "Land Use Change" = "disturbance",
  "Linear Wind" = "disturbance",
  "Magic Harvest" = "disturbance",
  "Original Fire" = "disturbance",
  "Original Wind" = "disturbance",
  "Root Rot" = "disturbance",
  "Social Climate Fire" = "disturbance",
  "Local Habitat Output" = "other",
  "Output Biomass" = "other",
  "Output Biomass Community" = "other",
  "Output Biomass Reclass" = "other",
  "Output Biomass-by-Age" = "other",
  "Output Cohort Statistics" = "other",
  "Output Landscape Habitat" = "other",
  "Output Max Species Age" = "other",
  "Output-PnET" = "other",
  "Wildlife Habitat Output" = "other"
)

## Check a scenario file's values as the LANDIS-II v8 core reads them (Library-Core branch v8,
## 6da4194, src/Implementation/main/):
## - ScenarioParser.cs:49-53, EditableScenario.cs:65-70: Duration is an int >= StartTime (0);
## - ScenarioParser.cs:67-70, EditableScenario.cs:164-166, Model.cs:326: CellLength > 0; the
##   parser treats it as optional, but the run fails without it;
## - Model.cs:325-327: the map's own cell size is never read, so CellLength must match it. Only
##   maps with a projected CRS are compared: LANDIS-II's own maps carry no georeferencing;
## - ScenarioParser.cs:104-113, 153-177: an extension in the wrong table is rejected (an output
##   extension in the disturbance table ends that table, so it is refused here too);
## - ScenarioParser.cs:178, 207-215: an extension may be listed once.
## `exts` is a list of extension names by table: `succession`, `disturbance`, `other`.
.checkScenarioInputs <- function(duration, cell_length, ecoregions_map, exts) {
  probs <- .landisProblems()
  num1 <- function(x) length(x) == 1L && is.numeric(x) && is.finite(x)

  okDur <- num1(duration) &&
    duration == round(duration) &&
    duration >= 0 &&
    duration <= .Machine$integer.max
  probs$add(
    !okDur,
    "Duration must be a whole number of years, 0 or more",
    "Duration",
    deparse1(duration)
  )

  okCell <- num1(cell_length) && cell_length > 0
  probs$add(
    !okCell,
    "CellLength must be a number greater than 0 (a run without it fails)",
    "CellLength",
    deparse1(cell_length)
  )
  r <- if (okCell && length(ecoregions_map) == 1L) {
    tryCatch(terra::rast(ecoregions_map), error = function(e) NULL)
  }
  if (!is.null(r) && nzchar(terra::crs(r)) && !isTRUE(terra::is.lonlat(r))) {
    res <- terra::res(r)
    tol <- 1e-6 * cell_length
    probs$add(
      abs(res[1] - res[2]) > tol || abs(res[1] - cell_length) > tol,
      "CellLength must equal the ecoregions map's square cell size",
      "CellLength",
      sprintf("%s m; map cells %s x %s", cell_length, res[1], res[2])
    )
  }

  for (tbl in c("succession", "disturbance", "other")) {
    nm <- as.character(exts[[tbl]])
    type <- unname(.landisExtensionTypes[nm])
    probs$add(
      !is.na(type) & type != tbl,
      sprintf("%s table lists an extension of another type", tbl),
      nm,
      type
    )
  }
  sd <- as.character(c(exts$succession, exts$disturbance))
  probs$add(duplicated(sd), "extension listed twice", sd)
  oth <- as.character(exts$other)
  probs$add(duplicated(oth), "extension listed twice", oth)
  probs$stop_if_any("scenario inputs")

  unknown <- setdiff(unlist(exts), names(.landisExtensionTypes))
  if (length(unknown) > 0L) {
    warning(
      "extension names landisutils does not write, so cannot check: ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

## Quote a path for an extension table when it contains whitespace: the scenario parser reads one
## word per column (Library-Core v8 src/Implementation/main/ScenarioParser.cs:197-202).
.quotePath <- function(x) {
  ifelse(grepl("[[:space:]]", x), paste0("\"", x, "\""), x)
}

#' Create LANDIS-II scenario files
#'
#' @param name Character. Label to use as a filename and label for this scenario.
#'
#' @param extensions List of [LandisExtension] objects.
#'
#' @param climate_config [LandisClimateConfig] object.
#'
#' @template param_path
#'
#' @param ... Arguments passed to other functions:
#'   - `CellLength` Numeric. Size of ecoregion raster cells (in $m$). Required; it must equal
#'     the ecoregions map's cell size when that map has a projected CRS;
#'   - `DisturbancesRandomOrder` Logical. Should disturbances be applied in a random order?
#'     Defaults to `FALSE`, as in LANDIS-II;
#'   - `Duration` Numeric. Number of years to run the simulation (a whole number, 0 or more);
#'   - `EcoregionsFiles` List of length 2 containing character file paths;
#'   - `RandomNumberSeed` Integer. Seed used to initialize the LANDIS-II random number generator;
#'   - `SpeciesInputFile` Character. Path to input file;
#'
#' @param validate Logical. Run [validate_landis_scenario()] on the assembled
#'   directory before returning. Defaults to `getOption("landisutils.validate_scenario", TRUE)`.
#'   Set `FALSE` when the referenced input files are deliberately stubs (as in
#'   this package's own tests of config-file generation).
#'
#' @template return_file
#'
#' @export
scenario <- function(
  name = NULL,
  extensions = NULL,
  climate_config = NULL,
  path = NULL,
  ...,
  validate = getOption("landisutils.validate_scenario", TRUE)
) {
  dots <- list(...)

  stopifnot(
    !is.null(name),
    length(name) == 1,
    is.character(name),

    !is.null(extensions),
    is.list(extensions),

    !is.null(climate_config),
    is(climate_config, "LandisClimateConfig"),

    !is.null(path),
    length(path) == 1,
    is.character(path),

    ## mandatory dots params
    !is.null(dots$Duration),
    length(dots$Duration) == 1,
    is.numeric(dots$Duration),

    !is.null(dots$EcoregionsFiles),
    length(dots$EcoregionsFiles) == 2,
    all(is.character(dots$EcoregionsFiles)),

    !is.null(dots$SpeciesInputFile),
    length(dots$SpeciesInputFile) == 1,
    is.character(dots$SpeciesInputFile)
  )
  path <- .checkPath(path)

  ## optional dots params
  if (!is.null(dots$RandomNumberSeed)) {
    stopifnot(
      length(dots$RandomNumberSeed) == 1,
      is.numeric(dots$RandomNumberSeed),
      dots$RandomNumberSeed > 0
    )
  }

  ## ensure *relative* file paths inserted into config files
  dots$SpeciesInputFile <- fs::path_rel(dots$SpeciesInputFile, path)
  dots$EcoregionsFiles <- fs::path_rel(dots$EcoregionsFiles, path)

  ## extract extensions by type, and pass each as `list(<ext_name> = <ext_file>)`
  succession_exts <- .exts_files_by_type(extensions, "succession")
  names(succession_exts) <- .exts_by_type(extensions, "succession")

  disturbance_exts <- .exts_files_by_type(extensions, "disturbance")
  names(disturbance_exts) <- .exts_by_type(extensions, "disturbance")

  other_exts <- .exts_files_by_type(extensions, "other")
  names(other_exts) <- .exts_by_type(extensions, "other")

  .checkScenarioInputs(
    dots$Duration,
    dots$CellLength,
    dots$EcoregionsFiles[2],
    list(
      succession = names(succession_exts),
      disturbance = names(disturbance_exts),
      other = names(other_exts)
    )
  )

  file <- file.path(path, glue::glue("{name}.txt"))
  writeLines(
    c(
      insertLandisData("Scenario"),
      insertValue("Duration", dots$Duration),
      insertSpeciesDataFile(dots$SpeciesInputFile, core = TRUE),
      insertEcoregionsFiles(dots$EcoregionsFiles),
      insertValue("CellLength", dots$CellLength),
      insertSuccessionExtensions(succession_exts),
      insertDisturbanceExtensions(disturbance_exts),
      ## LANDIS-II defaults it to no (EditableScenario.cs:335-336)
      insertValue("DisturbancesRandomOrder", yesno(dots$DisturbancesRandomOrder %||% FALSE)),
      insertOtherExtensions(other_exts),
      insertRandomNumberSeed(dots$RandomNumberSeed)
    ),
    file
  )

  scenario <- LandisScenario$new(path = path, extensions = extensions)
  scenario$add_file(basename(file))
  scenario$add_file(climate_config$files)
  scenario$add_file(dots$EcoregionsFiles)
  scenario$add_file(dots$SpeciesInputFile)
  scenario$add_file(scenario$list_files(full.names = FALSE)) ## extensions' files

  ## Write output_manifest.txt listing all fixed-name run-time output files.
  ## Map files with timestep-dependent names (e.g. BiomassC-10.tif) are NOT
  ## included here; tar_landis() discovers them via output_dir scan instead.
  all_output_files <- unique(c(
    scenario$output_files,
    lapply(extensions, function(ext) ext$output_files) |> unlist()
  ))
  manifest <- file.path(path, "output_manifest.txt")
  writeLines(all_output_files, manifest)
  scenario$add_file("output_manifest.txt")

  if (isTRUE(validate)) {
    validate_landis_scenario(path, scenario_file = basename(file))
  }

  return(scenario)
}

#' Specify Scenario Extensions Tables
#'
#' A scenario must specify exactly one succession extension,
#' zero or more disturbance extensions, and zero or more other extensions.
#'
#' @param exts Named list of extensions specifying the initialization file to use.
#'
#' @template return_insert
#'
#' @examples
#' list("Biomass Succession" = "biomass-succession.txt") |>
#'   insertSuccessionExtensions()
#'
#' list(
#'   "Base Fire" = "base-fire.txt",
#'   "Base Harvest" = "base-harvest.txt"
#' ) |>
#'   insertDisturbanceExtensions()
#'
#' list(
#'   "Output Biomass By Age" = "output-biomass-by-age.txt",
#'   "Output Cohort Statistics" = "output-cohort-statistics.txt"
#' ) |>
#'   insertOtherExtensions()
#'
#' @export
#' @rdname insertExtensions
insertSuccessionExtensions <- function(exts = NULL) {
  stopifnot(
    !is.null(exts),
    !is.null(names(exts)),
    length(exts) == 1 ## can only use one succession extension
  )

  c(
    glue::glue(">> Succession Extension    Initialization File"),
    glue::glue(">> --------------------    -------------------"),
    glue::glue("   \"{names(exts)}\"        {.quotePath(exts)}"),
    glue::glue("") ## add blank line after each item group
  )
}

#' @export
#' @rdname insertExtensions
insertDisturbanceExtensions <- function(exts = NULL) {
  if (!is.null(exts) && !is.null(names(exts))) {
    c(
      glue::glue(">> Disturbance Extensions    Initialization File"),
      glue::glue(">> ----------------------    -------------------"),
      lapply(names(exts), function(x) {
        glue::glue("   \"{x}\"        {.quotePath(exts[[x]])}")
      }) |>
        unlist(),
      glue::glue("") ## add blank line after each item group
    )
  } else {
    c(
      glue::glue(">> Disturbance Extensions    Initialization File"),
      glue::glue(">> ----------------------    -------------------"),
      glue::glue("") ## add blank line after each item group
    )
  }
}

#' @export
#' @rdname insertExtensions
insertOtherExtensions <- function(exts = NULL) {
  if (!is.null(exts) && !is.null(names(exts))) {
    c(
      glue::glue(">> Other Extensions            Initialization File"),
      glue::glue(">> ------------------------    -----------------------"),
      lapply(names(exts), function(x) {
        glue::glue("   \"{x}\"        {.quotePath(exts[[x]])}")
      }) |>
        unlist(),
      glue::glue("") ## add blank line after each item group
    )
  } else {
    c(
      glue::glue(">> Other Extensions            Initialization File"),
      glue::glue(">> ------------------------    -----------------------"),
      glue::glue("") ## add blank line after each item group
    )
  }
}

#' Specify Scenario `RandomNumberSeed`
#'
#' Optional.
#'
#' @param seed Integer (>0). Seed to initialize LANDIS-II random number generator.
#'
#' @template return_file
#'
#' @export
insertRandomNumberSeed <- function(seed) {
  if (is.null(seed)) {
    c(
      glue::glue(">> RandomNumberSeed    4357  << optional parameter"),
      glue::glue("") ## add blank line after each item group
    )
  } else {
    seed <- as.integer(seed)
    stopifnot(seed > 0)

    c(
      glue::glue("RandomNumberSeed    {seed}  << optional parameter"),
      glue::glue("") ## add blank line after each item group
    )
  }
}

#' Write a LANDIS-II `scenario.txt` file (lower-level helper)
#'
#' Generates a `scenario.txt` in `path` using the `insert*()` helpers.
#' Lower-level than [scenario()]: takes already-written extension config-file
#' paths (named character vectors keyed by extension name) rather than R6
#' [LandisExtension] objects. Useful when project pipelines write extension
#' configs in separate `targets`-managed steps and just want to assemble the
#' top-level scenario file from those paths.
#'
#' The `RandomNumberSeed` line is written in commented-out form so that
#' [landis_replicate()] can overwrite it with a per-replicate deterministic
#' seed (controlled by its `base_seed` argument).
#'
#' @param path Character. Scenario directory path (absolute or relative).
#' @param duration Integer. Simulation duration in years.
#' @param cell_length Numeric. Raster cell size in metres. It must equal the
#'   cell size of the ecoregions map when that map has a projected CRS:
#'   LANDIS-II takes cell area from this value, not from the map.
#' @param species_file Character. Path to the core species input file.
#' @param ecoregions_files Character vector of length 2: paths to the
#'   ecoregions text file and the ecoregions raster map.
#' @param succession_ext_files Named character vector. Names are extension
#'   names (e.g. `"ForC Succession"`); values are absolute paths to the
#'   per-extension init files. Exactly one entry is required.
#' @param disturbance_ext_files,other_ext_files Named character vector or
#'   `NULL`. Same structure as `succession_ext_files`; zero or more entries.
#' @param output_manifest Character vector of fixed-name output files (paths
#'   relative to each replicate directory) that the scenario will produce at
#'   run time. Written to `output_manifest.txt` so [tar_landis()] can track
#'   these files alongside the recursive `output_dir` scan.
#' @param validate Logical. Run [validate_landis_scenario()] on the assembled
#'   directory before returning. Defaults to
#'   `getOption("landisutils.validate_scenario", TRUE)`. This is the path the
#'   Dynamic Fire calibration assembles its scenarios through, so it is where
#'   validation catches a mirrored initial-communities map swapped in from a
#'   spinup snapshot.
#'
#' @returns Character scalar: absolute path to the written `scenario.txt`.
#'
#' @family LANDIS-II execution helpers
#' @seealso [scenario()], [validate_landis_scenario()]
#'
#' @export
write_landis_scenario_file <- function(
  path,
  duration,
  cell_length,
  species_file,
  ecoregions_files,
  succession_ext_files,
  disturbance_ext_files = NULL,
  other_ext_files = NULL,
  output_manifest = character(0),
  validate = getOption("landisutils.validate_scenario", TRUE)
) {
  path <- fs::path_real(path)
  out_file <- fs::path(path, "scenario.txt")

  if (length(output_manifest) > 0L) {
    writeLines(output_manifest, fs::path(path, "output_manifest.txt"))
  }

  make_rel_list <- function(named_files) {
    named_files <- named_files[nzchar(named_files)]
    if (is.null(named_files) || length(named_files) == 0L) {
      return(NULL)
    }
    vals <- vapply(named_files, function(f) fs::path_rel(fs::path_real(f), path), character(1))
    as.list(stats::setNames(vals, names(named_files)))
  }

  succession_rel <- make_rel_list(succession_ext_files)
  disturbance_rel <- make_rel_list(disturbance_ext_files)
  other_rel <- make_rel_list(other_ext_files)

  .checkScenarioInputs(
    duration,
    cell_length,
    ecoregions_files[2],
    list(
      succession = names(succession_rel),
      disturbance = names(disturbance_rel),
      other = names(other_rel)
    )
  )

  writeLines(
    c(
      insertLandisData("Scenario"),
      insertValue("Duration", as.integer(duration)),
      insertSpeciesDataFile(fs::path_rel(fs::path_real(species_file), path), core = TRUE),
      insertEcoregionsFiles(fs::path_rel(fs::path_real(ecoregions_files), path)),
      insertValue("CellLength", cell_length),
      insertSuccessionExtensions(succession_rel),
      insertDisturbanceExtensions(disturbance_rel),
      insertValue("DisturbancesRandomOrder", yesno(FALSE)),
      insertOtherExtensions(other_rel),
      insertRandomNumberSeed(NULL)
    ),
    out_file
  )

  if (isTRUE(validate)) {
    validate_landis_scenario(path, scenario_file = basename(out_file))
  }

  out_file
}
