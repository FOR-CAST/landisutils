#' Disturbance pool reductions used in `DisturbanceReductions`
#'
#' Rows of the PnET-Succession `DisturbanceReductions` table (§10 of the
#' user guide). Each row specifies how a disturbance type partitions biomass
#' into / out of the dead pools.
#'
#' @keywords internal
.pnetDisturbancePools <- c(
  "WoodReduction",
  "FolReduction",
  "RootReduction",
  "DeadWoodReduction",
  "LitterReduction"
)

#' PnET-Succession Extension
#'
#' Builds the LANDIS-II PnET-Succession v6.0 extension input file
#' (compatible with LANDIS-II v8). The top-level `PnET-Succession` parameters
#' are written via this class' `$write()` method; auxiliary inputs (PnET
#' generic / species / ecoregion parameters, disturbance reductions,
#' Saxton-and-Rawls soil parameters, climate, and PnET output sites) are
#' written by the companion `prep*()` helpers.
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II PnET-Succession v6.0 Extension User Guide
#'   <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/blob/master/deploy/docs/LANDIS-II%20PnET-Succession%20v6.0%20User%20Guide%20Jan21%202026.pdf>
#'
#' @seealso
#' Helpers that prepare inputs for this extension:
#' [prepPnETGenericParameters()],
#' [prepPnETSpeciesParameters()],
#' [prepPnETEcoregionParameters()],
#' [prepPnETDisturbanceReductions()],
#' [prepPnETClimateFile()],
#' [prepPNEToutputsites()].
#' Shared scenario inputs:
#' [prepClimateConfig()],
#' [prepInitialCommunities()].
#'
#' @family PnET Succession helpers
#'
#' @export
PnETSuccession <- R6Class(
  "PnETSuccession",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer. Succession timestep in years (recommended <= 10).
    #' @param StartYear Integer. Climate year in which the simulation begins, from 1
    #'   to 9999. Spin-up starts `StartYear - (oldest initial cohort age - 1)` years
    #'   earlier, so it must be at least that age.
    #' @template param_SeedingAlgorithm
    #' @param Latitude (Optional) Numeric. Global study-site latitude in degrees,
    #'   0 to 90. Can instead be set per ecoregion in the `EcoregionParameters`
    #'   file, or in the generic parameters file, but in only one of the three.
    #' @param PNEToutputsites (Optional) Character. Relative file path to the
    #'   `PNEToutputsites` input file (see §12 of the user guide).
    #' @param InitialCommunities Character. Relative file path to the
    #'   initial communities CSV (see §4 of the user guide).
    #' @param InitialCommunitiesMap Character. Relative file path to the
    #'   initial communities raster.
    #' @param LitterMap (Optional) Character. Relative file path to the
    #'   initial leaf litter map ($g/m^2$).
    #' @param WoodyDebrisMap (Optional) Character. Relative file path to the
    #'   initial dead woody debris map ($g/m^2$).
    #' @param PnETGenericParameters (Optional) Character. Relative file path
    #'   to the PnET generic parameters file (§7).
    #' @param PnETSpeciesParameters Character. Relative file path to the PnET
    #'   species parameters file (§8).
    #' @param EcoregionParameters Character. Relative file path to the PnET
    #'   ecoregion parameters file (§9).
    #' @param DisturbanceReductions (Optional) Character. Relative file path
    #'   to the disturbance reductions file (§10).
    #' @param ClimateConfigFile (Optional) Character. Relative file path to
    #'   the LANDIS-II climate library configuration file. When omitted, the
    #'   climate file(s) referenced from `EcoregionParameters` are used.
    #' @param SaxtonAndRawlsParameters (Optional) Character. Relative file
    #'   path to an override Saxton-and-Rawls soil parameter file.
    #' @param CohortBinSize (Optional) Integer. Number of years represented
    #'   by an age cohort; must be `>= Timestep`.
    initialize = function(
      path = NULL,
      Timestep = 10L,
      StartYear = NULL,
      SeedingAlgorithm = NULL,
      Latitude = NULL,
      PNEToutputsites = NULL,
      InitialCommunities = NULL,
      InitialCommunitiesMap = NULL,
      LitterMap = NULL,
      WoodyDebrisMap = NULL,
      PnETGenericParameters = NULL,
      PnETSpeciesParameters = NULL,
      EcoregionParameters = NULL,
      DisturbanceReductions = NULL,
      ClimateConfigFile = NULL,
      SaxtonAndRawlsParameters = NULL,
      CohortBinSize = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      private$.LandisData <- "PnET-Succession"
      self$Timestep <- Timestep

      self$type <- "succession"
      self$path <- path
      self$files <- "pnet-succession.txt" ## file won't exist yet

      ## additional fields for this extension
      self$StartYear <- StartYear
      self$SeedingAlgorithm <- SeedingAlgorithm %||% "WardSeedDispersal"
      self$Latitude <- Latitude
      self$PNEToutputsites <- PNEToutputsites
      self$InitialCommunities <- InitialCommunities
      self$InitialCommunitiesMap <- InitialCommunitiesMap
      self$LitterMap <- LitterMap
      self$WoodyDebrisMap <- WoodyDebrisMap
      self$PnETGenericParameters <- PnETGenericParameters
      self$PnETSpeciesParameters <- PnETSpeciesParameters
      self$EcoregionParameters <- EcoregionParameters
      self$DisturbanceReductions <- DisturbanceReductions
      self$ClimateConfigFile <- ClimateConfigFile
      self$SaxtonAndRawlsParameters <- SaxtonAndRawlsParameters
      self$CohortBinSize <- CohortBinSize
    },

    #' @description Write extension inputs to disk, then check the parameter
    #'   files it names against each other with [check_pnet_parameters()]. Every
    #'   file named must exist, and when no `ClimateConfigFile` is used, so must
    #'   a `ClimateFileName` that applies to every ecoregion (set in the generic
    #'   file or in a one-row ecoregion file). The climate files found are
    #'   registered with the others; [validate_landis_scenario()] checks those of
    #'   each active ecoregion.
    write = function() {
      stopifnot(
        !is.null(self$StartYear),
        !is.null(self$SeedingAlgorithm),
        !is.null(self$InitialCommunities),
        !is.null(self$InitialCommunitiesMap),
        !is.null(self$PnETSpeciesParameters),
        !is.null(self$EcoregionParameters)
      )

      ## the extension counts the tokens on each line of its main file, ignoring quotes
      path_fields <- c(
        "PNEToutputsites",
        "InitialCommunities",
        "InitialCommunitiesMap",
        "LitterMap",
        "WoodyDebrisMap",
        "PnETGenericParameters",
        "PnETSpeciesParameters",
        "EcoregionParameters",
        "DisturbanceReductions",
        "ClimateConfigFile",
        "SaxtonAndRawlsParameters"
      )
      paths <- unlist(lapply(path_fields, function(f) {
        if (!is.null(self[[f]])) stats::setNames(self[[f]], f)
      }))
      ws <- paths[grepl("\\s", paths)]
      if (length(ws) > 0L) {
        stop(
          "PnET-Succession cannot read a file path containing whitespace: ",
          paste0(names(ws), " = '", ws, "'", collapse = ", ")
        )
      }
      ## every named file is registered below, so each must exist; check before writing
      absent <- paths[!file.exists(file.path(self$path, paths))]
      if (length(absent) > 0L) {
        stop(
          "PnET-Succession input files not found: ",
          paste0(names(absent), " = '", absent, "'", collapse = ", ")
        )
      }
      ## without the climate library, each active ecoregion's ClimateFileName is read at start-up,
      ## and inactive ones skipped (ObservedClimate.cs:107-118). Which are active is not known
      ## here, so only a file every ecoregion reads must exist; validate_landis_scenario() checks
      ## the rest.
      climate <- character(0)
      if (is.null(self$ClimateConfigFile)) {
        eco <- read_pnet_parameters(file.path(self$path, self$EcoregionParameters))
        gen <- if (!is.null(self$PnETGenericParameters)) {
          read_pnet_parameters(file.path(self$path, self$PnETGenericParameters))
        }
        climate <- .pnetClimateFileNames(list(eco, gen))
        every <- .pnetClimateFileNames(list(if (nrow(eco$table) == 1L) eco, gen))
        found <- file.exists(file.path(self$path, climate))
        absent <- intersect(climate[!found], every)
        if (length(absent) > 0L) {
          stop("PnET-Succession climate files not found: ", paste(absent, collapse = ", "))
        }
        climate <- climate[found]
      }

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          ## PnET-Succession's parser is table-based: it requires a 2-line
          ## "PnET-Succession  Value" / "<<---" header immediately after the
          ## LandisData line, then reads each subsequent `<key> <value>` pair
          ## as a row. Without this header it aborts with "Expecting keyword
          ## PnET-Succession in headerline".
          glue::glue("PnET-Succession    Value"),
          glue::glue("<<-----------------------------"),
          glue::glue(""),
          insertValue("Timestep", self$Timestep),
          insertValue("StartYear", self$StartYear),
          insertValue("SeedingAlgorithm", self$SeedingAlgorithm),
          if (!is.null(self$Latitude)) insertValue("Latitude", self$Latitude),
          if (!is.null(self$PNEToutputsites)) {
            insertFile("PNEToutputsites", self$PNEToutputsites)
          },
          insertFile("InitialCommunities", self$InitialCommunities),
          insertFile("InitialCommunitiesMap", self$InitialCommunitiesMap),
          if (!is.null(self$LitterMap)) insertFile("LitterMap", self$LitterMap),
          if (!is.null(self$WoodyDebrisMap)) {
            insertFile("WoodyDebrisMap", self$WoodyDebrisMap)
          },
          if (!is.null(self$PnETGenericParameters)) {
            insertFile("PnETGenericParameters", self$PnETGenericParameters)
          },
          insertFile("PnETSpeciesParameters", self$PnETSpeciesParameters),
          insertFile("EcoregionParameters", self$EcoregionParameters),
          if (!is.null(self$DisturbanceReductions)) {
            insertFile("DisturbanceReductions", self$DisturbanceReductions)
          },
          if (!is.null(self$ClimateConfigFile)) {
            insertFile("ClimateConfigFile", self$ClimateConfigFile)
          },
          if (!is.null(self$SaxtonAndRawlsParameters)) {
            insertFile("SaxtonAndRawlsParameters", self$SaxtonAndRawlsParameters)
          },
          if (!is.null(self$CohortBinSize)) {
            insertValue("CohortBinSize", self$CohortBinSize)
          }
        ),
        file.path(self$path, self$files[1])
      )

      ## the extension reads these files into one parameter set: check them together
      in_path <- function(f) if (!is.null(f)) file.path(self$path, f)
      check_pnet_parameters(
        main = file.path(self$path, self$files[1]),
        species = in_path(self$PnETSpeciesParameters),
        generic = in_path(self$PnETGenericParameters),
        ecoregion = in_path(self$EcoregionParameters),
        climate_config = !is.null(self$ClimateConfigFile)
      )

      ## register input files so the scenario can collect them
      self$add_file(self$InitialCommunities)
      self$add_file(self$InitialCommunitiesMap)
      if (!is.null(self$PNEToutputsites)) {
        self$add_file(self$PNEToutputsites)
      }
      if (!is.null(self$LitterMap)) {
        self$add_file(self$LitterMap)
      }
      if (!is.null(self$WoodyDebrisMap)) {
        self$add_file(self$WoodyDebrisMap)
      }
      if (!is.null(self$PnETGenericParameters)) {
        self$add_file(self$PnETGenericParameters)
      }
      self$add_file(self$PnETSpeciesParameters)
      self$add_file(self$EcoregionParameters)
      if (!is.null(self$DisturbanceReductions)) {
        self$add_file(self$DisturbanceReductions)
      }
      if (!is.null(self$ClimateConfigFile)) {
        self$add_file(self$ClimateConfigFile)
      }
      if (!is.null(self$SaxtonAndRawlsParameters)) {
        self$add_file(self$SaxtonAndRawlsParameters)
      }
      for (f in climate) {
        self$add_file(f)
      }

      return(invisible(self))
    }
  ),

  private = list(
    .StartYear = NULL,
    .SeedingAlgorithm = NULL,
    .Latitude = NULL,
    .PNEToutputsites = NULL,
    .InitialCommunities = NULL,
    .InitialCommunitiesMap = NULL,
    .LitterMap = NULL,
    .WoodyDebrisMap = NULL,
    .PnETGenericParameters = NULL,
    .PnETSpeciesParameters = NULL,
    .EcoregionParameters = NULL,
    .DisturbanceReductions = NULL,
    .ClimateConfigFile = NULL,
    .SaxtonAndRawlsParameters = NULL,
    .CohortBinSize = NULL
  ),

  active = list(
    #' @field StartYear Integer. Climate year in which the simulation begins.
    StartYear = function(value) {
      if (missing(value)) {
        return(private$.StartYear)
      } else {
        if (is.null(value)) {
          private$.StartYear <- NULL
          return(invisible())
        }
        ## a DateTime year (PlugIn.cs:185); a year given as text is read as a number
        if (is.character(value)) {
          num <- suppressWarnings(as.numeric(value))
          if (length(value) != 1L || is.na(num)) {
            stop(
              "StartYear must be a whole number from 1 to 9999; got '",
              paste(value, collapse = "', '"),
              "'",
              call. = FALSE
            )
          }
          value <- num
        }
        .checkValue(value, "StartYear", 1, 9999, whole = TRUE)
        private$.StartYear <- as.integer(value)
      }
    },

    #' @template field_SeedingAlgorithm
    SeedingAlgorithm = function(value) {
      if (missing(value)) {
        return(private$.SeedingAlgorithm)
      } else {
        .checkSeedingAlgorithm(value)
        private$.SeedingAlgorithm <- value
      }
    },

    #' @field Latitude Numeric (optional). Degrees, 0 to 90.
    Latitude = function(value) {
      if (missing(value)) {
        return(private$.Latitude)
      } else {
        if (is.null(value)) {
          private$.Latitude <- NULL
          return(invisible())
        }
        if (!is.numeric(value) || length(value) != 1L || is.na(value) || value < 0 || value > 90) {
          stop("Latitude must be a number from 0 to 90; PnET-Succession rejects southern latitudes")
        }
        private$.Latitude <- value
      }
    },

    #' @field PNEToutputsites Character (optional). Relative file path.
    PNEToutputsites = function(value) {
      if (missing(value)) {
        return(private$.PNEToutputsites)
      } else {
        private$.PNEToutputsites <- if (is.null(value)) NULL else .relPath(value, self$path)
      }
    },

    #' @field InitialCommunities Character. Relative file path.
    InitialCommunities = function(value) {
      if (missing(value)) {
        return(private$.InitialCommunities)
      } else {
        .checkCommunitiesCsv(value)
        private$.InitialCommunities <- if (is.null(value)) NULL else .relPath(value, self$path)
      }
    },

    #' @field InitialCommunitiesMap Character. Relative file path.
    InitialCommunitiesMap = function(value) {
      if (missing(value)) {
        return(private$.InitialCommunitiesMap)
      } else {
        private$.InitialCommunitiesMap <- if (is.null(value)) NULL else .relPath(value, self$path)
      }
    },

    #' @field LitterMap Character (optional). Relative file path.
    LitterMap = function(value) {
      if (missing(value)) {
        return(private$.LitterMap)
      } else {
        private$.LitterMap <- if (is.null(value)) NULL else .relPath(value, self$path)
      }
    },

    #' @field WoodyDebrisMap Character (optional). Relative file path.
    WoodyDebrisMap = function(value) {
      if (missing(value)) {
        return(private$.WoodyDebrisMap)
      } else {
        private$.WoodyDebrisMap <- if (is.null(value)) NULL else .relPath(value, self$path)
      }
    },

    #' @field PnETGenericParameters Character (optional). Relative file path.
    PnETGenericParameters = function(value) {
      if (missing(value)) {
        return(private$.PnETGenericParameters)
      } else {
        private$.PnETGenericParameters <- if (is.null(value)) NULL else .relPath(value, self$path)
      }
    },

    #' @field PnETSpeciesParameters Character. Relative file path.
    PnETSpeciesParameters = function(value) {
      if (missing(value)) {
        return(private$.PnETSpeciesParameters)
      } else {
        private$.PnETSpeciesParameters <- if (is.null(value)) NULL else .relPath(value, self$path)
      }
    },

    #' @field EcoregionParameters Character. Relative file path.
    EcoregionParameters = function(value) {
      if (missing(value)) {
        return(private$.EcoregionParameters)
      } else {
        private$.EcoregionParameters <- if (is.null(value)) NULL else .relPath(value, self$path)
      }
    },

    #' @field DisturbanceReductions Character (optional). Relative file path.
    DisturbanceReductions = function(value) {
      if (missing(value)) {
        return(private$.DisturbanceReductions)
      } else {
        private$.DisturbanceReductions <- if (is.null(value)) NULL else .relPath(value, self$path)
      }
    },

    #' @field ClimateConfigFile Character (optional). Relative file path.
    ClimateConfigFile = function(value) {
      if (missing(value)) {
        return(private$.ClimateConfigFile)
      } else {
        private$.ClimateConfigFile <- if (is.null(value)) NULL else .relPath(value, self$path)
      }
    },

    #' @field SaxtonAndRawlsParameters Character (optional). Relative file path.
    SaxtonAndRawlsParameters = function(value) {
      if (missing(value)) {
        return(private$.SaxtonAndRawlsParameters)
      } else {
        private$.SaxtonAndRawlsParameters <- if (is.null(value)) {
          NULL
        } else {
          .relPath(value, self$path)
        }
      }
    },

    #' @field CohortBinSize Integer (optional). Must be `>= Timestep`.
    CohortBinSize = function(value) {
      if (missing(value)) {
        return(private$.CohortBinSize)
      } else {
        if (is.null(value)) {
          private$.CohortBinSize <- NULL
          return(invisible())
        }
        stopifnot(as.integer(value) >= self$Timestep)
        private$.CohortBinSize <- as.integer(value)
      }
    }
  )
)

#' Prepare PnET-Succession Generic Parameters file
#'
#' Writes a `PnETGenericParameters`-format text file (§7 of the
#' user guide). Any parameter omitted falls back to the defaults provided in
#' `PnETGenericDefaultParameters.txt` shipped with the extension. Names are
#' matched ignoring case. A species parameter set here applies to every
#' species: `r .fmtKeys(.pnetSpeciesKeys)`. These are set only here:
#' `r .fmtKeys(.pnetGenericOnlyKeys)`. An ecoregion parameter set here applies
#' to every ecoregion: `r .fmtKeys(.pnetEcoregionKeys)`.
#'
#' @param params Named list (or two-column `data.frame` with columns `name` and
#'   `value`) of generic-parameter settings. Names must be drawn from the
#'   allowed parameter lists above and are written in upstream casing. Values
#'   for `r .fmtKeys(.pnetBooleanKeys)` are written `true` or `false` via
#'   [truefalse()]; `Parallel` takes `TRUE`, `FALSE` or a whole number of
#'   threads >= 1. Values must be ones the extension accepts: numbers in the
#'   ranges it enforces (e.g. `MaxCanopyLayers` a whole number from 0 to 20,
#'   `IMAX` from 1 to 65535), `PARunits` `umol` or `W/m2`, a `Lifeform` naming at
#'   most one of `dark`, `light`, `decid`, `ground` and `open`, and divisors such
#'   as `HalfSat`, `DNSC`, `CFracBiomass` and `FrActWd` above 0.
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @family PnET Succession helpers
#'
#' @export
prepPnETGenericParameters <- function(params = NULL, path, filename = "PnETGenericParameters.txt") {
  if (is.data.frame(params)) {
    stopifnot(ncol(params) == 2L)
    nm <- as.character(params[[1L]])
    vl <- params[[2L]]
    params <- stats::setNames(as.list(vl), nm)
  }

  stopifnot(is.list(params), !is.null(names(params)))
  keys <- c(.pnetSpeciesKeys, .pnetGenericOnlyKeys, .pnetEcoregionKeys)
  matched <- .pnetKeyMatch(names(params), keys)
  unknown <- names(params)[is.na(matched)]
  if (length(unknown) > 0L) {
    stop(
      "unknown PnETGenericParameters: ",
      paste(unknown, collapse = ", "),
      ". Allowed: ",
      paste(keys, collapse = ", ")
    )
  }
  dups <- unique(matched[duplicated(matched)])
  if (length(dups) > 0L) {
    stop("PnETGenericParameters provided twice: ", paste(dups, collapse = ", "))
  }
  names(params) <- matched

  values <- vapply(matched, function(k) .pnetGenericValue(k, params[[k]]), character(1))
  .pnetCheckValues(as.list(values), NULL, "PnETGenericParameters")
  rendered <- paste0(matched, "  ", values)

  file <- file.path(path, filename)
  writeLines(
    c(
      insertLandisData("PnETGenericParameters"),
      "PnETGenericParameters Value",
      ">>----------------------------",
      rendered,
      ""
    ),
    file
  )

  return(file)
}

#' Prepare PnET-Succession Species Parameters file
#'
#' Writes the PnET species parameters file (§8 of the user guide). One
#' row per species, keyed by `SpeciesCode`. Allowed columns, matched ignoring
#' case and written in upstream casing: `r .fmtKeys(.pnetSpeciesKeys)`.
#' Unknown columns trigger an error, as do missing values, values containing
#' whitespace and values the extension rejects or divides by: `HalfSat`, `DNSC`,
#' `CFracBiomass` and `FrActWd` must be above 0, `FracBelowG` below 1, `MaxLAI`
#' above 0 or -9999, `Lifeform` must name at most one of `dark`, `light`,
#' `decid`, `ground` and `open`, and `O3StomataSens` must be one of
#' `r .fmtKeys(.pnetO3StomataSens)` or `NA`. Columns may be left out when the
#' generic parameters file sets them; `r .fmtKeys(.pnetRequiredKeys)` have no
#' default and must be set in one of the two files. [check_pnet_parameters()]
#' checks values across the two files.
#'
#' @param df `data.frame` with one row per species. The first column must be
#'   `SpeciesCode` (species name as it appears in the LANDIS-II species file).
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @family PnET Succession helpers
#'
#' @export
prepPnETSpeciesParameters <- function(df = NULL, path, filename = "PnETSpeciesParameters.txt") {
  df <- .pnetTableColumns(df, "SpeciesCode", .pnetSpeciesKeys, "PnETSpeciesParameters")
  out <- .pnetFormatTable(df)
  .pnetCheckValues(out[-1L], out[[1L]], "PnETSpeciesParameters")
  .pnetWriteTable(df, "PnETSpeciesParameters", file.path(path, filename))
}

#' Prepare PnET-Succession Ecoregion Parameters file
#'
#' Writes the PnET ecoregion parameters file (§9 of the user guide).
#' One row per active ecoregion. Required columns: `EcoregionName`,
#' `r .fmtKeys(.pnetEcoregionRequired)`. Other allowed columns, matched
#' ignoring case: `r .fmtKeys(.pnetEcoregionKeys)`. `ClimateFileName` is
#' required when the top-level `ClimateConfigFile` is not in use. Values must
#' lie in the ranges the extension enforces, e.g. `RootingDepth` 0 to 1000,
#' `Latitude` 0 to 90 and `PrecipEvents` a whole number from 1 to 100.
#'
#' @param df `data.frame` with one row per ecoregion. The first column must be
#'   `EcoregionName` (matching the ecoregion names in the LANDIS-II ecoregion
#'   input file).
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @family PnET Succession helpers
#'
#' @export
prepPnETEcoregionParameters <- function(df = NULL, path, filename = "EcoregionParameters.txt") {
  df <- .pnetTableColumns(df, "EcoregionName", .pnetEcoregionKeys, "EcoregionParameters")
  missing_required <- setdiff(.pnetEcoregionRequired, names(df))
  if (length(missing_required) > 0L) {
    stop("missing required EcoregionParameters columns: ", paste(missing_required, collapse = ", "))
  }
  out <- .pnetFormatTable(df)
  .pnetCheckValues(out[-1L], out[[1L]], "EcoregionParameters")
  .pnetWriteTable(df, "EcoregionParameters", file.path(path, filename))
}

#' Default PnET-Succession `DisturbanceReductions` table
#'
#' Returns a sensible default [data.frame] for the PnET-Succession
#' `DisturbanceReductions` input file with columns for the four most common
#' disturbance types (`fire`, `wind`, `harvest`, `bda`). Values are taken from the
#' example in §10.1 of the user guide and should be tuned to the
#' study system. The first column (`Pool`) names the dead-pool reduction,
#' drawn from [.pnetDisturbancePools].
#'
#' @returns `data.frame`
#'
#' @family PnET Succession helpers
#'
#' @export
defaultPnETDisturbanceReductions <- function() {
  data.frame(
    Pool = .pnetDisturbancePools,
    fire = c(0.33, 1.00, 0.00, 0.70, 0.90),
    wind = c(0.00, 0.00, 0.00, 0.00, 0.00),
    harvest = c(0.70, 0.00, 0.00, 0.00, 0.10),
    bda = c(0.00, 0.00, 0.00, 0.00, 0.00),
    stringsAsFactors = FALSE
  )
}

#' Prepare PnET-Succession Disturbance Reductions file
#'
#' Writes the disturbance reductions file (§10 of the user guide),
#' which specifies how each disturbance partitions biomass into / out of the
#' dead pools. Rows are any of the five reductions in
#' [.pnetDisturbancePools], written in that order; the other columns are any
#' of the disturbance types the extension reads: `fire`, `wind`, `bda`,
#' `harvest` (matched ignoring case).
#'
#' @param df `data.frame` whose first column is `Pool` (with values in
#'   [.pnetDisturbancePools]) and whose remaining columns are disturbance
#'   types. Use [defaultPnETDisturbanceReductions()] for a starting point.
#'   Reduction values must be in `[0, 1]`.
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @family PnET Succession helpers
#'
#' @export
prepPnETDisturbanceReductions <- function(df = NULL, path, filename = "DisturbanceReductions.txt") {
  if (is.null(df)) {
    df <- defaultPnETDisturbanceReductions()
  }
  stopifnot(is.data.frame(df), nrow(df) > 0L, "Pool" %in% colnames(df), ncol(df) >= 2L)
  df <- as.data.frame(df)

  disturb_cols <- setdiff(colnames(df), "Pool")
  unknown <- disturb_cols[!tolower(disturb_cols) %in% .pnetDisturbanceTypes]
  if (length(unknown) > 0L) {
    stop(
      "unknown DisturbanceReductions columns: ",
      paste(unknown, collapse = ", "),
      ". Allowed: ",
      paste(.pnetDisturbanceTypes, collapse = ", ")
    )
  }
  if (anyDuplicated(tolower(disturb_cols))) {
    stop("DisturbanceReductions columns provided twice: ", paste(disturb_cols, collapse = ", "))
  }
  names(df)[match(disturb_cols, names(df))] <- tolower(disturb_cols)
  disturb_cols <- tolower(disturb_cols)

  bad_pools <- setdiff(df$Pool, .pnetDisturbancePools)
  if (length(bad_pools) > 0L || anyDuplicated(df$Pool)) {
    stop(
      "DisturbanceReductions Pool values must be distinct and drawn from ",
      paste(.pnetDisturbancePools, collapse = ", ")
    )
  }
  for (col in disturb_cols) {
    if (!is.numeric(df[[col]]) || any(df[[col]] < 0 | df[[col]] > 1, na.rm = TRUE)) {
      stop("DisturbanceReductions values must be numbers from 0 to 1, not so in column ", col)
    }
  }

  ## rows in canonical pool order
  df <- df[order(match(df$Pool, .pnetDisturbancePools)), c("Pool", disturb_cols), drop = FALSE]
  .pnetWriteTable(df, "DisturbanceReductions", file.path(path, filename))
}

#' Prepare PnET-Succession Climate input file
#'
#' Writes a space-delimited PnET climate file containing monthly weather
#' observations (§6 of the user guide). This file is referenced from
#' each ecoregion (via `ClimateFileName`) when `ClimateConfigFile` is not
#' in use. The first line is a header; subsequent lines are monthly
#' observations in chronological order. Ozone (`O3`) is optional.
#'
#' @param df `data.frame` with columns `Year`, `Month`, `TMax`, `TMin`, `PAR`,
#'   `Prec`, `CO2`, and optionally `O3`, matched ignoring case; other columns
#'   are dropped with a message. `Year` may be a 4-digit integer or a range
#'   string of the form `"1700-1979"` (see §6.3.1), earlier year first. As the
#'   extension requires, `TMax` must lie from -80 to 80, `TMin` from -80 to
#'   `TMax`, and `O3` must be 0 or more. When any `O3` is above 0, every species
#'   needs an `O3StomataSens`.
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @family PnET Succession helpers
#'
#' @export
prepPnETClimateFile <- function(df = NULL, path, filename = "PnET_climate.txt") {
  stopifnot(is.data.frame(df), nrow(df) > 0L)
  df <- as.data.frame(df)

  cols <- c("Year", "Month", "TMax", "TMin", "PAR", "Prec", "CO2", "O3")
  matched <- .pnetKeyMatch(names(df), cols)
  if (anyNA(matched)) {
    message(
      "prepPnETClimateFile(): dropping columns the climate file does not use: ",
      paste(names(df)[is.na(matched)], collapse = ", ")
    )
  }
  df <- df[!is.na(matched)]
  names(df) <- matched[!is.na(matched)]
  if (anyDuplicated(names(df))) {
    stop(
      "climate columns provided twice: ",
      paste(unique(names(df)[duplicated(names(df))]), collapse = ", ")
    )
  }
  missing_cols <- setdiff(cols[-8L], names(df))
  if (length(missing_cols) > 0L) {
    stop("missing climate columns: ", paste(missing_cols, collapse = ", "))
  }
  ## header in canonical order; O3 trails when present
  df <- df[intersect(cols, names(df))]

  year <- as.character(df$Year)
  bad_year <- !grepl("^[0-9]{4}$|^[0-9]{4}-[0-9]{4}$", year)
  if (any(bad_year)) {
    stop(
      "Year must be a 4-digit year or a range such as 1700-1979, not: ",
      paste(unique(year[bad_year]), collapse = ", ")
    )
  }
  rng <- grepl("-", year, fixed = TRUE)
  ends <- lapply(strsplit(year[rng], "-", fixed = TRUE), as.integer)
  reversed <- vapply(ends, function(e) e[[1L]] > e[[2L]], logical(1))
  if (any(reversed)) {
    stop(
      "Year ranges must run from the earlier year to the later: ",
      paste(unique(year[rng][reversed]), collapse = ", ")
    )
  }
  out <- .pnetFormatTable(df)

  stopifnot(
    all(df$Month >= 1L),
    all(df$Month <= 12L),
    all(df$Month == round(df$Month)),
    all(df$PAR >= 0),
    all(df$Prec >= 0),
    all(df$CO2 > 0)
  )
  if (any(df$TMax < -80 | df$TMax > 80)) {
    stop("TMax must lie from -80 to 80")
  }
  bad_tmin <- df$TMin < -80 | df$TMin > df$TMax
  if (any(bad_tmin)) {
    stop("TMin must lie from -80 to TMax; not so in rows ", paste(which(bad_tmin), collapse = ", "))
  }
  ## ObservedClimate.cs:254
  if ("O3" %in% names(df) && any(df$O3 < 0)) {
    stop("O3 must be 0 or more; not so in rows ", paste(which(df$O3 < 0), collapse = ", "))
  }

  file <- file.path(path, filename)
  writeLines(c(paste(names(df), collapse = " "), do.call(paste, unname(out))), file)

  return(file)
}

#' Prepare PnET-Succession `PNEToutputsites` input file
#'
#' Writes the `PNEToutputsites` input file (§12 of the user guide),
#' which lists individual sites at which detailed PnET output tables are
#' requested. Two coordinate forms are supported:
#'
#' - **map coordinates** (`coords = "map"`): four numeric columns
#'   `MapCoordinatesX`, `MapCoordinatesY`, `MapCoordinatesMaxX`,
#'   `MapCoordinatesMaxY`.
#' - **row/column coordinates** (`coords = "rowcol"`): two integer columns
#'   `Row`, `Column`.
#'
#' @param df `data.frame` whose first column (`Site`) names each site, with
#'   the remaining columns matching `coords`. Site names must be distinct,
#'   ignoring case; `Row`
#'   and `Column` whole numbers of 1 or more, with no two sites on one cell;
#'   `MapCoordinatesX` and `MapCoordinatesY` below `MapCoordinatesMaxX` and
#'   `MapCoordinatesMaxY`. [validate_landis_scenario()] checks that each site is
#'   an active cell of the map.
#' @param coords Character, one of `"map"` or `"rowcol"`. Default `"rowcol"`.
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @family PnET Succession helpers
#'
#' @export
prepPNEToutputsites <- function(
  df = NULL,
  path,
  coords = c("rowcol", "map"),
  filename = "PNEToutputsites.txt"
) {
  coords <- match.arg(coords)
  stopifnot(is.data.frame(df), nrow(df) > 0L, "Site" %in% colnames(df))
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable

  expected <- if (coords == "map") {
    c("Site", "MapCoordinatesX", "MapCoordinatesY", "MapCoordinatesMaxX", "MapCoordinatesMaxY")
  } else {
    c("Site", "Row", "Column")
  }
  missing_cols <- setdiff(expected, colnames(df))
  if (length(missing_cols) > 0L) {
    stop(
      "missing PNEToutputsites columns for coords = '",
      coords,
      "': ",
      paste(missing_cols, collapse = ", ")
    )
  }
  df <- df[, expected, drop = FALSE]

  ## AssignOutputFiles.cs:80-129: names are table labels, and two sites on one cell are one
  ## dictionary key
  p <- .landisProblems()
  ## names are matched ignoring case (Library-PnET-Cohort ParameterTableParser.cs:67)
  site <- as.character(df$Site)
  dups <- unique(site[duplicated(tolower(site))])
  p$add(rep(TRUE, length(dups)), "site names listed twice, ignoring case", dups)
  num <- function(k) suppressWarnings(as.numeric(df[[k]]))
  if (coords == "rowcol") {
    for (k in c("Row", "Column")) {
      v <- num(k)
      p$add(
        is.na(v) | v < 1 | v != round(v),
        paste(k, "must be a whole number of 1 or more"),
        site,
        as.character(df[[k]])
      )
    }
    cell <- paste0("row ", df$Row, ", column ", df$Column)
    groups <- split(site, cell)[unique(cell[duplicated(cell)])]
    p$add(
      rep(TRUE, length(groups)),
      "sites on one cell, which PnET-Succession refuses",
      paste0(vapply(groups, paste, "", collapse = ", "), " (", names(groups), ")")
    )
  } else {
    for (k in expected[-1L]) {
      p$add(is.na(num(k)), paste(k, "must be a number"), site, as.character(df[[k]]))
    }
    for (a in c("X", "Y")) {
      v <- num(paste0("MapCoordinates", a))
      mx <- num(paste0("MapCoordinatesMax", a))
      p$add(
        v >= mx,
        sprintf("MapCoordinates%s must be below MapCoordinatesMax%s", a, a),
        site,
        paste0(v, ", Max", a, " ", mx)
      )
    }
  }
  p$stop_if_any("PNEToutputsites")

  .pnetWriteTable(df, "PNEToutputsites", file.path(path, filename))
}

#' Default PnET-Succession Saxton and Rawls soil parameters
#'
#' The soil texture table PnET-Succession uses to derive water-retention curves
#' when no `SaxtonAndRawlsParameters` file is given: one row per soil code
#' (the `SoilType` values of the ecoregion parameters file), with sand and clay
#' fractions, percent organic matter, a density factor and the gravel fraction.
#'
#' @returns tibble with columns `SoilCode`, `Sand`, `Clay`, `PctOM`,
#'   `DensFactor` and `Gravel`.
#'
#' @source `deploy/Defaults/SaxtonAndRawlsParameters.txt` of
#'   <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession>, commit
#'   `a1b02ac0f28bd1843584fa7f16512e76b26295f8`; Apache License 2.0.
#'
#' @family PnET Succession helpers
#'
#' @export
defaultPnETSaxtonRawls <- function() {
  tibble::tribble(
    ~SoilCode , ~Sand , ~Clay , ~PctOM , ~DensFactor , ~Gravel ,
    "SAND"    , 0.85  , 0.04  , 2.08   ,           1 ,       0 ,
    "LOSA"    , 0.80  , 0.05  , 2.33   ,           1 ,       0 ,
    "SALO"    , 0.63  , 0.10  , 2.52   ,           1 ,       0 ,
    "LOAM"    , 0.41  , 0.19  , 3.06   ,           1 ,       0 ,
    "SILO"    , 0.15  , 0.18  , 3.05   ,           1 ,       0 ,
    "SILT"    , 0.05  , 0.10  , 1.89   ,           1 ,       0 ,
    "SNCL"    , 0.53  , 0.26  , 2.29   ,           1 ,       0 ,
    "CLLO"    , 0.29  , 0.32  , 3.51   ,           1 ,       0 ,
    "SLCL"    , 0.09  , 0.32  , 4.06   ,           1 ,       0 ,
    "SACL"    , 0.50  , 0.40  , 2.50   ,           1 ,       0 ,
    "SICL"    , 0.08  , 0.47  , 3.59   ,           1 ,       0 ,
    "CLAY"    , 0.13  , 0.55  , 2.88   ,           1 ,       0 ,
    "BEDR"    , 0.10  , 0.10  , 1.00   ,           1 ,       1
  )
}

#' Prepare PnET-Succession Saxton and Rawls soil parameters file
#'
#' Writes the soil texture table PnET-Succession reads through the main input
#' file's `SaxtonAndRawlsParameters` keyword. Without one, the extension uses
#' its own copy of [defaultPnETSaxtonRawls()]; write one to add soil codes or
#' change a texture.
#'
#' @param df `data.frame` with columns `SoilCode`, `Sand`, `Clay`, `PctOM`,
#'   `DensFactor` and `Gravel` (matched ignoring case), or `NULL` for
#'   [defaultPnETSaxtonRawls()]. `Sand`, `Clay` and `Gravel` are fractions from
#'   0 to 1, with `Sand + Clay <= 1`; soil codes must be distinct.
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @family PnET Succession helpers
#'
#' @export
prepPnETSaxtonRawlsParameters <- function(
  df = NULL,
  path,
  filename = "SaxtonAndRawlsParameters.txt"
) {
  df <- df %||% defaultPnETSaxtonRawls()
  keys <- c("Sand", "Clay", "PctOM", "DensFactor", "Gravel")
  df <- .pnetTableColumns(df, "SoilCode", keys, "SaxtonAndRawlsParameters")
  missing_cols <- setdiff(keys, names(df))
  if (length(missing_cols) > 0L) {
    stop("missing SaxtonAndRawlsParameters columns: ", paste(missing_cols, collapse = ", "))
  }
  df <- df[c("SoilCode", keys)]

  dups <- unique(df$SoilCode[duplicated(df$SoilCode)])
  if (length(dups) > 0L) {
    stop("SaxtonAndRawlsParameters soil codes provided twice: ", paste(dups, collapse = ", "))
  }
  for (k in c("Sand", "Clay", "Gravel")) {
    bad <- !is.na(df[[k]]) & (df[[k]] < 0 | df[[k]] > 1)
    if (any(bad)) {
      stop(k, " must lie from 0 to 1; not so for ", paste(df$SoilCode[bad], collapse = ", "))
    }
  }
  bad <- !is.na(df$Sand + df$Clay) & df$Sand + df$Clay > 1
  if (any(bad)) {
    stop("Sand + Clay exceeds 1 for ", paste(df$SoilCode[bad], collapse = ", "))
  }

  .pnetWriteTable(df, "SaxtonAndRawlsParameters", file.path(path, filename))
}
