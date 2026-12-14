utils::globalVariables(c("AgeAtDeath"))

#' Forest Carbon Succession (ForCS) Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Forest Carbon Succession (CForC) v4.0.2 User Guide
#'   <https://github.com/LANDIS-II-Foundation/Extension-ForCS-Succession/blob/master/deploy/installer/LANDIS-II%20CForC%20Succession%20v4.0.2%20User%20Guide%20September%202025.pdf>
#'
#' @seealso
#' Helpers that prepare inputs for this extension:
#' [prepClimateFile()],
#' [prepDisturbanceMatrixFile()],
#' [prepSnagFile()].
#' Shared scenario inputs:
#' [prepInitialCommunities()],
#' [prepSpeciesData()].
#'
#' @family ForCS helpers
#'
#' @export
#'
#' @examples
#' ## See vignette for example usage
#'
ForCS <- R6Class(
  "ForCS", ## ForC Succession
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer.
    #' @template param_SeedingAlgorithm
    #' @param ForCSClimateFile Character. Relative file path. Mean-annual-temperature
    #'   climate file specific to ForCS (see [prepClimateFile()]).
    #' @param InitialCommunitiesFiles Character. Two-element vector of relative
    #'   file paths: the initial-communities text/CSV and the initial-communities
    #'   raster.
    #' @param DisturbanceMatrixFile Character. Relative file path.
    #' @param SnagFile (Optional) Character. Relative file path. May be `NULL`.
    #' @param SpinupMortalityFraction (Optional) Numeric in `[0, 0.5]`. Extra fraction of each
    #'   cohort's biomass removed as age-related mortality in every spin-up year (ForCS
    #'   `CohortBiomass.ComputeAgeMortality`); lowers spun-up biomass while the DOM spin-up still
    #'   receives its inputs. `NULL` (default) omits the line, which ForCS reads as 0. A value
    #'   above 0 warns: ForCS adds it after capping age mortality at the cohort's biomass, so a
    #'   spin-up cohort near its longevity stops the run.
    #' @param OutputTables `data.frame` corresponding to `ForCSOutput` (one row,
    #'   four columns: Biomass, DOM_Pools, Fluxes, Summary intervals).
    #' @param ForCSMapControl `data.frame` (one row, seven columns: `BiomassC`,
    #'   `SDOMC`, `NBP`, `NEP`, `NPP`, `RH`, `ToFPS` toggles).
    #' @param MapOutputInterval Integer. Map output interval (years); `0` writes no maps.
    #' @param SpinUp `data.frame` (one row, four columns: On/Off Flag,
    #'   Biomass Spin-up Flag, Tolerance %, Max Iterations).
    #' @param SpinUpReturnIntervals (Optional) `data.frame` with columns `Ecoregion` (character),
    #'   `ReturnInterval` (integer >= 1, years), `CycleDisturbance` and `LastDisturbance`
    #'   (each `"fire 1"` to `"fire 5"`, or a single-word disturbance type). The spin-up of a
    #'   listed ecoregion cycles a stand of the return interval's age. `NULL` (default) omits it.
    #'   Only ForCS builds with the return-interval spin-up (its `integration/4.2.x` branches) read
    #'   this or `SpinUpLastDisturbanceMap`; the released ForCS stops at them, so `write()` refuses
    #'   both unless `options(landisutils.forcs_return_interval_spinup = TRUE)`.
    #' @param SpinUpLastDisturbanceMap (Optional) Character. Relative path to a GeoTIFF of
    #'   last-disturbance codes that override the ecoregion's `LastDisturbance` cell by cell.
    #'   Needs `SpinUpReturnIntervals` and `SpinUpLastDisturbanceCodes`.
    #' @param SpinUpLastDisturbanceCodes (Optional) `data.frame` with columns `Code` (unique
    #'   integer >= 1) and `LastDisturbance` (as above), meaning of each code in the map.
    #' @param AvailableLightBiomass `data.frame`.
    #' @param LightEstablishmentTable `data.frame`.
    #' @param SpeciesParameters `data.frame` with 10 columns: `Species`,
    #'   `LeafLong`, `MortalShape`, `MerchMinAge`, `MerchCurveA`, `MerchCurveB`,
    #'   `PropNonMerchToFastAG`, `GrowthShape`, `ShadeTolerance`, `FireTolerance`.
    #' @param DOMPools `data.frame`.
    #' @param EcoSppDOMParameters `data.frame` with columns `Ecoregion`, `Species`, `DOMPool`,
    #'   `DecayRate`, `AmountT0`, `Q10`: one row per ecoregion, species and DOM pool. This and the
    #'   next three tables are written to CSV files, which ForCS reads by column name: columns with
    #'   all of these names (ignoring case) are matched by name, otherwise taken in this order.
    #' @param ForCSProportions `data.frame`.
    #' @param ANPPTimeSeries `data.frame` with columns `Year`, `Ecoregion`, `Species`, `ANPP`,
    #'   `ANPP-Std`, with a Year 0 row for each ecoregion and species.
    #' @param MaxBiomassTimeSeries `data.frame` with columns `Year`, `Ecoregion`, `Species`,
    #'   `MaxBiomass`, with a Year 0 row for each ecoregion and species.
    #' @param EstablishProbabilities `data.frame` with columns `Year`, `Ecoregion`, `Species`,
    #'   `Probability`, with a Year 0 row for each ecoregion and species.
    #' @param RootDynamics `data.frame` with columns `Ecoregion`, `Species`, `MinABio`, `Ratio`,
    #'   `PropFine`, `FineTurnover`, `CoarseTurnover`, in this order: up to 5 rows per ecoregion
    #'   and species, the first with `MinABio` 0, then rising.
    #'
    initialize = function(
      path,
      Timestep = 1,
      SeedingAlgorithm = NULL,
      ForCSClimateFile = NULL,
      InitialCommunitiesFiles = NULL,
      DisturbanceMatrixFile = NULL,
      SnagFile = NULL,
      SpinupMortalityFraction = NULL,
      OutputTables = NULL,
      ForCSMapControl = NULL,
      MapOutputInterval = NULL,
      SpinUp = NULL,
      SpinUpReturnIntervals = NULL,
      SpinUpLastDisturbanceMap = NULL,
      SpinUpLastDisturbanceCodes = NULL,
      AvailableLightBiomass = NULL,
      LightEstablishmentTable = NULL,
      SpeciesParameters = NULL,
      DOMPools = NULL,
      EcoSppDOMParameters = NULL,
      ForCSProportions = NULL,
      ANPPTimeSeries = NULL,
      MaxBiomassTimeSeries = NULL,
      EstablishProbabilities = NULL,
      RootDynamics = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      private$.LandisData <- "ForC Succession"
      self$Timestep <- Timestep

      self$type <- "succession"
      self$path <- path
      self$files <- "forc-succession.txt" ## file won't exist yet

      ## additional fields for this extension
      self$SeedingAlgorithm <- SeedingAlgorithm %||% "WardSeedDispersal"
      self$ForCSClimateFile <- ForCSClimateFile
      self$InitialCommunitiesFiles <- InitialCommunitiesFiles
      self$DisturbanceMatrixFile <- DisturbanceMatrixFile
      self$SnagFile <- SnagFile
      self$SpinupMortalityFraction <- SpinupMortalityFraction
      self$OutputTables <- OutputTables
      self$ForCSMapControl <- ForCSMapControl
      self$MapOutputInterval <- MapOutputInterval
      self$SpinUp <- SpinUp
      self$SpinUpReturnIntervals <- SpinUpReturnIntervals
      self$SpinUpLastDisturbanceMap <- SpinUpLastDisturbanceMap
      self$SpinUpLastDisturbanceCodes <- SpinUpLastDisturbanceCodes
      self$AvailableLightBiomass <- AvailableLightBiomass
      self$LightEstablishmentTable <- LightEstablishmentTable
      self$SpeciesParameters <- SpeciesParameters
      self$DOMPools <- DOMPools
      self$EcoSppDOMParameters <- EcoSppDOMParameters
      self$ForCSProportions <- ForCSProportions
      self$ANPPTimeSeries <- ANPPTimeSeries
      self$MaxBiomassTimeSeries <- MaxBiomassTimeSeries
      self$EstablishProbabilities <- EstablishProbabilities
      self$RootDynamics <- RootDynamics
    },

    #' @description Write extension inputs to disk
    write = function() {
      ## Note on ForCSClimateFile: !is.null() is not enough -- when the caller
      ## passes character(0) (e.g. from a {targets} target that returned an
      ## empty path in the wrong upstream mode), the active binding stores
      ## character(0), the !is.null() check passes, but the rendered
      ## forc-succession.txt silently omits the ForCSClimateFile line and
      ## then fails to parse at sim time. Require non-empty character(s).
      stopifnot(
        !is.null(self$SeedingAlgorithm),
        is.character(self$ForCSClimateFile),
        length(self$ForCSClimateFile) >= 1L,
        all(nzchar(self$ForCSClimateFile)),
        !is.null(self$InitialCommunitiesFiles),
        !is.null(self$DisturbanceMatrixFile),
        !is.null(self$OutputTables),
        !is.null(self$ForCSMapControl),
        !is.null(self$MapOutputInterval),
        !is.null(self$SpinUp),
        !is.null(self$AvailableLightBiomass),
        !is.null(self$LightEstablishmentTable),
        !is.null(self$SpeciesParameters),
        !is.null(self$DOMPools),
        !is.null(self$EcoSppDOMParameters),
        !is.null(self$ForCSProportions),
        !is.null(self$ANPPTimeSeries),
        !is.null(self$MaxBiomassTimeSeries),
        !is.null(self$EstablishProbabilities),
        !is.null(self$RootDynamics)
      )

      ## Only ForCS's integration/4.2.x builds read these; the released ForCS reads
      ## AvailableLightBiomass after SpinUp and stops at any other keyword
      ## (InputParameterParser.cs:256-275).
      if (
        (!is.null(self$SpinUpReturnIntervals) || !is.null(self$SpinUpLastDisturbanceMap)) &&
          !isTRUE(getOption("landisutils.forcs_return_interval_spinup", FALSE))
      ) {
        stop(
          "SpinUpReturnIntervals and SpinUpLastDisturbanceMap are read only by ForCS builds with ",
          "the return-interval spin-up (integration/4.2.x); the released ForCS stops at them. Set ",
          "options(landisutils.forcs_return_interval_spinup = TRUE) if your build reads them.",
          call. = FALSE
        )
      }
      ## loaded at start-up (PlugIn.cs:49-58)
      files <- c(
        ForCSClimateFile = self$ForCSClimateFile,
        DisturbanceMatrixFile = self$DisturbanceMatrixFile,
        SnagFile = self$SnagFile
      )
      missing_files <- !file.exists(file.path(self$path, files))
      if (any(missing_files)) {
        stop(
          "files ForC Succession loads at start-up are missing: ",
          paste0(names(files)[missing_files], " (", files[missing_files], ")", collapse = ", "),
          call. = FALSE
        )
      }

      snag_lines <- if (!is.null(self$SnagFile)) {
        insertFile("SnagFile", self$SnagFile)
      } else {
        character(0)
      }
      spinup_mortality_lines <- if (!is.null(self$SpinupMortalityFraction)) {
        insertValue(
          "SpinupMortalityFraction",
          format(self$SpinupMortalityFraction, scientific = FALSE)
        )
      } else {
        character(0)
      }

      spinup_return_lines <- if (!is.null(self$SpinUpReturnIntervals)) {
        insertSpinUpReturnIntervals(self$SpinUpReturnIntervals)
      } else {
        character(0)
      }
      if (!is.null(self$SpinUpLastDisturbanceMap)) {
        stopifnot(
          "`SpinUpLastDisturbanceMap` needs `SpinUpReturnIntervals`" = !is.null(
            self$SpinUpReturnIntervals
          ),
          "`SpinUpLastDisturbanceMap` needs `SpinUpLastDisturbanceCodes`" = !is.null(
            self$SpinUpLastDisturbanceCodes
          )
        )
      }
      spinup_map_lines <- if (!is.null(self$SpinUpLastDisturbanceMap)) {
        insertSpinUpLastDisturbanceMap(
          self$SpinUpLastDisturbanceMap,
          self$SpinUpLastDisturbanceCodes
        )
      } else {
        character(0)
      }

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertValue("SeedingAlgorithm", self$SeedingAlgorithm),
          insertFile("ForCSClimateFile", self$ForCSClimateFile),
          insertInitialCommunities(self$InitialCommunitiesFiles),
          insertFile("DisturbanceMatrixFile", self$DisturbanceMatrixFile),
          snag_lines,
          spinup_mortality_lines,
          insertOutputTables(self$OutputTables),
          insertForCSMapControl(self$ForCSMapControl),
          insertValue("MapOutputInterval", self$MapOutputInterval),
          insertSpinUp(self$SpinUp),
          spinup_return_lines,
          spinup_map_lines,
          insertAvailableLightBiomass(self$AvailableLightBiomass),
          insertLightEstablishmentTable(self$LightEstablishmentTable),
          insertSpeciesParameters(self$SpeciesParameters),
          insertDOMPools(self$DOMPools),
          insertEcoSppDOMParameters(self$EcoSppDOMParameters, self$path),
          insertForCSProportions(self$ForCSProportions),
          insertANPPTimeSeries(self$ANPPTimeSeries, self$path),
          insertMaxBiomassTimeSeries(self$MaxBiomassTimeSeries, self$path),
          insertEstablishProbabilities(self$EstablishProbabilities, self$path),
          insertRootDynamics(self$RootDynamics)
        ),
        file.path(self$path, self$files[1])
      )

      ## declare files
      self$add_file(self$ForCSClimateFile)
      self$add_file(self$InitialCommunitiesFiles)
      self$add_file(self$DisturbanceMatrixFile)
      if (!is.null(self$SnagFile)) {
        self$add_file(self$SnagFile)
      }
      if (!is.null(self$SpinUpLastDisturbanceMap)) {
        self$add_file(self$SpinUpLastDisturbanceMap)
      }
      ## ForCS v4 CSV files written by insert*() above
      self$add_file("ForCS_EcoSppDOMParameters.csv")
      self$add_file("ForCS_ANPPTimeSeries.csv")
      self$add_file("ForCS_MaxBiomassTimeSeries.csv")
      self$add_file("ForCS_EstablishProbabilities.csv")

      return(invisible(self))
    }
  ),

  private = list(
    .SeedingAlgorithm = NULL,
    .ForCSClimateFile = NULL,
    .InitialCommunitiesFiles = NULL,
    .DisturbanceMatrixFile = NULL,
    .SnagFile = NULL,
    .SpinupMortalityFraction = NULL,
    .OutputTables = NULL,
    .ForCSMapControl = NULL,
    .MapOutputInterval = NULL,
    .SpinUp = NULL,
    .SpinUpReturnIntervals = NULL,
    .SpinUpLastDisturbanceMap = NULL,
    .SpinUpLastDisturbanceCodes = NULL,
    .AvailableLightBiomass = NULL,
    .LightEstablishmentTable = NULL,
    .SpeciesParameters = NULL,
    .DOMPools = NULL,
    .EcoSppDOMParameters = NULL,
    .ForCSProportions = NULL,
    .ANPPTimeSeries = NULL,
    .MaxBiomassTimeSeries = NULL,
    .EstablishProbabilities = NULL,
    .RootDynamics = NULL
  ),

  active = list(
    #' @template field_SeedingAlgorithm
    SeedingAlgorithm = function(value) {
      if (missing(value)) {
        return(private$.SeedingAlgorithm)
      } else {
        .checkSeedingAlgorithm(value)
        private$.SeedingAlgorithm <- value
      }
    },

    #' @field ForCSClimateFile Character. Relative file path.
    ForCSClimateFile = function(value) {
      if (missing(value)) {
        return(private$.ForCSClimateFile)
      } else {
        private$.ForCSClimateFile <- .relPath(value, self$path)
      }
    },

    #' @field InitialCommunitiesFiles Character. Relative file paths.
    InitialCommunitiesFiles = function(value) {
      if (missing(value)) {
        return(private$.InitialCommunitiesFiles)
      } else {
        ## the table, then the map: ReadVar() needs a value for each (InputParameterParser.cs:154-160)
        if (
          !is.null(value) &&
            !(is.character(value) && length(value) == 2L && !anyNA(value) && all(nzchar(value)))
        ) {
          stop(
            "InitialCommunitiesFiles must be 2 file paths, the initial-communities table and map",
            call. = FALSE
          )
        }
        private$.InitialCommunitiesFiles <- .relPath(value, self$path)
      }
    },

    #' @field DisturbanceMatrixFile Character. Relative file path.
    DisturbanceMatrixFile = function(value) {
      if (missing(value)) {
        return(private$.DisturbanceMatrixFile)
      } else {
        private$.DisturbanceMatrixFile <- .relPath(value, self$path)
      }
    },

    #' @field SnagFile (Optional) Character. Relative file path.
    SnagFile = function(value) {
      if (missing(value)) {
        return(private$.SnagFile)
      } else {
        private$.SnagFile <- .relPath(value, self$path)
      }
    },

    #' @field SpinupMortalityFraction (Optional) Numeric in `[0, 1)` or `NULL`.
    SpinupMortalityFraction = function(value) {
      if (missing(value)) {
        return(private$.SpinupMortalityFraction)
      } else {
        ## at most 0.5 (InputParameters.cs:209-210)
        .checkValue(value, "SpinupMortalityFraction", 0, 0.5)
        if (!is.null(value) && value > 0) {
          warning(
            "SpinupMortalityFraction above 0 adds to a cohort's age mortality after ForCS caps it ",
            "at the cohort's biomass, so a spin-up cohort near its longevity stops the run with ",
            "'Error: Mortality exceeds cohort biomass' (CohortBiomass.cs:119-120, 198-206)",
            call. = FALSE
          )
        }
        private$.SpinupMortalityFraction <- value
      }
    },

    #' @field OutputTables `data.frame`.
    OutputTables = function(value) {
      if (missing(value)) {
        return(private$.OutputTables)
      } else {
        .checkForCSOutputTables(value)
        private$.OutputTables <- value
      }
    },

    #' @field ForCSMapControl `data.frame`.
    ForCSMapControl = function(value) {
      if (missing(value)) {
        return(private$.ForCSMapControl)
      } else {
        .checkForCSMapControl(value)
        private$.ForCSMapControl <- value
      }
    },

    #' @field MapOutputInterval Integer. Map output interval (years); `0` writes no maps.
    MapOutputInterval = function(value) {
      if (missing(value)) {
        return(private$.MapOutputInterval)
      } else {
        ## `>= 0`, not `> 0`: ForCS accepts 0 and then writes no spatial maps at all, which is
        ## the only way to turn them off. The four ForCSOutput log intervals are different --
        ## ForCS rejects 0 there, so a log can only be thinned (e.g. to 9999), never disabled.
        stopifnot(is.numeric(value), length(value) == 1L, value >= 0)

        private$.MapOutputInterval <- as.integer(value)
      }
    },

    #' @field SpinUp `data.frame`.
    SpinUp = function(value) {
      if (missing(value)) {
        return(private$.SpinUp)
      } else {
        .checkForCSSpinUp(value)
        private$.SpinUp <- value
      }
    },

    #' @field SpinUpReturnIntervals (Optional) `data.frame` or `NULL`.
    SpinUpReturnIntervals = function(value) {
      if (missing(value)) {
        return(private$.SpinUpReturnIntervals)
      } else {
        if (!is.null(value)) {
          .check_spinup_return_intervals(value)
        }
        private$.SpinUpReturnIntervals <- value
      }
    },

    #' @field SpinUpLastDisturbanceMap (Optional) Character path or `NULL`.
    SpinUpLastDisturbanceMap = function(value) {
      if (missing(value)) {
        return(private$.SpinUpLastDisturbanceMap)
      } else {
        if (is.null(value) || length(value) == 0L) {
          private$.SpinUpLastDisturbanceMap <- NULL
        } else {
          stopifnot(is.character(value), length(value) == 1L, nzchar(value))
          private$.SpinUpLastDisturbanceMap <- .relPath(value, self$path)
        }
      }
    },

    #' @field SpinUpLastDisturbanceCodes (Optional) `data.frame` or `NULL`.
    SpinUpLastDisturbanceCodes = function(value) {
      if (missing(value)) {
        return(private$.SpinUpLastDisturbanceCodes)
      } else {
        if (!is.null(value)) {
          .check_spinup_last_disturbance_codes(value)
        }
        private$.SpinUpLastDisturbanceCodes <- value
      }
    },

    #' @field AvailableLightBiomass `data.frame`.
    AvailableLightBiomass = function(value) {
      if (missing(value)) {
        return(private$.AvailableLightBiomass)
      } else {
        .checkForCSAvailableLight(value)
        private$.AvailableLightBiomass <- value
      }
    },

    #' @field LightEstablishmentTable `data.frame`.
    LightEstablishmentTable = function(value) {
      if (missing(value)) {
        return(private$.LightEstablishmentTable)
      } else {
        .checkSufficientLight(value, "LightEstablishmentTable")
        private$.LightEstablishmentTable <- value
      }
    },

    #' @field SpeciesParameters `data.frame`.
    SpeciesParameters = function(value) {
      if (missing(value)) {
        return(private$.SpeciesParameters)
      } else {
        .checkForCSSpecies(value)
        private$.SpeciesParameters <- value
      }
    },

    #' @field DOMPools `data.frame`.
    DOMPools = function(value) {
      if (missing(value)) {
        return(private$.DOMPools)
      } else {
        .checkForCSDOMPools(value)
        private$.DOMPools <- value
      }
    },

    #' @field EcoSppDOMParameters `data.frame`.
    EcoSppDOMParameters = function(value) {
      if (missing(value)) {
        return(private$.EcoSppDOMParameters)
      } else {
        .checkForCSEcoSppDOM(value)
        private$.EcoSppDOMParameters <- value
      }
    },

    #' @field ForCSProportions `data.frame`.
    ForCSProportions = function(value) {
      if (missing(value)) {
        return(private$.ForCSProportions)
      } else {
        stopifnot(inherits(value, "data.frame")) ## TODO: additional column checks

        private$.ForCSProportions <- value
      }
    },

    #' @field ANPPTimeSeries `data.frame`.
    ANPPTimeSeries = function(value) {
      if (missing(value)) {
        return(private$.ANPPTimeSeries)
      } else {
        .checkForCSANPP(value)
        private$.ANPPTimeSeries <- value
      }
    },

    #' @field MaxBiomassTimeSeries `data.frame`.
    MaxBiomassTimeSeries = function(value) {
      if (missing(value)) {
        return(private$.MaxBiomassTimeSeries)
      } else {
        .checkForCSMaxBiomass(value)
        private$.MaxBiomassTimeSeries <- value
      }
    },

    #' @field EstablishProbabilities `data.frame`.
    EstablishProbabilities = function(value) {
      if (missing(value)) {
        return(private$.EstablishProbabilities)
      } else {
        .checkForCSEstablishment(value)
        private$.EstablishProbabilities <- value
      }
    },

    #' @field RootDynamics `data.frame`.
    RootDynamics = function(value) {
      if (missing(value)) {
        return(private$.RootDynamics)
      } else {
        .checkForCSRoots(value)
        private$.RootDynamics <- value
      }
    },

    #' @field output_files Character vector of ForCS-specific log CSV files
    #'   produced at run time, relative to the scenario directory (root level).
    #'   These fixed names are written by the ForCS extension regardless of
    #'   scenario configuration. See [LandisExtension] for the contract.
    output_files = function(value) {
      if (!missing(value)) {
        stop("`output_files` is read-only", call. = FALSE)
      }
      c(
        "log_BiomassC.csv",
        "log_Flux.csv",
        "log_FluxBio.csv",
        "log_FluxDOM.csv",
        "log_Pools.csv",
        "log_Summary.csv"
      )
    }
  )
)

#' Prepare `ForCSClimateFile` for Forest Carbon Succession (ForCS) extension
#'
#' @param df `data.frame`
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
prepClimateFile <- function(df = NULL, path, filename = "ForCS_climate.txt") {
  df <- .checkForCSClimate(df)

  file <- file.path(path, filename)
  writeLines(
    c(
      insertLandisData("ForC Succession"),
      glue::glue(""),
      glue::glue("ClimateTable"),
      glue::glue(">> Time  Ecoregion  AvgT"),
      glue::glue(">> Step             (C)"),
      glue::glue(">> ---------------------"),
      .forcsRows(df),
      glue::glue("") ## blank line after each item group
    ),
    file
  )

  return(file)
}

#' Prepare `DisturbanceMatrixFile` for Forest Carbon Succession (ForCS) extension
#'
#' @param DisturbFireTransferDOM `data.frame`
#'
#' @param DisturbOtherTransferDOM `data.frame`
#'
#' @param DisturbFireTransferBiomass `data.frame`
#'
#' @param DisturbOtherTransferBiomass `data.frame`
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
prepDisturbanceMatrixFile <- function(
  DisturbFireTransferDOM = NULL,
  DisturbOtherTransferDOM = NULL,
  DisturbFireTransferBiomass = NULL,
  DisturbOtherTransferBiomass = NULL,
  path,
  filename = "ForCS_DM.txt"
) {
  DisturbFireTransferDOM <- .checkForCSTransfers(
    DisturbFireTransferDOM,
    "DisturbFireTransferDOM",
    TRUE,
    "DOM"
  )
  DisturbOtherTransferDOM <- .checkForCSTransfers(
    DisturbOtherTransferDOM,
    "DisturbOtherTransferDOM",
    FALSE,
    "DOM"
  )
  DisturbFireTransferBiomass <- .checkForCSTransfers(
    DisturbFireTransferBiomass,
    "DisturbFireTransferBiomass",
    TRUE,
    "Biomass"
  )
  DisturbOtherTransferBiomass <- .checkForCSTransfers(
    DisturbOtherTransferBiomass,
    "DisturbOtherTransferBiomass",
    FALSE,
    "Biomass"
  )

  file <- file.path(path, filename)
  writeLines(
    c(
      insertLandisData("ForC Succession"),
      glue::glue(""),
      glue::glue("DisturbFireTransferDOM"),
      glue::glue(">> Intensity  From     To   To   To"),
      glue::glue(">>            Biomass  Air  DOM  FPS"),
      glue::glue(">> -----------------------------------"),
      .forcsRows(DisturbFireTransferDOM),
      glue::glue(""), ## blank line after each item group
      glue::glue("DisturbOtherTransferDOM"),
      glue::glue(">> Disturbance  From  To   To   To"),
      glue::glue(">> Type         DOM   Air  DOM  FPS"),
      glue::glue(">> --------------------------------"),
      .forcsRows(DisturbOtherTransferDOM),
      glue::glue(""), ## blank line after each item group
      glue::glue("DisturbFireTransferBiomass"),
      glue::glue(">> Intensity  From     To   To   To"),
      glue::glue(">>            Biomass  Air  FPS  DOM"),
      glue::glue(">> -----------------------------------"),
      .forcsRows(DisturbFireTransferBiomass),
      glue::glue(""), ## blank line after each item group
      glue::glue("DisturbOtherTransferBiomass"),
      glue::glue(">> Disturbance  From     To   To   To"),
      glue::glue(">> Type         Biomass  Air  FPS  DOM"),
      glue::glue(">> -----------------------------------"),
      .forcsRows(DisturbOtherTransferBiomass),
      glue::glue("") ## add blank line after each item group
    ),
    file
  )

  return(file)
}

#' Prepare `SnagFile` for Forest Carbon Succession (ForCS) extension
#'
#' @param df `data.frame`
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
prepSnagFile <- function(df = NULL, path, filename = "ForCS_snags.txt") {
  df <- .checkForCSSnags(df)
  df <- dplyr::arrange(df, AgeAtDeath) ## needs to be ascending order by AgeAtDeath

  file <- file.path(path, filename)
  writeLines(
    c(
      insertLandisData("ForC Succession"),
      glue::glue(""),
      glue::glue("SnagData"),
      glue::glue(">> Species  AgeAtDeath  TimeSinceDeath  Cause"),
      glue::glue(">> ------------------------------------------"),
      .forcsRows(df),
      glue::glue("") ## blank line after each item group
    ),
    file
  )

  return(file)
}

#' Specify `OutputTables` for Forest Carbon Succession (ForCS) extension
#'
#' @param df data.frame corresponding to `ForCSOutput` table
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
insertOutputTables <- function(df = NULL) {
  if (is.null(df)) {
    df <- data.frame(Biomass = 1, DOM_Pools = 1, Fluxes = 1, Summary = 1)
  }

  c(
    glue::glue("ForCSOutput"),
    glue::glue(">> Output interval"),
    glue::glue(">> Biomass  DOM_pools  Fluxes  Summary"),
    glue::glue(">> -----------------------------------"),
    paste0("    ", .forcsRows(df[1, , drop = FALSE], sep = "        ")),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `SpinUp` for Forest Carbon Succession (ForCS) extension
#'
#' @param df data.frame with one row and four columns: On/Off flag, Biomass
#'   spin-up flag, Tolerance (%), Max iterations.
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
insertSpinUp <- function(df) {
  .checkForCSSpinUp(df)

  c(
    glue::glue("SpinUp"),
    glue::glue(">>  On/Off  Biomass    Tolerance  Max"),
    glue::glue(">>  Flag    Spin-up    %          Iterations"),
    glue::glue(">>          Flag"),
    glue::glue(">>  ----------------------------------------"),
    .forcsRows(df),
    glue::glue("") ## add blank line after each item group
  )
}

## A spin-up disturbance as ForCS's parser reads it: "fire" and a severity of 1 to 5, or one word.
## The tables are whitespace-delimited, so a two-word type such as "land use" cannot be written.
.valid_spinup_disturbance <- function(x) {
  is.character(x) &&
    !is.na(x) &&
    (grepl("^fire [1-5]$", x) || (grepl("^[A-Za-z0-9_-]+$", x) && !identical(tolower(x), "fire")))
}

.check_spinup_disturbances <- function(x, column) {
  ok <- vapply(as.character(x), .valid_spinup_disturbance, logical(1))
  if (!all(ok)) {
    stop(
      sprintf(
        "`%s` must be 'fire 1' to 'fire 5' or a single-word disturbance type; got %s",
        column,
        paste0("'", x[!ok], "'", collapse = ", ")
      ),
      call. = FALSE
    )
  }
  invisible(x)
}

.check_spinup_return_intervals <- function(df) {
  cols <- c("Ecoregion", "ReturnInterval", "CycleDisturbance", "LastDisturbance")
  stopifnot(inherits(df, "data.frame"), nrow(df) >= 1L, all(cols %in% names(df)))
  stopifnot(
    "`Ecoregion` must be single words, without NA" = is.character(df$Ecoregion) &&
      !anyNA(df$Ecoregion) &&
      all(grepl("^\\S+$", df$Ecoregion)),
    "`Ecoregion` must not repeat" = !anyDuplicated(df$Ecoregion),
    "`ReturnInterval` must be whole numbers >= 1" = is.numeric(df$ReturnInterval) &&
      !anyNA(df$ReturnInterval) &&
      all(df$ReturnInterval >= 1) &&
      all(df$ReturnInterval == round(df$ReturnInterval))
  )
  .check_spinup_disturbances(df$CycleDisturbance, "CycleDisturbance")
  .check_spinup_disturbances(df$LastDisturbance, "LastDisturbance")
  invisible(df)
}

.check_spinup_last_disturbance_codes <- function(df) {
  stopifnot(
    inherits(df, "data.frame"),
    nrow(df) >= 1L,
    all(c("Code", "LastDisturbance") %in% names(df))
  )
  stopifnot(
    "`Code` must be whole numbers >= 1" = is.numeric(df$Code) &&
      !anyNA(df$Code) &&
      all(df$Code >= 1) &&
      all(df$Code == round(df$Code)),
    "`Code` must not repeat" = !anyDuplicated(df$Code)
  )
  .check_spinup_disturbances(df$LastDisturbance, "LastDisturbance")
  invisible(df)
}

#' Specify `SpinUpReturnIntervals` for Forest Carbon Succession (ForCS) extension
#'
#' Optional table, written after `SpinUp`. The spin-up of a listed ecoregion cycles a stand of
#' the return interval's age instead of the present stand's age.
#'
#' @param df data.frame with columns `Ecoregion` (character, unique), `ReturnInterval`
#'   (whole years >= 1), `CycleDisturbance` and `LastDisturbance` (each `"fire 1"` to
#'   `"fire 5"`, or a single-word disturbance type; two-word types are not supported).
#'
#' @returns character vector of lines
#'
#' @family ForCS helpers
#'
#' @export
insertSpinUpReturnIntervals <- function(df) {
  .check_spinup_return_intervals(df)

  c(
    glue::glue("SpinUpReturnIntervals"),
    glue::glue(">> Ecoregion  ReturnInterval  CycleDisturbance  LastDisturbance"),
    glue::glue(">> ------------------------------------------------------------"),
    glue::glue(
      "{df$Ecoregion}  {format(df$ReturnInterval, scientific = FALSE, trim = TRUE)}  ",
      "{df$CycleDisturbance}  {df$LastDisturbance}"
    ),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `SpinUpLastDisturbanceMap` for Forest Carbon Succession (ForCS) extension
#'
#' Optional map and code table, written after `SpinUpReturnIntervals`. A cell's code overrides
#' its ecoregion's `LastDisturbance`; code 0, or a code not in the table, keeps the ecoregion's.
#'
#' @param path Character. Relative path to the GeoTIFF of codes.
#' @param codes data.frame with columns `Code` (unique whole numbers >= 1) and
#'   `LastDisturbance` (`"fire 1"` to `"fire 5"`, or a single-word disturbance type).
#'
#' @returns character vector of lines
#'
#' @family ForCS helpers
#'
#' @export
insertSpinUpLastDisturbanceMap <- function(path, codes) {
  stopifnot(is.character(path), length(path) == 1L, nzchar(path))
  .check_spinup_last_disturbance_codes(codes)

  c(
    glue::glue("SpinUpLastDisturbanceMap  {path}"),
    glue::glue(">> Code  LastDisturbance"),
    glue::glue(">> ---------------------"),
    glue::glue("{format(codes$Code, scientific = FALSE, trim = TRUE)}  {codes$LastDisturbance}"),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `ForCSMapControl` for Forest Carbon Succession (ForCS) extension
#'
#' @param df data.frame with one row and seven columns: `BiomassC`, `SDOMC`,
#'   `NBP`, `NEP`, `NPP`, `RH`, `ToFPS` toggles (each `0` or `1`).
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
insertForCSMapControl <- function(df) {
  .checkForCSMapControl(df)

  c(
    glue::glue("ForCSMapControl"),
    glue::glue(">>  BiomassC  SDOMC  NBP  NEP  NPP  RH  ToFPS"),
    glue::glue(">>  -----------------------------------------"),
    .forcsRows(df),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `AvailableLightBiomass` for Forest Carbon Succession (ForCS) extension
#'
#' @param df data.frame corresponding to `AvailableLightBiomass` table
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
insertAvailableLightBiomass <- function(df) {
  ## `drop = FALSE` and a column-wise lapply(), NOT `apply(df[, -1], 2, ...)`:
  ## with a SINGLE ecoregion `df[, -1]` collapses to a vector and apply() fails
  ## with "dim(X) must have a positive length".
  vals <- df
  vals[, -1] <- lapply(df[, -1, drop = FALSE], appendPercent)

  c(
    glue::glue("AvailableLightBiomass"),
    glue::glue(">>  Shade"),
    glue::glue(">>  Class   Ecoregions"),
    ## The header row carries the ECOREGION names only; the shade-class column
    ## is deliberately left unlabelled. LANDIS-II parses this line as the
    ## ecoregion list, so emitting a name for the first column makes it read
    ## that name as an ecoregion and abort with "Class is not an ecoregion name".
    glue::glue_collapse(c("", names(df)[-1]), sep = "   "),
    apply(vals, 1, function(x) {
      glue::glue_collapse(x, sep = "  ")
    }),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `LightEstablishmentTable` for Forest Carbon Succession (ForCS) extension
#'
#' @param df data.frame corresponding to `LightEstablishmentTable` table
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
insertLightEstablishmentTable <- function(df) {
  c(
    glue::glue("LightEstablishmentTable"),
    glue::glue(">>  Spp Shade        Probability"),
    glue::glue(">>  Class            by Actual Shade"),
    glue::glue(">>  ----------------------------------"),
    glue::glue(">>        0    1    2    3    4    5"),
    paste0(
      "   1            ",
      glue::glue("{format(df[1, -1], nsmall = 2)}") |> glue::glue_collapse(sep = "  ")
    ),
    paste0(
      "   2            ",
      glue::glue("{format(df[2, -1], nsmall = 2)}") |> glue::glue_collapse(sep = "  ")
    ),
    paste0(
      "   3            ",
      glue::glue("{format(df[3, -1], nsmall = 2)}") |> glue::glue_collapse(sep = "  ")
    ),
    paste0(
      "   4            ",
      glue::glue("{format(df[4, -1], nsmall = 2)}") |> glue::glue_collapse(sep = "  ")
    ),
    paste0(
      "   5            ",
      glue::glue("{format(df[5, -1], nsmall = 2)}") |> glue::glue_collapse(sep = "  ")
    ),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `SpeciesParameters` for Forest Carbon Succession (ForCS) extension
#'
#' @param df data.frame with 10 columns: `Species`, `LeafLong`, `MortalShape`,
#'   `MerchMinAge`, `MerchCurveA`, `MerchCurveB`, `PropNonMerchToFastAG`,
#'   `GrowthShape`, `ShadeTolerance`, `FireTolerance`.
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
insertSpeciesParameters <- function(df) {
  stopifnot(ncol(df) == 10L)

  c(
    glue::glue("SpeciesParameters"),
    glue::glue(
      ">>  Species  Leaf  Mortal  Merchant  Merch    Merch     Prop       Growth  Shade      Fire"
    ),
    glue::glue(
      ">>           Long  Shape   Stems     Shape    Shape     Non-merch  Shape   Tolerance  Tolerance"
    ),
    glue::glue(">>                 Param   Min Age   Param a  Param b   to FastAG  Param"),
    glue::glue(
      ">>  ----------------------------------------------------------------------------------------"
    ),
    .forcsRows(df),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `DOMPools` for Forest Carbon Succession (ForCS) extension
#'
#' @param df data.frame corresponding to `DOMPools` table
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
insertDOMPools <- function(df) {
  stopifnot(ncol(df) == 3L)
  df[[2]] <- sprintf('"%s"', df[[2]]) ## LANDIS requires quoted strings for multi-word names

  c(
    glue::glue("DOMPools"),
    glue::glue(">>  ID    Name            Proportion to"),
    glue::glue(">>                        Atmosphere"),
    glue::glue(">>  -----------------------------------"),
    .forcsRows(df),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `EcoSppDOMParameters` for Forest Carbon Succession (ForCS) extension
#'
#' ForCS v4 reads this table from a CSV file rather than inline in the main config.
#' This function writes `ForCS_EcoSppDOMParameters.csv` to `path` and
#' returns the keyword + filename reference for inclusion in the main config.
#'
#' @param df data.frame corresponding to `EcoSppDOMParameters` table
#' @param path Character. Directory where the CSV file will be written.
#'
#' @returns Character vector (keyword line for the main config).
#'
#' @family ForCS helpers
#'
#' @export
insertEcoSppDOMParameters <- function(df, path) {
  df <- .checkForCSEcoSppDOM(df)
  csv_file <- "ForCS_EcoSppDOMParameters.csv"
  .forcsWriteCsv(df, file.path(path, csv_file), c("DecayRate", "AmountT0", "Q10"))

  c(
    glue::glue("EcoSppDOMParameters\t\"{csv_file}\""),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `ForCSProportions` for Forest Carbon Succession (ForCS) extension
#'
#' @param df data.frame corresponding to `ForCSProportions` table
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
insertForCSProportions <- function(df) {
  stopifnot(ncol(df) == 5L)

  c(
    glue::glue("ForCSProportions"),
    glue::glue(">>  Biomass  Biomass  Annual     Annual     Annual"),
    glue::glue(">>  Fine     Coarse   SlowAG     StemSnag   BranchSnag"),
    glue::glue(">>                    to SlowBG  to Medium  to FastAG"),
    glue::glue(">>  --------------------------------------------------"),
    .forcsRows(df),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `ANPPTimeSeries` for Forest Carbon Succession (ForCS) extension
#'
#' ForCS v4 reads this table from a CSV file rather than inline in the main
#' config. This function writes `ForCS_ANPPTimeSeries.csv` to `path` and returns
#' the keyword + filename reference for inclusion in the main config.
#'
#' @param df data.frame corresponding to `ANPPTimeSeries` table
#' @param path Character. Directory where the CSV file will be written.
#'
#' @returns Character vector (keyword line for the main config).
#'
#' @family ForCS helpers
#'
#' @export
insertANPPTimeSeries <- function(df, path) {
  df <- .checkForCSANPP(df)
  df <- df[order(as.numeric(as.character(df$Year))), , drop = FALSE] ## ForCS reads Year 0 first
  csv_file <- "ForCS_ANPPTimeSeries.csv"
  .forcsWriteCsv(df, file.path(path, csv_file), c("ANPP", "ANPP-Std"))

  c(
    glue::glue("ANPPTimeSeries\t\"{csv_file}\""),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `MaxBiomassTimeSeries` for Forest Carbon Succession (ForCS) extension
#'
#' ForCS v4 reads this table from a CSV file rather than inline in the main
#' config. This function writes `ForCS_MaxBiomassTimeSeries.csv` to `path` and
#' returns the keyword + filename reference for inclusion in the main config.
#'
#' @param df data.frame corresponding to `MaxBiomassTimeSeries` table
#' @param path Character. Directory where the CSV file will be written.
#'
#' @returns Character vector (keyword line for the main config).
#'
#' @family ForCS helpers
#'
#' @export
insertMaxBiomassTimeSeries <- function(df, path) {
  df <- .checkForCSMaxBiomass(df)
  df <- df[order(as.numeric(as.character(df$Year))), , drop = FALSE] ## ForCS reads Year 0 first
  csv_file <- "ForCS_MaxBiomassTimeSeries.csv"
  .forcsWriteCsv(df, file.path(path, csv_file), "MaxBiomass")

  c(
    glue::glue("MaxBiomassTimeSeries\t\"{csv_file}\""),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `EstablishProbabilities` for Forest Carbon Succession (ForCS) extension
#'
#' ForCS v4 reads this table from a CSV file rather than inline in the main
#' config. This function writes `ForCS_EstablishProbabilities.csv` to `path` and
#' returns the keyword + filename reference for inclusion in the main config.
#'
#' @param df data.frame corresponding to `EstablishProbabilities` table
#' @param path Character. Directory where the CSV file will be written.
#'
#' @returns Character vector (keyword line for the main config).
#'
#' @family ForCS helpers
#'
#' @export
insertEstablishProbabilities <- function(df, path) {
  df <- .checkForCSEstablishment(df)
  df <- df[order(as.numeric(as.character(df$Year))), , drop = FALSE]
  csv_file <- "ForCS_EstablishProbabilities.csv"
  .forcsWriteCsv(df, file.path(path, csv_file), "Probability")

  c(
    glue::glue("EstablishProbabilities\t\"{csv_file}\""),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `RootDynamics` for Forest Carbon Succession (ForCS) extension
#'
#' @param df data.frame corresponding to `RootDynamics` table
#'
#' @returns data.frame
#'
#' @family ForCS helpers
#'
#' @export
insertRootDynamics <- function(df) {
  .checkForCSRoots(df)

  c(
    glue::glue("RootDynamics"),
    glue::glue(">>  Ecoregion  Species  MinABio  Root  PropFineRt  Frturnover  Crturnover"),
    glue::glue(">>                      (g/m2)   Abio"),
    glue::glue(">>  ---------------------------------------------------------------------"),
    .forcsRows(df),
    glue::glue("") ## add blank line after each item group
  )
}

## ---- ForC Succession input checks ----------------------------------------------------------------
##
## The checks follow Extension-ForCS-Succession@ca3d760, the commit in the release image
## (src/utility/InputParameterParser.cs and InputParameters.cs unless noted). Each stops with every
## problem in its table at once.

## `df` as a plain data.frame with the column names `cols`. ForCS reads its CSV tables by column name
## but callers may use their own names, so with `by_name` the columns are matched to `cols` by name,
## ignoring case, when every one of them is there, and otherwise taken in order.
.forcsColumns <- function(df, cols, subject, by_name = FALSE) {
  stopifnot(is.data.frame(df))
  df <- as.data.frame(df)
  if (ncol(df) != length(cols)) {
    stop(
      subject,
      " needs ",
      length(cols),
      " columns (",
      paste(cols, collapse = ", "),
      "); got ",
      ncol(df),
      call. = FALSE
    )
  }
  i <- match(tolower(cols), tolower(names(df)))
  if (by_name && !anyNA(i)) {
    df <- df[i]
  }
  names(df) <- cols
  rownames(df) <- NULL
  df
}

## Adds a problem for each column of `df` named in `spec` (name = c(lo, hi, whole)) whose values are
## not numbers from lo to hi, or not whole numbers when `whole` is 1. `ids` labels the rows.
.forcsCheckNumbers <- function(probs, df, spec, ids) {
  for (col in names(spec)) {
    r <- spec[[col]]
    x <- df[[col]]
    v <- suppressWarnings(as.numeric(as.character(x)))
    whole <- r[[3L]] == 1
    probs$add(
      is.na(v) | v < r[[1L]] | v > r[[2L]] | (whole & v != round(v)),
      paste0(
        col,
        " must be ",
        if (whole) "a whole number" else "a number",
        .rangeText(r[[1L]], r[[2L]])
      ),
      ids,
      as.character(x)
    )
  }
  invisible(NULL)
}

## A one-row table of whole numbers (ForCSOutput, ForCSMapControl).
.checkForCSRow <- function(df, cols, subject, lo, what) {
  df <- .forcsColumns(df, cols, subject)
  if (nrow(df) != 1L) {
    stop(subject, " needs 1 row; got ", nrow(df), call. = FALSE)
  }
  v <- suppressWarnings(as.numeric(unlist(lapply(df, as.character))))
  probs <- .landisProblems()
  probs$add(
    is.na(v) | v < lo | v != round(v),
    paste0(what, " must be whole numbers", .rangeText(lo)),
    cols,
    as.character(unlist(lapply(df, as.character)))
  )
  probs$stop_if_any(subject)
}

## ForCSOutput: four log intervals, each at least 1 (:188-201; InputParameters.cs:426-461).
.checkForCSOutputTables <- function(df) {
  .checkForCSRow(
    df,
    c("Biomass", "DOM_Pools", "Fluxes", "Summary"),
    "ForCSOutput table",
    1,
    "intervals"
  )
}

## ForCSMapControl: seven map switches, each at least 0 (:206-228; InputParameters.cs:978-1048).
.checkForCSMapControl <- function(df) {
  cols <- c("BiomassC", "SDOMC", "NBP", "NEP", "NPP", "RH", "ToFPS")
  .checkForCSRow(df, cols, "ForCSMapControl table", 0, "values")
}

## SpinUp: two flags, read as whole numbers (on above 0); a tolerance from 0 to 100 and at least 1
## iteration (:256-270; InputParameters.cs:476-502).
.checkForCSSpinUp <- function(df) {
  cols <- c("SpinUpFlag", "BiomassSpinUpFlag", "Tolerance", "MaxIterations")
  df <- .forcsColumns(df, cols, "SpinUp table")
  if (nrow(df) != 1L) {
    stop("SpinUp table needs 1 row; got ", nrow(df), call. = FALSE)
  }
  probs <- .landisProblems()
  flags <- unlist(lapply(df[1:2], as.character))
  probs$add(!flags %in% c("0", "1"), "flags must be 0 or 1", cols[1:2], flags)
  .forcsCheckNumbers(
    probs,
    df,
    list(Tolerance = c(0, 100, 0), MaxIterations = c(1, Inf, 1)),
    "SpinUp"
  )
  probs$stop_if_any("SpinUp table")
}

## AvailableLightBiomass: shade classes 1 to 5 in order, then one column per ecoregion, each value a
## Percentage from 0% to 100% (:281-298, :856-869). A value of 0 stops the run at the first cohort
## on that ecoregion (PlugIn.cs:428-433). Values may carry their "%" already.
.checkForCSAvailableLight <- function(df) {
  stopifnot(is.data.frame(df))
  if (nrow(df) != 5L || ncol(df) < 2L) {
    stop(
      "AvailableLightBiomass table needs 5 rows (shade classes 1 to 5) and a column for each ",
      "ecoregion after the class; got ",
      nrow(df),
      " rows and ",
      ncol(df),
      " columns",
      call. = FALSE
    )
  }
  eco <- names(df)[-1]
  vals <- matrix(trimws(as.character(unlist(df[, -1, drop = FALSE]))), nrow = 5L)
  num <- suppressWarnings(as.numeric(sub("%$", "", vals)))

  probs <- .landisProblems()
  probs$add(
    !isTRUE(all(suppressWarnings(as.numeric(df[[1]])) == 1:5)),
    "shade classes must be 1 to 5 in order",
    paste(df[[1]], collapse = " ")
  )
  probs$add(!grepl("^\\S+$", eco), "ecoregion names must be one word", paste0("'", eco, "'"))
  probs$add(duplicated(eco), "ecoregion named twice", eco)
  probs$add(
    is.na(num) | num <= 0 | num > 100,
    "values must be above 0% and at most 100%",
    paste("class", row(vals), eco[col(vals)]),
    vals
  )
  probs$stop_if_any("AvailableLightBiomass table")
}

## SpeciesParameters (:367-425; InputParameters.cs:528-578, 700-714): the species, each once, then
## its parameters in this order.
.FORCS_SPECIES_COLUMNS <- list(
  LeafLong = c(0.9, 5, 0),
  MortalShape = c(1, 50, 0),
  MerchMinAge = c(0, Inf, 1),
  MerchCurveA = c(0, 1, 0),
  MerchCurveB = c(0, 1, 0),
  PropNonMerch = c(0, 1, 0),
  GrowthShape = c(0, 1, 0),
  ShadeTolerance = c(0, 5, 1),
  FireTolerance = c(0, 5, 1)
)

.checkForCSSpecies <- function(df) {
  df <- .forcsColumns(df, c("Species", names(.FORCS_SPECIES_COLUMNS)), "SpeciesParameters table")
  sp <- trimws(as.character(df$Species))
  probs <- .landisProblems()
  probs$add(
    is.na(sp) | !grepl("^\\S+$", sp),
    "species names must be one word",
    paste0("'", sp, "'")
  )
  probs$add(duplicated(sp), "species listed twice", sp)
  .forcsCheckNumbers(probs, df, .FORCS_SPECIES_COLUMNS, sp)
  probs$stop_if_any("SpeciesParameters table")
}

## DOMPools: 10 pools, IDs 1 to 10 in order, a name and a proportion to air from 0 to 1 (:440-472;
## Soil.cs:73; DOMPool.cs:111-112).
.checkForCSDOMPools <- function(df) {
  df <- .forcsColumns(df, c("ID", "Name", "PropAir"), "DOMPools table")
  if (nrow(df) != 10L) {
    stop("DOMPools table needs 10 rows, one for each DOM pool; got ", nrow(df), call. = FALSE)
  }
  probs <- .landisProblems()
  probs$add(
    !isTRUE(all(suppressWarnings(as.numeric(df$ID)) == 1:10)),
    "IDs must be 1 to 10 in order",
    paste(df$ID, collapse = " ")
  )
  nm <- as.character(df$Name)
  probs$add(is.na(nm) | !nzchar(trimws(nm)), "names must not be blank", seq_len(10))
  .forcsCheckNumbers(probs, df, list(PropAir = c(0, 1, 0)), seq_len(10))
  probs$stop_if_any("DOMPools table")
}

## Names in a CSV that LANDIS-II's CSVParser would retype: it types a column from its first 5 rows,
## so in a column of numbers "01" is read as 1 and no longer matches the ecoregion or species
## (CSVParser.cs:43-152; InputParameterParser.cs:486-650).
.forcsRetypedNames <- function(probs, df, cols) {
  x <- trimws(unlist(lapply(df[cols], as.character)))
  num <- grepl("^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?$", x)
  changed <- (num & as.character(suppressWarnings(as.numeric(x))) != x) |
    tolower(x) %in% c("true", "false")
  probs$add(changed & !duplicated(x), "names that LANDIS-II would read as numbers", x)
  probs$add(is.na(x) | !nzchar(x), paste(paste(cols, collapse = " and "), "must not be blank"), x)
  invisible(NULL)
}

## A ForCS CSV table: columns by name or position (see .forcsColumns()), values checked by `spec`,
## names checked by .forcsRetypedNames(), and one row per `key`. Returns the table with the ForCS
## column names, ready to write.
.checkForCSCsv <- function(df, cols, spec, key, what, subject) {
  df <- .forcsColumns(df, cols, subject, by_name = TRUE)
  probs <- .landisProblems()
  .forcsRetypedNames(probs, df, intersect(c("Ecoregion", "Species"), cols))
  .forcsCheckNumbers(probs, df, spec, paste("row", seq_len(nrow(df))))
  k <- do.call(paste, unname(df[key]))
  probs$add(duplicated(k), paste("listed twice for one", what), k)
  if ("Year" %in% cols) {
    pair <- paste(df$Ecoregion, df$Species)
    year0 <- pair[suppressWarnings(as.numeric(as.character(df$Year))) == 0]
    probs$add(!unique(pair) %in% year0, "no Year 0 row", unique(pair))
  }
  probs$stop_if_any(subject)
  df
}

## EcoSppDOMParameters (:486-507; InputParameters.cs:667-690).
.checkForCSEcoSppDOM <- function(df) {
  .checkForCSCsv(
    df,
    c("Ecoregion", "Species", "DOMPool", "DecayRate", "AmountT0", "Q10"),
    list(DOMPool = c(1, 10, 1), DecayRate = c(0, 1, 0), AmountT0 = c(0, Inf, 0), Q10 = c(1, 5, 0)),
    c("Ecoregion", "Species", "DOMPool"),
    "ecoregion, species and pool",
    "EcoSppDOMParameters table"
  )
}

## ANPPTimeSeries (:552-583; ANPP.cs:44-59): Year 0 is the first row for every pair. A repeated year
## replaces the earlier one (TimeInput.cs:91-97).
.checkForCSANPP <- function(df) {
  .checkForCSCsv(
    df,
    c("Year", "Ecoregion", "Species", "ANPP", "ANPP-Std"),
    list(Year = c(-Inf, Inf, 1), ANPP = c(0, Inf, 0), `ANPP-Std` = c(0, Inf, 0)),
    c("Year", "Ecoregion", "Species"),
    "year, ecoregion and species",
    "ANPPTimeSeries table"
  )
}

## MaxBiomassTimeSeries (:600-627; ANPP.cs:103-104).
.checkForCSMaxBiomass <- function(df) {
  .checkForCSCsv(
    df,
    c("Year", "Ecoregion", "Species", "MaxBiomass"),
    list(Year = c(-Inf, Inf, 1), MaxBiomass = c(0, Inf, 0)),
    c("Year", "Ecoregion", "Species"),
    "year, ecoregion and species",
    "MaxBiomassTimeSeries table"
  )
}

## EstablishProbabilities (:642-662; ANPP.cs:157-158). A pair with no row at or before a year keeps
## its previous probability, so Year 0 is needed too (SpeciesData.cs:207-211). ForCS sets no upper
## bound; a probability above 1 is refused here.
.checkForCSEstablishment <- function(df) {
  .checkForCSCsv(
    df,
    c("Year", "Ecoregion", "Species", "Probability"),
    list(Year = c(0, Inf, 1), Probability = c(0, 1, 0)),
    c("Year", "Ecoregion", "Species"),
    "year, ecoregion and species",
    "EstablishProbabilities table"
  )
}

## RootDynamics (:665-710; InputParameters.cs:741-770): up to 5 rows for each ecoregion and species
## (a sixth is an index error), the first with MinABio 0, then rising. ForCS only prints a caution
## when the order is wrong, and then calculates roots from the wrong rows.
.checkForCSRoots <- function(df) {
  cols <- c(
    "Ecoregion",
    "Species",
    "MinABio",
    "Ratio",
    "PropFine",
    "FineTurnover",
    "CoarseTurnover"
  )
  df <- .forcsColumns(df, cols, "RootDynamics table")
  pair <- paste(df$Ecoregion, df$Species)
  probs <- .landisProblems()
  .forcsCheckNumbers(
    probs,
    df,
    list(
      MinABio = c(0, Inf, 0),
      Ratio = c(0, 1, 0),
      PropFine = c(0, 1, 0),
      FineTurnover = c(0, 1, 0),
      CoarseTurnover = c(0, 1, 0)
    ),
    paste("row", seq_len(nrow(df)))
  )
  m <- split(suppressWarnings(as.numeric(as.character(df$MinABio))), factor(pair, unique(pair)))
  n <- lengths(m)
  probs$add(n > 5L, "more than 5 rows", names(m), n)
  rising <- vapply(m, function(v) isTRUE(v[[1L]] == 0 && all(diff(v) > 0)), logical(1))
  probs$add(
    !rising,
    "MinABio must start at 0 and rise for each ecoregion and species",
    names(m),
    vapply(m, \(v) paste(v, collapse = ", "), "")
  )
  probs$stop_if_any("RootDynamics table")
}

## Each number of `df` formatted on its own for a whitespace-delimited table, without scientific
## notation. apply() over a data.frame goes through as.matrix(), which formats a whole column at once,
## so one small value turns a column scientific and an integer field cannot read 1e+05.
.forcsRows <- function(df, sep = "  ") {
  cols <- lapply(df, function(x) {
    if (is.numeric(x)) {
      vapply(x, format, "", digits = 15, scientific = FALSE, trim = TRUE)
    } else {
      as.character(x)
    }
  })
  do.call(paste, c(unname(cols), sep = sep))
}

## A double column for a ForCS CSV: each value with a decimal point, so that the CSVParser types the
## column as Double from its first 5 rows (CSVParser.cs:43-152) and any later fraction fits.
.forcsDouble <- function(x) {
  s <- vapply(as.numeric(x), format, "", digits = 15, scientific = FALSE, trim = TRUE)
  ifelse(grepl("[.]", s), s, paste0(s, ".0"))
}

## Writes a checked ForCS CSV table, the `double` columns with a decimal point and the whole-number
## columns without one.
.forcsWriteCsv <- function(df, file, double) {
  for (col in names(df)) {
    if (col %in% double) {
      df[[col]] <- .forcsDouble(df[[col]])
    } else if (is.numeric(df[[col]])) {
      df[[col]] <- vapply(df[[col]], format, "", scientific = FALSE, trim = TRUE)
    }
  }
  utils::write.csv(df, file, row.names = FALSE, quote = FALSE)
}

## The climate table (InputClimateParser.cs:60-94): a whole Year of 0 or later, an ecoregion and a
## mean temperature. An ecoregion with no row at or before a year keeps its last temperature, with
## no message, so each needs a Year 0 row (EcoregionData.cs:182-213).
.checkForCSClimate <- function(df) {
  df <- .forcsColumns(df, c("Year", "Ecoregion", "AvgT"), "ForCS climate table")
  probs <- .landisProblems()
  eco <- trimws(as.character(df$Ecoregion))
  probs$add(
    is.na(eco) | !grepl("^\\S+$", eco),
    "ecoregion names must be one word",
    paste0("'", eco, "'")
  )
  .forcsCheckNumbers(
    probs,
    df,
    list(Year = c(0, Inf, 1), AvgT = c(-Inf, Inf, 0)),
    paste("row", seq_len(nrow(df)))
  )
  year0 <- eco[suppressWarnings(as.numeric(as.character(df$Year))) == 0]
  probs$add(!unique(eco) %in% year0, "no Year 0 row", unique(eco))
  probs$stop_if_any("ForCS climate table")
  df
}

## One table of the disturbance matrix file (InputDMParser.cs:80-290). `from` is "DOM" (pools 1-10)
## or "Biomass" (pools 1-6: the parser takes up to 10 in DisturbOtherTransferBiomass, but pools 7-10
## do not exist, DisturbTransferFromPool.cs:202-203). DOM rows may sum to at most 1 and biomass rows
## must sum to 1: ForCS only prints a line when they do not, and the carbon is lost or created.
.checkForCSTransfers <- function(df, table, fire, from) {
  to <- if (from == "DOM") c("ToAir", "ToDOM", "ToFPS") else c("ToAir", "ToFPS", "ToDOM")
  first <- if (fire) "Intensity" else "Disturbance"
  df <- .forcsColumns(df, c(first, paste0("From", from), to), paste(table, "table"))
  ids <- paste("row", seq_len(nrow(df)))
  probs <- .landisProblems()
  spec <- stats::setNames(list(c(1, if (from == "DOM") 10 else 6, 1)), paste0("From", from))
  if (fire) {
    spec <- c(list(Intensity = c(1, 5, 1)), spec)
  } else {
    nm <- as.character(df$Disturbance)
    probs$add(
      is.na(nm) | !grepl("^\\S+$", nm),
      "disturbance names must be one word",
      paste0("'", nm, "'")
    )
  }
  spec[to] <- list(c(0, 1, 0))
  .forcsCheckNumbers(probs, df, spec, ids)
  s <- Reduce(`+`, lapply(df[to], \(x) suppressWarnings(as.numeric(as.character(x)))))
  if (from == "DOM") {
    probs$add(s > 1 + 1e-9, "proportions must sum to 1 or less", ids, format(s))
  } else {
    probs$add(abs(s - 1) > 1e-9, "proportions must sum to 1", ids, format(s))
  }
  probs$stop_if_any(paste(table, "table"))
  df
}

## The snag table (InputSnagParser.cs:60-146): a species, ages at and since death from 0 to 999, and
## the cause. CheckDisturbanceType loops down to index 1, so "fire" (index 0) never matches, and
## "land use" is two words; the match is case-sensitive.
.FORCS_SNAG_CAUSES <- c("harvest", "wind", "bda", "drought", "other")

.checkForCSSnags <- function(df) {
  df <- .forcsColumns(df, c("Species", "AgeAtDeath", "TimeSinceDeath", "Cause"), "snag table")
  if (nrow(df) > 20L) {
    stop("snag table holds at most 20 rows; got ", nrow(df), call. = FALSE)
  }
  ids <- paste("row", seq_len(nrow(df)))
  probs <- .landisProblems()
  .forcsCheckNumbers(probs, df, list(AgeAtDeath = c(0, 999, 1), TimeSinceDeath = c(0, 999, 1)), ids)
  probs$add(
    !df$Cause %in% .FORCS_SNAG_CAUSES,
    paste0("Cause must be ", paste(.FORCS_SNAG_CAUSES[1:4], collapse = ", "), " or other"),
    ids,
    as.character(df$Cause)
  )
  probs$stop_if_any("snag table")
  df
}
