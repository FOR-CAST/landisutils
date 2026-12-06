#' Required keys in `NECNSuccession$SoilMaps`
#' @keywords internal
.necnSoilMapKeys <- c(
  ## soil physical maps (section 2.7)
  "SoilDepthMapName",
  "SoilDrainMapName",
  "SoilBaseFlowMapName",
  "SoilStormFlowMapName",
  "SoilFieldCapacityMapName",
  "SoilWiltingPointMapName",
  ## Sand must precede Clay -- the upstream NECN parser checks this order
  ## (verified against ghcr.io/landis-ii-foundation/landis-ii-v8-release:main).
  "SoilPercentSandMapName",
  "SoilPercentClayMapName",
  ## initial soil + dead wood maps (section 2.8)
  "InitialSOM1CsurfMapName",
  "InitialSOM1NsurfMapName",
  "InitialSOM1CsoilMapName",
  "InitialSOM1NsoilMapName",
  "InitialSOM2CMapName",
  "InitialSOM2NMapName",
  "InitialSOM3CMapName",
  "InitialSOM3NMapName",
  "InitialDeadWoodSurfaceMapName",
  ## Upstream parser key is `InitialDeadCoarseRootsMapName`, not `InitialDeadWoodRootsMapName`
  ## (verified against ghcr.io/landis-ii-foundation/landis-ii-v8-release:main).
  "InitialDeadCoarseRootsMapName"
)

## The three key vectors below are each in the order the parser reads them
## (Extension-NECN-Succession@2b3aa3e, src/utility/InputParameterParser.cs): every key is optional,
## and an optional key out of order is left unread, so the next required keyword fails. Each output
## map name is followed by its frequency.

#' Allowed keys in `NECNSuccession$OptionalClimateMaps` (parser lines 169-198)
#' @keywords internal
.necnOptionalClimateMapKeys <- c(
  "NormalSWAMapName",
  "NormalCWDMapName",
  "NormalTempMapName",
  "SlopeMapName",
  "AspectMapName"
)

#' Allowed keys in `NECNSuccession$OutputMaps` (parser lines 366-419)
#' @keywords internal
.necnOutputMapKeys <- c(
  "ANPPMapName",
  "ANPPMapFrequency",
  "ANEEMapName",
  "ANEEMapFrequency",
  "SoilCarbonMapName",
  "SoilCarbonMapFrequency",
  "SoilNitrogenMapName",
  "SoilNitrogenMapFrequency",
  "TotalCMapName",
  "TotalCMapFrequency"
)

#' Allowed keys in `NECNSuccession$VariableOverrides` (parser lines 330-364)
#' @keywords internal
.necnVariableOverrideKeys <- c(
  "StormFlowOverride",
  "WaterLossFactor1Override",
  "WaterLossFactor2Override",
  "AnaerobicFactor1Override",
  "AnaerobicFactor2Override",
  "AnaerobicFactor3Override"
)

#' NECN Succession Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Net Ecosystem CN Succession v8 Extension User Guide
#'   <https://github.com/LANDIS-II-Foundation/Extension-NECN-Succession/blob/master/docs/LANDIS-II%20Net%20Ecosystem%20CN%20Succession%20v8%20User%20Guide.pdf>
#'
#' @seealso
#' Helpers that prepare inputs for this extension:
#' [prepNECNFireReductionParameters()].
#' Shared scenario inputs:
#' [prepClimateConfig()],
#' [prepInitialCommunities()],
#' [prepSpeciesData()].
#'
#' @family NECN Succession helpers
#'
#' @export
NECNSuccession <- R6Class(
  "NECNSuccession",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer.
    #' @template param_SeedingAlgorithm
    #' @param InitialCommunitiesCSV Character. Relative file path to the
    #'   initial communities CSV (see §4 of the user guide).
    #' @param InitialCommunitiesMap Character. Relative file path to the
    #'   initial communities raster.
    #' @param ClimateConfigFile Character. Relative file path to the climate
    #'   library configuration file.
    #' @param SoilMaps Named list of relative file paths for required soil physical
    #'   and initial soil organic matter / dead wood map inputs. Keys must match
    #'   the NECN keywords (Tables 1 and 2 of the user guide): `r .fmtKeys(.necnSoilMapKeys)`.
    #' @param OptionalClimateMaps (Optional) Named list of relative file paths for
    #'   any of `r .fmtKeys(.necnOptionalClimateMapKeys)`. They are written in
    #'   that order, the order the parser reads them.
    #' @param CalibrateMode Logical, or character indicating "yes" or "no".
    #' @param SmokeModelOutputs Logical, or character indicating "yes" or "no".
    #' @param Write_SWA_Maps Logical, or character indicating "yes" or "no".
    #' @param Write_CWD_Maps Logical, or character indicating "yes" or "no".
    #' @param Write_Temperature_Maps Logical, or character indicating "yes" or "no".
    #' @param Write_Species_Drought_Maps Logical, or character indicating
    #'   "yes" or "no".
    #' @param WaterDecayFunction Character. One of `"Linear"` or `"Ratio"`.
    #' @param ProbabilityEstablishAdjust Numeric in `[0, 1]`. Multiplier applied
    #'   to the probability of establishment. Default `1.0`.
    #' @param InitialMineralN Numeric in `[0, 5000]`. Initial mineral N ($g/m^2$).
    #' @param InitialFineFuels Numeric in `[0, 1]`. Fraction of initial dead wood
    #'   allocated to fine fuels.
    #' @param AtmosphericNSlope Numeric in `[-1, 2]`. Slope for linear
    #'   N-deposition model. Set it and `AtmosphericNIntercept` both to -1 to
    #'   take N deposition from the climate library instead, or both to 0 or
    #'   more; `$write()` refuses any other pair.
    #' @param AtmosphericNIntercept Numeric in `[-1, 2]`. Intercept for linear
    #'   N-deposition model; see `AtmosphericNSlope`.
    #' @param Latitude Numeric in `[0, 70]`. Study-site latitude (degrees).
    #' @param DenitrificationRate Numeric in `[0, 1]`. Monthly fraction of mineral
    #'   N lost through ammonia volatilization and denitrification.
    #' @param DecayRateSurf Numeric in `[0, 10]`. Max decay rate of SOM1-surface pool.
    #' @param DecayRateSOM1 Numeric in `[0, 10]`. Max decay rate of SOM1-soil pool.
    #' @param DecayRateSOM2 Numeric in `[0, 1]`. Max decay rate of SOM2 (slow) pool.
    #' @param DecayRateSOM3 Numeric in `[0, 1]`. Max decay rate of SOM3 (passive) pool.
    #' @param GrassThresholdMultiplier (Optional) Numeric in `[0, 10]`.
    #'   Grass/tree competition multiplier; see user guide §2.28.
    #' @param OutputMaps (Optional) Named list of optional output-map keywords and values.
    #'   See table 3 of the user guide. Allowed names: `r .fmtKeys(.necnOutputMapKeys)`.
    #'   Each `*MapName`, one word, needs its `*MapFrequency`, a whole number of 1
    #'   or more. NECN v8 ignores both values: it writes its maps every
    #'   succession timestep whether or not these are set, to fixed paths such as
    #'   `NECN/AG_NPP-{timestep}.tif`, `NECN/ANEE-{timestep}.tif`,
    #'   `NECN/SOMTC-{timestep}.tif`, `NECN/SoilN-{timestep}.tif` and
    #'   `NECN/TotalC-{timestep}.tif`. A `*MapName` only adds the map to the
    #'   run's metadata.
    #' @param CreateInputCommunityMaps Logical, or character indicating "yes" or "no".
    #' @param InputCommunityMapFrequency Integer. How often, in years, to write
    #'   the input community maps; a whole number of 1 or more, required when
    #'   `CreateInputCommunityMaps` is `TRUE`.
    #' @param VariableOverrides (Optional) Named list of numeric override values.
    #'   Allowed names: `r .fmtKeys(.necnVariableOverrideKeys)`.
    #' @param SpeciesParameters Character. Relative file path to the
    #'   species-parameters CSV (see §2.32, Table 4, of the user guide).
    #' @param DroughtMortalityParameters (Optional) Character. Relative file path
    #'   to the drought-mortality-parameters CSV (see §2.33, Table 5, of
    #'   the user guide).
    #' @param FireReductionParameters `data.frame` with columns `FireSeverity`,
    #'   `CoarseDebrisReduction`, `FineLitterReduction`, `CohortWoodReduction`,
    #'   `CohortLeafReduction`, `SOMReduction`. Required even when no fire
    #'   extension is used.
    #' @param HarvestReductionParameters (Optional) `data.frame` with columns
    #'   `PrescriptionName`, `DeadWoodReduction`, `DeadLitterReduction`,
    #'   `SOMReduction`, `CohortWoodRemoval`, `CohortLeafRemoval`. Without one,
    #'   the table's keyword is written with no rows, as the parser requires it.
    initialize = function(
      path,
      Timestep = 10L,
      SeedingAlgorithm = NULL,
      InitialCommunitiesCSV = NULL,
      InitialCommunitiesMap = NULL,
      ClimateConfigFile = NULL,
      SoilMaps = NULL,
      OptionalClimateMaps = NULL,
      CalibrateMode = NULL,
      SmokeModelOutputs = NULL,
      Write_SWA_Maps = NULL,
      Write_CWD_Maps = NULL,
      Write_Temperature_Maps = NULL,
      Write_Species_Drought_Maps = NULL,
      WaterDecayFunction = NULL,
      ProbabilityEstablishAdjust = 1.0,
      InitialMineralN = NULL,
      InitialFineFuels = NULL,
      AtmosphericNSlope = NULL,
      AtmosphericNIntercept = NULL,
      Latitude = NULL,
      DenitrificationRate = NULL,
      DecayRateSurf = NULL,
      DecayRateSOM1 = NULL,
      DecayRateSOM2 = NULL,
      DecayRateSOM3 = NULL,
      GrassThresholdMultiplier = NULL,
      OutputMaps = NULL,
      CreateInputCommunityMaps = NULL,
      InputCommunityMapFrequency = NULL,
      VariableOverrides = NULL,
      SpeciesParameters = NULL,
      DroughtMortalityParameters = NULL,
      FireReductionParameters = NULL,
      HarvestReductionParameters = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      private$.LandisData <- "NECN Succession"
      self$Timestep <- Timestep

      self$type <- "succession"
      self$path <- path
      self$files <- "necn-succession.txt" ## file won't exist yet

      ## additional fields for this extension
      self$SeedingAlgorithm <- SeedingAlgorithm %||% "WardSeedDispersal"
      self$InitialCommunitiesCSV <- InitialCommunitiesCSV
      self$InitialCommunitiesMap <- InitialCommunitiesMap
      self$ClimateConfigFile <- ClimateConfigFile
      self$SoilMaps <- SoilMaps
      self$OptionalClimateMaps <- OptionalClimateMaps
      self$CalibrateMode <- CalibrateMode %||% FALSE
      self$SmokeModelOutputs <- SmokeModelOutputs %||% FALSE
      self$Write_SWA_Maps <- Write_SWA_Maps %||% FALSE
      self$Write_CWD_Maps <- Write_CWD_Maps %||% FALSE
      self$Write_Temperature_Maps <- Write_Temperature_Maps %||% FALSE
      self$Write_Species_Drought_Maps <- Write_Species_Drought_Maps %||% FALSE
      self$WaterDecayFunction <- WaterDecayFunction %||% "Linear"
      self$ProbabilityEstablishAdjust <- ProbabilityEstablishAdjust %||% 1.0
      self$InitialMineralN <- InitialMineralN
      self$InitialFineFuels <- InitialFineFuels
      self$AtmosphericNSlope <- AtmosphericNSlope
      self$AtmosphericNIntercept <- AtmosphericNIntercept
      self$Latitude <- Latitude
      self$DenitrificationRate <- DenitrificationRate
      self$DecayRateSurf <- DecayRateSurf
      self$DecayRateSOM1 <- DecayRateSOM1
      self$DecayRateSOM2 <- DecayRateSOM2
      self$DecayRateSOM3 <- DecayRateSOM3
      self$GrassThresholdMultiplier <- GrassThresholdMultiplier
      self$OutputMaps <- OutputMaps
      self$CreateInputCommunityMaps <- CreateInputCommunityMaps %||% FALSE
      self$InputCommunityMapFrequency <- InputCommunityMapFrequency
      self$VariableOverrides <- VariableOverrides
      self$SpeciesParameters <- SpeciesParameters
      self$DroughtMortalityParameters <- DroughtMortalityParameters
      self$FireReductionParameters <- FireReductionParameters
      self$HarvestReductionParameters <- HarvestReductionParameters
    },

    #' @description Write extension inputs to disk
    write = function() {
      stopifnot(
        !is.null(self$InitialCommunitiesCSV),
        !is.null(self$InitialCommunitiesMap),
        !is.null(self$ClimateConfigFile),
        !is.null(self$SoilMaps),
        all(.necnSoilMapKeys %in% names(self$SoilMaps)),
        !is.null(self$InitialMineralN),
        !is.null(self$InitialFineFuels),
        !is.null(self$AtmosphericNSlope),
        !is.null(self$AtmosphericNIntercept),
        !is.null(self$Latitude),
        !is.null(self$DenitrificationRate),
        !is.null(self$DecayRateSurf),
        !is.null(self$DecayRateSOM1),
        !is.null(self$DecayRateSOM2),
        !is.null(self$DecayRateSOM3),
        !is.null(self$SpeciesParameters),
        !is.null(self$FireReductionParameters)
      )
      icMaps <- isTRUE(self$CreateInputCommunityMaps == "yes")
      if (icMaps && is.null(self$InputCommunityMapFrequency)) {
        stop("CreateInputCommunityMaps needs InputCommunityMapFrequency", call. = FALSE)
      }
      ## N deposition is intercept + slope x precipitation unless either is -1, when it comes from
      ## the climate library; a negative deposition stops the run (Main.cs:79-89)
      ndep <- c(self$AtmosphericNSlope, self$AtmosphericNIntercept)
      if (!(all(ndep == -1) || all(ndep >= 0))) {
        stop(
          "AtmosphericNSlope and AtmosphericNIntercept must both be -1 (N deposition from the ",
          "climate library) or both 0 or more; got slope ",
          format(ndep[[1L]]),
          ", intercept ",
          format(ndep[[2L]]),
          call. = FALSE
        )
      }
      ## optional keys in the parser's order (see .necnOptionalClimateMapKeys)
      inOrder <- function(x, keys) {
        unlist(lapply(intersect(keys, names(x)), function(k) insertValue(k, x[[k]])))
      }

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertValue("SeedingAlgorithm", self$SeedingAlgorithm),
          insertFile("InitialCommunitiesCSV", self$InitialCommunitiesCSV),
          insertFile("InitialCommunitiesMap", self$InitialCommunitiesMap),
          insertFile("ClimateConfigFile", self$ClimateConfigFile),
          unlist(lapply(.necnSoilMapKeys, function(k) insertFile(k, self$SoilMaps[[k]]))),
          unlist(lapply(
            intersect(.necnOptionalClimateMapKeys, names(self$OptionalClimateMaps)),
            \(k) {
              insertFile(k, self$OptionalClimateMaps[[k]])
            }
          )),
          insertValue("CalibrateMode", self$CalibrateMode),
          insertValue("SmokeModelOutputs", self$SmokeModelOutputs),
          insertValue("Write_SWA_Maps", self$Write_SWA_Maps),
          insertValue("Write_CWD_Maps", self$Write_CWD_Maps),
          insertValue("Write_Temperature_Maps", self$Write_Temperature_Maps),
          insertValue("Write_Species_Drought_Maps", self$Write_Species_Drought_Maps),
          insertValue("WaterDecayFunction", self$WaterDecayFunction),
          insertValue("ProbabilityEstablishAdjust", self$ProbabilityEstablishAdjust),
          insertValue("InitialMineralN", self$InitialMineralN),
          insertValue("InitialFineFuels", self$InitialFineFuels),
          insertValue("AtmosphericNSlope", self$AtmosphericNSlope),
          insertValue("AtmosphericNIntercept", self$AtmosphericNIntercept),
          insertValue("Latitude", self$Latitude),
          insertValue("DenitrificationRate", self$DenitrificationRate),
          insertValue("DecayRateSurf", self$DecayRateSurf),
          insertValue("DecayRateSOM1", self$DecayRateSOM1),
          insertValue("DecayRateSOM2", self$DecayRateSOM2),
          insertValue("DecayRateSOM3", self$DecayRateSOM3),
          if (!is.null(self$GrassThresholdMultiplier)) {
            insertValue("GrassThresholdMultiplier", self$GrassThresholdMultiplier)
          },
          ## The parser reads CreateInputCommunityMaps as text, so ANY value, "no" included, turns
          ## the maps on and must be followed by InputCommunityMapFrequency (parser lines 319-328):
          ## write the pair only when the maps are wanted.
          if (icMaps) {
            c(
              insertValue("CreateInputCommunityMaps", "yes"),
              insertValue("InputCommunityMapFrequency", self$InputCommunityMapFrequency)
            )
          },
          inOrder(self$VariableOverrides, .necnVariableOverrideKeys),
          inOrder(self$OutputMaps, .necnOutputMapKeys),
          insertFile("SpeciesParameters", self$SpeciesParameters),
          if (!is.null(self$DroughtMortalityParameters)) {
            insertFile("DroughtMortalityParameters", self$DroughtMortalityParameters)
          },
          insertNECNFireReductionParameters(self$FireReductionParameters),
          insertNECNHarvestReductionParameters(self$HarvestReductionParameters)
        ),
        file.path(self$path, self$files[1])
      )

      ## register input files so the scenario can collect them
      self$add_file(self$InitialCommunitiesCSV)
      self$add_file(self$InitialCommunitiesMap)
      self$add_file(self$ClimateConfigFile)
      self$add_file(self$SpeciesParameters)
      if (!is.null(self$DroughtMortalityParameters)) {
        self$add_file(self$DroughtMortalityParameters)
      }
      for (k in .necnSoilMapKeys) {
        self$add_file(self$SoilMaps[[k]])
      }
      for (k in names(self$OptionalClimateMaps %||% list())) {
        self$add_file(self$OptionalClimateMaps[[k]])
      }

      return(invisible(self))
    }
  ),

  private = list(
    .SeedingAlgorithm = NULL,
    .InitialCommunitiesCSV = NULL,
    .InitialCommunitiesMap = NULL,
    .ClimateConfigFile = NULL,
    .SoilMaps = NULL,
    .OptionalClimateMaps = NULL,
    .CalibrateMode = NULL,
    .SmokeModelOutputs = NULL,
    .Write_SWA_Maps = NULL,
    .Write_CWD_Maps = NULL,
    .Write_Temperature_Maps = NULL,
    .Write_Species_Drought_Maps = NULL,
    .WaterDecayFunction = NULL,
    .ProbabilityEstablishAdjust = NULL,
    .InitialMineralN = NULL,
    .InitialFineFuels = NULL,
    .AtmosphericNSlope = NULL,
    .AtmosphericNIntercept = NULL,
    .Latitude = NULL,
    .DenitrificationRate = NULL,
    .DecayRateSurf = NULL,
    .DecayRateSOM1 = NULL,
    .DecayRateSOM2 = NULL,
    .DecayRateSOM3 = NULL,
    .GrassThresholdMultiplier = NULL,
    .OutputMaps = NULL,
    .CreateInputCommunityMaps = NULL,
    .InputCommunityMapFrequency = NULL,
    .VariableOverrides = NULL,
    .SpeciesParameters = NULL,
    .DroughtMortalityParameters = NULL,
    .FireReductionParameters = NULL,
    .HarvestReductionParameters = NULL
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

    #' @field InitialCommunitiesCSV Character. Relative file path.
    InitialCommunitiesCSV = function(value) {
      if (missing(value)) {
        return(private$.InitialCommunitiesCSV)
      } else {
        .checkCommunitiesCsv(value)
        private$.InitialCommunitiesCSV <- .relPath(value, self$path)
      }
    },

    #' @field InitialCommunitiesMap Character. Relative file path.
    InitialCommunitiesMap = function(value) {
      if (missing(value)) {
        return(private$.InitialCommunitiesMap)
      } else {
        private$.InitialCommunitiesMap <- .relPath(value, self$path)
      }
    },

    #' @field ClimateConfigFile Character. Relative file path.
    ClimateConfigFile = function(value) {
      if (missing(value)) {
        return(private$.ClimateConfigFile)
      } else {
        private$.ClimateConfigFile <- .relPath(value, self$path)
      }
    },

    #' @field SoilMaps Named list of relative file paths. Required keys: `r .fmtKeys(.necnSoilMapKeys)`.
    SoilMaps = function(value) {
      if (missing(value)) {
        return(private$.SoilMaps)
      } else {
        if (is.null(value)) {
          private$.SoilMaps <- NULL
          return(invisible())
        }
        stopifnot(is.list(value), !is.null(names(value)), all(names(value) %in% .necnSoilMapKeys))
        private$.SoilMaps <- lapply(value, .relPath, start = self$path)
      }
    },

    #' @field OptionalClimateMaps Named list of relative file paths.
    #'   Allowed keys: `r .fmtKeys(.necnOptionalClimateMapKeys)`.
    OptionalClimateMaps = function(value) {
      if (missing(value)) {
        return(private$.OptionalClimateMaps)
      } else {
        if (is.null(value)) {
          private$.OptionalClimateMaps <- NULL
          return(invisible())
        }
        stopifnot(
          is.list(value),
          !is.null(names(value)),
          all(names(value) %in% .necnOptionalClimateMapKeys)
        )
        private$.OptionalClimateMaps <- lapply(value, .relPath, start = self$path)
      }
    },

    #' @field CalibrateMode Logical, or character indicating "yes" or "no".
    CalibrateMode = function(value) {
      if (missing(value)) {
        return(private$.CalibrateMode)
      } else {
        private$.CalibrateMode <- yesno(value)
      }
    },

    #' @field SmokeModelOutputs Logical, or character indicating "yes" or "no".
    SmokeModelOutputs = function(value) {
      if (missing(value)) {
        return(private$.SmokeModelOutputs)
      } else {
        private$.SmokeModelOutputs <- yesno(value)
      }
    },

    #' @field Write_SWA_Maps Logical, or character indicating "yes" or "no".
    Write_SWA_Maps = function(value) {
      if (missing(value)) {
        return(private$.Write_SWA_Maps)
      } else {
        private$.Write_SWA_Maps <- yesno(value)
      }
    },

    #' @field Write_CWD_Maps Logical, or character indicating "yes" or "no".
    Write_CWD_Maps = function(value) {
      if (missing(value)) {
        return(private$.Write_CWD_Maps)
      } else {
        private$.Write_CWD_Maps <- yesno(value)
      }
    },

    #' @field Write_Temperature_Maps Logical, or character indicating "yes" or "no".
    Write_Temperature_Maps = function(value) {
      if (missing(value)) {
        return(private$.Write_Temperature_Maps)
      } else {
        private$.Write_Temperature_Maps <- yesno(value)
      }
    },

    #' @field Write_Species_Drought_Maps Logical, or character indicating "yes" or "no".
    Write_Species_Drought_Maps = function(value) {
      if (missing(value)) {
        return(private$.Write_Species_Drought_Maps)
      } else {
        private$.Write_Species_Drought_Maps <- yesno(value)
      }
    },

    #' @field WaterDecayFunction Character. One of `"Linear"` or `"Ratio"`.
    WaterDecayFunction = function(value) {
      if (missing(value)) {
        return(private$.WaterDecayFunction)
      } else {
        stopifnot(value %in% c("Linear", "Ratio"))
        private$.WaterDecayFunction <- value
      }
    },

    ## Ranges below are the parser's VerifyRange() and setter checks
    ## (Extension-NECN-Succession@2b3aa3e, src/utility/InputParameters.cs:301-302, :1071-1127).

    #' @field ProbabilityEstablishAdjust Numeric in `[0, 1]`.
    ProbabilityEstablishAdjust = function(value) {
      if (missing(value)) {
        return(private$.ProbabilityEstablishAdjust)
      } else {
        .checkValue(value, "ProbabilityEstablishAdjust", 0, 1)
        private$.ProbabilityEstablishAdjust <- value
      }
    },

    #' @field InitialMineralN Numeric in `[0, 5000]` (g m-2).
    InitialMineralN = function(value) {
      if (missing(value)) {
        return(private$.InitialMineralN)
      } else {
        .checkValue(value, "InitialMineralN", 0, 5000)
        private$.InitialMineralN <- value
      }
    },

    #' @field InitialFineFuels Numeric in `[0, 1]`.
    InitialFineFuels = function(value) {
      if (missing(value)) {
        return(private$.InitialFineFuels)
      } else {
        .checkValue(value, "InitialFineFuels", 0, 1)
        private$.InitialFineFuels <- value
      }
    },

    #' @field AtmosphericNSlope Numeric in `[-1, 2]`.
    AtmosphericNSlope = function(value) {
      if (missing(value)) {
        return(private$.AtmosphericNSlope)
      } else {
        .checkValue(value, "AtmosphericNSlope", -1, 2)
        private$.AtmosphericNSlope <- value
      }
    },

    #' @field AtmosphericNIntercept Numeric in `[-1, 2]`.
    AtmosphericNIntercept = function(value) {
      if (missing(value)) {
        return(private$.AtmosphericNIntercept)
      } else {
        .checkValue(value, "AtmosphericNIntercept", -1, 2)
        private$.AtmosphericNIntercept <- value
      }
    },

    #' @field Latitude Numeric in `[0, 70]` (degrees).
    Latitude = function(value) {
      if (missing(value)) {
        return(private$.Latitude)
      } else {
        .checkValue(value, "Latitude", 0, 70)
        private$.Latitude <- value
      }
    },

    #' @field DenitrificationRate Numeric in `[0, 1]`.
    DenitrificationRate = function(value) {
      if (missing(value)) {
        return(private$.DenitrificationRate)
      } else {
        .checkValue(value, "DenitrificationRate", 0, 1)
        private$.DenitrificationRate <- value
      }
    },

    #' @field DecayRateSurf Numeric in `[0, 10]`.
    DecayRateSurf = function(value) {
      if (missing(value)) {
        return(private$.DecayRateSurf)
      } else {
        .checkValue(value, "DecayRateSurf", 0, 10)
        private$.DecayRateSurf <- value
      }
    },

    #' @field DecayRateSOM1 Numeric in `[0, 10]`.
    DecayRateSOM1 = function(value) {
      if (missing(value)) {
        return(private$.DecayRateSOM1)
      } else {
        .checkValue(value, "DecayRateSOM1", 0, 10)
        private$.DecayRateSOM1 <- value
      }
    },

    #' @field DecayRateSOM2 Numeric in `[0, 1]`.
    DecayRateSOM2 = function(value) {
      if (missing(value)) {
        return(private$.DecayRateSOM2)
      } else {
        .checkValue(value, "DecayRateSOM2", 0, 1)
        private$.DecayRateSOM2 <- value
      }
    },

    #' @field DecayRateSOM3 Numeric in `[0, 1]`.
    DecayRateSOM3 = function(value) {
      if (missing(value)) {
        return(private$.DecayRateSOM3)
      } else {
        .checkValue(value, "DecayRateSOM3", 0, 1)
        private$.DecayRateSOM3 <- value
      }
    },

    #' @field GrassThresholdMultiplier Numeric in `[0, 10]`.
    GrassThresholdMultiplier = function(value) {
      if (missing(value)) {
        return(private$.GrassThresholdMultiplier)
      } else {
        .checkValue(value, "GrassThresholdMultiplier", 0, 10)
        private$.GrassThresholdMultiplier <- value
      }
    },

    #' @field OutputMaps Named list. See table 3 of the user guide.
    #'   Allowed names: `r .fmtKeys(.necnOutputMapKeys)`. Each `*MapName`, one
    #'   word, needs its `*MapFrequency`, a whole number of 1 or more. NECN
    #'   ignores both values (see the `OutputMaps` argument).
    OutputMaps = function(value) {
      if (missing(value)) {
        return(private$.OutputMaps)
      } else {
        if (is.null(value)) {
          private$.OutputMaps <- NULL
          return(invisible())
        }
        stopifnot(is.list(value), !is.null(names(value)), all(names(value) %in% .necnOutputMapKeys))
        ## each name needs its frequency and each frequency its name (parser lines 366-419)
        partner <- ifelse(
          endsWith(names(value), "MapName"),
          sub("MapName$", "MapFrequency", names(value)),
          sub("MapFrequency$", "MapName", names(value))
        )
        if (any(!partner %in% names(value))) {
          stop(
            "OutputMaps entries come in name and frequency pairs; missing: ",
            paste(partner[!partner %in% names(value)], collapse = ", "),
            call. = FALSE
          )
        }
        for (k in names(value)) {
          if (endsWith(k, "MapFrequency")) {
            .checkValue(value[[k]], paste0("OutputMaps$", k), lo = 1, whole = TRUE)
          }
          ## NECN reads the name as one word and never uses it, so nothing else is required of it
          ## (Extension-NECN-Succession@2b3aa3e, src/PlugIn.cs:224, src/Outputs.cs:591-720)
          v <- value[[k]]
          if (
            endsWith(k, "MapName") && !(is.character(v) && length(v) == 1L && grepl("^\\S+$", v))
          ) {
            stop(
              "OutputMaps$",
              k,
              " must be one word; got ",
              paste(format(v), collapse = ", "),
              call. = FALSE
            )
          }
        }
        private$.OutputMaps <- value
      }
    },

    #' @field CreateInputCommunityMaps Logical, or character indicating "yes" or "no".
    CreateInputCommunityMaps = function(value) {
      if (missing(value)) {
        return(private$.CreateInputCommunityMaps)
      } else {
        private$.CreateInputCommunityMaps <- yesno(value)
      }
    },

    #' @field InputCommunityMapFrequency Integer of 1 or more.
    InputCommunityMapFrequency = function(value) {
      if (missing(value)) {
        return(private$.InputCommunityMapFrequency)
      } else {
        ## the run divides the year by this frequency (PlugIn.cs:227)
        .checkValue(value, "InputCommunityMapFrequency", lo = 1, whole = TRUE)
        private$.InputCommunityMapFrequency <- value
      }
    },

    #' @field VariableOverrides Named list. Allowed names: `r .fmtKeys(.necnVariableOverrideKeys)`.
    VariableOverrides = function(value) {
      if (missing(value)) {
        return(private$.VariableOverrides)
      } else {
        if (is.null(value)) {
          private$.VariableOverrides <- NULL
          return(invisible())
        }
        stopifnot(is.list(value), !is.null(names(value)))
        unknown <- setdiff(names(value), .necnVariableOverrideKeys)
        if (length(unknown) > 0L) {
          stop(
            "VariableOverrides: unknown names ",
            paste(unknown, collapse = ", "),
            "; NECN reads ",
            paste(.necnVariableOverrideKeys, collapse = ", "),
            call. = FALSE
          )
        }
        for (k in names(value)) {
          .checkValue(value[[k]], paste0("VariableOverrides$", k))
        }
        private$.VariableOverrides <- value
      }
    },

    #' @field SpeciesParameters Character. Relative file path.
    SpeciesParameters = function(value) {
      if (missing(value)) {
        return(private$.SpeciesParameters)
      } else {
        private$.SpeciesParameters <- .relPath(value, self$path)
      }
    },

    #' @field DroughtMortalityParameters Character. Relative file path.
    DroughtMortalityParameters = function(value) {
      if (missing(value)) {
        return(private$.DroughtMortalityParameters)
      } else {
        if (is.null(value)) {
          private$.DroughtMortalityParameters <- NULL
        } else {
          private$.DroughtMortalityParameters <- .relPath(value, self$path)
        }
      }
    },

    #' @field FireReductionParameters `data.frame`.
    FireReductionParameters = function(value) {
      if (missing(value)) {
        return(private$.FireReductionParameters)
      } else {
        private$.FireReductionParameters <- value
      }
    },

    #' @field HarvestReductionParameters `data.frame`.
    HarvestReductionParameters = function(value) {
      if (missing(value)) {
        return(private$.HarvestReductionParameters)
      } else {
        private$.HarvestReductionParameters <- value
      }
    }
  )
)

#' Prepare NECN Succession `FireReductionParameters` table
#'
#' Defaults adapted from the LANDIS-II NECN Succession v8 user guide; users
#' should tune to their study system.
#'
#' @param df (Optional) `data.frame` with columns `FireSeverity`,
#'   `CoarseDebrisReduction`, `FineLitterReduction`, `CohortWoodReduction`,
#'   `CohortLeafReduction`, and `SOMReduction`. When `NULL`, a sensible default
#'   table with 5 fire-severity classes is returned.
#'
#' @returns data.frame
#'
#' @family NECN Succession helpers
#'
#' @export
prepNECNFireReductionParameters <- function(df = NULL) {
  if (is.null(df)) {
    df <- data.table(
      FireSeverity = 1L:5L,
      CoarseDebrisReduction = c(0.00, 0.05, 0.20, 0.50, 0.80),
      FineLitterReduction = c(0.10, 0.25, 0.50, 0.75, 1.00),
      CohortWoodReduction = c(0.00, 0.05, 0.20, 0.50, 0.80),
      CohortLeafReduction = c(0.10, 0.25, 0.50, 0.75, 1.00),
      SOMReduction = c(0.00, 0.05, 0.10, 0.15, 0.20)
    )
  } else {
    df <- as.data.table(df)
  }

  df[, FireSeverity := as.integer(FireSeverity)]
  for (col in c(
    "CoarseDebrisReduction",
    "FineLitterReduction",
    "CohortWoodReduction",
    "CohortLeafReduction",
    "SOMReduction"
  )) {
    stopifnot(all(df[[col]] >= 0.0), all(df[[col]] <= 1.0))
  }

  return(as.data.frame(df))
}

#' Specify NECN Succession `FireReductionParameters` table
#'
#' @param df `data.frame` (see [prepNECNFireReductionParameters()]).
#'
#' @template return_insert
#'
#' @family NECN Succession helpers
#'
#' @keywords internal
insertNECNFireReductionParameters <- function(df) {
  .checkNECNFireReductions(df)

  cols <- c(
    "FireSeverity",
    "CoarseDebrisReduction",
    "FineLitterReduction",
    "CohortWoodReduction",
    "CohortLeafReduction",
    "SOMReduction"
  )

  c(
    glue::glue("FireReductionParameters"),
    glue::glue(">>  Severity  CoarseDebris  FineLitter    Cohort        Cohort        SOM"),
    glue::glue(">>  Fire      Reduction     Reduction     WoodReduction LeafReduction Reduction"),
    glue::glue(">>  --------------------------------------------------------------------------"),
    apply(df[, cols, drop = FALSE], 1, function(x) {
      glue::glue_collapse(x, sep = "    ")
    }),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify NECN Succession `HarvestReductionParameters` table
#'
#' @param df `data.frame` with columns `PrescriptionName`, `DeadWoodReduction`,
#'   `DeadLitterReduction`, `SOMReduction`, `CohortWoodRemoval`, `CohortLeafRemoval`.
#'   `SOMReduction` is required by the runtime NECN parser even though the v8
#'   user guide §2.35 documents only the other four numeric columns. `NULL`
#'   writes the keyword with no rows, which the parser requires.
#'
#' @template return_insert
#'
#' @family NECN Succession helpers
#'
#' @keywords internal
insertNECNHarvestReductionParameters <- function(df) {
  cols <- c(
    "PrescriptionName",
    "DeadWoodReduction",
    "DeadLitterReduction",
    "SOMReduction",
    "CohortWoodRemoval",
    "CohortLeafRemoval"
  )
  if (!is.null(df)) {
    .checkNECNHarvestReductions(df, cols)
  }

  c(
    glue::glue("HarvestReductionParameters"),
    glue::glue(">>  Name    DeadWood    DeadLitter    SOM         Cohort        Cohort"),
    glue::glue(">>          Reduction   Reduction     Reduction   WoodRemoval   LeafRemoval"),
    glue::glue(">>  --------------------------------------------------------------"),
    if (!is.null(df)) {
      apply(df[, cols, drop = FALSE], 1, function(x) {
        glue::glue_collapse(x, sep = "    ")
      })
    },
    glue::glue("") ## add blank line after each item group
  )
}

## The checks below follow Extension-NECN-Succession@2b3aa3e (src/utility/InputParameterParser.cs,
## FireEffects.cs and HarvestEffects.cs). Each stops with every problem in the table at once.

## FireReductionParameters (InputParameterParser.cs:586-622; FireEffects.cs:31-86): columns by name,
## a severity from 1 to 10 (the table holds 10, InputParameters.cs:1347), each once, and five
## reductions from 0 to 1.
.checkNECNFireReductions <- function(df) {
  cols <- c(
    "FireSeverity",
    "CoarseDebrisReduction",
    "FineLitterReduction",
    "CohortWoodReduction",
    "CohortLeafReduction",
    "SOMReduction"
  )
  stopifnot(is.data.frame(df), all(cols %in% colnames(df)))
  sev <- suppressWarnings(as.numeric(df$FireSeverity))
  red <- matrix(suppressWarnings(as.numeric(unlist(df[, cols[-1]]))), ncol = 5L)
  okSev <- !is.na(sev) & sev == round(sev) & sev >= 1 & sev <= 10

  probs <- .landisProblems()
  probs$add(!okSev, "severity must be a whole number from 1 to 10", as.character(df$FireSeverity))
  probs$add(okSev & duplicated(sev), "severity listed twice", sev)
  probs$add(
    is.na(red) | red < 0 | red > 1,
    "reductions must be numbers from 0 to 1",
    paste("severity", df$FireSeverity[row(red)]),
    as.character(red)
  )
  probs$stop_if_any("FireReductionParameters table")
}

## HarvestReductionParameters (InputParameterParser.cs:628-660; HarvestEffects.cs:41-104): a
## one-word prescription name, then five reductions and removals from 0 to 1.
.checkNECNHarvestReductions <- function(df, cols) {
  stopifnot(is.data.frame(df), all(cols %in% colnames(df)))
  nm <- as.character(df$PrescriptionName)
  v <- matrix(suppressWarnings(as.numeric(unlist(df[, cols[-1]]))), ncol = 5L)

  probs <- .landisProblems()
  probs$add(
    is.na(nm) | !grepl("^\\S+$", nm),
    "prescription names must be one word",
    paste0("'", nm, "'")
  )
  probs$add(
    is.na(v) | v < 0 | v > 1,
    "reductions and removals must be numbers from 0 to 1",
    nm[row(v)],
    as.character(v)
  )
  probs$stop_if_any("HarvestReductionParameters table")
}
