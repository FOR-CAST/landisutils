#' Social-Climate-Fire Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Social-Climate-Fire v4 User Guide
#'   <https://github.com/LANDIS-II-Foundation/Extension-Social-Climate-Fire/blob/master/docs/LANDIS-II%20Social-Climate-Fire%20v4%20User%20Guide.pdf>
#'
#' @seealso
#' Helpers that prepare inputs for this extension:
#' [prepGroundSlopeFile()],
#' [prepUphillAzimuthMap()].
#'
#' @family Social Climate Fire helpers
#'
#' @export
#'
#' @examples
#' ## see vignette for usage examples
#'
SocialClimateFire <- R6Class(
  "SocialClimateFire",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer. Not used (see extension user guide).
    #' @param TimeZeroPET (Optional) Real. Potential Evapotranspiration (PET) for time zero.
    #' @param TimeZeroCWD (Optional) Real. Climate Water Deficit (CWD) for time zero.
    #' @param Species_CSV_File Character. Relative file path.
    #' @param AccidentalIgnitionsMap Character. Relative file path.
    #' @param DynamicAccidentalIgnitionMaps (Optional) `data.frame`.
    #' @param LightningIgnitionsMap Character. Relative file path.
    #' @param DynamicLightningIgnitionMaps (Optional) `data.frame`.
    #' @param RxIgnitionsMap Character. Relative file path.
    #' @param DynamicRxIgnitionMaps (Optional) `data.frame`.
    #' @param AccidentalSuppressionMap Character. Relative file path.
    #' @param LightningSuppressionMap Character. Relative file path.
    #' @param RxSuppressionMap Character. Relative file path.
    #' @param DynamicAccidentalSuppressionMaps (Optional) `data.frame`.
    #' @param GroundSlopeMap Character. Relative file path.
    #' @param UphillSlopeAzimuthMap Character. Relative file path.
    #' @param ClayMap Character. Relative file path.
    #' @param LightningIgnitionsCoeffs Real. Parameters B0 and B1 from equation 1 (Scheller et al. 2019).
    #' @param AccidentalIgnitionsCoeffs Real. B0 and B1 from equation 1 (Scheller et al. 2019).
    #' @param IgnitionDistribution Character. One of `"Poisson"` or `"ZeroInflatedPoisson"`.
    #' @param LightningIgnitionsBinomialCoeffs Real. Parameters $b_z_0$ and $b_z_1$ from equation 2 (Scheller et al. 2019).
    #' @param AccidentalIgnitionsBinomialCoeffs Real. Parameters $b_z_0$ and $b_z_1$ from equation 2 (Scheller et al. 2019).
    #' @param MaximumFineFuels Real. Maximum amount of fine fuels ($g/m^2$).
    #' @param MaximumRxWindSpeed Real. Maximum wind speed ($m/s$) for prescribed fires.
    #' @param MaximumRxFireWeatherIndex (Optional) Real. Maximum Fire Weather Index (FWI) for prescribed fires.
    #' @param MinimumRxFireWeatherIndex (Optional) Real. Minimum Fire Weather Index (FWI) for prescribed fires.
    #' @param MaximumRxTemperature (Optional) Real. Maximum temperature for prescribed fires.
    #' @param MinimumRxRelativeHumidity (Optional) Real. Minimum relative humidity for prescribed fires.
    #' @param MaximumRxFireIntensity Integer. Maximum allowable fire intensity for prescribed fires.
    #' @param NumberRxAnnualFires Integer. Number of prescribed fires attempted per year.
    #' @param NumberRxDailyFires Integer. Number of prescribed fires attempted per day.
    #' @param FirstDayRxFires Integer. First Julian day in which a prescribed fire can begin.
    #' @param LastDayRxFires Integer. Last Julian day in which a prescribed fire can begin.
    #' @param TargetRxSize Real. Maximum size for prescribed fire ($ha$).
    #' @param RxZonesMap (Optional) Character. Relative file path.
    #' @param MaximumSpreadAreaCoeffs Real. Parameters B0, B1, B2 from equation 4 (Scheller et al. 2019).
    #' @param SpreadProbabilityCoeffs Real. Parameters B0, B1, B2 from equation 3 (Scheller et al. 2019).
    #' @param SiteMortalityCoeffs Real. Parameters B0, B1, B2, B3, B4, B5, B6 from equation 7 (Scheller et al. 2019).
    #' @param CohortMortalityCoeffs Real. Parameters B0, B1, B2 from equation 10 (Scheller et al. 2019).
    #' @param LadderFuelMaxAge Integer. Maximum age for ladder fuels.
    #' @param LadderFuelSpeciesList Character. Vector of species codes considered to be ladder fuels.
    #' @param SuppressionMaxWindSpeed Real. Maximum wind speed ($m/s$) for fire suppression.
    #' @param Suppression_CSV_File Character. Relative file path.
    #' @param DeadWoodTable `data.frame`.
    #'
    #' @references
    #' Scheller, R., Kretchun, A., Hawbaker, T.J. & Henne, P.D. (2019). A landscape model of
    #' variable social-ecological fire regimes. Ecological Modelling, 401, 85–93.
    #' \doi{10.1016/j.ecolmodel.2019.03.022}
    initialize = function(
      path,
      Timestep = 1,
      TimeZeroPET = NULL,
      TimeZeroCWD = NULL,
      Species_CSV_File = NULL,
      AccidentalIgnitionsMap = NULL,
      DynamicAccidentalIgnitionMaps = NULL,
      LightningIgnitionsMap = NULL,
      DynamicLightningIgnitionMaps = NULL,
      RxIgnitionsMap = NULL,
      DynamicRxIgnitionMaps = NULL,
      AccidentalSuppressionMap = NULL,
      LightningSuppressionMap = NULL,
      RxSuppressionMap = NULL,
      DynamicAccidentalSuppressionMaps = NULL,
      GroundSlopeMap = NULL,
      UphillSlopeAzimuthMap = NULL,
      ClayMap = NULL,
      LightningIgnitionsCoeffs = NULL,
      AccidentalIgnitionsCoeffs = NULL,
      IgnitionDistribution = NULL,
      LightningIgnitionsBinomialCoeffs = NULL,
      AccidentalIgnitionsBinomialCoeffs = NULL,
      MaximumFineFuels = NULL,
      MaximumRxWindSpeed = NULL,
      MaximumRxFireWeatherIndex = NULL,
      MinimumRxFireWeatherIndex = NULL,
      MaximumRxTemperature = NULL,
      MinimumRxRelativeHumidity = NULL,
      MaximumRxFireIntensity = NULL,
      NumberRxAnnualFires = NULL,
      NumberRxDailyFires = NULL,
      FirstDayRxFires = NULL,
      LastDayRxFires = NULL,
      TargetRxSize = NULL,
      RxZonesMap = NULL,
      MaximumSpreadAreaCoeffs = NULL,
      SpreadProbabilityCoeffs = NULL,
      SiteMortalityCoeffs = NULL,
      CohortMortalityCoeffs = NULL,
      LadderFuelMaxAge = NULL,
      LadderFuelSpeciesList = NULL,
      SuppressionMaxWindSpeed = NULL,
      Suppression_CSV_File = NULL,
      DeadWoodTable = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      private$.LandisData <- "Social Climate Fire"
      self$Timestep <- Timestep

      self$type <- "disturbance"
      self$path <- path
      self$files <- "social-climate-fire.txt" ## file won't exist yet

      ## additional fields for this extension
      self$TimeZeroPET <- TimeZeroPET %||% NA_real_
      self$TimeZeroCWD <- TimeZeroCWD %||% NA_real_
      self$Species_CSV_File <- Species_CSV_File
      self$AccidentalIgnitionsMap <- AccidentalIgnitionsMap
      self$DynamicAccidentalIgnitionMaps <- DynamicAccidentalIgnitionMaps
      self$LightningIgnitionsMap <- LightningIgnitionsMap
      self$DynamicLightningIgnitionMaps <- DynamicLightningIgnitionMaps
      self$RxIgnitionsMap <- RxIgnitionsMap
      self$DynamicRxIgnitionMaps <- DynamicRxIgnitionMaps
      self$AccidentalSuppressionMap <- AccidentalSuppressionMap
      self$LightningSuppressionMap <- LightningSuppressionMap
      self$RxSuppressionMap <- RxSuppressionMap
      self$DynamicAccidentalSuppressionMaps <- DynamicAccidentalSuppressionMaps
      self$GroundSlopeMap <- GroundSlopeMap
      self$UphillSlopeAzimuthMap <- UphillSlopeAzimuthMap
      self$ClayMap <- ClayMap
      self$LightningIgnitionsCoeffs <- LightningIgnitionsCoeffs
      self$AccidentalIgnitionsCoeffs <- AccidentalIgnitionsCoeffs
      self$IgnitionDistribution <- IgnitionDistribution
      self$LightningIgnitionsBinomialCoeffs <- LightningIgnitionsBinomialCoeffs
      self$AccidentalIgnitionsBinomialCoeffs <- AccidentalIgnitionsBinomialCoeffs
      self$MaximumFineFuels <- MaximumFineFuels
      self$MaximumRxWindSpeed <- MaximumRxWindSpeed
      self$MaximumRxFireWeatherIndex <- MaximumRxFireWeatherIndex
      self$MinimumRxFireWeatherIndex <- MinimumRxFireWeatherIndex
      self$MaximumRxTemperature <- MaximumRxTemperature
      self$MinimumRxRelativeHumidity <- MinimumRxRelativeHumidity
      self$MaximumRxFireIntensity <- MaximumRxFireIntensity
      self$NumberRxAnnualFires <- NumberRxAnnualFires
      self$NumberRxDailyFires <- NumberRxDailyFires
      self$FirstDayRxFires <- FirstDayRxFires
      self$LastDayRxFires <- LastDayRxFires
      self$TargetRxSize <- TargetRxSize
      self$RxZonesMap <- RxZonesMap
      self$MaximumSpreadAreaCoeffs <- MaximumSpreadAreaCoeffs
      self$SpreadProbabilityCoeffs <- SpreadProbabilityCoeffs
      self$SiteMortalityCoeffs <- SiteMortalityCoeffs
      self$CohortMortalityCoeffs <- CohortMortalityCoeffs
      self$LadderFuelMaxAge <- LadderFuelMaxAge
      self$LadderFuelSpeciesList <- LadderFuelSpeciesList
      self$SuppressionMaxWindSpeed <- SuppressionMaxWindSpeed
      self$Suppression_CSV_File <- Suppression_CSV_File
      self$DeadWoodTable <- DeadWoodTable
    },

    #' @description Write extension inputs to disk
    write = function() {
      stopifnot(
        self$Timestep == 1,
        !is.null(self$Species_CSV_File),
        !is.null(self$AccidentalIgnitionsMap),
        !is.null(self$LightningIgnitionsMap),
        !is.null(self$RxIgnitionsMap),
        !is.null(self$AccidentalSuppressionMap),
        !is.null(self$LightningSuppressionMap),
        !is.null(self$RxSuppressionMap),
        !is.null(self$GroundSlopeMap),
        !is.null(self$UphillSlopeAzimuthMap),
        !is.null(self$ClayMap),
        !is.null(self$LightningIgnitionsCoeffs),
        !is.null(self$AccidentalIgnitionsCoeffs),
        !is.null(self$IgnitionDistribution),
        !is.null(self$MaximumFineFuels),
        !is.null(self$MaximumRxWindSpeed),
        !is.null(self$MaximumRxFireIntensity),
        !is.null(self$NumberRxAnnualFires),
        !is.null(self$NumberRxDailyFires),
        !is.null(self$FirstDayRxFires),
        !is.null(self$LastDayRxFires),
        !is.null(self$TargetRxSize),
        !is.null(self$MaximumSpreadAreaCoeffs),
        !is.null(self$SpreadProbabilityCoeffs),
        !is.null(self$SiteMortalityCoeffs),
        !is.null(self$CohortMortalityCoeffs),
        !is.null(self$LadderFuelMaxAge),
        !is.null(self$LadderFuelSpeciesList),
        !is.null(self$SuppressionMaxWindSpeed),
        !is.null(self$Suppression_CSV_File),
        !is.null(self$DeadWoodTable)
      )

      ## the binomial lines are read only after `IgnitionDistribution ZeroInflatedPoisson`; after
      ## Poisson the parser expects MaximumFineFuels next (InputParameterParser.cs:289-315)
      zip <- identical(self$IgnitionDistribution, "ZeroInflatedPoisson")
      binom <- c(self$LightningIgnitionsBinomialCoeffs, self$AccidentalIgnitionsBinomialCoeffs)
      if (zip && !(length(binom) == 4L && all(is.finite(binom)))) {
        stop(
          "IgnitionDistribution ZeroInflatedPoisson needs LightningIgnitionsBinomialCoeffs and ",
          "AccidentalIgnitionsBinomialCoeffs, 2 finite numbers each",
          call. = FALSE
        )
      }
      if (!zip && any(!is.na(binom))) {
        warning(
          "IgnitionDistribution is Poisson, so the binomial coefficients are not written: Social ",
          "Climate Fire reads them only under ZeroInflatedPoisson",
          call. = FALSE
        )
      }
      ## prescribed fires start on days `RxFirstDayFire` to `RxLastDayFire - 1` of 0 to 363
      ## (PlugIn.cs:47, 312-321); a window with no such day gives none, with no message
      first <- self$FirstDayRxFires
      last <- self$LastDayRxFires
      if (self$NumberRxAnnualFires > 0 && max(first, 0) >= min(last, 364)) {
        warning(
          sprintf(
            paste0(
              "FirstDayRxFires (%s) and LastDayRxFires (%s) leave no day for prescribed fires: ",
              "Social Climate Fire starts them on days FirstDayRxFires to LastDayRxFires - 1, of ",
              "days 0 to 363"
            ),
            first,
            last
          ),
          call. = FALSE
        )
      }

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertValue("TimeZeroPET", self$TimeZeroPET),
          insertValue("TimeZeroCWD", self$TimeZeroCWD),
          insertFile("Species_CSV_File", self$Species_CSV_File),

          ## ignition maps
          insertFile("AccidentalIgnitionsMap", self$AccidentalIgnitionsMap),
          ## Static maps use `*IgnitionsMap` (plural Ignition); dynamic-table
          ## maps use `*IgnitionMaps` (singular Ignition, plural Maps). Both
          ## verified against ghcr.io/landis-ii-foundation/landis-ii-v8-release.
          insertDynamicTable("DynamicAccidentalIgnitionMaps", self$DynamicAccidentalIgnitionMaps),
          insertFile("LightningIgnitionsMap", self$LightningIgnitionsMap),
          insertDynamicTable("DynamicLightningIgnitionMaps", self$DynamicLightningIgnitionMaps),
          insertFile("RxIgnitionsMap", self$RxIgnitionsMap),
          insertDynamicTable("DynamicRxIgnitionMaps", self$DynamicRxIgnitionMaps),

          ## suppression maps
          insertFile("AccidentalSuppressionMap", self$AccidentalSuppressionMap),
          insertFile("LightningSuppressionMap", self$LightningSuppressionMap),
          insertFile("RxSuppressionMap", self$RxSuppressionMap),
          ## read after RxSuppressionMap and up to GroundSlopeMap
          ## (InputParameterParser.cs, Extension-Social-Climate-Fire@b7c2c45)
          insertDynamicTable(
            "DynamicAccidentalSuppressionMaps",
            self$DynamicAccidentalSuppressionMaps
          ),

          ## topography and soil maps
          insertFile("GroundSlopeMap", self$GroundSlopeMap),
          insertFile("UphillSlopeAzimuthMap", self$UphillSlopeAzimuthMap),
          insertFile("ClayMap", self$ClayMap),

          ## ignition model coeffs
          insertValue("LightningIgnitionsB0", self$LightningIgnitionsCoeffs[1], blank_line = FALSE),
          insertValue("LightningIgnitionsB1", self$LightningIgnitionsCoeffs[2], blank_line = FALSE),
          insertValue(
            "AccidentalIgnitionsB0",
            self$AccidentalIgnitionsCoeffs[1],
            blank_line = FALSE
          ),
          insertValue(
            "AccidentalIgnitionsB1",
            self$AccidentalIgnitionsCoeffs[2],
            blank_line = TRUE
          ),

          insertValue("IgnitionDistribution", self$IgnitionDistribution, blank_line = TRUE),

          if (zip) {
            c(
              insertValue(
                "LightningIgnitionsBinomialB0",
                self$LightningIgnitionsBinomialCoeffs[1],
                blank_line = FALSE
              ),
              insertValue(
                "LightningIgnitionsBinomialB1",
                self$LightningIgnitionsBinomialCoeffs[2],
                blank_line = FALSE
              ),
              insertValue(
                "AccidentalIgnitionsBinomialB0",
                self$AccidentalIgnitionsBinomialCoeffs[1],
                blank_line = FALSE
              ),
              insertValue(
                "AccidentalIgnitionsBinomialB1",
                self$AccidentalIgnitionsBinomialCoeffs[2],
                blank_line = FALSE
              )
            )
          },

          insertValue("MaximumFineFuels", self$MaximumFineFuels),

          ## prescribed fires
          insertValue("MaximumRxWindSpeed", self$MaximumRxWindSpeed, blank_line = FALSE),
          insertValue(
            "MaximumRxFireWeatherIndex",
            self$MaximumRxFireWeatherIndex,
            blank_line = FALSE
          ),
          insertValue(
            "MinimumRxFireWeatherIndex",
            self$MinimumRxFireWeatherIndex,
            blank_line = FALSE
          ),
          insertValue("MaximumRxTemperature", self$MaximumRxTemperature, blank_line = FALSE),
          insertValue(
            "MinimumRxRelativeHumidity",
            self$MinimumRxRelativeHumidity,
            blank_line = FALSE
          ),
          insertValue("MaximumRxFireIntensity", self$MaximumRxFireIntensity, blank_line = FALSE),
          insertValue("NumberRxAnnualFires", self$NumberRxAnnualFires, blank_line = FALSE),
          insertValue("NumberRxDailyFires", self$NumberRxDailyFires, blank_line = FALSE),
          insertValue("FirstDayRxFires", self$FirstDayRxFires, blank_line = FALSE),
          insertValue("LastDayRxFires", self$LastDayRxFires, blank_line = FALSE),
          insertValue("TargetRxSize", self$TargetRxSize, blank_line = FALSE),
          insertFile("RxZonesMap", self$RxZonesMap),

          ## spread area coeffs
          insertValue("MaximumSpreadAreaB0", self$MaximumSpreadAreaCoeffs[1], blank_line = FALSE),
          insertValue("MaximumSpreadAreaB1", self$MaximumSpreadAreaCoeffs[2], blank_line = FALSE),
          insertValue("MaximumSpreadAreaB2", self$MaximumSpreadAreaCoeffs[3], blank_line = TRUE),

          ## spread probability coeffs
          insertValue("SpreadProbabilityB0", self$SpreadProbabilityCoeffs[1], blank_line = FALSE),
          insertValue("SpreadProbabilityB1", self$SpreadProbabilityCoeffs[2], blank_line = FALSE),
          insertValue("SpreadProbabilityB2", self$SpreadProbabilityCoeffs[3], blank_line = FALSE),
          insertValue("SpreadProbabilityB3", self$SpreadProbabilityCoeffs[4], blank_line = TRUE),

          ## site mortality coeffs
          insertValue("SiteMortalityB0", self$SiteMortalityCoeffs[1], blank_line = FALSE),
          insertValue("SiteMortalityB1", self$SiteMortalityCoeffs[2], blank_line = FALSE),
          insertValue("SiteMortalityB2", self$SiteMortalityCoeffs[3], blank_line = FALSE),
          insertValue("SiteMortalityB3", self$SiteMortalityCoeffs[4], blank_line = FALSE),
          insertValue("SiteMortalityB4", self$SiteMortalityCoeffs[5], blank_line = FALSE),
          insertValue("SiteMortalityB5", self$SiteMortalityCoeffs[6], blank_line = FALSE),
          insertValue("SiteMortalityB6", self$SiteMortalityCoeffs[7], blank_line = TRUE),

          ## cohort mortality coeffs
          insertValue("CohortMortalityB0", self$CohortMortalityCoeffs[1], blank_line = FALSE),
          insertValue("CohortMortalityB1", self$CohortMortalityCoeffs[2], blank_line = FALSE),
          insertValue("CohortMortalityB2", self$CohortMortalityCoeffs[3], blank_line = TRUE),

          ## ladder fuels
          insertValue("LadderFuelMaxAge", self$LadderFuelMaxAge),
          insertLadderFuelSpeciesList(self$LadderFuelSpeciesList),

          ## suppression
          insertValue("SuppressionMaxWindSpeed", self$SuppressionMaxWindSpeed),
          insertFile("Suppression_CSV_File", self$Suppression_CSV_File),
          insertDeadWoodTable(self$DeadWoodTable)
        ),
        file.path(self$path, self$files[1])
      )

      ## declare files
      self$add_file(self$Species_CSV_File)
      self$add_file(self$AccidentalIgnitionsMap)
      self$add_file(self$LightningIgnitionsMap)
      self$add_file(self$RxIgnitionsMap)
      self$add_file(self$AccidentalSuppressionMap)
      self$add_file(self$LightningSuppressionMap)
      self$add_file(self$RxSuppressionMap)
      self$add_file(self$GroundSlopeMap)
      self$add_file(self$UphillSlopeAzimuthMap)
      self$add_file(self$ClayMap)
      if (!is.null(self$RxZonesMap) && !is.na(self$RxZonesMap)) {
        self$add_file(self$RxZonesMap)
      }
      ## the extension reads each dynamic map in the year its table gives, so they are staged too
      self$add_file(self$DynamicAccidentalIgnitionMaps$FileName)
      self$add_file(self$DynamicLightningIgnitionMaps$FileName)
      self$add_file(self$DynamicRxIgnitionMaps$FileName)
      self$add_file(self$DynamicAccidentalSuppressionMaps$FileName)
      self$add_file(self$Suppression_CSV_File)

      return(invisible(self))
    }
  ),

  private = list(
    .TimeZeroPET = NULL,
    .TimeZeroCWD = NULL,
    .Species_CSV_File = NULL,
    .AccidentalIgnitionsMap = NULL,
    .DynamicAccidentalIgnitionMaps = NULL,
    .LightningIgnitionsMap = NULL,
    .DynamicLightningIgnitionMaps = NULL,
    .RxIgnitionsMap = NULL,
    .DynamicRxIgnitionMaps = NULL,
    .AccidentalSuppressionMap = NULL,
    .LightningSuppressionMap = NULL,
    .RxSuppressionMap = NULL,
    .DynamicAccidentalSuppressionMaps = NULL,
    .GroundSlopeMap = NULL,
    .UphillSlopeAzimuthMap = NULL,
    .ClayMap = NULL,
    .LightningIgnitionsCoeffs = NULL,
    .AccidentalIgnitionsCoeffs = NULL,
    .IgnitionDistribution = NULL,
    .LightningIgnitionsBinomialCoeffs = NULL,
    .AccidentalIgnitionsBinomialCoeffs = NULL,
    .MaximumFineFuels = NULL,
    .MaximumRxWindSpeed = NULL,
    .MaximumRxFireWeatherIndex = NULL,
    .MinimumRxFireWeatherIndex = NULL,
    .MaximumRxTemperature = NULL,
    .MinimumRxRelativeHumidity = NULL,
    .MaximumRxFireIntensity = NULL,
    .NumberRxAnnualFires = NULL,
    .NumberRxDailyFires = NULL,
    .FirstDayRxFires = NULL,
    .LastDayRxFires = NULL,
    .TargetRxSize = NULL,
    .RxZonesMap = NULL,
    .MaximumSpreadAreaCoeffs = NULL,
    .SpreadProbabilityCoeffs = NULL,
    .SiteMortalityCoeffs = NULL,
    .CohortMortalityCoeffs = NULL,
    .LadderFuelMaxAge = NULL,
    .LadderFuelSpeciesList = NULL,
    .SuppressionMaxWindSpeed = NULL,
    .Suppression_CSV_File = NULL,
    .DeadWoodTable = NULL
  ),

  active = list(
    #' @field TimeZeroPET (Optional) Real. Potential Evapotranspiration (PET) for time zero.
    TimeZeroPET = function(value) {
      if (missing(value)) {
        return(private$.TimeZeroPET)
      } else {
        if (!identical(is.na(value), TRUE)) {
          .checkValue(value, "TimeZeroPET")
        }
        private$.TimeZeroPET <- value
      }
    },

    #' @field TimeZeroCWD (Optional) Real. Climate Water Deficit (CWD) for time zero.
    TimeZeroCWD = function(value) {
      if (missing(value)) {
        return(private$.TimeZeroCWD)
      } else {
        if (!identical(is.na(value), TRUE)) {
          .checkValue(value, "TimeZeroCWD")
        }
        private$.TimeZeroCWD <- value
      }
    },

    #' @field Species_CSV_File Character. Relative file path.
    Species_CSV_File = function(value) {
      if (missing(value)) {
        return(private$.Species_CSV_File)
      } else {
        private$.Species_CSV_File <- .relPath(value, self$path)
      }
    },

    #' @field AccidentalIgnitionsMap Character. Relative file path.
    AccidentalIgnitionsMap = function(value) {
      if (missing(value)) {
        return(private$.AccidentalIgnitionsMap)
      } else {
        private$.AccidentalIgnitionsMap <- .relPath(value, self$path)
      }
    },

    #' @field DynamicAccidentalIgnitionMaps (Optional) `data.frame` with columns `Year` and `FileName`.
    #'   `FileName` is stored relative to `path`; `write()` adds each file to `files`.
    DynamicAccidentalIgnitionMaps = function(value) {
      if (missing(value)) {
        return(private$.DynamicAccidentalIgnitionMaps)
      } else {
        private$.DynamicAccidentalIgnitionMaps <- .scfDynamicMaps(
          value,
          self$path,
          "DynamicAccidentalIgnitionMaps"
        )
      }
    },

    #' @field LightningIgnitionsMap Character. Relative file path.
    LightningIgnitionsMap = function(value) {
      if (missing(value)) {
        return(private$.LightningIgnitionsMap)
      } else {
        private$.LightningIgnitionsMap <- .relPath(value, self$path)
      }
    },

    #' @field DynamicLightningIgnitionMaps (Optional) `data.frame` with columns `Year` and `FileName`.
    #'   `FileName` is stored relative to `path`; `write()` adds each file to `files`.
    DynamicLightningIgnitionMaps = function(value) {
      if (missing(value)) {
        return(private$.DynamicLightningIgnitionMaps)
      } else {
        private$.DynamicLightningIgnitionMaps <- .scfDynamicMaps(
          value,
          self$path,
          "DynamicLightningIgnitionMaps"
        )
      }
    },

    #' @field RxIgnitionsMap Character. Relative file path.
    RxIgnitionsMap = function(value) {
      if (missing(value)) {
        return(private$.RxIgnitionsMap)
      } else {
        private$.RxIgnitionsMap <- .relPath(value, self$path)
      }
    },

    #' @field DynamicRxIgnitionMaps (Optional) `data.frame` with columns `Year` and `FileName`.
    #'   `FileName` is stored relative to `path`; `write()` adds each file to `files`.
    DynamicRxIgnitionMaps = function(value) {
      if (missing(value)) {
        return(private$.DynamicRxIgnitionMaps)
      } else {
        private$.DynamicRxIgnitionMaps <- .scfDynamicMaps(value, self$path, "DynamicRxIgnitionMaps")
      }
    },

    #' @field AccidentalSuppressionMap Character. Relative file path.
    AccidentalSuppressionMap = function(value) {
      if (missing(value)) {
        return(private$.AccidentalSuppressionMap)
      } else {
        private$.AccidentalSuppressionMap <- .relPath(value, self$path)
      }
    },

    #' @field LightningSuppressionMap Character. Relative file path.
    LightningSuppressionMap = function(value) {
      if (missing(value)) {
        return(private$.LightningSuppressionMap)
      } else {
        private$.LightningSuppressionMap <- .relPath(value, self$path)
      }
    },

    #' @field RxSuppressionMap Character. Relative file path.
    RxSuppressionMap = function(value) {
      if (missing(value)) {
        return(private$.RxSuppressionMap)
      } else {
        private$.RxSuppressionMap <- .relPath(value, self$path)
      }
    },

    #' @field DynamicAccidentalSuppressionMaps (Optional) `data.frame` with columns `Year` and `FileName`.
    #'   `FileName` is stored relative to `path`; `write()` adds each file to `files`.
    DynamicAccidentalSuppressionMaps = function(value) {
      if (missing(value)) {
        return(private$.DynamicAccidentalSuppressionMaps)
      } else {
        private$.DynamicAccidentalSuppressionMaps <- .scfDynamicMaps(
          value,
          self$path,
          "DynamicAccidentalSuppressionMaps"
        )
      }
    },

    #' @field GroundSlopeMap Character. Relative file path.
    GroundSlopeMap = function(value) {
      if (missing(value)) {
        return(private$.GroundSlopeMap)
      } else {
        private$.GroundSlopeMap <- .relPath(value, self$path)
      }
    },

    #' @field UphillSlopeAzimuthMap Character. Relative file path.
    UphillSlopeAzimuthMap = function(value) {
      if (missing(value)) {
        return(private$.UphillSlopeAzimuthMap)
      } else {
        private$.UphillSlopeAzimuthMap <- .relPath(value, self$path)
      }
    },

    #' @field ClayMap Character. Relative file path.
    ClayMap = function(value) {
      if (missing(value)) {
        return(private$.ClayMap)
      } else {
        private$.ClayMap <- .relPath(value, self$path)
      }
    },

    #' @field LightningIgnitionsCoeffs Real. Parameters B0 and B1 from equation 1 (Scheller et al. 2019).
    LightningIgnitionsCoeffs = function(value) {
      if (missing(value)) {
        return(private$.LightningIgnitionsCoeffs)
      } else {
        .checkCoeffs(value, "LightningIgnitionsCoeffs", 2L)

        private$.LightningIgnitionsCoeffs <- value
      }
    },

    #' @field AccidentalIgnitionsCoeffs Real. B0 and B1 from equation 1 (Scheller et al. 2019).
    AccidentalIgnitionsCoeffs = function(value) {
      if (missing(value)) {
        return(private$.AccidentalIgnitionsCoeffs)
      } else {
        .checkCoeffs(value, "AccidentalIgnitionsCoeffs", 2L)

        private$.AccidentalIgnitionsCoeffs <- value
      }
    },

    #' @field IgnitionDistribution Character. One of `"Poisson"` or `"ZeroInflatedPoisson"`.
    IgnitionDistribution = function(value) {
      if (missing(value)) {
        return(private$.IgnitionDistribution)
      } else {
        allowed <- c("Poisson", "ZeroInflatedPoisson")
        value <- value %||% allowed[1]

        stopifnot(value %in% allowed)

        private$.IgnitionDistribution <- value
      }
    },

    #' @field LightningIgnitionsBinomialCoeffs Real. Parameters $b_z_0$ and $b_z_1$ from equation 2 (Scheller et al. 2019).
    LightningIgnitionsBinomialCoeffs = function(value) {
      if (missing(value)) {
        return(private$.LightningIgnitionsBinomialCoeffs)
      } else {
        .checkCoeffs(value, "LightningIgnitionsBinomialCoeffs", 2L, na_ok = TRUE)

        private$.LightningIgnitionsBinomialCoeffs <- value
      }
    },

    #' @field AccidentalIgnitionsBinomialCoeffs Real. Parameters $b_z_0$ and $b_z_1$ from equation 2 (Scheller et al. 2019).
    AccidentalIgnitionsBinomialCoeffs = function(value) {
      if (missing(value)) {
        return(private$.AccidentalIgnitionsBinomialCoeffs)
      } else {
        .checkCoeffs(value, "AccidentalIgnitionsBinomialCoeffs", 2L, na_ok = TRUE)

        private$.AccidentalIgnitionsBinomialCoeffs <- value
      }
    },

    #' @field MaximumFineFuels Real. Maximum amount of fine fuels ($g/m^2$).
    MaximumFineFuels = function(value) {
      if (missing(value)) {
        return(private$.MaximumFineFuels)
      } else {
        ## fine fuels are divided by it (FireEvent.cs:271-274), and 0 gives Inf or NaN
        ok <- is.null(value) || (is.numeric(value) && length(value) == 1L && is.finite(value))
        if (!ok || (!is.null(value) && value <= 0)) {
          stop(
            "MaximumFineFuels must be a number above 0 (fine fuels are divided by it); got ",
            paste(format(value), collapse = ", "),
            call. = FALSE
          )
        }
        private$.MaximumFineFuels <- value
      }
    },

    #' @field MaximumRxWindSpeed Real. Maximum wind speed ($m/s$) for prescribed fires.
    MaximumRxWindSpeed = function(value) {
      if (missing(value)) {
        return(private$.MaximumRxWindSpeed)
      } else {
        .checkValue(value, "MaximumRxWindSpeed")
        private$.MaximumRxWindSpeed <- value
      }
    },

    #' @field MaximumRxFireWeatherIndex (Optional) Real. Maximum Fire Weather Index (FWI) for prescribed fires.
    MaximumRxFireWeatherIndex = function(value) {
      if (missing(value)) {
        return(private$.MaximumRxFireWeatherIndex)
      } else {
        value <- value %||% NA_real_
        if (!identical(is.na(value), TRUE)) {
          .checkValue(value, "MaximumRxFireWeatherIndex")
        }
        private$.MaximumRxFireWeatherIndex <- value
      }
    },

    #' @field MinimumRxFireWeatherIndex (Optional) Real. Minimum Fire Weather Index (FWI) for prescribed fires.
    MinimumRxFireWeatherIndex = function(value) {
      if (missing(value)) {
        return(private$.MinimumRxFireWeatherIndex)
      } else {
        value <- value %||% NA_real_
        if (!identical(is.na(value), TRUE)) {
          .checkValue(value, "MinimumRxFireWeatherIndex")
        }
        private$.MinimumRxFireWeatherIndex <- value
      }
    },

    #' @field MaximumRxTemperature (Optional) Real. Maximum temperature for prescribed fires.
    MaximumRxTemperature = function(value) {
      if (missing(value)) {
        return(private$.MaximumRxTemperature)
      } else {
        value <- value %||% NA_real_
        if (!identical(is.na(value), TRUE)) {
          .checkValue(value, "MaximumRxTemperature")
        }
        private$.MaximumRxTemperature <- value
      }
    },

    #' @field MinimumRxRelativeHumidity (Optional) Real. Minimum relative humidity for prescribed fires.
    MinimumRxRelativeHumidity = function(value) {
      if (missing(value)) {
        return(private$.MinimumRxRelativeHumidity)
      } else {
        value <- value %||% NA_real_
        if (!identical(is.na(value), TRUE)) {
          .checkValue(value, "MinimumRxRelativeHumidity")
        }
        private$.MinimumRxRelativeHumidity <- value
      }
    },

    #' @field MaximumRxFireIntensity Integer. Maximum allowable fire intensity for prescribed fires.
    MaximumRxFireIntensity = function(value) {
      if (missing(value)) {
        return(private$.MaximumRxFireIntensity)
      } else {
        ## a prescribed fire's intensity, 1 to 10, is capped at `(byte) RxMaxFireIntensity`
        ## (FireEvent.cs:350-353): the run goes on with any value, so one outside 1 to 10 warns
        .checkValue(value, "MaximumRxFireIntensity", whole = TRUE)
        if (!is.null(value) && (value < 1 || value > 10)) {
          warning(
            sprintf(
              paste0(
                "MaximumRxFireIntensity of %s is outside 1 to 10, the range of fire intensity: ",
                "Social Climate Fire caps prescribed fires at %s (it keeps the value in a byte)"
              ),
              format(value),
              format(value %% 256)
            ),
            call. = FALSE
          )
        }
        private$.MaximumRxFireIntensity <- value
      }
    },

    #' @field NumberRxAnnualFires Integer. Number of prescribed fires attempted per year.
    NumberRxAnnualFires = function(value) {
      if (missing(value)) {
        return(private$.NumberRxAnnualFires)
      } else {
        .checkValue(value, "NumberRxAnnualFires", whole = TRUE)
        private$.NumberRxAnnualFires <- value
      }
    },

    #' @field NumberRxDailyFires Integer. Number of prescribed fires attempted per day.
    NumberRxDailyFires = function(value) {
      if (missing(value)) {
        return(private$.NumberRxDailyFires)
      } else {
        .checkValue(value, "NumberRxDailyFires", whole = TRUE)
        private$.NumberRxDailyFires <- value
      }
    },

    #' @field FirstDayRxFires Integer. First Julian day in which a prescribed fire can begin.
    FirstDayRxFires = function(value) {
      if (missing(value)) {
        return(private$.FirstDayRxFires)
      } else {
        .checkValue(value, "FirstDayRxFires", whole = TRUE)
        private$.FirstDayRxFires <- value
      }
    },

    #' @field LastDayRxFires Integer. Last Julian day in which a prescribed fire can begin.
    LastDayRxFires = function(value) {
      if (missing(value)) {
        return(private$.LastDayRxFires)
      } else {
        .checkValue(value, "LastDayRxFires", whole = TRUE)
        private$.LastDayRxFires <- value
      }
    },

    #' @field TargetRxSize Integer. Maximum size for prescribed fire ($ha$).
    TargetRxSize = function(value) {
      if (missing(value)) {
        return(private$.TargetRxSize)
      } else {
        .checkValue(value, "TargetRxSize", whole = TRUE)
        private$.TargetRxSize <- value
      }
    },

    #' @field RxZonesMap (Optional) Character. Relative file path.
    RxZonesMap = function(value) {
      if (missing(value)) {
        return(private$.RxZonesMap)
      } else {
        if (is.null(value) || is.na(value)) {
          private$.RxZonesMap <- fs::path(NA_character_)
        } else {
          private$.RxZonesMap <- .relPath(value, self$path)
        }
      }
    },

    #' @field MaximumSpreadAreaCoeffs Real. Parameters B0, B1, B2 from equation 4 (Scheller et al. 2019).
    MaximumSpreadAreaCoeffs = function(value) {
      if (missing(value)) {
        return(private$.MaximumSpreadAreaCoeffs)
      } else {
        .checkCoeffs(value, "MaximumSpreadAreaCoeffs", 3L)

        private$.MaximumSpreadAreaCoeffs <- value
      }
    },

    #' @field SpreadProbabilityCoeffs Real. Parameters B0, B1, B2 from equation 3 (Scheller et al. 2019).
    SpreadProbabilityCoeffs = function(value) {
      if (missing(value)) {
        return(private$.SpreadProbabilityCoeffs)
      } else {
        .checkCoeffs(value, "SpreadProbabilityCoeffs", 4L)

        private$.SpreadProbabilityCoeffs <- value
      }
    },

    #' @field SiteMortalityCoeffs Real. Parameters B0, B1, B2, B3, B4, B5, B6 from equation 7 (Scheller et al. 2019).
    SiteMortalityCoeffs = function(value) {
      if (missing(value)) {
        return(private$.SiteMortalityCoeffs)
      } else {
        .checkCoeffs(value, "SiteMortalityCoeffs", 7L)

        private$.SiteMortalityCoeffs <- value
      }
    },

    #' @field CohortMortalityCoeffs Real. Parameters B0, B1, B2 from equation 10 (Scheller et al. 2019).
    CohortMortalityCoeffs = function(value) {
      if (missing(value)) {
        return(private$.CohortMortalityCoeffs)
      } else {
        .checkCoeffs(value, "CohortMortalityCoeffs", 3L)

        private$.CohortMortalityCoeffs <- value
      }
    },

    #' @field LadderFuelMaxAge Integer. Maximum age for ladder fuels.
    LadderFuelMaxAge = function(value) {
      if (missing(value)) {
        return(private$.LadderFuelMaxAge)
      } else {
        .checkValue(value, "LadderFuelMaxAge", whole = TRUE)
        private$.LadderFuelMaxAge <- value
      }
    },

    #' @field LadderFuelSpeciesList Character. Vector of species codes considered to be ladder fuels.
    LadderFuelSpeciesList = function(value) {
      if (missing(value)) {
        return(private$.LadderFuelSpeciesList)
      } else {
        private$.LadderFuelSpeciesList <- .checkLadderFuelSpecies(value)
      }
    },

    #' @field SuppressionMaxWindSpeed Integer. Maximum wind speed ($m/s$) for fire suppression.
    SuppressionMaxWindSpeed = function(value) {
      if (missing(value)) {
        return(private$.SuppressionMaxWindSpeed)
      } else {
        .checkValue(value, "SuppressionMaxWindSpeed", whole = TRUE)
        private$.SuppressionMaxWindSpeed <- value
      }
    },

    #' @field Suppression_CSV_File Character. Relative file path.
    Suppression_CSV_File = function(value) {
      if (missing(value)) {
        return(private$.Suppression_CSV_File)
      } else {
        private$.Suppression_CSV_File <- .relPath(value, self$path)
      }
    },

    #' @field DeadWoodTable `data.frame` with columns `Species` and `Age`.
    DeadWoodTable = function(value) {
      if (missing(value)) {
        return(private$.DeadWoodTable)
      } else {
        if (is.data.frame(value)) {
          value <- .checkDeadWoodTable(value)
        } else if (is.null(value) || is.na(value)) {
          value <- data.frame(Species = character(0), Age = integer(0))
        } else {
          stopifnot(inherits(value, "data.frame"))
        }

        private$.DeadWoodTable <- value
      }
    }
  )
)

#' Prepare `Suppression_CSV_File` for Social-Climate-Fire extension
#'
#' @param df data.frame corresponding to `Suppression_CSV_File` table, with the columns
#'   `IgnitionType` (`Accidental`, `Lightning`, `Rx` or `Prescribed`), `MapCode` (0 to 3),
#'   `FWI_Break_1`, `FWI_Break_2`, `Suppress_Category_0`, `Suppress_Category_1` and
#'   `Suppress_Category_2` (percent, 0 to 100), in any order and any case. Each ignition type and
#'   map code pair is listed once.
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @family Social Climate Fire helpers
#'
#' @export
prepSuppression_CSV_File <- function(df, path, filename = "suppression.csv") {
  .checkSuppressionTable(df)
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable

  ## the FWI breaks are doubles, so each is written with a decimal point (see .as_landis_double());
  ## only the other text columns are quoted
  brk <- match(c("fwi_break_1", "fwi_break_2"), tolower(names(df)))
  quote <- which(vapply(df, function(x) is.character(x) || is.factor(x), logical(1)))
  df[brk] <- lapply(df[brk], function(x) .as_landis_double(as.numeric(as.character(x))))
  file <- file.path(path, filename)
  write.csv(df, file, row.names = FALSE, quote = setdiff(quote, brk))

  return(file)
}

#' Specify `LadderFuelSpeciesList` for Social-Climate-Fire extension
#'
#' @param x Character. Species names.
#'
#' @template return_insert
#'
#' @family Social Climate Fire helpers
#'
#' @keywords internal
insertLadderFuelSpeciesList <- function(x) {
  c(
    glue::glue("LadderFuelSpeciesList"),
    glue::glue_collapse(x, sep = "  "),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify `DeadWoodTable` for Social-Climate-Fire extension
#'
#' @param df `data.frame` with columns `Species` and `Age`.
#'
#' @template return_insert
#'
#' @family Social Climate Fire helpers
#'
#' @keywords internal
insertDeadWoodTable <- function(df = NULL) {
  if (!is.data.frame(df)) {
    if (is.null(df) || is.na(df)) {
      df <- data.frame(Species = character(0), Age = integer(0))
    }
  }

  c(
    glue::glue("DeadWoodTable"),
    .landisTableLines(df, ints = names(df)[2L], subject = "DeadWoodTable"),
    glue::glue("") ## add blank line after each item group
  )
}

## `n` coefficients, each read as a double by ReadVar (InputParameterParser.cs:273-287, 375-441):
## finite numbers, or with `na_ok`, all NA (the binomial pair, which Poisson does not read). NULL is
## an unset field, which write() refuses where it is required.
.checkCoeffs <- function(value, name, n, na_ok = FALSE) {
  if (is.null(value) || (na_ok && length(value) == n && all(is.na(value)))) {
    return(invisible(value))
  }
  if (!is.numeric(value) || length(value) != n || !all(is.finite(value))) {
    stop(
      name,
      " must be ",
      n,
      " finite numbers; got ",
      paste(format(value, trim = TRUE), collapse = ", "),
      call. = FALSE
    )
  }
  invisible(value)
}

## A Social Climate Fire map table, which the parser reads as Dynamic Fire reads its own
## (InputParameterParser.cs:84, 127, 170, 221): each Year above the one before it, from 0. NULL or
## NA is an empty table.
.scfDynamicMaps <- function(value, path, field) {
  if (is.null(value) || (!is.data.frame(value) && length(value) == 1L && is.na(value))) {
    value <- data.frame(Year = integer(0), FileName = character(0))
  }
  .dynamicFileTable(value, path, field)
}

## LadderFuelSpeciesList as the parser reads it (InputParameterParser.cs:447-472): names split on
## white space, each once. Returns the split names; NULL is an unset field.
.checkLadderFuelSpecies <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  x <- as.character(x)
  probs <- .landisProblems()
  probs$add(is.na(x), "species must not be NA", paste("item", seq_along(x)))
  probs$stop_if_any("LadderFuelSpeciesList")
  sp <- unlist(strsplit(trimws(x), "[[:space:]]+"))
  probs$add(
    duplicated(sp),
    "species listed more than once (Social Climate Fire stops with \"appears more than once\")",
    sp
  )
  probs$stop_if_any("LadderFuelSpeciesList")
  sp
}

## DeadWoodTable rows as the parser reads them, by position (InputParameterParser.cs:516-540): a
## one-word species, then a whole minimum age. Every row is kept, and a killed cohort counts as dead
## wood once for each row it matches (FireEvent.cs:426-433), so a repeated species warns; so does an
## age below 0, which counts every cohort, as 0 does. Each age must also be below the species'
## longevity (DeadWood.cs:61-72), which needs the species file: validate_landis_scenario() checks it.
.checkDeadWoodTable <- function(df) {
  if (!is.data.frame(df) || ncol(df) != 2L) {
    stop("DeadWoodTable must have 2 columns: species and minimum age", call. = FALSE)
  }
  sp <- as.character(df[[1L]])
  raw <- as.character(df[[2L]])
  age <- suppressWarnings(as.numeric(raw))
  probs <- .landisProblems()
  probs$add(
    is.na(sp) | !grepl("^[^[:space:]]+$", sp),
    "species must be one word",
    paste0("'", sp, "'")
  )
  probs$add(!is.finite(age) | age != round(age), "Age must be a whole number", sp, raw)
  probs$stop_if_any("DeadWoodTable")
  warn <- .landisProblems()
  warn$add(
    duplicated(sp),
    paste(
      "DeadWoodTable lists a species more than once, so Social Climate Fire counts each killed",
      "cohort as dead wood once per row it matches"
    ),
    sp
  )
  warn$add(
    age < 0,
    "DeadWoodTable ages below 0 count every cohort of the species, as 0 does",
    sp,
    raw
  )
  for (m in warn$messages()) {
    warning(m, call. = FALSE)
  }
  df
}

## The suppression CSV as Social Climate Fire reads it (InputParameterParser.cs:480-501): by column
## name, ignoring case, so other columns are ignored. MapCode is a whole number from 0 to 3, the FWI
## breaks 0 or more, and the categories whole numbers from 0 to 100 (SuppressionTable.cs:55-131);
## the rest is .suppressionRowChecks().
.checkSuppressionTable <- function(df) {
  cols <- c(
    "IgnitionType",
    "MapCode",
    "FWI_Break_1",
    "FWI_Break_2",
    paste0("Suppress_Category_", 0:2)
  )
  if (!is.data.frame(df)) {
    stop("Suppression table must be a data.frame", call. = FALSE)
  }
  given <- tolower(names(df))
  n <- vapply(tolower(cols), function(x) sum(given == x), 1L)
  if (any(n != 1L)) {
    stop(
      "Suppression table must have each of the columns ",
      paste(cols, collapse = ", "),
      " once, in any case (Social Climate Fire reads them by name)",
      if (any(n == 0L)) paste0("; missing: ", paste(cols[n == 0L], collapse = ", ")),
      if (any(n > 1L)) paste0("; given more than once: ", paste(cols[n > 1L], collapse = ", ")),
      call. = FALSE
    )
  }
  col <- function(x) as.character(df[[match(tolower(x), given)]])
  id <- paste("row", seq_len(nrow(df)))
  probs <- .landisProblems()
  range <- function(x, lo, hi = Inf, whole = FALSE) {
    v <- suppressWarnings(as.numeric(col(x)))
    ok <- is.finite(v) & v >= lo & v <= hi & (!whole | v == round(v))
    what <- paste0(" must be ", if (whole) "a whole number" else "a number", .rangeText(lo, hi))
    probs$add(!ok, paste0(x, what), id, col(x))
    ifelse(ok, v, NA)
  }
  code <- range("MapCode", 0, 3, whole = TRUE)
  b1 <- range("FWI_Break_1", 0)
  b2 <- range("FWI_Break_2", 0)
  for (x in cols[5:7]) {
    range(x, 0, 100, whole = TRUE)
  }
  rows <- .suppressionRowChecks(col("IgnitionType"), code, b1, b2, id, col("MapCode"))
  msgs <- c(probs$messages(), rows$problems)
  if (length(msgs) > 0L) {
    stop(
      "Suppression table that LANDIS-II would reject:\n",
      paste0("  ", msgs, collapse = "\n"),
      call. = FALSE
    )
  }
  for (m in rows$warnings) {
    warning(m, call. = FALSE)
  }
  invisible(df)
}

## The checks of a suppression table's rows that its column types do not cover, shared with
## validate_landis_scenario(): IgnitionType is Accidental, Lightning, Rx or Prescribed, in any case
## (IgnitionTypeParse(), InputParameterParser.cs:675-685); rows are keyed by ignition type and map
## code (:497-499), so a repeated pair stops the run; and a first FWI break above the second leaves
## Suppress_Category_1 unused (FireEvent.cs:504-512), which warns. `code`, `b1` and `b2` are numbers,
## NA where invalid, and `raw` the map codes as given. Returns the problems, the warnings, and each
## row's key as Social Climate Fire computes it, MapCode + 10 x ignition type (Accidental 0,
## Lightning 1, Rx 2; FireEvent.cs:14-19), NA where invalid.
.suppressionRowChecks <- function(type, code, b1, b2, id, raw = code) {
  type <- as.character(type)
  t <- tolower(type)
  t[t %in% "prescribed"] <- "rx"
  index <- match(t, c("accidental", "lightning", "rx")) - 1L
  probs <- .landisProblems()
  probs$add(
    is.na(index),
    "IgnitionType must be Accidental, Lightning, Rx or Prescribed, in any case",
    id,
    type
  )
  key <- code + 10 * index
  probs$add(
    !is.na(key) & duplicated(key),
    "each IgnitionType and MapCode pair must be listed once",
    id,
    paste(type, raw)
  )
  warn <- .landisProblems()
  warn$add(
    b1 > b2,
    "FWI_Break_1 above FWI_Break_2, so Social Climate Fire never uses Suppress_Category_1",
    id,
    paste(b1, ">", b2)
  )
  list(problems = probs$messages(), warnings = warn$messages(), keys = key)
}
