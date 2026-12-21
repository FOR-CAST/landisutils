#' Biomass Hurricane Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Biomass Hurricane v3 Extension User Guide
#'   <https://github.com/LANDIS-II-Foundation/Extension-Biomass-Hurricane/blob/master/docs/LANDIS-II%20Base%20Hurricane%20v3%20User%20Guide.pdf>
#'
#' @family Hurricane helpers
#'
#' @export
Hurricane <- R6Class(
  "Hurricane",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer. Years.
    #' @param InputUnitsEnglish Logical (or `"yes"`/`"no"`). When `TRUE`, the
    #'   landfall wind speeds and the `WindSpeedVulnerabilities` wind speeds are
    #'   in mph; otherwise km/h. `MinimumWindSpeedforDamage` is in km/h either way.
    #' @param HurricaneRandomNumberSeed Optional integer. Seed for the
    #'   hurricane-specific RNG; lets hurricanes vary independently of the
    #'   Core RNG. Omit to fall back to the Core seed.
    #' @param StormOccurrenceProbabilities `data.frame` with columns
    #'   `Storms` (whole numbers, `0, 1, 2, ...` in order) and `Probability`
    #'   (numeric); the probabilities must sum to `1.0`. LANDIS-II counts storms
    #'   by row, so other `Storms` values warn.
    #' @param LowBoundLandfallWindSpeed,ModeLandfallWindSpeed,HighBoundLandfallWindSpeed
    #'   Whole numbers. Landfall wind-speed distribution parameters (units per
    #'   `InputUnitsEnglish`). `ModeLandfallWindSpeed` must be at least
    #'   `LowBoundLandfallWindSpeed`, and `HighBoundLandfallWindSpeed` far
    #'   enough above it that LANDIS-II's draw can return a speed.
    #' @param CoastalSlope Numeric. Slope factor relative to landscape.
    #' @param MeanStormIntersectionX,MeanStormIntersectionY Numeric. Mean
    #'   storm-centre coordinates.
    #' @param LandfallSigma Numeric. Variance of landfalls around the mean.
    #' @param StormDirectionMu,StormDirectionSigma Numeric. Mean and standard
    #'   deviation of storm direction (degrees).
    #' @param MinimumWindSpeedforDamage Whole number. Damage threshold, in km/h
    #'   even when `InputUnitsEnglish` is `TRUE` (LANDIS-II does not convert it);
    #'   LANDIS-II lowers it to the smallest wind speed in
    #'   `WindSpeedVulnerabilities`.
    #' @param ExposureMaps `data.frame` with columns `Degree` (whole numbers, each
    #'   once) and `MapName` (character); at least one row.
    #' @param WindSpeedVulnerabilities List of `WindSpeedVulnerability`
    #'   sub-objects (see [windSpeedVulnerability()]).
    #' @param MapNames Character. Output filename pattern; must contain
    #'   the literal `{timestep}`. Including `{stormNumber}` is recommended
    #'   so per-storm maps within a timestep do not overwrite one another.
    #' @param LogFile Character. Relative file path written to the `LogFile`
    #'   line, which LANDIS-II requires but does not use: Hurricane always writes
    #'   `hurricane-events-log.csv` and `hurricane-summary-log.csv` in the
    #'   scenario directory. Defaults to `hurricane/hurricane-log.csv`.
    #' @param WindReductionTableCSV Optional character. Relative path to a
    #'   wind-reduction-factor CSV (links to the Output Cohort Statistics
    #'   `Evenness` calculation). Omit to disable structure-based wind-speed
    #'   reduction.
    initialize = function(
      path,
      Timestep = NULL,
      InputUnitsEnglish = FALSE,
      HurricaneRandomNumberSeed = NULL,
      StormOccurrenceProbabilities = NULL,
      LowBoundLandfallWindSpeed = NULL,
      ModeLandfallWindSpeed = NULL,
      HighBoundLandfallWindSpeed = NULL,
      CoastalSlope = NULL,
      MeanStormIntersectionX = NULL,
      MeanStormIntersectionY = NULL,
      LandfallSigma = NULL,
      StormDirectionMu = NULL,
      StormDirectionSigma = NULL,
      MinimumWindSpeedforDamage = NULL,
      ExposureMaps = NULL,
      WindSpeedVulnerabilities = list(),
      MapNames = NULL,
      LogFile = NULL,
      WindReductionTableCSV = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      private$.LandisData <- "Hurricane"
      self$Timestep <- Timestep

      self$type <- "disturbance"
      self$path <- path
      self$files <- "hurricane.txt" ## file won't exist yet

      ## additional fields
      self$InputUnitsEnglish <- InputUnitsEnglish
      self$HurricaneRandomNumberSeed <- HurricaneRandomNumberSeed
      self$StormOccurrenceProbabilities <- StormOccurrenceProbabilities
      self$LowBoundLandfallWindSpeed <- LowBoundLandfallWindSpeed
      self$ModeLandfallWindSpeed <- ModeLandfallWindSpeed
      self$HighBoundLandfallWindSpeed <- HighBoundLandfallWindSpeed
      self$CoastalSlope <- CoastalSlope
      self$MeanStormIntersectionX <- MeanStormIntersectionX
      self$MeanStormIntersectionY <- MeanStormIntersectionY
      self$LandfallSigma <- LandfallSigma
      self$StormDirectionMu <- StormDirectionMu
      self$StormDirectionSigma <- StormDirectionSigma
      self$MinimumWindSpeedforDamage <- MinimumWindSpeedforDamage
      self$ExposureMaps <- ExposureMaps
      self$WindSpeedVulnerabilities <- WindSpeedVulnerabilities
      self$MapNames <- MapNames %||% "hurricane/max-windspeed-{timestep}-{stormNumber}.tif"
      ## Full paths, not bare relative ones: the active bindings below store
      ## `.relPath(value, self$path)`, so a bare "dir/file.csv" default would be made
      ## relative a SECOND time and land outside the scenario directory (mirrors
      ## `BiomassHarvest`). Passing the full path round-trips to "dir/file.csv".
      self$LogFile <- LogFile %||% file.path(self$path, "hurricane", "hurricane-log.csv")
      self$WindReductionTableCSV <- WindReductionTableCSV
    },

    #' @description Write extension inputs to disk
    write = function() {
      stopifnot(
        !is.null(self$StormOccurrenceProbabilities),
        !is.null(self$LowBoundLandfallWindSpeed),
        !is.null(self$ModeLandfallWindSpeed),
        !is.null(self$HighBoundLandfallWindSpeed),
        !is.null(self$CoastalSlope),
        !is.null(self$MeanStormIntersectionX),
        !is.null(self$MeanStormIntersectionY),
        !is.null(self$LandfallSigma),
        !is.null(self$StormDirectionMu),
        !is.null(self$StormDirectionSigma),
        !is.null(self$MinimumWindSpeedforDamage),
        !is.null(self$ExposureMaps),
        length(self$WindSpeedVulnerabilities) >= 1L,
        !is.null(self$MapNames),
        !is.null(self$LogFile)
      )
      english <- identical(self$InputUnitsEnglish, "Y")
      .checkLandfallWindSpeeds(
        self$LowBoundLandfallWindSpeed,
        self$ModeLandfallWindSpeed,
        self$HighBoundLandfallWindSpeed,
        english
      )
      if (english) {
        .warnDamageThresholdUnits(self$MinimumWindSpeedforDamage, self$WindSpeedVulnerabilities)
      }

      lines <- c(
        insertLandisData(private$.LandisData),
        insertValue("Timestep", self$Timestep),
        insertValue("InputUnitsEnglish", self$InputUnitsEnglish)
      )
      if (!is.null(self$HurricaneRandomNumberSeed)) {
        lines <- c(lines, insertValue("HurricaneRandomNumberSeed", self$HurricaneRandomNumberSeed))
      }
      lines <- c(
        lines,
        insertStormOccurrenceProbabilities(self$StormOccurrenceProbabilities),
        insertValue(
          "LowBoundLandfallWindSpeed",
          self$LowBoundLandfallWindSpeed,
          blank_line = FALSE
        ),
        insertValue("ModeLandfallWindSpeed", self$ModeLandfallWindSpeed, blank_line = FALSE),
        insertValue("HighBoundLandfallWindSpeed", self$HighBoundLandfallWindSpeed),
        insertValue("CoastalSlope", self$CoastalSlope),
        insertValue("MeanStormIntersectionX", self$MeanStormIntersectionX, blank_line = FALSE),
        insertValue("MeanStormIntersectionY", self$MeanStormIntersectionY),
        insertValue("LandfallSigma", self$LandfallSigma),
        insertValue("StormDirectionMu", self$StormDirectionMu, blank_line = FALSE),
        insertValue("StormDirectionSigma", self$StormDirectionSigma),
        insertValue("MinimumWindSpeedforDamage", self$MinimumWindSpeedforDamage),
        insertExposureMaps(self$ExposureMaps),
        insertWindSpeedVulnerabilities(self$WindSpeedVulnerabilities),
        insertValue("MapNames", self$MapNames),
        insertValue("LogFile", self$LogFile)
      )
      if (!is.null(self$WindReductionTableCSV)) {
        lines <- c(lines, insertValue("WindReductionTableCSV", self$WindReductionTableCSV))
      }

      writeLines(lines, file.path(self$path, self$files[1]))

      return(invisible(self))
    }
  ),

  private = list(
    .InputUnitsEnglish = NULL,
    .HurricaneRandomNumberSeed = NULL,
    .StormOccurrenceProbabilities = NULL,
    .LowBoundLandfallWindSpeed = NULL,
    .ModeLandfallWindSpeed = NULL,
    .HighBoundLandfallWindSpeed = NULL,
    .CoastalSlope = NULL,
    .MeanStormIntersectionX = NULL,
    .MeanStormIntersectionY = NULL,
    .LandfallSigma = NULL,
    .StormDirectionMu = NULL,
    .StormDirectionSigma = NULL,
    .MinimumWindSpeedforDamage = NULL,
    .ExposureMaps = NULL,
    .WindSpeedVulnerabilities = list(),
    .MapNames = NULL,
    .LogFile = NULL,
    .WindReductionTableCSV = NULL
  ),

  active = list(
    #' @field InputUnitsEnglish Character `"yes"` / `"no"`.
    InputUnitsEnglish = function(value) {
      if (missing(value)) {
        return(private$.InputUnitsEnglish)
      } else {
        ## Hurricane uses the bare letter `Y` or `N` historically; render as Y/N.
        yn <- yesno(value)
        private$.InputUnitsEnglish <- if (yn == "yes") "Y" else "N"
      }
    },

    #' @field HurricaneRandomNumberSeed Integer.
    HurricaneRandomNumberSeed = function(value) {
      if (missing(value)) {
        return(private$.HurricaneRandomNumberSeed)
      } else {
        .checkValue(value, "HurricaneRandomNumberSeed", 1, .Machine$integer.max, whole = TRUE)
        private$.HurricaneRandomNumberSeed <- if (!is.null(value)) as.integer(value)
      }
    },

    #' @field StormOccurrenceProbabilities `data.frame` with columns `Storms`,
    #'   `Probability`.
    StormOccurrenceProbabilities = function(value) {
      if (missing(value)) {
        return(private$.StormOccurrenceProbabilities)
      } else {
        if (!is.null(value)) {
          .checkStormOccurrence(value)
        }
        private$.StormOccurrenceProbabilities <- value
      }
    },

    #' @field LowBoundLandfallWindSpeed Whole number.
    LowBoundLandfallWindSpeed = function(value) {
      if (missing(value)) {
        private$.LowBoundLandfallWindSpeed
      } else {
        .checkValue(value, "LowBoundLandfallWindSpeed", 0, .Machine$integer.max, whole = TRUE)
        private$.LowBoundLandfallWindSpeed <- value
      }
    },

    #' @field ModeLandfallWindSpeed Whole number.
    ModeLandfallWindSpeed = function(value) {
      if (missing(value)) {
        private$.ModeLandfallWindSpeed
      } else {
        .checkValue(value, "ModeLandfallWindSpeed", 0, .Machine$integer.max, whole = TRUE)
        private$.ModeLandfallWindSpeed <- value
      }
    },

    #' @field HighBoundLandfallWindSpeed Whole number.
    HighBoundLandfallWindSpeed = function(value) {
      if (missing(value)) {
        private$.HighBoundLandfallWindSpeed
      } else {
        .checkValue(value, "HighBoundLandfallWindSpeed", 0, .Machine$integer.max, whole = TRUE)
        private$.HighBoundLandfallWindSpeed <- value
      }
    },

    #' @field CoastalSlope Numeric.
    CoastalSlope = function(value) {
      if (missing(value)) {
        private$.CoastalSlope
      } else {
        .checkValue(value, "CoastalSlope")
        private$.CoastalSlope <- value
      }
    },

    #' @field MeanStormIntersectionX Numeric.
    MeanStormIntersectionX = function(value) {
      if (missing(value)) {
        private$.MeanStormIntersectionX
      } else {
        .checkValue(value, "MeanStormIntersectionX")
        private$.MeanStormIntersectionX <- value
      }
    },

    #' @field MeanStormIntersectionY Numeric.
    MeanStormIntersectionY = function(value) {
      if (missing(value)) {
        private$.MeanStormIntersectionY
      } else {
        .checkValue(value, "MeanStormIntersectionY")
        private$.MeanStormIntersectionY <- value
      }
    },

    #' @field LandfallSigma Numeric.
    LandfallSigma = function(value) {
      if (missing(value)) {
        private$.LandfallSigma
      } else {
        .checkValue(value, "LandfallSigma")
        private$.LandfallSigma <- value
      }
    },

    #' @field StormDirectionMu Numeric.
    StormDirectionMu = function(value) {
      if (missing(value)) {
        private$.StormDirectionMu
      } else {
        .checkValue(value, "StormDirectionMu")
        private$.StormDirectionMu <- value
      }
    },

    #' @field StormDirectionSigma Numeric.
    StormDirectionSigma = function(value) {
      if (missing(value)) {
        private$.StormDirectionSigma
      } else {
        .checkValue(value, "StormDirectionSigma")
        private$.StormDirectionSigma <- value
      }
    },

    #' @field MinimumWindSpeedforDamage Whole number.
    MinimumWindSpeedforDamage = function(value) {
      if (missing(value)) {
        private$.MinimumWindSpeedforDamage
      } else {
        .checkValue(value, "MinimumWindSpeedforDamage", 0, .Machine$integer.max, whole = TRUE)
        private$.MinimumWindSpeedforDamage <- value
      }
    },

    #' @field ExposureMaps `data.frame` with columns `Degree`, `MapName`.
    ExposureMaps = function(value) {
      if (missing(value)) {
        return(private$.ExposureMaps)
      } else {
        if (!is.null(value)) {
          .checkExposureMaps(value)
        }
        private$.ExposureMaps <- value
      }
    },

    #' @field WindSpeedVulnerabilities List of `WindSpeedVulnerability` objects.
    WindSpeedVulnerabilities = function(value) {
      if (missing(value)) {
        return(private$.WindSpeedVulnerabilities)
      } else {
        if (is.null(value)) {
          private$.WindSpeedVulnerabilities <- list()
          return(invisible())
        }
        if (inherits(value, "WindSpeedVulnerability")) {
          value <- list(value)
        }
        stopifnot(
          is.list(value),
          all(vapply(value, inherits, logical(1), "WindSpeedVulnerability"))
        )
        private$.WindSpeedVulnerabilities <- value
      }
    },

    #' @field MapNames Character. Output filename pattern; must contain
    #'   `{timestep}`. Including `{stormNumber}` is recommended.
    MapNames = function(value) {
      if (missing(value)) {
        return(private$.MapNames)
      } else {
        if (!is.null(value)) {
          stopifnot(grepl("{timestep}", value, fixed = TRUE))
        }
        private$.MapNames <- value
      }
    },

    #' @field LogFile Character. Relative path; required, but unused by LANDIS-II.
    LogFile = function(value) {
      if (missing(value)) {
        return(private$.LogFile)
      } else {
        private$.LogFile <- .relPath(value, self$path)
      }
    },

    #' @field WindReductionTableCSV Character. Relative path.
    WindReductionTableCSV = function(value) {
      if (missing(value)) {
        return(private$.WindReductionTableCSV)
      } else {
        if (!is.null(value)) {
          private$.WindReductionTableCSV <- .relPath(value, self$path)
        } else {
          private$.WindReductionTableCSV <- NULL
        }
      }
    },

    output_files = function(value) {
      if (!missing(value)) {
        stop("`output_files` is read-only", call. = FALSE)
      }
      c(self$LogFile)
    }
  )
)

#' Construct a per-species wind-speed vulnerability curve
#'
#' Bundles a species code, a cohort age, and a set of
#' wind-speed -> mortality-probability pairs into a single object. One or
#' more of these is passed to [Hurricane] via `WindSpeedVulnerabilities`;
#' a species may have several, with different ages.
#'
#' @param species Character. Species code (e.g. `"poputrem"`).
#' @param maxAge Integer. The curve applies to the species' cohorts older than
#'   this age; of several curves, a cohort takes the one with the largest age
#'   below its own. Cohorts no older than every curve's age are never killed,
#'   so an age at or above the species' longevity kills none.
#' @param mortality Named numeric vector mapping wind-speed thresholds
#'   (names) to mortality probabilities in `[0, 1]` (values). Names will be
#'   coerced to numeric.
#'
#' @returns A list of class `"WindSpeedVulnerability"`.
#'
#' @examples
#' v <- windSpeedVulnerability(
#'   species = "poputrem",
#'   maxAge = 60,
#'   mortality = c("60" = 0.05, "75" = 0.18, "110" = 0.75, "140" = 1.0)
#' )
#'
#' @family Hurricane helpers
#'
#' @export
windSpeedVulnerability <- function(species, maxAge, mortality) {
  stopifnot(
    is.character(species),
    length(species) == 1L,
    nzchar(species),
    !grepl("\\s", species),
    is.numeric(maxAge),
    length(maxAge) == 1L,
    maxAge > 0,
    maxAge <= .Machine$integer.max,
    maxAge == round(maxAge),
    is.numeric(mortality),
    !is.null(names(mortality)),
    all(nzchar(names(mortality))),
    all(!is.na(suppressWarnings(as.numeric(names(mortality))))),
    all(mortality >= 0, mortality <= 1)
  )

  ## sort by ascending wind-speed threshold
  ord <- order(as.numeric(names(mortality)))
  mortality <- mortality[ord]

  structure(
    list(species = species, maxAge = as.integer(maxAge), mortality = mortality),
    class = "WindSpeedVulnerability"
  )
}

#' Specify the `StormOccurrenceProbabilities` block for the Hurricane extension
#'
#' @param df `data.frame` with columns `Storms`, `Probability`.
#'
#' @template return_insert
#'
#' @family Hurricane helpers
#'
#' @keywords internal
insertStormOccurrenceProbabilities <- function(df) {
  cols <- c("Storms", "Probability")
  .checkTableColumns(df, cols, "StormOccurrenceProbabilities")
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable
  rows <- .landisTableLines(
    df[, cols, drop = FALSE],
    ints = "Storms",
    sep = "\t",
    subject = "StormOccurrenceProbabilities"
  )

  c(
    glue::glue(">> Likelihood a given year will have this number of storms"),
    glue::glue("StormOccurrenceProbabilities"),
    glue::glue(" >> Storms"),
    glue::glue(" >>  Per"),
    glue::glue(" >>  Year       Probability  << Sum must = 1.0"),
    rows,
    glue::glue("")
  )
}

#' Specify the `ExposureMaps` block for the Hurricane extension
#'
#' @param df `data.frame` with columns `Degree`, `MapName`.
#'
#' @template return_insert
#'
#' @family Hurricane helpers
#'
#' @keywords internal
insertExposureMaps <- function(df) {
  cols <- c("Degree", "MapName")
  .checkTableColumns(df, cols, "ExposureMaps")
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable
  rows <- .landisTableLines(
    df[, cols, drop = FALSE],
    ints = "Degree",
    sep = "\t",
    subject = "ExposureMaps"
  )

  c(
    glue::glue("ExposureMaps  << table"),
    glue::glue(">> Column 1 = degree"),
    glue::glue(">> Column 2 = map name"),
    rows,
    glue::glue("")
  )
}

#' Specify the `WindSpeedVulnerabilities` block for the Hurricane extension
#'
#' @param vulns List of `WindSpeedVulnerability` objects (see
#'   [windSpeedVulnerability()]).
#'
#' @template return_insert
#'
#' @family Hurricane helpers
#'
#' @keywords internal
insertWindSpeedVulnerabilities <- function(vulns) {
  stopifnot(
    is.list(vulns),
    length(vulns) >= 1L,
    all(vapply(vulns, inherits, logical(1), "WindSpeedVulnerability"))
  )

  rows <- vapply(
    vulns,
    function(v) {
      speeds <- .landisNumber(as.numeric(names(v$mortality)))
      pairs <- paste0(speeds, ":", .landisNumber(unname(v$mortality)), collapse = "    ")
      paste0("   ", v$species, "    ", .landisNumber(v$maxAge), "    ", pairs)
    },
    character(1)
  )

  c(
    glue::glue("WindSpeedVulnerabilities"),
    glue::glue(">> Species              MaxAge    Mortality Probabilities (windspeed:probability)"),
    rows,
    glue::glue("")
  )
}

#' Default Hurricane wind-speed mortality curve
#'
#' Matches the Trevor / Sitka example used in the upstream `Core8-Hurricane3.0`
#' test input.
#'
#' @returns Named numeric vector mapping wind-speed thresholds to mortality
#'   probabilities.
#'
#' @family Hurricane helpers
#'
#' @export
defaultHurricaneMortalityCurve <- function() {
  c("60" = 0.05, "75" = 0.18, "110" = 0.75, "140" = 1.0)
}

## Hurricane draws a storm's landfall wind speed as round(adjust * T) + Low, T ~ lognormal(0, 0.4)
## and adjust = (Mode - Low) / exp(-0.16), and redraws until the speed is at or below High
## (Extension-Biomass-Hurricane a6afe3f src/HurricaneEvent.cs:400-431), after converting all three
## from mph under English units (src/PlugIn.cs:102-108). Below Low, Mode makes `adjust` negative and
## the speeds fall under Low; a High too close to Low leaves the loop almost no draw to return. As
## for Dynamic Fire's fire sizes, below 1e-9 the run hangs (stop) and below 1e-6 it is slow (warn).
.checkLandfallWindSpeeds <- function(low, mode, high, english = FALSE) {
  if (mode < low) {
    stop(
      "ModeLandfallWindSpeed (",
      mode,
      ") must be at least LowBoundLandfallWindSpeed (",
      low,
      "): below it, Hurricane draws landfall wind speeds under the low bound",
      call. = FALSE
    )
  }
  k <- if (english) 1.60934 else 1
  adjust <- k * (mode - low) / exp(-0.16)
  ## round(adjust * T) <= High - Low exactly when adjust * T < floor(High - Low) + 0.5
  room <- floor(k * (high - low)) + 0.5
  p <- if (adjust == 0) as.numeric(room > 0) else stats::plnorm(room / adjust, 0, 0.4)
  if (p < 1e-9) {
    stop(
      "LowBound/Mode/HighBoundLandfallWindSpeed (",
      paste(low, mode, high, sep = ", "),
      ") would hang the run: Hurricane redraws each storm's landfall wind speed until one is at ",
      "or below HighBoundLandfallWindSpeed, and with these values ",
      if (p > 0) paste("about 1 draw in", format(signif(1 / p, 2))) else "no draw",
      " is",
      call. = FALSE
    )
  }
  if (p < 1e-6) {
    warning(
      "LowBound/Mode/HighBoundLandfallWindSpeed (",
      paste(low, mode, high, sep = ", "),
      "): a landfall wind speed at or below HighBoundLandfallWindSpeed is drawn less than once in ",
      "a million tries, so each storm takes that many draws",
      call. = FALSE
    )
  }
  invisible(p)
}

## Under English units Hurricane converts the landfall and vulnerability wind speeds from mph but
## reads MinimumWindSpeedforDamage as km/h (Extension-Biomass-Hurricane a6afe3f
## src/InputParameterParser.cs:137-140, :195-198), then lowers it to the lowest vulnerability speed.
## It takes effect, in the wrong unit, only below that speed. Mortality is zero below each
## species' lowest table speed (src/HurricaneWindMortalityTable.cs:48-60), so it changes which
## storms count as damaging, not which cohorts die.
.warnDamageThresholdUnits <- function(threshold, vulns) {
  lowest <- 1.60934 * min(vapply(vulns, function(v) min(as.numeric(names(v$mortality))), 0))
  if (threshold < lowest) {
    warning(
      "MinimumWindSpeedforDamage (",
      threshold,
      ") is read in km/h even with InputUnitsEnglish = yes (Hurricane converts only the ",
      "landfall and vulnerability wind speeds from mph); storms peaking from ",
      threshold,
      " to ",
      format(round(lowest, 1)),
      " km/h will count as damaging, though they kill no cohorts",
      call. = FALSE
    )
  }
  invisible(NULL)
}

## Hurricane's storm-count table (Extension-Biomass-Hurricane a6afe3f
## src/InputParameterParser.cs:66-79 reads the count as an int and discards it; src/PlugIn.cs:147-163
## counts storms by row, from 0). A count that is not an int stops the parse; one that differs from
## its row number runs, with the row number in its place, so that warns.
.checkStormOccurrence <- function(df) {
  subject <- "StormOccurrenceProbabilities"
  cols <- c("Storms", "Probability")
  .checkTableColumns(df, cols, subject)
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable
  probs <- .landisProblems()
  probs$add(!vapply(df[cols], is.numeric, NA), "columns must be numeric", cols)
  probs$stop_if_any(subject)

  n <- df$Storms
  probs$add(
    !is.finite(n) | n != round(n) | abs(n) > .Machine$integer.max,
    "Storms must be whole numbers",
    n
  )
  p <- df$Probability
  probs$add(is.na(p) | p < 0 | p > 1, "Probability must be from 0 to 1", paste("storms", n), p)
  probs$add(!isTRUE(all.equal(sum(p), 1)), "Probability must sum to 1", format(sum(p)))
  probs$stop_if_any(subject)
  if (!identical(as.numeric(n), as.numeric(seq_along(n) - 1L))) {
    warning(
      subject,
      ": Storms (",
      toString(n),
      ") are not 0, 1, 2, ... in order; Hurricane ignores the column and counts storms by row, ",
      "so these rows give ",
      toString(seq_along(n) - 1L),
      " storms a year",
      call. = FALSE
    )
  }
  invisible(df)
}

## Hurricane's exposure maps (Extension-Biomass-Hurricane a6afe3f
## src/InputParameterParser.cs:145-157 reads each degree as an int into a dictionary, so no repeats;
## src/HurricaneEvent.cs:96-108 reads every site's exposure from them, so at least one).
.checkExposureMaps <- function(df) {
  subject <- "ExposureMaps"
  .checkTableColumns(df, c("Degree", "MapName"), subject)
  probs <- .landisProblems()
  probs$add(!is.numeric(df$Degree), "columns must be numeric", "Degree")
  probs$add(!is.character(df$MapName), "columns must be text", "MapName")
  probs$add(
    nrow(df) == 0L,
    "at least one map is needed (Hurricane reads every site's exposure from them)",
    "none given"
  )
  probs$stop_if_any(subject)

  d <- df$Degree
  probs$add(
    !is.finite(d) | d != round(d) | abs(d) > .Machine$integer.max,
    "Degree must be a whole number",
    d
  )
  dup <- unique(d[duplicated(d) & !is.na(d)])
  probs$add(rep(TRUE, length(dup)), "Degree listed more than once", dup)
  probs$stop_if_any(subject)
  invisible(df)
}
