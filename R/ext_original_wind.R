#' Original Wind Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Original Wind v4.1 Extension User Guide
#' <https://github.com/LANDIS-II-Foundation/Extension-Base-Wind/blob/master/docs/LANDIS-II%20Original%20Wind%20v4%20User%20Guide.pdf>
#'
#' @seealso
#' Helpers that prepare inputs for this extension:
#' [prepWindEventParametersTable()].
#'
#' @family Original Wind helpers
#'
#' @export
OriginalWind <- R6Class(
  "OriginalWind",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer.
    #' @param WindEventParametersTable `data.frame` with columns `Ecoregion`,
    #'   `MaxSize`, `MeanSize`, `MinSize`, `WindRotationPeriod`
    #'   (see [prepWindEventParametersTable()]): one row per ecoregion, sizes
    #'   with `MinSize <= MeanSize <= MaxSize` and `MeanSize` above 0, and a
    #'   whole rotation period of 1 or more.
    #' @param WindSeverities `data.frame` with columns `Severity`, `LowerAge`,
    #'   `UpperAge`, `MortalityProbability`: severities 5 to 1 in that order,
    #'   with age bands (percent of longevity) that start at 0, each starting
    #'   where the one before ends, and the last ending at 100.
    #'   Defaults to [defaultWindSeverities()].
    #' @param MapNames Character. File pattern for writing outputs to disk;
    #'   must contain `{timestep}`.
    #' @param SummaryLogFile Character. Relative file path.
    #'   Defaults to `wind/summary-log.csv` inside the scenario directory.
    #' @param EventLogFile Character. Relative file path.
    #'   Defaults to `wind/event-log.csv` inside the scenario directory.
    initialize = function(
      path,
      Timestep = NULL,
      WindEventParametersTable = NULL,
      WindSeverities = NULL,
      MapNames = NULL,
      SummaryLogFile = NULL,
      EventLogFile = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      private$.LandisData <- "Original Wind"
      self$Timestep <- Timestep

      self$type <- "disturbance"
      self$path <- path
      self$files <- "original-wind.txt" ## file won't exist yet

      ## additional fields for this extension
      self$WindEventParametersTable <- WindEventParametersTable
      self$WindSeverities <- WindSeverities %||% defaultWindSeverities()
      self$MapNames <- MapNames %||% MapNames("severity", "wind", self$path)
      ## Full paths, not bare relative ones: the active bindings below store
      ## `.relPath(value, self$path)`, so a bare "dir/file.csv" default would be made
      ## relative a SECOND time and land outside the scenario directory (mirrors
      ## `BiomassHarvest`). Passing the full path round-trips to "dir/file.csv".
      self$SummaryLogFile <- SummaryLogFile %||% file.path(self$path, "wind", "summary-log.csv")
      self$EventLogFile <- EventLogFile %||% file.path(self$path, "wind", "event-log.csv")
    },

    #' @description Write extension inputs to disk
    write = function() {
      stopifnot(
        !is.null(self$WindEventParametersTable),
        !is.null(self$WindSeverities),
        !is.null(self$MapNames),
        !is.null(self$SummaryLogFile),
        !is.null(self$EventLogFile)
      )

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertWindEventParametersTable(self$WindEventParametersTable),
          insertWindSeverities(self$WindSeverities),
          insertFile("MapNames", self$MapNames),
          insertFile("SummaryLogFile", self$SummaryLogFile),
          insertFile("EventLogFile", self$EventLogFile)
        ),
        file.path(self$path, self$files[1])
      )

      return(invisible(self))
    }
  ),

  private = list(
    .WindEventParametersTable = NULL,
    .WindSeverities = NULL,
    .MapNames = NULL,
    .SummaryLogFile = NULL,
    .EventLogFile = NULL
  ),

  active = list(
    #' @field WindEventParametersTable `data.frame` with columns `Ecoregion`,
    #'   `MaxSize`, `MeanSize`, `MinSize`, `WindRotationPeriod`.
    WindEventParametersTable = function(value) {
      if (missing(value)) {
        return(private$.WindEventParametersTable)
      } else {
        if (!is.null(value)) {
          .checkWindEventTable(value)
        }
        private$.WindEventParametersTable <- value
      }
    },

    #' @field WindSeverities `data.frame` with columns `Severity`, `LowerAge`,
    #'   `UpperAge`, `MortalityProbability`.
    WindSeverities = function(value) {
      if (missing(value)) {
        return(private$.WindSeverities)
      } else {
        if (!is.null(value)) {
          .checkWindSeverities(value, "MortalityProbability")
        }
        private$.WindSeverities <- value
      }
    },

    #' @field MapNames Character. File pattern for writing outputs to disk;
    #'   must contain `{timestep}`.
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

    #' @field SummaryLogFile Character. Relative file path.
    SummaryLogFile = function(value) {
      if (missing(value)) {
        return(private$.SummaryLogFile)
      } else {
        private$.SummaryLogFile <- .relPath(value, self$path)
      }
    },

    #' @field EventLogFile Character. Relative file path.
    EventLogFile = function(value) {
      if (missing(value)) {
        return(private$.EventLogFile)
      } else {
        private$.EventLogFile <- .relPath(value, self$path)
      }
    },

    output_files = function(value) {
      if (!missing(value)) {
        stop("`output_files` is read-only", call. = FALSE)
      }
      c(self$SummaryLogFile, self$EventLogFile)
    }
  )
)

#' Default `WindSeverities` table for the Original Wind extension
#'
#' Matches the example in the LANDIS-II Original Wind v4.1 User Guide.
#'
#' @returns `data.frame` with 4 columns:
#'   `Severity`, `LowerAge`, `UpperAge`, `MortalityProbability`.
#'
#' @family Original Wind helpers
#'
#' @export
defaultWindSeverities <- function() {
  data.frame(
    Severity = c(5L, 4L, 3L, 2L, 1L),
    LowerAge = c(0L, 20L, 50L, 70L, 85L),
    UpperAge = c(20L, 50L, 70L, 85L, 100L),
    MortalityProbability = c(0.05, 0.10, 0.50, 0.85, 0.95)
  )
}

#' Prepare Original Wind `WindEventParametersTable`
#'
#' @param ecoregion_params `data.frame` with columns `Ecoregion`, `MaxSize`,
#'   `MeanSize`, `MinSize`, `WindRotationPeriod`. Any additional columns are
#'   dropped.
#'
#' @returns `data.frame` suitable for passing as `WindEventParametersTable`.
#'
#' @family Original Wind helpers
#'
#' @export
prepWindEventParametersTable <- function(ecoregion_params) {
  stopifnot(
    is.data.frame(ecoregion_params),
    all(
      c("Ecoregion", "MaxSize", "MeanSize", "MinSize", "WindRotationPeriod") %in%
        colnames(ecoregion_params)
    )
  )

  ecoregion_params[, c("Ecoregion", "MaxSize", "MeanSize", "MinSize", "WindRotationPeriod")]
}

#' Specify the `WindEventParameters` table for the Original Wind extension
#'
#' @param df `data.frame` with columns `Ecoregion`, `MaxSize`, `MeanSize`,
#'   `MinSize`, `WindRotationPeriod`.
#'
#' @template return_insert
#'
#' @family Original Wind helpers
#'
#' @keywords internal
insertWindEventParametersTable <- function(df) {
  cols <- c("Ecoregion", "MaxSize", "MeanSize", "MinSize", "WindRotationPeriod")
  .checkTableColumns(df, cols, "WindEventParametersTable")
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable

  c(
    glue::glue(">> Wind Event Parameters"),
    glue::glue(">>                                  Wind"),
    glue::glue(">>                 Max   Mean  Min  Rotation"),
    glue::glue(">> Ecoregion       Size  Size  Size Period"),
    glue::glue(">> ------------------------------------------"),
    .landisTableLines(
      df[, cols, drop = FALSE],
      ints = "WindRotationPeriod",
      subject = "WindEventParametersTable"
    ),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify the `WindSeverities` table for the Original Wind extension
#'
#' @param df `data.frame` with columns `Severity`, `LowerAge`, `UpperAge`,
#'   `MortalityProbability`, checked by `.checkWindSeverities()`: `Severity`
#'   5, 4, 3, 2, 1 in that order, with age bands running from 0 to 100 without
#'   gaps.
#'
#' @template return_insert
#'
#' @family Original Wind helpers
#'
#' @keywords internal
insertWindSeverities <- function(df) {
  .checkTableColumns(
    df,
    c("Severity", "LowerAge", "UpperAge", "MortalityProbability"),
    "WindSeverities"
  )
  rows <- .windSeverityLines(df, "MortalityProbability")

  c(
    glue::glue("WindSeverities"),
    glue::glue(""),
    glue::glue(">>              Cohort Age        Mortality"),
    glue::glue(">> Severity     % of longevity    Probability"),
    glue::glue(">> --------     --------------    -----------"),
    rows,
    glue::glue("") ## add blank line after each item group
  )
}

## Original Wind's event table as its parser and run read it (Extension-Base-Wind 84ab061
## src/InputParameterParser.cs:45-87: each ecoregion once, as one word, the sizes as doubles and
## the rotation period as an int; src/EventParameters.cs:26-50: sizes 0 or more and in order;
## src/Event.cs:143-145, 161 divide by MeanSize and the rotation period).
.checkWindEventTable <- function(df) {
  subject <- "WindEventParametersTable"
  cols <- c("Ecoregion", "MaxSize", "MeanSize", "MinSize", "WindRotationPeriod")
  .checkTableColumns(df, cols, subject)
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable
  probs <- .landisProblems()
  probs$add(!vapply(df[cols[-1]], is.numeric, NA), "columns must be numeric", cols[-1])
  probs$stop_if_any(subject)

  eco <- as.character(df$Ecoregion)
  probs$add(is.na(eco) | !grepl("^\\S+$", eco), "Ecoregion must be one word", sQuote(eco, FALSE))
  dup <- unique(eco[duplicated(eco) & !is.na(eco)])
  probs$add(rep(TRUE, length(dup)), "Ecoregion listed more than once", dup)

  mx <- df$MaxSize
  mn <- df$MeanSize
  mi <- df$MinSize
  sizes <- paste(mi, mn, mx, sep = ", ")
  probs$add(
    !(is.finite(mi) & is.finite(mn) & is.finite(mx)) | pmin(mi, mn, mx) < 0,
    "sizes must be finite numbers of 0 or more",
    eco,
    sizes
  )
  probs$add(mi > mn | mn > mx, "sizes must have MinSize <= MeanSize <= MaxSize", eco, sizes)
  probs$add(mn == 0, "MeanSize must be above 0 (Original Wind divides by it)", eco, mn)
  rp <- df$WindRotationPeriod
  probs$add(
    !is.finite(rp) | rp < 1 | rp > .Machine$integer.max | rp != round(rp),
    "WindRotationPeriod must be a whole number of 1 or more (Original Wind divides by it)",
    eco,
    rp
  )
  probs$stop_if_any(subject)
  invisible(df)
}
