#' Dynamic Fuel System Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Dynamic Fuel System Extension v4.0 User Guide
#'   <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Biomass-Fuels/blob/master/docs/LANDIS-II%20Dynamic%20Fuel%20System%20v4%20User%20Guide.pdf>
#'
#' @seealso
#' Helpers that prepare inputs for this extension:
#' [prepFuelTypesTable()],
#' [prepDisturbanceConversionTable()].
#'
#' @family Dynamic Fuels helpers
#'
#' @export
DynamicFuels <- R6Class(
  "DynamicFuels",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer.
    #' @param SpeciesFuelCoefficients `data.frame`. `NULL` (the default) writes no coefficients.
    #' @param HardwoodMaximum Integer, from 0 to 100.
    #' @param DeadFirMaxAge Integer, from 0 to 100. The duration of influence for the BDA
    #'   extension's dead conifer index.
    #' @param FuelTypes `data.frame`. See [prepFuelTypesTable()]. `NULL` (the default) writes an
    #'   empty table.
    #' @param EcoregionTable `data.frame`.
    #' @param DisturbanceConversionTable `data.frame`. See [prepDisturbanceConversionTable()].
    #'   `NULL` (the default) writes an empty table.
    #' @param MapFileNames Character. File pattern for writing outputs to disk.
    #' @param PctConiferFileName Character. File pattern for writing outputs to disk.
    #' @param PctDeadFirFileName Character. File pattern for writing outputs to disk.
    initialize = function(
      path,
      Timestep = 10,
      SpeciesFuelCoefficients = NULL,
      HardwoodMaximum = 0L,
      DeadFirMaxAge = 15L,
      FuelTypes = NULL,
      EcoregionTable = data.frame(FuelType = integer(0), Ecoregion = character(0)),
      DisturbanceConversionTable = NULL,
      MapFileNames = NULL,
      PctConiferFileName = NULL,
      PctDeadFirFileName = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      ## Upstream Core8 reference (Extension-Dynamic-Biomass-Fuels @ master,
      ## testings/Core8-DynamicFuels4.0/dynamic-fire_SetUpFuel.txt) and the
      ## v8-release parser register this extension as "Dynamic Fuel System",
      ## not "Dynamic Fuels".
      private$.LandisData <- "Dynamic Fuel System"
      self$Timestep <- Timestep

      self$type <- "disturbance"
      self$path <- path
      self$files <- "dynamic-fuels.txt" ## file won't exist yet

      ## additional fields for this extension
      ## Unset tables default to empty ones, which the parser accepts: it reads zero or more
      ## coefficient rows before HardwoodMaximum, and zero or more rows under the FuelTypes and
      ## DisturbanceConversionTable keywords (InputParametersParser.cs,
      ## Extension-Dynamic-Biomass-Fuels@92eb345).
      self$SpeciesFuelCoefficients <- SpeciesFuelCoefficients %||%
        data.frame(Species = character(0), FuelCoefficient = numeric(0))
      self$HardwoodMaximum <- HardwoodMaximum
      self$DeadFirMaxAge <- DeadFirMaxAge
      self$FuelTypes <- FuelTypes %||% prepFuelTypesTable()
      self$EcoregionTable <- EcoregionTable
      self$DisturbanceConversionTable <- DisturbanceConversionTable %||%
        prepDisturbanceConversionTable()
      self$MapFileNames <- MapFileNames %||% MapNames("FuelType", "fire", self$path)
      self$PctConiferFileName <- PctConiferFileName %||% MapNames("PctConifer", "fire", self$path)
      self$PctDeadFirFileName <- PctDeadFirFileName %||% MapNames("PctDeadFir", "fire", self$path)
    },

    #' @description Write extension inputs to disk
    write = function() {
      lacks <- setdiff(self$EcoregionTable$FuelType, self$FuelTypes$FuelType)
      if (length(lacks) > 0L) {
        stop(
          "EcoregionTable fuel types not in FuelTypes (Dynamic Fuels stops with \"was not ",
          "previously listed\"): ",
          paste(lacks, collapse = ", "),
          call. = FALSE
        )
      }
      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertSpeciesFuelCoefficients(self$SpeciesFuelCoefficients),
          insertValue("HardwoodMaximum", self$HardwoodMaximum),
          insertValue("DeadFirMaxAge", self$DeadFirMaxAge),
          insertFuelTypesTable(self$FuelTypes),
          insertEcoregionTable(self$EcoregionTable),
          insertDisturbanceConversionTable(self$DisturbanceConversionTable),
          insertFile("MapFileNames", self$MapFileNames),
          insertFile("PctConiferFileName", self$PctConiferFileName),
          insertFile("PctDeadFirFileName", self$PctDeadFirFileName)
        ),
        file.path(self$path, self$files[1])
      )
    }
  ),
  private = list(
    .SpeciesFuelCoefficients = NULL,
    .HardwoodMaximum = NULL,
    .DeadFirMaxAge = NULL,
    .FuelTypes = NULL,
    .EcoregionTable = NULL,
    .DisturbanceConversionTable = NULL,
    .MapFileNames = NULL,
    .PctConiferFileName = NULL,
    .PctDeadFirFileName = NULL
  ),
  active = list(
    #' @field SpeciesFuelCoefficients `data.frame`.
    SpeciesFuelCoefficients = function(value) {
      if (missing(value)) {
        return(private$.SpeciesFuelCoefficients)
      } else {
        private$.SpeciesFuelCoefficients <- .checkFuelCoefficients(value)
      }
    },

    #' @field HardwoodMaximum Integer, from 0 to 100.
    HardwoodMaximum = function(value) {
      if (missing(value)) {
        return(private$.HardwoodMaximum)
      } else {
        ## InputParameters.cs:51-60
        .checkValue(value, "HardwoodMaximum", 0, 100, whole = TRUE)
        private$.HardwoodMaximum <- as.integer(value)
      }
    },

    #' @field DeadFirMaxAge Integer, from 0 to 100. The duration of influence for the BDA
    #'   extension's dead conifer index.
    DeadFirMaxAge = function(value) {
      if (missing(value)) {
        return(private$.DeadFirMaxAge)
      } else {
        ## InputParameters.cs:63-73
        .checkValue(value, "DeadFirMaxAge", 0, 100, whole = TRUE)
        private$.DeadFirMaxAge <- value
      }
    },

    #' @field FuelTypes `data.frame`. See [prepFuelTypesTable()].
    FuelTypes = function(value) {
      if (missing(value)) {
        return(private$.FuelTypes)
      } else {
        stopifnot(
          is.data.frame(value),
          ncol(value) == 5,
          identical(colnames(value), c("FuelType", "BaseFuel", "AgeMin", "AgeMax", "Species"))
        )
        .checkFuelTypes(value)
        private$.FuelTypes <- value
      }
    },

    #' @field EcoregionTable `data.frame` of a fuel type and its ecoregion names,
    #'   separated by spaces, one row per fuel type; the columns are read by
    #'   position and named `FuelType` and `Ecoregion`.
    EcoregionTable = function(value) {
      if (missing(value)) {
        return(private$.EcoregionTable)
      } else {
        private$.EcoregionTable <- .checkFuelEcoregions(value)
      }
    },

    #' @field DisturbanceConversionTable `data.frame`.
    DisturbanceConversionTable = function(value) {
      if (missing(value)) {
        return(private$.DisturbanceConversionTable)
      } else {
        ## THREE fields, not four: the Dynamic Fuels user guide (2.8) gives the row as fuel
        ## type index, duration in years, and either a harvest prescription name or a
        ## `FireSeverityN` / `WindSeverityN` keyword. The four-column form came from reading
        ## the written header's "Fuel Type" as two columns, and survived because the table was
        ## only ever empty -- the first project to populate it could not write a config at all.
        stopifnot(
          is.data.frame(value),
          ncol(value) == 3,
          identical(colnames(value), c("Fuel", "Duration", "Prescription"))
        )
        .checkConversionTable(value)
        private$.DisturbanceConversionTable <- value
      }
    },

    #' @field MapFileNames Character. File pattern for writing outputs to disk;
    #'   must contain the literal `{timestep}` placeholder (the only variable
    #'   the upstream Dynamic Fuels `MapNames` parser knows -- see `MapFileNames.cs`).
    MapFileNames = function(value) {
      if (missing(value)) {
        return(private$.MapFileNames)
      } else {
        stopifnot(
          "MapFileNames must contain the literal `{timestep}` placeholder." = is.character(value) &&
            grepl("{timestep}", value, fixed = TRUE)
        )
        private$.MapFileNames <- value
      }
    },

    #' @field PctConiferFileName Character. File pattern for writing outputs to disk;
    #'   must contain the literal `{timestep}` placeholder.
    PctConiferFileName = function(value) {
      if (missing(value)) {
        return(private$.PctConiferFileName)
      } else {
        stopifnot(
          "PctConiferFileName must contain the literal `{timestep}` placeholder." = is.character(
            value
          ) &&
            grepl("{timestep}", value, fixed = TRUE)
        )
        private$.PctConiferFileName <- value
      }
    },

    #' @field PctDeadFirFileName Character. File pattern for writing outputs to disk;
    #'   must contain the literal `{timestep}` placeholder.
    PctDeadFirFileName = function(value) {
      if (missing(value)) {
        return(private$.PctDeadFirFileName)
      } else {
        stopifnot(
          "PctDeadFirFileName must contain the literal `{timestep}` placeholder." = is.character(
            value
          ) &&
            grepl("{timestep}", value, fixed = TRUE)
        )
        private$.PctDeadFirFileName <- value
      }
    }
  )
)

#' Specify Dynamic Fuel Extension's Species Fuel Coefficients
#'
#' @param df data.frame corresponding to Species Fuel Coefficients
#'
#' @template return_insert
#'
#' @family Dynamic Fuels helpers
#'
insertSpeciesFuelCoefficients <- function(df) {
  c(
    glue::glue(">> Species    Fuel"),
    glue::glue(">>            Coefficient"),
    glue::glue(">> -------    -----------"),
    .landisTableLines(df, subject = "species fuel coefficients"),
    glue::glue("") ## add blank line after each item group
  )
}

#' Create Dynamic Fire Extension's Fuel Types Table
#'
#' Assign fuel types to one of the Canadian Fire Behavior Prediction System fuel types.
#'
#' @returns data.frame for use with [insertFuelTypesTable()]
#'
#' @references
#' Natural Resources Canada. 2019. Fire Behavior Prediction System Fuel Type Descriptions.
#'   <https://cwfis.cfs.nrcan.gc.ca/background/fueltypes/c1>
#'
#' @family Dynamic Fuels helpers
#'
#' @export
prepFuelTypesTable <- function() {
  df <- data.frame(
    FuelType = integer(0),
    BaseFuel = character(0),
    AgeMin = integer(0),
    AgeMax = integer(0),
    Species = character(0)
  )

  return(df)
}

#' Specify Dynamic Fuel Extension's Fuel Types Table
#'
#' @param df data.frame corresponding to `FuelTypesTable`, with columns:
#'   `FuelType` (int), `BaseFuel` (char), `AgeMin` (int), `AgeMax` (int), `Species` (char).
#'
#' @template return_insert
#'
#' @family Dynamic Fuels helpers
#'
insertFuelTypesTable <- function(df) {
  ## Iterate row-wise rather than via apply(): the Species column is a
  ## list-column whose entries are character vectors, and apply() coerces
  ## them via `as.character(list(...))`, producing literal "list(\"sp\")"
  ## tokens that the LANDIS-II parser rejects.
  rows <- vapply(
    seq_len(nrow(df)),
    function(i) {
      paste(
        df$FuelType[i],
        df$BaseFuel[i],
        glue::glue("{df$AgeMin[i]} to {df$AgeMax[i]}"),
        glue::glue_collapse(unlist(df$Species[i]), sep = "  "),
        sep = "    "
      )
    },
    character(1)
  )

  c(
    glue::glue("FuelTypes"),
    glue::glue(">> Fuel Type    Base Fuel    Age Range    Species"),
    glue::glue(">> ---------    ---------    ---------    ----------------"),
    rows,
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify Dynamic Fuel Extension's Ecoregion Table
#'
#' @param df data.frame corresponding to `EcoregionTable`, with columns:
#'   `FuelType` (int) and `Ecoregion` (char).
#'
#' @template return_insert
#'
#' @family Dynamic Fuels helpers
#'
insertEcoregionTable <- function(df) {
  c(
    glue::glue("EcoregionTable"),
    glue::glue(">> Fuel Type    Ecoregion"),
    glue::glue(">> ---------    ---------"),
    .landisTableLines(df, ints = "FuelType", subject = "EcoregionTable"),
    glue::glue("") ## add blank line after each item group
  )
}

#' Create Dynamic Fire Extension's Disturbance Conversion Table
#'
#' @returns data.frame for use with [insertDisturbanceConversionTable()]
#'
#' @family Dynamic Fuels helpers
#'
#' @export
prepDisturbanceConversionTable <- function() {
  ## `Fuel`, not `FuelType`: the column names DynamicFuels$DisturbanceConversionTable accepts
  df <- data.frame(Fuel = integer(0), Duration = integer(0), Prescription = character(0))

  return(df)
}

#' Specify Dynamic Fuel Extension's Disturbance Conversion Table
#'
#' @param df data.frame corresponding to `DisturbanceConversionTable`, with columns:
#'   `Fuel` (int, the fuel type index), `Duration` (int, years) and `Prescription` (char, a
#'   harvest prescription name or a `FireSeverityN` / `WindSeverityN` keyword).
#'
#' @template return_insert
#'
#' @family Dynamic Fuels helpers
#'
insertDisturbanceConversionTable <- function(df) {
  c(
    glue::glue("DisturbanceConversionTable"),
    glue::glue(">> Fuel Type    Duration    Prescription"),
    glue::glue(">> ---------    --------    ------------"),
    .landisTableLines(df, ints = c("Fuel", "Duration"), subject = "DisturbanceConversionTable"),
    glue::glue("") ## add blank line after each item group
  )
}

## The checks below follow Extension-Dynamic-Biomass-Fuels@3a45afa: InputParametersParser.cs,
## FuelType.cs and DisturbanceType.cs. Each stops with every problem in its table at once.

## The whitespace-separated names in each cell of `x`, a character column or a list column of
## character vectors.
.fuelTokens <- function(x) {
  lapply(x, function(v) {
    v <- unlist(strsplit(as.character(unlist(v)), "[[:space:]]+"))
    v[!is.na(v) & nzchar(v)]
  })
}

## Species fuel coefficients (InputParametersParser.cs:45-65): a species, one word as ReadValue
## reads it and once each, then a number.
.checkFuelCoefficients <- function(df) {
  stopifnot(is.data.frame(df))
  if (ncol(df) != 2L) {
    stop(
      "SpeciesFuelCoefficients must have 2 columns: species, then fuel coefficient",
      call. = FALSE
    )
  }
  nm <- names(df)
  rows <- paste("row", seq_len(nrow(df)))
  sp <- trimws(as.character(df[[1L]]))
  coef <- suppressWarnings(as.numeric(as.character(df[[2L]])))
  probs <- .landisProblems()
  probs$add(is.na(sp) | !nzchar(sp), paste(nm[[1L]], "must name a species"), rows)
  probs$add(grepl("[[:space:]]", sp), paste(nm[[1L]], "must be one word"), rows, sp)
  probs$add(!is.na(sp) & duplicated(sp), paste(nm[[1L]], "listed twice"), sp)
  probs$add(is.na(coef), paste(nm[[2L]], "must be a number"), rows, as.character(df[[2L]]))
  probs$stop_if_any("SpeciesFuelCoefficients")
  df
}

## FuelTypes rows (InputParametersParser.cs:87-159; FuelType.cs:37-82): the index once each and
## from 1 to 99, since CalcFuelType sums into `new double[100]` by index and 100 stops the run at the
## first time step (PlugIn.cs:160-192); a base fuel, case-sensitive (:324-340); whole ages with
## 0 <= AgeMin <= AgeMax; and one or more species, each once, a leading `-` marking a negative
## multiplier.
.checkFuelTypes <- function(df) {
  rows <- paste("row", seq_len(nrow(df)))
  id <- paste("FuelType", df$FuelType)
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  ft <- num(df$FuelType)
  lo <- num(df$AgeMin)
  hi <- num(df$AgeMax)
  probs <- .landisProblems()
  ok <- !is.na(ft) & ft == round(ft) & ft >= 1 & ft <= 99
  probs$add(!ok, "FuelType must be a whole number from 1 to 99", rows, as.character(df$FuelType))
  probs$add(ok & duplicated(ft), "FuelType listed twice", ft)
  base <- c("Conifer", "ConiferPlantation", "Deciduous", "Open", "NoFuel", "Slash")
  probs$add(
    !df$BaseFuel %in% base,
    paste("BaseFuel must be one of", paste(base, collapse = ", ")),
    id,
    as.character(df$BaseFuel)
  )
  okLo <- !is.na(lo) & lo == round(lo) & lo >= 0
  probs$add(!okLo, "AgeMin must be a whole number of 0 or more", id, as.character(df$AgeMin))
  probs$add(
    is.na(hi) | hi != round(hi) | hi < 0 | (okLo & hi < lo),
    "AgeMax must be a whole number no less than AgeMin",
    id,
    paste(df$AgeMin, "to", df$AgeMax)
  )
  sp <- .fuelTokens(df$Species)
  name <- lapply(sp, function(x) sub("^-", "", x))
  probs$add(lengths(sp) == 0L, "Species must list at least one species", id)
  probs$add(
    vapply(name, function(x) any(!nzchar(x)), logical(1)),
    "Species must name a species after \"-\"",
    id
  )
  dup <- vapply(name, function(x) paste(unique(x[nzchar(x) & duplicated(x)]), collapse = " "), "")
  probs$add(nzchar(dup), "Species listed twice in a row", id, dup)
  probs$stop_if_any("FuelTypes")
  invisible(df)
}

## EcoregionTable rows (InputParametersParser.cs:163-206): a fuel type, then its ecoregions, each
## once. A fuel type in a second row replaces the first, since GetFuelType returns before its check
## for repeats (:358-381), so that stops here. The columns are read by position and renamed, and
## the ecoregions are written as one space-separated string.
.checkFuelEcoregions <- function(df) {
  stopifnot(is.data.frame(df))
  if (ncol(df) != 2L) {
    stop("EcoregionTable must have 2 columns: fuel type, then ecoregion names", call. = FALSE)
  }
  names(df) <- c("FuelType", "Ecoregion")
  rows <- paste("row", seq_len(nrow(df)))
  id <- paste("FuelType", df$FuelType)
  ft <- suppressWarnings(as.numeric(as.character(df$FuelType)))
  eco <- .fuelTokens(df$Ecoregion)
  probs <- .landisProblems()
  ok <- !is.na(ft) & ft == round(ft) & ft >= 1 & ft <= 99
  probs$add(!ok, "FuelType must be a whole number from 1 to 99", rows, as.character(df$FuelType))
  probs$add(
    ok & duplicated(ft),
    paste0(
      "FuelType listed twice (Dynamic Fuels keeps only the last row; list its ecoregions in one ",
      "row, separated by spaces)"
    ),
    ft
  )
  probs$add(lengths(eco) == 0L, "Ecoregion must name at least one ecoregion", id)
  dup <- vapply(eco, function(x) paste(unique(x[duplicated(x)]), collapse = " "), "")
  probs$add(nzchar(dup), "Ecoregion listed twice in a row", id, dup)
  probs$stop_if_any("EcoregionTable")
  df$Ecoregion <- vapply(eco, paste, "", collapse = " ")
  df
}

## DisturbanceConversionTable rows (InputParametersParser.cs:212-253; DisturbanceType.cs:37-55): a
## fuel type from 2 to 100, a duration of 1 or more years, and one or more prescriptions.
.checkConversionTable <- function(df) {
  rows <- paste("row", seq_len(nrow(df)))
  fuel <- suppressWarnings(as.numeric(as.character(df$Fuel)))
  dur <- suppressWarnings(as.numeric(as.character(df$Duration)))
  probs <- .landisProblems()
  probs$add(
    is.na(fuel) | fuel != round(fuel) | fuel < 2 | fuel > 100,
    "Fuel must be a whole number from 2 to 100",
    rows,
    as.character(df$Fuel)
  )
  probs$add(
    is.na(dur) | dur != round(dur) | dur < 1,
    "Duration must be a whole number of 1 or more",
    rows,
    as.character(df$Duration)
  )
  probs$add(
    lengths(.fuelTokens(df$Prescription)) == 0L,
    "Prescription must name a prescription or severity",
    rows
  )
  probs$stop_if_any("DisturbanceConversionTable")
  invisible(df)
}
