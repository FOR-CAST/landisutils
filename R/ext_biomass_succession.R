#' Biomass Succession Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Biomass Succession v7 Extension User Guide
#' <https://github.com/LANDIS-II-Foundation/Extension-Biomass-Succession/blob/master/docs/LANDIS-II%20Biomass%20Succession%20v7%20User%20Guide.pdf>
#'
#' @seealso
#' Helpers that prepare inputs for this extension:
#' [prepMinRelativeBiomass()],
#' [prepEcoregionParameters()],
#' [prepSpeciesEcoregionDataFile()],
#' [prepFireReductionParameters()],
#' [prepHarvestReductionParameters()].
#' Shared scenario inputs:
#' [prepClimateConfig()],
#' [prepInitialCommunities()],
#' [prepSpeciesData()].
#'
#' @family Biomass Succession helpers
#'
#' @export
BiomassSuccession <- R6Class(
  "BiomassSuccession",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer.
    #' @template param_SeedingAlgorithm
    #' @param InitialCommunitiesFiles Character. Relative file paths.
    #' @param ClimateConfigFile Character. Relative file path.
    #' @param CalibrateMode Logical, or character indicating "yes" or "no".
    #' @param SpinupCohorts Logical, or character indicating "yes" or "no".
    #' @param SpinupMortalityFraction Real.
    #' @param MinRelativeBiomass `data.frame`.
    #' @param SufficientLight `data.frame`.
    #' @param SpeciesDataFile Character. Relative file path.
    #' @param EcoregionParameters `data.frame`.
    #' @param SpeciesEcoregionDataFile Character. Relative file path.
    #' @param FireReductionParameters `data.frame`.
    #' @param HarvestReductionParameters `data.frame`. `NULL` writes the keyword
    #'   with no rows, which the parser accepts.
    initialize = function(
      path = NULL,
      Timestep = 10L,
      SeedingAlgorithm = NULL,
      InitialCommunitiesFiles = NULL,
      ClimateConfigFile = NULL,
      CalibrateMode = NULL,
      SpinupCohorts = NULL,
      SpinupMortalityFraction = NULL,
      MinRelativeBiomass = NULL,
      SufficientLight = NULL,
      SpeciesDataFile = NULL,
      EcoregionParameters = NULL,
      SpeciesEcoregionDataFile = NULL,
      FireReductionParameters = NULL,
      HarvestReductionParameters = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      private$.LandisData <- "Biomass Succession"
      self$Timestep <- Timestep

      self$type <- "succession"
      self$path <- path
      self$files <- "biomass-succession.txt" ## file won't exist yet

      ## additional fields for this extension
      self$SeedingAlgorithm <- SeedingAlgorithm %||% "WardSeedDispersal"
      self$InitialCommunitiesFiles <- InitialCommunitiesFiles
      self$ClimateConfigFile <- ClimateConfigFile
      self$CalibrateMode <- CalibrateMode %||% FALSE
      self$SpinupCohorts <- SpinupCohorts
      self$SpinupMortalityFraction <- SpinupMortalityFraction
      self$MinRelativeBiomass <- MinRelativeBiomass
      self$SufficientLight <- SufficientLight
      self$SpeciesDataFile <- SpeciesDataFile
      self$EcoregionParameters <- EcoregionParameters
      self$SpeciesEcoregionDataFile <- SpeciesEcoregionDataFile
      self$FireReductionParameters <- FireReductionParameters
      self$HarvestReductionParameters <- HarvestReductionParameters
    },

    #' @description Write extension inputs to disk
    write = function() {
      ## Every one of these is required, in this order (InputParameterParser.cs:76-86, :111, :145,
      ## :209-210, :227, :251-252, :285, :325); a NULL would be written as an empty line, and the
      ## parser would fail at the next keyword.
      required <- c(
        "InitialCommunitiesFiles",
        "ClimateConfigFile",
        "MinRelativeBiomass",
        "SufficientLight",
        "SpeciesDataFile",
        "EcoregionParameters",
        "SpeciesEcoregionDataFile",
        "FireReductionParameters"
      )
      unset <- required[vapply(required, \(f) is.null(self[[f]]), logical(1))]
      if (length(unset) > 0L) {
        stop(
          "BiomassSuccession$write(): required inputs not set: ",
          paste(unset, collapse = ", "),
          call. = FALSE
        )
      }
      if (length(self$InitialCommunitiesFiles) != 2L || anyNA(self$InitialCommunitiesFiles)) {
        stop(
          "BiomassSuccession$write(): InitialCommunitiesFiles needs two files, ",
          "the initial communities CSV and its map; got ",
          paste(self$InitialCommunitiesFiles, collapse = ", "),
          call. = FALSE
        )
      }

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertValue("SeedingAlgorithm", self$SeedingAlgorithm),
          insertInitialCommunities(self$InitialCommunitiesFiles), ## TODO
          insertFile("ClimateConfigFile", self$ClimateConfigFile),
          insertValue("CalibrateMode", self$CalibrateMode),
          ## SpinupCohorts and SpinupMortalityFraction are optional (InputParameterParser.cs:96-106)
          ## and the Core8 test input leaves them out, so they are written only when set.
          if (!is.null(self$SpinupCohorts)) insertValue("SpinupCohorts", self$SpinupCohorts),
          if (!is.null(self$SpinupMortalityFraction)) {
            insertValue("SpinupMortalityFraction", self$SpinupMortalityFraction)
          },
          insertMinRelativeBiomass(self$MinRelativeBiomass),
          insertSufficientLight(self$SufficientLight),
          insertSpeciesDataFile(self$SpeciesDataFile, core = FALSE),
          insertEcoregionParameters(self$EcoregionParameters),
          insertSpeciesEcoregionDataFile(self$SpeciesEcoregionDataFile),
          insertFireReductionParameters(self$FireReductionParameters),
          insertHarvestReductionParameters(self$HarvestReductionParameters)
        ),
        file.path(self$path, self$files[1])
      )

      self$add_file(self$ClimateConfigFile)
      self$add_file(self$InitialCommunitiesFiles)
      self$add_file(self$SpeciesDataFile)
      self$add_file(self$SpeciesEcoregionDataFile)

      return(invisible(self))
    }
  ),

  private = list(
    .SeedingAlgorithm = NULL,
    .InitialCommunitiesFiles = NULL,
    .ClimateConfigFile = NULL,
    .CalibrateMode = NULL,
    .SpinupCohorts = NULL,
    .SpinupMortalityFraction = NULL,
    .MinRelativeBiomass = NULL,
    .SufficientLight = NULL,
    .SpeciesDataFile = NULL,
    .EcoregionParameters = NULL,
    .SpeciesEcoregionDataFile = NULL,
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

    #' @field InitialCommunitiesFiles Character. Relative file paths.
    InitialCommunitiesFiles = function(value) {
      if (missing(value)) {
        return(private$.InitialCommunitiesFiles)
      } else {
        private$.InitialCommunitiesFiles <- .relPath(value, self$path)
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

    #' @field CalibrateMode Logical, or character indicating "yes" or "no".
    CalibrateMode = function(value) {
      if (missing(value)) {
        return(private$.CalibrateMode)
      } else {
        private$.CalibrateMode <- yesno(value)
      }
    },

    #' @field SpinupCohorts Logical, or character indicating "yes" or "no". Optional (NULL = omit).
    SpinupCohorts = function(value) {
      if (missing(value)) {
        return(private$.SpinupCohorts)
      } else {
        private$.SpinupCohorts <- if (is.null(value)) NULL else yesno(value)
      }
    },

    #' @field SpinupMortalityFraction Real. Optional (NULL = omit).
    SpinupMortalityFraction = function(value) {
      if (missing(value)) {
        return(private$.SpinupMortalityFraction)
      } else if (is.null(value)) {
        private$.SpinupMortalityFraction <- NULL
      } else {
        stopifnot(value >= 0.0, value <= 0.5)
        private$.SpinupMortalityFraction <- value
      }
    },

    #' @field MinRelativeBiomass `data.frame`.
    MinRelativeBiomass = function(value) {
      if (missing(value)) {
        return(private$.MinRelativeBiomass)
      } else {
        private$.MinRelativeBiomass <- value
      }
    },

    #' @field SufficientLight `data.frame`.
    SufficientLight = function(value) {
      if (missing(value)) {
        return(private$.SufficientLight)
      } else {
        private$.SufficientLight <- value
      }
    },

    #' @field SpeciesDataFile Character. Relative file path.
    SpeciesDataFile = function(value) {
      if (missing(value)) {
        return(private$.SpeciesDataFile)
      } else {
        private$.SpeciesDataFile <- .relPath(value, self$path)
      }
    },

    #' @field EcoregionParameters `data.frame`.
    EcoregionParameters = function(value) {
      if (missing(value)) {
        return(private$.EcoregionParameters)
      } else {
        private$.EcoregionParameters <- value
      }
    },

    #' @field SpeciesEcoregionDataFile Character. Relative file path.
    SpeciesEcoregionDataFile = function(value) {
      if (missing(value)) {
        return(private$.SpeciesEcoregionDataFile)
      } else {
        private$.SpeciesEcoregionDataFile <- .relPath(value, self$path)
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

    #' @field HarvestReductionParameters `data.frame`, or `NULL` for no rows.
    HarvestReductionParameters = function(value) {
      if (missing(value)) {
        return(private$.HarvestReductionParameters)
      } else {
        private$.HarvestReductionParameters <- value
      }
    }
  )
)

#' Prepare Biomass Succession Extension `MinRelativeBiomass` Table
#'
#' @param df data.frame corresponding to `MinRelativeBiomass` table
#'
#' @returns data.frame
#'
#' @family Biomass Succession helpers
#'
#' @export
prepMinRelativeBiomass <- function(df = NULL) {
  stopifnot(!is.null(df))

  if (!identical(colnames(df), c("ecoregionGroup", "X1", "X2", "X3", "X4", "X5"))) {
    stop(
      "prepMinRelativeBiomass(): `df` must have columns ",
      "ecoregionGroup, X1, X2, X3, X4, X5 (one row per ecoregion); got: ",
      paste(colnames(df), collapse = ", "),
      call. = FALSE
    )
  }

  erg <- as.character(df$ecoregionGroup)

  ## NOT apply(): on a SINGLE-ecoregion landscape `df` has one row and apply() drops its result to a
  ## named vector, so the cbind() below recycles the one ecoregion code across the five shade classes
  ## instead of binding a column to a matrix. The written table then declares the same ecoregion five
  ## times and carries a single shade row, and LANDIS-II aborts loading Biomass Succession with
  ## "The ecoregion N appears more than once". Single-ecoregion landscapes are rare in production but
  ## are exactly what a growth-curve calibration builds.
  ## values are percents; the `%` symbol is required by LANDIS-II
  vals <- as.matrix(df[, -1L, drop = FALSE]) * 100
  stopifnot(vals >= 0, vals <= 100)
  mrb <- matrix(paste0(vals, "%"), nrow = nrow(vals), ncol = ncol(vals), dimnames = dimnames(vals))

  out <- cbind(erg, mrb) |> t() |> data.frame()
  ## Prepend a leading label column. insertMinRelativeBiomass() formats this table via
  ## .collapseRow(df, i) = df[i, -1], which DROPS the first column (the ShadeClass/label slot, since
  ## the shade-class prefixes 1..5 are hard-coded in the output). Without a label column here, that
  ## drop would silently remove the FIRST ECOREGION from the header and every shade row.
  cbind(rowlabel = rownames(out), out)
}

#' Specify Biomass Succession Extension `MinRelativeBiomass` Table
#'
#' @param df data.frame corresponding to `MinRelativeBiomass` table
#'
#' @template return_insert
#'
#' @family Biomass Succession helpers
#'
insertMinRelativeBiomass <- function(df = NULL) {
  stopifnot(!is.null(df), is(df, "data.frame"))
  .checkMinRelativeBiomass(df)

  # MinRelativeBiomass
  # >> Shade
  # >> Class Ecoregions
  # >> ----- ------------
  #          eco1 eco2
  #        1 25% 20%
  #        2 35% 30%
  #        3 45% 40%
  #        4 60% 50%
  #        5 95% 80%

  ## Drop the leading `ShadeClass` column: row 1 carries the ecoregion labels
  ## and rows 2-6 carry the percent-biomass values per ecoregion. The shade
  ## class label (1..5) is hard-coded as the row prefix in the output, so the
  ## column itself must not appear in the joined values.
  c(
    glue::glue("MinRelativeBiomass"),
    glue::glue(">> Shade Class    Ecoregions"),
    glue::glue(">> -----------    ------------------------"),
    paste0("                  ", .collapseRow(df, 1)),
    paste0("   1              ", .collapseRow(df, 2)),
    paste0("   2              ", .collapseRow(df, 3)),
    paste0("   3              ", .collapseRow(df, 4)),
    paste0("   4              ", .collapseRow(df, 5)),
    paste0("   5              ", .collapseRow(df, 6)),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify Biomass Succession Extension `SufficientLight` Table
#'
#' @param df data.frame corresponding to the `SufficientLight` table
#'
#' @template return_insert
#'
#' @family Biomass Succession helpers
#'
insertSufficientLight <- function(df) {
  ## Per-cell formatter: `vapply` walks columns one at a time, so each `x` is
  ## a length-1 vector — safe to pass through `as.numeric()` without the
  ## tibble-row pitfall (`format(<tibble>, ...)` would print the tibble).
  fmt <- function(x) format(as.numeric(x), nsmall = 2)
  .checkSufficientLight(df)
  c(
    glue::glue("SufficientLight"),
    glue::glue(">> Shade Class  Probability by Actual Shade"),
    glue::glue(">> -----------  ----------------------------------"),
    glue::glue(">>              0     1     2     3     4     5"),
    paste0("   1            ", .collapseRow(df, 1, fmt = fmt)),
    paste0("   2            ", .collapseRow(df, 2, fmt = fmt)),
    paste0("   3            ", .collapseRow(df, 3, fmt = fmt)),
    paste0("   4            ", .collapseRow(df, 4, fmt = fmt)),
    paste0("   5            ", .collapseRow(df, 5, fmt = fmt)),
    glue::glue("") ## add blank line after each item group
  )
}

#' Create Ecoregion Parameters Table
#'
#' @param df data.frame corresponding to the ecoregion parameters table
#'
#' @returns data.frame
#'
#' @family Biomass Succession helpers
#'
#' @export
prepEcoregionParameters <- function(df) {
  ## sum by year, then take the mean annual total (as integer)
  df <- dplyr::group_by(df, Year) |>
    dplyr::summarise_if(is.numeric, sum) |>
    dplyr::mutate(Month = NULL) |>
    dplyr::ungroup() |>
    dplyr::summarise_all(mean) |>
    round(0) |>
    dplyr::mutate(Year = NULL) |>
    tidyr::pivot_longer(cols = everything(), names_to = "Ecoregions", values_to = "AET")

  return(df)
}

#' Specify `EcoregionParameters` table
#'
#' @param df data.frame
#'
#' @template return_insert
#'
#' @family Biomass Succession helpers
#'
insertEcoregionParameters <- function(df) {
  .checkBiomassEcoregionParameters(df)
  c(
    glue::glue("EcoregionParameters"),
    glue::glue(">>    AET (mm)"),
    paste0(trimws(as.character(df[[1]])), "  ", as.integer(df[[2]])),
    glue::glue("") ## add blank line after each item group
  )
}

#' Create Species Ecoregion Data File
#'
#' Writes the species-ecoregion table Biomass Succession reads: `Year`,
#' `EcoregionName`, `SpeciesCode`, `ProbEstablish`, `ProbMortality`, `ANPPmax`
#' and `BiomassMax`. It stops on a missing value, a probability outside 0 to 1,
#' a negative maximum, a table with no rows for year 0, or a species listed
#' twice for one year and ecoregion. A pair with no row would get no
#' establishment or growth, with no error from LANDIS-II. `ANPPmax` and
#' `BiomassMax` are rounded to whole numbers, as LANDIS-II reads them.
#'
#' @param df data.frame
#'
#' @template param_path
#'
#' @template return_file
#'
#' @family Biomass Succession helpers
#'
#' @export
prepSpeciesEcoregionDataFile <- function(df, path) {
  df <- df |>
    dplyr::mutate(
      ecoregionGroup = as.character(ecoregionGroup),
      ProbMortality = 0.0, ## TODO: this is missing???
      year = as.integer(year)
    ) |>
    dplyr::select(
      ## re-order columns while renaming them; only these are read
      Year = year,
      EcoregionName = ecoregionGroup,
      SpeciesCode = speciesCode,
      ProbEstablish = establishprob,
      ProbMortality,
      ANPPmax = maxANPP,
      BiomassMax = maxB
    ) |>
    as.data.frame() |>
    .checkSpeciesEcoregionData()

  file <- file.path(path, "species-ecoregion.csv") ## TODO
  ## quote only the two name columns: the probabilities are text now (see .as_landis_double())
  write.csv(df, file, row.names = FALSE, quote = 2:3)

  return(file)
}

#' Specify `SpeciesEcoregionData` File
#'
#' @template param_file
#'
#' @template return_insert
#'
#' @family Biomass Succession helpers
#'
insertSpeciesEcoregionDataFile <- function(file) {
  insertFile("SpeciesEcoregionDataFile", file)
}

#' Prepare Biomass Succession Extension `FireReductionParameters` Table
#'
#' @param df `data.frame` with columns `FireSeverity`, `WoodReduction`, and `LitterReduction`.
#'
#' @returns data.frame
#'
#' @family Biomass Succession helpers
#'
#' @export
prepFireReductionParameters <- function(df = NULL) {
  if (is.null(df)) {
    df <- data.table(
      FireSeverity = 1L:5L,
      ## TODO: need WoodReduction and LitterReduction from data
      WoodReduction = c(0.00, 0.00, 0.00, 0.00, 0.00), ## [0, 1]
      LitterReduction = c(0.00, 0.25, 0.50, 0.75, 1.00) ## [0, 1]
    )
  } else {
    df <- as.data.table(df)
  }

  df[, FireSeverity := as.integer(FireSeverity)]
  stopifnot(
    all(df[["WoodReduction"]] >= 0.0),
    all(df[["WoodReduction"]] <= 1.0),
    all(df[["LitterReduction"]] >= 0.0),
    all(df[["LitterReduction"]] <= 1.0)
  )

  return(as.data.frame(df))
}

#' Specify Biomass Succession Extension `FireReductionParameters` Table
#'
#' @param df data.frame
#'
#' @template return_insert
#'
#' @family Biomass Succession helpers
#'
insertFireReductionParameters <- function(df) {
  .checkBiomassFireReductions(df)
  c(
    glue::glue("FireReductionParameters"),
    glue::glue(">>  Severity    WoodLitter    Litter"),
    glue::glue(">>  Fire        Reduction     Reduction"),
    apply(df, 1, function(x) {
      glue::glue_collapse(x, sep = "  ")
    }),
    glue::glue("") ## add blank line after each item group
  )
}

#' Prepare Biomass Succession Extension `HarvestReductionParameters` Table
#'
#' @param df data.frame
#'
#' @returns data.frame
#'
#' @family Biomass Succession helpers
#'
#' @export
prepHarvestReductionParameters <- function(df = NULL) {
  if (is.null(df)) {
    ## TODO: need defaults from data rather than landis test file
    df <- data.table(
      PrescriptionName = c("MaxAgeClearcut", "PatchCutting"),
      DeadWoodReduction = c(0.5, 1.0),
      DeadLitterReduction = c(0.15, 1.0),
      CohortWoodRemoval = c(0.8, 1.0),
      CohortLeafRemoval = c(0.0, 0.0)
    )
  } else {
    df <- as.data.table(df)
  }

  ## enforce typing and bounds
  stopifnot(
    all(df[["DeadWoodReduction"]] >= 0.0),
    all(df[["DeadWoodReduction"]] <= 1.0),
    all(df[["DeadLitterReduction"]] >= 0.0),
    all(df[["DeadLitterReduction"]] <= 1.0),
    all(df[["CohortWoodRemoval"]] >= 0.0),
    all(df[["CohortWoodRemoval"]] <= 1.0),
    all(df[["CohortLeafRemoval"]] >= 0.0),
    all(df[["CohortLeafRemoval"]] <= 1.0)
  )

  return(as.data.frame(df))
}

#' Specify Biomass Succession Extension `HarvestReductionParameters` Table
#'
#' @param df data.frame, or `NULL` to write the keyword with no rows, which the
#'   parser accepts.
#'
#' @template return_insert
#'
#' @family Biomass Succession helpers
#'
insertHarvestReductionParameters <- function(df) {
  .checkBiomassHarvestReductions(df)
  c(
    glue::glue("HarvestReductionParameters"),
    glue::glue(">>      Name    DeadWood    DeadLitter    Cohort        Cohort"),
    glue::glue(">>              Reduction   Reduction     WoodRemoval   LeafRemoval"),
    if (!is.null(df)) {
      apply(df, 1, function(x) {
        glue::glue_collapse(x, sep = "      ")
      })
    },
    glue::glue("") ## add blank line after each item group
  )
}

## The checks below follow Extension-Biomass-Succession@7802869 (src/utility/InputParameterParser.cs
## and InputParameters.cs, unless noted). Each stops with every problem in the table at once.

## MinRelativeBiomass (InputParameterParser.cs:111-139, :410-440; InputParameters.cs:186-197): a row
## of ecoregion names, each once, then shade classes 1 to 5, each value a Percentage, which must end
## in "%" (Library-Utilities 1293ebe, src/Percentage.cs), from 0% to 100%. `df` is laid out as
## prepMinRelativeBiomass() returns it: a label column, then the ecoregion row and 5 shade rows.
.checkMinRelativeBiomass <- function(df) {
  if (nrow(df) != 6L || ncol(df) < 2L) {
    stop(
      "MinRelativeBiomass table needs an ecoregion row and 5 shade-class rows after a label ",
      "column; got ",
      nrow(df),
      " rows and ",
      ncol(df),
      " columns",
      call. = FALSE
    )
  }
  eco <- trimws(vapply(df[1, -1, drop = FALSE], \(x) as.character(x), ""))
  vals <- matrix(trimws(as.character(unlist(df[2:6, -1, drop = FALSE]))), nrow = 5L)
  num <- suppressWarnings(as.numeric(sub("%$", "", vals)))
  ok <- grepl("%$", vals) & !is.na(num) & num >= 0 & num <= 100

  probs <- .landisProblems()
  probs$add(is.na(eco) | !nzchar(eco), "ecoregion names must not be blank", seq_along(eco))
  probs$add(duplicated(eco) & !is.na(eco), "ecoregion named twice", eco)
  probs$add(
    !ok,
    "values must end in % and lie from 0% to 100%",
    paste("class", row(vals), eco[col(vals)]),
    vals
  )
  probs$stop_if_any("MinRelativeBiomass table")
}

## SufficientLight (InputParameterParser.cs:145-205; SufficientLight.cs:68-144): shade classes 1 to
## 5 in order, each with 6 probabilities (light levels 0 to 5) from 0 to 1. The writer labels the
## rows 1 to 5 itself, so the first column must already be 1 to 5 in that order. ForC Succession's
## LightEstablishmentTable is the same table (Extension-ForCS-Succession@ca3d760,
## src/utility/InputParameterParser.cs:331-363; src/SufficientLight.cs:77-126).
.checkSufficientLight <- function(df, table = "SufficientLight") {
  if (nrow(df) != 5L || ncol(df) != 7L) {
    stop(
      table,
      " table needs 5 rows (shade classes 1 to 5) and 7 columns (the class, then ",
      "probabilities for light levels 0 to 5); got ",
      nrow(df),
      " rows and ",
      ncol(df),
      " columns",
      call. = FALSE
    )
  }
  cls <- suppressWarnings(as.numeric(df[[1]]))
  p <- matrix(suppressWarnings(as.numeric(unlist(df[, 2:7]))), nrow = 5L)

  probs <- .landisProblems()
  probs$add(
    !isTRUE(all(cls == 1:5)),
    "shade classes must be 1 to 5 in order",
    paste(df[[1]], collapse = " ")
  )
  probs$add(
    is.na(p) | p < 0 | p > 1,
    "probabilities must be numbers from 0 to 1",
    paste0("class ", row(p), " light ", col(p) - 1L),
    as.character(p)
  )
  probs$stop_if_any(paste(table, "table"))
}

## EcoregionParameters (InputParameterParser.cs:226-249, :387-404; InputParameters.cs:398): an
## ecoregion name, used once, and AET, an integer from 0 to 10000; nothing else on the line.
.checkBiomassEcoregionParameters <- function(df) {
  if (ncol(df) != 2L) {
    stop(
      "EcoregionParameters table needs 2 columns, the ecoregion name and AET; got ",
      ncol(df),
      call. = FALSE
    )
  }
  eco <- trimws(as.character(df[[1]]))
  aet <- suppressWarnings(as.numeric(df[[2]]))

  probs <- .landisProblems()
  probs$add(is.na(eco) | !nzchar(eco), "ecoregion names must not be blank", seq_along(eco))
  probs$add(duplicated(eco) & !is.na(eco), "ecoregion named twice", eco)
  probs$add(
    is.na(aet) | aet != round(aet) | aet < 0 | aet > 10000,
    "AET must be a whole number from 0 to 10000",
    eco,
    as.character(df[[2]])
  )
  probs$stop_if_any("EcoregionParameters table")
}

## FireReductionParameters (InputParameterParser.cs:283-318; FireEffects.cs:25-38): a severity, an
## integer from 1 to 5, then the wood and litter reductions, each from 0 to 1, by position. A
## repeated severity silently replaces the earlier row.
.checkBiomassFireReductions <- function(df) {
  if (ncol(df) != 3L) {
    stop(
      "FireReductionParameters table needs 3 columns, the severity and the wood and litter ",
      "reductions; got ",
      ncol(df),
      call. = FALSE
    )
  }
  sev <- suppressWarnings(as.numeric(df[[1]]))
  red <- matrix(suppressWarnings(as.numeric(unlist(df[, 2:3]))), ncol = 2L)
  okSev <- !is.na(sev) & sev == round(sev) & sev >= 1 & sev <= 5

  probs <- .landisProblems()
  probs$add(!okSev, "severity must be a whole number from 1 to 5", as.character(df[[1]]))
  probs$add(okSev & duplicated(sev), "severity listed twice", sev)
  probs$add(
    is.na(red) | red < 0 | red > 1,
    "reductions must be numbers from 0 to 1",
    paste("severity", df[[1]][row(red)]),
    as.character(red)
  )
  probs$stop_if_any("FireReductionParameters table")
}

## HarvestReductionParameters (InputParameterParser.cs:323-358; HarvestEffects.cs:41-84): the
## keyword is always read, its rows are optional (NULL); each row a one-word prescription name,
## then dead wood and litter reductions and cohort wood and leaf removal, each from 0 to 1, by
## position.
.checkBiomassHarvestReductions <- function(df) {
  if (is.null(df)) {
    return(invisible(NULL))
  }
  if (ncol(df) != 5L) {
    stop(
      "HarvestReductionParameters table needs 5 columns, the prescription name, then dead wood ",
      "and litter reductions and cohort wood and leaf removal; got ",
      ncol(df),
      call. = FALSE
    )
  }
  nm <- as.character(df[[1]])
  v <- matrix(suppressWarnings(as.numeric(unlist(df[, 2:5]))), ncol = 4L)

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

## The species-ecoregion table (InputParameterParser.cs:251-282; SpeciesData.cs:53-88). A missing
## value stops here rather than being dropped: a species-ecoregion pair with no row gets zero
## establishment, growth and maximum biomass, with no error. Year 0 must be present, as the tables
## are first built for it (PlugIn.cs:90); a repeated row silently replaces the earlier one.
## Probabilities are written with a decimal point and ANPPmax and BiomassMax as whole numbers:
## CSVParser types a column from its first 5 rows, so a whole-number probability column becomes
## Int32 and a later fraction is rejected, and the maxima are read with Convert.ToInt32, which
## rounds as round() does.
.checkSpeciesEcoregionData <- function(df) {
  probs <- .landisProblems()
  rowId <- paste("row", seq_len(nrow(df)))
  miss <- is.na(df)
  probs$add(
    rowSums(miss) > 0L,
    "missing values",
    rowId,
    apply(miss, 1L, function(m) paste(names(df)[m], collapse = ", "))
  )
  for (col in c("ProbEstablish", "ProbMortality")) {
    probs$add(df[[col]] < 0 | df[[col]] > 1, paste(col, "must be from 0 to 1"), rowId, df[[col]])
  }
  for (col in c("ANPPmax", "BiomassMax")) {
    probs$add(df[[col]] < 0, paste(col, "must be 0 or more"), rowId, df[[col]])
  }
  probs$add(
    nrow(df) > 0L && !any(df$Year == 0, na.rm = TRUE),
    "no rows for Year 0, which Biomass Succession reads first; years given",
    paste(sort(unique(df$Year)), collapse = ", ")
  )
  key <- paste(df$Year, df$EcoregionName, df$SpeciesCode)
  probs$add(duplicated(key), "listed twice for one year and ecoregion", key)
  probs$stop_if_any("species-ecoregion data")

  df$ProbEstablish <- .as_landis_double(df$ProbEstablish)
  df$ProbMortality <- .as_landis_double(df$ProbMortality)
  df$ANPPmax <- as.integer(round(df$ANPPmax))
  df$BiomassMax <- as.integer(round(df$BiomassMax))
  df
}
