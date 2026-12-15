## Columns Biomass Succession declares as `double` (v7 User Guide 2.12.1-2.12.6). ShadeTolerance and
## FireTolerance are excluded deliberately: the extension types those as integers.
.biomass_double_cols <- c(
  "LeafLongevity",
  "WoodDecayRate",
  "MortalityCurve",
  "GrowthCurve",
  "LeafLignin"
)

## Format a numeric as text that always carries a decimal point.
##
## Biomass Succession parses species.csv into a .NET DataTable, and its CSVParser types each column
## from its first 5 data rows (CSVParser.cs). A whole number written bare -- `write.csv()` renders 0
## as "0" -- types the column Int32, and every later decimal in that column then aborts the run at
## extension load:
##
##   Couldn't store <0.1> in GrowthCurve Column.  Expected type is Int32.
##
## The values are legal; the file simply has to declare itself. A sweep whose first species happened
## to carry a fractional value ran fine while an otherwise identical sweep starting at 0 did not,
## which is how this surfaced.
##
## Appending ".0" rather than formatting to fixed digits keeps the exact value: 15 significant digits
## with trailing zeros dropped, so 0.062 stays 0.062 rather than becoming 0.0620000, and 0.123456789
## is not cut to 0.1234568.
.as_landis_double <- function(x) {
  if (!is.numeric(x)) {
    return(x)
  }
  s <- format(x, digits = 15, trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
  out <- ifelse(grepl(".", s, fixed = TRUE), s, paste0(s, ".0"))
  ifelse(is.na(x), NA_character_, out)
}

#' Species Data File
#'
#' @param df data.frame corresponding to the species data table
#'
#' @param type character, corresponding to one of the following types:
#'             - "core": generates core species data (`.txt`) file;
#'             - "fire": generates `.csv` version for use with fire extensions;
#'             - "succession": generates `.csv` version for use with succession extensions;
#'               its values are checked against the ranges Biomass Succession accepts;
#'
#' @template param_path
#'
#' @template param_filename
#'
#' @template return_file
#'
#' @seealso Used by succession extensions ([BiomassSuccession], [DGSSuccession],
#'   [ForCS], [NECNSuccession]) when `type = "core"` or `"succession"`, and by
#'   fire extensions ([OriginalFire], [SocialClimateFire]) when `type = "fire"`.
#'
#' @aliases prepSpecies_CSV_File prepSpeciesInputFile
#' @export
prepSpeciesData <- function(df = NULL, type = NULL, path = NULL, filename = NULL) {
  stopifnot(!is.null(df), !is.null(path), !is.null(type), type %in% c("core", "fire", "succession"))
  path <- .checkPath(path)

  SpeciesData <- df |>
    dplyr::select(
      ## drop these columns
      -dplyr::any_of(c(
        "Area",
        "hardsoft",
        "speciesCode",
        "mANPPproportion",
        "inflationFactor",
        "growthCurveSource"
      ))
    ) |>
    dplyr::rename(dplyr::any_of(c(
      SpeciesCode = "species",

      ## core parameters
      Longevity = "longevity",
      SexualMaturity = "sexualmature",
      SeedDispDistEff = "seeddistance_eff",
      SeedDispDistMax = "seeddistance_max",
      VegReprodProb = "resproutprob",
      SproutAgeMin = "resproutage_min",
      SproutAgeMax = "resproutage_max",
      PostFireRegen = "postfireregen",

      ## Succession parameters
      LeafLongevity = "leaflongevity",
      WoodDecayRate = "wooddecayrate",
      MortalityCurve = "mortalityshape",
      GrowthCurve = "growthcurve",
      LeafLignin = "leafLignin",
      ShadeTolerance = "shadetolerance",
      FireTolerance = "firetolerance" ## also used for fire
    )))
  ## before the tolerances are made integers, which would hide a fraction
  if (type == "succession") {
    .checkSuccessionSpecies(SpeciesData)
  } else if (type == "fire") {
    .checkFireSpecies(SpeciesData)
  }
  SpeciesData <- SpeciesData |>
    dplyr::mutate(dplyr::across(
      dplyr::any_of(c("ShadeTolerance", "FireTolerance")),
      .fns = as.integer
    ))

  if (type == "core") {
    SpeciesData <- SpeciesData |>
      dplyr::select(
        SpeciesCode,
        Longevity,
        SexualMaturity,
        SeedDispDistEff,
        SeedDispDistMax,
        VegReprodProb,
        SproutAgeMin,
        SproutAgeMax,
        PostFireRegen
      ) |>
      .coreSpeciesText()
    filename <- filename %||% "species-core.txt"
    file <- file.path(path, filename)
    writeLines(
      c(
        insertLandisData("Species"),
        glue::glue(">> {glue::glue_collapse(colnames(SpeciesData), sep = '  ')}"),
        glue::glue(">> {glue::glue_collapse(rep('----------  ', ncol(SpeciesData)))}"),
        paste0("   ", do.call(paste, c(unname(as.list(SpeciesData)), sep = "   "))),
        glue::glue("")
      ),
      file
    )
  } else if (type == "fire") {
    SpeciesData <- SpeciesData |>
      dplyr::select(dplyr::any_of(c(
        "SpeciesCode",
        "FireTolerance",
        "AgeDBH",
        "MaximumBarkThickness"
      )))
    filename <- filename %||% "species-fire.csv"
    file <- file.path(path, filename)
    ## the fire extensions' CSVParser types columns as the succession one does (see
    ## .as_landis_double()); only SpeciesCode is quoted
    SpeciesData <- dplyr::mutate(
      SpeciesData,
      dplyr::across(dplyr::any_of(c("AgeDBH", "MaximumBarkThickness")), .as_landis_double)
    )
    write.csv(SpeciesData, file, row.names = FALSE, quote = 1L)
  } else if (type == "succession") {
    SpeciesData <- SpeciesData |>
      dplyr::select(
        SpeciesCode,
        LeafLongevity,
        WoodDecayRate,
        MortalityCurve,
        GrowthCurve,
        LeafLignin,
        ShadeTolerance,
        FireTolerance
      )
    filename <- filename %||% "species.csv"
    file <- file.path(path, filename)
    ## `quote = 1L` keeps SpeciesCode quoted, as before, while leaving the numeric columns bare --
    ## they are character vectors now (see .as_landis_double()) and would otherwise be quoted.
    SpeciesData <- dplyr::mutate(
      SpeciesData,
      dplyr::across(dplyr::any_of(.biomass_double_cols), .as_landis_double)
    )
    write.csv(SpeciesData, file, row.names = FALSE, quote = 1L)
  }

  return(file)
}

#' Specify Species Data File
#'
#' @template param_file
#'
#' @param core logical, indicating whether to insert species input data file (`Species` if `TRUE`),
#'             or `SpeciesDataFile` (if `FALSE`) for use with succession extensions.
#'
#' @template return_insert
#'
#' @export
insertSpeciesDataFile <- function(file, core = NULL) {
  stopifnot(!is.null(core))

  if (isTRUE(core)) {
    insertFile("Species", file)
  } else {
    insertFile("SpeciesDataFile", file)
  }
}

## Check core species parameters as the LANDIS-II v8 core species parser does, and return them
## as text ready to write: whole numbers without exponents or decimals, and `uni` and
## PostFireRegen in lower case. Every problem is reported in one error naming the species.
##
## Rules from Library-Core branch v8 (6da4194), src/Implementation/species/:
## - DatasetParser.cs:61-68: a name is one word and may not be used twice;
## - EditableParameters.cs:15-21: Longevity, SexualMaturity, the seed distances and the sprouting
##   ages are Int32; VegReprodProb is a float;
## - EditableParameters.cs:63-264: Longevity >= 0; 0 <= SexualMaturity <= Longevity;
##   SeedDispDistEff > 0 and <= SeedDispDistMax; SeedDispDistMax >= 0;
##   0 <= VegReprodProb <= 1; 0 <= SproutAgeMin <= SproutAgeMax <= Longevity;
## - EffectiveSeedDist.cs:20,40-60: SeedDispDistEff may instead be the word "uni";
## - PostFireRegenerationUtil.cs:19-28: PostFireRegen is "none", "resprout" or "serotiny".
## The words "uni", "none", "resprout" and "serotiny" are matched case-sensitively.
.coreSpeciesText <- function(x) {
  sp <- as.character(x$SpeciesCode)
  probs <- .landisProblems()
  report <- function(bad, what, detail = NULL) probs$add(bad, what, sp, detail)
  asNum <- function(v) {
    if (is.numeric(v)) as.numeric(v) else suppressWarnings(as.numeric(as.character(v)))
  }

  report(
    is.na(sp) | !grepl("^\\S+$", sp),
    "SpeciesCode must be a single word with no spaces",
    paste0("\"", sp, "\"")
  )
  report(duplicated(sp) & !is.na(sp), "SpeciesCode is duplicated")

  effText <- tolower(trimws(as.character(x$SeedDispDistEff)))
  uni <- !is.na(effText) & effText == "uni"

  intCols <- c(
    "Longevity",
    "SexualMaturity",
    "SeedDispDistEff",
    "SeedDispDistMax",
    "SproutAgeMin",
    "SproutAgeMax"
  )
  ## x[[col]], not x[cols]: on a data.table the latter is a join
  num <- lapply(stats::setNames(nm = c(intCols, "VegReprodProb")), \(col) asNum(x[[col]]))
  num$SeedDispDistEff[uni] <- NA
  ok <- list()
  for (col in intCols) {
    v <- num[[col]]
    missing <- is.na(x[[col]]) & !(col == "SeedDispDistEff" & uni)
    whole <- !is.na(v) & is.finite(v) & v == round(v) & abs(v) <= .Machine$integer.max
    report(missing, paste(col, "is missing"))
    report(
      !missing & !whole & !(col == "SeedDispDistEff" & uni),
      paste(col, "must be a whole number no larger than", .Machine$integer.max),
      as.character(x[[col]])
    )
    ok[[col]] <- whole
  }
  vrp <- num$VegReprodProb
  report(is.na(x$VegReprodProb), "VegReprodProb is missing")
  report(
    !is.na(x$VegReprodProb) & !(!is.na(vrp) & vrp >= 0 & vrp <= 1),
    "VegReprodProb must be between 0 and 1",
    as.character(x$VegReprodProb)
  )

  ## compare only values that parsed, so one bad value gives one message
  cmp <- function(a, op, b, what) {
    if (is.character(b)) {
      report(ok[[a]] & ok[[b]] & !op(num[[a]], num[[b]]), what, paste(num[[a]], ">", num[[b]]))
    } else {
      report(ok[[a]] & !op(num[[a]], b), what, num[[a]])
    }
  }
  cmp("Longevity", `>=`, 0, "Longevity must be >= 0")
  cmp("SexualMaturity", `>=`, 0, "SexualMaturity must be >= 0")
  cmp("SexualMaturity", `<=`, "Longevity", "SexualMaturity must be <= Longevity")
  cmp("SeedDispDistEff", `>`, 0, "SeedDispDistEff must be > 0 or uni")
  cmp("SeedDispDistEff", `<=`, "SeedDispDistMax", "SeedDispDistEff must be <= SeedDispDistMax")
  cmp("SeedDispDistMax", `>=`, 0, "SeedDispDistMax must be >= 0")
  cmp("SproutAgeMin", `>=`, 0, "SproutAgeMin must be >= 0")
  cmp("SproutAgeMin", `<=`, "SproutAgeMax", "SproutAgeMin must be <= SproutAgeMax")
  cmp("SproutAgeMax", `<=`, "Longevity", "SproutAgeMax must be <= Longevity")

  regen <- tolower(trimws(as.character(x$PostFireRegen)))
  report(
    !(regen %in% c("none", "resprout", "serotiny")),
    "PostFireRegen must be none, resprout or serotiny",
    as.character(x$PostFireRegen)
  )

  probs$stop_if_any("core species data")

  out <- data.frame(SpeciesCode = sp)
  for (col in intCols) {
    out[[col]] <- as.character(as.integer(num[[col]]))
  }
  out$SeedDispDistEff[uni] <- "uni"
  out$VegReprodProb <- vapply(
    vrp,
    format,
    "",
    scientific = FALSE,
    digits = 7,
    drop0trailing = TRUE,
    trim = TRUE,
    USE.NAMES = FALSE
  )
  out$PostFireRegen <- regen
  out[c(
    "SpeciesCode",
    "Longevity",
    "SexualMaturity",
    "SeedDispDistEff",
    "SeedDispDistMax",
    "VegReprodProb",
    "SproutAgeMin",
    "SproutAgeMax",
    "PostFireRegen"
  )]
}

## Check the succession species table as Biomass Succession reads it
## (Extension-Biomass-Succession@7802869): ranges from src/utility/InputParameters.cs:341-390
## (VerifyRange and VerifyByteRange) and the tolerances read with System.Convert.ToByte
## (InputParameterParser.cs:216-223), which rounds a fraction and fails on a negative value. A
## repeated species code silently replaces the earlier row.
.checkSuccessionSpecies <- function(x) {
  sp <- as.character(x$SpeciesCode)
  probs <- .landisProblems()
  cols <- c(
    "LeafLongevity",
    "WoodDecayRate",
    "MortalityCurve",
    "GrowthCurve",
    "LeafLignin",
    "ShadeTolerance",
    "FireTolerance"
  )
  absent <- setdiff(c("SpeciesCode", cols), names(x))
  probs$add(length(absent) > 0L, "columns missing", paste(absent, collapse = ", "))
  probs$add(duplicated(sp) & !is.na(sp), "SpeciesCode is duplicated", sp)
  ranges <- list(
    LeafLongevity = c(1, 10),
    WoodDecayRate = c(0, 1),
    MortalityCurve = c(5, 25),
    GrowthCurve = c(0, 1),
    LeafLignin = c(0, 0.4)
  )
  for (col in intersect(cols, names(x))) {
    v <- suppressWarnings(as.numeric(x[[col]]))
    probs$add(is.na(v), paste(col, "is missing"), sp)
    if (col %in% names(ranges)) {
      r <- ranges[[col]]
      probs$add(v < r[1] | v > r[2], sprintf("%s must be from %g to %g", col, r[1], r[2]), sp, v)
    } else {
      probs$add(
        v != round(v) | v < 0 | v > 5,
        paste(col, "must be a whole number from 0 to 5"),
        sp,
        v
      )
    }
  }
  probs$stop_if_any("succession species data")
}

## Check the fire species table as the fire extensions read it: each code once (Dynamic-Fire-System
## InputParameterParser.cs:682-697, Base-Fire :398-413, Social-Climate-Fire :720-735); FireTolerance
## with System.Convert.ToInt32 (Dynamic-Fire-System :65, Base-Fire :63), which rounds a fraction;
## AgeDBH and MaximumBarkThickness with System.Convert.ToDouble (Social-Climate-Fire :68-75), as
## the bark thickness MaximumBarkThickness * Age / (Age + AgeDBH) (FireEvent.cs:399-409). Which
## columns an extension needs is checked by validate_landis_scenario(), which knows the extension.
.checkFireSpecies <- function(x) {
  sp <- as.character(x$SpeciesCode)
  probs <- .landisProblems()
  probs$add(!"SpeciesCode" %in% names(x), "columns missing", "SpeciesCode")
  probs$add(duplicated(sp) & !is.na(sp), "SpeciesCode is duplicated", sp)
  bark <- c("AgeDBH", "MaximumBarkThickness")
  probs$add(
    !"FireTolerance" %in% names(x) && !all(bark %in% names(x)),
    "columns missing",
    "FireTolerance (Dynamic Fire, Original Fire) or AgeDBH and MaximumBarkThickness (Social Climate Fire)"
  )
  for (col in intersect(c("FireTolerance", bark), names(x))) {
    v <- suppressWarnings(as.numeric(x[[col]]))
    probs$add(is.na(v), paste(col, "is missing"), sp)
    if (col == "FireTolerance") {
      probs$add(v != round(v), paste(col, "must be a whole number"), sp, v)
    } else {
      probs$add(v < 0, paste(col, "must be a number of 0 or more"), sp, v)
    }
  }
  probs$stop_if_any("fire species data")
}
