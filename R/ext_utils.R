#' Ensure percent symbol appended to table values
#'
#' @param x Character
#'
#' @export
appendPercent <- function(x) {
  ifelse(stringr::str_ends(x, stringr::fixed("%")), x, stringr::str_c(x, "%"))
}

#' Allowed `SeedingAlgorithm` values
#'
#' Used by every LANDIS-II succession extension that exposes a
#' `SeedingAlgorithm` field.
#'
#' @keywords internal
.seedingAlgorithms <- c("WardSeedDispersal", "NoDispersal", "UniversalDispersal")

#' Validate a `SeedingAlgorithm` value
#'
#' Internal helper used by the active bindings of every succession extension
#' that exposes a `SeedingAlgorithm` field. Raises an informative error if
#' `value` is not one of `.seedingAlgorithms`.
#'
#' @param value Character. Candidate value.
#'
#' @return `value`, invisibly, when valid.
#'
#' @keywords internal
.checkSeedingAlgorithm <- function(value) {
  if (!value %in% .seedingAlgorithms) {
    stop(
      "SeedingAlgorithm must be one of: ",
      paste(.seedingAlgorithms, collapse = ", "),
      "; got '",
      value,
      "'"
    )
  }
  invisible(value)
}

#' Specify Dynamic Tables
#'
#'
#' @param df data.frame corresponding to the dynamic table (optional).
#'   Must have two columns: `Year` and `FileName`.
#'
#' @param name Character specifying the name of the table
#'   (e.g., `DynamicEcoregionTable`, `DynamicFireRegionTable`, `DynamicWeatherTable`).
#'
#' @template return_insert
#'
#' @keywords internal
insertDynamicTable <- function(name = NULL, df = NULL) {
  if (is.null(df)) {
    df <- data.frame(Year = integer(0), FileName = character(0))
  }

  stopifnot(ncol(df) == 2)

  c(
    glue::glue("{name}"),
    glue::glue(">> Year    FileName"),
    glue::glue(">> ----    ------------------------"),
    .landisTableLines(df, ints = "Year", subject = name),
    glue::glue("") ## add blank line after each item group
  )
}

#' Create sample Fire Damage Table
#'
#' @returns `data.frame` with 2 columns:
#'   `CohortAgePercentLongevity` and `FireSeverityMinusFireTolerance`.
#'
#' @export
defaultFireDamageTable <- function() {
  data.frame(
    CohortAgePercentLongevity = c(20, 50, 85, 100),
    FireSeverityMinusFireTolerance = c(-2, -1, 0, 1)
  )
}

#' Specify `FireDamageTable` for fire extensions
#'
#' @param df data.frame
#'
#' @template return_insert
#'
#' @keywords internal
insertFireDamageTable <- function(df = NULL) {
  if (is.null(df)) {
    df <- defaultFireDamageTable()
  }

  c(
    glue::glue("FireDamageTable"),
    glue::glue(">> Cohort Age      FireSeverity - "),
    glue::glue(">> % of longevity  FireTolerance"),
    glue::glue(">> --------------  ---------------"),
    ## the separator puts the percent sign after the first column
    .landisTableLines(df, ints = names(df)[2L], sep = "%      ", subject = "FireDamageTable"),
    glue::glue("") ## add blank line after each item group
  )
}

#' Collapse one row of a labelled data frame into a separator-joined string
#'
#' Drops the first (label) column of `df`, applies `fmt` to each remaining
#' cell, and collapses the result with `sep`. Used by succession-extension
#' table writers (e.g. `MinRelativeBiomass`, `SufficientLight`).
#'
#' @param df  data.frame whose first column is a row label and whose
#'   remaining columns hold the values to emit.
#' @param i   integer row index.
#' @param fmt formatter applied to each cell; must return a length-1 character.
#'   Defaults to [as.character()].
#' @param sep separator between cells. Defaults to two spaces.
#'
#' @keywords internal
.collapseRow <- function(df, i, fmt = as.character, sep = "  ") {
  glue::glue_collapse(vapply(df[i, -1, drop = FALSE], fmt, character(1L)), sep = sep)
}

#' Create Map Names pattern for file outputs
#'
#' @param type Character, specifying the output file type (e.g., 'severity').
#'
#' @param ext_type Character, specifying the output extension type (e.g., 'fire').
#'
#' @template param_path
#'
#' @returns Character, specifying filename pattern for map outputs.
#'
#' @export
#' @examples
#' SeverityMaps <- MapNames("severity", "fire")
#' PctConiferMaps <- MapNames("PctConifer", "fire")
#' PctDeadFirMaps <- MapNames("PctDeadFir", "fire")
#'
MapNames <- function(type, ext_type, path = ".") {
  path <- fs::path_rel(file.path(path, ext_type), path)

  ## NOTE: careful using glue() here; need literal {timestep}, so use {{timestep}}
  glue::glue("{path}/{type}-{{timestep}}.tif")
}

## The checks below follow Extension-NECN-Succession@2b3aa3e and Extension-DGS-Succession@dde2677,
## whose parsers read these the same way (src/utility/InputParameterParser.cs, FireEffects.cs,
## HarvestEffects.cs and Main.cs). Each stops with every problem in the table at once.

## FireReductionParameters (NECN InputParameterParser.cs:586-622, DGS :716-760;
## FireEffects.cs:31-86): columns by name, `cols[1]` the severity, from 1 to 10 (each table holds
## 10: NECN InputParameters.cs:1347, DGS :107) and each once, then five reductions from 0 to 1.
.checkFireReductions <- function(df, cols) {
  .checkTableColumns(df, cols, "FireReductionParameters table")
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable
  sev <- suppressWarnings(as.numeric(df[[cols[[1L]]]]))
  red <- matrix(suppressWarnings(as.numeric(unlist(df[, cols[-1]]))), ncol = 5L)
  okSev <- !is.na(sev) & sev == round(sev) & sev >= 1 & sev <= 10

  probs <- .landisProblems()
  probs$add(!okSev, "severity must be a whole number from 1 to 10", as.character(df[[cols[[1L]]]]))
  probs$add(okSev & duplicated(sev), "severity listed twice", sev)
  probs$add(
    is.na(red) | red < 0 | red > 1,
    "reductions must be numbers from 0 to 1",
    paste("severity", df[[cols[[1L]]]][row(red)]),
    as.character(red)
  )
  probs$stop_if_any("FireReductionParameters table")
}

## HarvestReductionParameters (NECN InputParameterParser.cs:628-660, DGS :764-790;
## HarvestEffects.cs:41-104): a one-word prescription name, then five reductions and removals from
## 0 to 1.
.checkHarvestReductions <- function(df, cols) {
  .checkTableColumns(df, cols, "HarvestReductionParameters table")
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable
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

## N deposition is intercept + slope x precipitation unless either is -1, when it comes from the
## climate library; a negative deposition stops the run (NECN Main.cs:79-89, DGS Main.cs:99-108).
.checkNDeposition <- function(slope, intercept) {
  if (!(all(c(slope, intercept) == -1) || all(c(slope, intercept) >= 0))) {
    stop(
      "AtmosphericNSlope and AtmosphericNIntercept must both be -1 (N deposition from the ",
      "climate library) or both 0 or more; got slope ",
      format(slope, scientific = FALSE),
      ", intercept ",
      format(intercept, scientific = FALSE),
      call. = FALSE
    )
  }
  invisible(NULL)
}

## Stops, naming them, if the data.frame `df` lacks any of the columns `cols`.
.checkTableColumns <- function(df, cols, subject) {
  stopifnot(is.data.frame(df))
  probs <- .landisProblems()
  probs$add(!cols %in% colnames(df), "columns missing", cols)
  probs$stop_if_any(subject)
}

## The rows of a whitespace-separated LANDIS-II table, one string per row of `df`. The extensions
## read each cell with ReadValue into an int or double InputVar (e.g. Dynamic-Fire-System
## InputParameterParser.cs:99-113, Dynamic-Biomass-Fuels InputParametersParser.cs:212-253), so a
## column in `ints` must hold whole numbers and is written without a decimal point, other numbers
## are written without an exponent, and NA is no number at all. apply() would go through
## as.matrix.data.frame(), which formats whole columns at once and writes 100000 as 1e+05.
.landisTableLines <- function(df, ints = character(0), sep = "    ", subject = "table") {
  if (NROW(df) == 0L) {
    return(character(0))
  }
  rows <- paste("row", seq_len(nrow(df)))
  num <- .landisNumber
  probs <- .landisProblems()
  cells <- lapply(names(df), function(col) {
    x <- df[[col]]
    probs$add(is.na(x), paste(col, "must not be NA"), rows)
    if (col %in% ints) {
      v <- suppressWarnings(as.numeric(as.character(x)))
      probs$add(
        !is.na(x) & (is.na(v) | v != round(v)),
        paste(col, "must be a whole number"),
        rows,
        as.character(x)
      )
      num(v)
    } else if (is.numeric(x)) {
      num(x)
    } else {
      as.character(x)
    }
  })
  probs$stop_if_any(subject)
  unname(do.call(paste, c(cells, sep = sep)))
}

## A FireDamageTable as Dynamic Fire and Original Fire read it, by position (Dynamic-Fire-System
## InputParameterParser.cs:436-504): at least one row; the cohort age, a percent of longevity, above
## 0, at most 100 and increasing; then severity minus tolerance, a whole number from `lowest` to 4
## and increasing.
.checkFireDamageTable <- function(df, lowest) {
  if (!is.data.frame(df) || ncol(df) != 2L) {
    stop(
      "FireDamageTable must have 2 columns: cohort age as a percent of longevity, then fire ",
      "severity minus fire tolerance",
      call. = FALSE
    )
  }
  n <- nrow(df)
  if (n == 0L) {
    stop("FireDamageTable needs at least one row", call. = FALSE)
  }
  rows <- paste("row", seq_len(n))
  nm <- names(df)
  age <- suppressWarnings(as.numeric(as.character(df[[1L]])))
  sev <- suppressWarnings(as.numeric(as.character(df[[2L]])))
  after <- function(x) c(FALSE, x[-1L] <= x[-n])
  probs <- .landisProblems()
  probs$add(
    is.na(age) | age <= 0 | age > 100,
    paste(nm[[1L]], "must be a number above 0 and at most 100"),
    rows,
    as.character(df[[1L]])
  )
  probs$add(
    after(age),
    paste(nm[[1L]], "must be greater than the row before it"),
    rows,
    paste(age, "after", c(NA, age[-n]))
  )
  probs$add(
    is.na(sev) | sev != round(sev) | sev < lowest | sev > 4,
    paste0(nm[[2L]], " must be a whole number", .rangeText(lowest, 4)),
    rows,
    as.character(df[[2L]])
  )
  probs$add(
    after(sev),
    paste(nm[[2L]], "must be greater than the row before it"),
    rows,
    paste(sev, "after", c(NA, sev[-n]))
  )
  probs$stop_if_any("FireDamageTable")
  df
}

## Numbers as LANDIS-II reads them: no exponent (.NET int.Parse rejects one) and no trailing zeros,
## each formatted on its own so one long value does not pad the rest.
.landisNumber <- function(x) {
  vapply(x, format, "", digits = 15, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
}

## The severity table Original Wind and Linear Wind share (Extension-Base-Wind 84ab061
## src/InputParameterParser.cs:101-173, src/Severity.cs:128-146; Linear Wind fde2947 reads it the
## same way): severities numbered 5 down to 1, age bands that start at 0%, each starting where the
## one before ends and the last ending at 100%, and a last column `last` from 0 to 1. Bands are
## compared as written, since the parser compares the values it reads.
.checkWindSeverities <- function(df, last, subject = "WindSeverities") {
  cols <- c("Severity", "LowerAge", "UpperAge", last)
  .checkTableColumns(df, cols, subject)
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable
  probs <- .landisProblems()
  probs$add(!vapply(df[cols], is.numeric, NA), "columns must be numeric", cols)
  probs$stop_if_any(subject)

  sev <- df[["Severity"]]
  lo <- df[["LowerAge"]]
  hi <- df[["UpperAge"]]
  n <- length(sev)
  ids <- paste("severity", sev)
  probs$add(
    !identical(as.numeric(sev), c(5, 4, 3, 2, 1)),
    "Severity must be 5, 4, 3, 2, 1 in that order",
    if (n > 0L) paste(sev, collapse = ", ") else "none given"
  )
  probs$add(
    is.na(lo) | is.na(hi) | lo < 0 | hi > 100 | lo > hi,
    "ages must be from 0 to 100, with LowerAge <= UpperAge",
    ids,
    paste(lo, "to", hi)
  )
  if (n > 0L) {
    wlo <- .landisNumber(lo)
    whi <- .landisNumber(hi)
    probs$add(wlo[1] != "0", "the first LowerAge must be 0", ids[1], wlo[1])
    probs$add(
      c(FALSE, wlo[-1] != whi[-n]),
      "each LowerAge must equal the UpperAge before it",
      ids,
      paste0(wlo, ", after ", c(NA, whi[-n]))
    )
    probs$add(whi[n] != "100", "the last UpperAge must be 100", ids[n], whi[n])
  }
  p <- df[[last]]
  probs$add(is.na(p) | p < 0 | p > 1, paste(last, "must be from 0 to 1"), ids, p)
  probs$stop_if_any(subject)
  invisible(df)
}

## Severity table rows for both wind extensions: `5    0% to 20%    0.05`.
.windSeverityLines <- function(df, last) {
  rows <- data.frame(
    Severity = df[["Severity"]],
    Ages = paste0(.landisNumber(df[["LowerAge"]]), "% to ", .landisNumber(df[["UpperAge"]]), "%"),
    Last = df[[last]]
  )
  paste0("    ", .landisTableLines(rows, ints = "Severity", subject = "WindSeverities"))
}
