## PnET-Succession reads its main, species, generic and ecoregion files into one parameter
## namespace, matched case-insensitively: a key set in two of them aborts the run with
## "provided twice". These tables give each key in the casing of the upstream property
## names (Library-PnET-Cohort 2.4.2, Extension-PnET-Succession 6.1.3).

## Keys that may be set per species, or once for all species in the generic file.
.pnetSpeciesKeys <- c(
  "AmaxA",
  "AmaxB",
  "AmaxFrac",
  "BFolResp",
  "CFracBiomass",
  "CO2AMaxBEff",
  "CO2HalfSatEff",
  "ColdTol",
  "DNSC",
  "DVPD1",
  "DVPD2",
  "EstMoist",
  "EstRad",
  "FolLignin",
  "FolN",
  "FolNShape",
  "FracBelowG",
  "FracFol",
  "FracFolShape",
  "FrActWd",
  "H1",
  "H2",
  "H3",
  "H4",
  "HalfSat",
  "InitialNSC",
  "K",
  "KWdLit",
  "LeafOnMinT",
  "Lifeform",
  "MaintResp",
  "MaxFolN",
  "MaxFracFol",
  "MaxLAI",
  "MaxPest",
  "MossScalar",
  "NSCReserve",
  "O3GrowthSens",
  "O3StomataSens",
  "PreventEstablishment",
  "PsnAgeRed",
  "PsnTMax",
  "PsnTMin",
  "PsnTOpt",
  "Q10",
  "SLWDel",
  "SLWmax",
  "TOfol",
  "TOroot",
  "TOwood"
)

## Keys accepted only in the generic file.
.pnetGenericOnlyKeys <- c(
  "MaxCanopyLayers",
  "LayerThreshRatio",
  "IMAX",
  "InitialCommunitiesSpinup",
  "MinFolRatioFactor",
  "PressureHeadCalculationMethod",
  "Wythers",
  "DTemp",
  "SoilIceDepth",
  "InvertPest",
  "PARunits",
  "SpinUpWaterStress",
  "PrecipEventsWithReplacement",
  "Parallel",
  "CohortStacking",
  "ETExtCoeff",
  "RETCropCoeff",
  "CanopySumScale",
  "RefolMinimumTrigger",
  "RefolMaximum",
  "RefolCost",
  "NonRefolCost"
)

## Columns of the ecoregion-parameters table, and those it must contain.
.pnetEcoregionKeys <- c(
  "SoilType",
  "RootingDepth",
  "PrecLossFrac",
  "Latitude",
  "ClimateFileName",
  "LeakageFrac",
  "RunoffCapture",
  "PrecIntConst",
  "SnowSublimFrac",
  "PrecipEvents",
  "WinterSTD",
  "MossDepth",
  "EvapDepth",
  "FrostFactor",
  "LeakageFrostDepth"
)
.pnetEcoregionRequired <- c("SoilType", "RootingDepth", "PrecLossFrac")

## Species or generic keys with no shipped default: each must be set in one of those files.
.pnetRequiredKeys <- c(
  "FolN",
  "SLWmax",
  "TOfol",
  "AmaxA",
  "AmaxB",
  "HalfSat",
  "PsnTMin",
  "PsnTOpt",
  "K"
)

## Keys read with bool.Parse, so written as `true` or `false`.
.pnetBooleanKeys <- c(
  "PreventEstablishment",
  "Wythers",
  "DTemp",
  "SoilIceDepth",
  "InvertPest",
  "SpinUpWaterStress",
  "PrecipEventsWithReplacement",
  "CohortStacking"
)

## Disturbance columns the DisturbanceReductions table may have (Allocation.cs).
.pnetDisturbanceTypes <- c("fire", "wind", "bda", "harvest")

## Name given to the first column of each row-table file, by its `LandisData` type. The
## table keyword in the header line is the type itself.
.pnetRowTableKeys <- c(
  PnETSpeciesParameters = "SpeciesCode",
  EcoregionParameters = "EcoregionName",
  SaxtonAndRawlsParameters = "SoilCode",
  DisturbanceReductions = "Pool"
)

## Match `x` against `keys` ignoring case, as the parser does; returns the casing in `keys`,
## or `NA` where nothing matches.
.pnetKeyMatch <- function(x, keys) {
  keys[match(tolower(x), tolower(keys))]
}

## Split one line into tokens on whitespace, keeping a double-quoted string whole.
.pnetTokens <- function(line) {
  scan(text = line, what = "", quiet = TRUE, quote = "\"", na.strings = character(0))
}

## Convert a character column to double when every non-missing value reads as a number.
.pnetAsNumber <- function(x) {
  num <- suppressWarnings(as.numeric(x))
  if (anyNA(num[!is.na(x)])) x else num
}

## Ranges the parser enforces on ecoregion parameters (EcoregionData.cs, Initialize()).
.pnetEcoregionRanges <- list(
  RootingDepth = c(0, 1000),
  PrecIntConst = c(0, 1),
  PrecLossFrac = c(0, 1),
  SnowSublimFrac = c(0, 1),
  Latitude = c(0, 90),
  LeakageFrostDepth = c(0, 999999),
  PrecipEvents = c(1, 100),
  WinterSTD = c(0, 100),
  MossDepth = c(0, 1000),
  EvapDepth = c(0, 9999999),
  LeakageFrac = c(0, 1),
  RunoffCapture = c(0, 999999),
  FrostFactor = c(0, 999999)
)

## Error listing every value of a ranged key that is not a number or lies outside its range.
## `x` is a named list of columns in upstream casing; `rows` labels their elements.
.pnetCheckRanges <- function(x, rows, what) {
  bad <- character(0)
  for (k in intersect(names(x), names(.pnetEcoregionRanges))) {
    r <- .pnetEcoregionRanges[[k]]
    v <- suppressWarnings(as.numeric(x[[k]]))
    hit <- (is.na(v) | v < r[1] | v > r[2]) & !is.na(x[[k]])
    if (any(hit)) {
      bad <- c(
        bad,
        sprintf("%s = %s for %s (allowed %s to %s)", k, x[[k]][hit], rows[hit], r[1], r[2])
      )
    }
  }
  if (length(bad) > 0L) {
    stop(what, " values outside the range the parser accepts: ", paste(bad, collapse = "; "))
  }
  invisible(TRUE)
}

## Check and rename the columns of a row table: `id` (the row-label column) and `keys`
## are matched ignoring case and renamed to their upstream casing, `id` first.
.pnetTableColumns <- function(df, id, keys, what) {
  stopifnot(is.data.frame(df), nrow(df) > 0L)
  df <- as.data.frame(df)
  matched <- .pnetKeyMatch(names(df), c(id, keys))
  unknown <- names(df)[is.na(matched)]
  if (length(unknown) > 0L) {
    stop(
      "unknown ",
      what,
      " columns: ",
      paste(unknown, collapse = ", "),
      ". Allowed: ",
      paste(c(id, keys), collapse = ", ")
    )
  }
  dups <- unique(matched[duplicated(matched)])
  if (length(dups) > 0L) {
    stop(what, " columns provided twice: ", paste(dups, collapse = ", "))
  }
  if (!id %in% matched) {
    stop("missing required ", what, " columns: ", id)
  }
  names(df) <- matched
  df[, c(id, setdiff(matched, id)), drop = FALSE]
}

## Format a row table for writing: logicals as true/false, numbers in full without
## exponents, formatted per column. The parser counts whitespace-separated values per row,
## so a missing or empty value, or one containing whitespace, is an error naming its column and row
## (the first column's value).
.pnetFormatTable <- function(df) {
  out <- lapply(df, function(x) {
    if (is.logical(x)) {
      y <- ifelse(x, "true", "false")
    } else if (is.numeric(x)) {
      y <- format(x, digits = 15, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
      y[is.na(x)] <- NA_character_
    } else {
      y <- as.character(x)
    }
    y
  })
  m <- do.call(cbind, out)
  rows <- as.character(df[[1L]])
  cells <- function(hit) {
    idx <- which(hit, arr.ind = TRUE)
    paste0(colnames(m)[idx[, 2]], " for ", rows[idx[, 1]], collapse = ", ")
  }
  ## an empty string (a blank cell from read.csv) leaves the row short, as NA would
  miss <- is.na(m) | !nzchar(m)
  if (any(miss)) {
    stop("missing values (NA or empty): ", cells(miss))
  }
  ws <- matrix(grepl("\\s", m), nrow = nrow(m), dimnames = dimnames(m))
  if (any(ws)) {
    stop("values contain whitespace, which the parser reads as extra columns: ", cells(ws))
  }
  out
}

## Write a row table whose header keyword is its `LandisData` type.
.pnetWriteTable <- function(df, type, file) {
  out <- .pnetFormatTable(df)
  writeLines(
    c(
      insertLandisData(type),
      paste(c(type, names(df)[-1L]), collapse = "  "),
      paste(">>", paste(rep("----------", ncol(df)), collapse = "  ")),
      do.call(paste, c(unname(out), sep = "  ")),
      ""
    ),
    file
  )
  file
}

## Render one generic-parameter value as the parser reads it.
.pnetGenericValue <- function(key, value) {
  if (length(value) != 1L || is.na(value)) {
    stop("PnETGenericParameters ", key, " must be a single non-missing value")
  }
  if (key == "Parallel") {
    if (is.logical(value) || tolower(value) %in% c("true", "false")) {
      return(truefalse(value))
    }
    n <- suppressWarnings(as.numeric(value))
    if (is.na(n) || n < 1 || n != round(n)) {
      stop("Parallel must be true, false or a whole number of threads >= 1, not ", value)
    }
    return(format(n, scientific = FALSE))
  }
  if (key %in% .pnetBooleanKeys) {
    if (!is.logical(value) && !is.character(value)) {
      stop("PnETGenericParameters ", key, " must be TRUE or FALSE")
    }
    return(truefalse(value))
  }
  if (is.logical(value)) {
    stop("PnETGenericParameters ", key, " is not a true/false parameter")
  }
  if (is.numeric(value)) {
    return(format(value, digits = 15, scientific = FALSE, trim = TRUE, drop0trailing = TRUE))
  }
  value <- as.character(value)
  if (!nzchar(value)) {
    stop("PnETGenericParameters ", key, " is empty")
  }
  if (grepl("\\s", value)) {
    stop("PnETGenericParameters ", key, " contains whitespace: '", value, "'")
  }
  value
}

#' Read a PnET-Succession parameter file
#'
#' Reads any of the PnET-Succession input files in the format the extension
#' parses: the main input file, the generic, species and ecoregion parameter
#' files, the Saxton and Rawls soil table and the disturbance-reductions table.
#' Lines starting with `>>` and text after `<<` are comments.
#'
#' @param file Path to the file.
#'
#' @returns A list with elements:
#'   - `type`: the `LandisData` value, e.g. `"PnETSpeciesParameters"`;
#'   - `table`: a tibble. For files of name and value pairs (the main and
#'     generic files) its columns are `name` and `value`, both character, with
#'     names as written. For row tables (species, ecoregion, Saxton and Rawls,
#'     disturbance reductions) the first column is named `SpeciesCode`,
#'     `EcoregionName`, `SoilCode` or `Pool`, the others keep their header names,
#'     and columns whose values are all numbers are converted to double.
#'
#' @family PnET Succession helpers
#'
#' @export
#'
#' @examples
#' f <- tempfile(fileext = ".txt")
#' writeLines(
#'   c(
#'     "LandisData  EcoregionParameters",
#'     "EcoregionParameters  RootingDepth  SoilType  PrecLossFrac",
#'     "eco1  1000  CLAY  0.0",
#'     "eco2  800  SAND  0.0"
#'   ),
#'   f
#' )
#' read_pnet_parameters(f)
read_pnet_parameters <- function(file) {
  stopifnot(is.character(file), length(file) == 1L, file.exists(file))

  lines <- sub("<<.*$", "", readLines(file, warn = FALSE))
  lineno <- seq_along(lines)
  keep <- !grepl("^\\s*>>", lines)
  tokens <- lapply(lines[keep], .pnetTokens)
  lineno <- lineno[keep]
  keep <- lengths(tokens) > 0L
  tokens <- tokens[keep]
  lineno <- lineno[keep]

  if (
    length(tokens) == 0L ||
      !identical(tolower(tokens[[1L]][1L]), "landisdata") ||
      length(tokens[[1L]]) != 2L
  ) {
    stop(file, " does not start with a 'LandisData <type>' line")
  }
  type <- tokens[[1L]][2L]
  tokens <- tokens[-1L]
  lineno <- lineno[-1L]

  is_header <- vapply(tokens, function(x) identical(tolower(x[1L]), tolower(type)), logical(1))
  first_col <- .pnetRowTableKeys[match(tolower(type), tolower(names(.pnetRowTableKeys)))]

  if (is.na(first_col)) {
    ## name and value pairs; the header line is optional
    tokens <- tokens[!is_header]
    table <- tibble::tibble(
      name = vapply(tokens, `[`, character(1), 1L),
      value = vapply(
        tokens,
        function(x) if (length(x) > 1L) paste(x[-1L], collapse = " ") else NA_character_,
        character(1)
      )
    )
    return(list(type = type, table = table))
  }

  if (!any(is_header)) {
    stop(file, ": no header line starting with '", type, "'")
  }
  h <- which(is_header)[1L]
  header <- c(unname(first_col), tokens[[h]][-1L])
  dups <- unique(tolower(header)[duplicated(tolower(header))])
  if (length(dups) > 0L) {
    stop(file, ": columns provided twice: ", paste(dups, collapse = ", "))
  }

  rows <- tokens[-seq_len(h)]
  rowno <- lineno[-seq_len(h)]
  bad <- lengths(rows) != length(header)
  if (any(bad)) {
    stop(
      file,
      ": the header has ",
      length(header),
      " columns but line(s) ",
      paste(rowno[bad], collapse = ", "),
      " do not"
    )
  }

  ## the first column holds row names (species, ecoregion, soil, pool): keep them as written,
  ## so an ecoregion named "01" is not read back as 1
  cols <- lapply(seq_along(header), function(j) {
    x <- vapply(rows, `[`, character(1), j)
    if (j == 1L) x else .pnetAsNumber(x)
  })
  names(cols) <- header
  table <- tibble::as_tibble(cols)

  list(type = type, table = table)
}

#' Check PnET-Succession parameter files against each other
#'
#' PnET-Succession reads its main input file and its species, generic and
#' ecoregion parameter files into one set of parameters, with names compared
#' ignoring case. This makes the checks the extension makes across those files,
#' so a problem shows before a run rather than a few seconds into one:
#'
#' - a parameter set in more than one file (the extension stops with
#'   "provided twice");
#' - a parameter with no shipped default, `r .fmtKeys(.pnetRequiredKeys)`, set
#'   in neither the species nor the generic file (checked when `species` is
#'   given);
#' - `Latitude` set in none of the main, ecoregion and generic files (checked
#'   when `main` is given);
#' - `ClimateFileName` set in none of the main, ecoregion and generic files
#'   while `climate_config` is `FALSE` (checked when `ecoregion` is given).
#'
#' The last two are skipped when `main` names a generic or ecoregion file that
#' is not given, since that file could set the parameter.
#'
#' @param main,species,generic,ecoregion Each a path to that file, a value
#'   returned by [read_pnet_parameters()], or `NULL` to leave the file out.
#'
#' @param climate_config Logical. `TRUE` when the main file sets
#'   `ClimateConfigFile`, so the ecoregion file need not name climate files.
#'
#' @returns `invisible(TRUE)` if every check passes; otherwise an error listing
#'   every problem found.
#'
#' @family PnET Succession helpers
#'
#' @export
check_pnet_parameters <- function(
  main = NULL,
  species = NULL,
  generic = NULL,
  ecoregion = NULL,
  climate_config = FALSE
) {
  files <- list(main = main, species = species, generic = generic, ecoregion = ecoregion)
  files <- files[!vapply(files, is.null, logical(1))]
  labels <- vapply(
    names(files),
    function(nm) if (is.character(files[[nm]])) basename(files[[nm]]) else paste(nm, "file"),
    character(1)
  )
  files <- lapply(files, function(x) if (is.character(x)) read_pnet_parameters(x) else x)
  keys <- lapply(files, function(x) {
    if (tolower(x$type) %in% tolower(names(.pnetRowTableKeys))) {
      names(x$table)[-1L]
    } else {
      x$table$name
    }
  })

  problems <- character(0)

  ## a key set in more than one file
  long <- data.frame(
    key = as.character(unlist(keys, use.names = FALSE)),
    file = rep(labels, lengths(keys))
  )
  long <- long[!duplicated(data.frame(tolower(long$key), long$file)), , drop = FALSE]
  by_key <- split(long, tolower(long$key))
  for (d in by_key[vapply(by_key, nrow, integer(1)) > 1L]) {
    problems <- c(
      problems,
      paste0(d$key[1L], " is set in more than one file: ", paste(d$file, collapse = ", "))
    )
  }

  ## no-default keys
  if (!is.null(files$species)) {
    set <- c(keys$species, keys$generic)
    absent <- .pnetRequiredKeys[is.na(.pnetKeyMatch(.pnetRequiredKeys, set))]
    if (length(absent) > 0L) {
      problems <- c(
        problems,
        paste0(
          "no default, and set in neither the species nor the generic file: ",
          paste(absent, collapse = ", ")
        )
      )
    }
  }

  ## a generic or ecoregion file the main file names but that was not given could set a key,
  ## so whether it is set nowhere cannot be judged (PnETSuccession$write() checks before the
  ## parameter files may have been written)
  unseen <- character(0)
  if (!is.null(files$main)) {
    kinds <- c(generic = "pnetgenericparameters", ecoregion = "ecoregionparameters")
    named <- tolower(files$main$table$name)
    unseen <- names(kinds)[kinds %in% named & !names(kinds) %in% names(files)]
  }
  settable <- tolower(unlist(keys[intersect(names(keys), c("main", "ecoregion", "generic"))]))

  ## Latitude
  if (!is.null(files$main) && length(unseen) == 0L && !"latitude" %in% settable) {
    problems <- c(problems, "Latitude is set in none of the main, ecoregion and generic files")
  }

  ## ClimateFileName
  if (
    !is.null(files$ecoregion) &&
      !isTRUE(climate_config) &&
      length(unseen) == 0L &&
      !"climatefilename" %in% settable
  ) {
    problems <- c(
      problems,
      paste(
        "ClimateFileName is set in none of the main, ecoregion and generic files",
        "and no ClimateConfigFile is used"
      )
    )
  }

  if (length(problems) > 0L) {
    stop("PnET-Succession parameter files:\n", paste0("  - ", problems, collapse = "\n"))
  }
  invisible(TRUE)
}
