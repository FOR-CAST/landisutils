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
  DisturbanceReductions = "Pool",
  PNEToutputsites = "Site"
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

## Ranges the parser enforces, as lo, hi and 1 when the value must be a whole number: the
## ecoregion keys (EcoregionData.cs, Initialize()), MaxCanopyLayers, LayerThreshRatio,
## CanopySumScale and MinFolRatioFactor (Names.GetParameter(label, min, max), SiteCohorts.cs:304-309,
## PlugIn.cs:301), and keys read as integers: PrecipEvents (ushort.Parse, EcoregionData.cs:366), IMAX
## (a divisor read as ushort, PlugIn.cs:186), Timestep (byte, SiteCohorts.cs:303) and StartYear (a
## DateTime year, PlugIn.cs:185).
.pnetRanges <- list(
  RootingDepth = c(0, 1000, 0),
  PrecIntConst = c(0, 1, 0),
  PrecLossFrac = c(0, 1, 0),
  SnowSublimFrac = c(0, 1, 0),
  Latitude = c(0, 90, 0),
  LeakageFrostDepth = c(0, 999999, 0),
  PrecipEvents = c(1, 100, 1),
  WinterSTD = c(0, 100, 0),
  MossDepth = c(0, 1000, 0),
  EvapDepth = c(0, 9999999, 0),
  LeakageFrac = c(0, 1, 0),
  RunoffCapture = c(0, 999999, 0),
  FrostFactor = c(0, 999999, 0),
  MaxCanopyLayers = c(0, 20, 1),
  LayerThreshRatio = c(0, Inf, 0),
  CanopySumScale = c(0, 1, 0),
  MinFolRatioFactor = c(0, Inf, 0),
  IMAX = c(1, 65535, 1),
  Timestep = c(1, 255, 1),
  StartYear = c(1, 9999, 1)
)

## Keys read as text. Every other key of the lists above, and Timestep and StartYear of the main
## file, is read as a number; the whole-number keys of .pnetRanges with ushort.Parse or byte.Parse
## (Parameter.cs:105-149), which refuse a decimal point or an exponent.
.pnetTextKeys <- c(
  "Lifeform",
  "O3StomataSens",
  "InitialCommunitiesSpinup",
  "PressureHeadCalculationMethod",
  "PARunits",
  "SoilType",
  "ClimateFileName"
)

## O3StomataSens values PnET-Succession accepts when the climate has ozone (Cohort.cs:1324-1343).
.pnetO3StomataSens <- c("Sensitive", "Sens", "Tolerant", "Tol", "Intermediate", "Int")

## Lifeform terms of which a value may name one, as case-insensitive substrings (Names.cs:76,
## 186-205).
.pnetLifeforms <- c("dark", "light", "decid", "ground", "open")

## InitialCommunitiesSpinup values, compared ignoring case (SiteCohorts.cs:391-412).
.pnetSpinup <- c("Spinup", "NoSpinup", "SpinupLayers", "SpinupLayersRescale")

## Shipped defaults of the species keys the relation checks read
## (deploy/Defaults/PnETGenericDefaultParameters.txt, Extension-PnET-Succession a1b02ac).
.pnetSpeciesDefaults <- c(
  H1 = 0,
  H2 = 3.64,
  H3 = 150,
  H4 = 150,
  PsnTMax = -9999,
  MaxLAI = -9999,
  FrActWd = 0.00004,
  O3StomataSens = NA
)

## Error listing every value in `x` that PnET-Succession would reject, after a warning listing
## those it replaces or leaves unused; see .pnetValueProblems().
.pnetCheckValues <- function(x, rows, what) {
  p <- .landisProblems()
  w <- .landisProblems()
  .pnetValueProblems(p, w, x, rows)
  if (length(w$messages()) > 0L) {
    warning(what, " values: ", paste(w$messages(), collapse = "; "), call. = FALSE)
  }
  p$stop_if_any(paste(what, "values"))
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
#' files, the Saxton and Rawls soil table, the disturbance-reductions table and
#' the output-sites file.
#' Lines starting with `>>` and text after `<<` are comments.
#'
#' @param file Path to the file.
#'
#' @returns A list with elements:
#'   - `type`: the `LandisData` value, e.g. `"PnETSpeciesParameters"`;
#'   - `table`: a tibble. For files of name and value pairs (the main and
#'     generic files) its columns are `name` and `value`, both character, with
#'     names as written. For row tables (species, ecoregion, Saxton and Rawls,
#'     disturbance reductions, output sites) the first column is named
#'     `SpeciesCode`, `EcoregionName`, `SoilCode`, `Pool` or `Site`, the others
#'     keep their header names, and columns whose values are all numbers are
#'     converted to double, except those PnET-Succession reads as text (e.g.
#'     `SoilType`, `ClimateFileName`) and whole-number columns (e.g.
#'     `PrecipEvents`) with a value written otherwise than as a whole number.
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
  ## so an ecoregion named "01" is not read back as 1; likewise the columns read as text, and a
  ## whole-number column with a value such as 5.0, which the parser refuses
  keys <- .pnetKeyMatch(header, c(.pnetSpeciesKeys, .pnetGenericOnlyKeys, .pnetEcoregionKeys))
  cols <- lapply(seq_along(header), function(j) {
    x <- vapply(rows, `[`, character(1), j)
    k <- keys[[j]]
    if (j == 1L || isTRUE(k %in% .pnetTextKeys)) {
      x
    } else if (!is.na(k) && isTRUE(.pnetRanges[[k]][[3L]] == 1) && !all(.pnetIsWholeText(x))) {
      x
    } else {
      .pnetAsNumber(x)
    }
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
#'   while `climate_config` is `FALSE` (checked when `ecoregion` is given);
#' - `Latitude` set per ecoregion while `climate_config` is `TRUE`: the climate
#'   library reads a single value;
#' - a value the extension cannot parse or rejects: a number where one is read
#'   (`true` or `false` for its switches), outside the range it enforces (e.g.
#'   `MaxCanopyLayers` a whole number from 0 to 20, `IMAX` from 1 to 65535,
#'   `Timestep` from 1 to 255, `StartYear` from 1 to 9999), a whole number
#'   written with a decimal point or an exponent (`5.0`, `1e3`), `PARunits`
#'   other than `umol` or `W/m2`, or a `Lifeform` naming two of `dark`,
#'   `light`, `decid`, `ground` and `open`;
#' - a `SpinUpWaterStress` or `PrecipEventsWithReplacement` the extension would
#'   read as its default against what is written: it compares them, case
#'   included, with `true` or `yes`, and `false` or `no`;
#' - a value the extension divides by: `HalfSat`, `DNSC` and `CFracBiomass` of
#'   0 or less, `FracBelowG` of 1 or more, `MaxLAI` of 0 or less other than
#'   -9999;
#' - for each species, `PsnTMin` not below `PsnTOpt`, `PsnTMax` not above it
#'   (unless -9999), or `FrActWd` of 0 or less where `MaxLAI` is -9999, taking
#'   each value from the species file, else the generic file, else the shipped
#'   default.
#'
#' It warns when `H1 <= H2 <= H3 <= H4` does not hold for a species, as the
#' extension then builds its water-stress curve from values out of order; on an
#' unknown `InitialCommunitiesSpinup`, for which the extension uses
#' `SpinupLayers` where a community gives biomass; and on an unknown
#' `O3StomataSens`, which stops the extension only if the climate has ozone.
#'
#' The `Latitude` and `ClimateFileName` checks are skipped when `main` names a
#' generic or ecoregion file that is not given, since that file could set the
#' parameter. [validate_landis_scenario()] also checks the files against the
#' scenario's species, ecoregions, maps and years.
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

  ## Latitude with the climate library: read as a single value (ClimateRegionData.cs:32)
  et <- files$ecoregion$table
  if (isTRUE(climate_config) && "latitude" %in% tolower(names(et)[-1L]) && nrow(et) > 1L) {
    problems <- c(
      problems,
      paste0(
        "Latitude is set per ecoregion in ",
        labels[["ecoregion"]],
        ", but with a ClimateConfigFile PnET-Succession reads a single value: set it in the main ",
        "or generic file"
      )
    )
  }

  ## values, as the parser reads them
  vp <- .landisProblems()
  vw <- .landisProblems()
  for (nm in names(files)) {
    x <- files[[nm]]
    prefix <- paste0(labels[[nm]], ": ")
    if (tolower(x$type) %in% tolower(names(.pnetRowTableKeys))) {
      .pnetValueProblems(vp, vw, as.list(x$table[-1L]), x$table[[1L]], prefix)
    } else {
      .pnetValueProblems(
        vp,
        vw,
        stats::setNames(as.list(x$table$value), x$table$name),
        NULL,
        prefix
      )
    }
  }
  problems <- c(problems, vp$messages())
  warnings <- vw$messages()

  ## relations between species values, each from the species file, else the generic file, else
  ## the shipped default: the photosynthesis temperature curve divides by (PsnTMax - PsnTMin) / 2
  ## squared and is 0 outside PsnTMin to PsnTMax (EcoregionPnETVariables.cs:207-216), with PsnTMax
  ## -9999 meaning PsnTOpt + (PsnTOpt - PsnTMin); MaxLAI -9999 is derived by dividing by FrActWd
  ## (SpeciesPnET.cs:237-241); H1-H4 build the water-stress curve unchecked (Cohort.cs:1596-1612)
  if (!is.null(files$species)) {
    sp <- as.character(files$species$table[[1L]])
    val <- function(k) {
      suppressWarnings(as.numeric(.pnetSpeciesValue(files$species, files$generic, k)))
    }
    num <- function(x) as.character(x)
    tmin <- val("PsnTMin")
    topt <- val("PsnTOpt")
    tmax <- val("PsnTMax")
    rp <- .landisProblems()
    rp$add(
      tmin >= topt,
      "PsnTMin must be below PsnTOpt",
      sp,
      paste0(num(tmin), ", PsnTOpt ", num(topt))
    )
    rp$add(
      tmax != -9999 & tmax <= topt,
      "PsnTMax must be above PsnTOpt, or -9999",
      sp,
      paste0(num(tmax), ", PsnTOpt ", num(topt))
    )
    fractwd <- val("FrActWd")
    rp$add(
      val("MaxLAI") == -9999 & fractwd <= 0,
      "FrActWd must be above 0 where MaxLAI is -9999",
      sp,
      num(fractwd)
    )
    problems <- c(problems, paste0(labels[["species"]], ": ", rp$messages(), recycle0 = TRUE))

    h <- lapply(c(H1 = "H1", H2 = "H2", H3 = "H3", H4 = "H4"), val)
    hp <- .landisProblems()
    hp$add(
      h$H1 > h$H2 | h$H2 > h$H3 | h$H3 > h$H4,
      "H1 <= H2 <= H3 <= H4 does not hold, so the water-stress curve is out of order",
      sp,
      paste0("H1 ", num(h$H1), ", H2 ", num(h$H2), ", H3 ", num(h$H3), ", H4 ", num(h$H4))
    )
    warnings <- c(warnings, hp$messages())
  }

  if (length(warnings) > 0L) {
    warning(
      "PnET-Succession parameter files:\n",
      paste0("  - ", warnings, collapse = "\n"),
      call. = FALSE
    )
  }
  if (length(problems) > 0L) {
    stop("PnET-Succession parameter files:\n", paste0("  - ", problems, collapse = "\n"))
  }
  invisible(TRUE)
}

## Add to the .landisProblems() `p` every value in `x` that PnET-Succession would reject or
## misread, and to `w` those it replaces with a default or uses only with ozone in the climate. `x`
## is a named list of columns (or single values) as written, keys in any case; keys this does not
## know are skipped. `rows` labels the elements of each column, or NULL for single values, which are
## then listed themselves. `prefix` starts each message.
.pnetValueProblems <- function(p, w, x, rows = NULL, prefix = "") {
  keys <- c(.pnetSpeciesKeys, .pnetGenericOnlyKeys, .pnetEcoregionKeys, "Timestep", "StartYear")
  for (nm in names(x)) {
    k <- .pnetKeyMatch(nm, keys)
    if (is.na(k)) {
      next
    }
    s <- as.character(x[[nm]])
    ids <- if (is.null(rows)) s else as.character(rows)
    detail <- if (is.null(rows)) NULL else s
    add <- function(bad, why, to = p) {
      to$add(bad & !is.na(s), paste0(prefix, k, " ", why), ids, detail)
    }
    if (k %in% .pnetTextKeys) {
      if (k == "PARunits") {
        add(!s %in% c("umol", "W/m2"), "must be umol or W/m2")
      } else if (k == "InitialCommunitiesSpinup") {
        ## an unknown value is reported on the console, and SpinupLayers used where a community
        ## gives biomass (SiteCohorts.cs:391-412)
        add(
          !tolower(s) %in% tolower(.pnetSpinup),
          paste0(
            "is none of ",
            .pnetOr(.pnetSpinup),
            ", so PnET-Succession uses SpinupLayers where a community gives biomass and Spinup ",
            "elsewhere"
          ),
          w
        )
      } else if (k == "Lifeform") {
        n <- vapply(
          tolower(s),
          function(l) sum(vapply(.pnetLifeforms, grepl, logical(1), x = l, fixed = TRUE)),
          integer(1)
        )
        add(n > 1L, paste("names more than one of", paste(.pnetLifeforms, collapse = ", ")))
      } else if (k == "O3StomataSens") {
        add(
          !s %in% c(.pnetO3StomataSens, "NA"),
          paste0(
            "is none of ",
            paste(.pnetO3StomataSens, collapse = ", "),
            " or NA, so PnET-Succession stops if the climate has ozone"
          ),
          w
        )
      }
      next
    }
    ## read as text and compared, case included, with "true"/"yes" (SpinUpWaterStress, default
    ## false) or "false"/"no" (PrecipEventsWithReplacement, default true), so any other value,
    ## "True" among them, is taken as the default (Cohort.cs:1285-1286, SiteCohorts.cs:319-322);
    ## the other .pnetBooleanKeys go through bool.Parse, which ignores case
    if (k == "SpinUpWaterStress") {
      add(
        !s %in% c("true", "yes") & !tolower(s) %in% c("false", "no"),
        "is read as false unless written true or yes, in lower case"
      )
      next
    }
    if (k == "PrecipEventsWithReplacement") {
      add(
        !s %in% c("false", "no") & !tolower(s) %in% c("true", "yes"),
        "is read as true unless written false or no, in lower case"
      )
      next
    }
    if (k %in% .pnetBooleanKeys) {
      add(!tolower(s) %in% c("true", "false"), "must be true or false")
      next
    }
    n <- suppressWarnings(as.numeric(s))
    if (k == "Parallel") {
      add(
        !s %in% c("true", "false") & (is.na(n) | n < 1 | !.pnetIsWholeText(s)),
        "must be true, false or a whole number of 1 or more"
      )
      next
    }
    if (any(is.na(n) & !is.na(s))) {
      add(is.na(n), "must be a number")
      next
    }
    r <- .pnetRanges[[k]]
    if (!is.null(r)) {
      whole <- r[[3L]] == 1
      add(
        n < r[[1L]] | n > r[[2L]] | (whole & n != round(n)),
        paste0(
          "must be ",
          if (whole) "a whole number" else "a number",
          .rangeText(r[[1L]], r[[2L]])
        )
      )
      if (whole) {
        add(
          n == round(n) & !.pnetIsWholeText(s),
          "must be written as a whole number, with no decimal point or exponent"
        )
      }
    }
    ## divisors (Cohort.cs:798, 807, 880, 922, 1097, 1586-1593); FrActWd only where MaxLAI is -9999,
    ## checked with the species relations in check_pnet_parameters()
    if (k %in% c("HalfSat", "DNSC", "CFracBiomass")) {
      add(n <= 0, "must be above 0")
    } else if (k == "FracBelowG") {
      add(n >= 1, "must be below 1")
    } else if (k == "MaxLAI") {
      add(n <= 0 & n != -9999, "must be above 0, or -9999 to derive it from FrActWd")
    }
  }
  invisible(p)
}

## "a, b, c or d"
.pnetOr <- function(x) {
  if (length(x) < 2L) {
    return(x)
  }
  paste(paste(x[-length(x)], collapse = ", "), "or", x[length(x)])
}

## The value of species key `key` for each species of the species file `species` (a value of
## read_pnet_parameters()): its column there, else the generic file's value, else the shipped
## default in .pnetSpeciesDefaults, else NA. Character, as written.
.pnetSpeciesValue <- function(species, generic, key) {
  st <- species$table
  n <- nrow(st)
  j <- which(tolower(names(st)[-1L]) == tolower(key)) + 1L
  if (length(j) > 0L) {
    return(as.character(st[[j[[1L]]]]))
  }
  if (!is.null(generic)) {
    i <- which(tolower(generic$table$name) == tolower(key))
    if (length(i) > 0L) {
      return(rep(generic$table$value[[i[[1L]]]], n))
    }
  }
  rep(
    if (key %in% names(.pnetSpeciesDefaults)) {
      as.character(.pnetSpeciesDefaults[[key]])
    } else {
      NA_character_
    },
    n
  )
}

## The ClimateFileName values set in any of `files`, values of read_pnet_parameters() (NULL
## elements skipped), as written.
.pnetClimateFileNames <- function(files) {
  out <- character(0)
  for (x in files) {
    if (is.null(x)) {
      next
    }
    if (tolower(x$type) %in% tolower(names(.pnetRowTableKeys))) {
      j <- which(tolower(names(x$table)[-1L]) == "climatefilename") + 1L
      if (length(j) > 0L) {
        out <- c(out, as.character(x$table[[j[[1L]]]]))
      }
    } else {
      out <- c(out, x$table$value[tolower(x$table$name) == "climatefilename"])
    }
  }
  unique(out[!is.na(out)])
}

## TRUE where `s` is written as a whole number, as ushort.Parse, byte.Parse and Int32.TryParse read
## one: digits with an optional sign, no decimal point or exponent.
.pnetIsWholeText <- function(s) {
  grepl("^[[:space:]]*[+-]?[0-9]+[[:space:]]*$", as.character(s))
}
