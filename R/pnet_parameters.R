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
  "SpinupLayersRescale",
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

  cols <- lapply(seq_along(header), function(j) {
    .pnetAsNumber(vapply(rows, `[`, character(1), j))
  })
  names(cols) <- header
  table <- tibble::as_tibble(cols)

  list(type = type, table = table)
}
