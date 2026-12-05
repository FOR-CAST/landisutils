#' Create `ClimateConfigFile`
#'
#' @template param_path
#'
#' @param ... additional climate config arguments:
#' - `ClimateTimeSeries` (required);
#' - `ClimateFile` (required);
#' - `SpinUpClimateTimeSeries` (required);
#' - `SpinUpClimateFile` (required);
#' - `GenerateClimateOutputFiles`;
#' - `UsingFireClimate`; when yes, the next five are written as settings,
#'   otherwise as comments, and `ClimateTimeSeries` must be a `Daily_` series
#'   (the Climate Library computes fire weather only from daily data);
#' - `FineFuelMoistureCode` (a whole number from 0 to 102);
#' - `DuffMoistureCode` (0 to 500);
#' - `DroughtCode` (0 to 365);
#' - `FirstDayFire` (day of year, 1 to 365);
#' - `LastDayFire` (day of year, from `FirstDayFire` to 365);
#' - `AtmosphericPressure` (kPa, a whole number from 30 to 120); written as a
#'   setting only when given. Give it when the climate file has specific
#'   humidity but no relative humidity: the library computes relative humidity
#'   from it.
#'
#' @return `LandisClimateConfig` object
#'
#' @seealso Used by succession extensions that share a top-level climate
#'   library: [BiomassSuccession], [DGSSuccession], [NECNSuccession],
#'   and (optionally) [PnETSuccession].
#'
#' @export
#'
prepClimateConfig <- function(path, ...) {
  dots <- list(...)

  ## Daily or Monthly, then RandomYears, AverageAllYears or SequencedYears: the Climate Library
  ## stops on any other name. Its parser also lists Monthly_AverageWithVariation, but the library
  ## then fails to split it into those two parts, so LANDIS-II stops at start-up.
  allowedTimeSeries <- c(
    "Daily_AverageAllYears",
    "Daily_RandomYears",
    "Daily_SequencedYears",
    "Monthly_AverageAllYears",
    "Monthly_RandomYears",
    "Monthly_SequencedYears"
  )

  ## The Climate Library requires all four. `NULL %in% x` is logical(0), which stopifnot() passes,
  ## so each time series needs its own NULL check.
  stopifnot(
    !is.null(dots$ClimateFile),
    !is.null(dots$SpinUpClimateFile),
    !is.null(dots$ClimateTimeSeries),
    !is.null(dots$SpinUpClimateTimeSeries),
    dots$ClimateTimeSeries %in% allowedTimeSeries,
    dots$SpinUpClimateTimeSeries %in% allowedTimeSeries
  )

  dots$GenerateClimateOutputFiles <- yesno(dots$GenerateClimateOutputFiles %||% "yes")
  dots$UsingFireClimate <- yesno(dots$UsingFireClimate %||% "no")

  dots$FineFuelMoistureCode <- dots$FineFuelMoistureCode %||% 100 ## 85
  dots$DuffMoistureCode <- dots$DuffMoistureCode %||% 100 ## 6
  dots$DroughtCode <- dots$DroughtCode %||% 100 ## 15
  dots$FirstDayFire <- dots$FirstDayFire %||% 30
  dots$LastDayFire <- dots$LastDayFire %||% 320
  .checkClimateConfig(dots)

  ## optional; a setting only when given (the library reads it whether or not fire climate is on)
  atm <- if (is.null(dots$AtmosphericPressure)) {
    ">> AtmosphericPressure      100"
  } else {
    glue::glue("AtmosphericPressure         {dots$AtmosphericPressure}")
  }

  ## ensure *relative* file paths inserted into config files
  dots$ClimateFile <- fs::path_rel(dots$ClimateFile, path)
  dots$SpinUpClimateFile <- fs::path_rel(dots$SpinUpClimateFile, path)

  ## The Climate Library reads the five fire-weather start values only when UsingFireClimate is yes,
  ## and then requires all five. Otherwise they are written as `>>` comments, which it skips.
  fire <- if (identical(dots$UsingFireClimate, "yes")) "" else ">> "

  ## based on sample file:
  ## https://github.com/LANDIS-II-Foundation/Extension-Biomass-Succession/blob/master/
  ##   testings/CoreV8.0-BiomassSuccession7.0/biomass-succession_ClimateGenerator.txt
  file <- file.path(path, "climate-config.txt")
  writeLines(
    c(
      insertLandisData("Climate Config"),
      glue::glue("ClimateTimeSeries           {dots$ClimateTimeSeries}"),
      glue::glue("ClimateFile                 {dots$ClimateFile}"),
      glue::glue(""),
      glue::glue("SpinUpClimateTimeSeries     {dots$SpinUpClimateTimeSeries}"),
      glue::glue("SpinUpClimateFile           {dots$SpinUpClimateFile}"),
      glue::glue(""),
      glue::glue("GenerateClimateOutputFiles  {dots$GenerateClimateOutputFiles}"),
      glue::glue(
        "UsingFireClimate            {dots$UsingFireClimate}  << Optional parameter; default is no."
      ),
      glue::glue(""),
      glue::glue("{fire}FineFuelMoistureCode        {dots$FineFuelMoistureCode}"),
      glue::glue("{fire}DuffMoistureCode            {dots$DuffMoistureCode}"),
      glue::glue("{fire}DroughtCode                 {dots$DroughtCode}"),
      glue::glue("{fire}FirstDayFire                {dots$FirstDayFire}"),
      glue::glue("{fire}LastDayFire                 {dots$LastDayFire}"),
      atm,
      glue::glue("") ## add blank line after each item group
    ),
    file
  )

  cc <- LandisClimateConfig$new(path = path)
  cc$add_file(basename(file))
  cc$add_file(dots$ClimateFile)
  cc$add_file(dots$SpinUpClimateFile)

  return(cc)
}

#' Specify `ClimateConfigFile`
#'
#' @template param_file
#'
#' @template return_insert
#'
#' @export
insertClimateConfigFile <- function(file) {
  c(
    glue::glue("ClimateConfigFile    \"{file}\""),
    glue::glue("") ## add blank line after each item group
  )
}

#' Write LANDIS-II Climate Input File to disk
#'
#' Checks the table as the LANDIS-II Climate Library reads it, then writes it
#' with [utils::write.csv()]. The columns must start `Year`, `Month`, `Variable`
#' (monthly data) or `Year`, `Month`, `Day`, `Variable` (daily data), followed
#' by one column per ecoregion. Each year needs 12 months (or 365 or 366 days);
#' minimum and maximum temperature and precipitation are needed at every time
#' step, and any other variable at every time step or none.
#'
#' @param df data.frame corresponding to Climate Input Data table
#'
#' @template param_file
#'
#' @template return_file
#'
#' @export
writeClimateData <- function(df, file) {
  .checkClimateTable(df)
  write.csv(df, file, quote = FALSE, row.names = FALSE)

  return(file)
}

## Climate variable names the Climate Library reads, lower-cased with "_" removed (Library-Climate
## src/ClimateDataParser.cs:143-231). "dewpoint" is left out: only builds after v6 read it.
.climateVariables <- c(
  "mintemp",
  "tmin",
  "maxtemp",
  "tmax",
  "temp",
  "ppt",
  "precip",
  "winddirection",
  "windspeed",
  "windeasting",
  "windnorthing",
  "ndep",
  "ndeposition",
  "co2",
  "minrh",
  "maxrh",
  "rh",
  "sh",
  "specifichumidity",
  "pet",
  "par",
  "o3",
  "ozone",
  "swr",
  "shortwaveradiation"
)

## Check the climate config values the Climate Library reads (Library-Climate 39a520c,
## src/Utility/InputParameters.cs:132-208, taking the lower limit of its v5, v6 and current builds):
## the five fire-weather start values are ints, read only when UsingFireClimate is yes; fire weather
## is computed only from daily data (ClimateDataParser.cs:426-431); AtmosphericPressure is an int
## from 30 to 120 kPa.
.checkClimateConfig <- function(dots) {
  probs <- .landisProblems()
  whole <- function(x, lo, hi) {
    length(x) == 1L && is.numeric(x) && is.finite(x) && x == round(x) && x >= lo && x <= hi
  }
  check <- function(key, lo, hi) {
    probs$add(
      !whole(dots[[key]], lo, hi),
      sprintf("%s must be a whole number from %s to %s", key, lo, hi),
      key,
      deparse1(dots[[key]])
    )
  }
  if (identical(dots$UsingFireClimate, "yes")) {
    check("FineFuelMoistureCode", 0, 102)
    check("DuffMoistureCode", 0, 500)
    check("DroughtCode", 0, 365)
    check("FirstDayFire", 1, 365)
    first <- if (whole(dots$FirstDayFire, 1, 365)) dots$FirstDayFire else 1
    check("LastDayFire", first, 365)
    probs$add(
      !startsWith(dots$ClimateTimeSeries, "Daily_"),
      "UsingFireClimate needs a Daily_ ClimateTimeSeries: fire weather is computed only from daily data",
      "ClimateTimeSeries",
      dots$ClimateTimeSeries
    )
  }
  if (!is.null(dots$AtmosphericPressure)) {
    check("AtmosphericPressure", 30, 120)
  }
  probs$stop_if_any("climate configuration")
}

## Check a climate table as the Climate Library reads it (Library-Climate 39a520c,
## src/ClimateDataParser.cs):
## - :54-59: the columns start Year,Month,Variable (monthly) or Year,Month,Day,Variable (daily);
## - :47, :61-67: spaces are stripped from every row, so an ecoregion name with one never matches;
## - :80-84: a time step and Variable may appear once (compared without regard to case);
## - :93-97: every value must parse as a number (NA, NaN and Inf do not);
## - :143-231: Variable must be a name the library knows;
## - :249-253: each year has 12 months (monthly) or 365 or 366 days (daily);
## - :352-420: Tmin, Tmax and precipitation at every time step; any other variable at all or none.
.checkClimateTable <- function(df) {
  df <- as.data.frame(df)
  daily <- "Day" %in% names(df)
  keys <- if (daily) c("Year", "Month", "Day", "Variable") else c("Year", "Month", "Variable")
  if (!identical(names(df)[seq_along(keys)], keys)) {
    stop(
      "climate table columns must start ",
      paste(keys, collapse = ", "),
      if (daily) " (daily data)" else " (monthly data)",
      ", not ",
      paste(names(df), collapse = ", "),
      call. = FALSE
    )
  }

  probs <- .landisProblems()
  ecos <- setdiff(names(df), keys)
  probs$add(length(ecos) == 0L, "climate table has no ecoregion columns", "table")
  probs$add(grepl("[[:space:]]", ecos), "ecoregion column names must not contain spaces", ecos)
  bad <- vapply(ecos, function(e) sum(!is.finite(suppressWarnings(as.numeric(df[[e]])))), 0)
  probs$add(
    bad > 0,
    "values must be finite numbers",
    ecos,
    paste(bad, ifelse(bad == 1, "value", "values"))
  )

  orig <- as.character(df$Variable)
  var <- tolower(gsub("_", "", orig))
  unknown <- unique(orig[!var %in% .climateVariables])
  probs$add(rep(TRUE, length(unknown)), "Variable names the Climate Library does not read", unknown)

  ts <- do.call(paste, unname(as.list(df[setdiff(keys, "Variable")])))
  probs$add(duplicated(paste(ts, var)), "repeated time step and Variable", paste(ts, orig))

  per_year <- tapply(if (daily) paste(df$Month, df$Day) else df$Month, df$Year, \(x) {
    length(unique(x))
  })
  probs$add(
    !per_year %in% (if (daily) c(365, 366) else 12),
    if (daily) "years without 365 or 366 days" else "years without 12 months",
    names(per_year)
  )

  steps <- unique(ts)
  required <- list(
    Tmin = c("mintemp", "tmin"),
    Tmax = c("maxtemp", "tmax"),
    precip = c("ppt", "precip")
  )
  missing <- vapply(required, \(g) sum(!steps %in% ts[var %in% g]), 0)
  probs$add(
    missing > 0,
    "Tmin, Tmax and precip are needed at every time step",
    names(required),
    paste(missing, "missing")
  )
  other <- setdiff(unique(var[var %in% .climateVariables]), unlist(required))
  partial <- vapply(other, \(v) length(unique(ts[var == v])) < length(steps), TRUE)
  probs$add(
    partial,
    "other variables must be given at every time step or none",
    orig[match(other, var)]
  )
  probs$stop_if_any("climate data")
}
