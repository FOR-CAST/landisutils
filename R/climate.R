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
#'   otherwise as comments;
#' - `FineFuelMoistureCode`;
#' - `DuffMoistureCode`;
#' - `DroughtCode`;
#' - `FirstDayFire`;
#' - `LastDayFire`;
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
  dots$AtmosphericPressure <- dots$AtmosphericPressure %||% 100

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
      glue::glue(">> AtmosphericPressure      {dots$AtmosphericPressure}"), ## TODO: uncomment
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
#' Simple wrapper around [utils::write.csv()].
#'
#' @param df data.frame corresponding to Climate Input Data table
#'
#' @template param_file
#'
#' @template return_file
#'
#' @export
writeClimateData <- function(df, file) {
  write.csv(df, file, quote = FALSE, row.names = FALSE)

  return(file)
}
