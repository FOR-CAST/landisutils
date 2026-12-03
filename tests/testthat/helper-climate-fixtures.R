## Small fixtures for the climate fetch and assembly tests (test-climate_daily_biosim.R,
## test-climate_monthly_*.R). Nothing here touches the network: the tests mock the one external
## call each fetcher makes and feed it these objects.

## Two ecoregions side by side in lon/lat: "A" west of -122.5, "B" east of it.
climate_fixture_study_area <- function() {
  sq <- function(xmin, xmax) {
    sf::st_polygon(list(rbind(c(xmin, 53), c(xmax, 53), c(xmax, 54), c(xmin, 54), c(xmin, 53))))
  }
  sf::st_sf(
    PolyID = c("A", "B"),
    geometry = sf::st_sfc(sq(-123, -122.5), sq(-122.5, -122), crs = 4326)
  )
}

## A 2 x 4 lon/lat grid over the study area, its cell edges on the ecoregion boundary. Cells
## 1, 2, 5 and 6 lie in "A", cells 3, 4, 7 and 8 in "B". Elevation is 100 m x the cell number.
climate_fixture_elev <- function() {
  r <- terra::rast(
    nrows = 2,
    ncols = 4,
    xmin = -123,
    xmax = -122,
    ymin = 53,
    ymax = 54,
    crs = "EPSG:4326"
  )
  terra::values(r) <- 100 * seq_len(terra::ncell(r))
  r
}

## Cell membership of the fixture grid, for computing expected ecoregion means.
climate_fixture_cells <- list(A = c(1, 2, 5, 6), B = c(3, 4, 7, 8))

## One location batch as create_locations_df() returns it: cells 1 ("A") and 3 ("B").
climate_fixture_locations <- function(batch_id = 0) {
  data.frame(
    ID = c(1, 3),
    Longitude = c(-122.875, -122.375),
    Latitude = c(53.75, 53.75),
    Elevation = c(100, 300),
    EcoID = c("A", "B"),
    BatchID = batch_id
  )
}

## Records every call a fake makes: `log$n` calls so far, `log$args` the arguments of each.
climate_call_log <- function() {
  log <- new.env(parent = emptyenv())
  log$n <- 0L
  log$args <- list()
  log
}

climate_log_call <- function(log, args) {
  log$n <- log$n + 1L
  log$args[[log$n]] <- args
  invisible(NULL)
}

## Stand-in for .biosim_generate_weather(modelNames = "ClimaticEx_Daily"): two days (1 January and
## 1 February) per requested cell, every value a function of the cell id and the day so expected
## ecoregion means can be computed from climate_fixture_cells.
fake_biosim_daily <- function(log) {
  function(...) {
    args <- list(...)
    climate_log_call(log, args)
    d <- expand.grid(KeyID = args$id, Month = c(1L, 2L))
    d$Year <- args$fromYr
    d$Day <- 1L
    d$Prcp <- d$KeyID + d$Month ## mm
    d$Tmin <- -d$KeyID
    d$Tmax <- d$KeyID
    d$Tair <- 0
    d$RelH <- 50
    d$WndS <- 3.6 * d$KeyID ## km/h
    d$WndD <- 180
    d$SRad <- 10
    list(ClimaticEx_Daily = d)
  }
}

## Stand-in for .biosim_generate_weather(modelNames = c("Climatic_Monthly",
## "ClimaticWind_Monthly")): months 1 and 2 per requested cell. Wind blows from 90 degrees in
## January and from 350 and 10 degrees equally in February (circular mean 0, arithmetic mean 180).
fake_biosim_monthly <- function(log) {
  function(...) {
    args <- list(...)
    climate_log_call(log, args)
    cm <- expand.grid(KeyID = args$id, Month = c(1L, 2L))
    cm$Year <- args$fromYr
    cm$TotalPrcp <- 10 * cm$KeyID + cm$Month ## mm
    cm$MeanTmin <- -cm$KeyID
    cm$MeanTmax <- cm$KeyID
    cm$MeanTair <- 0
    cm$MeanRelH <- 60
    cm$TotalRadiation <- 100

    wind <- cm[, c("KeyID", "Year", "Month")]
    wind$WindSpeed <- 3.6 * wind$KeyID ## km/h
    deg_cols <- paste0("W", seq(0, 350, by = 10))
    freq <- matrix(0, nrow = nrow(wind), ncol = length(deg_cols), dimnames = list(NULL, deg_cols))
    freq[wind$Month == 1L, "W90"] <- 1
    freq[wind$Month == 2L, c("W350", "W10")] <- 1
    wind <- cbind(wind, as.data.frame(freq))

    list(Climatic_Monthly = cm, ClimaticWind_Monthly = wind)
  }
}

## Expected mean of f(cell id) over each fixture ecoregion.
climate_fixture_eco_mean <- function(f) {
  vapply(climate_fixture_cells, function(ids) mean(f(ids)), numeric(1))
}
