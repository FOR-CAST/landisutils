## Real BioSIM / climr fetches can take many hours against a fine elevation
## raster (BioSIM batches scale with raster cell count; climr also downloads
## multi-GB GCM rasters in projection mode), which causes R CMD check to
## hang. Tests that hit those services skip by default and opt in via
## `LANDISUTILS_RUN_NETWORK_TESTS=true`. To keep opt-in runs reasonable we
## also pass a coarse `z = 6` to the prep_*() functions so the elevation
## raster shrinks to ~1 BioSIM batch over `test_ecoregionPolys`. Pure-
## validation tests further down do not call this helper and always run.
##
## climr's projection mode still pulls multi-GB GCM rasters regardless of
## bbox / `z`, so even with the env var set that one test takes longer than
## the BioSIM ones. If it becomes a problem, mock `climr::downscale()` or
## move it to an out-of-band integration job.

.skip_unless_network_tests <- function() {
  testthat::skip_on_cran()
  if (!isTRUE(as.logical(Sys.getenv("LANDISUTILS_RUN_NETWORK_TESTS", "false")))) {
    testthat::skip("Set LANDISUTILS_RUN_NETWORK_TESTS=true to run BioSIM/climr fetch tests.")
  }
}

testthat::test_that("BioSIM daily-climate pipeline produces wide LANDIS-II table", {
  .skip_unless_network_tests()
  testthat::skip_if_not_installed("BioSIM")
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("elevatr")
  testthat::skip_if_not_installed("furrr")
  testthat::skip_if_not_installed("sf")
  testthat::skip_if_offline()

  tmp_pth <- local_climate_test_cache("test_climate_biosim_")

  ecoregionPolys <- landisutils::test_ecoregionPolys
  clim_years <- 2018L

  daily_weather <- prep_daily_weather(
    vars = c("prcp", "tmax", "tmin"),
    years = clim_years,
    studyArea = ecoregionPolys,
    id = "PolyID",
    z = 6
  )

  testthat::expect_s3_class(daily_weather, "tbl_df")
  testthat::expect_true(all(c("Year", "Month", "Day", "Variable") %in% names(daily_weather)))
  testthat::expect_setequal(unique(daily_weather$Variable), c("precip", "Tmin", "Tmax"))
  testthat::expect_true(all(daily_weather$Year == clim_years))
})

testthat::test_that("assemble_climate_library_file_scf() produces SCF-shaped Variable column", {
  .skip_unless_network_tests()
  testthat::skip_if_not_installed("BioSIM")
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("elevatr")
  testthat::skip_if_not_installed("furrr")
  testthat::skip_if_not_installed("sf")
  testthat::skip_if_offline()

  tmp_pth <- local_climate_test_cache("test_climate_biosim_scf_")

  ecoregionPolys <- landisutils::test_ecoregionPolys
  clim_years <- 2018L

  ## populate the BioSIM cache with the 5 variables Social Climate Fire needs
  prep_daily_weather(
    vars = c("prcp", "tmax", "tmin", "ws", "wnddir"),
    years = clim_years,
    studyArea = ecoregionPolys,
    id = "PolyID",
    z = 6
  )

  sa_hash <- landisutils:::.studyArea_hash(ecoregionPolys)
  scenario_tag <- landisutils:::.biosim_scenario_tag("RCP45", "RCM4")
  dataset_path <- file.path(tmp_pth, "ClimaticEx_Daily", sa_hash, scenario_tag)

  scf_df <- assemble_climate_library_file_scf(
    dataset_path = dataset_path,
    vars = c("Prcp", "Tmin", "Tmax", "WndS", "WndD"),
    id_col = "EcoID"
  )

  testthat::expect_s3_class(scf_df, "tbl_df")
  testthat::expect_true(all(c("Year", "Month", "Day", "Variable") %in% names(scf_df)))
  testthat::expect_setequal(
    unique(scf_df$Variable),
    c("precip", "mintemp", "maxtemp", "windspeed", "winddirection")
  )
  testthat::expect_true(all(scf_df$Year == clim_years))

  ## SCF helper must not perturb the LANDIS-flavoured assembly
  landis_df <- assemble_climate_library_file(
    dataset_path = dataset_path,
    vars = c("Prcp", "Tmin", "Tmax", "WndS", "WndD"),
    id_col = "EcoID"
  )
  testthat::expect_setequal(
    unique(landis_df$Variable),
    c("precip", "Tmin", "Tmax", "windSpeed", "windDirection")
  )
})

testthat::test_that("BioSIM monthly-climate pipeline produces wide LANDIS-II table", {
  .skip_unless_network_tests()
  testthat::skip_if_not_installed("BioSIM")
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("elevatr")
  testthat::skip_if_not_installed("furrr")
  testthat::skip_if_not_installed("sf")
  testthat::skip_if_offline()

  tmp_pth <- local_climate_test_cache("test_climate_biosim_monthly_")

  ecoregionPolys <- landisutils::test_ecoregionPolys
  clim_years <- 2018L

  monthly_weather <- prep_monthly_weather_biosim(
    vars = c("prcp", "tmax", "tmin", "ws", "wnddir"),
    years = clim_years,
    studyArea = ecoregionPolys,
    id = "PolyID",
    z = 6
  )

  testthat::expect_s3_class(monthly_weather, "tbl_df")
  testthat::expect_true(all(c("Year", "Month", "Variable") %in% names(monthly_weather)))
  testthat::expect_false("Day" %in% names(monthly_weather))
  testthat::expect_setequal(
    unique(monthly_weather$Variable),
    c("precip", "Tmin", "Tmax", "windSpeed", "windDirection")
  )
  testthat::expect_true(all(monthly_weather$Year == clim_years))
  testthat::expect_setequal(unique(monthly_weather$Month), 1:12)

  ## wind direction must stay within [0, 360) after circular-mean summarisation
  eco_cols <- setdiff(names(monthly_weather), c("Year", "Month", "Variable"))
  wnddir_vals <- monthly_weather[monthly_weather$Variable == "windDirection", eco_cols] |>
    unlist(use.names = FALSE)
  testthat::expect_true(all(wnddir_vals >= 0 & wnddir_vals < 360, na.rm = TRUE))
})

testthat::test_that("climr monthly-climate pipeline produces wide LANDIS-II table", {
  .skip_unless_network_tests()
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("climr")
  testthat::skip_if_not_installed("digest")
  testthat::skip_if_not_installed("elevatr")
  testthat::skip_if_not_installed("furrr")
  testthat::skip_if_not_installed("sf")
  testthat::skip_if_not_installed("withr")
  testthat::skip_if_offline()

  tmp_pth <- local_climate_test_cache("test_climate_climr_")

  ecoregionPolys <- landisutils::test_ecoregionPolys
  clim_years <- 2018L

  monthly_weather <- prep_monthly_weather_climr(
    vars = c("prcp", "tmax", "tmin"),
    years = clim_years,
    studyArea = ecoregionPolys,
    id = "PolyID",
    z = 6
  )

  testthat::expect_s3_class(monthly_weather, "tbl_df")
  testthat::expect_true(all(c("Year", "Month", "Variable") %in% names(monthly_weather)))
  testthat::expect_false("Day" %in% names(monthly_weather))
  testthat::expect_setequal(unique(monthly_weather$Variable), c("precip", "Tmin", "Tmax"))
  testthat::expect_true(all(monthly_weather$Year == clim_years))
  testthat::expect_setequal(unique(monthly_weather$Month), 1:12)
})

testthat::test_that("BioSIM daily future-scenario pipeline namespaces cache and runs", {
  .skip_unless_network_tests()
  testthat::skip_if_not_installed("BioSIM")
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("elevatr")
  testthat::skip_if_not_installed("furrr")
  testthat::skip_if_not_installed("sf")
  testthat::skip_if_offline()
  testthat::skip_if_not(exists("test_ecoregionPolys", envir = asNamespace("landisutils")))

  tmp_pth <- local_climate_test_cache("test_climate_biosim_future_")

  ecoregionPolys <- landisutils::test_ecoregionPolys
  clim_years <- 2041L

  daily_weather <- prep_daily_weather(
    vars = c("prcp", "tmax", "tmin"),
    years = clim_years,
    studyArea = ecoregionPolys,
    id = "PolyID",
    z = 6,
    rcp = "RCP45",
    clim_model = "GCM4"
  )

  testthat::expect_s3_class(daily_weather, "tbl_df")
  testthat::expect_true(all(daily_weather$Year == clim_years))
  testthat::expect_setequal(unique(daily_weather$Variable), c("precip", "Tmin", "Tmax"))

  ## cache should be namespaced by RCP45_GCM4
  scenario_dirs <- list.files(
    file.path(tmp_pth, "ClimaticEx_Daily"),
    recursive = FALSE,
    include.dirs = TRUE,
    full.names = FALSE
  )
  expected_tag <- "RCP45_GCM4"
  hits <- list.files(
    file.path(tmp_pth, "ClimaticEx_Daily"),
    pattern = paste0("^", expected_tag, "$"),
    recursive = TRUE,
    include.dirs = TRUE,
    full.names = FALSE
  )
  testthat::expect_true(length(hits) >= 1L)
})

testthat::test_that("BioSIM args validate: bad rcp / clim_model rejected", {
  testthat::skip_if_not(exists("test_ecoregionPolys", envir = asNamespace("landisutils")))

  testthat::expect_error(
    prep_daily_weather(
      vars = "prcp",
      years = 2018L,
      studyArea = landisutils::test_ecoregionPolys,
      id = "PolyID",
      rcp = "BOGUS"
    ),
    "should be one of"
  )
  testthat::expect_error(
    prep_daily_weather(
      vars = "prcp",
      years = 2018L,
      studyArea = landisutils::test_ecoregionPolys,
      id = "PolyID",
      clim_model = "BOGUS"
    ),
    "should be one of"
  )
})

testthat::test_that("climr_ensemble_8 names match climr::list_gcms()", {
  testthat::skip_if_not_installed("climr")

  testthat::expect_length(landisutils::climr_ensemble_8, 8L)
  testthat::expect_true(all(landisutils::climr_ensemble_8 %in% climr::list_gcms()))
})

testthat::test_that("climr projection mode validates gcms/ssps/years", {
  testthat::skip_if_not_installed("climr")
  testthat::skip_if_not(exists("test_ecoregionPolys", envir = asNamespace("landisutils")))

  ## gcms without ssps -> error
  testthat::expect_error(
    prep_monthly_weather_climr(
      vars = "prcp",
      years = 2041L,
      studyArea = landisutils::test_ecoregionPolys,
      id = "PolyID",
      gcms = "MIROC6"
    ),
    "ssps"
  )
  ## bogus GCM
  testthat::expect_error(
    prep_monthly_weather_climr(
      vars = "prcp",
      years = 2041L,
      studyArea = landisutils::test_ecoregionPolys,
      id = "PolyID",
      gcms = "BOGUS-GCM",
      ssps = "ssp245"
    ),
    "unknown GCM"
  )
  ## bogus SSP
  testthat::expect_error(
    prep_monthly_weather_climr(
      vars = "prcp",
      years = 2041L,
      studyArea = landisutils::test_ecoregionPolys,
      id = "PolyID",
      gcms = "MIROC6",
      ssps = "ssp999"
    ),
    "unknown SSP"
  )
  ## year outside list_gcm_ssp_years()
  testthat::expect_error(
    prep_monthly_weather_climr(
      vars = "prcp",
      years = 1900L,
      studyArea = landisutils::test_ecoregionPolys,
      id = "PolyID",
      gcms = "MIROC6",
      ssps = "ssp245"
    ),
    "outside climr GCM SSP timeseries range"
  )
})

testthat::test_that("climr projection-mode pipeline produces wide LANDIS-II table", {
  .skip_unless_network_tests()
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("climr")
  testthat::skip_if_not_installed("digest")
  testthat::skip_if_not_installed("elevatr")
  testthat::skip_if_not_installed("furrr")
  testthat::skip_if_not_installed("sf")
  testthat::skip_if_not_installed("withr")
  testthat::skip_if_offline()

  tmp_pth <- local_climate_test_cache("test_climate_climr_future_")

  ecoregionPolys <- landisutils::test_ecoregionPolys
  clim_years <- 2041L

  ## small 2-GCM subset to keep runtime down; uses the same code path as the
  ## bcgov 8-member ensemble.
  monthly_weather <- prep_monthly_weather_climr(
    vars = c("prcp", "tmax", "tmin"),
    years = clim_years,
    studyArea = ecoregionPolys,
    id = "PolyID",
    z = 6,
    gcms = c("MIROC6", "MPI-ESM1-2-HR"),
    ssps = "ssp245",
    max_run = 0L
  )

  testthat::expect_s3_class(monthly_weather, "tbl_df")
  testthat::expect_true(all(c("Year", "Month", "Variable") %in% names(monthly_weather)))
  testthat::expect_setequal(unique(monthly_weather$Variable), c("precip", "Tmin", "Tmax"))
  testthat::expect_true(all(monthly_weather$Year == clim_years))
  testthat::expect_setequal(unique(monthly_weather$Month), 1:12)

  ## cache should be namespaced by gcm_ssp245_run0
  hits <- list.files(
    file.path(tmp_pth, "Climr_Monthly"),
    pattern = "^gcm_ssp245_run0$",
    recursive = TRUE,
    include.dirs = TRUE,
    full.names = FALSE
  )
  testthat::expect_true(length(hits) >= 1L)
})

testthat::test_that("climr wrapper rejects wind variables with a clear error", {
  testthat::skip_if_not_installed("climr")

  testthat::expect_error(
    prep_monthly_weather_climr(
      vars = "ws",
      years = 2018L,
      studyArea = landisutils::test_ecoregionPolys,
      id = "PolyID"
    ),
    "climr does not provide wind"
  )
})

testthat::test_that("climr wrapper rejects shortwave-radiation (srad) with a clear error", {
  testthat::skip_if_not_installed("climr")

  ## climr exposes Eref (Hargreaves reference evapotranspiration), not Rad;
  ## requesting `srad` must surface immediately rather than failing later
  ## inside climr::downscale() with a missing-column error.
  testthat::expect_error(
    prep_monthly_weather_climr(
      vars = "srad",
      years = 2018L,
      studyArea = landisutils::test_ecoregionPolys,
      id = "PolyID"
    ),
    "climr does not provide wind or shortwave-radiation"
  )

  testthat::expect_error(
    prep_monthly_weather_climr(
      vars = c("prcp", "srad", "ws"),
      years = 2018L,
      studyArea = landisutils::test_ecoregionPolys,
      id = "PolyID"
    ),
    "srad.*ws|ws.*srad"
  )
})

testthat::test_that("Climate inputs are properly created", {
  skip("incomplete") ## legacy AppEEARS workflow; not exercised by the BioSIM refactor

  testthat::skip_if_not_installed("climateR")
  testthat::skip_if_not_installed("withr")
  testthat::skip_if_not_installed("zonal")

  tmp_pth <- local_climate_test_cache("test_climate_")

  ## ecoregion polygons
  ecoregionPolys <- landisutils::test_ecoregionPolys

  ## climate data -------------------------------------------------------
  clim_years <- 2011:2012 ## availability is 1980 to last year

  ## Daymet
  clim_vars_daily <- c("prcp", "tmax", "tmin")

  # -----------------------------------------------------
  ## point LANDISUTILS_TEST_RENVIRON / LANDISUTILS_TEST_LANDIS_ROOT at a local .Renviron
  ## and a LANDIS-II scenario root to exercise this legacy AppEEARS scaffold interactively.
  Renviron_file <- Sys.getenv("LANDISUTILS_TEST_RENVIRON", "")
  skip_if_not(nzchar(Renviron_file) && file.exists(Renviron_file))

  readRenviron(Renviron_file)

  library(future)

  options(keyring_backend = "file")

  keyring::keyring_unlock("appeears", "")

  studyAreaName <- "NRR_Cariboo"
  landis_root <- Sys.getenv("LANDISUTILS_TEST_LANDIS_ROOT", "")
  tmp_pth <- file.path(landis_root, glue::glue("{studyAreaName}_landis_LH_hrv_NDTBEC_FRT_res125"))
  studyArea <- file.path(tmp_pth, "ecoregions.shp") |> sf::st_read(quiet = TRUE)

  tmp_data_path <- file.path(tmp_pth, "climate", studyAreaName) |> fs::dir_create()
  var <- clim_vars_daily
  # clim_years <- 1980:1999 ## done
  # clim_years <- 2000:2023 ## done
  clim_years <- 1993 ## in progress

  tasks <- lapply(clim_years, function(year) {
    appeears::rs_build_task(
      df = data.frame(
        task = rep("DAYMET", length(var)), ## folder name
        subtask = var, ## subfolder name
        start = rep(glue::glue("{year}-01-01"), length(var)),
        end = rep(glue::glue("{year}-12-31"), length(var)),
        product = rep("DAYMET.004", length(var)),
        layer = var
      ),
      roi = sf::st_convex_hull(studyArea) |> sf::st_as_sf(),
      format = "geotiff"
    )
  })

  token <- appeears::rs_login(user = Sys.getenv("EARTH_DATA_USER"))

  reqs <- lapply(tasks, function(task) {
    appeears::rs_request(
      request = task,
      user = Sys.getenv("EARTH_DATA_USER"),
      transfer = FALSE, ## TODO: try TRUE, but use purrr::insistently()
      path = tmp_data_path,
      time_out = 14400,
      verbose = TRUE
    )
  })

  task_ids <- lapply(reqs, function(req) {
    req$get_task_id()
  }) |>
    setNames(clim_years)

  ## record here in case session is lost / disconnected
  # dput(task_ids)

  ## takes ~30 mins from pending ==> processing; another ~20 mins from processing ==> done
  ll <- lapply(
    reqs,
    purrr::insistently(function(req) {
      req$update_status()$get_status()
    })
  ) |>
    setNames(clim_years)
  data.frame(year = names(ll), status = unlist(ll, use.names = FALSE))

  # plan(sequential)
  plan(multisession, workers = length(task_ids))

  ## once it's done, can transfer
  future.apply::future_lapply(
    reqs,
    purrr::insistently(
      function(req) {
        readRenviron(Sys.getenv("LANDISUTILS_TEST_RENVIRON"))

        options(keyring_backend = "file")

        keyring::keyring_unlock("appeears", "")

        req_id <- req$get_task_id()

        if (req$update_status()$get_status() == "done") {
          message(glue::glue("Starting download for id {req_id} ..."))

          ## NOTE: does not actually update req status to indicate completed download
          appeears::rs_transfer(
            task_id = req_id,
            user = Sys.getenv("EARTH_DATA_USER"),
            path = tmp_data_path,
            verbose = TRUE
          )
        } else {
          ## trigger error after delay, to force retry
          Sys.sleep(60 * 30)
          stop(glue::glue("Request {req_id} not yet ready for download."))
        }
      },
      rate = purrr::rate_delay(60 * 10)
    ),
    future.seed = TRUE
  )

  task_ids <- list(
    # "2000" = "bd55dcd2-ae94-4c0e-943b-e6044c9b9231",
    # "2001" = "c1a6e382-661f-427f-b76b-0fe119d17867",
    # "2002" = "79b74e9e-d958-4822-819f-844b77408144",
    # "2003" = "7603653e-05a6-411b-9c5d-bb43e25b41b5",
    # "2004" = "402f979d-f797-489f-a44a-7ae1ea4e1656",
    # "2005" = "7326ae37-8b60-4518-8abf-acb497315c6c",
    # "2006" = "b3ae61cc-e651-46ae-8aca-f46484c31931",
    # "2007" = "6818a4d6-57dd-42e0-aa5c-19f112c15b4b",
    # "2008" = "4d0535f1-c77b-4e1f-84b0-350664951aed",
    # "2009" = "20212699-1bb8-4bca-afe1-ffe28c814fc6",
    # "2010" = "64fb0201-b327-41fb-8a30-5b69fb17f0f4",
    # "2011" = "7347cfd2-d5a5-44c7-902d-511d42f802b8",
    # "2012" = "a4136357-0903-4237-9b6a-08d70efb1418",
    # "2013" = "b1c790f0-2d0f-43d9-8157-f4b9bb80806e",
    # "2014" = "ab522b03-dd16-41d9-bf10-3fc1b942b2d2",
    # "2015" = "67c1c911-b0b1-4cf5-8107-d3efbf3dc097",
    # "2016" = "e80e2dcb-85db-423d-8055-345aed8bf140",
    # "2017" = "5aa9142c-8d32-4a35-b4c4-b5c0163e7b6c",
    # "2018" = "4942b827-1a1f-49c2-a7d4-2580bce6f63c",
    # "2019" = "c01cadeb-ab7a-49f5-80d7-010e728afdd1",
    # "2020" = "188ee63f-b9ac-4126-8121-0f3f4db5d6bc",
    # "2021" = "61cf2bb1-eead-4857-a195-5ed961056f3b",
    # "2022" = "dac1414b-781c-49c1-a24b-263d2330e41f",
    # "2023" = "68e8b156-3328-4636-8231-277c3ed1b0c0"
  )

  task_ids <- list(
    # "1980" = "086cfc6f-e149-4331-bbdb-d84e9e63d443",
    # "1981" = "769a86df-23c6-4c66-a745-59e90e49b50a",
    # "1982" = "058b9001-c7ce-4edd-8ca1-26cedf1795a0",
    # "1983" = "65ae8811-34c6-40b7-a101-47e97824ea1e",
    # "1984" = "ddc5b848-79aa-424b-befe-a398bd58e2f6",
    # "1985" = "fd59abff-18db-46a4-8eee-e3ef8a52f04e",
    # "1986" = "2db57b3e-d883-4920-a282-823027557910",
    # "1987" = "4baabc08-2662-4d6d-832f-41753693fa08",
    # "1988" = "c6ea87ac-2050-440e-85a4-b379b569df5f",
    # "1989" = "d1c19aa5-8f6b-43e8-90bf-4f02c983dac0",
    # "1990" = "4217437b-0d89-42e9-8b06-dc770ed3c125",
    # "1991" = "2ad4fa32-a0f8-4cdc-ab20-3e785096ba14",
    # "1992" = "04fad1cd-4adc-4acf-b306-18ac87a87e70",
    # "1993" = "1fc9c820-f211-4a25-add6-52bbaedb457f",
    "1993" = "c3404b84-7597-4b0a-a87c-e27e71ebbe20"
    # "1994" = "7b025120-bf9d-4802-9577-edaee30d773a",
    # "1995" = "756e8185-1338-4c9f-b776-f82289576fe5",
    # "1996" = "148912f9-8514-4864-8cc3-27634b459e11",
    # "1997" = "f6f77d55-fee4-4f91-9c26-f44ef2f53067",
    # "1998" = "50022ddb-58e0-4cbe-b203-ff83601c6216",
    # "1999" = "5965db5f-3eb0-4504-a49d-2cbe0f7f8746"
  )

  future.apply::future_lapply(
    task_ids,
    purrr::insistently(function(id) {
      readRenviron(Sys.getenv("LANDISUTILS_TEST_RENVIRON"))

      options(keyring_backend = "file")

      keyring::keyring_unlock("appeears", "")

      message(glue::glue("Starting download for id {id} ..."))
      appeears::rs_transfer(
        id,
        user = Sys.getenv("EARTH_DATA_USER"),
        path = tmp_data_path,
        verbose = TRUE
      )
    })
  )

  # r <- terra::rast(list.files(tmp_pth, pattern = "[.]tif$")[1])

  ## rename these to be more sensible; convert DOY ==> YYYY-MM-DD
  r.name <- names(r)
  r.name <- "DAYMET.004_prcp_doy2011016_aid0001.tif"
  r.year <- stringr::str_extract(r.name, "doy.{4}") |> substr(4, 7) |> as.integer()
  r.doy <- stringr::str_extract(r.name, "doy.{7}") |> substr(8, 10) |> as.integer()
  r.date <- as.Date(r.doy - 1, origin = paste0(r.year, "-01-01"))
  r.month <- strftime(r.date, "%m")
  r.day <- strftime(r.date, "%d")

  names(r) <- sub("doy.{7}", r.date, r.name) |>
    sub("DAYMET[.]004_", "", x = _) |>
    sub("_aid0001", "", x = _)

  # -----------------------------------------------------

  daily_weather <- prep_daily_weather(
    vars = clim_vars_daily,
    years = clim_years,
    studyArea = ecoregionPolys,
    id = "PolyID"
  )

  clim_file <- file.path(tmp_pth, "climate-data-daily.csv")
  writeClimateData(daily_weather, clim_file)

  testthat::expect_true(file.exists(clim_file))

  ## Terra Climate
  aet_df <- prep_monthly_weather(
    vars = "aet",
    years = clim_years,
    studyArea = ecoregionPolys,
    id = "PolyID"
  )

  clim_file <- file.path(tmp_pth, "climate-data-monthly.csv")
  clim_vars_monthly <- c("ppt", "tmax", "tmin")

  monthly_weather <- prep_monthly_weather(
    vars = clim_vars_monthly,
    years = clim_years,
    studyArea = ecoregionPolys,
    id = "PolyID"
  )

  writeClimateData(monthly_weather, clim_file)

  testthat::expect_true(file.exists(clim_file))

  withr::deferred_run()
})

## Climate config writers (R/climate.R) -----------------------------------------------------------
## These need no network: they only write files.

## A scenario directory holding the two climate files a climate config points at.
.climate_config_fixture <- function(path) {
  dir.create(file.path(path, "climate"))
  files <- file.path(path, "climate", c("climate-data.csv", "spinup-climate-data.csv"))
  file.create(files)
  files
}

testthat::test_that("prepClimateConfig() writes relative paths and defaults, and lists its files", {
  tmp_pth <- withr::local_tempdir("test_climate_config_")
  clim <- .climate_config_fixture(tmp_pth)

  cc <- prepClimateConfig(
    tmp_pth,
    ClimateTimeSeries = "Daily_RandomYears",
    ClimateFile = clim[1],
    SpinUpClimateTimeSeries = "Monthly_AverageAllYears",
    SpinUpClimateFile = clim[2]
  )

  testthat::expect_true(inherits(cc, "LandisClimateConfig"))
  testthat::expect_identical(cc$path, tmp_pth)
  testthat::expect_equal(
    as.character(cc$files),
    c("climate-config.txt", "climate/climate-data.csv", "climate/spinup-climate-data.csv")
  )

  contents <- readLines(file.path(tmp_pth, "climate-config.txt"))
  expected <- c(
    "^LandisData\\s+\"Climate Config\"$",
    "^ClimateTimeSeries\\s+Daily_RandomYears$",
    "^ClimateFile\\s+climate/climate-data\\.csv$",
    "^SpinUpClimateTimeSeries\\s+Monthly_AverageAllYears$",
    "^SpinUpClimateFile\\s+climate/spinup-climate-data\\.csv$",
    "^GenerateClimateOutputFiles\\s+yes$",
    "^UsingFireClimate\\s+no\\s",
    "^>> FineFuelMoistureCode\\s+100$",
    "^>> DuffMoistureCode\\s+100$",
    "^>> DroughtCode\\s+100$",
    "^>> FirstDayFire\\s+30$",
    "^>> LastDayFire\\s+320$",
    "^>> AtmosphericPressure\\s+100$"
  )
  for (p in expected) {
    testthat::expect_true(any(grepl(p, contents)), info = p)
  }
})

testthat::test_that("prepClimateConfig() passes supplied settings through", {
  tmp_pth <- withr::local_tempdir("test_climate_config_args_")
  clim <- .climate_config_fixture(tmp_pth)

  cc <- prepClimateConfig(
    tmp_pth,
    ## fire weather is computed only from daily data
    ClimateTimeSeries = "Daily_SequencedYears",
    ClimateFile = clim[1],
    SpinUpClimateTimeSeries = "Daily_SequencedYears",
    SpinUpClimateFile = clim[1], ## the same file for both
    GenerateClimateOutputFiles = FALSE,
    UsingFireClimate = TRUE,
    FirstDayFire = 90,
    DroughtCode = 15
  )

  ## the shared climate file is listed once
  testthat::expect_equal(
    as.character(cc$files),
    c("climate-config.txt", "climate/climate-data.csv")
  )

  contents <- readLines(file.path(tmp_pth, "climate-config.txt"))
  testthat::expect_true(any(grepl("^GenerateClimateOutputFiles\\s+no$", contents)))
  testthat::expect_true(any(grepl("^UsingFireClimate\\s+yes\\s", contents)))
  testthat::expect_true(any(grepl("^FirstDayFire\\s+90$", contents)))
  testthat::expect_true(any(grepl("^DroughtCode\\s+15$", contents)))
})

## The Climate Library reads the five fire-weather start values right after UsingFireClimate, and
## only when it is yes; then all five are required. It skips `>>` comment lines.
.fire_climate_keys <- c(
  "FineFuelMoistureCode",
  "DuffMoistureCode",
  "DroughtCode",
  "FirstDayFire",
  "LastDayFire"
)

testthat::test_that("prepClimateConfig() writes the fire-weather start values when UsingFireClimate is yes", {
  tmp_pth <- withr::local_tempdir("test_climate_config_fire_")
  clim <- .climate_config_fixture(tmp_pth)

  prepClimateConfig(
    tmp_pth,
    ClimateTimeSeries = "Daily_RandomYears",
    ClimateFile = clim[1],
    SpinUpClimateTimeSeries = "Daily_RandomYears",
    SpinUpClimateFile = clim[2],
    UsingFireClimate = "yes",
    FineFuelMoistureCode = 85,
    DuffMoistureCode = 6,
    DroughtCode = 15
  )

  ## the settings the parser reads, comments and blank lines dropped as it drops them
  contents <- readLines(file.path(tmp_pth, "climate-config.txt"))
  settings <- trimws(sub("<<.*$", "", contents[!grepl("^\\s*>>", contents)]))
  settings <- settings[nzchar(settings)]
  fields <- strsplit(settings, "\\s+")
  at <- grep("^UsingFireClimate\\s", settings)
  testthat::expect_identical(fields[[at]], c("UsingFireClimate", "yes"))
  ## the next five settings, in the parser's order; the two days take their defaults
  testthat::expect_identical(
    fields[at + seq_along(.fire_climate_keys)],
    unname(Map(c, .fire_climate_keys, c("85", "6", "15", "30", "320")))
  )
  testthat::expect_false(any(grepl(
    paste0("^>> (", paste(.fire_climate_keys, collapse = "|"), ")\\s"),
    contents
  )))
})

testthat::test_that("prepClimateConfig() leaves the fire-weather start values as comments when UsingFireClimate is no", {
  tmp_pth <- withr::local_tempdir("test_climate_config_nofire_")
  clim <- .climate_config_fixture(tmp_pth)

  prepClimateConfig(
    tmp_pth,
    ClimateTimeSeries = "Daily_RandomYears",
    ClimateFile = clim[1],
    SpinUpClimateTimeSeries = "Daily_RandomYears",
    SpinUpClimateFile = clim[2],
    UsingFireClimate = "no",
    FineFuelMoistureCode = 85
  )

  contents <- readLines(file.path(tmp_pth, "climate-config.txt"))
  testthat::expect_true(any(grepl("^UsingFireClimate\\s+no\\s", contents)))
  testthat::expect_true(any(grepl("^>> FineFuelMoistureCode\\s+85$", contents)))
  testthat::expect_false(any(grepl(
    paste0("^(", paste(.fire_climate_keys, collapse = "|"), ")\\s"),
    contents
  )))
})

testthat::test_that("prepClimateConfig() rejects an unknown time series or a missing file", {
  tmp_pth <- withr::local_tempdir("test_climate_config_bad_")
  clim <- .climate_config_fixture(tmp_pth)

  testthat::expect_error(
    prepClimateConfig(
      tmp_pth,
      ClimateTimeSeries = "Daily",
      ClimateFile = clim[1],
      SpinUpClimateTimeSeries = "Daily_RandomYears",
      SpinUpClimateFile = clim[2]
    ),
    "ClimateTimeSeries %in% allowedTimeSeries"
  )
  testthat::expect_error(
    prepClimateConfig(
      tmp_pth,
      ClimateTimeSeries = "Daily_RandomYears",
      ClimateFile = clim[1],
      SpinUpClimateTimeSeries = "Daily_RandomYears"
    ),
    "SpinUpClimateFile"
  )
  testthat::expect_false(file.exists(file.path(tmp_pth, "climate-config.txt")))
})

## The Climate Library reads both time series as required parameters, so a config written without
## one fails to parse when LANDIS-II starts.
testthat::test_that("prepClimateConfig() requires both time series", {
  tmp_pth <- withr::local_tempdir("test_climate_config_no_series_")
  clim <- .climate_config_fixture(tmp_pth)

  testthat::expect_error(
    prepClimateConfig(
      tmp_pth,
      ClimateFile = clim[1],
      SpinUpClimateTimeSeries = "Daily_RandomYears",
      SpinUpClimateFile = clim[2]
    ),
    "!is.null(dots$ClimateTimeSeries)",
    fixed = TRUE
  )
  testthat::expect_error(
    prepClimateConfig(
      tmp_pth,
      ClimateTimeSeries = "Daily_RandomYears",
      ClimateFile = clim[1],
      SpinUpClimateFile = clim[2]
    ),
    "!is.null(dots$SpinUpClimateTimeSeries)",
    fixed = TRUE
  )
  testthat::expect_false(file.exists(file.path(tmp_pth, "climate-config.txt")))
})

## The Climate Library's parser also lists Monthly_AverageWithVariation, but the library then splits
## each name into a time step (Daily, Monthly) and a year order (RandomYears, AverageAllYears,
## SequencedYears) and stops on any other, so a config naming it fails when LANDIS-II starts.
testthat::test_that("prepClimateConfig() accepts the six time series the Climate Library runs", {
  tmp_pth <- withr::local_tempdir("test_climate_config_series_")
  clim <- .climate_config_fixture(tmp_pth)
  config <- function(series) {
    prepClimateConfig(
      tmp_pth,
      ClimateTimeSeries = series,
      ClimateFile = clim[1],
      SpinUpClimateTimeSeries = series,
      SpinUpClimateFile = clim[2]
    )
    readLines(file.path(tmp_pth, "climate-config.txt"))
  }

  for (step in c("Daily", "Monthly")) {
    for (order in c("RandomYears", "AverageAllYears", "SequencedYears")) {
      series <- paste(step, order, sep = "_")
      testthat::expect_true(
        any(grepl(paste0("^ClimateTimeSeries\\s+", series, "$"), config(series))),
        info = series
      )
    }
  }
  testthat::expect_error(
    config("Monthly_AverageWithVariation"),
    "ClimateTimeSeries %in% allowedTimeSeries"
  )
})

testthat::test_that("insertClimateConfigFile() quotes the file and closes the group", {
  testthat::expect_equal(
    as.character(insertClimateConfigFile("climate-config.txt")),
    c("ClimateConfigFile    \"climate-config.txt\"", "")
  )
})

testthat::test_that("writeClimateData() writes an unquoted CSV without row names", {
  tmp_pth <- withr::local_tempdir("test_climate_data_write_")
  f <- file.path(tmp_pth, "climate-data.csv")
  ## one complete year: the Climate Library needs 12 months of Tmin, Tmax and precipitation
  df <- expand.grid(
    Variable = c("Tmin", "Tmax", "precip"),
    Month = 1:12,
    Year = 2001L,
    stringsAsFactors = FALSE
  )
  df <- df[, c("Year", "Month", "Variable")]
  df$eco1 <- 0.5
  df$eco1[3] <- 1.25

  testthat::expect_identical(writeClimateData(df, f), f)
  testthat::expect_identical(
    readLines(f)[1:4],
    c("Year,Month,Variable,eco1", "2001,1,Tmin,0.5", "2001,1,Tmax,0.5", "2001,1,precip,1.25")
  )
})

## NOTE: the rules below are those of the LANDIS-II Climate Library: Library-Climate 39a520c, with
## the stricter limit of its v5 and v6 builds where they differ (src/Utility/InputParameters.cs,
## src/ClimateDataParser.cs).
.climate_table <- function(
  years = 2000:2001,
  vars = c("Tmin", "Tmax", "precip"),
  ecos = c("eco1", "eco2")
) {
  df <- expand.grid(Variable = vars, Month = 1:12, Year = years, stringsAsFactors = FALSE)
  df <- df[, c("Year", "Month", "Variable")]
  for (e in ecos) {
    df[[e]] <- 1.5
  }
  df
}

.climate_daily <- function(vars = c("Tmin", "Tmax", "precip")) {
  d <- seq(as.Date("2000-01-01"), as.Date("2001-12-31"), by = "day")
  df <- expand.grid(Variable = vars, i = seq_along(d), stringsAsFactors = FALSE)
  data.frame(
    Year = as.integer(format(d[df$i], "%Y")),
    Month = as.integer(format(d[df$i], "%m")),
    Day = as.integer(format(d[df$i], "%d")),
    Variable = df$Variable,
    eco1 = 2.5
  )
}

testthat::test_that("writeClimateData() writes complete monthly and daily tables", {
  tmp <- withr::local_tempdir("test_climate_write_")

  f <- writeClimateData(.climate_table(), file.path(tmp, "monthly.csv"))
  testthat::expect_identical(readLines(f)[1], "Year,Month,Variable,eco1,eco2")
  testthat::expect_length(readLines(f), 1L + 2L * 12L * 3L)

  f <- writeClimateData(.climate_daily(), file.path(tmp, "daily.csv"))
  testthat::expect_identical(readLines(f)[1], "Year,Month,Day,Variable,eco1")
})

testthat::test_that("writeClimateData() stops on tables the Climate Library rejects", {
  f <- file.path(withr::local_tempdir("test_climate_bad_"), "clim.csv")
  w <- function(df) writeClimateData(df, f)

  df <- .climate_table()
  df$eco2[5] <- NA
  testthat::expect_error(w(df), "values must be finite numbers: eco2 \\(1 value\\)")

  df <- .climate_table()
  testthat::expect_error(w(rbind(df, df[1, ])), "repeated time step and Variable: 2000 1 Tmin")

  testthat::expect_error(
    w(.climate_table(vars = c("Tmin", "Tmax", "precip", "AET"))),
    "Variable names the Climate Library does not read: AET"
  )

  df <- .climate_table()
  testthat::expect_error(
    w(df[!(df$Year == 2001 & df$Month == 12), ]),
    "years without 12 months: 2001"
  )

  df <- .climate_table()
  testthat::expect_error(
    w(df[!(df$Year == 2000 & df$Month == 3 & df$Variable == "Tmax"), ]),
    "needed at every time step: Tmax \\(1 missing\\)"
  )

  df <- .climate_table(vars = c("Tmin", "Tmax", "precip", "windSpeed"))
  testthat::expect_error(
    w(df[!(df$Year == 2001 & df$Variable == "windSpeed"), ]),
    "given at every time step or none: windSpeed"
  )

  df <- .climate_table()
  names(df)[4] <- "eco 1"
  testthat::expect_error(w(df), "ecoregion column names must not contain spaces: eco 1")

  testthat::expect_error(
    w(.climate_table()[, c("Month", "Year", "Variable", "eco1", "eco2")]),
    "columns must start Year, Month, Variable (monthly data)",
    fixed = TRUE
  )
  testthat::expect_error(
    w(.climate_daily()[, c("Month", "Year", "Day", "Variable", "eco1")]),
    "columns must start Year, Month, Day, Variable (daily data)",
    fixed = TRUE
  )

  df <- .climate_daily()
  testthat::expect_error(
    w(df[!(df$Year == 2001 & df$Month == 1 & df$Day == 1), ]),
    "years without 365 or 366 days: 2001"
  )

  testthat::expect_false(file.exists(f))
})

testthat::test_that("prepClimateConfig() stops on fire-weather start values the Climate Library rejects", {
  tmp_pth <- withr::local_tempdir("test_climate_config_fwi_")
  clim <- .climate_config_fixture(tmp_pth)
  prep <- function(...) {
    prepClimateConfig(
      tmp_pth,
      ClimateTimeSeries = "Daily_RandomYears",
      ClimateFile = clim[1],
      SpinUpClimateTimeSeries = "Daily_RandomYears",
      SpinUpClimateFile = clim[2],
      UsingFireClimate = "yes",
      ...
    )
  }

  testthat::expect_error(
    prep(FineFuelMoistureCode = 103),
    "FineFuelMoistureCode must be a whole number from 0 to 102"
  )
  testthat::expect_error(
    prep(FineFuelMoistureCode = 85.5),
    "FineFuelMoistureCode must be a whole number"
  )
  testthat::expect_error(
    prep(DuffMoistureCode = 501),
    "DuffMoistureCode must be a whole number from 0 to 500"
  )
  testthat::expect_error(
    prep(DroughtCode = 366),
    "DroughtCode must be a whole number from 0 to 365"
  )
  testthat::expect_error(
    prep(FirstDayFire = 0),
    "FirstDayFire must be a whole number from 1 to 365"
  )
  testthat::expect_error(
    prep(LastDayFire = 20),
    "LastDayFire must be a whole number from 30 to 365"
  )
  testthat::expect_error(
    prepClimateConfig(
      tmp_pth,
      ClimateTimeSeries = "Monthly_RandomYears",
      ClimateFile = clim[1],
      SpinUpClimateTimeSeries = "Monthly_RandomYears",
      SpinUpClimateFile = clim[2],
      UsingFireClimate = "yes"
    ),
    "UsingFireClimate needs a Daily_ ClimateTimeSeries"
  )
})

testthat::test_that("prepClimateConfig() writes AtmosphericPressure as a setting only when given", {
  tmp_pth <- withr::local_tempdir("test_climate_config_atm_")
  clim <- .climate_config_fixture(tmp_pth)
  prep <- function(...) {
    prepClimateConfig(
      tmp_pth,
      ClimateTimeSeries = "Monthly_RandomYears",
      ClimateFile = clim[1],
      SpinUpClimateTimeSeries = "Monthly_RandomYears",
      SpinUpClimateFile = clim[2],
      ...
    )
    readLines(file.path(tmp_pth, "climate-config.txt"))
  }

  testthat::expect_true(any(grepl("^>> AtmosphericPressure\\s+100$", prep())))
  testthat::expect_true(any(grepl("^AtmosphericPressure\\s+95$", prep(AtmosphericPressure = 95))))
  testthat::expect_error(
    prep(AtmosphericPressure = 20),
    "AtmosphericPressure must be a whole number from 30 to 120"
  )
})
