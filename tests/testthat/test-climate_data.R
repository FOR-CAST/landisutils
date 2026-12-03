testthat::test_that(".biosim_generate_weather retries on failure then returns the result", {
  testthat::skip_if_not_installed("BioSIM")

  withr::local_options(
    landisutils.biosim.request_delay = c(0, 0), ## no stagger in tests
    landisutils.biosim.backoff_base = 0.001, ## near-instant backoff
    landisutils.biosim.max_attempts = 3L,
    landisutils.biosim.timeout = Inf
  )

  calls <- 0L
  testthat::local_mocked_bindings(
    generateWeather = function(...) {
      calls <<- calls + 1L
      if (calls < 3L) {
        stop("transient BioSIM failure")
      }
      list(ok = TRUE)
    },
    .package = "BioSIM"
  )

  res <- suppressMessages(.biosim_generate_weather(modelNames = "X", fromYr = 2000, toYr = 2000))
  testthat::expect_equal(res, list(ok = TRUE))
  testthat::expect_equal(calls, 3L)
})

testthat::test_that(".biosim_generate_weather runs each attempt in a child killed at the limit", {
  withr::local_options(
    landisutils.biosim.request_delay = c(0, 0),
    landisutils.biosim.backoff_base = 0.001,
    landisutils.biosim.max_attempts = 3L,
    landisutils.biosim.timeout = 7
  )

  seen <- list()
  testthat::local_mocked_bindings(
    r = function(func, args, ...) {
      seen[[length(seen) + 1L]] <<- c(list(args = args), list(...))
      if (length(seen) == 1L) {
        stop(structure(
          class = c("callr_timeout_error", "callr_error", "error", "condition"),
          list(message = "callr subprocess timed out", call = NULL)
        ))
      }
      list(ok = TRUE)
    },
    .package = "callr"
  )

  msgs <- testthat::capture_messages(
    res <- .biosim_generate_weather(modelNames = "X", fromYr = 2000, toYr = 2000)
  )
  testthat::expect_equal(res, list(ok = TRUE))
  ## the timed-out attempt was retried, in a fresh child
  testthat::expect_length(seen, 2L)
  testthat::expect_match(msgs, "attempt 1/3.*timed out", all = FALSE)
  for (s in seen) {
    testthat::expect_identical(s$timeout, 7)
    testthat::expect_true(s$cleanup_tree)
    testthat::expect_identical(s$args$args, list(modelNames = "X", fromYr = 2000, toYr = 2000))
  }
})

testthat::test_that(".run_with_deadline kills a stalled child and the process it started", {
  testthat::skip_on_os("windows")
  testthat::skip_on_cran()
  pidfile <- withr::local_tempfile()

  ## the child starts a long-lived process, as J4R starts its JVM, then never returns
  stall <- function(pidfile) {
    p <- processx::process$new("sleep", "300")
    writeLines(as.character(p$get_pid()), pidfile)
    Sys.sleep(300)
  }
  t0 <- Sys.time()
  testthat::expect_error(
    .run_with_deadline(stall, list(pidfile = pidfile), timeout = 5),
    class = "callr_timeout_error"
  )
  testthat::expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 60)

  pid <- as.integer(readLines(pidfile))
  gone <- FALSE
  for (i in 1:20) {
    if (!pid %in% ps::ps_pids()) {
      gone <- TRUE
      break
    }
    Sys.sleep(0.25)
  }
  testthat::expect_true(gone)
})

testthat::test_that(".run_with_deadline returns the child's value and raises its own error", {
  testthat::skip_on_cran()
  testthat::expect_identical(.run_with_deadline(function(x) x + 1, list(x = 1), 60), 2)
  testthat::expect_error(
    .run_with_deadline(function() stop("socket closed"), list(), 60),
    "^socket closed$"
  )
})

testthat::test_that(".biosim_generate_weather errors after exhausting max_attempts", {
  testthat::skip_if_not_installed("BioSIM")

  withr::local_options(
    landisutils.biosim.request_delay = c(0, 0),
    landisutils.biosim.backoff_base = 0.001,
    landisutils.biosim.max_attempts = 2L,
    landisutils.biosim.timeout = Inf
  )

  testthat::local_mocked_bindings(
    generateWeather = function(...) stop("BioSIM web API unavailable"),
    .package = "BioSIM"
  )

  testthat::expect_snapshot(
    suppressMessages(.biosim_generate_weather(modelNames = "X", fromYr = 2000, toYr = 2000)),
    error = TRUE
  )
})

testthat::test_that("var_landis() maps each source variable to its Climate Library name", {
  ## names in Table 1 of the LANDIS-II Climate Library user guide
  expected <- c(
    aet = "AET",
    co2 = "CO2",
    ndep = "Ndep",
    ozone = "ozone",
    par = "PAR",
    pet = "PET",
    prcp = "precip",
    ppt = "precip",
    rh = "RH",
    rmax = "maxRH",
    rmin = "minRH",
    sh = "SH",
    srad = "SWR",
    temp = "temp",
    tmax = "Tmax",
    tmin = "Tmin",
    wnddir = "windDirection",
    ws = "windSpeed",
    wndNrt = "windNorthing",
    wndEst = "windEasting"
  )
  testthat::expect_identical(vapply(names(expected), var_landis, character(1)), expected)
})

testthat::test_that("var_landis() errors on a variable it has no mapping for", {
  testthat::expect_error(var_landis("vpd"), "unknown mapping for climate variable vpd")
  ## matching is case-sensitive
  testthat::expect_error(var_landis("PRCP"), "unknown mapping for climate variable PRCP")
})
