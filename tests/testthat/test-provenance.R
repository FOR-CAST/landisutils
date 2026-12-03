## parse_landis_log_versions() parses the header of a LANDIS-II Landis-log.txt.
## The header format is identical across runs (the console writes the same
## banner every time): a console-version line, a user-supplied seed line, and
## "Succession:" / "Disturbance Extensions:" / "Other Extensions:" sections
## whose body lines have the form "<Name> Version: X.Y, Input: foo.txt".
##
## Tests write a tiny hand-built log to a tempfile so they are hermetic.

## A minimal but representative Landis-log.txt header.
fake_log_lines <- c(
  "2026-06-17 12:00:00,000 - LANDIS-II 8.0 (8)",
  "2026-06-17 12:00:00,001 - ",
  "2026-06-17 12:00:00,002 - Loading scenario from file scenario.txt",
  "RandomNumberSeed: using user-supplied seed = 12,345",
  "",
  "Succession:",
  "   Biomass Succession Version: 7.0, Input: biomass-succession.txt",
  "",
  "Disturbance Extensions:",
  "   Dynamic Fire System Version: 4.0, Input: dynamic-fire.txt",
  "   Dynamic Fuel System Version: 3.0, Input: dynamic-fuel.txt",
  "",
  "Other Extensions:",
  "   Output Biomass-by-Age Version: 3.0, Input: output-biomass-age.txt",
  ""
)

testthat::test_that("parse_landis_log_versions() returns empty defaults for a missing file", {
  res <- landisutils::parse_landis_log_versions(file.path(tempdir(), "no-such-log-xyz.txt"))
  testthat::expect_identical(res$console, NA_character_)
  testthat::expect_identical(res$seed, NA_real_)
  testthat::expect_identical(res$succession, character(0))
  testthat::expect_identical(res$disturbance, character(0))
  testthat::expect_identical(res$other, character(0))
})

testthat::test_that("parse_landis_log_versions() extracts console, seed, and extension blocks", {
  log <- withr::local_tempfile(fileext = ".txt")
  writeLines(fake_log_lines, log)
  res <- landisutils::parse_landis_log_versions(log)

  testthat::expect_match(res$console, "^LANDIS-II 8\\.0 \\(8\\)$")
  testthat::expect_equal(res$seed, 12345)
  testthat::expect_equal(trimws(res$succession), "Biomass Succession v7.0")
  testthat::expect_equal(
    trimws(res$disturbance),
    c("Dynamic Fire System v4.0", "Dynamic Fuel System v3.0")
  )
  testthat::expect_equal(trimws(res$other), "Output Biomass-by-Age v3.0")
})

testthat::test_that("parse_landis_log_versions() handles a header with no extension sections", {
  log <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("2026-06-17 12:00:00,000 - LANDIS-II 8.0 (8)", ""), log)
  res <- landisutils::parse_landis_log_versions(log)
  testthat::expect_match(res$console, "LANDIS-II")
  testthat::expect_identical(res$succession, character(0))
  testthat::expect_identical(res$disturbance, character(0))
  testthat::expect_identical(res$other, character(0))
})

## prov_*() collectors ---------------------------------------------------------------------------
##
## These read a scenario run directory as tar_landis() leaves it: one `repNN/` per replicate, each
## with a Landis-log.txt and a `log/<docker|local>_resources.log`.

## The header of a LANDIS-II v8 Landis-log.txt as the console writes it: the extension blocks carry
## no timestamp and no indent, and an empty block is followed by a blank line.
v8_log_lines <- c(
  "2026-11-23 17:55:54,983 - LANDIS-II 8.0 (8)",
  "2026-11-23 17:55:54,988 - ",
  "2026-11-23 17:55:55,039 - Loading scenario from file \"scenario.txt\" ...",
  "2026-11-23 17:55:55,082 - Initialized random number generator with user-supplied seed = 12,345",
  "2026-11-23 17:55:55,099 - Core metadata:",
  "Succession:",
  "ForC Succession Version: 4.2.1, Input: forc-succession.txt",
  "Disturbance Extensions:",
  "Dynamic Fuel System Version: 4.1, Input: dynamic-fuels.txt",
  "Dynamic Fire System Version: 4.1, Input: dynamic-fire.txt",
  "Other Extensions:",
  "",
  "2026-11-23 17:55:55,099 - Initializing landscape from ecoregions map \"ecoregions.tif\" ..."
)

## A run directory with `n_reps` replicates. `resources` is a list with one character vector of
## resource-log lines per replicate (NULL writes none); the log goes in rep01 when `log` is TRUE.
local_run_dir <- function(n_reps = 2L, log = TRUE, resources = NULL, env = parent.frame()) {
  run_dir <- withr::local_tempdir("test_prov_run_", .local_envir = env)
  for (i in seq_len(n_reps)) {
    fs::dir_create(fs::path(run_dir, sprintf("rep%02d", i), "log"))
  }
  if (isTRUE(log)) {
    writeLines(v8_log_lines, fs::path(run_dir, "rep01", "Landis-log.txt"))
  }
  for (i in seq_along(resources)) {
    writeLines(
      resources[[i]],
      fs::path(run_dir, sprintf("rep%02d", i), "log", "docker_resources.log")
    )
  }
  run_dir
}

res_log <- function(elapsed_sec, peak_mem_bytes) {
  c(sprintf("elapsed_sec: %.1f", elapsed_sec), sprintf("peak_mem_bytes: %.0f", peak_mem_bytes))
}

testthat::test_that("prov_landis_versions() is NULL without a Landis-log.txt", {
  testthat::expect_null(prov_landis_versions(local_run_dir(log = FALSE)))
  testthat::expect_null(prov_landis_versions(file.path(tempdir(), "no-such-run-dir-xyz")))
})

testthat::test_that("prov_landis_versions() tabulates the console and each extension block", {
  res <- prov_landis_versions(local_run_dir())

  testthat::expect_identical(names(res), c("Component", "Version(s)"))
  testthat::expect_identical(res$Component, c("Console", "Succession", "Disturbance", "Other"))
  testthat::expect_identical(
    res[["Version(s)"]],
    c(
      "`LANDIS-II 8.0 (8)`",
      "`ForC Succession v4.2.1`",
      "`Dynamic Fuel System v4.1`; `Dynamic Fire System v4.1`",
      "none" ## the empty Other Extensions block
    )
  )
})

testthat::test_that("prov_landis_versions() reports n/a for a log with no console line", {
  run_dir <- local_run_dir(n_reps = 1L, log = FALSE)
  writeLines(v8_log_lines[-1], fs::path(run_dir, "rep01", "Landis-log.txt"))

  testthat::expect_identical(prov_landis_versions(run_dir)[["Version(s)"]][1], "`n/a`")
})

testthat::test_that("prov_stochasticity() reports the base seed and the replicate count", {
  res <- prov_stochasticity(local_run_dir(n_reps = 3L))

  testthat::expect_identical(res$Field, c("Base seed (rep01)", "Replicates", "Seed derivation"))
  testthat::expect_identical(res$Value[1:2], c("`12345`", "rep01..rep03 (n = 3)"))
  testthat::expect_match(res$Value[3], "base_seed")
})

testthat::test_that("prov_stochasticity() writes a seed in full, never in scientific notation", {
  run_dir <- local_run_dir(n_reps = 1L, log = FALSE)
  log <- fs::path(run_dir, "rep01", "Landis-log.txt")

  writeLines(sub("12,345", "1,000,000", v8_log_lines, fixed = TRUE), log)
  testthat::expect_identical(prov_stochasticity(run_dir)$Value[1], "`1000000`")

  ## the largest seed a 32-bit unsigned generator takes
  writeLines(sub("12,345", "4,294,967,295", v8_log_lines, fixed = TRUE), log)
  testthat::expect_identical(prov_stochasticity(run_dir)$Value[1], "`4294967295`")
})

testthat::test_that("prov_stochasticity() reports n/a with no log and no replicates", {
  res <- prov_stochasticity(local_run_dir(n_reps = 0L, log = FALSE))

  testthat::expect_identical(res$Value[1:2], c("`n/a`", "n/a"))
})

testthat::test_that("prov_run_resources() is NULL until a resource log exists", {
  testthat::expect_null(prov_run_resources(local_run_dir()))
  testthat::expect_null(prov_run_resources(file.path(tempdir(), "no-such-run-dir-xyz")))
})

testthat::test_that("prov_run_resources() gives seconds and MiB, and no SD for one replicate", {
  run_dir <- local_run_dir(n_reps = 1L, resources = list(res_log(45.4, 500 * 1024^2)))

  res <- prov_run_resources(run_dir)

  testthat::expect_identical(res$Metric, c("Wall-clock elapsed", "Peak memory (RSS)"))
  testthat::expect_identical(res$Mean, c("45s", "500.0 MiB"))
  testthat::expect_identical(res$SD, c("n/a", "n/a"))
  testthat::expect_identical(attr(res, "n_reps"), 1L)
})

testthat::test_that("prov_run_resources() switches to minutes and GiB across replicates", {
  run_dir <- local_run_dir(
    n_reps = 2L,
    resources = list(res_log(90, 1 * 1024^3), res_log(150, 3 * 1024^3))
  )

  res <- prov_run_resources(run_dir)

  ## means 120 s and 2 GiB; SDs 42.4 s and 1.41 GiB
  testthat::expect_identical(res$Mean, c("2m 00s", "2.00 GiB"))
  testthat::expect_identical(res$SD, c("42s", "1.41 GiB"))
  testthat::expect_identical(attr(res, "n_reps"), 2L)
})

testthat::test_that("prov_run_resources() switches to hours past 3600 s", {
  run_dir <- local_run_dir(
    n_reps = 2L,
    resources = list(res_log(3600, 1024^2), res_log(7800, 1024^2))
  )

  res <- prov_run_resources(run_dir)

  ## mean 5700 s; SD 2969.8 s
  testthat::expect_identical(res$Mean[1], "1h 35m")
  testthat::expect_identical(res$SD[1], "49m 30s")
})

testthat::test_that("prov_run_resources() reports n/a for a measure no resource log records", {
  ## a log with no elapsed time, then logs with no peak memory
  run_dir <- local_run_dir(n_reps = 1L, resources = list("peak_mem_bytes: 1048576"))
  testthat::expect_no_warning(res <- prov_run_resources(run_dir))
  testthat::expect_identical(res$Mean, c("n/a", "1.0 MiB"))
  testthat::expect_identical(res$SD, c("n/a", "n/a"))

  run_dir <- local_run_dir(n_reps = 2L, resources = list("elapsed_sec: 45", "elapsed_sec: 75"))
  testthat::expect_no_warning(res <- prov_run_resources(run_dir))
  testthat::expect_identical(res$Mean, c("1m 00s", "n/a"))
  testthat::expect_identical(res$SD, c("21s", "n/a"))
  testthat::expect_identical(attr(res, "n_reps"), 2L)
})

testthat::test_that("prov_landis_container() shortens a captured digest to fit a table cell", {
  run_dir <- local_run_dir(n_reps = 1L)
  digest <- paste0("sha256:", strrep("0123456789abcdef", 4L))
  writeLines(
    paste0("ghcr.io/org/image@", digest),
    fs::path(run_dir, "rep01", "log", "docker_image.log")
  )

  res <- prov_landis_container(run_dir)

  testthat::expect_identical(res$Field, c("Image", "Digest"))
  testthat::expect_identical(res$Value[1], "`ghcr.io/org/image` (captured at run time)")
  ## 23 characters: the first 20 of the 71-character digest, then "..."
  testthat::expect_identical(res$Value[2], "`sha256:0123456789abc...`")
})

testthat::test_that("prov_landis_container() falls back to the image option, then to a local install", {
  run_dir <- local_run_dir(n_reps = 1L) ## no docker_image.log

  withr::local_options(landisutils.docker.image = "ghcr.io/org/image:tag@sha256:abc")
  res <- prov_landis_container(run_dir)
  testthat::expect_identical(
    res$Value[1],
    "`ghcr.io/org/image:tag` (from current `landisutils.docker.image` option (not captured at run time))"
  )
  testthat::expect_identical(res$Value[2], "`sha256:abc`")

  withr::local_options(landisutils.docker.image = "ghcr.io/org/image:tag")
  testthat::expect_identical(prov_landis_container(run_dir)$Value[2], "*not captured*")

  withr::local_options(landisutils.docker.image = NULL)
  res <- prov_landis_container(run_dir)
  ## a local install has no image name: n/a, not the NA that landis_image_info() returns
  testthat::expect_identical(res$Value[1], "`n/a` (local install (no container))")
  testthat::expect_identical(res$Value[2], "*not captured*")

  ## a run directory that does not exist is reported the same way, whatever the option says
  withr::local_options(landisutils.docker.image = "ghcr.io/org/image:tag")
  res <- prov_landis_container(file.path(tempdir(), "no-such-run-dir-xyz"))
  testthat::expect_match(res$Value[1], "local install (no container)", fixed = TRUE)
})

testthat::test_that(".prov_truncate() cuts long strings to `max` characters with an ellipsis", {
  testthat::expect_null(.prov_truncate(NULL))
  testthat::expect_identical(.prov_truncate(NA_character_), NA_character_)
  testthat::expect_identical(.prov_truncate("short"), "short")
  testthat::expect_identical(.prov_truncate(strrep("a", 24L)), strrep("a", 24L)) ## at the limit

  out <- .prov_truncate(strrep("a", 30L))
  testthat::expect_identical(out, paste0(strrep("a", 21L), "..."))
  testthat::expect_identical(nchar(out), 24L)
  testthat::expect_identical(.prov_truncate("abcdefgh", max = 6L), "abc...")
})
