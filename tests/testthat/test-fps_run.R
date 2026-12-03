## NOTE: FPSM is not a LANDIS-II extension (its `PlugIn.Run()` is a stub), so there
## is no upstream Core8 test input to reference. The fixtures below are derived from
## the ForCS log_FluxBio.csv / log_FluxDOM.csv column layouts documented in the FPSM
## user guide (Dymond et al. 2025, Tables 2 and 3), which are the layouts
## `ForestProps.cs::ReadHarvestFile()` indexes by position.

.bio_header <- paste(
  "Time",
  "row",
  "column",
  "ecoregion",
  "species",
  "Dist",
  "MERCH_ToDOM",
  "MERCH_ToAir",
  "FOL_ToDOM",
  "FOL_ToAir",
  "OtherWoody_ToDOM",
  "OtherWoody_ToAir",
  "CrsRt_ToDOM",
  "CrsRt_ToAir",
  "FRt_ToDOM",
  "FRt_ToAir",
  "BioToFPS",
  sep = ","
)
.dom_header <- paste(
  "Time",
  "row",
  "column",
  "ecoregion",
  "species",
  "Dist",
  "VF_A_toAir",
  "VF_B_toAir",
  "Fast_A_toAir",
  "Fast_B_toAir",
  "MED_toAir",
  "Slow_A_toAir",
  "Slow_B_toAir",
  "Sng_Stem_toAir",
  "SngStemToMed",
  "Sng_Oth_toAir",
  "SngOthToFast",
  "Extra_toAir",
  "SnagsToFPS",
  "DOMtoFPS",
  sep = ","
)

## A run directory with a config and the two flux logs it names, as FPSM expects.
.fps_run_dir <- function(bio = .bio_header, dom = .dom_header, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  writeLines(
    c(
      'LandisData  "FPS"',
      'HarvestFileLive  "log_FluxBio.csv"',
      'HarvestFileDOM   "log_FluxDOM.csv"'
    ),
    file.path(d, "fps.txt")
  )
  writeLines(bio, file.path(d, "log_FluxBio.csv"))
  writeLines(dom, file.path(d, "log_FluxDOM.csv"))
  d
}

test_that("fps_output_files() names the three files FPSM writes", {
  expect_identical(fps_output_files(), c("FPS_log.txt", "FPS_raw_out.csv", "FPS_test_out.csv"))
})

test_that("declared input filenames are read from the config, ignoring comments", {
  d <- withr::local_tempdir()
  writeLines(
    c(
      'LandisData  "FPS"',
      ">> HarvestFileLive \"commented-out.csv\"",
      'HarvestFileLive  "log_FluxBio.csv"',
      'HarvestFileDOM   "log_FluxDOM.csv"'
    ),
    file.path(d, "fps.txt")
  )
  expect_identical(
    landisutils:::.fps_declared_inputs(file.path(d, "fps.txt")),
    c(live = "log_FluxBio.csv", dom = "log_FluxDOM.csv")
  )
})

test_that("the flux-log header assertion accepts the documented ForCS layout", {
  d <- withr::local_tempdir()
  writeLines(.bio_header, bio <- file.path(d, "log_FluxBio.csv"))
  writeLines(.dom_header, dom <- file.path(d, "log_FluxDOM.csv"))
  expect_true(landisutils:::.fps_check_flux_header(bio, "live"))
  expect_true(landisutils:::.fps_check_flux_header(dom, "dom"))
})

test_that("the flux-log header assertion catches a reordered column", {
  ## FPSM indexes these columns by position with no header validation, so a ForCS
  ## release that reordered them would otherwise be read as the wrong quantity.
  d <- withr::local_tempdir()
  p <- strsplit(.bio_header, ",", fixed = TRUE)[[1L]]
  p[c(11L, 17L)] <- p[c(17L, 11L)]
  writeLines(paste(p, collapse = ","), bad <- file.path(d, "bad.csv"))
  expect_error(
    landisutils:::.fps_check_flux_header(bad, "live"),
    "does not match the column layout FPSM reads by position"
  )
})

test_that("a filename differing only in case is caught before the container starts", {
  ## FPSM's own shipped examples name `log_fluxDOM.csv` beside `log_FluxDOM.csv`:
  ## harmless on Windows, fatal on a case-sensitive filesystem.
  d <- withr::local_tempdir()
  writeLines(
    c(
      'LandisData  "FPS"',
      'HarvestFileLive  "log_FluxBio.csv"',
      'HarvestFileDOM   "log_FluxDOM.csv"'
    ),
    file.path(d, "fps.txt")
  )
  writeLines(.bio_header, file.path(d, "log_FluxBio.csv"))
  writeLines(.dom_header, file.path(d, "log_fluxDOM.csv")) ## lower-case f
  expect_error(
    fps_run_docker(d, image = "unused-because-preflight-fails"),
    "differing only in case"
  )
})

test_that("a missing config file is reported before anything else", {
  d <- withr::local_tempdir()
  expect_error(fps_run_docker(d, image = "unused"), "configuration file not found")
})

test_that("no image and no option is an error", {
  d <- withr::local_tempdir()
  withr::local_options(landisutils.fps.image = NULL)
  expect_error(fps_run_docker(d), "no FPSM image")
})

test_that("a missing substitution factor is benign, and anything else is not", {
  lines <- c(
    "No substitution factors found for year: 1, market: 300, product: 105",
    "",
    "  No substitution factors found for year: 2, market: 300, product: 106",
    "No proportions found for Forest To Mills, year: 3, Man Unit: 1, SpeciesGroup: 99, File: 1",
    "Allocated <> Available in Mill To Primary, year: 4, product: 104"
  )
  res <- .fps_log_problems(lines)

  expect_length(res$benign, 2L)
  expect_length(res$serious, 2L)
  expect_match(res$serious, "No proportions found|Allocated <> Available", all = TRUE)
})

test_that("an unrecognised message counts as serious, not benign", {
  ## Fail-closed: a message added by a future FPSM release must not be waved
  ## through just because this package has not been taught about it.
  res <- .fps_log_problems("Some message a later FPSM release introduces")

  expect_length(res$benign, 0L)
  expect_length(res$serious, 1L)
})

test_that("an empty log yields no problems of either kind", {
  res <- .fps_log_problems(c("", "   "))

  expect_length(res$benign, 0L)
  expect_length(res$serious, 0L)
})

## ---- fps_run_docker() against a fake `docker` (helper-fake-docker.R) ---------------------------

test_that("fps_run_docker() runs the `docker` on PATH by default", {
  ## Regression: `console` defaulted to landis_find_docker(), the LANDIS-II console's path inside
  ## the LANDIS image, so the default could never start a container.
  bin <- local_fake_bin("docker", FAKE_DOCKER_MODE = "fps_ok")
  d <- .fps_run_dir()

  out <- fps_run_docker(d, image = "fake/fps:default-console")

  expect_identical(out, as.character(fs::path(fs::path_real(d), fps_output_files())))
  run <- grep("^run ", fake_calls(bin), value = TRUE)
  expect_length(run, 1L)
  expect_match(run, "--entrypoint dotnet", fixed = TRUE)
  expect_match(run, paste0(fs::path_real(d), ":/work"), fixed = TRUE)
  expect_match(run, "fake/fps:default-console /opt/fps/Landis.Extension.FPS-v1.dll fps.txt$")
})

test_that("fps_run_docker() records the image digest and passes its resource caps", {
  bin <- local_fake_bin("docker", FAKE_DOCKER_MODE = "fps_ok")
  d <- .fps_run_dir()

  fps_run_docker(d, image = "fake/fps:caps", cpu_limit = 2, mem_limit = "2g")

  expect_identical(readLines(file.path(d, "docker_image.log")), .fake_docker_digest)
  run <- grep("^run ", fake_calls(bin), value = TRUE)
  expect_match(run, "^run --rm --user [0-9]+:[0-9]+ --cpus 2 --memory 2g --entrypoint dotnet ")
})

test_that("fps_run_docker() warns on a failed pull and notes a missing digest", {
  bin <- local_fake_bin(
    "docker",
    FAKE_DOCKER_MODE = "fps_ok",
    FAKE_DOCKER_PULL_RC = "1",
    FAKE_DOCKER_DIGEST = "none"
  )
  d <- .fps_run_dir()

  expect_warning(
    out <- fps_run_docker(d, image = "fake/fps:pull", pull = TRUE),
    "`docker pull fake/fps:pull` failed (exit 1); continuing with local image.",
    fixed = TRUE
  )
  expect_length(out, 3L)
  expect_true("pull fake/fps:pull" %in% fake_calls(bin))
  expect_match(
    readLines(file.path(d, "docker_image.log")),
    "^# fake/fps:pull \\(digest unavailable"
  )
})

test_that("fps_run_docker() can skip the header check and the resource caps", {
  bin <- local_fake_bin("docker", FAKE_DOCKER_MODE = "fps_ok")
  p <- strsplit(.bio_header, ",", fixed = TRUE)[[1L]]
  p[c(11L, 17L)] <- p[c(17L, 11L)]
  d <- .fps_run_dir(bio = paste(p, collapse = ","))

  expect_error(fps_run_docker(d, image = "fake/fps:headers"), "does not match the column layout")
  expect_length(grep("^run ", fake_calls(bin)), 0L)

  out <- fps_run_docker(
    d,
    image = "fake/fps:headers",
    check_headers = FALSE,
    cpu_limit = NULL,
    mem_limit = Inf
  )
  expect_identical(fs::path_file(out), fps_output_files())
  expect_no_match(grep("^run ", fake_calls(bin), value = TRUE), "--cpus|--memory")
})

test_that("fps_run_docker() reports a benign log message without failing", {
  local_fake_bin("docker", FAKE_DOCKER_MODE = "fps_benign")
  d <- .fps_run_dir()

  expect_message(
    out <- fps_run_docker(d, image = "fake/fps:benign"),
    "FPSM reported 1 benign message\\(s\\) in .*FPS_log\\.txt, which move no carbon"
  )
  expect_identical(fs::path_file(out), fps_output_files())
})

test_that("fps_run_docker() fails on a serious log message, or warns when told to", {
  local_fake_bin("docker", FAKE_DOCKER_MODE = "fps_serious")
  d <- .fps_run_dir()

  expect_error(
    fps_run_docker(d, image = "fake/fps:serious"),
    "FPSM reported 1 problem\\(s\\) in .*FPS_log\\.txt"
  )
  expect_warning(
    out <- fps_run_docker(d, image = "fake/fps:serious", error_on_log = FALSE),
    "No proportions found for Forest To Mills"
  )
  expect_identical(fs::path_file(out), fps_output_files())
})

test_that("fps_run_docker() reports a failed run with what it printed", {
  local_fake_bin("docker", FAKE_DOCKER_MODE = "fps_fail")
  d <- .fps_run_dir()

  ## system2() also warns about the exit status; the error is what is under test.
  msg <- tryCatch(
    suppressWarnings(fps_run_docker(d, image = "fake/fps:fail")),
    error = conditionMessage
  )

  expect_match(msg, "FPSM run failed (exit 2) in ", fixed = TRUE)
  expect_match(msg, "Unhandled exception. System.IO.FileNotFoundException", fixed = TRUE)
})

test_that("fps_run_docker() deletes stale outputs, so a run that writes none fails", {
  local_fake_bin("docker", FAKE_DOCKER_MODE = "fps_nooutput")
  d <- .fps_run_dir()
  writeLines("stale", file.path(d, "FPS_raw_out.csv"))

  expect_error(
    fps_run_docker(d, image = "fake/fps:nooutput"),
    "FPSM exited 0 but did not write: FPS_log.txt, FPS_raw_out.csv, FPS_test_out.csv",
    fixed = TRUE
  )
  expect_false(file.exists(file.path(d, "FPS_raw_out.csv")))
})

test_that("a config must declare both flux logs, and both must exist", {
  d <- withr::local_tempdir()
  writeLines(.bio_header, file.path(d, "log_FluxBio.csv"))

  writeLines(c('LandisData  "FPS"', 'HarvestFileLive  "log_FluxBio.csv"'), file.path(d, "fps.txt"))
  expect_error(fps_run_docker(d, image = "unused"), "does not declare HarvestFileDOM")

  writeLines(
    c(
      'LandisData  "FPS"',
      'HarvestFileLive  "log_FluxBio.csv"',
      'HarvestFileDOM "log_FluxDOM.csv"'
    ),
    file.path(d, "fps.txt")
  )
  msg <- tryCatch(fps_run_docker(d, image = "unused"), error = conditionMessage)
  expect_match(msg, "input file named by the configuration is missing from .*: log_FluxDOM\\.csv$")
})

test_that("the flux-log header assertion reports a column the header does not have", {
  d <- withr::local_tempdir()
  writeLines("Time,row,column,ecoregion,species", bio <- file.path(d, "short.csv"))
  expect_error(
    landisutils:::.fps_check_flux_header(bio, "live"),
    "column 17: expected 'BioToFPS', found '<absent>'"
  )
})
