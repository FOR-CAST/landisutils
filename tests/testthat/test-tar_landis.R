## tar_landis() produces a tar_target_raw whose command embeds the
## input-hash idempotency machinery. These tests check the *structure* of
## the generated command (parse-time properties); end-to-end behaviour with
## an actual LANDIS-II run is covered by the integration suite in
## inst/integration-tests/.

testthat::test_that("tar_landis() embeds hash-based skip check in command", {
  testthat::skip_if_not_installed("targets")

  ## a minimal tar_landis() invocation that returns a tar_target_raw
  tgt <- landisutils::tar_landis(
    name = test_run,
    scenario_dir = "fake/scenario",
    rep_index = 1L,
    deps = list("fake/scenario/scenario.txt"),
    method = "local",
    base_seed = 12345L
  )

  cmd_chr <- deparse(tgt$command$expr, width.cutoff = 500L) |> paste(collapse = "\n")

  ## Hash sidecar path is named
  testthat::expect_match(cmd_chr, "input_hash\\.json", fixed = FALSE)
  ## The input hash is computed from the current inputs
  testthat::expect_match(cmd_chr, ".input_hash <- landisutils::landis_input_hash(", fixed = TRUE)
  ## Skip check compares the saved hash against the current inputs
  testthat::expect_match(cmd_chr, "landisutils::landis_rep_is_current(", fixed = TRUE)
  ## Hash is written via jsonlite after a successful run
  testthat::expect_match(cmd_chr, "jsonlite::write_json", fixed = TRUE)
})

testthat::test_that("tar_landis() delegates the input hash and skip check to exported functions", {
  testthat::skip_if_not_installed("targets")

  ## a minimal tar_landis() invocation that returns a tar_target_raw
  tgt <- landisutils::tar_landis(
    name = test_run,
    scenario_dir = "fake/scenario",
    rep_index = 1L,
    deps = list("fake/scenario/scenario.txt"),
    method = "local",
    base_seed = 12345L
  )

  cmd_chr <- deparse(tgt$command$expr, width.cutoff = 500L) |> paste(collapse = "\n")

  testthat::expect_match(cmd_chr, "landisutils::landis_input_hash(", fixed = TRUE)
  testthat::expect_match(cmd_chr, "landisutils::landis_rep_is_current(", fixed = TRUE)
  testthat::expect_no_match(cmd_chr, "sort(.dep_files)", fixed = TRUE)
})

testthat::test_that("tar_landis(force = TRUE) bakes the force flag into the skip check", {
  testthat::skip_if_not_installed("targets")

  forced <- landisutils::tar_landis(
    name = test_run_forced,
    scenario_dir = "fake/scenario",
    rep_index = 1L,
    deps = list("fake/scenario/scenario.txt"),
    method = "local",
    force = TRUE
  )
  cmd_chr <- deparse(forced$command$expr, width.cutoff = 500L) |> paste(collapse = "\n")
  ## When force = TRUE the literal value TRUE is baked into the skip check's
  ## `force` argument, so the replicate is never counted as current.
  testthat::expect_match(cmd_chr, "landis_rep_is_current\\([^)]*force = TRUE\\)")

  ## And the unforced default is the opposite
  unforced <- landisutils::tar_landis(
    name = test_run_unforced,
    scenario_dir = "fake/scenario",
    rep_index = 1L,
    deps = list("fake/scenario/scenario.txt"),
    method = "local"
  )
  cmd_chr2 <- deparse(unforced$command$expr, width.cutoff = 500L) |> paste(collapse = "\n")
  testthat::expect_match(cmd_chr2, "landis_rep_is_current\\([^)]*force = FALSE\\)")
})

testthat::test_that("tar_landis(method = 'docker') forwards post_completion_timeout_sec", {
  testthat::skip_if_not_installed("targets")

  ## Default: 300 s grace period baked into the landis_run_docker() call.
  default_tgt <- landisutils::tar_landis(
    name = test_run_docker,
    scenario_dir = "fake/scenario",
    rep_index = 1L,
    deps = list("fake/scenario/scenario.txt"),
    method = "docker"
  )
  cmd_default <- deparse(default_tgt$command$expr, width.cutoff = 500L) |> paste(collapse = "\n")
  testthat::expect_match(cmd_default, "landisutils::landis_run_docker", fixed = TRUE)
  testthat::expect_match(cmd_default, "post_completion_timeout_sec = 300", fixed = TRUE)

  ## Inf disables the watchdog and must be reachable from the factory.
  disabled_tgt <- landisutils::tar_landis(
    name = test_run_docker_nowatchdog,
    scenario_dir = "fake/scenario",
    rep_index = 1L,
    deps = list("fake/scenario/scenario.txt"),
    method = "docker",
    post_completion_timeout_sec = Inf
  )
  cmd_disabled <- deparse(disabled_tgt$command$expr, width.cutoff = 500L) |> paste(collapse = "\n")
  testthat::expect_match(cmd_disabled, "post_completion_timeout_sec = Inf", fixed = TRUE)
})

testthat::test_that(".watchdog_should_stop() fires only after the grace period (Inf disables)", {
  should_stop <- landisutils:::.watchdog_should_stop

  ## Marker not yet seen: never stop (and tolerate an NA arming time).
  testthat::expect_false(should_stop(
    completion_seen = FALSE,
    seen_at = NA_real_,
    now = 100,
    timeout = 300
  ))
  ## Seen, but still inside the grace period.
  testthat::expect_false(should_stop(
    completion_seen = TRUE,
    seen_at = 100,
    now = 350,
    timeout = 300
  ))
  ## Seen, grace period exceeded -> stop.
  testthat::expect_true(should_stop(
    completion_seen = TRUE,
    seen_at = 100,
    now = 401,
    timeout = 300
  ))
  ## Inf timeout disables the watchdog even long after the marker.
  testthat::expect_false(should_stop(
    completion_seen = TRUE,
    seen_at = 100,
    now = 1e6,
    timeout = Inf
  ))
})

testthat::test_that(".landis_run_complete() detects the completion marker in Landis-log.txt", {
  is_complete <- landisutils:::.landis_run_complete
  d <- withr::local_tempdir()

  ## No Landis-log.txt yet.
  testthat::expect_identical(is_complete(d), FALSE)

  ## Log present but no completion marker.
  writeLines(c("Starting LANDIS-II", "timestep 1"), file.path(d, "Landis-log.txt"))
  testthat::expect_identical(is_complete(d), FALSE)

  ## Completion marker present.
  writeLines(
    c("timestep 50", "Model run is complete.", "Shutting down"),
    file.path(d, "Landis-log.txt")
  )
  testthat::expect_identical(is_complete(d), TRUE)
})

testthat::test_that(".docker_container_running() is FALSE (not an error) for an unknown container", {
  testthat::skip_if_not(.docker_available(), "docker (with Linux containers) not available")
  running <- landisutils:::.docker_container_running
  testthat::expect_identical(running("landis-run-pkgtest-does-not-exist-0000"), FALSE)
})

testthat::test_that("landis_archive_rep() moves a completed rep and deletes the scratch source", {
  ## Windows takes the fs::dir_copy() path, so rsync is irrelevant there -- and REQUIRING it was how
  ## this test came to run rsync against "C:/..." paths on the Windows runner, which rsync reads as a
  ## remote host and rejects with "The source and destination cannot both be remote".
  testthat::skip_if(
    .Platform$OS.type != "windows" && unname(Sys.which("rsync")) == "",
    "rsync not available"
  )
  root <- withr::local_tempdir()
  src <- fs::dir_create(fs::path(root, "scratch", "rep01"))
  fs::dir_create(fs::path(src, "log"))
  writeLines("complete", fs::path(src, "Landis-log.txt"))
  writeLines("x", fs::path(src, "log", "input_hash.json"))
  dest <- fs::path(root, "final", "rep01")

  ret <- landisutils::landis_archive_rep(src, dest)

  testthat::expect_identical(as.character(ret), as.character(dest))
  testthat::expect_true(fs::file_exists(fs::path(dest, "Landis-log.txt")))
  testthat::expect_true(fs::file_exists(fs::path(dest, "log", "input_hash.json")))
  ## move semantics: scratch source is gone after a verified copy
  testthat::expect_false(fs::dir_exists(src))
})

testthat::test_that("landis_archive_rep() is a no-op when source and destination are the same path", {
  d <- withr::local_tempdir()
  writeLines("keep", fs::path(d, "marker.txt"))
  ret <- landisutils::landis_archive_rep(d, d)
  testthat::expect_identical(as.character(ret), as.character(d))
  ## same path: nothing is deleted
  testthat::expect_true(fs::file_exists(fs::path(d, "marker.txt")))
})

testthat::test_that("tar_landis(work_root=) runs under scratch but tracks the final location", {
  testthat::skip_if_not_installed("targets")
  tgt <- landisutils::tar_landis(
    name = test_run,
    scenario_dir = "fake/scenario",
    rep_index = 1L,
    deps = list("fake/scenario/scenario.txt"),
    method = "docker",
    work_root = "/scratch/work"
  )
  cmd_chr <- deparse(tgt$command$expr, width.cutoff = 500L) |> paste(collapse = "\n")
  ## skip-check + collection reference the final (tracked) rep dir, not scratch
  testthat::expect_match(cmd_chr, "final_rep_dir")
  ## the completed rep is moved off scratch via landis_archive_rep()
  testthat::expect_match(cmd_chr, "landis_archive_rep")
  ## the explicit work_root literal is baked into the staged run dir
  testthat::expect_match(cmd_chr, "/scratch/work", fixed = TRUE)
  ## each attempt is staged afresh, so the run reads an earlier attempt's peak from the final dir
  testthat::expect_match(cmd_chr, "prior_rep_dir = .final_rep_dir", fixed = TRUE)
})

testthat::test_that("tar_landis() has no memory cap by default and bakes an explicit one in", {
  testthat::skip_if_not_installed("targets")
  dflt <- landisutils::tar_landis(
    name = test_mem_default,
    scenario_dir = "fake/scenario",
    rep_index = 1L,
    deps = list("fake/scenario/scenario.txt"),
    method = "docker"
  )
  capped <- landisutils::tar_landis(
    name = test_mem_32g,
    scenario_dir = "fake/scenario",
    rep_index = 1L,
    deps = list("fake/scenario/scenario.txt"),
    method = "docker",
    mem_limit = "32g"
  )
  cmd <- function(tgt) paste(deparse(tgt$command$expr, width.cutoff = 500L), collapse = "\n")
  testthat::expect_match(cmd(dflt), "mem_limit = NULL", fixed = TRUE)
  testthat::expect_match(cmd(capped), 'mem_limit = "32g"', fixed = TRUE)
})

testthat::test_that(".docker_mem_sample() parses a sample, and gives NA without a warning when the container has gone", {
  sample_mem <- landisutils:::.docker_mem_sample
  fake <- function(status, stdout = "") {
    function(...) list(status = status, stdout = stdout, stderr = "")
  }
  testthat::expect_equal(sample_mem("c", run = fake(0L, "1.5GiB / 10GiB\n")), 1.5 * 1024^3)
  ## `docker stats` exits 1 for a container that stopped between the liveness check and the poll.
  testthat::expect_no_warning(gone <- sample_mem("c", run = fake(1L)))
  testthat::expect_identical(gone, NA_real_)
  testthat::expect_identical(sample_mem("c", run = fake(0L, "\n")), NA_real_)
  testthat::expect_identical(sample_mem("c", run = function(...) stop("no docker")), NA_real_)
})
