## tar_landis() produces a tar_target_raw whose command embeds the
## input-hash idempotency machinery. The first tests check the *structure* of
## the generated command (parse-time properties); later ones evaluate it with
## the run functions mocked. End-to-end behaviour with an actual LANDIS-II run
## is covered by the integration suite in inst/integration-tests/.

## The target's command as text. The command is built with bquote() inside tar_landis(), so under
## covr it carries counter calls; strip them first (helper-source.R).
.command_src <- function(tgt) {
  expr <- .strip_covr(tgt$command$expr)
  paste(unlist(lapply(expr, deparse, width.cutoff = 500L)), collapse = "\n")
}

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

  cmd_chr <- .command_src(tgt)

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

  cmd_chr <- .command_src(tgt)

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
  cmd_chr <- .command_src(forced)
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
  cmd_chr2 <- .command_src(unforced)
  testthat::expect_match(cmd_chr2, "landis_rep_is_current\\([^)]*force = FALSE\\)")
})

testthat::test_that("tar_landis() takes the run method from the option, else docker off Windows", {
  testthat::skip_if_not_installed("targets")
  testthat::skip_on_os("windows")

  make <- function() {
    landisutils::tar_landis(
      name = test_run_default_method,
      scenario_dir = "fake/scenario",
      rep_index = 1L,
      deps = list("fake/scenario/scenario.txt")
    )
  }
  withr::local_options(landisutils.run.method = NULL)
  testthat::expect_match(.command_src(make()), "landisutils::landis_run_docker(", fixed = TRUE)

  withr::local_options(landisutils.run.method = "local")
  cmd_chr <- .command_src(make())
  testthat::expect_match(cmd_chr, "landisutils::landis_run_local(", fixed = TRUE)
  testthat::expect_no_match(cmd_chr, "landis_run_docker", fixed = TRUE)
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
  cmd_default <- .command_src(default_tgt)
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
  cmd_disabled <- .command_src(disabled_tgt)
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
  cmd_chr <- .command_src(tgt)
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
  cmd <- .command_src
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

testthat::test_that(".fmt_duration() and .fmt_bytes() switch units at each boundary", {
  testthat::expect_identical(.fmt_duration(0), "0s")
  testthat::expect_identical(.fmt_duration(59.4), "59s")
  testthat::expect_identical(.fmt_duration(59.6), "1m 00s")
  testthat::expect_identical(.fmt_duration(61), "1m 01s")
  testthat::expect_identical(.fmt_duration(3599), "59m 59s")
  testthat::expect_identical(.fmt_duration(3600), "1h 00m 00s")
  testthat::expect_identical(.fmt_duration(90061), "25h 01m 01s")

  testthat::expect_identical(.fmt_bytes(0), "0 B")
  testthat::expect_identical(.fmt_bytes(1023), "1023 B")
  testthat::expect_identical(.fmt_bytes(1024), "1.0 KiB")
  testthat::expect_identical(.fmt_bytes(1536), "1.5 KiB")
  testthat::expect_identical(.fmt_bytes(1024^2), "1.0 MiB")
  testthat::expect_identical(.fmt_bytes(1024^3 - 1), "1024.0 MiB")
  testthat::expect_identical(.fmt_bytes(1.5 * 1024^3), "1.5 GiB")
  testthat::expect_identical(.fmt_bytes(2 * 1024^4), "2048.0 GiB")
})

## ---- landis_run_local() against a fake `dotnet` (helper-fake-docker.R) --------------------------

.local_scenario <- function(env = parent.frame()) {
  d <- withr::local_tempdir("scen_", .local_envir = env)
  writeLines("LandisData  Scenario", file.path(d, "scenario.txt"))
  as.character(fs::path_real(d))
}

testthat::test_that("landis_run_local() runs dotnet on the console landis_find() returns", {
  bin <- local_fake_bin("dotnet", FAKE_RUN_SEC = "1")
  d <- .local_scenario()
  console <- file.path(withr::local_tempdir(), "Landis.Console.dll")
  file.create(console)
  withr::local_envvar(LANDIS_CONSOLE = console)

  res <- capture_run_messages(landis_run_local(d))

  testthat::expect_identical(res$value$exit_code, 0L)
  testthat::expect_gt(res$value$peak_mem_bytes, 0)
  ## The version probe (console only), then the run.
  testthat::expect_identical(fake_calls(bin, "dotnet"), c(console, paste(console, "scenario.txt")))
  testthat::expect_match(
    readLines(file.path(d, "log", "local_stdout.log")),
    "Model run is complete.",
    fixed = TRUE
  )
  resources <- readLines(file.path(d, "log", "local_resources.log"))
  testthat::expect_match(resources, "^elapsed_sec: [0-9.]+$", all = FALSE)
  testthat::expect_match(resources, "^peak_mem_bytes: [1-9][0-9]*$", all = FALSE)
  testthat::expect_match(resources, "^host_ram_bytes: ", all = FALSE)
  testthat::expect_true(any(grepl(console, res$messages, fixed = TRUE)))
  testthat::expect_match(res$messages, "LANDIS-II local run completed", all = FALSE)
  testthat::expect_match(res$messages, "Peak memory: [0-9.]+ [KMG]iB", all = FALSE)
})

testthat::test_that("landis_run_local() errors on a non-zero exit and on a missing scenario", {
  local_fake_bin("dotnet", FAKE_DOTNET_RC = "3")
  d <- .local_scenario()

  testthat::expect_error(
    suppressMessages(landis_run_local(d, console = "/opt/x/Landis.Console.dll")),
    "LANDIS-II local run failed \\(exit code 3\\)"
  )
  ## The resources are still recorded for the failed run.
  testthat::expect_true(file.exists(file.path(d, "log", "local_resources.log")))

  testthat::expect_error(
    landis_run_local(withr::local_tempdir(), console = "/opt/x/Landis.Console.dll"),
    "scenario file not found"
  )
})

testthat::test_that("landis_run_local() records what it could not measure as unknown", {
  local_fake_bin("dotnet")
  d <- .local_scenario()
  testthat::local_mocked_bindings(
    ps_memory_info = function(...) stop("process has gone"),
    .package = "ps"
  )
  testthat::local_mocked_bindings(host_cpu_info = function() {
    list(model = NA_character_, n_logical = 2L, ram_bytes = NA_real_)
  })

  res <- capture_run_messages(landis_run_local(d, console = "/opt/x/Landis.Console.dll"))

  testthat::expect_identical(res$value$peak_mem_bytes, 0)
  testthat::expect_match(res$messages, "(not sampled -- run too short)", fixed = TRUE, all = FALSE)
  resources <- readLines(file.path(d, "log", "local_resources.log"))
  testthat::expect_true(all(
    c("peak_mem_bytes: 0", "host_cpu_model: NA", "host_ram_bytes: NA") %in% resources
  ))
})

## ---- the tar_landis() command, evaluated with the run functions mocked ------------------------

## A scenario directory laid out as a project lays it out, <root>/final/<scenario>/<studyArea>, with a
## scenario file carrying a seed line and an output manifest naming one extra output.
.tar_landis_scenario <- function(env = parent.frame()) {
  root <- withr::local_tempdir("tarlandis_", .local_envir = env)
  sd <- fs::dir_create(fs::path(root, "final", "scenA", "studyA"))
  writeLines(
    c("LandisData  Scenario", ">> RandomNumberSeed    4357  << optional parameter"),
    fs::path(sd, "scenario.txt")
  )
  writeLines("fire/log.csv", fs::path(sd, "output_manifest.txt"))
  sd <- as.character(fs::path_real(sd))
  list(root = as.character(fs::path_real(root)), sd = sd, scenario = file.path(sd, "scenario.txt"))
}

## A stand-in for landis_run_docker() / landis_run_local(): records its arguments in `rec$calls`
## and writes what a completed run leaves in its replicate directory.
.fake_landis_run <- function(rec) {
  function(scenario_dir, ...) {
    rec$calls <- c(rec$calls, list(c(list(scenario_dir = scenario_dir), list(...))))
    fs::dir_create(fs::path(scenario_dir, c("log", "output", "fire")))
    writeLines(
      c("Current time: 10", "Model run is complete."),
      fs::path(scenario_dir, "Landis-log.txt")
    )
    writeLines("elapsed_sec: 1.0", fs::path(scenario_dir, "log", "docker_resources.log"))
    writeLines("map", fs::path(scenario_dir, "output", "biomass-10.tif"))
    writeLines("fire", fs::path(scenario_dir, "fire", "log.csv"))
    invisible(list(exit_code = 0L))
  }
}

## Evaluate a target's command the way {targets} does, with its upstream values bound.
.eval_command <- function(tgt, ...) {
  eval(tgt$command$expr, envir = list2env(list(...), parent = globalenv()))
}

testthat::test_that("the tar_landis() command runs on scratch, archives the replicate, then skips it", {
  testthat::skip_if_not_installed("targets")
  testthat::skip_if(
    .Platform$OS.type == "windows" || !nzchar(Sys.which("rsync")),
    "rsync not available"
  )
  s <- .tar_landis_scenario()
  scratch <- as.character(fs::dir_create(fs::path(s$root, "scratch")))
  withr::local_envvar(LANDIS_SCRATCH = scratch)
  rec <- new.env()
  testthat::local_mocked_bindings(landis_run_docker = .fake_landis_run(rec))

  tgt <- tar_landis(
    name = run_out,
    scenario_dir = scen_dir,
    rep_index = rep_idx,
    deps = list(scen_file),
    method = "docker",
    base_seed = 7L,
    mem_limit = "4g"
  )
  files <- .eval_command(tgt, scen_dir = s$sd, rep_idx = 1L, scen_file = s$scenario)

  final_rep <- file.path(s$sd, "rep01")
  testthat::expect_setequal(
    as.character(files),
    file.path(
      final_rep,
      c("log/docker_resources.log", "log/input_hash.json", "output/biomass-10.tif", "fire/log.csv")
    )
  )
  ## It ran under <scratch>/<scenario>/<studyArea>/rep01, which was moved to the final location.
  testthat::expect_length(rec$calls, 1L)
  run <- rec$calls[[1L]]
  testthat::expect_identical(
    as.character(run$scenario_dir),
    file.path(scratch, "scenA", "studyA", "rep01")
  )
  testthat::expect_false(fs::dir_exists(run$scenario_dir))
  testthat::expect_identical(as.character(run$prior_rep_dir), final_rep)
  testthat::expect_identical(run$stream_to, paste0(final_rep, ".partial"))
  testthat::expect_identical(run$mem_limit, "4g")
  testthat::expect_identical(run$image, getOption("landisutils.docker.image"))
  ## The staged scenario carries this replicate's seed, base_seed + rep_index - 1.
  testthat::expect_match(
    readLines(file.path(final_rep, "scenario.txt")),
    "^RandomNumberSeed +7 ",
    all = FALSE
  )
  testthat::expect_identical(
    jsonlite::read_json(file.path(final_rep, "log", "input_hash.json"))$input_hash,
    landis_input_hash(s$scenario, base_seed = 7L, rep_index = 1L, scenario_file = "scenario.txt")
  )

  ## Evaluated again with the same inputs, the replicate is current: no run, the same files.
  files_again <- .eval_command(tgt, scen_dir = s$sd, rep_idx = 1L, scen_file = s$scenario)
  testthat::expect_length(rec$calls, 1L)
  testthat::expect_setequal(as.character(files_again), as.character(files))
})

testthat::test_that("the tar_landis() command archives a failed run, then re-raises its error", {
  testthat::skip_if_not_installed("targets")
  testthat::skip_if(
    .Platform$OS.type == "windows" || !nzchar(Sys.which("rsync")),
    "rsync not available"
  )
  s <- .tar_landis_scenario()
  scratch <- as.character(fs::dir_create(fs::path(s$root, "scratch")))
  tgt <- tar_landis(
    name = run_fail,
    scenario_dir = scen_dir,
    rep_index = rep_idx,
    deps = list(scen_file),
    method = "docker",
    work_root = scratch
  )
  testthat::local_mocked_bindings(landis_run_docker = function(scenario_dir, ...) {
    writeLines("Current time: 3", fs::path(scenario_dir, "Landis-log.txt"))
    stop("LANDIS-II Docker run failed (exit code 3)", call. = FALSE)
  })

  testthat::expect_error(
    .eval_command(tgt, scen_dir = s$sd, rep_idx = 1L, scen_file = s$scenario),
    "exit code 3"
  )
  ## The partial run is kept at the final location for inspection, with no input hash.
  final_rep <- file.path(s$sd, "rep01")
  testthat::expect_identical(readLines(file.path(final_rep, "Landis-log.txt")), "Current time: 3")
  testthat::expect_false(file.exists(file.path(final_rep, "log", "input_hash.json")))
  testthat::expect_false(fs::dir_exists(file.path(scratch, "scenA", "studyA", "rep01")))

  ## When that archive fails as well, the scratch copy stays and the run's error still surfaces.
  testthat::local_mocked_bindings(landis_archive_rep = function(...) stop("share unmounted"))
  testthat::expect_error(
    testthat::expect_warning(
      .eval_command(tgt, scen_dir = s$sd, rep_idx = 2L, scen_file = s$scenario),
      "scratch rep dir retained at [^\n]*rep02"
    ),
    "exit code 3"
  )
  testthat::expect_true(fs::dir_exists(file.path(scratch, "scenA", "studyA", "rep02")))
})

testthat::test_that("the tar_landis() command refuses a replicate running on another host", {
  testthat::skip_if_not_installed("targets")
  testthat::skip_if(
    .Platform$OS.type == "windows" || !nzchar(Sys.which("rsync")),
    "rsync not available"
  )
  s <- .tar_landis_scenario()
  scratch <- as.character(fs::dir_create(fs::path(s$root, "scratch")))
  withr::local_envvar(LANDIS_SCRATCH = scratch)
  rec <- new.env()
  testthat::local_mocked_bindings(landis_run_docker = .fake_landis_run(rec))
  tgt <- tar_landis(
    name = run_out,
    scenario_dir = scen_dir,
    rep_index = rep_idx,
    deps = list(scen_file),
    method = "docker"
  )
  ## host-a ran the replicate on its scratch, streaming a map to the shared staging directory, and
  ## its worker died; the branch is dispatched again, to host-b.
  final_rep <- file.path(s$sd, "rep01")
  staging <- paste0(final_rep, ".partial")
  testthat::local_mocked_bindings(.host_name = function() "host-a")
  .write_rep_owner(staging, "landis-run-0123456789abcdef", file.path(scratch, "scenA/studyA/rep01"))
  dir.create(file.path(staging, "fire"))
  writeLines("map from host-a", file.path(staging, "fire", "severity-10.tif"))
  testthat::local_mocked_bindings(.host_name = function() "host-b")

  testthat::expect_error(
    .eval_command(tgt, scen_dir = s$sd, rep_idx = 1L, scen_file = s$scenario),
    class = "landis_rep_owned_elsewhere"
  )
  ## Before anything was staged or run, and with host-a's run left as it was.
  testthat::expect_length(rec$calls, 0L)
  testthat::expect_false(fs::dir_exists(file.path(scratch, "scenA")))
  testthat::expect_false(fs::dir_exists(final_rep))
  testthat::expect_identical(
    readLines(file.path(staging, "fire", "severity-10.tif")),
    "map from host-a"
  )
  testthat::expect_identical(landis_rep_owner(final_rep)$host, "host-a")

  ## Dispatched to host-a, it goes ahead (here the stand-in run completes), and the record is not
  ## published with the replicate.
  testthat::local_mocked_bindings(.host_name = function() "host-a")
  .eval_command(tgt, scen_dir = s$sd, rep_idx = 1L, scen_file = s$scenario)
  testthat::expect_length(rec$calls, 1L)
  testthat::expect_identical(
    readLines(file.path(final_rep, "fire", "severity-10.tif")),
    "map from host-a"
  )
  testthat::expect_false(file.exists(file.path(final_rep, ".landis_run_owner.json")))
  testthat::expect_null(landis_rep_owner(final_rep))
})

testthat::test_that("the tar_landis() command runs in place when there is no scratch root", {
  testthat::skip_if_not_installed("targets")
  s <- .tar_landis_scenario()
  withr::local_envvar(LANDIS_SCRATCH = "")
  rec <- new.env()
  testthat::local_mocked_bindings(
    landis_run_local = .fake_landis_run(rec),
    landis_run_docker = .fake_landis_run(rec)
  )

  local_tgt <- tar_landis(
    name = run_local,
    scenario_dir = scen_dir,
    rep_index = rep_idx,
    deps = list(scen_file),
    method = "local",
    console = "/opt/x/Landis.Console.dll"
  )
  files <- .eval_command(local_tgt, scen_dir = s$sd, rep_idx = 1L, scen_file = s$scenario)

  run <- rec$calls[[1L]]
  testthat::expect_identical(as.character(run$scenario_dir), file.path(s$sd, "rep01"))
  testthat::expect_identical(run$console, "/opt/x/Landis.Console.dll")
  testthat::expect_identical(run$scenario_file, "scenario.txt")
  ## Archiving onto itself is a no-op: the outputs stay where they were written.
  testthat::expect_true(file.exists(file.path(s$sd, "rep01", "output", "biomass-10.tif")))
  testthat::expect_true(file.path(s$sd, "rep01", "log", "input_hash.json") %in% files)

  testthat::expect_true(file.path(s$sd, "rep01", "fire", "log.csv") %in% files)

  ## A Docker run in place has nowhere to stream to. Without a manifest, only the log and
  ## output directories are returned.
  file.remove(file.path(s$sd, "output_manifest.txt"))
  docker_tgt <- tar_landis(
    name = run_docker,
    scenario_dir = scen_dir,
    rep_index = rep_idx,
    deps = list(scen_file),
    method = "docker"
  )
  files <- .eval_command(docker_tgt, scen_dir = s$sd, rep_idx = 2L, scen_file = s$scenario)
  testthat::expect_length(rec$calls, 2L)
  testthat::expect_identical(as.character(rec$calls[[2L]]$scenario_dir), file.path(s$sd, "rep02"))
  testthat::expect_null(rec$calls[[2L]]$stream_to)
  testthat::expect_setequal(
    files,
    file.path(
      s$sd,
      "rep02",
      c("log/docker_resources.log", "log/input_hash.json", "output/biomass-10.tif")
    )
  )
})

## ---- landis_archive_rep() retries, against a fake `rsync` (helper-fake-docker.R) ---------------

## A completed replicate on "scratch" and the final location it is to be moved to.
.archive_fixture <- function(env = parent.frame()) {
  root <- withr::local_tempdir("archive_", .local_envir = env)
  src <- file.path(root, "scratch", "rep01")
  fs::dir_create(file.path(src, "log"))
  writeLines("Model run is complete.", file.path(src, "Landis-log.txt"))
  writeLines("{}", file.path(src, "log", "input_hash.json"))
  list(src = src, dest = file.path(root, "final", "rep01"))
}

.archive_error <- function(...) {
  tryCatch(landis_archive_rep(...), error = conditionMessage)
}

testthat::test_that("landis_archive_rep() gives up at once on an rsync usage error", {
  bin <- local_fake_bin("rsync", FAKE_RSYNC_RC = "1")
  a <- .archive_fixture()

  msg <- .archive_error(a$src, a$dest, max_tries = 5L, backoff_sec = 0)

  testthat::expect_match(
    msg,
    "rsync of completed replicate failed after 1 attempt(s) (exit 1)",
    fixed = TRUE
  )
  testthat::expect_match(msg, "fake transfer error (code 1)", fixed = TRUE)
  testthat::expect_length(fake_calls(bin, "rsync"), 1L)
  ## Nothing was lost: the scratch copy stays and nothing was published.
  testthat::expect_true(file.exists(file.path(a$src, "Landis-log.txt")))
  testthat::expect_false(fs::dir_exists(a$dest))
})

testthat::test_that("landis_archive_rep() retries a transfer error up to max_tries", {
  bin <- local_fake_bin("rsync", FAKE_RSYNC_RC = "23")
  a <- .archive_fixture()

  msg <- .archive_error(a$src, a$dest, max_tries = 3L, backoff_sec = 0)

  testthat::expect_match(msg, "failed after 3 attempt(s) (exit 23)", fixed = TRUE)
  testthat::expect_identical(
    fake_calls(bin, "rsync"),
    ## the source is resolved (on macOS the temporary directory is under /private)
    rep(paste0("-a --partial ", normalizePath(a$src), "/ ", a$dest, ".partial/"), 3L)
  )
  testthat::expect_true(fs::dir_exists(a$src))
})

testthat::test_that("landis_archive_rep() publishes after a retry succeeds, replacing the old copy", {
  bin <- local_fake_bin("rsync", FAKE_RSYNC_RC = "23,0")
  a <- .archive_fixture()
  fs::dir_create(a$dest)
  writeLines("stale", file.path(a$dest, "stale.txt"))

  testthat::expect_identical(landis_archive_rep(a$src, a$dest, backoff_sec = 0), a$dest)

  testthat::expect_length(fake_calls(bin, "rsync"), 2L)
  testthat::expect_identical(
    readLines(file.path(a$dest, "Landis-log.txt")),
    "Model run is complete."
  )
  testthat::expect_true(file.exists(file.path(a$dest, "log", "input_hash.json")))
  testthat::expect_false(file.exists(file.path(a$dest, "stale.txt")))
  testthat::expect_false(fs::dir_exists(paste0(a$dest, ".partial")))
  testthat::expect_false(fs::dir_exists(a$src))
})

testthat::test_that("landis_archive_rep() treats a missing rsync as a failed attempt", {
  testthat::skip_on_os("windows")
  a <- .archive_fixture()
  withr::local_envvar(PATH = withr::local_tempdir())

  msg <- .archive_error(a$src, a$dest, max_tries = 2L, backoff_sec = 0)

  testthat::expect_match(msg, "failed after 2 attempt(s) (exit 127)", fixed = TRUE)
  testthat::expect_true(fs::dir_exists(a$src))
})
