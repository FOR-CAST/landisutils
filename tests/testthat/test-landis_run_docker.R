## landis_run_docker() and .adopt_and_wait() against the fake `docker` in helper-fake-docker.R. The
## run loop polls every 2 s, so each run here takes 2 to 6 s. landis_assert_version() caches its
## result per image, so every test uses an image name of its own.

## A scenario directory holding an (empty) scenario file.
.docker_scenario <- function(env = parent.frame()) {
  d <- withr::local_tempdir("scen_", .local_envir = env)
  writeLines("LandisData  Scenario", file.path(d, "scenario.txt"))
  as.character(fs::path_real(d))
}

test_that("landis_run_docker() runs the container and records the image and resources", {
  ## The watchdog is armed only by a poll that sees the completion line while the container is still
  ## running, and polls are 2 s apart. The fake prints the line after the first poll, as a slow
  ## runner did, and stays up long enough for the next one.
  bin <- local_fake_bin(
    "docker",
    FAKE_DOCKER_MODE = "complete",
    FAKE_START_SEC = "0.5",
    FAKE_RUN_SEC = "4"
  )
  d <- .docker_scenario()
  img <- "fake/landis:run-complete"

  res <- capture_run_messages(landis_run_docker(
    d,
    image = img,
    mem_limit = NULL,
    startup_jitter = 0.01
  ))

  expect_identical(res$value$exit_code, 0L)
  expect_equal(res$value$peak_mem_bytes, 1.5 * 1024^3)
  expect_identical(readLines(file.path(d, "log", "docker_image.log")), .fake_docker_digest)
  expect_match(
    readLines(file.path(d, "log", "docker_stdout.log")),
    "Model run is complete.",
    fixed = TRUE,
    all = FALSE
  )
  resources <- readLines(file.path(d, "log", "docker_resources.log"))
  expect_match(resources, "^elapsed_sec: [0-9.]+$", all = FALSE)
  expect_match(resources, "^peak_mem_bytes: 1610612736$", all = FALSE)
  expect_match(resources, "^host_cpu_cores: [0-9]+$", all = FALSE)

  ## No memory cap: no --memory flag, and the message says so.
  expect_match(res$messages, "resources: +cpus=2, memory=unlimited", all = FALSE)
  expect_match(res$messages, "staggering start by", all = FALSE)
  expect_match(res$messages, "post-completion watchdog armed", all = FALSE)
  expect_match(res$messages, "Peak memory: 1.5 GiB", fixed = TRUE, all = FALSE)

  run <- grep("^run --rm --name ", fake_calls(bin), value = TRUE)
  expect_length(run, 1L)
  expect_match(run, "--name landis-run-[0-9a-f]{16} ")
  expect_match(run, "--entrypoint dotnet --user [0-9]+:[0-9]+ --cpus 2 -v ")
  expect_no_match(run, "--memory")
  expect_match(run, paste0(d, ":/sim -w /sim ", img, " .*Landis\\.Console\\.dll scenario\\.txt$"))
  ## The core version was checked against the image before the run.
  expect_match(fake_calls(bin)[[1L]], paste0("^run --rm --entrypoint /bin/sh ", img, " -c"))
})

test_that("landis_run_docker() errors on a non-zero exit and reports the effective memory cap", {
  bin <- local_fake_bin("docker", FAKE_DOCKER_MODE = "fail", FAKE_DOCKER_DIGEST = "none")
  d <- .docker_scenario()
  ## An earlier attempt, archived elsewhere, peaked at 2 GiB: the 1 GiB cap is raised to 3 GiB.
  prior <- withr::local_tempdir()
  dir.create(file.path(prior, "log"))
  writeLines("peak_mem_bytes: 2147483648", file.path(prior, "log", "docker_resources.log"))
  ## A host whose model and RAM cannot be read.
  local_mocked_bindings(host_cpu_info = function() {
    list(model = NA_character_, n_logical = 4L, ram_bytes = NA_real_)
  })

  msgs <- character()
  expect_error(
    withCallingHandlers(
      landis_run_docker(
        d,
        image = "fake/landis:run-fail",
        cpu_limit = NULL,
        mem_limit = "1g",
        prior_rep_dir = prior
      ),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    ),
    "LANDIS-II Docker run failed \\(exit code 3\\)"
  )
  expect_match(msgs, "resources: +cpus=unlimited, memory=3.0 GiB", all = FALSE)
  run <- grep("^run --rm --name ", fake_calls(bin), value = TRUE)
  expect_match(run, "--memory 3221225472b", fixed = TRUE)
  expect_no_match(run, "--cpus")
  ## The digest could not be read, and the sidecar says so rather than being left out.
  expect_match(readLines(file.path(d, "log", "docker_image.log")), "digest unavailable")
  ## The failed run still records its resources, which the next attempt's cap is raised from.
  resources <- readLines(file.path(d, "log", "docker_resources.log"))
  expect_true(all(
    c("host_cpu_model: NA", "host_cpu_cores: 4", "host_ram_bytes: NA") %in% resources
  ))
  expect_match(readLines(file.path(d, "log", "docker_stderr.log")), "could not be parsed")
})

test_that("landis_run_docker() warns when the pull fails and runs the local image", {
  ## `docker stats` output it cannot parse counts as no sample.
  bin <- local_fake_bin(
    "docker",
    FAKE_DOCKER_MODE = "complete",
    FAKE_DOCKER_PULL_RC = "1",
    FAKE_DOCKER_STATS = "-- / --"
  )
  d <- .docker_scenario()
  img <- "fake/landis:pull-fails"

  expect_warning(
    res <- capture_run_messages(landis_run_docker(d, image = img, pull = TRUE)),
    "`docker pull fake/landis:pull-fails` failed (exit code 1); continuing with local image.",
    fixed = TRUE
  )
  expect_identical(res$value$exit_code, 0L)
  expect_match(res$messages, "pulling: +fake/landis:pull-fails", all = FALSE)
  expect_true(paste("pull", img) %in% fake_calls(bin))
  expect_identical(res$value$peak_mem_bytes, 0)
  expect_match(
    res$messages,
    "Peak memory: (not sampled -- run too short)",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("landis_run_docker() stops a run that hangs after completing, and counts it a success", {
  bin <- local_fake_bin("docker", FAKE_DOCKER_MODE = "hang")
  d <- .docker_scenario()

  res <- capture_run_messages(landis_run_docker(
    d,
    image = "fake/landis:run-hang",
    post_completion_timeout_sec = 0.5
  ))

  ## `docker stop` makes the container exit 143, which the watchdog turns into success.
  expect_identical(res$value$exit_code, 0L)
  expect_match(res$messages, "post-completion timeout exceeded", all = FALSE)
  expect_match(res$messages, "docker exit 143 treated as success", all = FALSE)
  expect_match(fake_calls(bin), "^stop -t 30 landis-run-[0-9a-f]{16}$", all = FALSE)
})

test_that("landis_run_docker() adopts a running container that holds its name", {
  ## Another worker owns the replicate: `docker run` reports the name in use, the container is
  ## running, and the replicate's log shows the run completed by the time it exits.
  bin <- local_fake_bin("docker", FAKE_DOCKER_MODE = "conflict", ps_running = 1L)
  d <- .docker_scenario()
  writeLines("Model run is complete.", file.path(d, "Landis-log.txt"))

  res <- capture_run_messages(landis_run_docker(d, image = "fake/landis:adopt"))

  expect_identical(res$value$exit_code, 0L)
  expect_match(res$messages, "adopting the in-progress run", all = FALSE)
  expect_match(res$messages, "adopted from a concurrent worker", all = FALSE)
  ## Only the owner writes the resource log.
  expect_false(file.exists(file.path(d, "log", "docker_resources.log")))
  expect_length(grep("^run --rm --name ", fake_calls(bin)), 1L)
})

test_that("landis_run_docker() clears a stale name and retries as the owner", {
  ## The name is taken, but nothing is running and the replicate never completed.
  bin <- local_fake_bin("docker", FAKE_DOCKER_MODE = "conflict,complete")
  d <- .docker_scenario()

  res <- capture_run_messages(landis_run_docker(d, image = "fake/landis:retry-owner"))

  expect_identical(res$value$exit_code, 0L)
  expect_match(res$messages, "did not complete; retrying as owner", all = FALSE)
  calls <- fake_calls(bin)
  expect_length(grep("^run --rm --name ", calls), 2L)
  expect_match(calls, "^rm -f landis-run-[0-9a-f]{16}$", all = FALSE)
  expect_true(file.exists(file.path(d, "log", "docker_resources.log")))
})

test_that("landis_run_docker() gives up on a name that stays taken", {
  ## Every `docker run` finds the name in use, and the replicate never completes. Each attempt
  ## polls once (2 s), so this test takes about 20 s.
  bin <- local_fake_bin("docker", FAKE_DOCKER_MODE = "conflict")
  d <- .docker_scenario()

  expect_error(
    suppressMessages(landis_run_docker(d, image = "fake/landis:adopt-cap")),
    "could not acquire its replicate after 10 attempts"
  )
  ## the first run and ten retries, each name cleared before the next
  calls <- fake_calls(bin)
  expect_length(grep("^run --rm --name ", calls), 11L)
  expect_length(grep("^rm -f landis-run-", calls), 10L)
  expect_false(file.exists(file.path(d, "log", "docker_resources.log")))
})

test_that("landis_run_docker() moves finished output maps to `stream_to` during the run", {
  skip_if(!nzchar(Sys.which("rsync")), "rsync not available")
  local_fake_bin("docker", FAKE_DOCKER_MODE = "complete", FAKE_RUN_SEC = "1")
  d <- .docker_scenario()
  ## The run has reached timestep 10, so a timestep-1 map is two or more steps behind it.
  writeLines("Current time: 10", file.path(d, "Landis-log.txt"))
  dir.create(file.path(d, "fire"))
  writeLines("map", file.path(d, "fire", "severity-1.tif"))
  dest <- file.path(withr::local_tempdir(), "rep01.partial")

  suppressMessages(landis_run_docker(
    d,
    image = "fake/landis:stream",
    stream_to = dest,
    stream_every_sec = 0,
    stream_jitter_frac = 0
  ))

  expect_identical(readLines(file.path(dest, "fire", "severity-1.tif")), "map")
  expect_false(file.exists(file.path(d, "fire", "severity-1.tif")))
})

test_that("landis_run_docker() checks for the scenario file before running anything", {
  bin <- local_fake_bin("docker")
  d <- withr::local_tempdir()
  expect_error(
    landis_run_docker(d, image = "fake/landis:no-scenario"),
    "scenario file not found: .*scenario\\.txt"
  )
  expect_length(grep("^run --rm --name ", fake_calls(bin)), 0L)
})

test_that("landis_run_docker() refuses an image that is not the target LANDIS-II version", {
  bin <- local_fake_bin("docker", FAKE_LANDIS_VERSION = "7.0")
  d <- .docker_scenario()
  expect_error(landis_run_docker(d, image = "fake/landis:v7"), "v8 is required")
  expect_length(grep("^run --rm --name ", fake_calls(bin)), 0L)
})

## ---- .adopt_and_wait ---------------------------------------------------------------------------

test_that(".adopt_and_wait() stops an adopted container once the grace period has passed", {
  bin <- local_fake_bin("docker", ps_running = 2L)
  stdout_log <- file.path(withr::local_tempdir(), "docker_stdout.log")
  writeLines("Model run is complete.", stdout_log)

  expect_true(.adopt_and_wait("landis-run-adopted", stdout_log, post_completion_timeout_sec = 0.5))
  expect_true("stop -t 30 landis-run-adopted" %in% fake_calls(bin))
})

test_that(".adopt_and_wait() only waits when the run has not logged completion", {
  bin <- local_fake_bin("docker", ps_running = 1L)
  stdout_log <- file.path(withr::local_tempdir(), "docker_stdout.log")
  writeLines("Current time: 5", stdout_log)

  expect_false(.adopt_and_wait("landis-run-waiting", stdout_log, post_completion_timeout_sec = 0))
  expect_false(any(grepl("^stop ", fake_calls(bin))))
  ## It polled until `docker ps` no longer listed the container.
  expect_length(grep("^ps -q --filter name=\\^landis-run-waiting\\$$", fake_calls(bin)), 2L)
})
