## The owner record landis_run_docker() keeps while a replicate runs, and the check that refuses a
## replicate in progress on another host.

## A replicate's final directory, as tar_landis() names it, with nothing in it yet.
.owner_rep <- function(env = parent.frame()) {
  file.path(withr::local_tempdir("owner_", .local_envir = env), "rep01")
}

test_that("landis_rep_owner() reads the record from the staging directory, then the replicate", {
  rep <- .owner_rep()
  expect_null(landis_rep_owner(rep))

  ## In place, the record is in the replicate's own directory.
  local_mocked_bindings(.host_name = function() "host-a")
  .write_rep_owner(rep, "landis-run-in-place", "/scratch/rep01")
  rec <- landis_rep_owner(rep)
  expect_identical(rec$host, "host-a")
  expect_identical(rec$container, "landis-run-in-place")
  expect_identical(rec$run_dir, "/scratch/rep01")
  expect_identical(rec$pid, Sys.getpid())
  expect_match(rec$started, "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}[+-][0-9]{4}$")
  expect_identical(rec$file, file.path(rep, ".landis_run_owner.json"))

  ## A run on scratch streams to <rep>.partial, which is read first.
  .write_rep_owner(paste0(rep, ".partial"), "landis-run-scratch", "/scratch/rep01")
  expect_identical(landis_rep_owner(rep)$container, "landis-run-scratch")
  ## Written by rename: no temporary file is left beside it.
  expect_identical(
    list.files(paste0(rep, ".partial"), all.files = TRUE, no.. = TRUE),
    ".landis_run_owner.json"
  )
})

test_that("landis_rep_owner() ignores a record it cannot read", {
  rep <- .owner_rep()
  dir.create(rep)
  writeLines("{ not json", file.path(rep, ".landis_run_owner.json"))
  expect_null(landis_rep_owner(rep))
  writeLines('{"container": "landis-run-x"}', file.path(rep, ".landis_run_owner.json"))
  expect_null(landis_rep_owner(rep))
})

test_that("landis_check_rep_owner() refuses only a replicate running on another host", {
  rep <- .owner_rep()
  expect_no_error(landis_check_rep_owner(rep, host = "host-b"))

  local_mocked_bindings(.host_name = function() "host-a")
  .write_rep_owner(paste0(rep, ".partial"), "landis-run-0123456789abcdef", "/scratch/rep01")

  expect_identical(landis_check_rep_owner(rep)$host, "host-a")
  err <- expect_error(
    landis_check_rep_owner(rep, host = "host-b"),
    class = "landis_rep_owned_elsewhere"
  )
  expect_match(
    conditionMessage(err),
    "recorded on host host-a (container landis-run-0123456789abcdef in /scratch/rep01, started",
    fixed = TRUE
  )
  expect_match(conditionMessage(err), "and this is host-b", fixed = TRUE)
  ## It says how to finish a run that has ended: the hash first, which landis_archive_rep() does
  ## not write.
  expect_match(
    conditionMessage(err),
    "finish it on host-a before the replicate is dispatched again: write log/input_hash.json",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err),
    ".landis_run_owner.json to simulate the replicate",
    fixed = TRUE
  )
  ## The default host is this one.
  local_mocked_bindings(.host_name = function() "host-c")
  expect_error(landis_check_rep_owner(rep), "and this is host-c", fixed = TRUE)
})

test_that(".write_rep_owner() reports replacing another host's record", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(.host_name = function() "host-a")
  .write_rep_owner(dir, "landis-run-a", "/scratch/rep01")
  expect_no_warning(.write_rep_owner(dir, "landis-run-a", "/scratch/rep01"))

  local_mocked_bindings(.host_name = function() "host-b")
  expect_warning(
    .write_rep_owner(dir, "landis-run-a", "/scratch/rep01"),
    "also recorded as running on host host-a"
  )
  expect_identical(landis_rep_owner(dir)$host, "host-b")
})

test_that(".clear_rep_owner() removes only this host's record of the container", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(.host_name = function() "host-a")
  .write_rep_owner(dir, "landis-run-a", "/scratch/rep01")

  .clear_rep_owner(dir, "landis-run-other")
  expect_true(file.exists(file.path(dir, ".landis_run_owner.json")))
  local_mocked_bindings(.host_name = function() "host-b")
  .clear_rep_owner(dir, "landis-run-a")
  expect_true(file.exists(file.path(dir, ".landis_run_owner.json")))

  local_mocked_bindings(.host_name = function() "host-a")
  .clear_rep_owner(dir, "landis-run-a")
  expect_false(file.exists(file.path(dir, ".landis_run_owner.json")))
  ## Nothing to clear is not an error.
  expect_no_error(.clear_rep_owner(dir, "landis-run-a"))
})

test_that("landis_archive_rep() does not publish the owner record", {
  skip_if(.Platform$OS.type == "windows" || !nzchar(Sys.which("rsync")), "rsync not available")
  root <- withr::local_tempdir()
  run <- file.path(root, "scratch", "rep01")
  dir.create(run, recursive = TRUE)
  writeLines("Model run is complete.", file.path(run, "Landis-log.txt"))
  final <- file.path(root, "final", "rep01")
  ## Left in the staging directory by a run whose worker stopped before its container did.
  .write_rep_owner(paste0(final, ".partial"), "landis-run-a", run)
  writeLines("map", file.path(paste0(final, ".partial"), "severity-10.tif"))

  landis_archive_rep(run, final)

  expect_setequal(
    list.files(final, all.files = TRUE, no.. = TRUE),
    c("Landis-log.txt", "severity-10.tif")
  )
  expect_null(landis_rep_owner(final))
})
