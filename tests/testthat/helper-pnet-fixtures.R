## Path to a file copied from the upstream PnET-Succession v8 example (see
## fixtures/pnet-v8-example/README.md).
pnet_fixture <- function(file) {
  testthat::test_path("fixtures", "pnet-v8-example", file)
}

## A PnET-Succession run directory holding a subset of real output (see the script there).
pnet_output_run <- function() {
  testthat::test_path("fixtures", "pnet-output", "run")
}

## Copy the fixture run to a temporary directory the caller can change.
pnet_output_copy <- function(env = parent.frame()) {
  tmp <- withr::local_tempdir("pnet_output_", .local_envir = env)
  file.copy(list.files(pnet_output_run(), full.names = TRUE), tmp, recursive = TRUE)
  tmp
}
