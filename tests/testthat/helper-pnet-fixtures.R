## Path to a file copied from the upstream PnET-Succession v8 example (see
## fixtures/pnet-v8-example/README.md).
pnet_fixture <- function(file) {
  testthat::test_path("fixtures", "pnet-v8-example", file)
}
