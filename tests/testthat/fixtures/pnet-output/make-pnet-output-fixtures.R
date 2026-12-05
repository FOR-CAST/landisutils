## Record how the fixtures in this directory were made.
##
## 1. Build and run the writer-built PnET scenario in the UCL v2 image (see
##    inst/integration-tests/README.md):
##      Rscript inst/integration-tests/build_scenarios.R <scen_root>
##      bash inst/integration-tests/run_in_docker.sh <scen_root>/pnet_test_cells__uclv2
## 2. Copy a subset of that run's output here:
##      Rscript tests/testthat/fixtures/pnet-output/make-pnet-output-fixtures.R \
##        <scen_root>/pnet_test_cells__uclv2 tests/testthat/fixtures/pnet-output/run
##
## Kept: two output sites (cell1, red maple on SILO; cell6, white pine on SAND) with their
## Site.csv, Establishment.csv and every Cohort_<species>_<year>.csv; the Output-PnET input file;
## output/TotalCohorts.csv, EstablishmentTable.csv and MortalityTable.csv; the WoodBiomass
## summary tables; the last WoodBiomass map for all species; and one monthly NetPsn map. Both images
## write site tables to Output/<site>/, not to the Output/PNEToutputsites/<site>/ that the
## PnET-Succession source builds, so that is the layout kept here.
##
## This 5-year run writes no spin-up cohort table (Cohort_<species>.csv, with no birth year):
## its initial cohorts are age 1. The tests build one from a copy of a cohort fixture.

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, dir.exists(args[1L]))
run_dir <- args[1L]
out_dir <- args[2L]

keep <- c(
  list.files(file.path(run_dir, "Output", c("cell1", "cell6")), full.names = TRUE),
  file.path(run_dir, "output-biomass-pnet.txt"),
  file.path(
    run_dir,
    "output",
    c("TotalCohorts.csv", "EstablishmentTable.csv", "MortalityTable.csv")
  ),
  list.files(
    file.path(run_dir, "output", "WoodBiomass"),
    pattern = "AllYears.*\\.csv$",
    full.names = TRUE
  ),
  file.path(run_dir, "output", "WoodBiomass", "WoodBiomass-AllSpecies-5.img"),
  file.path(run_dir, "output", "MonthlyNetPsn", "netpsn-5jul.img")
)
stopifnot(all(file.exists(keep)))

rel <- substring(keep, nchar(run_dir) + 2L)
dest <- file.path(out_dir, rel)
for (d in unique(dirname(dest))) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
stopifnot(all(file.copy(keep, dest, overwrite = TRUE)))

size_kb <- sum(file.size(dest)) / 1024
cat(sprintf("%d files, %.0f KB\n", length(dest), size_kb))
stopifnot(size_kb < 500)
