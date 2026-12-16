## helpers ------------------------------------------------------------------------------------

## Build a minimal log_BiomassC-style data.table with known values.
## Mimics ForCS output: per-cohort rows, header has spaces after commas.
make_biomass_c_csv <- function(path, times = c(0L, 100L)) {
  ## two cells (r1c1, r1c2), two species (Hw, Sx), one cohort each, two timesteps
  rows <- data.frame(
    Time = rep(times, each = 4L),
    row = rep(c(1L, 1L, 2L, 2L), length(times)),
    column = rep(c(1L, 2L, 1L, 2L), length(times)),
    ecoregion = 1L,
    species = rep(c("Hw", "Sx", "Hw", "Sx"), length(times)),
    Age = 100L,
    Wood = c(100, 50, 80, 120, 200, 60, 160, 100)[seq_along(rep(times, each = 4L))],
    Leaf = 10,
    CrsRoot = 5,
    FineRoot = 2
  )
  ## write with spaces after commas in header to match real ForCS output
  con <- file(path, open = "w")
  writeLines("Time, row, column, ecoregion, species, Age, Wood, Leaf, CrsRoot, FineRoot", con)
  close(con)
  write.table(rows, file = path, sep = ",", row.names = FALSE, col.names = FALSE, append = TRUE)
  invisible(path)
}

## Build a minimal per-cell biomass data.table (output of read_biomass_c_snapshots).
make_biomass_dt <- function(times = c(0L, 100L), scenario = "s1", n_reps = 2L) {
  data.table::rbindlist(lapply(seq_len(n_reps), function(r) {
    data.table::rbindlist(lapply(times, function(t) {
      data.table::data.table(
        scenario = scenario,
        replicate = paste0("rep0", r),
        Time = t,
        row = c(1L, 1L, 2L, 2L),
        column = c(1L, 2L, 1L, 2L),
        ecoregion = 1L,
        species = c("Hw", "Sx", "Hw", "Sx"),
        ## Hw dominates cells (1,1) and (2,2); Sx dominates (1,2) and (2,1) at t=0;
        ## all cells switch to Hw-dominant by t=100
        biomass = if (t == 0L) c(5, 2, 3, 4) else c(8, 1, 7, 2)
      )
    }))
  }))
}

## ---- read_biomass_c_snapshots ---------------------------------------------------------------

testthat::test_that("read_biomass_c_snapshots reads snapshot times from CSV", {
  tmp <- withr::local_tempdir("test_biomass_c_")

  csv_path <- file.path(tmp, "log_BiomassC.csv")
  make_biomass_c_csv(csv_path, times = c(0L, 50L, 100L))

  result <- read_biomass_c_snapshots(
    paths = csv_path,
    times = c(0L, 100L),
    run_name = "test_scenario"
  )

  ## only requested times are returned
  testthat::expect_equal(sort(unique(result$Time)), c(0L, 100L))

  ## correct columns
  testthat::expect_named(
    result,
    c("scenario", "replicate", "Time", "row", "column", "ecoregion", "species", "biomass"),
    ignore.order = TRUE
  )

  ## units: g C/m² → Mg C/ha (× 0.01); Wood+Leaf+CrsRoot+FineRoot summed per cohort
  ## first row at t=0: Wood=100, Leaf=10, CrsRoot=5, FineRoot=2 → (100+10+5+2)*0.01 = 1.17
  r0_hw_r1c1 <- result[
    result$Time == 0 & result$row == 1 & result$column == 1 & result$species == "Hw",
    "biomass"
  ][[1]]
  testthat::expect_equal(r0_hw_r1c1, (100 + 10 + 5 + 2) * 0.01)

  ## scenario and replicate labels are attached
  testthat::expect_true(all(result$scenario == "test_scenario"))
  testthat::expect_true(all(result$replicate == basename(tmp)))
})

testthat::test_that("read_biomass_c_snapshots keeps only the cells in cell_mask", {
  tmp <- withr::local_tempdir("test_biomass_c_mask_")
  csv_path <- file.path(tmp, "log_BiomassC.csv")
  make_biomass_c_csv(csv_path, times = c(0L, 100L))

  all_cells <- read_biomass_c_snapshots(csv_path, times = c(0L, 100L), run_name = "s")
  masked <- read_biomass_c_snapshots(
    csv_path,
    times = c(0L, 100L),
    run_name = "s",
    cell_mask = data.frame(row = c(1L, 2L), column = c(2L, 1L))
  )

  testthat::expect_setequal(paste(masked$row, masked$column), c("1 2", "2 1"))
  key <- c("Time", "row", "column", "species")
  expected <- all_cells[paste(all_cells$row, all_cells$column) %in% c("1 2", "2 1")]
  data.table::setorderv(masked, key)
  data.table::setorderv(expected, key)
  testthat::expect_equal(masked, expected, ignore_attr = TRUE)
})

testthat::test_that("read_biomass_c_snapshots handles multiple replicate paths", {
  tmp <- withr::local_tempdir("test_biomass_c_multi_")

  rep1 <- file.path(tmp, "rep01", "log_BiomassC.csv")
  rep2 <- file.path(tmp, "rep02", "log_BiomassC.csv")
  dir.create(dirname(rep1))
  dir.create(dirname(rep2))
  make_biomass_c_csv(rep1)
  make_biomass_c_csv(rep2)

  result <- read_biomass_c_snapshots(paths = c(rep1, rep2), times = 0L, run_name = "s1")

  testthat::expect_true(all(c("rep01", "rep02") %in% result$replicate))
})

## A log_BiomassC.csv as ForCS writes it: a space after each comma in the header, a trailing
## space on each row, several cohorts per cell and species, and species in the species file's
## order rather than alphabetical. Cells (1, 1) and (1, 2) Hw at Time 10 have cohorts whose
## totals sum differently in long double (base::sum()) and in double.
make_forcs_biomass_c_csv <- function(path) {
  rows <- c(
    "0,1,1,2,Sx,30,500.0,50.0,150.0,10.0",
    "10,1,1,2,Sx,40,612.5,61.0,183.6,12.1",
    "10,1,1,2,Hw,90,1409.4,197.4,738.7,20.2",
    "10,1,1,2,Hw,60,1992.0,436.1,911.4,83.1",
    "10,1,1,2,Hw,20,165.6,176.8,755.5,67.5",
    "10,1,2,2,Hw,120,3688.3,432.0,133.9,52.8",
    "10,1,2,2,Hw,110,3494.4,224.7,176.2,66.9",
    "10,1,2,2,Hw,15,2440.3,130.0,494.9,41.9",
    "10,2,1,3,Sx,50,700.2,70.1,210.3,14.4",
    "20,1,1,2,Sx,50,650.0,65.0,195.0,13.0",
    "20,1,1,2,Hw,100,1500.0,200.0,750.0,21.0",
    "20,1,2,2,Hw,130,3700.0,440.0,140.0,53.0",
    "20,2,1,3,Sx,60,720.0,72.0,216.0,15.0"
  )
  header <- "Time, row, column, ecoregion, species, Age, Wood, Leaf, CrsRoot, FineRoot"
  writeLines(c(header, paste0(rows, " ")), path)
  invisible(path)
}

testthat::test_that("read_biomass_c_snapshots sums each cell's cohorts as base R does", {
  testthat::skip_if_not_installed("arrow")
  tmp <- withr::local_tempdir("test_biomass_c_forcs_")
  rep_dir <- file.path(tmp, "scen", "rep03")
  dir.create(rep_dir, recursive = TRUE)
  csv_path <- make_forcs_biomass_c_csv(file.path(rep_dir, "log_BiomassC.csv"))
  ## doubles, as a mask derived from raster cell numbers usually is; cell (2, 1) is dropped
  mask <- data.frame(row = c(1, 1, 3), column = c(1, 2, 1))

  result <- read_biomass_c_snapshots(csv_path, times = c(10L, 20L), cell_mask = mask)

  ## expected values from base R alone
  raw <- utils::read.csv(csv_path, strip.white = TRUE)
  raw <- raw[raw$Time %in% c(10L, 20L) & paste(raw$row, raw$column) %in% c("1 1", "1 2"), ]
  raw$total <- raw$Wood + raw$Leaf + raw$CrsRoot + raw$FineRoot
  grp <- c("Time", "row", "column", "ecoregion", "species")
  sums <- stats::aggregate(raw["total"], raw[grp], sum)
  sums <- sums[do.call(order, c(unname(as.list(sums[grp])), method = "radix")), ]
  expected <- data.frame(
    scenario = "scen",
    replicate = "rep03",
    sums[grp],
    biomass = sums$total * 0.01,
    row.names = NULL
  )

  testthat::expect_s3_class(result, "data.table")
  testthat::expect_identical(as.data.frame(result), expected)

  ## the fixture tells the two accumulations apart, so the identity above is a real check;
  ## where long double is no wider than double, base::sum() accumulates in double too
  testthat::skip_if_not(.Machine$sizeof.longdouble > 8L, "long double is no wider than double")
  for (col in 1:2) {
    hw <- raw$total[raw$Time == 10L & raw$row == 1L & raw$column == col & raw$species == "Hw"]
    testthat::expect_false(identical(sum(hw) * 0.01, Reduce(`+`, hw) * 0.01))
  }
})

testthat::test_that("the log_BiomassC cohort query masks cells without a join", {
  testthat::skip_if_not_installed("arrow")
  tmp <- withr::local_tempdir("test_biomass_c_query_")
  csv_path <- make_forcs_biomass_c_csv(file.path(tmp, "log_BiomassC.csv"))

  q <- .biomass_c_cohort_query(csv_path, 10L, data.frame(row = 1L, column = 2L))

  ## Arrow's hash join held more memory than this filter on a real log
  plan <- utils::capture.output(arrow::show_exec_plan(q))
  testthat::expect_true(any(grepl("is_in", plan)))
  testthat::expect_false(any(grepl("HashJoin", plan)))

  ## one row per cohort, with only what the sums need
  tbl <- dplyr::compute(q)
  types <- vapply(tbl$schema$fields, function(f) f$type$ToString(), character(1))
  testthat::expect_identical(
    stats::setNames(types, names(tbl)),
    c(
      Time = "int32",
      row = "int32",
      column = "int32",
      ecoregion = "int32",
      species = "string",
      total = "double"
    )
  )
  testthat::expect_identical(tbl$num_rows, 3L)
})

testthat::test_that(".sum_biomass_c_cohorts sums a cell's species across batch boundaries", {
  testthat::skip_if_not_installed("arrow")
  cohorts <- function(Time, row, species, total) {
    arrow::record_batch(
      Time = Time,
      row = row,
      column = 1L,
      ecoregion = 2L,
      species = species,
      total = total
    )
  }
  ## (10, 1, Hw) runs across batches 1 and 2; (10, 2, Hw) across batches 2, 3 and 4
  batches <- list(
    cohorts(c(10L, 10L, 10L), c(1L, 1L, 1L), c("Sx", "Hw", "Hw"), c(0.5, 1409.4, 1992.0)),
    cohorts(
      c(10L, 10L, 10L, 10L),
      c(1L, 1L, 1L, 2L),
      c("Hw", "Ba", "Ba", "Hw"),
      c(165.6, 3.1, 4.7, 3688.3)
    ),
    cohorts(c(10L, 10L), c(2L, 2L), c("Hw", "Hw"), c(3494.4, 2440.3)),
    cohorts(c(10L, 20L), c(2L, 1L), c("Hw", "Sx"), c(0.3, 7))
  )
  reader <- do.call(arrow::RecordBatchReader$create, batches)

  result <- .sum_biomass_c_cohorts(reader, "log_BiomassC.csv")

  all_rows <- do.call(rbind, lapply(batches, as.data.frame))
  grp <- c("Time", "row", "column", "ecoregion", "species")
  expected <- stats::aggregate(all_rows["total"], all_rows[grp], sum)
  expected$biomass <- expected$total * 0.01
  expected$total <- NULL
  data.table::setDT(expected)
  data.table::setorderv(expected, grp)
  data.table::setorderv(result, grp)
  testthat::expect_identical(as.data.frame(result), as.data.frame(expected))

  ## a cell's species again later, in another batch or in the same one, is refused
  repeats <- list(
    across = list(
      cohorts(c(10L, 10L, 10L), c(1L, 1L, 1L), c("Hw", "Ba", "Sx"), c(1, 2, 3)),
      cohorts(c(10L, 10L, 10L), c(2L, 1L, 2L), c("Hw", "Ba", "Sx"), c(4, 5, 6))
    ),
    within = list(cohorts(
      c(10L, 10L, 10L, 10L),
      c(1L, 1L, 1L, 1L),
      c("Hw", "Ba", "Hw", "Ba"),
      1:4 + 0.5
    ))
  )
  for (batches in repeats) {
    testthat::expect_error(
      .sum_biomass_c_cohorts(do.call(arrow::RecordBatchReader$create, batches), "x.csv"),
      "x.csv lists a cell's cohorts of one species more than once at one Time"
    )
  }
})

testthat::test_that("read_biomass_c_snapshots refuses a log that repeats a cell's cohorts", {
  testthat::skip_if_not_installed("arrow")
  tmp <- withr::local_tempdir("test_biomass_c_repeat_")
  csv_path <- file.path(tmp, "log_BiomassC.csv")
  ## ForCS with a succession Timestep of 2 writes every cell's cohorts twice at one Time
  year <- c("10,1,1,2,Hw,90,1409.4,197.4,738.7,20.2 ", "10,1,1,2,Sx,40,612.5,61.0,183.6,12.1 ")
  writeLines(
    c("Time, row, column, ecoregion, species, Age, Wood, Leaf, CrsRoot, FineRoot", year, year),
    csv_path
  )
  testthat::expect_error(
    read_biomass_c_snapshots(csv_path, times = 10L),
    "more than once at one Time"
  )
})

testthat::test_that("read_biomass_c_snapshots gives base R's sums on a log read in several blocks", {
  testthat::skip_if_not_installed("arrow")
  tmp <- withr::local_tempdir("test_biomass_c_blocks_")
  rep_dir <- file.path(tmp, "scen", "rep01")
  dir.create(rep_dir, recursive = TRUE)
  csv_path <- file.path(rep_dir, "log_BiomassC.csv")
  ## about 2.6 MB, so Arrow reads it in more than one block; 13 cohorts per cell's species,
  ## species not in alphabetical order, and values with one decimal as ForCS writes them
  log <- expand.grid(
    Age = seq(130L, 10L, by = -10L),
    species = c("Sx", "Hw", "Ba"),
    column = 1:25,
    row = 1:30,
    Time = c(0L, 10L, 20L),
    stringsAsFactors = FALSE
  )
  i <- seq_len(nrow(log))
  log$ecoregion <- 1L + log$row %% 3L
  log$Wood <- round((i * 37.3) %% 5000, 1)
  log$Leaf <- round((i * 7.1) %% 500, 1)
  log$CrsRoot <- round((i * 13.7) %% 1500, 1)
  log$FineRoot <- round((i * 1.9) %% 100, 1)
  cols <- c("Time", "row", "column", "ecoregion", "species", "Age")
  log <- log[c(cols, "Wood", "Leaf", "CrsRoot", "FineRoot")]
  writeLines(paste(names(log), collapse = ", "), csv_path)
  utils::write.table(
    log,
    csv_path,
    sep = ",",
    row.names = FALSE,
    col.names = FALSE,
    quote = FALSE,
    append = TRUE
  )
  mask <- data.frame(row = rep(1:30, each = 20), column = rep(3:22, 30))

  q <- .biomass_c_cohort_query(csv_path, c(10L, 20L), mask)
  rdr <- arrow::Scanner$create(q)$ToRecordBatchReader()
  n_batches <- 0L
  while (!is.null(b <- rdr$read_next_batch())) {
    n_batches <- n_batches + (b$num_rows > 0L)
  }
  testthat::expect_gt(n_batches, 1L)

  result <- read_biomass_c_snapshots(csv_path, times = c(10L, 20L), cell_mask = mask)

  keep <- log[log$Time %in% c(10L, 20L) & log$column %in% 3:22, ]
  keep$total <- keep$Wood + keep$Leaf + keep$CrsRoot + keep$FineRoot
  grp <- c("Time", "row", "column", "ecoregion", "species")
  sums <- stats::aggregate(keep["total"], keep[grp], sum)
  sums <- sums[do.call(order, c(unname(as.list(sums[grp])), method = "radix")), ]
  expected <- data.frame(
    scenario = "scen",
    replicate = "rep01",
    sums[grp],
    biomass = sums$total * 0.01,
    row.names = NULL
  )
  testthat::expect_identical(as.data.frame(result), expected)
})

testthat::test_that("read_biomass_c_snapshots refuses a cell_mask it cannot key exactly", {
  testthat::skip_if_not_installed("arrow")
  tmp <- withr::local_tempdir("test_biomass_c_badmask_")
  csv_path <- make_forcs_biomass_c_csv(file.path(tmp, "log_BiomassC.csv"))
  for (mask in list(
    data.frame(row = 1.5, column = 1),
    data.frame(row = 2^22, column = 1),
    data.frame(row = 1, column = -1),
    data.frame(row = "1", column = 1)
  )) {
    testthat::expect_error(
      read_biomass_c_snapshots(csv_path, times = 10L, cell_mask = mask),
      "cell_mask needs whole-number row"
    )
  }
})

## ---- read_biomass_output_rasters ------------------------------------------------------------

testthat::test_that("read_biomass_output_rasters reads per-species tifs at snapshot times", {
  tmp <- withr::local_tempdir("test_biomass_rast_")

  out_dir <- file.path(tmp, "rep01", "outputs", "biomass")
  dir.create(out_dir, recursive = TRUE)
  rep_dir <- file.path(tmp, "rep01")

  ## write tiny 2x2 rasters for two species and two times
  r <- terra::rast(nrows = 2L, ncols = 2L, vals = c(100, 50, 80, 120))
  for (spp in c("Hw", "Sx")) {
    for (t in c(0L, 100L)) {
      terra::writeRaster(
        r,
        file.path(out_dir, paste0("biomass-", spp, "-", t, ".tif")),
        overwrite = TRUE
      )
    }
  }

  result <- read_biomass_output_rasters(
    dirs = rep_dir,
    times = c(0L, 100L),
    species = c("Hw", "Sx"),
    run_name = "s1"
  )

  testthat::expect_named(
    result,
    c("scenario", "replicate", "Time", "row", "column", "species", "biomass"),
    ignore.order = TRUE
  )
  testthat::expect_equal(sort(unique(result$Time)), c(0L, 100L))
  testthat::expect_equal(sort(unique(result$species)), c("Hw", "Sx"))

  ## units: raw raster values × 0.01
  testthat::expect_equal(sort(unique(result$biomass)), sort(c(100, 50, 80, 120) * 0.01))
})

testthat::test_that("read_biomass_output_rasters skips missing rasters silently", {
  tmp <- withr::local_tempdir("test_biomass_rast_missing_")
  out_dir <- file.path(tmp, "rep01", "outputs", "biomass")
  dir.create(out_dir, recursive = TRUE)
  rep_dir <- file.path(tmp, "rep01")

  r <- terra::rast(nrows = 2L, ncols = 2L, vals = 1:4)
  terra::writeRaster(r, file.path(out_dir, "biomass-Hw-0.tif"), overwrite = TRUE)
  ## Sx raster intentionally absent

  result <- read_biomass_output_rasters(
    dirs = rep_dir,
    times = 0L,
    species = c("Hw", "Sx"),
    run_name = "s1"
  )

  testthat::expect_equal(unique(result$species), "Hw")
})

## ---- biomass_landscape_summary --------------------------------------------------------------

testthat::test_that("biomass_landscape_summary returns mean and sd per species per time", {
  df <- make_biomass_dt(times = c(0L, 100L), n_reps = 3L)

  result <- biomass_landscape_summary(df)

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_named(
    result,
    c("Time", "species", "mean_biomass", "sd_biomass"),
    ignore.order = TRUE
  )
  testthat::expect_equal(sort(unique(result$Time)), c(0L, 100L))
  testthat::expect_equal(sort(unique(result$species)), c("Hw", "Sx"))
  testthat::expect_true(all(result$sd_biomass >= 0))
})

testthat::test_that("biomass_landscape_summary returns sd = 0 for single replicate", {
  df <- make_biomass_dt(times = 0L, n_reps = 1L)
  result <- biomass_landscape_summary(df)
  testthat::expect_true(all(result$sd_biomass == 0))
})

## ---- leading_species ------------------------------------------------------------------------

testthat::test_that("leading_species returns species with highest biomass per cell", {
  df <- make_biomass_dt(times = c(0L, 100L), n_reps = 1L)

  result <- leading_species(df)

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_named(
    result,
    c("scenario", "replicate", "Time", "row", "column", "label"),
    ignore.order = TRUE
  )

  ## at t=0: cell (1,1) has Hw=5 > Sx=2 → Hw; cell (1,2) has Sx=2 < Hw? check make_biomass_dt
  ## biomass at t=0: c(5, 2, 3, 4) for (Hw_r1c1, Sx_r1c1?, ...)
  ## make_biomass_dt: rows are (1,1,Hw), (1,1,Sx?), (1,2,Hw?), (1,2,Sx?)... wait let me re-check.
  ## Actually the dt has row=c(1,1,2,2), col=c(1,2,1,2), species=c("Hw","Sx","Hw","Sx")
  ## biomass t=0: Hw(1,1)=5, Sx(1,2)=2, Hw(2,1)=3, Sx(2,2)=4
  ## So leading: (1,1)→Hw, (1,2)→Sx, (2,1)→Hw, (2,2)→Sx at t=0
  r0 <- result[result$Time == 0L, ]
  testthat::expect_equal(r0[r0$row == 1L & r0$column == 1L, "label"][[1]], "Hw")
  testthat::expect_equal(r0[r0$row == 1L & r0$column == 2L, "label"][[1]], "Sx")
})

testthat::test_that("leading_species breaks ties alphabetically", {
  df <- data.table::data.table(
    scenario = "s",
    replicate = "rep01",
    Time = 0L,
    row = 1L,
    column = 1L,
    ecoregion = 1L,
    species = c("Hw", "Sx"),
    biomass = c(5, 5) ## exact tie
  )
  result <- leading_species(df)
  ## alphabetically first: "Hw" < "Sx"
  testthat::expect_equal(result$label, "Hw")
})

testthat::test_that("leading_species labels zero-biomass cells as Non-vegetated", {
  ## All-zero cells must not get an arbitrary species via alphabetical tiebreaker;
  ## they should be labelled "Non-vegetated" (matching community_label() semantics).
  df <- data.table::data.table(
    scenario = "s",
    replicate = "rep01",
    Time = 0L,
    row = 1L,
    column = 1L,
    ecoregion = 1L,
    species = c("Hw", "Sx"),
    biomass = c(0, 0)
  )
  result <- leading_species(df)
  testthat::expect_equal(result$label, "Non-vegetated")
})

## ---- community_label ------------------------------------------------------------------------

testthat::test_that("community_label returns top-2 species joined with '-'", {
  df <- data.table::data.table(
    scenario = "s",
    replicate = "rep01",
    Time = 0L,
    row = 1L,
    column = 1L,
    ecoregion = 1L,
    species = c("Hw", "Sx", "Bl"),
    biomass = c(5, 3, 1)
  )
  result <- community_label(df, n_spp = 2L)
  testthat::expect_equal(result$label, "Hw-Sx")
})

testthat::test_that("community_label drops species below min_pct", {
  df <- data.table::data.table(
    scenario = "s",
    replicate = "rep01",
    Time = 0L,
    row = 1L,
    column = 1L,
    ecoregion = 1L,
    species = c("Hw", "Sx"),
    ## Sx is only 5% of total — below default 10% threshold
    biomass = c(19, 1)
  )
  result <- community_label(df, n_spp = 2L, min_pct = 0.1)
  testthat::expect_equal(result$label, "Hw")
})

testthat::test_that("community_label labels zero-biomass cells as Non-vegetated", {
  df <- data.table::data.table(
    scenario = "s",
    replicate = "rep01",
    Time = 0L,
    row = 1L,
    column = 1L,
    ecoregion = 1L,
    species = c("Hw", "Sx"),
    biomass = c(0, 0)
  )
  result <- community_label(df)
  testthat::expect_equal(result$label, "Non-vegetated")
})

testthat::test_that("community_label respects n_spp = 1", {
  df <- data.table::data.table(
    scenario = "s",
    replicate = "rep01",
    Time = 0L,
    row = 1L,
    column = 1L,
    ecoregion = 1L,
    species = c("Hw", "Sx"),
    biomass = c(7, 3)
  )
  result <- community_label(df, n_spp = 1L)
  testthat::expect_equal(result$label, "Hw")
})

## ---- transition_data ------------------------------------------------------------------------

testthat::test_that("transition_data returns lodes-form tibble with correct columns", {
  df <- make_biomass_dt(times = c(0L, 100L), n_reps = 2L)
  labels <- leading_species(df)

  result <- transition_data(labels, times = c(0L, 100L))

  testthat::expect_s3_class(result, "tbl_df")
  testthat::expect_named(result, c("alluvium", "x", "stratum", "y"), ignore.order = TRUE)
  testthat::expect_true(all(result$x %in% c(0L, 100L)))
  testthat::expect_true(all(result$y > 0))
})

testthat::test_that("transition_data total y equals n_cells across any x value", {
  df <- make_biomass_dt(times = c(0L, 100L), n_reps = 2L)
  labels <- leading_species(df)
  result <- transition_data(labels, times = c(0L, 100L))

  n_cells <- 4L ## make_biomass_dt creates 4 cells
  totals <- tapply(result$y, result$x, sum)
  testthat::expect_equal(as.vector(totals), rep(n_cells, 2L))
})

testthat::test_that("transition_data rejects times not in label_df", {
  df <- make_biomass_dt(times = c(0L, 100L), n_reps = 1L)
  labels <- leading_species(df)
  testthat::expect_error(transition_data(labels, times = c(0L, 200L)))
})

## ---- plot_species_biomass -------------------------------------------------------------------

testthat::test_that("plot_species_biomass returns a ggplot", {
  df <- make_biomass_dt(times = c(0L, 100L), n_reps = 2L)
  summary <- biomass_landscape_summary(df)
  p <- plot_species_biomass(summary)
  testthat::expect_s3_class(p, "ggplot")
})

testthat::test_that("plot_species_biomass accepts custom colours", {
  df <- make_biomass_dt(times = 0L, n_reps = 1L)
  summary <- biomass_landscape_summary(df)
  p <- plot_species_biomass(summary, colours = c(Hw = "#ff0000", Sx = "#0000ff"))
  testthat::expect_s3_class(p, "ggplot")
})

## ---- plot_transitions -----------------------------------------------------------------------

testthat::test_that("plot_transitions returns a ggplot", {
  df <- make_biomass_dt(times = c(0L, 100L), n_reps = 2L)
  labels <- leading_species(df)
  lodes <- transition_data(labels, times = c(0L, 100L))
  p <- plot_transitions(lodes)
  testthat::expect_s3_class(p, "ggplot")
})

testthat::test_that("plot_transitions accepts custom colours and title", {
  df <- make_biomass_dt(times = c(0L, 100L), n_reps = 1L)
  labels <- leading_species(df)
  lodes <- transition_data(labels, times = c(0L, 100L))
  p <- plot_transitions(
    lodes,
    colours = c(Hw = "#2c7bb6", Sx = "#d7191c"),
    title = "Test transitions"
  )
  testthat::expect_s3_class(p, "ggplot")
})

testthat::test_that("community_label transitions also produce a valid ggplot", {
  df <- make_biomass_dt(times = c(0L, 100L), n_reps = 2L)
  comm <- community_label(df, n_spp = 2L)
  lodes <- transition_data(comm, times = c(0L, 100L))
  p <- plot_transitions(lodes)
  testthat::expect_s3_class(p, "ggplot")
})

testthat::test_that("write_biomass_c_snapshots_parquet round-trips via read_*_for_scenario", {
  scen <- withr::local_tempdir()
  rep_dir <- file.path(scen, "rep01")
  dir.create(rep_dir)
  src <- file.path(rep_dir, "log_BiomassC.csv")
  make_biomass_c_csv(src, times = c(0L, 100L))

  dst <- write_biomass_c_snapshots_parquet(src, times = c(0L, 100L))
  testthat::expect_match(dst, "_aggregates/biomass_snapshots/replicate=rep01/part-0\\.parquet$")
  ## atomic publish leaves exactly the one final parquet (no temp)
  testthat::expect_length(list.files(scen, pattern = "\\.parquet$", recursive = TRUE), 1L)

  back <- read_biomass_c_snapshots_for_scenario(scen)
  testthat::expect_setequal(
    names(back),
    c("scenario", "replicate", "Time", "row", "column", "ecoregion", "species", "biomass")
  )
  testthat::expect_equal(unique(back$replicate), "rep01")
})

testthat::test_that("write_biomass_c_snapshots_parquet errors on empty input", {
  scen <- withr::local_tempdir()
  withr::local_dir(scen) ## relative src_path -> stable snapshot (no tempdir in the message)
  dir.create("rep01")
  make_biomass_c_csv("rep01/log_BiomassC.csv", times = c(0L, 100L))
  testthat::expect_snapshot(
    write_biomass_c_snapshots_parquet("rep01/log_BiomassC.csv", times = 9999L),
    error = TRUE
  )
})
