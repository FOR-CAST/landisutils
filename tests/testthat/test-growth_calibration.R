params <- function() {
  tibble::tibble(
    species = c("Aa", "Bb"),
    growth_shp = c(0.9, 0.6),
    mort_shp = c(10, 19),
    anpp_max = c(2000, 1000),
    biomass_max = c(30000, 48000)
  )
}

test_that("a design with no grid is one cell per species at its current values", {
  d <- growth_calibration_design(params())

  expect_equal(nrow(d), 2L)
  expect_equal(d$landis_species, c("Aa", "Bb"))
  expect_equal(d$biomass_max, c(30000, 48000))
  expect_equal(d$cohort_age, c(1L, 1L))
})

test_that("shape candidates become pseudo-species and level candidates become ecoregions", {
  grid <- tibble::tibble(
    species = rep(c("Aa", "Bb"), each = 2L),
    growth_shp = c(0.8, 0.9, 0.5, 0.6),
    mort_shp = c(10, 12, 19, 21),
    anpp_max = c(2000, 2400, 1000, 1200),
    biomass_max = c(30000, 30000, 48000, 48000)
  )
  d <- growth_calibration_design(params(), grid = grid)

  ## 2 species x 2 growth x 2 mortality = 8 pseudo-species, 2 ecoregions
  expect_equal(dplyr::n_distinct(d$landis_species), 8L)
  expect_equal(dplyr::n_distinct(d$ecoregion), 2L)
  expect_equal(nrow(d), 16L)
  expect_equal(dplyr::n_distinct(d$map_code), 16L)
  ## a pseudo-species maps back to exactly one real species
  expect_equal(d |> dplyr::distinct(landis_species, species) |> nrow(), 8L)
})

test_that("an oversized design errors rather than building an enormous landscape", {
  grid <- tibble::tibble(
    species = "Aa",
    growth_shp = seq(0.1, 0.99, length.out = 80),
    mort_shp = seq(5, 25, length.out = 80)
  )
  expect_snapshot(growth_calibration_design(params(), grid = grid, max_cells = 100L), error = TRUE)
})

test_that("growth_pseudo_species_name collapses a single combination to the plain code", {
  expect_equal(growth_pseudo_species_name(c("Aa", "Aa"), c(1L, 1L)), c("Aa", "Aa"))
  expect_equal(growth_pseudo_species_name(c("Aa", "Aa"), c(1L, 2L)), c("Aa_c01", "Aa_c02"))
})

test_that("the ratio grid pins biomass_max and converts anpp_prop to absolute ANPP", {
  grid <- tibble::tibble(
    species = c("Aa", "Aa", "Bb"),
    growth_shp = c(0.8, 0.9, 0.5),
    mort_shp = c(10, 12, 19),
    anpp_prop = c(5, 10, 2)
  )
  out <- growth_factorial_ratio_grid(grid, params())

  ## biomass_max only ever takes each species' current value
  bmax <- out |> dplyr::filter(!is.na(biomass_max)) |> dplyr::distinct(species, biomass_max)
  expect_equal(bmax$biomass_max[bmax$species == "Aa"], 30000)
  expect_equal(bmax$biomass_max[bmax$species == "Bb"], 48000)

  ## 10% of 30000 is 3000
  anpp <- out |> dplyr::filter(species == "Aa", !is.na(anpp_max)) |> dplyr::pull(anpp_max)
  expect_setequal(anpp, c(1500, 3000))

  ## ForCS parses both as integers
  expect_true(all(out$anpp_max[!is.na(out$anpp_max)] %% 1 == 0))
})

test_that("a species absent from the ratio grid keeps the ratio it already uses", {
  grid <- tibble::tibble(species = "Aa", growth_shp = 0.8, mort_shp = 10, anpp_prop = 5)
  out <- growth_factorial_ratio_grid(grid, params())

  ## Bb currently runs 1000 / 48000
  expect_equal(out$anpp_max[out$species == "Bb" & !is.na(out$anpp_max)], 1000)
})

test_that("partitioning cuts on cell boundaries and renumbers within each batch", {
  d <- tibble::tibble(
    map_code = rep(1:6, each = 2L),
    ecoregion = rep(1L, 12L),
    species = rep(c("Aa", "Bb"), 6L),
    cohort_age = rep(c(1L, 50L), 6L)
  )
  out <- growth_calibration_partition(d, max_cells_per_batch = 2L)

  expect_equal(dplyr::n_distinct(out$batch), 3L)
  ## every cohort survives the partition
  expect_equal(nrow(out), nrow(d))
  ## a cell's cohorts always stay together: each (batch, map_code) keeps both
  expect_equal(
    out |>
      dplyr::summarise(n = dplyr::n(), .by = c("batch", "map_code")) |>
      dplyr::pull(n) |>
      unique(),
    2L
  )
  ## map_code is renumbered WITHIN each batch, so it restarts at 1 every time
  expect_equal(
    out |> dplyr::summarise(m = min(map_code), .by = "batch") |> dplyr::pull(m),
    c(1L, 1L, 1L)
  )
  expect_equal(dplyr::n_distinct(out$map_code), 2L)
})

test_that("the work root honours the environment variable ahead of any default", {
  withr::with_envvar(c(LANDIS_GROWTH_SCRATCH = "/tmp/somewhere-explicit"), {
    expect_equal(growth_calibration_work_root(), "/tmp/somewhere-explicit")
  })
})

## Landscape cohort structures in the read_landscape_cohort_structures() schema. S3 carries Cc,
## which params() does not calibrate, and is the largest structure.
structures <- function() {
  tibble::tibble(
    structure_id = c("S1", "S1", "S2", "S3", "S3", "S4"),
    n_cohorts = c(2L, 2L, 1L, 2L, 2L, 1L),
    species = c("Aa", "Bb", "Aa", "Aa", "Cc", "Bb"),
    cohort_age = c(10L, 50L, 20L, 30L, 40L, 5L),
    n_cells = c(100L, 100L, 50L, 500L, 500L, 10L)
  )
}

## Two shapes and two levels per species: 2 pseudo-species per species, 2 ecoregions.
structure_grid <- function() {
  tibble::tibble(
    species = c("Aa", "Aa", "Bb", "Bb"),
    growth_shp = c(0.8, 0.9, 0.5, 0.6),
    mort_shp = c(10, 10, 19, 19),
    anpp_max = c(2000, 2400, 1000, 1200),
    biomass_max = c(30000, 30000, 48000, 48000)
  )
}

test_that("a structure with an uncalibrated species is dropped whole", {
  d <- growth_structure_design(structures(), params(), grid = structure_grid())

  expect_setequal(unique(d$structure_id), c("S1", "S2", "S4"))
  expect_false("Cc" %in% d$species)
  ## S3's Aa cohort goes with it, not just the Cc one
  expect_false(30L %in% d$cohort_age)
})

test_that("a structure design has one cell per structure, swept species, pseudo-species and ecoregion", {
  d <- growth_structure_design(structures(), params(), grid = structure_grid())

  ## branches (S1, Aa), (S1, Bb), (S2, Aa), (S4, Bb), each 2 pseudo-species x 2 ecoregions
  cells <- dplyr::distinct(d, map_code, structure_id, swept_species, ecoregion)
  expect_equal(nrow(cells), 16L)
  expect_equal(sort(unique(d$map_code)), 1:16)
  expect_equal(nrow(dplyr::distinct(cells, structure_id, swept_species, ecoregion)), 8L)
  ## every cohort of the structure sits in each of its cells: S1 cells hold two, S2 and S4 one
  per_cell <- dplyr::count(d, map_code, structure_id)
  expect_true(all(per_cell$n[per_cell$structure_id == "S1"] == 2L))
  expect_true(all(per_cell$n[per_cell$structure_id != "S1"] == 1L))
  expect_equal(nrow(d), 24L)
  ## one swept cohort per cell, since no structure here repeats a species
  expect_true(all(dplyr::summarise(d, n = sum(is_swept), .by = "map_code")$n == 1L))
  expect_false(is.unsorted(d$map_code))
})

test_that("swept cohorts take the sweep and their partners the calibrated values", {
  d <- growth_structure_design(structures(), params(), grid = structure_grid())

  swept <- dplyr::filter(d, structure_id == "S1", swept_species == "Aa", is_swept)
  expect_setequal(swept$landis_species, c("Aa_c01", "Aa_c02"))
  expect_equal(swept$growth_shp[swept$landis_species == "Aa_c01"], c(0.8, 0.8))
  expect_equal(swept$growth_shp[swept$landis_species == "Aa_c02"], c(0.9, 0.9))
  ## ecoregions index the swept levels in ascending order
  expect_equal(sort(unique(swept$anpp_max[swept$ecoregion == 1L])), 2000)
  expect_equal(sort(unique(swept$anpp_max[swept$ecoregion == 2L])), 2400)

  ## the Bb partner in those cells carries params() values in every ecoregion
  fixed <- dplyr::filter(d, structure_id == "S1", swept_species == "Aa", !is_swept)
  expect_equal(unique(fixed$landis_species), "Bb_fix")
  expect_equal(unique(fixed$species), "Bb")
  expect_equal(unique(fixed$growth_shp), 0.6)
  expect_equal(unique(fixed$mort_shp), 19)
  expect_equal(unique(fixed$anpp_max), 1000)
  expect_equal(unique(fixed$biomass_max), 48000)
  expect_setequal(fixed$ecoregion, c(1L, 2L))
  expect_equal(unique(fixed$cohort_age), 50L)

  ## and the roles swap in the branch that sweeps Bb
  other <- dplyr::filter(d, structure_id == "S1", swept_species == "Bb")
  expect_equal(unique(other$landis_species[other$species == "Aa"]), "Aa_fix")
  expect_equal(unique(other$growth_shp[other$species == "Aa"]), 0.9)
  expect_setequal(other$landis_species[other$is_swept], c("Bb_c01", "Bb_c02"))
})

test_that("max_structures keeps the structures covering the most cells", {
  d <- growth_structure_design(structures(), params(), grid = structure_grid(), max_structures = 1L)

  ## S3 is larger but was already dropped, so S1 is the largest usable structure
  expect_equal(unique(d$structure_id), "S1")
  expect_equal(unique(d$n_cells), 100L)
  expect_equal(dplyr::n_distinct(d$map_code), 8L)

  d2 <- growth_structure_design(
    structures(),
    params(),
    grid = structure_grid(),
    max_structures = 2L
  )
  expect_setequal(unique(d2$structure_id), c("S1", "S2"))
})

test_that("a structure design larger than max_cells is refused", {
  ## the per-species sweep (4 pseudo-species x 2 ecoregions = 8 cells) passes; the 16-cell
  ## structure design does not
  expect_error(
    growth_structure_design(structures(), params(), grid = structure_grid(), max_cells = 10L),
    "16 cells exceeds max_cells = 10"
  )
})

test_that("without the environment variable the work root is stable and project-scoped", {
  withr::local_envvar(LANDIS_GROWTH_SCRATCH = NA)
  proj <- file.path(withr::local_tempdir(), "someproject")
  dir.create(proj)
  withr::local_dir(proj)

  ## a writable cluster scratch directory: the run root is under it, scoped by project
  local_mocked_bindings(.growth_cluster_scratch = function() "/scratch/someone")
  got <- growth_calibration_work_root()
  expect_equal(got, file.path("/scratch/someone", "someproject", "landis-growth-calibration"))
  expect_equal(growth_calibration_work_root(), got)

  ## none: the user's cache, never tempdir(), because the value is baked into a target command
  local_mocked_bindings(.growth_cluster_scratch = function() NULL)
  got <- growth_calibration_work_root()
  expect_equal(got, file.path(path.expand("~/.cache"), "landis-growth-calibration"))
  expect_false(startsWith(got, tempdir()))
})

test_that("the cluster scratch directory is offered only where the user's one exists", {
  root <- withr::local_tempdir("test_scratch_root_")
  expect_null(.growth_cluster_scratch(root))

  mine <- file.path(root, Sys.info()[["user"]])
  dir.create(mine)
  expect_equal(.growth_cluster_scratch(root), mine)
})

test_that("without a grid the ratio grid is every species at the ratio it already uses", {
  out <- growth_factorial_ratio_grid(NULL, params())

  expect_named(out, c("species", "anpp_max", "biomass_max"))
  expect_equal(out$anpp_max, c(2000, 1000))
  expect_equal(out$biomass_max, c(30000, 48000))
})

test_that("the ratio grid takes a plain data.frame of parameters when nothing sweeps anpp_prop", {
  p <- as.data.frame(params())

  out <- growth_factorial_ratio_grid(NULL, p)
  expect_equal(out$species, c("Aa", "Bb"))
  expect_equal(out$anpp_max, c(2000, 1000))

  ## a grid that sweeps only shapes takes the same branch
  out <- growth_factorial_ratio_grid(tibble::tibble(species = "Aa", growth_shp = 0.8), p)
  expect_equal(out$growth_shp[!is.na(out$growth_shp)], 0.8)
  expect_equal(out$anpp_max[!is.na(out$anpp_max)], c(2000, 1000))
})

test_that("a species-level table is repeated for each of its pseudo-species", {
  grid <- tibble::tibble(species = "Aa", growth_shp = c(0.8, 0.9))
  design <- growth_calibration_design(params(), grid = grid)
  df <- tibble::tibble(species = c("Aa", "Bb"), longevity = c(300L, 500L))

  out <- growth_expand_over_pseudo_species(df, design)

  expect_named(out, c("species", "longevity"))
  expect_equal(out$species, c("Aa_c01", "Aa_c02", "Bb"))
  expect_equal(out$longevity, c(300L, 300L, 500L))
})
