## A reference set with a smooth model curve and a deliberately noisy plot cloud,
## so binning has something to do.
reference <- function() {
  ages <- 1:300
  dplyr::bind_rows(
    tibble::tibble(
      source = "SORTIE",
      age = ages,
      aboveground_c_mg_ha = 200 * (1 - exp(-0.02 * ages))
    ),
    tibble::tibble(
      source = "Ground plots",
      age = c(25, 30, 35, 45, 50, 55, 105, 110, 115, 205, 210, 215),
      aboveground_c_mg_ha = c(60, 20, 90, 100, 40, 130, 150, 90, 180, 190, 140, 200)
    )
  )
}

sim_curve <- function(k = 0.02, plateau = 150, biomass_max = 30000) {
  ages <- 1:300
  tibble::tibble(
    age = ages,
    aboveground_c_mg_ha = plateau * (1 - exp(-k * ages)),
    anpp_max = 2000,
    biomass_max = biomass_max
  )
}

test_that("binning gives one point per age band regardless of plot count", {
  obs <- tibble::tibble(age = c(1, 2, 3, 4, 5, 25), aboveground_c_mg_ha = c(10, 20, 30, 40, 50, 99))
  out <- growth_bin_observations(obs, bin = 20, probs = 0.5)

  expect_equal(nrow(out), 2L)
  expect_equal(out$n, c(5L, 1L))
  expect_equal(out$value, c(30, 99))
})

test_that("repeat visits to one location count once per bin", {
  ## Site A visited four times, sites B and C once each, all inside one bin.
  ## Visit-weighted the median is 10 (A dominates); location-weighted it is 30.
  obs <- tibble::tibble(
    site = c("A", "A", "A", "A", "B", "C"),
    age = c(1, 2, 3, 4, 5, 6),
    aboveground_c_mg_ha = c(10, 10, 10, 10, 30, 50)
  )

  expect_equal(growth_bin_observations(obs, bin = 20)$value, 10)
  expect_equal(growth_bin_observations(obs, bin = 20, site = "site")$value, 30)
})

test_that("site weighting reports locations rather than visits", {
  obs <- tibble::tibble(
    site = c("A", "A", "A", "B"),
    age = c(1, 2, 3, 4),
    aboveground_c_mg_ha = c(10, 20, 30, 40)
  )

  expect_equal(growth_bin_observations(obs, bin = 20)$n, 4L)
  expect_equal(growth_bin_observations(obs, bin = 20, site = "site")$n, 2L)
})

test_that("a location visited across two bins contributes to each", {
  obs <- tibble::tibble(site = c("A", "A"), age = c(5, 25), aboveground_c_mg_ha = c(10, 80))
  out <- growth_bin_observations(obs, bin = 20, site = "site")

  expect_equal(nrow(out), 2L)
  expect_equal(out$n, c(1L, 1L))
  expect_equal(out$value, c(10, 80))
})

test_that("smoothing a plot cloud returns a monotone-in-support band, clamped at zero", {
  skip_if_not_installed("mgcv")
  set.seed(1)
  obs <- tibble::tibble(
    age = rep(seq(10, 200, by = 10), each = 4),
    aboveground_c_mg_ha = 200 *
      (1 - exp(-0.02 * rep(seq(10, 200, by = 10), each = 4))) +
      stats::rnorm(80, sd = 8)
  )
  out <- growth_smooth_observations(obs, n_grid = 50)

  expect_named(out, c("age", "value", "lo", "hi"))
  expect_equal(nrow(out), 50L)
  ## Never extrapolated beyond the observations.
  expect_equal(range(out$age), c(10, 200))
  expect_true(all(out$lo >= 0))
  expect_true(all(out$hi >= out$value & out$value >= out$lo))
})

test_that("the band contains its own curve even where the spline runs negative", {
  skip_if_not_installed("mgcv")
  ## A cloud that starts well above zero and rises steeply: an unconstrained
  ## spline undershoots below zero at the young end, which is where clamping
  ## only `lo` used to leave `lo > value`.
  set.seed(2)
  age <- rep(c(20, 30, 40, 60, 90, 130, 190, 260), each = 5)
  obs <- tibble::tibble(
    age = age,
    aboveground_c_mg_ha = pmax(0.5, 1.4 * age - 25 + stats::rnorm(length(age), sd = 20))
  )
  out <- growth_smooth_observations(obs, n_grid = 60)

  expect_true(all(out$value >= 0))
  expect_true(all(out$lo >= 0))
  expect_true(all(out$hi >= out$value & out$value >= out$lo))
})

test_that("smoothing declines to fit when there is nothing to smooth", {
  skip_if_not_installed("mgcv")
  obs <- tibble::tibble(age = c(10, 20, 30), aboveground_c_mg_ha = c(5, 40, 90))

  expect_equal(nrow(growth_smooth_observations(obs)), 0L)
  expect_equal(nrow(growth_smooth_observations(obs[0, ])), 0L)
})

test_that("smoothing collapses repeat visits like the binner does", {
  skip_if_not_installed("mgcv")
  ## Site A is visited ten times in one bin and would otherwise drag the fit.
  obs <- tibble::tibble(
    site = c(rep("A", 10), LETTERS[2:20]),
    age = c(rep(15, 10), seq(25, 205, by = 10)),
    aboveground_c_mg_ha = c(rep(5, 10), seq(30, 210, by = 10))
  )
  visits <- growth_smooth_observations(obs, n_grid = 20)
  sites <- growth_smooth_observations(obs, n_grid = 20, site = "site")

  expect_false(isTRUE(all.equal(visits$value, sites$value)))
})

test_that("smoothing errors on a missing site column rather than silently skipping", {
  skip_if_not_installed("mgcv")
  obs <- tibble::tibble(age = seq(10, 200, by = 10), aboveground_c_mg_ha = seq(10, 200, by = 10))

  expect_snapshot(error = TRUE, growth_smooth_observations(obs, site = "nope"))
})

test_that("smoothing draws nothing when the spline fit fails", {
  skip_if_not_installed("mgcv")
  local_mocked_bindings(gam = function(...) stop("did not converge"), .package = "mgcv")
  obs <- tibble::tibble(age = seq(10, 200, by = 10), aboveground_c_mg_ha = seq(10, 200, by = 10))

  out <- growth_smooth_observations(obs)
  expect_named(out, c("age", "value", "lo", "hi"))
  expect_equal(nrow(out), 0L)
})

test_that("bin-size legend breaks always show a single-plot bin and the maximum", {
  expect_equal(landisutils:::.growth_bin_size_breaks(c(1L, 4L, 30L))[[1L]], 1L)
  expect_equal(max(landisutils:::.growth_bin_size_breaks(c(1L, 4L, 30L))), 30L)
  expect_equal(landisutils:::.growth_bin_size_breaks(integer(0)), 1L)
  ## a weighted, fractional maximum can round to five keys; the middle three thin to two
  expect_equal(landisutils:::.growth_bin_size_breaks(c(1, 6.546)), c(1L, 2L, 6L, 7L))
})

test_that("a missing site column is an error, not a silent skip", {
  obs <- tibble::tibble(age = 1:3, aboveground_c_mg_ha = c(10, 20, 30))

  expect_snapshot(error = TRUE, growth_bin_observations(obs, site = "site"))
})

test_that("growth_reference_curves counts distinct locations when told about them", {
  ref <- dplyr::mutate(
    reference(),
    site = ifelse(.data$source == "Ground plots", rep_len(c("A", "A", "B"), dplyr::n()), NA)
  )

  plain <- growth_reference_curves(ref, window = c(20, 180))
  keyed <- growth_reference_curves(ref, window = c(20, 180), site = "site")

  expect_equal(plain$n_plots, 12L)
  expect_equal(keyed$n_plots, 2L)
})

test_that("the quantile selects where in the cloud the binned series sits", {
  obs <- tibble::tibble(age = rep(5, 5L), aboveground_c_mg_ha = c(10, 20, 30, 40, 50))

  expect_equal(growth_bin_observations(obs, probs = 0.5)$value, 30)
  expect_equal(growth_bin_observations(obs, probs = 0.9)$value, 46)
})

test_that("the derived window opens at the floor and closes before senescence", {
  w <- growth_auto_window(reference(), longevity = 400, age_floor = 20, senescence_frac = 0.45)

  expect_equal(w[[1L]], 20)
  ## 0.45 * 400 = 180, but the 95th percentile of plot ages is lower
  expect_lte(w[[2L]], 180)
  expect_true(all(w == round(w)))
})

test_that("longevity binds the window when observations run past it", {
  w <- growth_auto_window(reference(), longevity = 100, senescence_frac = 0.45)
  expect_equal(w[[2L]], 45)
})

test_that("a degenerate window is widened rather than silently scoring nothing", {
  w <- growth_auto_window(reference(), longevity = 10, age_floor = 20)
  expect_gt(w[[2L]], w[[1L]])
})

test_that("scoring.csv bounds override the derived window, blanks do not", {
  refs <- list(Aa = reference(), Bb = reference())
  core <- tibble::tibble(species = c("Aa", "Bb"), longevity = c(400, 400))
  scoring <- tibble::tibble(
    species = c("Aa", "Bb"),
    age_min = c(50, NA_real_),
    age_max = c(120, NA_real_)
  )
  w <- growth_fitting_windows(refs, core, scoring)

  expect_equal(w$mature_from[w$species == "Aa"], 50)
  expect_equal(w$mature_to[w$species == "Aa"], 120)
  expect_equal(w$window_source, c("growth_scoring.csv", "derived"))
  expect_equal(w$mature_from[w$species == "Bb"], 20)
})

test_that("the inflation factor recovers the biomass_max that lands a given plateau", {
  ## a curve reaching 135 when it ran at biomass_max 30000 has achieved 0.9
  inf <- growth_inflation_factor(achieved = 135, biomass_max = 30000, level = 200)

  expect_equal(inf$achieved_frac, 0.9)
  expect_equal(inf$inflation, 1 / 0.9)
  ## to plateau at 200 instead: 200 * 200 / 0.9
  expect_equal(inf$biomass_max_est, 200 * 200 / 0.9)
})

test_that("biomass_max_scale = 1 supports an extension whose output shares its parameter units", {
  inf <- growth_inflation_factor(270, biomass_max = 300, level = 300, biomass_max_scale = 1)

  expect_equal(inf$achieved_frac, 0.9)
  expect_equal(inf$biomass_max_est, 300 / 0.9)
})

test_that("shape scoring is invariant to the level the simulation ran at", {
  ref <- growth_reference_curves(reference(), window = c(20, 180))
  a <- growth_score_fit(sim_curve(plateau = 150, biomass_max = 30000), ref)
  b <- growth_score_fit(sim_curve(plateau = 300, biomass_max = 60000), ref)

  ## same shape, different level: identical shape error
  expect_equal(a$nrmse_shape, b$nrmse_shape)
  ## and the same recovered biomass_max
  expect_equal(a$biomass_max_est, b$biomass_max_est)
})

test_that("a closer shape scores lower than a further one", {
  ref <- growth_reference_curves(reference(), window = c(20, 180))
  near <- growth_score_fit(sim_curve(k = 0.02), ref)
  far <- growth_score_fit(sim_curve(k = 0.2), ref)

  expect_lt(near$nrmse_shape, far$nrmse_shape)
})

test_that("a zero weight drops a series from the ranking", {
  ref <- growth_reference_curves(reference(), window = c(20, 180))
  both <- growth_score_fit(sim_curve(), ref)
  sortie_only <- growth_score_fit(sim_curve(), ref, weights = c(sortie = 1, plots = 0))

  expect_equal(both$n_series, 2L)
  expect_equal(sortie_only$n_series, 1L)
  ## the dropped series is still REPORTED, just not ranked on
  expect_false(is.na(sortie_only$rmse_plots))
  expect_equal(sortie_only$nrmse_shape, both$rmse_sortie / both$level_used)
})

test_that("a nominated level source is a constraint, not a preference", {
  ref <- growth_reference_curves(reference(), window = c(20, 180))
  ## there is no TIPSY series here at all
  out <- growth_score_fit(sim_curve(), ref, level_source = "tipsy")

  expect_true(is.na(out$level_source_used))
  expect_equal(out$level_source_requested, "tipsy")
  expect_true(is.na(out$biomass_max_est))
})

test_that("plots below the advisory threshold are flagged but still scored", {
  ref <- growth_reference_curves(reference(), window = c(20, 180), min_plots = 50L)
  out <- growth_score_fit(sim_curve(), ref)

  expect_true(out$plots_sparse)
  expect_false(is.na(out$rmse_plots))
  expect_equal(out$n_plots, 12L)
  expect_gt(out$n_bins, 0L)
})

test_that("TIPSY is scored when asked for, and can be nominated as the level source", {
  tipsy <- tibble::tibble(
    source = "TIPSY",
    age = 1:300,
    aboveground_c_mg_ha = 180 * (1 - exp(-0.03 * (1:300)))
  )
  ## a window past the oldest plot, so no binned point falls inside it
  ref <- growth_reference_curves(
    dplyr::bind_rows(reference(), tipsy),
    window = c(250, 300),
    use_tipsy = TRUE
  )

  expect_named(ref$series, c("sortie", "plots", "tipsy"))
  expect_equal(ref$levels[["tipsy"]], max(tipsy$aboveground_c_mg_ha))
  ## with no bin inside the window the plot level is the top of the whole binned series
  expect_false(any(ref$binned$age >= 250))
  expect_equal(ref$levels[["plots"]], max(ref$binned$value))

  out <- growth_score_fit(sim_curve(), ref, level_source = "tipsy")
  expect_equal(out$level_source_used, "tipsy")
  expect_equal(out$level_used, ref$levels[["tipsy"]])
  expect_false(is.na(out$rmse_tipsy))
})

test_that("a curve with no rows, or none inside the window, scores nothing", {
  ref <- growth_reference_curves(reference(), window = c(20, 180))

  none <- growth_score_fit(sim_curve()[0L, ], ref)
  expect_equal(none$n_series, 0L)
  expect_true(is.na(none$nrmse_shape))
  expect_true(is.na(none$biomass_max_est))

  ## a run that stops at age 10 has no simulated value on the window's grid
  short <- growth_score_fit(dplyr::filter(sim_curve(), .data$age <= 10), ref)
  expect_equal(short$n_series, 0L)
  expect_true(is.na(short$rmse_sortie))
  expect_true(is.na(short$rmse_plots))
  expect_true(is.na(short$nrmse_shape))
})

test_that("best candidates carry the current values and refuse to invent a fit", {
  ref <- growth_reference_curves(reference(), window = c(20, 180))
  scores <- dplyr::bind_rows(
    dplyr::bind_cols(
      tibble::tibble(species = "Aa", map_code = 1L, growth_shp = 0.9, mort_shp = 10),
      growth_score_fit(sim_curve(k = 0.02), ref)
    ),
    dplyr::bind_cols(
      tibble::tibble(species = "Aa", map_code = 2L, growth_shp = 0.6, mort_shp = 12),
      growth_score_fit(sim_curve(k = 0.2), ref)
    )
  ) |>
    growth_add_objective()

  cur <- tibble::tibble(
    species = "Aa",
    growth_shp = 0.8,
    mort_shp = 11,
    anpp_max = 2000,
    biomass_max = 30000
  )
  windows <- tibble::tibble(
    species = "Aa",
    mature_from = 20,
    mature_to = 180,
    window_source = "derived"
  )
  best <- growth_best_candidates(scores, cur, windows)

  expect_equal(nrow(best), 1L)
  expect_true(best$fitted)
  expect_equal(best$map_code, 1L)
  expect_equal(best$current_growth_shp, 0.8)
})

test_that("a species with no scorable series reports fitted = FALSE, not an argmin", {
  empty <- tibble::tibble(source = character(0), age = numeric(0), aboveground_c_mg_ha = numeric(0))
  ref <- growth_reference_curves(empty, window = c(20, 180))
  scores <- dplyr::bind_rows(
    dplyr::bind_cols(
      tibble::tibble(species = "Zz", map_code = 1L, growth_shp = 0.9, mort_shp = 10),
      growth_score_fit(sim_curve(), ref)
    ),
    dplyr::bind_cols(
      tibble::tibble(species = "Zz", map_code = 2L, growth_shp = 0.6, mort_shp = 12),
      growth_score_fit(sim_curve(k = 0.2), ref)
    )
  ) |>
    growth_add_objective()

  cur <- tibble::tibble(
    species = "Zz",
    growth_shp = 0.8,
    mort_shp = 11,
    anpp_max = 2000,
    biomass_max = 30000
  )
  windows <- tibble::tibble(
    species = "Zz",
    mature_from = 20,
    mature_to = 180,
    window_source = "derived"
  )
  best <- growth_best_candidates(scores, cur, windows)

  expect_equal(nrow(best), 1L)
  expect_false(best$fitted)
  expect_true(is.na(best$growth_shp))
  expect_true(is.na(best$biomass_max_est))
  ## the values in use still travel through untouched
  expect_equal(best$current_biomass_max, 30000)
})

test_that("climatic distance standardises so no variable dominates by unit", {
  climate <- tibble::tibble(MAT = c(2, 3, 4), MAP = c(700, 1000, 1300))
  ## MAT sd is 1, MAP sd is 300: without standardising, MAP would swamp MAT
  d <- growth_climatic_distance(climate, target = c(MAT = 3, MAP = 1000))

  expect_equal(d[[2L]], 0)
  expect_equal(d[[1L]], d[[3L]])
})

test_that("climatic distance accepts a data.table", {
  climate <- data.frame(MAT = c(2, 3, 4), MAP = c(700, 1000, 1300))
  expect_identical(
    growth_climatic_distance(data.table::as.data.table(climate), target = c(MAT = 3, MAP = 1000)),
    growth_climatic_distance(climate, target = c(MAT = 3, MAP = 1000))
  )
})

test_that("a supplied scale overrides the observed spread", {
  climate <- tibble::tibble(MAT = c(2, 4))
  d <- growth_climatic_distance(climate, c(MAT = 3), scale = c(MAT = 2))

  expect_equal(d, c(0.5, 0.5))
})

test_that("climatic weight decays with distance and respects the kernel", {
  d <- c(0, 0.5, 1, 2)

  expect_equal(growth_climatic_weight(d, bandwidth = 1)[[1L]], 1)
  expect_true(all(diff(growth_climatic_weight(d, bandwidth = 1)) < 0))
  ## tricube and uniform are zero past the bandwidth, gaussian never is
  expect_equal(growth_climatic_weight(d, bandwidth = 1, kernel = "tricube")[[4L]], 0)
  expect_equal(growth_climatic_weight(d, bandwidth = 1, kernel = "uniform"), c(1, 1, 1, 0))
  expect_gt(growth_climatic_weight(d, bandwidth = 1)[[4L]], 0)
})

test_that("weighting the bin moves the quantile toward the similar plots", {
  ## three plots in one bin; the low value is the climatically closest
  obs <- tibble::tibble(age = c(1, 2, 3), aboveground_c_mg_ha = c(10, 50, 90), w = c(1, 0.05, 0.05))

  expect_equal(growth_bin_observations(obs, bin = 20)$value, 50)
  expect_equal(growth_bin_observations(obs, bin = 20, weight = "w")$value, 10)
})

test_that("equal weights reproduce the unweighted ordering", {
  obs <- tibble::tibble(age = c(1, 2, 3), aboveground_c_mg_ha = c(10, 50, 90), w = c(1, 1, 1))

  expect_equal(growth_bin_observations(obs, bin = 20, weight = "w")$value, 50)
  expect_equal(growth_bin_observations(obs, bin = 20, weight = "w")$weight, 3)
})

test_that("site collapsing and climatic weighting compose", {
  ## site A visited three times and climatically distant; site B close
  obs <- tibble::tibble(
    site = c("A", "A", "A", "B"),
    age = c(1, 2, 3, 4),
    aboveground_c_mg_ha = c(90, 90, 90, 10),
    w = c(0.01, 0.01, 0.01, 1)
  )
  out <- growth_bin_observations(obs, bin = 20, site = "site", weight = "w")

  expect_equal(out$n, 2L)
  expect_equal(out$value, 10)
})

## A ranked factorial with every column growth_best_candidates() carries, so a
## surface can be given whatever shape a test needs without routing it through
## a simulated curve.
ranked <- function(n) {
  tibble::tibble(
    species = "Aa",
    map_code = seq_len(n),
    growth_shp = 0.9,
    mort_shp = 10,
    anpp_prop = 6.7,
    objective = "shape",
    objective_rmse = 0.1,
    rmse_sortie = 1,
    rmse_tipsy = NA_real_,
    rmse_plots = NA_real_,
    n_series = 1L,
    n_plots = 10L,
    n_bins = 5L,
    plots_sparse = FALSE,
    achieved = 150,
    achieved_frac = 1,
    level_used = 150,
    level_source_requested = NA_character_,
    level_source_used = "sortie",
    biomass_max_est = 30000,
    anpp_max_est = 2000,
    biomass_at_end = 150
  )
}

current <- tibble::tibble(
  species = "Aa",
  growth_shp = 0.8,
  mort_shp = 11,
  anpp_max = 2000,
  biomass_max = 30000
)

window_aa <- tibble::tibble(
  species = "Aa",
  mature_from = 20,
  mature_to = 180,
  window_source = "derived"
)

test_that("identifiability tells a determined parameter from a free one", {
  grid <- expand.grid(growth_shp = seq(0.5, 0.9, by = 0.1), mort_shp = c(5, 10, 15, 20, 25))
  ## Error depends on growth shape alone, so mortality shape is unconstrained:
  ## every mortality value appears among the best candidates at the same error.
  scores <- tibble::tibble(
    species = "Aa",
    growth_shp = grid$growth_shp,
    mort_shp = grid$mort_shp,
    objective_rmse = (grid$growth_shp - 0.7)^2 + 1e-3
  )

  out <- growth_identifiability(scores, params = c("growth_shp", "mort_shp"), top_frac = 0.2)

  expect_equal(out$parameter, c("growth_shp", "mort_shp"))
  expect_equal(out$identified, c(TRUE, FALSE))
  expect_equal(out$grid_frac, c(0.2, 1))
  expect_equal(out$best[[1L]], 0.7)
  expect_equal(out$top_min[[2L]], 5)
  expect_equal(out$top_max[[2L]], 25)
})

test_that("identifiability flags an argmin sitting on the edge of the sweep", {
  scores <- tibble::tibble(
    species = "Aa",
    growth_shp = c(0.5, 0.6, 0.7, 0.8, 0.9),
    objective_rmse = c(0.9, 0.7, 0.5, 0.3, 0.1)
  )

  out <- growth_identifiability(scores, params = "growth_shp", top_frac = 0.2)

  expect_equal(out$best, 0.9)
  expect_equal(out$boundary, "max")
})

test_that("the level band spans the candidates that cannot be told apart", {
  scores <- ranked(3) |>
    dplyr::mutate(
      objective_rmse = c(0.100, 0.101, 0.500),
      biomass_max_est = c(30000, 45000, 99000),
      anpp_max_est = c(2000, 3000, 6600)
    )

  best <- growth_best_candidates(scores, current, window_aa, top_frac = 0.5)

  ## Two candidates are within the band, the third is not.
  expect_equal(best$n_indistinct, 2L)
  expect_equal(best$biomass_max_est, 30000)
  expect_equal(best$biomass_max_lo, 30000)
  expect_equal(best$biomass_max_hi, 45000)
  expect_equal(best$anpp_max_hi, 3000)
  expect_false(best$level_extrapolated)
})

test_that("a level recovered from a curve that never plateaued warns", {
  scores <- ranked(2) |>
    dplyr::mutate(
      objective_rmse = c(0.1, 0.2),
      ## Winner stopped at half its own asymptote, so its level is doubled.
      achieved_frac = c(0.5, 1)
    )

  expect_snapshot(best <- growth_best_candidates(scores, current, window_aa))
  expect_true(best$level_extrapolated)
  expect_equal(best$level_leverage, 2)
})

test_that("the promotable parameters stay the first four columns after species", {
  best <- growth_best_candidates(ranked(2), current, window_aa)

  expect_equal(
    names(best)[1:5],
    c("species", "growth_shp", "mort_shp", "anpp_max_est", "biomass_max_est")
  )
})

## ---- VDYP as a series in its own right -----------------------------------------------------------
## VDYP used to have to travel in the TIPSY slot, which made `rmse_tipsy` a VDYP residual and left a
## reader unable to tell from the outputs which model produced the number. TIPSY projects MANAGED
## stands and VDYP unmanaged natural ones, so they must not share a slot.

vdyp_reference <- function() {
  ages <- 1:300
  dplyr::bind_rows(
    reference(),
    tibble::tibble(
      source = "VDYP",
      age = ages,
      ## deliberately a different curve from the SORTIE one, so a series mix-up shows up
      aboveground_c_mg_ha = 240 * (1 - exp(-0.01 * ages))
    )
  )
}

test_that("a VDYP series is carried and its level read from the whole curve", {
  ref <- growth_reference_curves(vdyp_reference(), window = c(20, 180), use_vdyp = TRUE)

  expect_true("vdyp" %in% names(ref$series))
  expect_false(all(is.na(ref$series$vdyp)))
  ## the modelled level is the maximum of the WHOLE curve, not just inside the window
  expect_equal(unname(ref$levels[["vdyp"]]), 240 * (1 - exp(-0.01 * 300)))
})

test_that("VDYP is scored separately from TIPSY rather than sharing its slot", {
  ref <- growth_reference_curves(vdyp_reference(), window = c(20, 180), use_vdyp = TRUE)
  fit <- growth_score_fit(sim_curve(), ref)

  expect_false(is.na(fit$rmse_vdyp))
  ## no TIPSY curve was supplied, so its residual must stay empty
  expect_true(is.na(fit$rmse_tipsy))
})

test_that("VDYP stays out of the ranking unless it is switched on", {
  off <- growth_reference_curves(vdyp_reference(), window = c(20, 180))
  expect_false("vdyp" %in% names(off$series))
})

test_that("a scoring file written before weight_vdyp still reads", {
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(
      species = "Pinu_con",
      age_min = NA,
      age_max = NA,
      age_bin = 20L,
      plot_quantile = 0.5,
      plots_warn_below = 50L,
      weight_sortie = 1,
      weight_tipsy = 0,
      weight_plots = 1,
      level_source = "plots",
      note = ""
    ),
    path,
    row.names = FALSE
  )

  scoring <- read_growth_scoring(path)
  expect_true("weight_vdyp" %in% names(scoring))
  ## absent means absent, and the default keeps it out of the ranking
  expect_true(is.na(scoring$weight_vdyp))
  expect_equal(growth_scoring_for(scoring, "Pinu_con")$weight_vdyp, 0)
})

test_that("the fitting window and inflection see a VDYP curve", {
  ## Both default to the MODELLED sources, and omitting VDYP there does not error -- it falls
  ## back silently, so only a comparison against a known-equivalent series catches it.
  ## The fixtures are chosen to DISCRIMINATE, which took two attempts:
  ##   - the window only tightens via min(upper, max(model_ages)), so a modelled curve running
  ##     PAST the plots never binds and a long curve tests nothing. This one stops at 150 while
  ##     the plots reach 215.
  ##   - inflection needs no such care: without VDYP in `sources` it returns the `default`.
  base_ages <- 1:150
  short <- dplyr::bind_rows(
    reference(),
    tibble::tibble(
      source = "VDYP",
      age = base_ages,
      aboveground_c_mg_ha = 240 * (1 - exp(-0.01 * base_ages))
    )
  )
  as_tipsy <- dplyr::mutate(short, source = ifelse(.data$source == "VDYP", "TIPSY", .data$source))

  expect_equal(
    growth_auto_window(short, longevity = 700),
    growth_auto_window(as_tipsy, longevity = 700)
  )
  expect_equal(growth_reference_inflection(short), growth_reference_inflection(as_tipsy))
})

test_that("the asymptote method returns the first age at a fraction of the curve's maximum", {
  ## 100 * (1 - exp(-0.05 * age)) first reaches 0.9 of its maximum over ages 1-100 at age 45
  ref <- tibble::tibble(
    source = "SORTIE",
    age = 1:100,
    aboveground_c_mg_ha = 100 * (1 - exp(-0.05 * (1:100)))
  )

  expect_equal(growth_reference_inflection(ref, method = "asymptote"), 45L)
  expect_equal(growth_reference_inflection(ref, method = "asymptote", frac = 0.5), 14L)
  ## and the asymptote sits later than the inflection
  expect_gt(
    growth_reference_inflection(ref, method = "asymptote"),
    growth_reference_inflection(ref, smooth_window = 5L)
  )
})

test_that("a curve that gives no age leaves the default", {
  rising <- tibble::tibble(
    source = "SORTIE",
    age = 1:100,
    aboveground_c_mg_ha = 100 * (1 - exp(-0.05 * (1:100)))
  )
  ## a fraction above 1 is never reached
  expect_equal(
    growth_reference_inflection(rising, method = "asymptote", frac = 1.5, default = 77),
    77
  )

  ## every record at one age has no increment to smooth
  flat <- tibble::tibble(source = "SORTIE", age = rep(50, 30), aboveground_c_mg_ha = rep(10, 30))
  expect_equal(growth_reference_inflection(flat, default = 77), 77)
})

test_that("a panel's age limit is the caller's, else the data's rounded up to 50", {
  expect_equal(landisutils:::.growth_x_max(250, 1:600), 250)
  expect_equal(landisutils:::.growth_x_max(NULL, 1:120, c(10, 333)), 350)
  ## no finite age at all: the fixed fallback
  expect_equal(landisutils:::.growth_x_max(NULL, numeric(0), c(NA, Inf)), 400)
})

test_that("a series of single-plot bins gets one size key", {
  expect_identical(landisutils:::.growth_bin_size_breaks(c(1, 1, NA)), 1L)
})

test_that("every modelled source has a linetype, or it is dropped from the plot", {
  ## The scale uses limits = names(.growth_reference_linetypes) with na.translate = FALSE, so a
  ## source absent from this vector is not drawn in a default style -- it is removed. The only
  ## symptom is a ggplot2 "Removed N rows" warning, which is easy to read as harmless clipping.
  ## This asserts the vector covers every source the plots and scoring accept.
  modelled <- c("SORTIE", "TIPSY", "VDYP")
  expect_setequal(names(landisutils:::.growth_reference_linetypes), modelled)
  expect_false(any(is.na(landisutils:::.growth_reference_linetypes[modelled])))
})

test_that("the palette covers every role the figures key on", {
  pal <- growth_plot_palette()

  expect_type(pal, "character")
  expect_named(
    pal,
    c("current", "candidate", "plots", "faint", "summary", "reference", "window", "key_outline")
  )
  ## Named, so it drops straight into scale_*_manual(values = ).
  expect_true(all(nzchar(pal)))
  ## The summary role is what both figure families key on; pin it so a change
  ## is a deliberate edit here rather than a silent drift.
  expect_equal(pal[["summary"]], "steelblue4")
})

test_that("palette overrides apply, and a typo is an error rather than a no-op", {
  expect_equal(growth_plot_palette(candidate = "darkorange")[["candidate"]], "darkorange")
  ## Untouched roles survive.
  expect_equal(growth_plot_palette(candidate = "darkorange")[["summary"]], "steelblue4")
  expect_snapshot(error = TRUE, growth_plot_palette(candiate = "darkorange"))
  expect_snapshot(error = TRUE, growth_plot_palette("darkorange"))
})

test_that("growth_mortality_onset_frac inverts User Guide 2.12.4", {
  expect_equal(growth_mortality_onset_frac(5), 0.10)
  expect_equal(growth_mortality_onset_frac(25), 0.85)
  expect_equal(growth_mortality_onset_frac(15), 0.475)
})

test_that("the window cap follows MortalityCurve when supplied", {
  ref <- data.frame(source = "Ground plots", age = seq(10, 900, by = 10), aboveground_c_mg_ha = 1)
  ## age_quantile pushed to 1 so the plot record cannot bind and the cap is visible
  w10 <- growth_auto_window(ref, longevity = 400, mort_shp = 10, age_quantile = 1)
  w25 <- growth_auto_window(ref, longevity = 400, mort_shp = 25, age_quantile = 1)
  ## Literals, not floor(0.2875 * 400): that expression reproduces the very
  ## float error the implementation guards against and would assert 114.
  expect_equal(w10[[2L]], 115)
  expect_equal(w25[[2L]], 340)

  ## absent mort_shp keeps the scalar fallback
  expect_equal(growth_auto_window(ref, longevity = 400, age_quantile = 1)[[2L]], floor(0.45 * 400))
})

test_that("growth_fitting_windows takes mort_shp as a vector or a data frame", {
  ref <- data.frame(source = "Ground plots", age = seq(10, 900, 10), aboveground_c_mg_ha = 1)
  refs <- list(Sp1 = ref, Sp2 = ref)
  core <- data.frame(species = c("Sp1", "Sp2"), longevity = c(400, 400))

  vec <- growth_fitting_windows(refs, core, mort_shp = c(Sp1 = 10, Sp2 = 25), age_quantile = 1)
  dfm <- growth_fitting_windows(
    refs,
    core,
    mort_shp = data.frame(species = c("Sp1", "Sp2"), mort_shp = c(10, 25)),
    age_quantile = 1
  )
  expect_equal(vec$mature_to, c(115, 340))
  expect_equal(dfm$mature_to, vec$mature_to)

  ## a species absent from mort_shp falls back rather than erroring
  part <- growth_fitting_windows(refs, core, mort_shp = c(Sp1 = 10), age_quantile = 1)
  expect_equal(part$mature_to, c(115, 180))
})

test_that("growth_bin_observations() drops bins whose observations all carry zero weight", {
  obs <- tibble::tibble(
    age = c(25, 27, 55, 58, 150),
    aboveground_c_mg_ha = c(10, 12, 40, 44, 99),
    w = c(1, 1, 1, 1, 0)
  )
  binned <- growth_bin_observations(obs, bin = 20L, probs = 0.5, weight = "w")
  expect_equal(nrow(binned), 2L)
  expect_false(any(is.na(binned$value)))
  expect_false(any(binned$age > 100))
})

test_that("a zero-weight bin does not nullify the ground-plot level", {
  ## Regression: the level is a max() over the binned values inside the window,
  ## so one valueless bin inside it used to make the level NA and drop every
  ## plot-scored series for that species.
  reference <- tibble::tibble(
    source = "Ground plots",
    age = c(25, 27, 55, 58, 150),
    aboveground_c_mg_ha = c(10, 12, 40, 44, 99),
    w = c(1, 1, 1, 1, 0)
  )
  ref <- growth_reference_curves(reference, window = c(20, 196), weight = "w")
  expect_false(is.na(ref$levels[["plots"]]))
  ## weighted median of the 40/44 bin is 40; the level is the max over bin values
  expect_equal(ref$levels[["plots"]], 40)
})

test_that("caps shorten the derived window and are recorded in window_source", {
  ref <- data.frame(source = "Ground plots", age = seq(10, 900, 10), aboveground_c_mg_ha = 1)
  refs <- list(Sp1 = ref, Sp2 = ref)
  core <- data.frame(species = c("Sp1", "Sp2"), longevity = c(400, 400))

  ## derived mature_to is floor(0.45 * 400) = 180 for both
  base <- growth_fitting_windows(refs, core, age_quantile = 1)
  expect_equal(base$mature_to, c(180, 180))

  capped <- growth_fitting_windows(
    refs,
    core,
    caps = data.frame(species = "Sp1", cap_age = 120),
    age_quantile = 1
  )
  expect_equal(capped$mature_to, c(120, 180))
  expect_equal(capped$window_source, c("cap", "derived"))
})

test_that("a cap above the derived window neither extends it nor relabels it", {
  ref <- data.frame(source = "Ground plots", age = seq(10, 900, 10), aboveground_c_mg_ha = 1)
  refs <- list(Sp1 = ref)
  core <- data.frame(species = "Sp1", longevity = 400)

  w <- growth_fitting_windows(
    refs,
    core,
    caps = data.frame(species = "Sp1", cap_age = 900),
    age_quantile = 1
  )
  expect_equal(w$mature_to, 180)
  expect_equal(w$window_source, "derived")
})

test_that("a hand-set scoring bound wins over a cap", {
  ref <- data.frame(source = "Ground plots", age = seq(10, 900, 10), aboveground_c_mg_ha = 1)
  refs <- list(Sp1 = ref, Sp2 = ref)
  core <- data.frame(species = c("Sp1", "Sp2"), longevity = c(400, 400))
  caps <- data.frame(species = c("Sp1", "Sp2"), cap_age = c(120, 120))
  scoring <- tibble::tibble(
    species = c("Sp1", "Sp2"),
    age_min = c(50, NA_real_),
    age_max = c(300, NA_real_)
  )

  w <- growth_fitting_windows(refs, core, scoring, caps = caps, age_quantile = 1)

  ## Sp1 is overridden outwards past its cap; Sp2 has no override and keeps it.
  expect_equal(w$mature_to, c(300, 120))
  expect_equal(w$window_source, c("growth_scoring.csv", "cap"))
})

test_that("caps take a label and leave absent species alone", {
  ref <- data.frame(source = "Ground plots", age = seq(10, 900, 10), aboveground_c_mg_ha = 1)
  refs <- list(Sp1 = ref, Sp2 = ref)
  core <- data.frame(species = c("Sp1", "Sp2"), longevity = c(400, 400))

  w <- growth_fitting_windows(
    refs,
    core,
    caps = data.frame(species = "Sp1", cap_age = 120),
    cap_label = "in-use curve",
    age_quantile = 1
  )
  expect_equal(w$window_source, c("in-use curve", "derived"))

  ## NULL and empty caps are the no-op the old signature implied
  expect_equal(
    growth_fitting_windows(refs, core, caps = NULL, age_quantile = 1),
    growth_fitting_windows(refs, core, age_quantile = 1)
  )
  expect_equal(
    growth_fitting_windows(
      refs,
      core,
      caps = data.frame(species = character(), cap_age = numeric()),
      age_quantile = 1
    )$mature_to,
    c(180, 180)
  )
})

test_that("climatic distance names the variables it cannot compare", {
  climate <- tibble::tibble(MAT = c(2, 4))

  expect_error(
    growth_climatic_distance(climate, target = c(MAT = 3, MAP = 1000)),
    "`climate` is missing variable\\(s\\): MAP"
  )
  climate$MAP <- c(700, 1300)
  expect_error(
    growth_climatic_distance(climate, target = c(MAT = 3), vars = c("MAT", "MAP")),
    "`target` is missing variable\\(s\\): MAP"
  )
})

test_that("climatic distance refuses a variable with no spread", {
  ## MAT is constant, so its observed sd is 0 and every z-score would be infinite
  climate <- tibble::tibble(MAT = c(3, 3, 3), MAP = c(700, 1000, 1300))

  expect_error(
    growth_climatic_distance(climate, target = c(MAT = 3, MAP = 1000)),
    "`scale` must be finite and non-zero"
  )
  expect_error(
    growth_climatic_distance(climate, target = c(MAP = 1000), scale = c(MAP = NA)),
    "`scale` must be finite and non-zero"
  )
})

test_that("climatic weight refuses a bandwidth that is not one positive number", {
  for (bw in list(0, -1, c(1, 2), Inf, "1")) {
    expect_error(growth_climatic_weight(1, bandwidth = bw), "`bandwidth` must be a single positive")
  }
})

test_that("identifiability names the columns it needs", {
  scores <- tibble::tibble(species = "Aa", growth_shp = 0.5, objective_rmse = 0.1)

  expect_error(growth_identifiability(scores), "`scores` has no column\\(s\\): mort_shp, anpp_prop")
})

test_that("identifiability returns the documented empty table when nothing is scorable", {
  scores <- tibble::tibble(species = "Aa", growth_shp = c(0.5, 0.6), objective_rmse = NA_real_)

  out <- growth_identifiability(scores, params = "growth_shp")

  expect_equal(nrow(out), 0L)
  expect_named(
    out,
    c(
      "species",
      "parameter",
      "n_candidates",
      "n_top",
      "error_spread",
      "best",
      "top_min",
      "top_max",
      "grid_min",
      "grid_max",
      "grid_frac",
      "boundary",
      "identified"
    )
  )
  expect_type(out$identified, "logical")
})

test_that("a species with no scorable candidate is absent, even as an unused factor level", {
  scores <- tibble::tibble(
    species = factor(c("Aa", "Aa", "Aa", "Bb", "Bb"), levels = c("Aa", "Bb")),
    growth_shp = c(0.5, 0.7, 0.9, 0.5, 0.9),
    objective_rmse = c(0.3, 0.1, 0.2, NA, NA)
  )

  out <- growth_identifiability(scores, params = "growth_shp", top_frac = 0.5)

  expect_equal(as.character(out$species), "Aa")
  expect_equal(out$best, 0.7)
})

test_that("scoring controls fall back to the defaults for a species not in the file", {
  defaults <- growth_scoring_for(NULL, "Aa")
  expect_equal(defaults$weight_sortie, 1)
  expect_equal(defaults$weight_tipsy, 0)
  expect_true(is.na(defaults$level_source))

  ## a row as read_growth_scoring() returns it, blanks as NA
  scoring <- tibble::tibble(
    species = "Bb",
    age_bin = NA_real_,
    plot_quantile = NA_real_,
    plots_warn_below = NA_integer_,
    weight_sortie = NA_real_,
    weight_tipsy = 1,
    weight_vdyp = NA_real_,
    weight_plots = NA_real_,
    level_source = "tipsy"
  )
  expect_equal(growth_scoring_for(scoring, "Aa"), defaults)
  ## and the file applies to the species it names
  expect_equal(growth_scoring_for(scoring, "Bb")$weight_tipsy, 1)
  expect_equal(growth_scoring_for(scoring, "Bb")$level_source, "tipsy")
})

test_that("a species with no fitting window gets the open default window", {
  windows <- tibble::tibble(species = "Aa", mature_from = 20, mature_to = 180)

  expect_equal(growth_window_for(windows, "Aa"), c(20, 180))
  expect_equal(growth_window_for(windows, "Zz"), c(100, Inf))
})
