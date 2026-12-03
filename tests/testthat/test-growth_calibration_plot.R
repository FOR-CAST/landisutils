test_that("plot_growth_factorial_sensitivity drops parameters the design did not sweep", {
  scores <- expand.grid(
    growth_shp = c(0.2, 0.8),
    mort_shp = 15,
    anpp_prop = c(2, 5),
    species = "Sp1",
    stringsAsFactors = FALSE
  )
  scores$nrmse_shape <- seq_len(nrow(scores)) / 10
  current <- data.frame(
    species = "Sp1",
    growth_shp = 0.5,
    mort_shp = 23,
    anpp_max = 500,
    biomass_max = 10000
  )

  p <- plot_growth_factorial_sensitivity(scores, current)
  expect_setequal(levels(p$data$parameter), c("Growth shape", "Max. ANPP (% of max. biomass)"))

  scores$growth_shp <- 0.8
  scores$anpp_prop <- 5
  expect_snapshot(plot_growth_factorial_sensitivity(scores, current), error = TRUE)
})

test_that("a parameter fixed PER SPECIES is not mistaken for a swept one", {
  ## globally varied (10 and 25), locally constant -- the case the design actually produces
  scores <- rbind(
    expand.grid(
      growth_shp = c(0.2, 0.8),
      mort_shp = 10,
      anpp_prop = c(2, 5),
      species = "Sp1",
      stringsAsFactors = FALSE
    ),
    expand.grid(
      growth_shp = c(0.2, 0.8),
      mort_shp = 25,
      anpp_prop = c(2, 5),
      species = "Sp2",
      stringsAsFactors = FALSE
    )
  )
  scores$nrmse_shape <- seq_len(nrow(scores)) / 10
  current <- data.frame(
    species = c("Sp1", "Sp2"),
    growth_shp = 0.5,
    mort_shp = 23,
    anpp_max = 500,
    biomass_max = 10000
  )

  p <- plot_growth_factorial_sensitivity(scores, current)
  expect_false("Mortality shape" %in% levels(p$data$parameter))
})

test_that("plot_growth_calibration(density = TRUE) bins the plot cloud instead of drawing points", {
  skip_if_not_installed("hexbin")
  reference <- tibble::tibble(
    source = "Ground plots",
    age = seq(20, 200, length.out = 60),
    aboveground_c_mg_ha = seq(10, 180, length.out = 60),
    bec_label = "ICHmc",
    leading_raw = "PL",
    plot_weight = seq(0.05, 1, length.out = 60)
  )
  curve <- tibble::tibble(age = 1:200, aboveground_c_mg_ha = seq(1, 180, length.out = 200))

  pts <- plot_growth_calibration("Pl", curve, reference, mature_window = c(20, 150))
  den <- plot_growth_calibration("Pl", curve, reference, mature_window = c(20, 150), density = TRUE)

  stats_of <- function(p) vapply(p$layers, \(l) class(l$stat)[[1L]], character(1))
  expect_false(any(stats_of(pts) == "StatBinhex"))
  expect_true(any(stats_of(den) == "StatBinhex"))
  ## The density panel keeps the well-matched plots as points and drops the
  ## per-plot colour and shape legends with them.
  expect_null(den$labels$colour)
  expect_null(den$labels$shape)
  expect_equal(den$labels$colour %||% NA_character_, NA_character_)
})

test_that("plot_growth_candidate density caps points by COUNT, not weight fraction", {
  set.seed(1)
  n <- 400L
  obs <- data.frame(
    source = "Ground plots",
    age = runif(n, 20, 150),
    aboveground_c_mg_ha = runif(n, 10, 200),
    leading_raw = "AA",
    ## Skewed so a fraction-of-maximum rule would keep nearly everything.
    plot_weight = c(rep(1, 350L), runif(50L, 0, 0.2))
  )
  cur <- data.frame(age = 1:150, aboveground_c_mg_ha = seq(0, 100, length.out = 150))

  p <- plot_growth_candidate(
    species = "Sp1",
    current_curve = cur,
    candidate_curve = NULL,
    reference = obs,
    density = TRUE,
    density_points_max = 25L
  )
  ## the point layer over the density is the one with 25 rows
  n_drawn <- vapply(p$layers, \(l) nrow(l$data %||% data.frame()), integer(1))
  expect_true(25L %in% n_drawn)
  expect_false(350L %in% n_drawn)
})

test_that("the review bundle README names Biomass Succession, not ForCS", {
  sp <- "Sp1"
  obs <- data.frame(
    source = "Ground plots",
    age = seq(20, 140, 10),
    aboveground_c_mg_ha = seq(10, 130, 10),
    leading_raw = "AA"
  )
  cur <- data.frame(species = sp, age = 1:150, aboveground_c_mg_ha = seq(0, 100, length.out = 150))
  dir <- withr::local_tempdir()
  write_growth_review_bundle(
    dir = dir,
    species = sp,
    curves = cur,
    references = stats::setNames(list(obs), sp),
    best = data.frame(
      species = sp,
      level_source_used = "plots",
      level_source_requested = "plots",
      n_plots = 13L,
      n_bins = 3L,
      plots_sparse = FALSE
    ),
    windows = data.frame(species = sp, mature_from = 20, mature_to = 140)
  )
  readme <- readLines(file.path(dir, "README.txt"), warn = FALSE)
  expect_match(readme[[1L]], "Biomass Succession")
  expect_false(any(grepl("ForCS", readme, fixed = TRUE)))
})

test_that("plot_growth_candidate BUILDS in both cloud modes with a binned series present", {
  ## Regression for 0.0.128/0.0.129: the unit tests constructed the plot object but never built it,
  ## so a scale collision that only surfaces at render time shipped twice. stat_binhex() maps
  ## `fill = after_stat(count)` through its default aes, which a fixed `fill` argument does not
  ## unset, and the binned series maps `fill` to a discrete label; both present, ggplot2 applies the
  ## discrete scale to continuous counts. Building is the assertion that matters here.
  set.seed(1)
  n <- 700L
  obs <- data.frame(
    source = "Ground plots",
    age = runif(n, 20, 150),
    aboveground_c_mg_ha = runif(n, 10, 200),
    leading_raw = "AA",
    plot_weight = runif(n, 0, 1)
  )
  binned <- data.frame(
    age = seq(25, 145, 20),
    value = seq(20, 120, length.out = 7),
    n = c(10, 40, 80, 60, 30, 10, 5)
  )
  cur <- data.frame(age = 1:150, aboveground_c_mg_ha = seq(0, 100, length.out = 150))

  for (dens in c(TRUE, FALSE)) {
    p <- plot_growth_candidate(
      species = "Sp1",
      current_curve = cur,
      candidate_curve = NULL,
      reference = obs,
      binned = binned,
      density = dens
    )
    expect_no_error(ggplot2::ggplot_build(p))
  }
})

test_that("the bundle README describes what was actually drawn", {
  obs <- data.frame(
    source = "Ground plots",
    age = seq(20, 140, 2),
    aboveground_c_mg_ha = seq(10, 130, 2),
    leading_raw = "AA"
  )
  cur <- data.frame(
    species = "Sp1",
    age = 1:150,
    aboveground_c_mg_ha = seq(0, 100, length.out = 150)
  )
  best <- data.frame(
    species = "Sp1",
    level_source_used = "plots",
    level_source_requested = "plots",
    n_plots = nrow(obs),
    n_bins = 7L,
    plots_sparse = FALSE,
    window_source = "derived"
  )
  win <- data.frame(species = "Sp1", mature_from = 20, mature_to = 140)
  rc <- stats::setNames(
    list(list(binned = data.frame(age = seq(25, 125, 20), value = seq(20, 120, length.out = 6)))),
    "Sp1"
  )

  readme <- function(reference_curves) {
    d <- withr::local_tempdir()
    write_growth_review_bundle(
      dir = d,
      species = "Sp1",
      curves = cur,
      references = stats::setNames(list(obs), "Sp1"),
      reference_curves = reference_curves,
      best = best,
      windows = win
    )
    readLines(file.path(d, "README.txt"), warn = FALSE)
  }

  with_binned <- readme(rc)
  without <- readme(NULL)
  expect_true(any(grepl("BLUE DIAMONDS", with_binned, fixed = TRUE)))
  expect_false(any(grepl("BLUE DIAMONDS", without, fixed = TRUE)))
  expect_true(any(grepl("binned series is NOT drawn", without, fixed = TRUE)))
  ## The window cap stopped being 0.45 x longevity in 0.0.124; the text must not still say so.
  expect_false(any(grepl("0.45", with_binned, fixed = TRUE)))
})

test_that("only series that are drawn get a legend key", {
  set.seed(1)
  n <- 700L
  obs <- data.frame(
    source = "Ground plots",
    age = runif(n, 20, 150),
    aboveground_c_mg_ha = runif(n, 10, 200),
    leading_raw = "AA",
    plot_weight = runif(n, 0, 1)
  )
  binned <- data.frame(
    age = seq(25, 145, 20),
    value = seq(20, 120, length.out = 7),
    n = c(10, 40, 80, 60, 30, 10, 5)
  )
  cur <- data.frame(age = 1:150, aboveground_c_mg_ha = seq(0, 100, length.out = 150))
  keys <- function(bn, dens) {
    p <- plot_growth_candidate(
      species = "Sp1",
      current_curve = cur,
      candidate_curve = NULL,
      reference = obs,
      binned = bn,
      density = dens
    )
    p$scales$get_scales("colour")$limits
  }

  ## The colour scale carries breaks/limits so the fill and colour legends merge, so a label left in
  ## the palette with no layer behind it renders as a key with no glyph.
  expect_false("ground plots" %in% keys(binned, TRUE))
  expect_true("ground plots" %in% keys(binned, FALSE))
  expect_false("ground plots, age-binned (scored)" %in% keys(NULL, TRUE))
  expect_true("ground plots, age-binned (scored)" %in% keys(binned, FALSE))
})

test_that("the reference legend keys only the sources drawn, each in its own linetype", {
  ## get_guide_data() arrived in ggplot2 3.5.0.
  skip_if_not_installed("ggplot2", "3.5.0")
  age <- seq(0, 200, 10)
  ref_line <- function(src) {
    data.frame(source = src, age = age, aboveground_c_mg_ha = age / 2)
  }
  obs <- data.frame(
    source = "Ground plots",
    age = seq(20, 140, 10),
    aboveground_c_mg_ha = seq(10, 130, 10),
    bec_label = "ICHmc2",
    leading_raw = "AA"
  )
  cur <- data.frame(age = 1:150, aboveground_c_mg_ha = seq(0, 100, length.out = 150))
  key <- function(p) {
    g <- ggplot2::get_guide_data(p, "linetype")
    stats::setNames(as.character(g$linetype), g$.label)
  }

  ## VDYP is not drawn, so it gets no key -- it used to get one with no line.
  ref <- dplyr::bind_rows(obs, ref_line("SORTIE"), ref_line("TIPSY"))
  expect_identical(key(plot_growth_calibration("Sp1", cur, ref)), c(SORTIE = "solid", TIPSY = "14"))
  expect_identical(
    key(plot_growth_candidate("Sp1", cur, NULL, ref)),
    c(SORTIE = "solid", TIPSY = "14")
  )

  ## TIPSY alone keeps its own linetype rather than taking SORTIE's solid line.
  tipsy <- dplyr::bind_rows(obs, ref_line("TIPSY"))
  expect_identical(key(plot_growth_calibration("Sp1", cur, tipsy)), c(TIPSY = "14"))

  ## No reference curve at all: no linetype legend, and the plot still builds.
  expect_null(ggplot2::get_guide_data(plot_growth_calibration("Sp1", cur, obs), "linetype"))

  ## Called bare, the exported scale still keys every source.
  expect_identical(scale_linetype_growth_reference()$get_limits(), c("SORTIE", "TIPSY", "VDYP"))
})

test_that("plot_growth_calibration orders its guides explicitly, whatever the species", {
  skip_if_not_installed("hexbin")
  reference <- tibble::tibble(
    source = c(rep("Ground plots", 60), rep("SORTIE", 20)),
    age = c(seq(20, 200, length.out = 60), seq(10, 200, length.out = 20)),
    aboveground_c_mg_ha = c(seq(10, 180, length.out = 60), seq(5, 150, length.out = 20)),
    bec_label = "ICHmc",
    leading_raw = "PL",
    plot_weight = c(seq(0.05, 1, length.out = 60), rep(NA_real_, 20))
  )
  curve <- tibble::tibble(age = 1:200, aboveground_c_mg_ha = seq(1, 180, length.out = 200))
  p <- plot_growth_calibration("Pl", curve, reference, density = TRUE)

  ord <- function(aes) p$guides$guides[[aes]]$params$order %||% p$guides$guides[[aes]]$order
  expect_equal(ord("linetype"), 1L)
  expect_equal(ord("fill"), 2L)
})

test_that("plot_growth_candidate(candidate_curve = NULL) keys no candidate line", {
  obs <- data.frame(
    source = "Ground plots",
    age = seq(20, 140, 10),
    aboveground_c_mg_ha = seq(10, 130, 10),
    leading_raw = "AA"
  )
  cur <- data.frame(age = 1:150, aboveground_c_mg_ha = seq(0, 100, length.out = 150))
  limits <- function(cand) {
    plot_growth_candidate(
      "Sp1",
      cur,
      cand,
      obs,
      candidate_label = "my candidate"
    )$scales$get_scales("colour")$limits
  }

  expect_false("my candidate" %in% limits(NULL))
  expect_true("current parameters" %in% limits(NULL))
  expect_true("my candidate" %in% limits(cur))
})

## Four species, one per subtitle branch: Sp1 fitted on sparse plots, Sp2 not fitted, Sp3 fitted
## with its requested level unavailable, Sp4 with no best-candidate row at all.
bundle_fixture <- function() {
  ref <- function(n) {
    data.frame(
      source = "Ground plots",
      age = seq(20, by = 10, length.out = n),
      aboveground_c_mg_ha = seq(10, by = 5, length.out = n)
    )
  }
  sp <- c("Sp1", "Sp2", "Sp3", "Sp4")
  list(
    species = sp,
    curves = data.frame(
      species = rep(sp, each = 3L),
      age = rep(1:3, 4L),
      aboveground_c_mg_ha = rep(c(0, 50, 100), 4L)
    ),
    candidate_curves = data.frame(
      species = rep(c("Sp1", "Sp2"), each = 3L),
      age = rep(1:3, 2L),
      aboveground_c_mg_ha = rep(c(0, 50, 100), 2L)
    ),
    references = list(Sp1 = ref(6L), Sp2 = ref(3L), Sp3 = ref(3L), Sp4 = ref(3L)),
    best = data.frame(
      species = c("Sp1", "Sp2", "Sp3"),
      fitted = c(TRUE, FALSE, TRUE),
      level_used = c(200, NA, 150),
      level_source_used = c("plots", NA, NA),
      level_source_requested = c("plots", "plots", "tipsy"),
      window_source = c("derived", "derived", "scoring"),
      n_plots = c(6L, 3L, 3L),
      n_bins = c(2L, 0L, 1L),
      plots_sparse = c(TRUE, FALSE, FALSE)
    ),
    windows = data.frame(
      species = c("Sp1", "Sp2", "Sp3"),
      mature_from = c(20, 30, 40),
      mature_to = c(140, 150, 160)
    )
  )
}

test_that("the review bundle gives each species the panel its fit supports", {
  skip_if_not_installed("ggplot2")
  fx <- bundle_fixture()
  panels <- new.env()
  bins <- numeric(0)
  local_mocked_bindings(
    plot_growth_candidate = function(...) {
      a <- list(...)
      assign(a$species, a, envir = panels)
      ggplot2::ggplot()
    },
    growth_smooth_observations = function(obs, bin, site = NULL, ...) {
      bins <<- c(bins, bin)
      if (bin == 99) {
        stop("nothing to smooth")
      }
      tibble::tibble(age = 20, value = 10, lo = 5, hi = 15)
    }
  )
  local_mocked_bindings(
    ggsave = function(filename, plot, ...) writeLines("png", filename),
    .package = "ggplot2"
  )
  dir <- file.path(withr::local_tempdir(), "bundle")

  out <- write_growth_review_bundle(
    dir = dir,
    species = fx$species,
    curves = fx$curves,
    candidate_curves = fx$candidate_curves,
    references = fx$references,
    best = fx$best,
    windows = fx$windows,
    ## named by species; Sp4 is not named and takes the first value
    smooth_bin = c(Sp2 = 30, Sp1 = 10, Sp3 = 99),
    density_min_plots = 5L
  )

  expect_equal(
    tidy_path(out),
    tidy_path(file.path(
      dir,
      c(paste0("review-", fx$species, ".png"), "review-summary.csv", "README.txt")
    ))
  )
  expect_true(all(file.exists(out)))
  expect_equal(nrow(utils::read.csv(file.path(dir, "review-summary.csv"))), 3L)

  ## subtitles
  expect_equal(
    panels$Sp1$subtitle,
    "window 20-140 yr (derived); level from plots; 6 plots in 2 bins -- SPARSE, weigh the fit accordingly"
  )
  expect_equal(
    panels$Sp2$subtitle,
    "window 30-150 yr; NOT FITTED: no reference series at all (3 plots)"
  )
  expect_equal(
    panels$Sp3$subtitle,
    "window 40-160 yr (scoring); no level (tipsy requested, unavailable); 3 plots in 1 bins"
  )
  expect_null(panels$Sp4$subtitle)
  expect_equal(panels$Sp4$mature_window, c(100, Inf))

  ## the candidate is redrawn at the level its shape implies, when there is one
  expect_equal(panels$Sp1$candidate_curve$aboveground_c_mg_ha, c(0, 100, 200))
  expect_equal(panels$Sp2$candidate_curve$aboveground_c_mg_ha, c(0, 50, 100))
  expect_null(panels$Sp3$candidate_curve)
  expect_null(panels$Sp4$candidate_curve)

  ## per-species smoothing width; a failed smooth draws nothing rather than stopping the bundle
  expect_equal(bins, c(10, 30, 99, 30))
  expect_s3_class(panels$Sp1$smooth, "tbl_df")
  expect_null(panels$Sp3$smooth)

  ## hex density only where a species has enough plots, and the README says so
  expect_equal(
    vapply(fx$species, \(s) get(s, envir = panels)$density, logical(1), USE.NAMES = FALSE),
    c(TRUE, FALSE, FALSE, FALSE)
  )
  readme <- readLines(file.path(dir, "README.txt"), warn = FALSE)
  expect_true(any(grepl("HEX DENSITY", readme, fixed = TRUE)))
  expect_false(any(grepl("Grey points are individual plots", readme, fixed = TRUE)))
})

test_that("the review bundle skips smoothing when asked to", {
  skip_if_not_installed("ggplot2")
  fx <- bundle_fixture()
  smooths <- list()
  local_mocked_bindings(
    plot_growth_candidate = function(...) {
      smooths <<- c(smooths, list(list(...)$smooth))
      ggplot2::ggplot()
    },
    growth_smooth_observations = function(...) stop("smoothing should not run")
  )
  local_mocked_bindings(
    ggsave = function(filename, plot, ...) writeLines("png", filename),
    .package = "ggplot2"
  )

  write_growth_review_bundle(
    dir = withr::local_tempdir(),
    species = "Sp1",
    curves = fx$curves,
    references = fx$references,
    best = fx$best,
    windows = fx$windows,
    smooth_plots = FALSE
  )

  expect_length(smooths, 1L)
  expect_null(smooths[[1L]])
})

test_that("without plot weights the density counts every plot once", {
  skip_if_not_installed("hexbin")
  reference <- tibble::tibble(
    source = "Ground plots",
    age = seq(20, 200, length.out = 60),
    aboveground_c_mg_ha = seq(10, 180, length.out = 60),
    bec_label = "ICHmc",
    leading_raw = "PL"
  )
  curve <- tibble::tibble(age = 1:200, aboveground_c_mg_ha = seq(1, 180, length.out = 200))
  hex_mapping <- function(p) {
    p$layers[[which(vapply(p$layers, \(l) inherits(l$stat, "StatBinhex"), logical(1)))]]$mapping
  }

  cal <- plot_growth_calibration("Pl", curve, reference, mature_window = NULL, density = TRUE)
  expect_false("weight" %in% names(hex_mapping(cal)))
  expect_null(cal$labels$subtitle)
  expect_no_error(ggplot2::ggplot_build(cal))

  cand <- plot_growth_candidate(
    species = "Pl",
    current_curve = curve,
    candidate_curve = NULL,
    reference = reference,
    density = TRUE
  )
  expect_false("weight" %in% names(hex_mapping(cand)))
  expect_no_error(ggplot2::ggplot_build(cand))
})

test_that("with every plot weight 0 the density is left out, with a warning saying why", {
  skip_if_not_installed("hexbin")
  reference <- tibble::tibble(
    source = "Ground plots",
    age = seq(20, 200, length.out = 60),
    aboveground_c_mg_ha = seq(10, 180, length.out = 60),
    bec_label = "ICHmc",
    leading_raw = "PL",
    plot_weight = c(rep(0, 59), NA)
  )
  curve <- tibble::tibble(age = 1:200, aboveground_c_mg_ha = seq(1, 180, length.out = 200))
  has_hex <- function(p) any(vapply(p$layers, \(l) inherits(l$stat, "StatBinhex"), logical(1)))
  n_drawn <- function(p) {
    vapply(p$layers, \(l) if (is.data.frame(l$data)) nrow(l$data) else 0L, integer(1))
  }

  expect_warning(
    cal <- plot_growth_calibration(
      "Pl",
      curve,
      reference,
      density = TRUE,
      density_points_max = 25L
    ),
    "plot_weight of 0"
  )
  expect_false(has_hex(cal))
  ## the weights are not divided by: the plots tie, and the first density_points_max are drawn
  expect_true(25L %in% n_drawn(cal))
  expect_no_warning(ggplot2::ggplot_build(cal))

  expect_warning(
    cand <- plot_growth_candidate(
      species = "Pl",
      current_curve = curve,
      candidate_curve = NULL,
      reference = reference,
      density = TRUE,
      density_points_max = 25L
    ),
    "plot_weight of 0"
  )
  expect_false(has_hex(cand))
  expect_true(25L %in% n_drawn(cand))
  expect_no_warning(ggplot2::ggplot_build(cand))
})

test_that("a binned series without counts is drawn at one size, keyed by the cloud mode", {
  skip_if_not_installed("hexbin")
  obs <- data.frame(
    source = "Ground plots",
    age = seq(20, 150, length.out = 40),
    aboveground_c_mg_ha = seq(10, 200, length.out = 40),
    leading_raw = "AA"
  )
  binned <- data.frame(age = seq(25, 145, 20), value = seq(20, 120, length.out = 7))
  cur <- data.frame(age = 1:150, aboveground_c_mg_ha = seq(0, 100, length.out = 150))
  binned_layer <- function(p) {
    p$layers[[which(vapply(p$layers, \(l) identical(l$data, binned), logical(1)))]]
  }

  for (dens in c(TRUE, FALSE)) {
    p <- plot_growth_candidate(
      species = "Sp1",
      current_curve = cur,
      candidate_curve = NULL,
      reference = obs,
      binned = binned,
      density = dens
    )
    l <- binned_layer(p)
    expect_equal(l$aes_params$size, 2.4)
    expect_false("size" %in% names(l$mapping))
    ## mapped on colour over a density, on fill (shape 23's interior) over points
    expect_equal("colour" %in% names(l$mapping), dens)
    expect_equal("fill" %in% names(l$mapping), !dens)
    expect_no_error(ggplot2::ggplot_build(p))
  }
})
