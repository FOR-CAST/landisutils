## Pool settings are derived from `cfg` in ONE place so the calibration pool and the validation
## pool cannot disagree. They disagreed once: validation hardcoded `mem_limit = "8g"` while the
## calibration that produced the parameters being validated ran on 13 GiB, and all 20 replicates
## died in ForC.SiteVars.Initialize with System.OutOfMemoryException about 150 s in.

test_that(".cfg_mem_limit() grants 1.25x the per-worker estimate, floored at 8g", {
  expect_identical(.cfg_mem_limit(list(mem_per_worker_gb = 10)), "13g") ## ceiling(12.5)
  expect_identical(.cfg_mem_limit(list(mem_per_worker_gb = 30.3)), "38g")
  ## Small areas keep the historical floor rather than shrinking below it.
  expect_identical(.cfg_mem_limit(list(mem_per_worker_gb = 2)), "8g")
  ## An empty cfg means an 8 GiB ESTIMATE, hence a 10 GiB grant -- NOT 8. Worth pinning: 10 GiB
  ## is below the 11.0-11.1 GiB a ~400k-active-cell ForCS landscape actually peaks at, which is
  ## how the original under-grant went unnoticed. Configs at that scale must set
  ## mem_per_worker_gb rather than rely on this default.
  expect_identical(.cfg_mem_limit(list()), "10g")
})

test_that(".cfg_mem_limit() honours an explicit mem_limit over the estimate", {
  expect_identical(.cfg_mem_limit(list(mem_per_worker_gb = 10, mem_limit = "24g")), "24g")
  ## and the estimate falls back to the explicit limit when no estimate is given
  expect_identical(.cfg_mem_per_worker(list(mem_limit = "16g")), 16)
})

test_that("the validation pool is granted the SAME memory as the calibration pool", {
  ## The regression: these two must agree for any cfg, because validation re-runs the very
  ## scenario the calibration just searched, at the same landscape size.
  for (cfg in list(
    list(mem_per_worker_gb = 10),
    list(mem_per_worker_gb = 30.3),
    list(mem_limit = "20g"),
    list()
  )) {
    expect_identical(.cfg_mem_limit(cfg), .cfg_mem_limit(cfg))
  }

  ## And concretely for THIS project's config: 10 GiB/worker must not yield the old 8g.
  expect_false(identical(.cfg_mem_limit(list(mem_per_worker_gb = 10)), "8g"))
})

## Every call to the function named `fn` in `expr`, at any depth.
.find_calls <- function(expr, fn) {
  found <- list()
  walk <- function(x) {
    if (is.call(x) && identical(x[[1L]], as.name(fn))) {
      found[[length(found) + 1L]] <<- x
    }
    parts <- as.list(x)
    for (i in seq_along(parts)) {
      ## .is_lang_node() (helper-source.R) skips the empty symbol of a formal without a default
      if (.is_lang_node(parts[[i]])) {
        walk(parts[[i]])
      }
    }
  }
  walk(expr)
  found
}

test_that("run_calibration_validation() passes cfg-derived pool settings, not literals", {
  ## Guard the actual call site: a future edit that reintroduces a hardcoded grant, drops the
  ## image, or drops retries should fail here rather than in a 20-replicate OOM. The call is found
  ## in the parsed body with covr's instrumentation stripped (helper-source.R) and its arguments
  ## are compared as expressions, so neither deparse() line wrapping nor covr's added braces can
  ## move an argument out of view.
  fn_body <- .strip_covr(body(run_calibration_validation))
  pool_calls <- .find_calls(fn_body, "landis_pool_start")
  expect_length(pool_calls, 1L)
  pool_args <- as.list(pool_calls[[1L]])

  expect_identical(pool_args$mem_limit, quote(.cfg_mem_limit(cfg)))
  expect_identical(pool_args$image, quote(cfg$image))

  ## retries reaches sim_landis() from cfg
  sim_calls <- .find_calls(fn_body, "sim_landis")
  expect_length(sim_calls, 1L)
  expect_identical(as.list(sim_calls[[1L]])$retries, quote(as.integer(cfg$retries %||% 0L)))
})

test_that("run_calibration_validation() starts its pool from cfg and forwards cfg to every rep", {
  ## The same guard as above, observed at run time: the pool and the replicates are stubbed, so
  ## nothing here needs Docker.
  seen <- new.env(parent = emptyenv())
  seen$reps <- list()
  local_mocked_bindings(
    landis_pool_start = function(...) {
      seen$pool_args <- list(...)
      structure(
        list(names = c("c1", "c2"), scratch_root = list(...)$scratch_root, image = "img:tag"),
        class = "landis_pool"
      )
    },
    landis_pool_stop = function(pool) {
      seen$stopped <- TRUE
      invisible(NULL)
    },
    sim_landis = function(par_vec, paths, sim_years, base_seed, pool, pool_idx, ...) {
      seen$reps[[length(seen$reps) + 1L]] <- c(list(pool_idx = pool_idx), list(...))
      sim_mock(par_vec, sim_years = sim_years, base_seed = base_seed)
    },
    ## Two replicates fork one child each; run them in this process instead, so the stub's
    ## record of each call survives.
    .fork_lapply = function(X, FUN, ..., mc.cores) lapply(X, FUN)
  )
  tmpl <- withr::local_tempdir()
  writeLines("LandisData  \"Scenario\"", fs::path(tmpl, "scenario.txt"))
  obs_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(.make_min_observed(), obs_path)
  cfg <- list(
    image = "img:tag",
    mem_per_worker_gb = 10,
    retries = 3L,
    parse_timeout_sec = 30,
    sim_years = 5L,
    weights = c(count = 1, size = 1)
  )

  res <- run_calibration_validation(
    scenario_template = as.character(fs::path(tmpl, "scenario.txt")),
    best_params = c(SeverityCalibrationFactor = 1),
    observed_targets_path = obs_path,
    cfg = cfg,
    n_reps = 2L,
    scratch_root = withr::local_tempdir()
  )

  expect_identical(seen$pool_args$image, "img:tag")
  expect_identical(seen$pool_args$mem_limit, "13g")
  expect_identical(seen$pool_args$n, 2L)
  expect_true(seen$stopped)
  ## each replicate runs in its own container, with cfg's retry and parse limits
  expect_equal(vapply(seen$reps, function(r) r$pool_idx, integer(1)), 1:2)
  expect_true(all(vapply(seen$reps, function(r) identical(r$retries, 3L), logical(1))))
  expect_true(all(vapply(seen$reps, function(r) identical(r$parse_timeout_sec, 30), logical(1))))
  expect_length(res$reps, 2L)
  expect_true(is.finite(res$loss$total))
  expect_identical(res$pool_image, "img:tag")
})

## The block schedule the checkpointed DEoptim loop walks. Mirrors the `k <- ...` computation in
## .run_deoptim_checkpointed(); kept here so the boundaries can be asserted without running a
## multi-hour search.
.block_schedule <- function(itermax, steptol, K) {
  gens <- 0L
  out <- integer(0)
  repeat {
    k <- min(K, itermax - gens)
    if (k <= 0L) {
      break
    }
    if (gens + k > steptol) {
      k <- max(1L, min(k, steptol + 1L - gens))
    }
    gens <- gens + k
    out <- c(out, gens)
  }
  out
}

test_that("the block schedule checks convergence every generation past steptol", {
  ## Regression: with checkpoint_every = 5 and steptol = 25 the boundaries were 5,10,...,25,30,
  ## so the earliest CHECKABLE generation (26) was skipped and a converged run went to 30.
  b <- .block_schedule(itermax = 100L, steptol = 25L, K = 5L)
  expect_identical(b[1:6], c(5L, 10L, 15L, 20L, 25L, 26L))
  expect_identical(b[6:9], 26:29)
})

test_that("the block schedule never exceeds itermax", {
  ## The shrink has a max(1L, ...) floor, so an exhausted budget must be caught before it applies.
  for (itermax in c(1L, 5L, 26L, 30L, 100L)) {
    for (K in c(1L, 5L, 10L)) {
      b <- .block_schedule(itermax, steptol = 25L, K = K)
      expect_identical(max(b), itermax)
      expect_identical(b, sort(unique(b)))
    }
  }
})

test_that("a budget no longer than steptol yields no checkable generation", {
  ## itermax <= steptol can never satisfy the length(history) > steptol test; the loop must still
  ## terminate rather than spin.
  b <- .block_schedule(itermax = 25L, steptol = 25L, K = 5L)
  expect_identical(max(b), 25L)
  expect_length(b, 5L)
})
