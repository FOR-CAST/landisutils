test_that(".stop_calibration_cluster() stops healthy pools when one worker is unreachable", {
  skip_on_cran()
  ## The regression: teardown used one cluster-wide `clusterCall()`, which is all-or-nothing, so a
  ## single unreachable worker left EVERY container running. Breaking one connection must still
  ## leave the healthy worker torn down.
  local_mocked_bindings(.worker_pool_stop = function() TRUE)

  cl <- parallel::makePSOCKcluster(2L)
  on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  close(cl[[2L]]$con)

  res <- suppressWarnings(.stop_calibration_cluster(list(cl = cl)))

  expect_equal(res$stopped, 1L)
  expect_equal(res$failed, 1L)
})

test_that(".stop_calibration_cluster() warns rather than orphaning silently", {
  skip_on_cran()
  cl <- parallel::makePSOCKcluster(2L)
  on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  close(cl[[1L]]$con)
  close(cl[[2L]]$con)

  expect_snapshot(invisible(.stop_calibration_cluster(list(cl = cl))))
})

test_that(".stop_calibration_cluster() tolerates a NULL cluster", {
  expect_null(.stop_calibration_cluster(NULL))
})

test_that(".verify_worker_pools() aborts, naming the hosts, when workers have no container", {
  skip_on_cran()
  ## The regression this guards: `clusterCall(cl, .worker_pool_start)` reports only hard errors, so
  ## containers that started and then died left the fleet silently short. A 90-worker fleet came up
  ## with 56 and the search ran degraded for days, because DEoptim scores a failed trial as a
  ## penalty rather than an error.
  cl <- parallel::makePSOCKcluster(2L)
  on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  ## Mark ONE worker unhealthy. The flag has to live on the worker: the probe closure is serialised
  ## per call, so a counter in this frame would never see the worker's increment.
  parallel::clusterCall(cl[1], function() Sys.setenv(FAKE_POOL_RUNNING = "true"))
  parallel::clusterCall(cl[2], function() Sys.setenv(FAKE_POOL_RUNNING = "false"))
  local_mocked_bindings(.worker_pool_probe = function() {
    list(
      host = "hostA",
      container = "landis-cal-fake",
      running = identical(Sys.getenv("FAKE_POOL_RUNNING"), "true")
    )
  })

  expect_error(.verify_worker_pools(cl, heal = FALSE), "1 of 2 calibration worker")
  expect_error(.verify_worker_pools(cl, heal = FALSE), "hostA=1")
})

test_that(".verify_worker_pools() heals a restartable worker instead of aborting", {
  skip_on_cran()
  cl <- parallel::makePSOCKcluster(2L)
  on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  parallel::clusterCall(cl[1], function() Sys.setenv(FAKE_POOL_RUNNING = "true"))
  parallel::clusterCall(cl[2], function() Sys.setenv(FAKE_POOL_RUNNING = "false"))
  local_mocked_bindings(
    .worker_pool_probe = function() {
      list(
        host = "hostA",
        container = "landis-cal-fake",
        running = identical(Sys.getenv("FAKE_POOL_RUNNING"), "true")
      )
    },
    .worker_pool_heal = function() {
      Sys.setenv(FAKE_POOL_RUNNING = "true")
      TRUE
    }
  )

  expect_no_error(suppressMessages(.verify_worker_pools(cl)))
})

test_that(".verify_worker_pools() passes a fully healthy fleet", {
  skip_on_cran()
  cl <- parallel::makePSOCKcluster(2L)
  on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  local_mocked_bindings(.worker_pool_probe = function() {
    list(host = "hostA", container = "landis-cal-fake", running = TRUE)
  })

  res <- expect_no_error(suppressMessages(.verify_worker_pools(cl)))
  expect_length(res, 2L)
})

## Helper: drive .start_calibration_cluster() as far as the fleet-sizing warning, then stop before
## any cluster is opened. The capacity probe is mocked so the cap is decided by `nodes` alone.
local_fleet_sizing <- function(ram = 4000, cores = 512, .local_envir = parent.frame()) {
  testthat::local_mocked_bindings(
    .probe_node_capacity = function(hosts, rscript, outfile = nullfile()) {
      list(
        ram = stats::setNames(rep(ram, length(hosts)), hosts),
        cores = stats::setNames(rep(cores, length(hosts)), hosts)
      )
    },
    .psock_cluster = function(...) stop("STOP_BEFORE_CLUSTER", call. = FALSE),
    .env = .local_envir
  )
}

size_fleet <- function(nodes, max_workers) {
  suppressMessages(try(
    .start_calibration_cluster(
      nodes = nodes,
      max_workers = max_workers,
      image = "img",
      scratch_root = tempdir(),
      cpu_limit = 1,
      mem_limit = "16g",
      mem_fraction = 0.9,
      pull = FALSE,
      name_prefix = "test",
      start_pools = FALSE
    ),
    silent = TRUE
  ))
}

test_that(".start_calibration_cluster() warns when the fleet is smaller than NP", {
  local_fleet_sizing()
  expect_warning(size_fleet(c(hostA = 10L), max_workers = 20L), "2 evaluation wave")
  expect_warning(size_fleet(c(hostA = 10L), max_workers = 20L), "10 worker\\(s\\) against NP = 20")
})

test_that(".start_calibration_cluster() flags the expensive one-short-of-NP case", {
  local_fleet_sizing()
  ## The regression: 89 workers against NP = 90 doubled every generation while 88 of them sat idle
  ## in the second wave. The cost is a step function, so ONE missing container is not a 1/90 loss.
  expect_warning(size_fleet(c(hostA = 19L), max_workers = 20L), "2 evaluation wave")
  expect_warning(size_fleet(c(hostA = 19L), max_workers = 20L), "18 worker\\(s\\) idle")
})

test_that(".start_calibration_cluster() is silent when the fleet meets NP", {
  local_fleet_sizing()
  ## Trimming DOWN to NP is the normal path and must not warn.
  expect_no_warning(size_fleet(c(hostA = 20L), max_workers = 20L))
  expect_no_warning(size_fleet(c(hostA = 30L), max_workers = 20L))
})

test_that(".start_calibration_cluster() reports the per-host split in the shortfall warning", {
  local_fleet_sizing()
  expect_warning(size_fleet(c(hostA = 6L, hostB = 4L), max_workers = 20L), "hostA=6, hostB=4")
})

test_that(".start_calibration_cluster() returns NULL when no nodes are configured", {
  expect_null(.start_calibration_cluster(
    nodes = NULL,
    max_workers = 4L,
    image = "img",
    scratch_root = tempdir(),
    cpu_limit = 1,
    mem_limit = "16g",
    mem_fraction = 0.9,
    pull = FALSE,
    name_prefix = "test"
  ))
})

## The messages .start_calibration_cluster() emits while sizing the fleet, stopping before any cluster
## is opened (local_fleet_sizing() makes .psock_cluster() stop).
fleet_messages <- function(nodes, max_workers) {
  capture_messages(try(
    .start_calibration_cluster(
      nodes = nodes,
      max_workers = max_workers,
      image = "img",
      scratch_root = tempdir(),
      cpu_limit = 1,
      mem_limit = "16g",
      mem_fraction = 0.9,
      pull = FALSE,
      name_prefix = "test",
      start_pools = FALSE
    ),
    silent = TRUE
  ))
}

test_that(".start_calibration_cluster() names the resource that capped a host", {
  local_fleet_sizing(ram = 40, cores = 512)
  ## floor(40 GiB x 0.9 / 16 GiB) = 2 containers fit
  expect_match(
    fleet_messages(c(hostA = 10L), max_workers = 2L),
    "capping hostA 10 -> 2 worker\\(s\\) \\(40 GiB avail x 0.9 / 16 GiB limit\\)",
    all = FALSE
  )
})

test_that(".start_calibration_cluster() caps a host by its physical cores", {
  local_fleet_sizing(ram = 4000, cores = 4)
  ## floor(4 cores x 0.85) = 3 workers can run at once
  expect_match(
    fleet_messages(c(hostA = 10L), max_workers = 3L),
    "capping hostA 10 -> 3 worker\\(s\\) \\(4 physical core\\(s\\) x 0.85 / 1\\)",
    all = FALSE
  )
})

test_that(".start_calibration_cluster() refuses a fleet trimmed to nothing", {
  local_fleet_sizing()
  expect_error(
    suppressMessages(.start_calibration_cluster(
      nodes = c(hostA = 2L),
      max_workers = 0L,
      image = "img",
      scratch_root = tempdir(),
      cpu_limit = 1,
      mem_limit = "16g",
      mem_fraction = 0.9,
      pull = FALSE,
      name_prefix = "test",
      start_pools = FALSE
    )),
    "no calibration workers left"
  )
})

## Stand in for the cluster the fleet is started on: capacity is ample, .psock_cluster() returns one
## list element per worker, and the parallel calls are recorded rather than sent. `loadable` is what
## each worker's requireNamespace("landisutils") answers.
local_fake_fleet <- function(loadable = TRUE, .local_envir = parent.frame()) {
  rec <- new.env(parent = emptyenv())
  rec$stopped <- FALSE
  rec$evalq <- character(0)
  rec$calls <- list()
  testthat::local_mocked_bindings(
    .probe_node_capacity = function(hosts, rscript, outfile = nullfile()) {
      list(
        ram = stats::setNames(rep(4000, length(hosts)), hosts),
        cores = stats::setNames(rep(512, length(hosts)), hosts)
      )
    },
    .psock_cluster = function(hosts, rscript) {
      rec$hosts <- hosts
      as.list(hosts)
    },
    .verify_node_images = function(cl, image) {
      rec$image <- image
      "repo@sha256:0123456789abcdef0123456789abcdef"
    },
    .verify_worker_pools = function(cl, heal = TRUE) {
      rec$verified <- length(cl)
      invisible(NULL)
    },
    .env = .local_envir
  )
  testthat::local_mocked_bindings(
    clusterEvalQ = function(cl, expr) {
      e <- paste(deparse(substitute(expr)), collapse = " ")
      rec$evalq <- c(rec$evalq, e)
      if (grepl("requireNamespace", e, fixed = TRUE)) as.list(rep_len(loadable, length(cl)))
    },
    clusterCall = function(cl, fun, ...) {
      rec$calls[[length(rec$calls) + 1L]] <- list(fun = fun, args = list(...))
      lapply(cl, function(x) NULL)
    },
    stopCluster = function(cl) {
      rec$stopped <- TRUE
      invisible(NULL)
    },
    .package = "parallel",
    .env = .local_envir
  )
  rec
}

start_fake_fleet <- function(start_pools = TRUE) {
  .start_calibration_cluster(
    nodes = c(hostA = 2L, hostB = 1L),
    max_workers = 3L,
    image = "img:tag",
    scratch_root = "/scratch/landis",
    cpu_limit = 2,
    mem_limit = "16g",
    mem_fraction = 0.9,
    pull = FALSE,
    name_prefix = "landis-cal-1",
    start_pools = start_pools
  )
}

test_that(".start_calibration_cluster() checks the image, then starts one container per worker", {
  rec <- local_fake_fleet()
  msgs <- capture_messages(mc <- start_fake_fleet())

  expect_identical(rec$hosts, c("hostA", "hostA", "hostB"))
  expect_identical(mc$nodes, c(hostA = 2L, hostB = 1L))
  expect_identical(mc$total, 3L)
  expect_length(mc$cl, 3L)
  expect_true(any(grepl("library(landisutils)", rec$evalq, fixed = TRUE)))
  expect_identical(rec$image, "img:tag")
  expect_match(msgs, "image digest repo@sha256:0123456789abcd on all hosts", all = FALSE)
  ## each worker starts its own pool from the function object, with the configured settings
  expect_length(rec$calls, 1L)
  expect_identical(rec$calls[[1L]]$fun, .worker_pool_start)
  expect_identical(
    rec$calls[[1L]]$args,
    list(
      image = "img:tag",
      scratch_root = "/scratch/landis",
      cpu_limit = 2,
      mem_limit = "16g",
      pull = FALSE,
      name_prefix = "landis-cal-1"
    )
  )
  expect_identical(rec$verified, 3L)
  ## a fleet that came up is handed to the caller, not stopped
  expect_false(rec$stopped)
})

test_that(".start_calibration_cluster() starts no pools when the simulator needs none", {
  rec <- local_fake_fleet()
  mc <- suppressMessages(start_fake_fleet(start_pools = FALSE))
  expect_identical(mc$total, 3L)
  expect_null(rec$image)
  expect_length(rec$calls, 0L)
})

test_that(".start_calibration_cluster() stops the cluster when a worker cannot load landisutils", {
  rec <- local_fake_fleet(loadable = c(TRUE, FALSE, TRUE))
  expect_error(
    suppressMessages(start_fake_fleet()),
    "landisutils is not loadable on 1 of 3 worker\\(s\\)"
  )
  expect_true(rec$stopped)
  expect_length(rec$calls, 0L)
})

test_that(".verify_worker_pools() counts a worker it cannot probe as one without a container", {
  local_mocked_bindings(
    clusterCall = function(cl, fun, ...) stop("worker connection lost"),
    .package = "parallel"
  )
  expect_error(
    suppressMessages(.verify_worker_pools(as.list(1:2))),
    "2 of 2 calibration worker\\(s\\) .*\\(by host: NA=2\\)"
  )
})

test_that("a host whose capacity could not be read keeps its requested workers", {
  nodes <- c(hostA = 10L, hostB = 10L)
  expect_identical(.cap_nodes_by_cpu(nodes, c(hostA = 4, hostB = NA)), c(hostA = 3L, hostB = 10L))
  expect_identical(
    .cap_nodes_by_ram(nodes, c(hostA = 40, hostB = NA), mem_per_container = 16, mem_fraction = 0.9),
    c(hostA = 2L, hostB = 10L)
  )
})

test_that(".trim_nodes_to_max() trims from the last host and drops hosts trimmed to zero", {
  expect_identical(.trim_nodes_to_max(c(hostA = 5L, hostB = 5L), 8L), c(hostA = 5L, hostB = 3L))
  expect_identical(.trim_nodes_to_max(c(hostA = 5L, hostB = 2L), 4L), c(hostA = 4L))
  expect_identical(.trim_nodes_to_max(c(hostA = 5L), Inf), c(hostA = 5L))
})

## ---- pure helpers -------------------------------------------------------------------------------

test_that(".parse_nodes() gives a named integer count of workers per host", {
  expect_null(.parse_nodes(NULL))
  expect_null(.parse_nodes(integer(0)))
  expect_identical(.parse_nodes(c(hostA = 2, hostB = 3)), c(hostA = 2L, hostB = 3L))
})

test_that(".parse_nodes() refuses unnamed hosts and counts below one", {
  expect_error(.parse_nodes(c(2, 3)), "must be a NAMED vector")
  expect_error(.parse_nodes(stats::setNames(c(2, 3), c("hostA", ""))), "must be a NAMED vector")
  expect_error(.parse_nodes(c(hostA = 0)), "must all be >= 1")
  expect_error(.parse_nodes(c(hostA = NA)), "must all be >= 1")
})

test_that(".localise_hosts() rewrites this machine to localhost, by short or full name", {
  hosts <- c("hostA", "hostA.example.org", "hostB", "hostB.example.org")
  expected <- c("localhost", "localhost", "hostB", "hostB.example.org")
  expect_identical(.localise_hosts(hosts, me = "hostA.example.org"), expected)
  expect_identical(.localise_hosts(hosts, me = "hostA"), expected)
})

test_that(".renv_project() names the project only when it holds renv/activate.R", {
  proj <- withr::local_tempdir()
  withr::local_envvar(RENV_PROJECT = proj)
  expect_identical(.renv_project(), "")
  fs::dir_create(fs::path(proj, "renv"))
  fs::file_create(fs::path(proj, "renv", "activate.R"))
  expect_identical(.renv_project(), proj)
  withr::local_envvar(RENV_PROJECT = "")
  expect_identical(.renv_project(), "")
})

## ---- worker-side pool helpers -------------------------------------------------------------------

## Set (or, with NULL, clear) this process's worker pool, restoring what was there on exit.
local_worker_pool <- function(pool = NULL, .local_envir = parent.frame()) {
  old <- get0(".worker_pool", envir = .worker_pool_env, inherits = FALSE)
  set <- function(p) {
    if (is.null(p)) {
      if (exists(".worker_pool", envir = .worker_pool_env, inherits = FALSE)) {
        rm(".worker_pool", envir = .worker_pool_env)
      }
    } else {
      assign(".worker_pool", p, envir = .worker_pool_env)
    }
  }
  set(pool)
  withr::defer(set(old), envir = .local_envir)
  invisible(pool)
}

## `fn` with `system2()` and `Sys.info()` answering as `system2`/`nodename` say, so code that asks
## the docker CLI runs unchanged in this process without Docker. The replacements sit between the
## function and its enclosing environment.
with_fake_host <- function(fn, system2, nodename = "hostA") {
  environment(fn) <- list2env(
    list(system2 = system2, Sys.info = function() c(nodename = nodename)),
    parent = environment(fn)
  )
  fn
}

test_that(".resolve_pool() prefers this worker's own pool, then the shared pool and its index", {
  local_worker_pool(NULL)
  withr::local_envvar(LANDIS_POOL_CONTAINER_IDX = "3")
  shared <- structure(list(names = c("s1", "s2", "s3")), class = "landis_pool")
  expect_identical(.resolve_pool(NULL), list(pool = NULL, idx = NULL))
  expect_identical(.resolve_pool(shared), list(pool = shared, idx = 3L))
  own <- list(names = "w1")
  local_worker_pool(own)
  expect_identical(.resolve_pool(shared), list(pool = own, idx = 1L))
})

test_that(".worker_pool_start() creates the scratch root and keeps a one-container pool", {
  local_worker_pool(NULL)
  seen <- NULL
  local_mocked_bindings(landis_pool_start = function(...) {
    seen <<- list(...)
    structure(list(names = "landis-cal-1-c1"), class = "landis_pool")
  })
  scratch <- fs::path(withr::local_tempdir(), "node-local", "scratch")
  out <- withVisible(.worker_pool_start(
    image = "img:tag",
    scratch_root = scratch,
    cpu_limit = 2,
    mem_limit = "13g",
    pull = FALSE,
    name_prefix = "landis-cal-1"
  ))
  expect_false(out$visible)
  expect_identical(out$value, "landis-cal-1-c1")
  expect_true(fs::dir_exists(scratch))
  expect_identical(
    seen,
    list(
      n = 1L,
      image = "img:tag",
      scratch_root = scratch,
      cpu_limit = 2,
      mem_limit = "13g",
      pull = FALSE,
      name_prefix = "landis-cal-1"
    )
  )
  expect_identical(.resolve_pool(NULL)$pool$names, "landis-cal-1-c1")
})

test_that(".worker_pool_stop() stops this worker's pool once and forgets it, even if that fails", {
  local_worker_pool(NULL)
  stopped <- 0L
  local_mocked_bindings(landis_pool_stop = function(pool, ...) {
    stopped <<- stopped + 1L
    stop("daemon gone")
  })
  ## nothing was started: nothing to stop
  expect_null(.worker_pool_stop())
  expect_identical(stopped, 0L)

  local_worker_pool(list(names = "c1"))
  expect_null(.worker_pool_stop())
  expect_identical(stopped, 1L)
  expect_null(.resolve_pool(NULL)$pool)
})

test_that(".worker_pool_heal() restarts this worker's container and reports whether it could", {
  local_worker_pool(NULL)
  expect_false(.worker_pool_heal())

  seen <- NULL
  local_mocked_bindings(landis_pool_restart_one = function(pool, idx) {
    seen <<- list(names = pool$names, idx = idx)
    invisible(pool)
  })
  local_worker_pool(list(names = "c1"))
  expect_true(.worker_pool_heal())
  expect_identical(seen, list(names = "c1", idx = 1L))

  local_mocked_bindings(landis_pool_restart_one = function(pool, idx) stop("no room"))
  expect_false(.worker_pool_heal())
})

test_that(".worker_pool_probe() asks docker whether this worker's container is running", {
  local_worker_pool(NULL)
  calls <- list()
  answer <- "true"
  probe <- with_fake_host(.worker_pool_probe, function(command, args, ...) {
    calls[[length(calls) + 1L]] <<- c(command, args)
    answer
  })

  none <- probe()
  expect_identical(none, list(host = "hostA", container = NA_character_, running = FALSE))
  local_worker_pool(list(names = character(0)))
  expect_false(probe()$running)
  expect_length(calls, 0L)

  local_worker_pool(list(names = "landis-cal-1-c1"))
  expect_identical(probe(), list(host = "hostA", container = "landis-cal-1-c1", running = TRUE))
  ## the Go template is quoted, so the shell hands it to docker as one word
  expect_identical(
    calls[[1L]],
    c("docker", "inspect", "--format", shQuote("{{.State.Running}}"), shQuote("landis-cal-1-c1"))
  )
  answer <- "false"
  expect_false(probe()$running)
  ## a container started with --rm is removed when it dies, and docker prints nothing
  answer <- character(0)
  expect_false(probe()$running)
})

## ---- cluster-side checks, run in this process ---------------------------------------------------

## parallel::clusterCall() run in this process, one call per element of `hosts`: the shipped
## closure runs with `docker(host, args)` answering for system2() and the host's own nodename.
local_fake_workers <- function(hosts, docker, .local_envir = parent.frame()) {
  testthat::local_mocked_bindings(
    clusterCall = function(cl, fun, ...) {
      lapply(seq_along(cl), function(i) {
        h <- hosts[[i]]
        f <- with_fake_host(fun, function(command, args, ...) docker(h, c(command, args)), h)
        f(...)
      })
    },
    .package = "parallel",
    .env = .local_envir
  )
}

test_that(".verify_node_images() returns the one digest every host holds", {
  seen <- list()
  local_fake_workers(c("hostA", "hostB"), function(host, args) {
    seen[[length(seen) + 1L]] <<- args
    "repo@sha256:aaa"
  })
  expect_identical(.verify_node_images(as.list(1:2), "img:tag"), "repo@sha256:aaa")
  expect_length(seen, 2L)
  expect_identical(
    seen[[1L]],
    c(
      "docker",
      "image",
      "inspect",
      "--format",
      shQuote("{{index .RepoDigests 0}}"),
      shQuote("img:tag")
    )
  )
})

test_that(".verify_node_images() names the hosts that lack the image", {
  local_fake_workers(c("hostA", "hostB", "hostB"), function(host, args) {
    if (host == "hostA") "repo@sha256:aaa" else character(0)
  })
  expect_error(
    .verify_node_images(as.list(1:3), "img:tag"),
    "'img:tag' is missing on: hostB\\. Pull it there"
  )
})

test_that(".verify_node_images() refuses hosts holding different builds under one tag", {
  local_fake_workers(c("hostA", "hostB"), function(host, args) {
    paste0("repo@sha256:", if (host == "hostA") "aaa" else "bbb")
  })
  expect_error(
    .verify_node_images(as.list(1:2), "img:tag"),
    "resolves to 2 different digests .*hostA=repo@sha256:aaa; hostB=repo@sha256:bbb"
  )
})

test_that(".verify_node_images() checks nothing when no image is configured", {
  expect_identical(.verify_node_images(list(), NULL), NA_character_)
  expect_identical(.verify_node_images(list(), ""), NA_character_)
})

test_that(".probe_node_capacity() reports RAM and PHYSICAL cores, keyed as the caller named them", {
  ## /proc as each host would show it. hostA has 2 cores with 2 threads each; hostB lists no
  ## physical ids (as on some VMs), so its logical count stands; hostC cannot be read.
  proc <- list(
    hostA = list(
      meminfo = c("MemTotal:       33554432 kB", "MemAvailable:   16777216 kB"),
      cpuinfo = c(
        "processor\t: 0",
        "physical id\t: 0",
        "core id\t\t: 0",
        "processor\t: 1",
        "physical id\t: 0",
        "core id\t\t: 0",
        "processor\t: 2",
        "physical id\t: 0",
        "core id\t\t: 1",
        "processor\t: 3",
        "physical id\t: 0",
        "core id\t\t: 1"
      )
    ),
    hostB = list(
      meminfo = "MemTotal:       33554432 kB",
      cpuinfo = c("processor\t: 0", "processor\t: 1", "processor\t: 2")
    )
  )
  stopped <- FALSE
  local_mocked_bindings(.psock_cluster = function(hosts, rscript) as.list(hosts))
  local_mocked_bindings(
    clusterEvalQ = function(cl, expr) {
      e <- substitute(expr)
      lapply(cl, function(h) {
        read <- function(con, ...) {
          p <- proc[[h]]
          if (is.null(p)) {
            stop("cannot open file '", con, "'")
          }
          if (grepl("meminfo", con)) p$meminfo else p$cpuinfo
        }
        eval(
          e,
          list2env(
            list(readLines = read, Sys.info = function() c(nodename = paste0(h, ".example.org"))),
            parent = globalenv()
          )
        )
      })
    },
    stopCluster = function(cl) {
      stopped <<- TRUE
      invisible(NULL)
    },
    .package = "parallel"
  )

  cap <- .probe_node_capacity(c("hostA", "hostA", "hostB", "hostC"), rscript = "Rscript")

  expect_identical(cap$ram, c(hostA = 16, hostB = 32, hostC = NA))
  expect_identical(cap$cores, c(hostA = 2, hostB = 3, hostC = NA))
  expect_true(stopped)
})

## ---- opening the PSOCK cluster ------------------------------------------------------------------

test_that(".psock_cluster() activates the renv project on workers rather than shipping .libPaths()", {
  skip_if_not_installed("parallelly")
  seen <- NULL
  local_mocked_bindings(
    makeClusterPSOCK = function(...) {
      seen <<- list(...)
      "a cluster"
    },
    .package = "parallelly"
  )
  me <- as.character(Sys.info()[["nodename"]])
  out <- .psock_cluster(
    c(me, "hostB"),
    rscript = "/opt/R/bin/Rscript",
    libs = "/lib/a",
    project = "/srv/my \"proj\""
  )
  expect_identical(out, "a cluster")
  ## this machine is reached directly, not over SSH to itself
  expect_identical(seen[[1L]], c("localhost", "hostB"))
  expect_identical(seen$rscript, "/opt/R/bin/Rscript")
  expect_true(seen$revtunnel)
  expect_identical(
    seen$rscript_startup,
    "setwd(\"/srv/my \\\"proj\\\"\"); source(\"renv/activate.R\")"
  )
  expect_null(seen$rscript_libs)
})

test_that(".psock_cluster() sets the workers' library path when there is no renv project", {
  skip_if_not_installed("parallelly")
  seen <- NULL
  local_mocked_bindings(
    makeClusterPSOCK = function(...) {
      seen <<- list(...)
      "a cluster"
    },
    .package = "parallelly"
  )
  .psock_cluster("hostB", rscript = "Rscript", libs = c("/lib/a", "/lib/b"), project = "")
  expect_identical(seen$rscript_libs, c("/lib/a", "/lib/b"))
  expect_null(seen$rscript_startup)
})

test_that(".psock_cluster() names the hosts it could not reach", {
  skip_if_not_installed("parallelly")
  local_mocked_bindings(
    makeClusterPSOCK = function(...) stop("Connection refused"),
    .package = "parallelly"
  )
  expect_error(
    .psock_cluster(c("hostB", "hostB", "hostC"), rscript = "Rscript", project = ""),
    "could not open a PSOCK connection to \\[hostB, hostC\\]: Connection refused"
  )
})
