#' Resolve a replicate's dependency files against its own scenario directory
#'
#' Exported because [tar_landis()] emits a target command that calls it, and
#' generated code cannot reach an unexported name without `:::`. Not part of the
#' user-facing API.
#'
#' A file inside another directory beside `scenario_dir` (a sibling under the
#' same parent) belongs to another scenario and is not staged. Every other file
#' -- under `scenario_dir`, directly in its parent, or outside the parent -- is
#' staged, one per basename, with files under `scenario_dir` first. Inputs that
#' several scenarios share must therefore not sit in a sibling directory.
#'
#' @param deps List of upstream target values; character elements are treated as
#'   file paths.
#' @param scenario_dir Character. The replicate's scenario directory.
#'
#' @return Character vector of files to stage, one per basename. When `deps`
#'   holds files of other scenarios, they are attached, in `deps` order, as the
#'   attribute `"foreign"`, which [landis_rep_is_current()] uses to recognise a
#'   replicate staged by landisutils 0.0.168 or earlier.
#' @keywords internal
#' @export
##
## `deps` is whatever the caller listed, and when a pattern maps over the
## scenario dir but NOT over the dependency target, every branch receives ALL
## branches' files. Up to 0.0.168 every branch staged one copy of each basename
## found in ANY scenario, its own first, and hashed them: a no-wind scenario
## carried another scenario's wind config, and adding a scenario to the fleet
## changed the input hash of every finished replicate of the others. Files of
## other scenarios are now left out, and own files still win the basename
## dedup over shared ones.
##
## That prioritisation compares paths, and the comparison has to be
## like-for-like: `scenario_dir` is resolved with `path_real()`, so the
## dependency files must be too. `path_abs()` alone keeps the symlinked
## spelling, and a project that reaches its LANDIS-II tree through a symlink
## (`LANDIS-II -> /mnt/projects/...`) then never matched the prefix. The
## prioritisation silently became a no-op and every branch staged the
## FIRST-listed branch's inputs -- so a multi-batch run produced byte-identical
## outputs from different landscapes, with each branch's own correct inputs
## still sitting unused on disk. Single-branch runs cannot surface it.
landis_dep_files <- function(deps, scenario_dir) {
  files <- Filter(is.character, deps) |> unlist()
  if (is.null(files) || !length(files)) {
    return(character(0))
  }
  files <- files |> fs::path_abs() |> unique()
  files <- files[fs::file_exists(files)]
  if (!length(files)) {
    return(character(0))
  }
  files <- as.character(fs::path_real(files))
  sd_real <- as.character(fs::path_real(scenario_dir))
  ## Trailing "/" so startsWith() matches only files *under* scenario_dir, not a
  ## sibling sharing its prefix (phase_2_ICH_fire/ vs phase_2_ICH/).
  own <- startsWith(files, paste0(sd_real, "/"))
  ## In a sibling directory: under the parent, with a "/" after the next path component.
  parent <- paste0(fs::path_dir(sd_real), "/")
  foreign <- !own &
    startsWith(files, parent) &
    grepl("/", substring(files, nchar(parent) + 1L), fixed = TRUE)
  staged <- c(files[own], files[!own & !foreign])
  staged <- staged[!duplicated(basename(staged))]
  if (any(foreign)) {
    attr(staged, "foreign") <- unique(files[foreign])
  }
  staged
}

## LANDIS-II execution helpers (local and Docker) --------------------------------------------------

#' Host CPU and RAM identification (cross-platform)
#'
#' Identifies the CPU model, logical core count, and total RAM of the machine
#' running the current R process. Each field falls back to `NA` if it can't be
#' determined.
#'
#' Implementation by platform:
#'
#' * **Linux**: reads `/proc/cpuinfo` (`model name`) and `/proc/meminfo`
#'   (`MemTotal`).
#' * **macOS** (`Darwin`): `sysctl -n machdep.cpu.brand_string` for the CPU
#'   model, `sysctl -n hw.memsize` for RAM.
#' * **Windows**: `PROCESSOR_IDENTIFIER` environment variable for the CPU
#'   model, `wmic ComputerSystem get TotalPhysicalMemory` for RAM.
#' * Logical core count uses [parallel::detectCores()] on every platform.
#'
#' Used by [landis_run_docker()] and [landis_run_local()] to append host
#' context to each rep's resource log so downstream provenance tooling can
#' identify what host produced any given replicate's outputs.
#'
#' @returns A list with elements `model` (character), `n_logical` (integer),
#'   and `ram_bytes` (numeric).
#'
#' @family LANDIS-II execution helpers
#' @export
host_cpu_info <- function() {
  os <- Sys.info()[["sysname"]]
  ## Logical cores: parallel::detectCores() is cross-platform (base R).
  n_logical <- tryCatch(as.integer(parallel::detectCores(logical = TRUE)), error = function(e) {
    NA_integer_
  })
  model <- NA_character_
  ram_bytes <- NA_real_

  if (identical(os, "Linux")) {
    if (file.exists("/proc/cpuinfo")) {
      cpu_lines <- readLines("/proc/cpuinfo", warn = FALSE)
      ml <- grep("^model name\\s*:", cpu_lines, value = TRUE)[1L]
      if (!is.na(ml)) {
        model <- trimws(sub("^model name\\s*:\\s*", "", ml))
      }
    }
    if (file.exists("/proc/meminfo")) {
      mem_lines <- readLines("/proc/meminfo", warn = FALSE)
      mt <- grep("^MemTotal:", mem_lines, value = TRUE)[1L]
      if (!is.na(mt)) {
        ## /proc/meminfo reports kB but the unit is actually KiB (Linux convention).
        ram_bytes <- as.numeric(sub(".*?([0-9]+).*", "\\1", mt)) * 1024
      }
    }
    ## Coverage is measured on Linux only, so the macOS and Windows branches cannot count.
    # nocov start
  } else if (identical(os, "Darwin")) {
    model <- tryCatch(
      trimws(system2("sysctl", c("-n", "machdep.cpu.brand_string"), stdout = TRUE, stderr = FALSE)[
        1L
      ]),
      error = function(e) NA_character_
    )
    ram_bytes <- tryCatch(
      as.numeric(system2("sysctl", c("-n", "hw.memsize"), stdout = TRUE, stderr = FALSE)[1L]),
      error = function(e) NA_real_
    )
  } else if (identical(os, "Windows")) {
    ## PROCESSOR_IDENTIFIER is always set on Windows; e.g. "AMD64 Family 23 Model 113 Stepping 0, AuthenticAMD".
    ## It's not a friendly brand name but is reliable. WMIC's "cpu get name"
    ## is the friendly form but `wmic` is deprecated/removed on Windows 11/Server 2025.
    pi <- Sys.getenv("PROCESSOR_IDENTIFIER", unset = "")
    if (nzchar(pi)) {
      model <- pi
    }
    ram_bytes <- tryCatch(
      {
        out <- system2(
          "wmic",
          c("ComputerSystem", "get", "TotalPhysicalMemory", "/value"),
          stdout = TRUE,
          stderr = FALSE
        )
        m <- regmatches(out, regexpr("[0-9]+", out, perl = TRUE))
        if (length(m)) as.numeric(m[1L]) else NA_real_
      },
      error = function(e) NA_real_
    )
  }
  # nocov end

  list(model = model, n_logical = n_logical, ram_bytes = ram_bytes)
}

#' Read per-rep resource logs written by `landis_run_docker()` / `landis_run_local()`
#'
#' Discovers all `docker_resources.log` and `local_resources.log` files under
#' `run_dir` (typically a scenario directory containing per-rep subdirectories)
#' and returns one row per rep with every key-value pair the run helpers wrote.
#' Always includes `elapsed_sec` and `peak_mem_bytes`; rows from runs produced
#' by landisutils >= 0.0.22 additionally include `host_cpu_model`,
#' `host_cpu_cores`, and `host_ram_bytes`. Older logs return `NA` for missing
#' fields.
#'
#' Used by per-scenario report templates to surface run-time / memory / host
#' statistics in build-provenance appendices.
#'
#' @param run_dir Character. Scenario directory to search (recursively) for
#'   resource logs. Returns an empty data.frame when `run_dir` does not exist
#'   or contains no logs.
#'
#' @returns A `data.frame` with columns `replicate, source` (one of `"docker"`
#'   or `"local"`), and one numeric or character column per recorded key.
#'
#' @family LANDIS-II execution helpers
#' @export
read_landis_resource_logs <- function(run_dir) {
  empty <- data.frame(
    replicate = character(0),
    source = character(0),
    elapsed_sec = numeric(0),
    peak_mem_bytes = numeric(0),
    host_cpu_model = character(0),
    host_cpu_cores = integer(0),
    host_ram_bytes = numeric(0)
  )
  if (!dir.exists(run_dir)) {
    return(empty)
  }
  logs <- list.files(
    run_dir,
    pattern = "^(docker|local)_resources\\.log$",
    recursive = TRUE,
    full.names = TRUE
  )
  if (length(logs) == 0L) {
    return(empty)
  }
  parse_one <- function(path) {
    lines <- readLines(path, warn = FALSE)
    ## Numeric "key: value" lines.
    num_m <- regmatches(lines, regexec("^([A-Za-z_]+):\\s*([0-9.eE+-]+)\\s*$", lines))
    num_kv <- Filter(function(m) length(m) == 3L, num_m)
    num_vals <- as.numeric(vapply(num_kv, `[`, character(1L), 3L))
    names(num_vals) <- vapply(num_kv, `[`, character(1L), 2L)
    ## Free-form "key: rest of line" entries (e.g. host_cpu_model).
    str_m <- regmatches(lines, regexec("^([A-Za-z_]+):\\s*(.+?)\\s*$", lines))
    str_kv <- Filter(function(m) length(m) == 3L, str_m)
    str_vals <- vapply(str_kv, `[`, character(1L), 3L)
    names(str_vals) <- vapply(str_kv, `[`, character(1L), 2L)
    ## Numeric wins when a key parses both ways (e.g. host_cpu_cores).
    out <- as.list(str_vals)
    out[names(num_vals)] <- as.list(num_vals)
    out$replicate <- basename(dirname(dirname(path)))
    out$source <- sub("_resources\\.log$", "", basename(path))
    out
  }
  rows <- lapply(logs, parse_one)
  ## Union of keys across rows -> one column per key.
  all_keys <- unique(unlist(lapply(rows, names)))
  fill <- function(row) {
    miss <- setdiff(all_keys, names(row))
    row[miss] <- NA
    row[all_keys]
  }
  do.call(rbind, lapply(rows, function(r) data.frame(fill(r), stringsAsFactors = FALSE)))
}

## Parse a memory-limit input (numeric bytes, NULL/Inf for "no limit", or
## a string like "8g" / "512m" / "1024k") into either a numeric byte count
## (positive) or Inf. Returns Inf when the input means "no limit".
.parse_mem_limit <- function(x) {
  if (is.null(x) || (is.numeric(x) && length(x) == 1L && (is.infinite(x) || is.na(x)))) {
    return(Inf)
  }
  if (is.numeric(x)) {
    return(as.numeric(x))
  }
  ## String form: number + optional suffix (b/k/m/g/t, case-insensitive).
  s <- trimws(tolower(as.character(x)))
  m <- regmatches(s, regexec("^([0-9.]+)\\s*([kmgt]?)b?$", s))[[1L]]
  if (length(m) != 3L) {
    stop(
      sprintf("Could not parse mem_limit '%s' (expected e.g. '8g', '512m', or numeric bytes).", x),
      call. = FALSE
    )
  }
  val <- as.numeric(m[2L])
  suffix <- m[3L]
  mult <- if (!nzchar(suffix)) {
    1
  } else {
    ## switch() can't use "" as a label (zero-length variable name) so we
    ## special-case the suffix-less form above.
    switch(suffix, k = 1024, m = 1024^2, g = 1024^3, t = 1024^4)
  }
  val * mult
}

## Resolve memory cap for a LANDIS run.
## - `mem_limit` is the user-supplied baseline (any form accepted by .parse_mem_limit); NULL or
##   Inf means no cap.
## - The baseline applies to every run, the first included.
## - If a prior resource log records peak_mem_bytes, scale by `mem_margin` and raise the cap to
##   that value (so we never kill a run that previously fit). The log is looked for under
##   `rep_dir` and under `prior_rep_dir`: a staged rerun starts from a fresh scratch copy, so its
##   earlier attempt's log is only in the archived replicate. The most recent log wins.
## Returns Inf (no limit) or a numeric byte count.
.resolve_mem_limit <- function(rep_dir, mem_limit, mem_margin, prior_rep_dir = NULL) {
  baseline <- .parse_mem_limit(mem_limit)
  if (is.infinite(baseline)) {
    return(Inf)
  }
  log_dirs <- unique(file.path(c(rep_dir, prior_rep_dir), "log"))
  prior_logs <- unlist(lapply(log_dirs[dir.exists(log_dirs)], function(d) {
    list.files(d, pattern = "^(docker|local)_resources\\.log$", full.names = TRUE)
  }))
  if (length(prior_logs) == 0L) {
    return(baseline)
  }
  prior_peak <- tryCatch(
    {
      ## Pick the most recently modified log if multiple exist.
      lines <- readLines(
        prior_logs[order(file.info(prior_logs)$mtime, decreasing = TRUE)[1L]],
        warn = FALSE
      )
      m <- regmatches(lines, regexec("^peak_mem_bytes:\\s*([0-9.eE+-]+)\\s*$", lines))
      m <- Filter(function(x) length(x) == 2L, m)
      if (length(m) == 0L) NA_real_ else as.numeric(m[[1L]][2L])
    },
    error = function(e) NA_real_
  )
  if (is.na(prior_peak) || prior_peak <= 0) {
    return(baseline)
  }
  ## Honour the user baseline, but raise it if the prior peak (with margin)
  ## would exceed it -- never set the cap below what we've seen the rep need.
  max(baseline, prior_peak * mem_margin)
}

## Resolve the startup-jitter upper bound (seconds) for staggering container
## launches. `startup_jitter` NULL falls back to the LANDIS_STARTUP_JITTER env
## var so it can be set once in a project .Rprofile that crew workers inherit;
## an unset/blank/non-numeric/negative value (or NA) means 0 (no stagger).
## Returns a single non-negative numeric.
.resolve_startup_jitter <- function(startup_jitter = NULL) {
  if (is.null(startup_jitter)) {
    startup_jitter <- suppressWarnings(as.numeric(Sys.getenv("LANDIS_STARTUP_JITTER", "0")))
  } else {
    startup_jitter <- suppressWarnings(as.numeric(startup_jitter)[1L])
  }
  if (length(startup_jitter) != 1L || is.na(startup_jitter) || startup_jitter < 0) {
    return(0)
  }
  startup_jitter
}

## Format an integer number of seconds as "Xh Ym Zs" / "Ym Zs" / "Zs".
.fmt_duration <- function(seconds) {
  s <- as.integer(round(seconds))
  h <- s %/% 3600L
  m <- (s %% 3600L) %/% 60L
  sc <- s %% 60L
  if (h > 0L) {
    sprintf("%dh %02dm %02ds", h, m, sc)
  } else if (m > 0L) {
    sprintf("%dm %02ds", m, sc)
  } else {
    sprintf("%ds", sc)
  }
}

## Format a byte count as "X.X GiB" / "X.X MiB" / etc.
.fmt_bytes <- function(bytes) {
  if (bytes >= 1024^3) {
    sprintf("%.1f GiB", bytes / 1024^3)
  } else if (bytes >= 1024^2) {
    sprintf("%.1f MiB", bytes / 1024^2)
  } else if (bytes >= 1024) {
    sprintf("%.1f KiB", bytes / 1024)
  } else {
    sprintf("%d B", as.integer(bytes))
  }
}

## Parse the current-usage half of a docker-stats MemUsage string (e.g. "1.23GiB / 15.4GiB")
## into bytes. Returns 0 on parse failure.
.parse_docker_mem_bytes <- function(x) {
  usage <- trimws(strsplit(x, "/", fixed = TRUE)[[1L]][1L])
  m <- regmatches(usage, regexpr("[0-9.]+[A-Za-z]+", usage, perl = TRUE))
  if (!length(m)) {
    return(0)
  }
  val <- as.numeric(sub("([0-9.]+).*", "\\1", m[1L]))
  unit <- sub("[0-9.]+([A-Za-z]+)", "\\1", m[1L])
  mult <- c(
    B = 1,
    kB = 1e3,
    MB = 1e6,
    GB = 1e9,
    TB = 1e12,
    KiB = 1024,
    MiB = 1024^2,
    GiB = 1024^3,
    TiB = 1024^4
  )
  val * (mult[[unit]] %||% 1)
}

## One `docker stats` sample of a container's memory use, in bytes, or NA when there is none. A
## container that exits between the run loop's liveness check and this call makes `docker stats`
## exit 1. That is a missing sample, not a fault, so it gives NA rather than the warning
## `system2()` raised for every such race. `run` is `processx::run()`, replaceable in tests.
.docker_mem_sample <- function(container_name, run = processx::run) {
  r <- tryCatch(
    run(
      "docker",
      c("stats", "--no-stream", "--format", "{{.MemUsage}}", container_name),
      error_on_status = FALSE
    ),
    error = function(e) NULL
  )
  if (is.null(r) || !identical(as.integer(r$status), 0L)) {
    return(NA_real_)
  }
  lines <- strsplit(r$stdout, "\n", fixed = TRUE)[[1L]]
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) {
    return(NA_real_)
  }
  .parse_docker_mem_bytes(lines[[1L]])
}

## Post-completion watchdog decision (pure; see landis_run_docker()).
## Returns TRUE when the grace period after the "Model run is complete." marker
## has elapsed and the container should be SIGTERMed. A non-finite `timeout`
## (e.g. Inf) disables the watchdog, so this always returns FALSE. Safe against
## an NA `seen_at` (the marker not yet seen) via the `completion_seen` guard.
.watchdog_should_stop <- function(completion_seen, seen_at, now, timeout) {
  isTRUE(completion_seen) && is.finite(timeout) && !is.na(seen_at) && (now - seen_at) > timeout
}

## Is a container with exactly this name currently running? The name filter is
## anchored (^name$) so we only ever match this replicate's container, never a
## sibling rep whose name shares a prefix. Returns FALSE on any docker error
## (treated as "no longer running").
.docker_container_running <- function(name) {
  out <- tryCatch(
    system2(
      "docker",
      c("ps", "-q", "--filter", sprintf("name=^%s$", name)),
      stdout = TRUE,
      stderr = FALSE
    ),
    error = function(e) character(0)
  )
  length(out) > 0L && any(nzchar(trimws(out)))
}

## Has the container with exactly this name gone? TRUE only when `docker ps`
## answers and does not list it: unlike .docker_container_running(), a daemon
## that does not answer (as under a startup storm) is not read as "gone".
.docker_container_gone <- function(name) {
  res <- tryCatch(
    processx::run(
      "docker",
      c("ps", "-q", "--filter", sprintf("name=^%s$", name)),
      error_on_status = FALSE
    ),
    error = function(e) NULL
  )
  !is.null(res) && identical(res$status, 0L) && !any(nzchar(trimws(res$stdout)))
}

## Has this replicate's LANDIS-II run completed? Mirrors tar_landis()'s skip
## check: Landis-log.txt exists and records the completion marker.
.landis_run_complete <- function(scenario_dir) {
  log <- fs::path(scenario_dir, "Landis-log.txt")
  fs::file_exists(log) && any(grepl("Model run is complete", readLines(log, warn = FALSE)))
}

## Adopt an in-progress container started by another worker (or orphaned by a
## worker that was declared crashed): wait for it to exit, applying the same
## post-completion watchdog as landis_run_docker() so that an orphan whose
## owning worker is no longer polling cannot hang at 100% CPU in the .NET
## shutdown path forever. Completion is read from the replicate's Landis-log.txt,
## which LANDIS-II writes itself, not from docker_stdout.log: that log is written
## by the owner's `docker run` client, which need not outlive its worker, and a
## later `docker run` against the name truncates it.
.adopt_and_wait <- function(name, scenario_dir, post_completion_timeout_sec) {
  completion_seen <- FALSE
  completion_seen_at <- NA_real_
  stopped_for_timeout <- FALSE
  while (.docker_container_running(name)) {
    if (
      !completion_seen &&
        isTRUE(tryCatch(.landis_run_complete(scenario_dir), error = function(e) FALSE))
    ) {
      completion_seen <- TRUE
      completion_seen_at <- proc.time()[["elapsed"]]
    }
    if (
      !stopped_for_timeout &&
        .watchdog_should_stop(
          completion_seen,
          completion_seen_at,
          proc.time()[["elapsed"]],
          post_completion_timeout_sec
        )
    ) {
      stopped_for_timeout <- TRUE
      tryCatch(
        system2("docker", c("stop", "-t", "30", name), stdout = FALSE, stderr = FALSE),
        error = function(e) NULL
      )
    }
    Sys.sleep(2)
  }
  invisible(stopped_for_timeout)
}

#' Run a LANDIS-II simulation locally (synchronous)
#'
#' Runs LANDIS-II directly via `dotnet`, blocking until the simulation
#' completes. Stdout and stderr are written to
#' `<scenario_dir>/log/local_stdout.log` and `local_stderr.log`.
#' Wall-clock elapsed time and peak memory use (polled every 2 s via the `ps` package)
#' are reported on completion and written to `<scenario_dir>/log/local_resources.log`.
#' Works on Linux, macOS, and Windows.
#'
#' @param scenario_dir Character. Path to the scenario directory (resolved to
#'   absolute before use).
#' @param scenario_file Character. Scenario filename relative to `scenario_dir`.
#' @param console Character or `NULL`. Path to `Landis.Console.dll`. Defaults
#'   to `NULL`, which calls [landis_find()] at run time.
#'
#' @returns Named list with `exit_code` (integer), `elapsed_sec` (numeric), and
#'   `peak_mem_bytes` (numeric), returned invisibly.
#'
#' @family LANDIS-II execution helpers
#' @seealso [landis_find()], [landis_find_docker()], [landis_run()], [landis_run_docker()], [tar_landis()]
#' @export
landis_run_local <- function(scenario_dir, scenario_file = "scenario.txt", console = NULL) {
  console <- console %||% landis_find()

  scenario_dir <- fs::path_real(scenario_dir)

  if (!fs::file_exists(fs::path(scenario_dir, scenario_file))) {
    stop(
      sprintf("scenario file not found: %s", fs::path(scenario_dir, scenario_file)),
      call. = FALSE
    )
  }

  log_dir <- fs::dir_create(fs::path(scenario_dir, "log"))

  ## Serialize replicate runs: a duplicate dispatch (e.g. {targets} re-running a
  ## branch after a false-positive worker crash) must never start a second
  ## dotnet against this directory concurrently and O_TRUNC its half-written
  ## outputs. An exclusive advisory lock blocks the duplicate until the first
  ## run frees it. Unlike a sentinel file, the lock is released automatically if
  ## the holder dies, so a crashed worker cannot deadlock the replicate.
  run_lock <- filelock::lock(fs::path(log_dir, "run.lock"))
  on.exit(if (!is.null(run_lock)) filelock::unlock(run_lock), add = TRUE)

  message(glue::glue("Starting LANDIS-II local run ({Sys.time()})"))
  message(glue::glue("  scenario_dir:  {scenario_dir}"))
  message(glue::glue("  console:       {console}"))

  ## processx gives us a PID for memory polling; wd = sets the working directory
  ## so LANDIS-II resolves relative file paths correctly (replaces setwd()).
  t_start <- proc.time()
  landis_proc <- processx::process$new(
    command = "dotnet",
    args = c(console, scenario_file),
    wd = scenario_dir,
    stdout = fs::path(log_dir, "local_stdout.log"),
    stderr = fs::path(log_dir, "local_stderr.log"),
    cleanup = TRUE
  )

  ## Poll RSS memory every 2 s using ps (cross-platform: Linux, macOS, Windows).
  peak_mem_bytes <- 0
  while (landis_proc$is_alive()) {
    mem <- tryCatch(
      ps::ps_memory_info(ps::ps_handle(landis_proc$get_pid()))[["rss"]],
      error = function(e) 0
    )
    peak_mem_bytes <- max(peak_mem_bytes, mem)
    Sys.sleep(2)
  }

  landis_proc$wait()
  rc <- landis_proc$get_exit_status()
  elapsed_sec <- (proc.time() - t_start)[["elapsed"]]

  host <- host_cpu_info()
  writeLines(
    c(
      sprintf("elapsed_sec: %.1f", elapsed_sec),
      sprintf("peak_mem_bytes: %.0f", peak_mem_bytes),
      sprintf("host_cpu_model: %s", host$model %||% "NA"),
      sprintf("host_cpu_cores: %s", host$n_logical %||% "NA"),
      sprintf(
        "host_ram_bytes: %s",
        if (is.na(host$ram_bytes)) "NA" else sprintf("%.0f", host$ram_bytes)
      )
    ),
    fs::path(log_dir, "local_resources.log")
  )

  if (rc != 0L) {
    stop(
      sprintf("LANDIS-II local run failed (exit code %d). Check logs:\n  %s", rc, log_dir),
      call. = FALSE
    )
  }

  mem_str <- if (peak_mem_bytes > 0) {
    .fmt_bytes(peak_mem_bytes)
  } else {
    "(not sampled -- run too short)"
  }
  message(glue::glue("LANDIS-II local run completed ({Sys.time()})"))
  message(glue::glue("  Elapsed:     {.fmt_duration(elapsed_sec)}"))
  message(glue::glue("  Peak memory: {mem_str}"))

  invisible(list(exit_code = rc, elapsed_sec = elapsed_sec, peak_mem_bytes = peak_mem_bytes))
}

#' Run a LANDIS-II simulation inside a Docker container
#'
#' Runs LANDIS-II in an ephemeral Docker container, blocking until the
#' simulation completes. The scenario directory is bind-mounted to `/sim`
#' inside the container. Stdout and stderr are written to
#' `<scenario_dir>/log/docker_stdout.log` and `docker_stderr.log`. Wall-clock
#' elapsed time and peak memory use (polled every 2 s from `docker stats`) are
#' reported on completion and written to
#' `<scenario_dir>/log/docker_resources.log`.
#' The image's immutable `sha256` digest is captured into
#' `<scenario_dir>/log/docker_image.log` so downstream provenance tools can
#' pin runs to a specific image regardless of subsequent tag movement.
#'
#' **Single container per replicate.** The container name is derived
#' deterministically from the (real) scenario directory, so docker's own name
#' uniqueness acts as a cross-worker mutex: if the same replicate is dispatched
#' to two workers at once (for example when `targets` re-runs a branch after a
#' false-positive worker crash while the original container is still running),
#' the second call cannot start a parallel container and instead *adopts* the
#' running one: it waits for that container to finish (applying the same
#' post-completion watchdog) and returns its result. A duplicate dispatch thus
#' becomes a harmless wait rather than two `dotnet` processes truncating each
#' other's outputs. A container already running under the name is adopted
#' without starting `docker run` at all, so the logs its own client writes are
#' left as they are; the watchdog then reads completion from `Landis-log.txt`.
#'
#' Docker names are local to a host, so this works only for a second dispatch
#' on the host that holds the run. For a dispatch to another host, the run
#' records its host while it is in progress ([landis_rep_owner()]), in
#' `stream_to` when that is set and in `scenario_dir` otherwise;
#' [tar_landis()] checks that record before staging the replicate.
#'
#' @param scenario_dir Character. Path to the scenario directory (resolved to
#'   absolute before mounting).
#' @param scenario_file Character. Scenario filename relative to `scenario_dir`.
#' @param image Character or `NULL`. Docker image reference. Defaults to
#'   `getOption("landisutils.docker.image")` (set by `.onLoad()` to
#'   `"ghcr.io/landis-ii-foundation/landis-ii-v8-release:main"`).
#' @param console Character or `NULL`. Path to `Landis.Console.dll` **inside
#'   the container**. Defaults to `NULL`, which calls [landis_find_docker()] at
#'   run time (reads `getOption("landisutils.docker.console")`).
#' @param pull Logical. When `TRUE`, run `docker pull <image>` before the
#'   simulation so the recorded digest reflects the current registry rather
#'   than a stale local copy. Defaults to `FALSE` to keep runs reproducible
#'   across iterations of an already-cached image.
#' @param cpu_limit Numeric or `NULL`. Hard CPU cap for the container
#'   (`docker run --cpus`). Default `2`: LANDIS-II compute is effectively
#'   single-threaded -- empirical measurement across 90 concurrent ForCS +
#'   Dynamic Fire + Dynamic Fuels containers shows a median of 1.00 cores
#'   used per container, p99 = 1.11 cores, max = 1.11 cores. The .NET
#'   runtime hosts 9-11 OS threads but only the simulator thread is
#'   compute-bound; the GC / threadpool helpers occasionally peek above
#'   1.0 cores in brief bursts. `2` covers that 99th-percentile burst with
#'   ~80% headroom; `1` is tight enough that the .NET GC helper would
#'   contend with the simulator thread for cycles. Pass `NULL` for no
#'   CPU limit.
#' @param mem_limit Numeric byte count, character (e.g. `"8g"`, `"512m"`),
#'   `NULL`, or `Inf`. RAM cap (`docker run --memory`), applied to every run,
#'   the first included. Default `NULL`: no cap. When a prior
#'   `log/*_resources.log` (under `scenario_dir` or `prior_rep_dir`) records
#'   `peak_mem_bytes`, the cap is raised to `peak_mem_bytes * mem_margin` if
#'   that exceeds `mem_limit`, so a rep killed at the cap gets more on its
#'   next attempt, and a rep that fit last time is never killed by it.
#' @param mem_margin Numeric. Headroom factor applied to a previously
#'   observed peak when auto-raising `mem_limit`. Default `1.5`.
#' @param prior_rep_dir Character or `NULL`. A second replicate directory whose
#'   `log/` is searched for an earlier attempt's resource log, for a run staged
#'   from a fresh copy (as [tar_landis()] stages each attempt): the earlier
#'   attempt's log is then only in the archived replicate. The most recent log
#'   found under either directory is used.
#' @param post_completion_timeout_sec Numeric. Grace period (seconds) after
#'   the string `"Model run is complete."` first appears in the container's
#'   stdout before the watchdog SIGTERMs the container. Some long ForCS +
#'   Dynamic Fire scenarios with many output extensions log this completion
#'   marker but then spin in the .NET runtime shutdown path indefinitely
#'   (outputs are already on disk, so the sim itself completed cleanly). On
#'   timeout the container is stopped and exit codes 137/143 are remapped to
#'   `0`. Set to `Inf` to disable the watchdog. Default `300` (5 min). For an
#'   adopted run, the grace period starts when `Landis-log.txt` records
#'   completion instead.
#' @param stream_to Character or `NULL`. When set, completed output maps are
#'   moved here while the simulation runs, so local scratch holds only the
#'   working set instead of the whole replicate. Nothing is discarded -- files
#'   are relocated, not pruned. Point this at the `<final>.partial` staging
#'   directory used by [landis_archive_rep()] so the atomic-rename publish, and
#'   therefore the all-or-nothing appearance of the final directory, is
#'   preserved. `NULL` (default) disables streaming.
#' @param stream_every_sec Numeric. Seconds between sync attempts (default
#'   `600`). Actual intervals are jittered; see `stream_jitter_frac`.
#' @param stream_lag_steps Integer. How many timesteps behind the simulation to
#'   stay (default `2`). LANDIS-II writes several rasters per timestep, so a file
#'   for step `t` can still be open when the log already reports `Current time:
#'   t`; the lag is what makes "written" mean "closed".
#' @param stream_jitter_frac Numeric in `[0, 1]`. Fraction by which each interval
#'   is randomly stretched or shrunk (default `0.25`). Replicates launched
#'   together would otherwise sync in lockstep for the whole run, turning a
#'   steady trickle into periodic bursts against one shared filesystem.
#' @param stream_patterns Character vector of regexes matching output maps that
#'   are safe to move mid-run. Defaults to write-once fire and fuels maps;
#'   deliberately excludes `TimeOfLastFire-*`, which may be simulation state.
#' @param startup_jitter Numeric seconds or `NULL`. Upper bound on a random
#'   start delay applied **before** the function touches Docker, to stagger
#'   container launches and avoid a thundering-herd surge on the Docker daemon
#'   (and on the disk backing the image layers / renv library) when many
#'   replicates start at once under `crew`. Each call sleeps
#'   `runif(1, 0, startup_jitter)` seconds. The delay cannot affect simulation
#'   results (identical seed and inputs), so when run from `tar_landis()` it is
#'   deliberately **not** baked into the `{targets}` command -- changing it
#'   never invalidates completed replicates. `NULL` (the default) reads the
#'   `LANDIS_STARTUP_JITTER` environment variable (so it can be set once in a
#'   project `.Rprofile` that `crew` workers inherit); an unset/invalid value
#'   means `0` (no stagger).
#'
#' @returns Named list with `exit_code` (integer), `elapsed_sec` (numeric), and
#'   `peak_mem_bytes` (numeric), returned invisibly.
#'
#' @family LANDIS-II execution helpers
#' @seealso [landis_find_docker()], [landis_find()], [landis_run()], [landis_run_local()], [tar_landis()]
#' @export
landis_run_docker <- function(
  scenario_dir,
  scenario_file = "scenario.txt",
  image = NULL,
  console = NULL,
  pull = FALSE,
  cpu_limit = 2,
  mem_limit = NULL,
  mem_margin = 1.5,
  prior_rep_dir = NULL,
  post_completion_timeout_sec = 300,
  startup_jitter = NULL,
  stream_to = NULL,
  stream_every_sec = 600,
  stream_lag_steps = 2L,
  stream_jitter_frac = 0.25,
  stream_patterns = .default_stream_patterns()
) {
  image <- image %||% getOption("landisutils.docker.image")
  console <- console %||% landis_find_docker()

  ## Require the target core generation before staging or launching anything
  ## (memoized per image, so a sequence of one-off runs on the same image probes once).
  landis_assert_version(image = image)

  scenario_dir <- fs::path_real(scenario_dir)

  if (!fs::file_exists(fs::path(scenario_dir, scenario_file))) {
    stop(
      sprintf("scenario file not found: %s", fs::path(scenario_dir, scenario_file)),
      call. = FALSE
    )
  }

  log_dir <- fs::dir_create(fs::path(scenario_dir, "log"))

  ## Container name is derived deterministically from the (already real-path'd)
  ## scenario directory, so every worker handed this same replicate maps to the
  ## SAME name. Docker enforces name uniqueness, which makes the name the
  ## cross-worker mutex: a duplicate dispatch cannot start a second container
  ## against this rep dir and O_TRUNC its outputs. Different reps hash to
  ## different names and still run fully in parallel. A duplicate instead adopts
  ## the already-running container (see the run loop below). docker stats and the
  ## watchdog identify this rep's container by the same name.
  container_name <- paste0(
    "landis-run-",
    substr(digest::digest(as.character(scenario_dir)), 1L, 16L)
  )

  ## Docker names are local to a host, so the name is no mutex across hosts. The
  ## owner record (landis_rep_owner()) is: written where every host can see it,
  ## the shared destination when the run streams to one and the run directory
  ## otherwise, and checked by tar_landis() before it stages a replicate. It is
  ## written now, before the startup jitter and pull, to keep short the time in
  ## which another host passes that check. It is removed when this call returns
  ## or errors and docker reports no container of the name; a worker killed while its
  ## container runs leaves it in place, which is what it is for.
  owner_dir <- stream_to %||% scenario_dir
  tryCatch(.write_rep_owner(owner_dir, container_name, scenario_dir), error = function(e) {
    warning(
      "could not record this run's owner in ",
      owner_dir,
      " (",
      conditionMessage(e),
      "); a dispatch of this replicate to another host will not be refused.",
      call. = FALSE
    )
  })
  on.exit(
    if (.docker_container_gone(container_name)) {
      .clear_rep_owner(owner_dir, container_name)
    },
    add = TRUE
  )

  ## Stagger container startup: when many replicates launch at once under crew,
  ## the simultaneous `docker run` storm overwhelms the daemon (it stops
  ## answering `docker stats`, returning exit 1) and the simultaneous reads of
  ## the image layers / renv library hammer the backing disk -- both observed to
  ## churn crew workers at >=50-way concurrency. A small random pre-Docker delay
  ## spreads the herd. It cannot change results (same seed and inputs), so it is
  ## read from an env var at run time rather than baked into the {targets}
  ## command (changing it never invalidates a completed rep). Default 0 (off).
  startup_jitter <- .resolve_startup_jitter(startup_jitter)
  if (startup_jitter > 0) {
    jitter_sec <- stats::runif(1L, 0, startup_jitter)
    message(glue::glue(
      "  staggering start by {format(round(jitter_sec, 1L), nsmall = 1L)}s ",
      "(jitter <= {startup_jitter}s) to ease the Docker/disk startup surge"
    ))
    Sys.sleep(jitter_sec)
  }

  ## Optionally pull the image so the captured digest reflects the current
  ## registry rather than a possibly-stale local copy.
  if (isTRUE(pull)) {
    message(glue::glue("  pulling:       {image}"))
    pull_rc <- system2("docker", c("pull", image), stdout = FALSE, stderr = FALSE)
    if (pull_rc != 0L) {
      warning(
        sprintf(
          "`docker pull %s` failed (exit code %d); continuing with local image.",
          image,
          pull_rc
        ),
        call. = FALSE
      )
    }
  }

  ## --user uid:gid is a POSIX-only concept; omit on Windows (Docker Desktop runs
  ## Linux containers via WSL2 and does not need the flag for file ownership).
  user_args <- if (.Platform$OS.type != "windows") {
    c(
      "--user",
      paste0(trimws(system("id -u", intern = TRUE)), ":", trimws(system("id -g", intern = TRUE)))
    )
  } else {
    character(0) # nocov
  }

  ## Resolve resource caps (mem_limit on every run, raised from a prior attempt's peak).
  effective_mem_bytes <- .resolve_mem_limit(scenario_dir, mem_limit, mem_margin, prior_rep_dir)
  cpu_args <- if (is.null(cpu_limit) || is.infinite(cpu_limit)) {
    character(0)
  } else {
    c("--cpus", as.character(cpu_limit))
  }
  mem_args <- if (is.infinite(effective_mem_bytes)) {
    character(0)
  } else {
    c("--memory", sprintf("%.0fb", effective_mem_bytes))
  }

  message(glue::glue("Starting LANDIS-II Docker run ({Sys.time()})"))
  message(glue::glue("  scenario_dir:  {scenario_dir}"))
  message(glue::glue("  scenario_file: {scenario_file}"))
  message(glue::glue("  image:         {image}"))
  message(glue::glue(
    "  resources:     cpus={if (length(cpu_args)) cpu_args[2] else 'unlimited'}, ",
    "memory={if (length(mem_args)) .fmt_bytes(effective_mem_bytes) else 'unlimited'}"
  ))

  docker_args <- c(
    "run",
    "--rm",
    "--name",
    container_name,
    "--entrypoint",
    "dotnet",
    user_args,
    cpu_args,
    mem_args,
    "-v",
    paste0(scenario_dir, ":/sim"),
    "-w",
    "/sim",
    image,
    console,
    scenario_file
  )

  ## Run docker as a direct child process so we can poll docker stats from the
  ## main thread. We use `processx::process` (which exec()s the docker CLI)
  ## rather than `callr::r_bg` (which forks a *full R session*). A nested R
  ## session launched from inside a `{crew}`/`{mirai}` worker can be orphaned or
  ## crash the worker when crew recycles/duplicates it ("could not start R");
  ## the docker CLI child is the same lightweight kind of process as the
  ## `docker stats` calls below and avoids that interaction entirely. `docker
  ## run` stays in the foreground (no `-d`), so the CLI's exit status is the
  ## container's exit status and `--rm` still auto-removes the container.
  t_start <- proc.time()
  stdout_log <- fs::path(log_dir, "docker_stdout.log")
  stderr_log <- fs::path(log_dir, "docker_stderr.log")

  ## Run loop with cross-worker mutual exclusion (see container_name above).
  ##
  ## Normal (owner) path: start the container, poll it, break with its exit code.
  ##
  ## Contended path: `docker run --name` fails with a name conflict because
  ## another worker -- or a container orphaned by a worker that was declared
  ## crashed -- already owns this rep. We then *adopt* that run: wait for it to
  ## finish (with the post-completion watchdog so an orphan whose owning worker
  ## is no longer polling cannot hang forever), and once it is gone accept its
  ## result if the rep completed, otherwise clear any leftover container and
  ## retry as the owner. `adopt_max` bounds pathological ping-pong.
  ##
  ## A container already running under the name is adopted before any `docker
  ## run`: that attempt's stdout=/stderr= would truncate the logs the running
  ## container's own client is writing, and the owner's docker_image.log is
  ## written before it. Only the (rare) race in which the container starts
  ## between that check and `docker run` still rewrites all three.
  completion_marker <- "Model run is complete."
  rc <- NA_integer_
  peak_mem_bytes <- 0
  adopted <- FALSE
  adopt_attempts <- 0L
  adopt_max <- 10L
  ## Wait for the container running under this replicate's name to exit, and
  ## say whether the replicate completed; if not, clear the name so the next
  ## attempt can run as the owner.
  adopt_running <- function() {
    message(glue::glue(
      "  [{Sys.time()}] container '{container_name}' already running for this replicate; ",
      "adopting the in-progress run (no parallel container started)."
    ))
    if (.docker_container_running(container_name)) {
      .adopt_and_wait(container_name, scenario_dir, post_completion_timeout_sec)
    }
    if (.landis_run_complete(scenario_dir)) {
      return(TRUE)
    }
    ## The adopted run vanished without completing (its owner died mid-run), or a
    ## stopped container is squatting on the name. Clear it and retry as owner.
    tryCatch(
      system2("docker", c("rm", "-f", container_name), stdout = FALSE, stderr = FALSE),
      error = function(e) NULL
    )
    message(glue::glue(
      "  [{Sys.time()}] adopted run for '{container_name}' did not complete; retrying as owner."
    ))
    FALSE
  }
  if (.docker_container_running(container_name)) {
    adopt_attempts <- 1L
    adopted <- adopt_running()
  }
  if (!adopted) {
    ## Capture the immutable image digest into a sidecar. Image tags are mutable;
    ## the digest is the canonical identifier of the bytes that ran. RepoDigests
    ## carries `<repo>@sha256:<64hex>` for any image with a known registry origin;
    ## locally-built images fall back to the content-addressable Id (`sha256:...`).
    ## Written by the owner, so an adopting worker leaves the running owner's
    ## (except in the race described above).
    digest_line <- .image_digest_line(image)
    if (is.na(digest_line)) {
      digest_line <- sprintf("# %s (digest unavailable: not present in local image cache?)", image)
    }
    writeLines(digest_line, fs::path(log_dir, "docker_image.log"))
  }
  while (!adopted) {
    peak_mem_bytes <- 0
    docker_proc <- processx::process$new(
      command = "docker",
      args = docker_args,
      stdout = stdout_log,
      stderr = stderr_log,
      cleanup = TRUE
    )

    ## Poll docker stats every 2 s, tracking peak memory across samples.
    ##
    ## Post-completion watchdog: some LANDIS-II runs (particularly long ForCS +
    ## Dynamic Fire scenarios with many output extensions) print
    ## "Model run is complete." but the dotnet process then hangs spinning at
    ## 100% CPU in the .NET runtime shutdown phase. Outputs are already on disk
    ## at that point, so we watch the stdout log for the completion marker and
    ## SIGTERM the container `post_completion_timeout_sec` later if the process
    ## hasn't exited on its own. The post-completion stop is treated as success
    ## (the sim itself finished cleanly).
    completion_seen <- FALSE
    completion_seen_at <- NA_real_
    stopped_for_timeout <- FALSE
    ## Stream completed output maps off scratch while the sim runs (see R/landis_stream.R). The FIRST
    ## interval is jittered too, so replicates launched together do not line up on the very first
    ## sync and burst against the share.
    stream_on <- !is.null(stream_to)
    next_stream_at <- if (stream_on) {
      .next_stream_at(proc.time()[["elapsed"]], stream_every_sec, stream_jitter_frac)
    } else {
      Inf
    }
    streamed_files <- 0L
    while (docker_proc$is_alive()) {
      if (stream_on && proc.time()[["elapsed"]] >= next_stream_at) {
        n <- tryCatch(
          .stream_completed_outputs(
            run_dir = scenario_dir,
            dest = stream_to,
            lag_steps = stream_lag_steps,
            patterns = stream_patterns
          ),
          ## Never let a storage problem fail an otherwise healthy simulation.
          error = function(e) 0L
        )
        streamed_files <- streamed_files + as.integer(n)
        next_stream_at <- .next_stream_at(
          proc.time()[["elapsed"]],
          stream_every_sec,
          stream_jitter_frac
        )
      }
      mem <- .docker_mem_sample(container_name)
      if (!is.na(mem)) {
        peak_mem_bytes <- max(peak_mem_bytes, mem)
      }
      if (!completion_seen && fs::file_exists(stdout_log)) {
        ## Cheap tail-grep: read the file as raw lines and look for the marker.
        ## `readLines()` with `warn = FALSE` to suppress the no-newline-at-eof
        ## complaint that LANDIS-II's stdout occasionally triggers.
        tail_lines <- tryCatch(
          utils::tail(readLines(stdout_log, warn = FALSE), n = 50L),
          error = function(e) character(0)
        )
        if (any(grepl(completion_marker, tail_lines, fixed = TRUE))) {
          completion_seen <- TRUE
          completion_seen_at <- proc.time()[["elapsed"]]
          message(glue::glue(
            "  [{Sys.time()}] '{completion_marker}' detected; ",
            "post-completion watchdog armed ({post_completion_timeout_sec} s grace period)."
          ))
        }
      }
      if (
        !stopped_for_timeout &&
          .watchdog_should_stop(
            completion_seen,
            completion_seen_at,
            proc.time()[["elapsed"]],
            post_completion_timeout_sec
          )
      ) {
        message(glue::glue(
          "  [{Sys.time()}] post-completion timeout exceeded; sending docker stop to {container_name}."
        ))
        stopped_for_timeout <- TRUE
        tryCatch(
          system2("docker", c("stop", "-t", "30", container_name), stdout = FALSE, stderr = FALSE),
          error = function(e) NULL
        )
      }
      Sys.sleep(2)
    }

    docker_proc$wait()
    rc <- docker_proc$get_exit_status()

    ## A name conflict means another worker, or a crash-orphaned container,
    ## already owns this rep. Docker (and podman) exit 125 and print
    ## "is already in use" to stderr. Match on that string rather than the bare
    ## exit code, so a genuine 125 from another cause (image not found, bad flag)
    ## still surfaces as a real failure instead of looping to the adopt cap.
    stderr_txt <- tryCatch(
      paste(readLines(stderr_log, warn = FALSE), collapse = "\n"),
      error = function(e) ""
    )
    name_conflict <- grepl("is already in use", stderr_txt, fixed = TRUE)

    if (!name_conflict) {
      ## We owned this run. If we forced a stop after completion, treat as
      ## success (the sim itself finished cleanly; exit 143 from SIGTERM or 137
      ## from SIGKILL is the watchdog firing, not a real failure).
      if (stopped_for_timeout && rc %in% c(137L, 143L)) {
        message(glue::glue(
          "  [{Sys.time()}] docker exit {rc} treated as success ",
          "(post-completion watchdog; '{completion_marker}' was logged)."
        ))
        rc <- 0L
      }
      break
    }

    adopt_attempts <- adopt_attempts + 1L
    if (adopt_attempts > adopt_max) {
      stop(
        sprintf(
          paste0(
            "LANDIS-II Docker run for '%s' could not acquire its replicate after %d attempts ",
            "(container name in use but the run never completes). Check logs:\n  %s"
          ),
          container_name,
          adopt_max,
          log_dir
        ),
        call. = FALSE
      )
    }
    adopted <- adopt_running()
  }
  if (adopted) {
    rc <- 0L
  }

  elapsed_sec <- (proc.time() - t_start)[["elapsed"]]

  ## Only the worker that actually ran the container writes the resource log; an
  ## adopting worker must not clobber the owner's measurements with its own
  ## (zero) peak memory and wait-only elapsed time.
  if (!adopted) {
    host <- host_cpu_info()
    writeLines(
      c(
        sprintf("elapsed_sec: %.1f", elapsed_sec),
        sprintf("peak_mem_bytes: %.0f", peak_mem_bytes),
        sprintf("host_cpu_model: %s", host$model %||% "NA"),
        sprintf("host_cpu_cores: %s", host$n_logical %||% "NA"),
        sprintf(
          "host_ram_bytes: %s",
          if (is.na(host$ram_bytes)) "NA" else sprintf("%.0f", host$ram_bytes)
        )
      ),
      fs::path(log_dir, "docker_resources.log")
    )
  }

  if (rc != 0L) {
    stop(
      sprintf("LANDIS-II Docker run failed (exit code %d). Check logs:\n  %s", rc, log_dir),
      call. = FALSE
    )
  }

  if (adopted) {
    message(glue::glue("LANDIS-II Docker run adopted from a concurrent worker ({Sys.time()})"))
    message(glue::glue(
      "  Waited:      {.fmt_duration(elapsed_sec)} for the in-progress run to finish"
    ))
  } else {
    mem_str <- if (peak_mem_bytes > 0) {
      .fmt_bytes(peak_mem_bytes)
    } else {
      "(not sampled -- run too short)"
    }
    message(glue::glue("LANDIS-II Docker run completed ({Sys.time()})"))
    message(glue::glue("  Elapsed:     {.fmt_duration(elapsed_sec)}"))
    message(glue::glue("  Peak memory: {mem_str}"))
  }

  invisible(list(exit_code = rc, elapsed_sec = elapsed_sec, peak_mem_bytes = peak_mem_bytes))
}

#' Move a completed LANDIS-II replicate from scratch to its final location
#'
#' Moves a finished replicate directory `run_dir` (typically on fast, local,
#' Docker-bind-mountable scratch) to `final_dir` (typically a slower, networked
#' final/archive location such as an NFS project share) in a way that is
#' fault-tolerant *and* all-or-nothing at the destination:
#'
#' 1. `rsync -a --partial` copies `run_dir` into a sibling staging directory
#'    `paste0(final_dir, ".partial")` on the *destination* filesystem, with
#'    retry + linear backoff so a transient network blip does not abort the run
#'    (`--partial` keeps partially transferred files so a retry resumes rather
#'    than restarts). Crucially this is a COPY -- the scratch source stays the
#'    complete, authoritative replicate until the destination is verified, so a
#'    total transfer failure loses nothing.
#' 2. After a verified `rsync` exit status of `0`, the staging directory is
#'    published with an atomic `rename` into `final_dir`. Because the rename is
#'    atomic, `final_dir` only ever appears *complete* -- a partial transfer is
#'    never visible to a downstream skip-check that reads `final_dir`. (This is
#'    why `--remove-source-files` is deliberately NOT used: it would delete
#'    scratch incrementally and could leave a half-emptied source on total
#'    failure, and a partial destination could be mistaken for a complete run.)
#' 3. Only once `final_dir` is in place is the scratch source deleted.
#'
#' If `run_dir` and `final_dir` already resolve to the same path (no scratch in
#' use), this is a no-op that returns `final_dir` without copying or deleting.
#'
#' On Linux and macOS this requires the `rsync` executable on `PATH`. A missing
#' `rsync`, or repeated failures, raises an error after `max_tries` attempts so
#' the run target fails loudly and the scratch copy is retained for inspection
#' rather than silently lost.
#'
#' On **Windows** the staging copy is made with [fs::dir_copy()] instead.
#' `rsync` parses `host:path`, so a drive-qualified path like `C:/Users/...`
#' reads as the remote host `C`; with both ends drive-qualified it refuses to
#' run at all ("The source and destination cannot both be remote"). What `rsync`
#' buys here -- resumable, fault-tolerant transfer over a network share -- is a
#' property of the Linux/macOS scratch-to-NFS deployment this function was
#' written for, so a plain recursive copy is the right substitute rather than a
#' degraded one. Steps 2 and 3 (atomic publish, then delete scratch) are
#' identical on every platform.
#'
#' @param run_dir Character. The completed replicate directory to move (source).
#' @param final_dir Character. The destination directory (created if needed).
#' @param max_tries Integer. Maximum `rsync` attempts before giving up
#'   (default `5`).
#' @param backoff_sec Numeric. Base seconds for linear backoff between attempts
#'   (attempt `i` waits `backoff_sec * i`; default `5`).
#'
#' @returns Character. `final_dir`, on success.
#'
#' @family LANDIS-II execution helpers
#' @seealso [tar_landis()], [landis_run_docker()], [landis_replicate()]
#' @export
landis_archive_rep <- function(run_dir, final_dir, max_tries = 5L, backoff_sec = 5) {
  run_real <- fs::path_real(run_dir)
  final_real <- tryCatch(fs::path_real(final_dir), error = function(e) NA_character_)
  ## same location (no scratch in use): nothing to move, never delete
  if (!is.na(final_real) && identical(as.character(run_real), as.character(final_real))) {
    return(final_dir)
  }
  fs::dir_create(fs::path_dir(final_dir))
  ## Stage into a sibling ".partial" directory on the SAME (destination)
  ## filesystem so the publish step below is an atomic rename. Trailing "/" on
  ## the source copies its CONTENTS into the staging dir.
  staging <- paste0(final_dir, ".partial")
  if (.Platform$OS.type == "windows") {
    # nocov start
    ## No rsync on Windows: it reads the "C:" drive prefix as a remote host, and with both ends
    ## drive-qualified it refuses outright. dir_copy() requires the destination NOT to exist, or it
    ## nests a subdirectory instead of copying the contents -- so drop any stale staging dir first.
    ## (This forfeits --partial resume, which is exactly the property Windows was never relying on.)
    if (fs::dir_exists(staging)) {
      fs::dir_delete(staging)
    }
    err <- tryCatch(
      {
        fs::dir_copy(run_real, staging)
        NULL
      },
      error = function(e) conditionMessage(e)
    )
    if (!is.null(err)) {
      stop(
        sprintf("copy of completed replicate failed: %s -> %s\n%s", run_real, staging, err),
        call. = FALSE
      )
    }
    # nocov end
  } else {
    fs::dir_create(staging)
    args <- c("-a", "--partial", paste0(run_real, "/"), paste0(staging, "/"))
    status <- NA_integer_
    last_err <- ""
    for (i in seq_len(max_tries)) {
      res <- tryCatch(
        processx::run("rsync", args, error_on_status = FALSE, echo = FALSE),
        error = function(e) list(status = 127L, stderr = conditionMessage(e))
      )
      status <- as.integer(res$status)
      last_err <- res$stderr %||% ""
      if (identical(status, 0L)) {
        break
      }
      ## exit 1 is rsync's "syntax or usage error" -- deterministic, so retrying only burns the
      ## backoff (50s at the defaults) before failing with the same message.
      if (identical(status, 1L)) {
        break
      }
      if (i < max_tries) {
        Sys.sleep(backoff_sec * i)
      }
    }
    if (!identical(status, 0L)) {
      stop(
        sprintf(
          "rsync of completed replicate failed after %d attempt(s) (exit %s): %s -> %s\n%s",
          i,
          status,
          run_real,
          staging,
          last_err
        ),
        call. = FALSE
      )
    }
  }
  ## A run's owner record (landis_rep_owner()) marks the replicate as still in progress, so it is
  ## never published: it is left behind in the staging directory only when the run's worker
  ## stopped before its container did.
  unlink(.rep_owner_file(staging))
  ## atomic publish: a verified, complete copy replaces any existing final_dir
  if (fs::dir_exists(final_dir)) {
    fs::dir_delete(final_dir)
  }
  fs::file_move(staging, final_dir)
  ## move semantics: drop the scratch copy only after final_dir is in place
  fs::dir_delete(run_real)
  final_dir
}

#' Create a `targets` target that runs one LANDIS-II replicate
#'
#' A `{targets}` factory that creates **one** `format = "file"` target.
#' Each branch runs exactly one LANDIS-II simulation and returns only that
#' replicate's output files.
#'
#' **Per-replicate parallel branching:** the caller creates a rep-index target
#' with `iteration = "vector"` and combines it with the scenario dimension via
#' `cross()`. Keeping the rep-index target explicit in the project's `list()`
#' makes it visible to static analysis tools (tarborist) and makes the
#' `iteration = "vector"` annotation clear in the project code:
#'
#' ```r
#' list(
#'   ## iteration = "vector" is critical: cross() iterates over each ELEMENT,
#'   ## giving n_scenarios x n_reps independent branches dispatched in parallel.
#'   tar_target(
#'     name      = landis_run_output_rep_index,
#'     command   = seq_len(5L),
#'     iteration = "vector"
#'   ),
#'   landisutils::tar_landis(
#'     name      = landis_run_output,
#'     rep_index = landis_run_output_rep_index,
#'     ...
#'     pattern   = cross(landis_run_name, landis_run_output_rep_index)
#'   )
#' )
#' ```
#'
#' **Caching:** each (scenario, replicate) branch is cached independently.
#' Adding replicates (increasing the `seq_len()` value) only computes new
#' branches; existing ones remain untouched.
#'
#' The `method` is resolved at *factory-call time* (i.e., when `_targets.R` is
#' evaluated) and baked into the target command. This ensures that
#' `{crew}` worker processes, which do not inherit R session options, receive
#' the correct values. Set `options(landisutils.run.method = ...)` in
#' `_local.R` before the pipeline list is constructed to control the method
#' per machine.
#'
#' @param name Symbol (unquoted). Target name.
#' @param scenario_dir Symbol or expression (unquoted). Upstream target that
#'   provides the scenario directory path(s) at run time.
#' @param rep_index Symbol (unquoted). Upstream target that provides the
#'   1-based integer index for the current branch. Must be defined with
#'   `iteration = "vector"` so that `cross()` iterates over individual
#'   elements. Typically created as
#'   `tar_target(name = ..._rep_index, command = seq_len(n_reps), iteration = "vector")`.
#' @param deps List (unquoted, optional). A `list()` of upstream target
#'   symbols that must complete before the simulation runs, e.g.
#'   `list(landis_scenario_file, landis_ext_forcs_file)`. They are embedded in
#'   the command so `{targets}` detects them as upstream dependencies, and their
#'   files are staged into each replicate and hashed, except files inside
#'   another directory beside `scenario_dir`, which belong to another scenario
#'   (see [landis_dep_files()]). The rule applies after symbolic links are
#'   resolved.
#' @param scenario_file Character. Scenario filename inside `scenario_dir`.
#' @param output_dir Character vector. Output subdirectory (or subdirectories)
#'   inside `scenario_dir`; all files found there (recursively) are returned as
#'   tracked outputs. Defaults to `"output"`. Pass `c("output", "fire")` when
#'   using the Dynamic Fire extension, which writes its maps and logs to a
#'   `fire/` subdirectory.
#' @param method Character or `NULL`. `"docker"` to run in Docker,
#'   `"local"` to run via a local `dotnet` installation. `NULL` (default)
#'   reads `getOption("landisutils.run.method")`, which itself defaults to
#'   `"local"` on Windows and `"docker"` on Linux/macOS.
#' @param image Character or `NULL`. Docker image to use
#'   (`method = "docker"` only). Resolved from
#'   `getOption("landisutils.docker.image")` when `NULL`.
#' @param console Character or `NULL`. Path to `Landis.Console.dll`.
#'   For `method = "docker"` this is the path *inside* the container;
#'   for `method = "local"` it is the local filesystem path (defaults to
#'   [landis_find()]).
#' @param base_seed Integer or `NULL`. Passed to [landis_replicate()]: when
#'   non-`NULL`, the `RandomNumberSeed` in each replicate's `scenario.txt` is
#'   set to `base_seed + (rep_index - 1)`, giving each run a distinct but
#'   deterministic seed. Adding more replicates later never changes existing
#'   seeds because seeds are derived from the rep index, not the order of
#'   creation.
#' @param pull Logical. Passed to [landis_run_docker()] when
#'   `method = "docker"`: when `TRUE`, the image is `docker pull`ed before
#'   running so the digest captured in `log/docker_image.log` reflects the
#'   current registry. Defaults to `FALSE`. No effect for `method = "local"`.
#' @param pattern Expression (unquoted). Dynamic-branching pattern covering
#'   both the scenario and replicate dimensions, e.g.
#'   `cross(landis_run_name, landis_run_output_rep_index)`.
#'   Passed directly to [targets::tar_target_raw()].
#' @param force Logical (default `FALSE`). When `FALSE`, `tar_landis()` skips
#'   the actual `landis_run_*()` call if [landis_rep_is_current()] finds that
#'   the rep dir already contains a completed `Landis-log.txt` *and* a
#'   `log/input_hash.json` sidecar whose recorded hash matches the current
#'   inputs (per-input-file MD5 + `base_seed` + `rep_index` + `scenario_file`;
#'   see [landis_input_hash()]), or differs from them only in ways
#'   [landis_rep_is_current()] accepts (an older form of the hash, or the
#'   landisutils version stamp in the inputs). When `TRUE`, the skip check is
#'   bypassed and LANDIS-II is invoked unconditionally, except that a
#'   replicate with a run recorded on another host is still refused
#'   ([landis_check_rep_owner()]).
#' @param cpu_limit,mem_limit,mem_margin Passed to [landis_run_docker()] when
#'   `method = "docker"`. See that function's documentation for semantics;
#'   defaults are `2`, `NULL` (no memory cap), and `1.5` respectively. Each
#'   attempt is staged afresh, so the command also passes the final replicate
#'   directory as `prior_rep_dir`: an attempt killed at the cap is archived
#'   there with its peak, and the next attempt's cap is raised from it. No
#'   effect for `method = "local"`.
#' @param post_completion_timeout_sec Numeric. Passed to [landis_run_docker()]
#'   when `method = "docker"`: grace period (seconds) after the LANDIS-II
#'   console logs `"Model run is complete."` before the container is SIGTERMed
#'   if `dotnet` has not exited on its own. Guards against the known v8
#'   post-completion hang (long ForCS + Dynamic Fire sims spin at 100% CPU in
#'   the .NET shutdown path after outputs are already on disk). Default `300`
#'   (5 min); pass `Inf` to disable the watchdog. No effect for
#'   `method = "local"`.
#' @param stream_every_sec,stream_lag_steps,stream_jitter_frac Streaming
#'   controls passed to [landis_run_docker()]. Completed output maps are moved to
#'   the replicate's staging directory while the run proceeds, so node-local
#'   scratch holds only the working set rather than the whole replicate. Active
#'   only when `work_root` places the run on scratch. See [landis_run_docker()]
#'   for the safety model.
#' @param work_root Character or `NULL`. Optional fast, local, Docker-bind-
#'   mountable scratch root used to RUN each replicate, separate from the final
#'   (tracked) `scenario_dir`. Needed when `scenario_dir` lives on storage the
#'   Docker daemon cannot bind-mount (e.g. a root-squashed NFS share): the rep
#'   is staged + run under `work_root/<scenario>/<studyArea>/repNN`, then its
#'   completed outputs are moved to `scenario_dir/repNN` via
#'   [landis_archive_rep()] (fault-tolerant `rsync` + retry) so the value the
#'   target returns -- and everything `{targets}` tracks -- is the FINAL
#'   location, with scratch holding only transient run files. The skip-check
#'   and output collection both read the final `scenario_dir/repNN`. When `NULL`
#'   (default), the per-run env var `LANDIS_SCRATCH` is consulted at run time
#'   (so `{crew}` workers can set it via `.Rprofile`); when that is also empty
#'   the rep runs in place under `scenario_dir` (original behaviour). No effect
#'   for `method = "local"`.
#' @param packages,library,error,memory,resources,storage,retrieval,cue,description
#'   Standard `{targets}` options; all default to [targets::tar_option_get()].
#'
#' @returns A single `tar_target` object (from [targets::tar_target_raw()]).
#'
#' @family LANDIS-II execution helpers
#' @seealso [landis_replicate()], [landis_run_local()], [landis_run_docker()]
#' @export
tar_landis <- function(
  name,
  scenario_dir,
  rep_index,
  deps = NULL,
  scenario_file = "scenario.txt",
  output_dir = "output",
  method = NULL,
  image = NULL,
  console = NULL,
  base_seed = NULL,
  pull = FALSE,
  force = FALSE,
  cpu_limit = 2,
  mem_limit = NULL,
  mem_margin = 1.5,
  post_completion_timeout_sec = 300,
  work_root = NULL,
  stream_every_sec = 600,
  stream_lag_steps = 2L,
  stream_jitter_frac = 0.25,
  pattern = NULL,
  packages = targets::tar_option_get("packages"),
  library = targets::tar_option_get("library"),
  error = targets::tar_option_get("error"),
  memory = targets::tar_option_get("memory"),
  resources = targets::tar_option_get("resources"),
  storage = targets::tar_option_get("storage"),
  retrieval = targets::tar_option_get("retrieval"),
  cue = targets::tar_option_get("cue"),
  description = targets::tar_option_get("description")
) {
  if (!requireNamespace("targets", quietly = TRUE)) {
    # nocov start
    stop(
      "Package 'targets' is required for tar_landis(). Install it with: install.packages('targets')",
      call. = FALSE
    )
    # nocov end
  }

  ## Capture unevaluated caller expressions before any evaluation occurs.
  name_str <- deparse(substitute(name))
  scenario_dir_expr <- substitute(scenario_dir)
  rep_index_expr <- substitute(rep_index)
  deps_expr <- substitute(deps)
  pattern_expr <- substitute(pattern)

  ## Resolve scalar args at factory-call time so values are baked into the
  ## command. crew workers don't inherit R session state.
  base_seed_val <- if (is.null(base_seed)) NULL else as.integer(base_seed)
  output_dirs_val <- as.character(output_dir)
  pull_val <- isTRUE(pull)
  force_val <- isTRUE(force)
  cpu_limit_val <- cpu_limit
  mem_limit_val <- mem_limit
  mem_margin_val <- as.numeric(mem_margin)
  post_completion_timeout_sec_val <- post_completion_timeout_sec
  work_root_val <- if (is.null(work_root)) NULL else as.character(work_root)
  stream_every_sec_val <- as.numeric(stream_every_sec)
  stream_lag_steps_val <- as.integer(stream_lag_steps)
  stream_jitter_frac_val <- as.numeric(stream_jitter_frac)

  ## Resolve method and image at factory-call time. (nocov: the Windows default cannot run in a
  ## test off Windows.)
  method <- method %||%
    getOption(
      "landisutils.run.method",
      default = if (.Platform$OS.type == "windows") "local" else "docker" # nocov
    )
  image <- image %||%
    getOption(
      "landisutils.docker.image",
      default = "ghcr.io/landis-ii-foundation/landis-ii-v8-release:main"
    )

  ## ---- shared input-file prep expression -------------------------------------------------------
  ## .deps forces {targets} dependency detection: symbol references embedded in
  ## the list() are scanned at pipeline parse time; the assignment is a no-op
  ## at execution time.
  prep_expr <- bquote({
    .deps <- .(deps_expr)
    .sd <- as.character(.(scenario_dir_expr))
    .rep_idx <- as.integer(.(rep_index_expr))

    .dep_files <- landisutils::landis_dep_files(.deps, .sd)

    ## Final (tracked) replicate location: the value this target returns -- and
    ## everything {targets} tracks -- always points HERE, under scenario_dir.
    .final_rep_dir <- fs::path(.sd, sprintf("rep%02d", .rep_idx))
    ## Scratch run-root (transient): explicit work_root arg, else the per-run
    ## env var (so {crew} workers can set it via .Rprofile). When set, the rep
    ## is staged + run under <work_root>/<scenario>/<studyArea> and the finished
    ## rep is moved to .final_rep_dir; when empty it runs in place under .sd.
    .work_root <- if (!is.null(.(work_root_val))) {
      .(work_root_val)
    } else {
      Sys.getenv("LANDIS_SCRATCH", unset = "")
    }
    .stage_sd <- if (nzchar(.work_root)) {
      fs::path(.work_root, fs::path_file(fs::path_dir(.sd)), fs::path_file(.sd))
    } else {
      .sd
    }
  })

  ## ---- output-collection expression ------------------------------------------------------------
  ## Always collect from the FINAL (tracked) location, never scratch.
  collect_expr <- bquote({
    .manifest <- file.path(.sd, "output_manifest.txt")
    .manifest_entries <- if (file.exists(.manifest)) readLines(.manifest) else character(0)
    c(
      list.files(file.path(.final_rep_dir, "log"), full.names = TRUE),
      list.files(
        file.path(.final_rep_dir, .(output_dirs_val)),
        full.names = TRUE,
        recursive = TRUE
      ),
      file.path(.final_rep_dir, .manifest_entries)
    )
  })

  ## ---- input-hash + skip check -----------------------------------------------------------------
  ## Idempotency is hash-based: a successful LANDIS-II run writes
  ## <rep_dir>/log/input_hash.json containing a digest of (per-input-file MD5,
  ## base_seed, rep_index, scenario_file). On subsequent runs the same digest
  ## is recomputed from current inputs and compared. If `Landis-log.txt`
  ## reports completion AND the hash matches, the rep is treated as up-to-date.
  ## If the hash mismatches (e.g. upstream inputs changed) the rep is rerun
  ## even though outputs nominally exist on disk -- which fixes the case where
  ## an output-existence-only skip check let stale outputs through after
  ## upstream invalidation.
  ## The hash orders input paths by bytes, so it does not depend on the worker's
  ## collation locale (landis_input_hash()). The skip check also accepts the
  ## locale-sorted hashes written by landisutils 0.0.149 and earlier
  ## (landis_rep_is_current()), so replicates finished before an upgrade are not
  ## re-simulated; nor are replicates whose inputs differ only in the landisutils
  ## version stamp (landis_restamp_md5()). All of these live in exported functions
  ## rather than inline, so later changes to them do not rewrite every target's command.
  hash_expr <- bquote({
    .hash_file <- file.path(.final_rep_dir, "log", "input_hash.json")
    .input_hash <- landisutils::landis_input_hash(
      .dep_files,
      base_seed = .(base_seed_val),
      rep_index = .rep_idx,
      scenario_file = .(scenario_file)
    )
  })
  skip_check_expr <- bquote({
    .landis_log <- file.path(.final_rep_dir, "Landis-log.txt")
    .already_done <- landisutils::landis_rep_is_current(
      .final_rep_dir,
      .dep_files,
      base_seed = .(base_seed_val),
      rep_index = .rep_idx,
      scenario_file = .(scenario_file),
      force = .(force_val)
    )
  })
  ## Stage + run one replicate, then persist its input hash and move the
  ## completed rep from scratch to its final (tracked) home. Shared by the
  ## docker and local command branches; `.run_call` is the run expression.
  ##
  ## Cleanup contract:
  ##   - Success: `landis_archive_rep()` rsyncs scratch -> NFS, then deletes
  ##     the scratch rep dir (the standard path).
  ##   - Failure: the `tryCatch()` around `.(run_call)` ALSO archives scratch
  ##     -> NFS so the partial run (configs, `Landis-log.txt`, `docker_*.log`,
  ##     any partial outputs) is preserved on NFS for inspection, then deletes
  ##     the scratch rep dir. The original LANDIS-II error is re-thrown so
  ##     `tar_make` still marks the target as errored. If the failure-side
  ##     archive itself errors (e.g. rsync unavailable, NFS unmounted), the
  ##     scratch dir is left untouched and a warning is emitted -- never
  ##     swallow the run error or trap the scratch contents silently.
  run_and_archive_expr <- function(run_call) {
    bquote({
      ## stage this replicate under .stage_sd (scratch when work_root is set)
      fs::dir_create(.stage_sd)
      .run_rep_dir <- landisutils::landis_replicate(
        .stage_sd,
        rep_index = .rep_idx,
        files = .dep_files,
        base_seed = .(base_seed_val)
      )[[1L]]
      tryCatch(.(run_call), error = function(e) {
        tryCatch(
          landisutils::landis_archive_rep(.run_rep_dir, .final_rep_dir),
          error = function(e2) {
            warning(
              "failed-run archive to NFS failed; scratch rep dir retained at ",
              .run_rep_dir,
              "\n  archive error: ",
              conditionMessage(e2),
              call. = FALSE
            )
          }
        )
        stop(e)
      })
      ## persist the input hash next to the run, then move the completed rep to
      ## its final home (a no-op when .run_rep_dir resolves to .final_rep_dir).
      .run_hash_file <- file.path(.run_rep_dir, "log", "input_hash.json")
      dir.create(dirname(.run_hash_file), recursive = TRUE, showWarnings = FALSE)
      jsonlite::write_json(
        list(input_hash = .input_hash, written = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")),
        .run_hash_file,
        auto_unbox = TRUE,
        pretty = TRUE
      )
      landisutils::landis_archive_rep(.run_rep_dir, .final_rep_dir)
    })
  }

  run_docker_call <- bquote(landisutils::landis_run_docker(
    scenario_dir = .run_rep_dir,
    scenario_file = .(scenario_file),
    image = .(image),
    console = .(console),
    pull = .(pull_val),
    cpu_limit = .(cpu_limit_val),
    mem_limit = .(mem_limit_val),
    mem_margin = .(mem_margin_val),
    ## A failed attempt is archived to .final_rep_dir with its resource log; the next attempt
    ## is staged afresh, so its cap is raised from the log found there.
    prior_rep_dir = .final_rep_dir,
    post_completion_timeout_sec = .(post_completion_timeout_sec_val),
    ## Stream completed output maps to durable storage DURING the run, so scratch holds only the
    ## working set instead of the whole replicate. Only meaningful when running on scratch
    ## (work_root set) -- with no staging the run already IS at its final location and there is
    ## nothing to relieve. Destination is the SAME `<final>.partial` that landis_archive_rep()
    ## publishes by atomic rename, so `final_rep_dir` still only ever appears complete.
    stream_to = if (identical(.run_rep_dir, .final_rep_dir)) {
      NULL
    } else {
      paste0(.final_rep_dir, ".partial")
    },
    stream_every_sec = .(stream_every_sec_val),
    stream_lag_steps = .(stream_lag_steps_val),
    stream_jitter_frac = .(stream_jitter_frac_val)
  ))
  run_local_call <- bquote(landisutils::landis_run_local(
    scenario_dir = .run_rep_dir,
    scenario_file = .(scenario_file),
    console = .(console)
  ))

  cmd <- if (identical(method, "docker")) {
    bquote({
      .(prep_expr)
      .(hash_expr)
      .(skip_check_expr)
      if (!.already_done) {
        .(run_and_archive_expr(run_docker_call))
      }
      .(collect_expr)
    })
  } else {
    bquote({
      .(prep_expr)
      .(hash_expr)
      .(skip_check_expr)
      if (!.already_done) {
        .(run_and_archive_expr(run_local_call))
      }
      .(collect_expr)
    })
  }

  targets::tar_target_raw(
    name = name_str,
    command = cmd,
    pattern = pattern_expr,
    packages = packages,
    library = library,
    format = "file",
    error = error,
    memory = memory,
    resources = resources,
    storage = storage,
    retrieval = retrieval,
    cue = cue,
    description = description
  )
}
