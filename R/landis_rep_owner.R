## Which host is running a replicate.
##
## A replicate's container name is derived from its run directory, and Docker refuses a second
## container of that name, so on one host a second dispatch of a replicate adopts the run in
## progress (landis_run_docker()). Docker names are local to a host, though, and the run directory of
## a replicate staged on local scratch has the same path on every host. A dispatch to another host
## would therefore start a second run of the replicate from its first timestep. The owner record is
## what that host can see instead: landis_run_docker() writes it to the replicate's shared
## destination while the run is in progress, and landis_rep_is_current(), the check tar_landis() makes
## before it stages a run, refuses a replicate whose record names another host.

.rep_owner_basename <- ".landis_run_owner.json"

.rep_owner_file <- function(dir) {
  file.path(dir, .rep_owner_basename)
}

## This host's name as it is written into, and compared with, an owner record.
.host_name <- function() {
  Sys.info()[["nodename"]]
}

## The record in `file`, or NULL when there is none or it cannot be read.
.read_rep_owner <- function(file) {
  if (!file.exists(file)) {
    return(NULL)
  }
  rec <- tryCatch(jsonlite::read_json(file), error = function(e) NULL)
  if (!is.list(rec) || !is.character(rec$host) || length(rec$host) != 1L) {
    return(NULL)
  }
  rec$file <- file
  rec
}

## Record that this host runs `container` in `run_dir`, in `owner_dir`. Written to a temporary file
## and renamed, so a reader never sees half a record. Another host's record there means that host
## passed tar_landis()'s check in the moments since this one did; there is no lock to stop that,
## so it is reported, and the record replaced.
.write_rep_owner <- function(owner_dir, container, run_dir) {
  fs::dir_create(owner_dir)
  old <- .read_rep_owner(.rep_owner_file(owner_dir))
  if (!is.null(old) && !identical(old$host, .host_name())) {
    warning(
      "replicate in ",
      owner_dir,
      " was also recorded as running on host ",
      old$host,
      " (started ",
      old$started %||% "unknown",
      "); it may now run twice.",
      call. = FALSE
    )
  }
  rec <- list(
    host = .host_name(),
    container = container,
    run_dir = as.character(run_dir),
    pid = Sys.getpid(),
    started = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  )
  tmp <- tempfile(".landis_run_owner_", tmpdir = owner_dir, fileext = ".tmp")
  jsonlite::write_json(rec, tmp, auto_unbox = TRUE, pretty = TRUE)
  if (!file.rename(tmp, .rep_owner_file(owner_dir))) {
    unlink(tmp)
    stop("could not rename ", tmp, " to ", .rep_owner_file(owner_dir), call. = FALSE)
  }
  invisible(.rep_owner_file(owner_dir))
}

## Remove the record in `owner_dir` if it is this host's record of `container`; leave any other.
.clear_rep_owner <- function(owner_dir, container) {
  rec <- .read_rep_owner(.rep_owner_file(owner_dir))
  if (!is.null(rec) && identical(rec$host, .host_name()) && identical(rec$container, container)) {
    unlink(rec$file)
  }
  invisible(NULL)
}

#' Which host is running a LANDIS-II replicate
#'
#' [landis_run_docker()] keeps a record of the run it starts, naming the host, the container and
#' the run directory, while the run is in progress: in `stream_to`, the replicate's shared
#' destination, when there is one, and otherwise in the run directory. For a replicate that
#' [tar_landis()] runs on local scratch, that is `<rep_dir>.partial`; for one it runs in place, it
#' is `rep_dir` itself. The record is removed when [landis_run_docker()] returns or errors with no
#' container of the name running, and [landis_archive_rep()] never publishes it. A record that
#' outlives its run therefore means the process waiting on the container was killed while the
#' container ran, which is how a run is left running with no worker attached to it.
#'
#' `landis_check_rep_owner()` errors when the record names another host. A replicate staged on
#' local scratch has the same run directory, and so the same container name, on every host, but
#' Docker sees only its own host's containers: without this check, the replicate dispatched to
#' another host would start again from its first timestep beside the run in progress, and both
#' would write to the same shared destination. On the host that holds the run,
#' [landis_run_docker()] adopts it while its container runs.
#' [landis_rep_is_current()] makes this check, so [tar_landis()] makes it before it stages anything.
#'
#' The record does not expire. Nothing another host can see distinguishes a container still
#' running with no worker attached, the case the record exists for, from one that has exited, so
#' a record left behind by a run that has ended keeps the replicate off other hosts until the run
#' is finished by hand on its host, or the record is deleted. Finishing it means what
#' [tar_landis()] does after a run: write `log/input_hash.json` in the run directory with
#' [landis_input_hash()], then, for a run on scratch, move it into place with
#' [landis_archive_rep()]. [landis_archive_rep()] alone is not enough: without the hash the
#' replicate is not current, and the next dispatch simulates it again. Runs started by a
#' landisutils version without the record are not protected.
#'
#' @param rep_dir Character(1). The replicate's final directory, as [tar_landis()] names it
#'   (`<scenario_dir>/repNN`).
#' @param host Character(1). The host to check for; by default this one.
#'
#' @return `landis_rep_owner()`: the record, a list with `host`, `container`, `run_dir`, `pid`,
#'   `started` and `file`, or `NULL` when there is none. `landis_check_rep_owner()`: the same,
#'   invisibly, when the replicate is not running on another host.
#' @export
landis_rep_owner <- function(rep_dir) {
  for (dir in c(paste0(rep_dir, ".partial"), rep_dir)) {
    rec <- .read_rep_owner(.rep_owner_file(dir))
    if (!is.null(rec)) {
      return(rec)
    }
  }
  NULL
}

#' @rdname landis_rep_owner
#' @export
landis_check_rep_owner <- function(rep_dir, host = .host_name()) {
  rec <- landis_rep_owner(rep_dir)
  if (!is.null(rec) && !identical(rec$host, host)) {
    stop(errorCondition(
      sprintf(
        paste0(
          "LANDIS-II replicate %s has a run recorded on host %s (container %s in %s, started ",
          "%s), and this is %s. Starting it here would run it a second time from the beginning. ",
          "While that container runs, only a worker on %s can take the replicate over, by ",
          "adopting the run. Once it has exited, finish it on %s before the replicate is ",
          "dispatched again: write log/input_hash.json in its run directory with ",
          "landis_input_hash(), as tar_landis() does, then, for a run on scratch, move it into ",
          "place with landis_archive_rep(). Or delete %s to simulate the replicate again."
        ),
        rep_dir,
        rec$host,
        rec$container %||% "unknown",
        rec$run_dir %||% "unknown",
        rec$started %||% "unknown",
        host,
        rec$host,
        rec$host,
        rec$file
      ),
      class = "landis_rep_owned_elsewhere",
      call = NULL
    ))
  }
  invisible(rec)
}
