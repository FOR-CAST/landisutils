#' Format a vector of keyword names for inline `roxygen2` use
#'
#' Wraps each element in backticks (so `roxygen2` markdown renders each
#' key as `\code{}` in the generated `.Rd`, which also keeps these
#' identifiers out of `spelling::spell_check_package()`) and joins with
#' `, `. Intended for inline expansion via `` `r .fmtKeys(.someKeys)` ``
#' so users see the literal allowed values in the rendered manual rather
#' than a reference to a non-exported internal vector.
#'
#' @param x Character vector of keyword names.
#'
#' @return A single character string.
#'
#' @keywords internal
.fmtKeys <- function(x) {
  paste(sprintf("`%s`", x), collapse = ", ")
}

#' Require an optional (`Suggests`) package, with an actionable error
#'
#' Several capabilities here rest on packages that most users of this one never
#' touch: reading Arrow datasets, drawing plots, recomputing fire weather. Those
#' live in `Suggests` rather than `Imports` so installing this package does not
#' drag them in -- `arrow` alone is 99 MB, and `cffdrs` pulls 16 packages nothing
#' else needs. Call this at the top of any exported function that reaches one, so
#' a missing package produces a message naming what to install rather than a bare
#' "there is no package called ..." from somewhere deep in the call stack.
#'
#' @param pkg Character. The package needed.
#' @param what Character. What the caller was trying to do, phrased to read after
#'   a subject: `"Reading a parquet dataset"`.
#'
#' @return Invisibly `TRUE`; called for its side effect of stopping.
#'
#' @keywords internal
.need <- function(pkg, what) {
  missing <- pkg[!vapply(pkg, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0L) {
    stop(
      what,
      " requires the ",
      paste(sprintf("'%s'", missing), collapse = " and "),
      if (length(missing) > 1L) " packages." else " package.",
      "\nInstall with: install.packages(",
      if (length(missing) > 1L) {
        paste0("c(", paste(sprintf('"%s"', missing), collapse = ", "), ")")
      } else {
        sprintf('"%s"', missing)
      },
      ")",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

## Collect problems with a LANDIS-II input and stop once, listing all of them (internal).
## `add(bad, what, ids, detail)` records "what: id (detail), ..." for the elements where `bad` is
## TRUE (NA counts as FALSE); `ids` and `detail` are the same length as `bad`.
## `stop_if_any(subject)` stops with every problem recorded so far. Long lists are cut to the first
## 10 items.
.landisProblems <- function() {
  msgs <- character(0)
  list(
    add = function(bad, what, ids, detail = NULL) {
      bad <- bad & !is.na(bad)
      if (any(bad)) {
        items <- if (is.null(detail)) ids[bad] else paste0(ids[bad], " (", detail[bad], ")")
        if (length(items) > 10L) {
          items <- c(items[1:10], sprintf("... (%d in all)", length(items)))
        }
        msgs <<- c(msgs, paste0(what, ": ", paste(items, collapse = ", ")))
      }
      invisible(NULL)
    },
    messages = function() msgs,
    stop_if_any = function(subject) {
      if (length(msgs) > 0L) {
        stop(
          subject,
          " that LANDIS-II would reject:\n",
          paste0("  ", msgs, collapse = "\n"),
          call. = FALSE
        )
      }
      invisible(NULL)
    }
  )
}

## One number from `lo` to `hi`, the check a LANDIS-II parser's VerifyRange() makes; `whole` also
## requires a whole number. NULL passes, for an optional field left unset. Stops naming the field and
## the value. The value must be finite: LANDIS-II reads numbers with .NET's double.Parse and
## int.Parse (Library-Utilities 1293ebe, src/input/InputValues.cs:22-36), which do not read the
## "Inf" R writes.
.checkValue <- function(value, name, lo = -Inf, hi = Inf, whole = FALSE) {
  if (is.null(value)) {
    return(invisible(NULL))
  }
  ok <- is.numeric(value) && length(value) == 1L && is.finite(value) && value >= lo && value <= hi
  if (!ok || (whole && value != round(value))) {
    inf <- is.numeric(value) && length(value) == 1L && is.infinite(value)
    stop(
      name,
      " must be ",
      if (inf) "a finite " else "a ",
      if (whole) "whole number" else "number",
      .rangeText(lo, hi),
      "; got ",
      paste(format(value), collapse = ", "),
      call. = FALSE
    )
  }
  invisible(value)
}

## " from lo to hi", " of lo or more" or " of hi or less" for a message, "" when unbounded.
.rangeText <- function(lo = -Inf, hi = Inf) {
  num <- function(x) format(x, scientific = FALSE, trim = TRUE)
  if (is.finite(lo) && is.finite(hi)) {
    paste0(" from ", num(lo), " to ", num(hi))
  } else if (is.finite(lo)) {
    paste0(" of ", num(lo), " or more")
  } else if (is.finite(hi)) {
    paste0(" of ", num(hi), " or less")
  } else {
    ""
  }
}

## Which values of `x` are whole numbers from `lo` to `hi`, as LANDIS-II's integer readers take them
## (Library-Utilities 1293ebe, src/input/ParseMethodWrapper.cs:32-74). NA and text that is not a
## number fail.
.wholeIn <- function(x, lo, hi) {
  v <- suppressWarnings(as.numeric(as.character(x)))
  !is.na(v) & v >= lo & v <= hi & v == round(v)
}

## A `{variable}` file-name template, checked as Library-Utilities 1293ebe checks it
## (src/OutputPath.cs:34-123): a variable is the text from `{` to the next `}`, `{LEFT-BRACE}`
## stands for a brace, every other variable must be in `known`, and each in `required` must appear.
## NULL passes. Stops naming the parameter `name`.
.checkTemplate <- function(x, name, known = "timestep", required = "timestep") {
  if (is.null(x)) {
    return(invisible(NULL))
  }
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    stop(name, " must be one file-name template", call. = FALSE)
  }
  vars <- regmatches(x, gregexpr("\\{[^}]*\\}", x))[[1L]]
  vars <- setdiff(substring(vars, 2L, nchar(vars) - 1L), "LEFT-BRACE")
  unknown <- setdiff(vars, known)
  if (length(unknown) > 0L) {
    stop(
      name,
      ": unknown template variable ",
      paste0("{", unknown, "}", collapse = ", "),
      "; got ",
      x,
      call. = FALSE
    )
  }
  missing <- setdiff(required, vars)
  if (length(missing) > 0L) {
    stop(
      name,
      ": the template must include ",
      paste0("{", missing, "}", collapse = ", "),
      "; got ",
      x,
      call. = FALSE
    )
  }
  invisible(x)
}

#' @keywords internal
.checkPath <- function(path) {
  path <- fs::path_norm(path) |> fs::dir_create()

  return(path)
}

#' @keywords internal
.relPath <- function(path, start = ".") {
  if (is.null(path)) {
    return(NULL)
  }
  vapply(
    path,
    function(p) if (is.na(p)) NA_character_ else fs::path_rel(p, start),
    character(1),
    USE.NAMES = FALSE
  )
}

#' @keywords internal
landisutilsVersion <- function() {
  packageVersion("landisutils")
}

#' @keywords internal
landisutilsHeader <- function() {
  ## NB: NO timestamp here. Generated files must be byte-reproducible so that
  ## tar_landis()'s input-hash skip-check is stable across re-writes of an
  ## unchanged scenario -- a timestamp would change the hash on every rebuild and
  ## needlessly re-run every replicate. The package version is kept, as a
  ## record of what wrote the file; landis_rep_is_current() accepts a replicate whose
  ## inputs differ only in it (.landisutils_stamp()), so a rewrite under another version
  ## that leaves the content as it was does not re-run replicates. The fire calibration's
  ## template digest (.template_file_digest()) leaves the version out on the same rule.
  c(
    glue::glue(">> generated by `landisutils` (v{landisutilsVersion()})"),
    glue::glue(">> do not edit by hand; manual changes to this file may be overwritten"),
    glue::glue("")
  )
}

## The version stamp landisutilsHeader() opens a file with, from `>>` to the closing parenthesis,
## or NA when `path` does not open with one. Reads only the first 128 bytes, so binary files cost
## nothing.
.landisutils_stamp <- function(path) {
  prefix <- charToRaw(">> generated by `landisutils` (v")
  head <- readBin(path, "raw", 128L)
  if (length(head) <= length(prefix) || !identical(head[seq_along(prefix)], prefix)) {
    return(NA_character_)
  }
  close <- match(charToRaw(")"), head[-seq_along(prefix)])
  if (is.na(close) || close == 1L) {
    return(NA_character_)
  }
  if (!all(head[length(prefix) + seq_len(close - 1L)] %in% charToRaw("0123456789."))) {
    return(NA_character_)
  }
  rawToChar(head[seq_len(length(prefix) + close)])
}

#' Write a LANDIS-II `LandisData` header block
#'
#' Emits the `landisutils` auto-generated file header followed by the
#' `LandisData  "<x>"` line and a blank line. Every LANDIS-II input file
#' starts with this block.
#'
#' @param x Character. The `LandisData` value (extension or scenario name).
#'
#' @template return_insert
#'
#' @export
insertLandisData <- function(x) {
  c(landisutilsHeader(), glue::glue("LandisData  \"{x}\""), glue::glue(""))
}

#' Specify an input parameter value for an extension
#'
#' @param type Character, specifying the parameter type (i.e., the LANDIS-II name for the input).
#'
#' @param value A single parameter value of integer, numeric, or character type.
#'   A character value is written in double quotes, with inner `"` escaped, when
#'   it is empty, contains whitespace or starts with a quote. A value containing
#'   `<<` (a LANDIS-II comment) is refused.
#'
#' @param blank_line Logical. Should a blank line be added after the line?
#'
#' @template return_insert
#'
#' @export
insertValue <- function(type, value, blank_line = TRUE) {
  stopifnot(length(value) == 1)

  if (!is.na(value)) {
    if (is.character(value)) {
      ## The Landis.Utilities reader (Library-Utilities 1293ebe): `<<` starts a comment anywhere in
      ## a line (Library-Core src/Core/Data.cs:58-70); a value starting with a quote is read to the
      ## next same quote, with only \" and \' as escapes; any other value is one word, quotes and
      ## all; an empty value fails as "Missing value" (src/String.cs:50-96, src/input/InputLine.cs).
      if (grepl("<<", value, fixed = TRUE)) {
        stop(type, ": `<<` starts a comment in LANDIS-II files; got ", value, call. = FALSE)
      }
      if (!nzchar(value) || grepl("[[:space:]]", value) || grepl("^['\"]", value)) {
        if (grepl("\\\\('|$)", value)) {
          stop(
            type,
            ": a backslash before ' or at the end of a quoted value is dropped by LANDIS-II; got ",
            value,
            call. = FALSE
          )
        }
        quoted <- gsub("\"", "\\\"", value, fixed = TRUE)
        out <- glue::glue("{type}    \"{quoted}\"")
      } else {
        out <- glue::glue("{type}    {value}")
      }
    } else {
      out <- glue::glue("{type}    {format(value, digits = 8, scientific = FALSE)}")
    }

    if (isTRUE(blank_line)) {
      out <- c(out, glue::glue(""))
    }
  } else {
    out <- ""
  }

  out
}

#' Specify an input file for an extension
#'
#' Emits a `<type>  <file>` line. `NULL` (and length-zero) input is treated
#' as "parameter omitted" and produces no output, matching how
#' [insertValue()] handles `NA`.
#'
#' @param type Character, specifying the parameter type (i.e., the LANDIS-II name for the input).
#'
#' @template param_file
#'
#' @template return_insert
#'
#' @export
insertFile <- function(type, file) {
  if (is.null(file) || length(file) == 0L) {
    return("")
  }

  insertValue(type, file)
}

#' Convert logical to a LANDIS-II yes/no or true/false token
#'
#' LANDIS-II input files mostly use the strings `"yes"` and `"no"` for
#' boolean parameters, but a few extensions (e.g. Magic Harvest's
#' `NoHarvestReInitialization`) require `"true"` / `"false"` instead.
#'
#' @param x one of `TRUE`, `FALSE`, `"Y"`, `"N"`, `"yes"`, `"no"`,
#'   `"T"`, `"F"`, `"true"`, `"false"` (case-insensitive).
#'
#' @return
#' - `yesno()`: character `"yes"` or `"no"`.
#' - `truefalse()`: character `"true"` or `"false"`.
#'
#' @export
#' @rdname yesno
yesno <- function(x) {
  stopifnot(
    "x must be one of TRUE, FALSE, 'Y', 'N', 'yes', or 'no'." = length(x) == 1 &&
      !is.null(x) &&
      !is.na(x)
  )

  if (is.character(x)) {
    x <- tolower(x)

    if (x %in% c("yes", "y", "true", "t")) {
      x <- TRUE
    } else if (x %in% c("no", "n", "false", "f")) {
      x <- FALSE
    } else {
      stop("x must be one of TRUE, FALSE, 'Y', 'N', 'yes', 'no', 'true', or 'false'.")
    }
  }

  ifelse(isTRUE(x), "yes", "no")
}

#' @export
#' @rdname yesno
truefalse <- function(x) {
  ifelse(yesno(x) == "yes", "true", "false")
}

## Drop the Dynamic Fire summary log's initial timestep.
##
## The summary log reports Time 0 -- the landscape's initial state, written before any disturbance
## -- and it necessarily carries zero fires. Left in, `n_fires_by_year` has `sim_years + 1` rows and
## that row does damage twice: it is a spurious year in every rate denominator (understating the
## simulated annual rate by sim_years/(sim_years+1), which is 9% on a 10-year trial), and a spurious
## zero in every plotted distribution. The plotting harm scales with how far a zero sits from the
## mean, so it is worst exactly where the fire regime is most active: on a landscape averaging ~28
## fires/yr one such zero per replicate cut the plotted standard deviation nearly in half.
##
## Applied at the parser so the row never reaches a consumer, AND defensively in the consumers, so
## that summaries CACHED before this fix are corrected on read rather than silently scoring wrong.
## Idempotent: filtering a table that has no Time 0 row is a no-op.
.drop_initial_timestep <- function(x) {
  if (is.null(x) || !is.data.frame(x) || nrow(x) == 0L || !("year" %in% names(x))) {
    return(x)
  }
  x[!is.na(x$year) & x$year > 0L, , drop = FALSE]
}

## The components `loss_from_stats()` scores, in the order it assembles them. Defined once so
## the weight validation there and the `cfg$weights` check in `calibrate_dynamic_fire()` cannot drift
## apart -- they did once before, when `size_tail` existed for four releases without being added to
## the whitelist and was silently stripped from every cfg$weights.
.LOSS_COMPONENTS <- c(
  "count",
  "size",
  "size_tail",
  "area_fuel",
  "severity",
  "mortality",
  "area_burned",
  "size_p99"
)

## What `L_area_burned` scores when a replicate set burns nothing at all. `log10(0)` is `-Inf`, and
## DEoptim cannot rank an infinite objective against a finite one, so the no-fire case needs a
## finite value. Three log units reads as "a thousandfold short", which is worse than any real
## disagreement this component produces and still comparable with the other components.
.AREA_BURNED_NO_FIRE <- 3.0

## Is a named weight present and positive?
##
## `w[nm]` on a named numeric vector returns a named `NA` when `nm` is absent, NOT `NULL`, so the
## obvious `(w[nm] %||% 0) > 0` evaluates to `NA` and the enclosing `if` fails with "missing value
## where TRUE/FALSE needed". `cfg$weights` is whatever the caller supplied, so any component the
## caller omitted hits this -- which is every component for a caller who weights only the ones it
## cares about. The `%||%` form survived only because the checks that used it happened to be
## written for components the existing callers all named.
.weight_gt0 <- function(w, nm) {
  v <- suppressWarnings(as.numeric(w[nm]))
  length(v) == 1L && !is.na(v) && v > 0
}

## Warn at most once per R session for each `id`.
##
## For a condition that belongs to a stored object rather than to one call: scoring a stored
## replicate set calls the scorer for every candidate or figure that reads it, and the same warning
## on every call buries everything else in the log. Tests that expect the warning clear the record
## first, since another test in the same process may already have raised it.
.warned_once <- new.env(parent = emptyenv())

.warn_once <- function(id, ...) {
  if (isTRUE(.warned_once[[id]])) {
    return(invisible(FALSE))
  }
  assign(id, TRUE, envir = .warned_once)
  warning(..., call. = FALSE)
  invisible(TRUE)
}
