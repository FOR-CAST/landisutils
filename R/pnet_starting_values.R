#' PnET-Succession starting parameters by shade class and leaf type
#'
#' Looks up starting values for PnET species parameters in [pnet_table1]
#' (Table 1 of the PnET-Succession user guide), by each species' shade
#' tolerance and leaf type. These are a starting point for calibration when you
#' have no measured values or other priors for a species. Replace any column
#' with your own values before passing the table to
#' [prepPnETSpeciesParameters()].
#'
#' `MaxFracFol` is set equal to `FracFol`, as Table 1 advises ("Start by setting
#' this equal to FracFol, raise as needed").
#'
#' Water stress parameters `H1` to `H4` are not in Table 1. Give each species a
#' class in `water_class` and the classes' values in `water_table` to set them;
#' otherwise the extension's defaults apply (0, 3.64, 150 and 150; guide section
#' 8.13).
#'
#' @param species Character vector of unique species codes, written as the
#'   `SpeciesCode` column.
#' @param shade Each species' LANDIS-II shade tolerance code (`ShadeTolerance`
#'   in the core species file): a whole number from 1 (intolerant) to 5
#'   (tolerant). Fractional values are an error, not rounded.
#' @param leaf Each species' leaf type, `"deciduous"` or `"conifer"` (case is
#'   ignored).
#' @param water_class Optional character vector giving each species' water
#'   stress class, matching `water_table$class`.
#' @param water_table Optional `data.frame` with one row per water stress class:
#'   a `class` column and any of `H1`, `H2`, `H3` and `H4`, in metres of
#'   pressure head. Values must not decrease from `H1` to `H4`.
#'
#' @return A [tibble::tibble()] with one row per species, in input order, and
#'   columns `SpeciesCode`, `HalfSat`, `FolN`, `SLWmax`, `FracFol`,
#'   `MaxFracFol`, `FracBelowG`, `EstRad` and `BFolResp`, then the `H1` to `H4`
#'   columns `water_table` has, if it is given.
#'
#' @source LANDIS-II PnET-Succession v6.0 User Guide (January 21, 2026),
#'   Table 1, pp. 74--75, and section 8.13, p. 44; see [pnet_table1].
#'
#' @seealso [prepPnETSpeciesParameters()] to write the PnET species file.
#'
#' @family PnET calibration helpers
#'
#' @export
#' @examples
#' p <- pnet_starting_params(
#'   c("Pice_mar", "Popu_tre"),
#'   shade = c(2L, 1L),
#'   leaf = c("conifer", "deciduous")
#' )
#' p
#'
#' ## replace a Table 1 value with a measured one
#' p$FolN[p$SpeciesCode == "Pice_mar"] <- 1.2
#'
#' ## water stress parameters by class
#' wt <- data.frame(class = c("dry", "wet"), H3 = c(150, 105), H4 = c(160, 145))
#' pnet_starting_params(
#'   c("Pice_mar", "Popu_tre"),
#'   shade = c(2L, 1L),
#'   leaf = c("conifer", "deciduous"),
#'   water_class = c("wet", "dry"),
#'   water_table = wt
#' )
pnet_starting_params <- function(species, shade, leaf, water_class = NULL, water_table = NULL) {
  .pnetCheckSpecies(species)
  .pnetCheckLengths(species, shade = shade, leaf = leaf)
  shade <- .pnetCheckShade(species, shade)
  leaf <- tolower(leaf)
  bad <- is.na(leaf) | !leaf %in% c("deciduous", "conifer")
  if (any(bad)) {
    stop(
      "leaf must be \"deciduous\" or \"conifer\"; it is not for: ",
      paste0(species[bad], " (", leaf[bad], ")", collapse = ", ")
    )
  }
  h <- .pnetWaterParams(species, water_class, water_table)

  t1 <- landisutils::pnet_table1
  i <- match(paste(shade, leaf), paste(t1$shade, t1$leaf))
  out <- tibble::tibble(
    SpeciesCode = species,
    HalfSat = t1$HalfSat[i],
    FolN = t1$FolN[i],
    SLWmax = t1$SLWmax[i],
    FracFol = t1$FracFol[i],
    MaxFracFol = t1$FracFol[i],
    FracBelowG = t1$FracBelowG[i],
    EstRad = t1$EstRad[i],
    BFolResp = t1$BFolResp[i]
  )
  if (!is.null(h)) {
    out <- tibble::as_tibble(cbind(out, h))
  }
  out
}

#' PnET-Succession calibration targets by shade class
#'
#' Looks up Table 1's calibration targets in [pnet_table1] for each species'
#' shade tolerance: the upper limit for leaf area index and the wood biomass to
#' aim for at age 14. Like [pnet_starting_params()], these are a starting point
#' when you have no measured values or other priors; replace them with your
#' own targets where you have them. They are targets for checking calibration
#' runs, not PnET parameters, so they are not written to the species file.
#'
#' @inheritParams pnet_starting_params
#'
#' @return A [tibble::tibble()] with one row per species, in input order, and
#'   columns `SpeciesCode`, `lai_max` (upper limit for leaf area index, m2/m2)
#'   and `wood_age14` (wood biomass at age 14, g/m2).
#'
#' @source LANDIS-II PnET-Succession v6.0 User Guide (January 21, 2026),
#'   Table 1, pp. 74--75; see [pnet_table1].
#'
#' @family PnET calibration helpers
#'
#' @export
#' @examples
#' pnet_starting_targets(c("Pice_mar", "Abie_bal"), shade = c(2L, 5L))
pnet_starting_targets <- function(species, shade) {
  .pnetCheckSpecies(species)
  .pnetCheckLengths(species, shade = shade)
  shade <- .pnetCheckShade(species, shade)

  t1 <- landisutils::pnet_table1
  i <- match(shade, t1$shade)
  tibble::tibble(SpeciesCode = species, lai_max = t1$lai_max[i], wood_age14 = t1$wood_age14[i])
}

## Internal checks shared by the starting-value functions. Kept below the documented
## functions so that no roxygen block attaches to them.

.pnetCheckSpecies <- function(species) {
  if (!is.character(species) || length(species) == 0L || anyNA(species) || !all(nzchar(species))) {
    stop("species must be a character vector of species codes, with no NA or empty values")
  }
  dup <- unique(species[duplicated(species)])
  if (length(dup) > 0L) {
    stop("species codes must be unique; duplicated: ", paste(dup, collapse = ", "))
  }
  invisible(species)
}

.pnetCheckLengths <- function(species, ...) {
  args <- list(...)
  bad <- names(args)[lengths(args) != length(species)]
  if (length(bad) > 0L) {
    stop(
      paste(bad, collapse = ", "),
      " must have the same length as species (",
      length(species),
      ")"
    )
  }
  invisible(TRUE)
}

## LANDIS-II ShadeTolerance codes are whole numbers 1-5; a fractional value (e.g. LandR's
## 2.5) is an error rather than truncated, since truncation would silently change class.
.pnetCheckShade <- function(species, shade) {
  ok <- is.numeric(shade) & shade %in% 1:5
  if (!all(ok)) {
    stop(
      "shade must be a whole number from 1 (intolerant) to 5 (tolerant), ",
      "the LANDIS-II ShadeTolerance code; it is not for: ",
      paste0(species[!ok], " (", shade[!ok], ")", collapse = ", ")
    )
  }
  as.integer(shade)
}

## Per-species H1-H4 from a caller's table of water stress classes; NULL if neither
## argument is given.
.pnetWaterParams <- function(species, water_class, water_table) {
  if (is.null(water_class) && is.null(water_table)) {
    return(NULL)
  }
  if (is.null(water_table)) {
    stop("water_class is given without water_table")
  }
  if (is.null(water_class)) {
    stop("water_table is given without water_class")
  }
  .pnetCheckLengths(species, water_class = water_class)
  if (!is.data.frame(water_table) || !"class" %in% names(water_table)) {
    stop("water_table must be a data.frame with a `class` column")
  }
  hkeys <- paste0("H", 1:4)
  unknown <- setdiff(names(water_table), c("class", hkeys))
  if (length(unknown) > 0L) {
    stop(
      "unknown water_table columns: ",
      paste(unknown, collapse = ", "),
      ". Allowed: class, ",
      paste(hkeys, collapse = ", ")
    )
  }
  hcols <- intersect(hkeys, names(water_table))
  if (length(hcols) == 0L) {
    stop("water_table has none of the columns ", paste(hkeys, collapse = ", "))
  }

  cls <- as.character(water_table$class)
  dup <- unique(cls[duplicated(cls)])
  if (length(dup) > 0L) {
    stop("water_table has duplicated classes: ", paste(dup, collapse = ", "))
  }
  missing <- unique(water_class[!water_class %in% cls])
  if (length(missing) > 0L) {
    stop("water classes not in water_table: ", paste(missing, collapse = ", "))
  }

  h <- as.data.frame(water_table)[hcols]
  bad <- hcols[!vapply(h, \(x) is.numeric(x) && !anyNA(x), logical(1))]
  if (length(bad) > 0L) {
    stop("water_table columns must be numeric with no NA: ", paste(bad, collapse = ", "))
  }
  ## guide section 8.13: "successively larger", but its defaults set H3 = H4, so equal is allowed
  if (length(hcols) > 1L) {
    decreasing <- apply(as.matrix(h), 1L, \(x) any(diff(x) < 0))
    if (any(decreasing)) {
      stop(
        "H1 to H4 must not decrease (guide section 8.13); they do for water class: ",
        paste(cls[decreasing], collapse = ", ")
      )
    }
  }
  h <- h[match(water_class, cls), , drop = FALSE]
  rownames(h) <- NULL
  h
}
