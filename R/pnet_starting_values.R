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
#' this equal to `FracFol` raise as needed").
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
#'   pressure head. Values must not decrease from `H1` to `H4`; columns not
#'   given are checked as the extension's defaults (0, 3.64, 150 and 150).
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
#' Looks up the calibration targets of Table 1 in [pnet_table1] for each
#' species' shade tolerance: the upper limit for leaf area index and the wood biomass to
#' aim for at age 14. Like [pnet_starting_params()], these are a starting point
#' when you have no measured values or other priors; replace them with your
#' own targets where you have them. They are targets for checking calibration
#' runs, not PnET parameters, so they are not written to the species file.
#'
#' @inheritParams pnet_starting_params
#'
#' @return A [tibble::tibble()] with one row per species, in input order, and
#'   columns `SpeciesCode`, `lai_max` (upper limit for leaf area index)
#'   and `wood_age14` (wood biomass at age 14, g m-2).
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

#' PnET-Succession temperature parameters from range-edge Tday
#'
#' Starting values for `PsnTMin`, `PsnTOpt` and `PsnTMax` from mean daytime
#' temperature (Tday) at each species' range edges and centre, following the
#' calibration appendix of the PnET-Succession user guide (steps 5 to 7, p. 72):
#'
#' - `PsnTMin` = April Tday at the northern range boundary / 4 (step 5);
#' - `PsnTOpt` = July Tday at the range centre - `opt_offset` (step 6: "subtracting
#'   a degree or two from the July Tday value");
#' - `PsnTMax` = July Tday at the southern range boundary + `max_offset` (step 7:
#'   "I typically add 4 degrees").
#'
#' The primary rule of step 6 is the mean Tday of the three warmest months at the
#' range centre; pass that as `tday_july_centre` with `opt_offset = 0` to use
#' it. A negative April Tday gives a negative `PsnTMin`, which the extension
#' accepts. For the most realistic response to high temperature, step 7
#' advises `DTemp = true` in the generic parameters file. The guide notes that
#' `PsnTMax` is typically not above about 37 degrees C (section 8.18).
#'
#' All three temperatures are Tday, not daily maxima: the extension compares
#' these parameters to Tday.
#'
#' @inheritParams pnet_starting_params
#' @param tday_april_north April mean daytime temperature (degrees C) at each
#'   species' northern range boundary.
#' @param tday_july_centre July mean daytime temperature (degrees C) at the
#'   centre of each species' range.
#' @param tday_july_south July mean daytime temperature (degrees C) at each
#'   species' southern range boundary.
#' @param opt_offset Degrees subtracted from `tday_july_centre` to give
#'   `PsnTOpt`. A single number.
#' @param max_offset Degrees added to `tday_july_south` to give `PsnTMax`. A
#'   single number.
#'
#' @return A [tibble::tibble()] with one row per species, in input order, and
#'   columns `SpeciesCode`, `PsnTMin`, `PsnTOpt` and `PsnTMax` (degrees C). It
#'   is an error if `PsnTOpt` is not above `PsnTMin` or `PsnTMax` is not above
#'   `PsnTOpt` (sections 8.17 and 8.18).
#'
#' @source LANDIS-II PnET-Succession v6.0 User Guide (January 21, 2026),
#'   appendix steps 5 to 7, p. 72, and sections 8.16 to 8.18, p. 45,
#'   <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/blob/a1b02ac/deploy/docs/LANDIS-II%20PnET-Succession%20v6.0%20User%20Guide%20Jan21%202026.pdf>.
#'
#' @seealso [prepPnETSpeciesParameters()] to write the PnET species file.
#'
#' @family PnET calibration helpers
#'
#' @export
#' @examples
#' pnet_temperature_params(
#'   c("Pice_mar", "Popu_tre"),
#'   tday_april_north = c(4, 6),
#'   tday_july_centre = c(18, 20),
#'   tday_july_south = c(24, 26)
#' )
pnet_temperature_params <- function(
  species,
  tday_april_north,
  tday_july_centre,
  tday_july_south,
  opt_offset = 1.5,
  max_offset = 4
) {
  .pnetCheckSpecies(species)
  .pnetCheckLengths(
    species,
    tday_april_north = tday_april_north,
    tday_july_centre = tday_july_centre,
    tday_july_south = tday_july_south
  )
  .pnetCheckNumbers(
    tday_april_north = tday_april_north,
    tday_july_centre = tday_july_centre,
    tday_july_south = tday_july_south,
    opt_offset = opt_offset,
    max_offset = max_offset
  )
  if (length(opt_offset) != 1L || length(max_offset) != 1L) {
    stop("opt_offset and max_offset must each be a single number")
  }

  tmin <- tday_april_north / 4
  topt <- tday_july_centre - opt_offset
  tmax <- tday_july_south + max_offset
  vals <- paste0(species, " (PsnTMin ", tmin, ", PsnTOpt ", topt, ", PsnTMax ", tmax, ")")
  bad <- topt <= tmin
  if (any(bad)) {
    stop(
      "PsnTOpt must be greater than PsnTMin (guide section 8.17); it is not for: ",
      paste(vals[bad], collapse = ", ")
    )
  }
  bad <- tmax <= topt
  if (any(bad)) {
    stop(
      "PsnTMax must be greater than PsnTOpt (guide section 8.18); it is not for: ",
      paste(vals[bad], collapse = ", ")
    )
  }
  tibble::tibble(SpeciesCode = species, PsnTMin = tmin, PsnTOpt = topt, PsnTMax = tmax)
}

#' PnET-Succession senescence starting values from longevity
#'
#' Starting values for `PsnAgeRed` and `Longevity`, which together set how
#' photosynthesis declines with cohort age. PnET-Succession reduces
#' photosynthesis by
#'
#' `fAge = max(0, 1 - (Age / Longevity)^PsnAgeRed)`
#'
#' (`Library-PnET-Cohort`, `src/Cohort.cs`, line 294). Following the analytical
#' start of Clement Hardy's PnET-Succession calibration tool, this function
#' sets `fAge` to 0.9 at `typical_age`, where decline begins, and to 0.6 at
#' `max_age`, which Hardy's tool treats as the age of death:
#'
#' - `PsnAgeRed = log(4) / log(max_age / typical_age)`;
#' - `Longevity = typical_age / 0.1^(1 / PsnAgeRed)`, rounded to whole years.
#'
#' Alternatively, give one `psn_age_red` for all species; `Longevity` is then
#' set so that decline starts at `typical_age`. Hardy's tool goes on to bound
#' `PsnAgeRed` and refine both values by simulation; this function gives only
#' the analytical start.
#'
#' In the model itself a cohort dies when its non-structural carbon falls
#' below 1% of its other biomass pools (guide section 8.14, p. 45), not at a
#' set `fAge`. The guide's calibration appendix (item 17, p. 75) notes that
#' leaf area declines once `fAge` falls below about 0.6.
#'
#' `Longevity` is the age at which `fAge` reaches 0, so it is always greater
#' than `max_age`. Section 8.14 asks for longevity "under optimal conditions
#' because the various reduction factors will combine to almost always result
#' in cohort death prior to the specified longevity age". `Longevity` belongs
#' in the LANDIS-II core species file, not the PnET species file; `PsnAgeRed`
#' belongs in the PnET species file.
#'
#' @inheritParams pnet_starting_params
#' @param typical_age Each species' typical lifespan, in years (Hardy's
#'   "typical mortality"): the age at which photosynthesis starts to decline.
#' @param max_age Each species' maximum age, in years (Hardy's "maximum
#'   mortality"). Must be greater than `typical_age`.
#' @param psn_age_red A single `PsnAgeRed` value for all species, used instead
#'   of `max_age`. Give exactly one of `max_age` and `psn_age_red`.
#'
#' @return A [tibble::tibble()] with one row per species, in input order, and
#'   columns `SpeciesCode`, `PsnAgeRed` and `Longevity` (integer years).
#'
#' @source Age reduction: `Library-PnET-Cohort` `src/Cohort.cs`, line 294
#'   (commit `b45008f`),
#'   <https://github.com/LANDIS-II-Foundation/Library-PnET-Cohort/blob/b45008f/src/Cohort.cs#L294>.
#'   Senescence rule: C. Hardy, PnET-Succession calibration tool,
#'   `calibrate_senescence()` in
#'   `calibrationJupyterBook/StartingCalibrationTest/functionsForCalibration.py`,
#'   lines 8330--8331 (commit `3eb0b2c`),
#'   <https://github.com/Klemet/PnET-Succession_Calibration_Tool>.
#'   Re-implemented here, not copied.
#'
#' @seealso [prepPnETSpeciesParameters()] to write the PnET species file.
#'
#' @family PnET calibration helpers
#'
#' @export
#' @examples
#' pnet_senescence_start(
#'   c("Pice_mar", "Popu_tre"),
#'   typical_age = c(150, 80),
#'   max_age = c(250, 120)
#' )
#'
#' pnet_senescence_start(c("Pice_mar", "Popu_tre"), c(150, 80), psn_age_red = 3)
pnet_senescence_start <- function(species, typical_age, max_age = NULL, psn_age_red = NULL) {
  .pnetCheckSpecies(species)
  .pnetCheckLengths(species, typical_age = typical_age)
  .pnetCheckNumbers(typical_age = typical_age)
  if (any(typical_age <= 0)) {
    stop("typical_age must be greater than 0")
  }
  if (is.null(max_age) == is.null(psn_age_red)) {
    stop("give exactly one of max_age and psn_age_red")
  }

  if (!is.null(max_age)) {
    .pnetCheckLengths(species, max_age = max_age)
    .pnetCheckNumbers(max_age = max_age)
    bad <- max_age <= typical_age
    if (any(bad)) {
      stop(
        "max_age must be greater than typical_age; it is not for: ",
        paste0(species[bad], " (", typical_age[bad], ", ", max_age[bad], ")", collapse = ", ")
      )
    }
    psn_age_red <- log(4) / log(max_age / typical_age)
  } else {
    .pnetCheckNumbers(psn_age_red = psn_age_red)
    if (length(psn_age_red) != 1L || psn_age_red <= 0) {
      stop("psn_age_red must be a single number greater than 0")
    }
    psn_age_red <- rep(psn_age_red, length(species))
  }

  longevity <- round(typical_age / 0.1^(1 / psn_age_red))
  bad <- longevity > .Machine$integer.max
  if (any(bad)) {
    stop(
      "Longevity is too large to store as whole years; PsnAgeRed is too small for: ",
      paste0(species[bad], " (PsnAgeRed ", signif(psn_age_red[bad], 4), ")", collapse = ", ")
    )
  }
  tibble::tibble(
    SpeciesCode = species,
    PsnAgeRed = psn_age_red,
    Longevity = as.integer(longevity)
  )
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
  ## guide section 8.13: "successively larger", but its defaults set H3 = H4, so equal is allowed.
  ## Columns not given take the extension's defaults (deploy/Defaults/
  ## PnETGenericDefaultParameters.txt), so the check uses them too: ComputeFWater()
  ## (Library-PnET-Cohort src/Cohort.cs) returns nonsense, without an error, when H decreases.
  hdefaults <- c(H1 = 0, H2 = 3.64, H3 = 150, H4 = 150)
  full <- matrix(hdefaults, nrow(h), 4L, byrow = TRUE, dimnames = list(NULL, hkeys))
  full[, hcols] <- as.matrix(h)
  decreasing <- apply(full, 1L, \(x) any(diff(x) < 0))
  if (any(decreasing)) {
    vals <- apply(full, 1L, \(x) paste(hkeys, x, collapse = ", "))
    stop(
      "H1 to H4 must not decrease (guide section 8.13; columns not given take the ",
      "extension's defaults, H1 0, H2 3.64, H3 150, H4 150); they do for water class: ",
      paste0(cls[decreasing], " (", vals[decreasing], ")", collapse = ", ")
    )
  }
  h <- h[match(water_class, cls), , drop = FALSE]
  rownames(h) <- NULL
  h
}

.pnetCheckNumbers <- function(...) {
  args <- list(...)
  ok <- vapply(args, \(x) is.numeric(x) && length(x) > 0L && all(is.finite(x)), logical(1))
  if (!all(ok)) {
    stop(paste(names(args)[!ok], collapse = ", "), " must be numeric with no NA or infinite values")
  }
  invisible(TRUE)
}
