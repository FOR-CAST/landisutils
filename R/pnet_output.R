#' Read PnET-Succession site output
#'
#' Reads the monthly site tables (`Site.csv`) PnET-Succession writes for each
#' output site named in its `PNEToutputsites` file. They are looked for in
#' `Output/PNEToutputsites/<site>/`, where the PnET-Succession source puts
#' them, and then in `Output/<site>/`, where the released LANDIS-II v8 images
#' write them.
#'
#' @param run_dir Path to the directory the scenario ran in.
#'
#' @param sites Character. Output sites to read; `NULL` (the default) reads
#'   them all. Naming a site with no output is an error that lists the sites
#'   present.
#'
#' @returns A tibble with one row per site and month: `site`, then the table's
#'   columns, beginning `time`, `year` and `month`. Column names are cleaned:
#'   units are removed and names are converted to snake_case (`Tday(C)` becomes
#'   `tday`, `PotentialEvaporation(mm)` becomes `potential_evaporation`); see
#'   [pnet_output_units()] for the units.
#'
#' @family PnET Succession helpers
#'
#' @export
read_pnet_site_output <- function(run_dir, sites = NULL) {
  dirs <- .pnetSiteDirs(run_dir, sites)
  out <- lapply(names(dirs), function(s) {
    x <- .pnetReadCsv(file.path(dirs[[s]], "Site.csv"))
    cbind(data.table::data.table(site = rep(s, nrow(x))), x)
  })
  tibble::as_tibble(data.table::rbindlist(out, fill = TRUE))
}

#' Read PnET-Succession cohort output
#'
#' Reads the monthly cohort tables PnET-Succession writes at each output site:
#' `Cohort_<species>_<birth year>.csv` for a cohort, and `Cohort_<species>.csv`
#' for a cohort created during spin-up, which has no birth year. Sites are
#' found as for [read_pnet_site_output()]. A species name ending in an
#' underscore and digits cannot be told apart from a birth year in a spin-up
#' file name, and is read as one.
#'
#' @inheritParams read_pnet_site_output
#'
#' @param species Character. Species to read; `NULL` (the default) reads them
#'   all. Naming a species with no cohort tables is an error that lists the
#'   species present.
#'
#' @returns A tibble with one row per cohort and month: `site`, `species`,
#'   `birth_year` (integer; `NA` for spin-up cohorts), then the table's columns,
#'   beginning `time`, `year`, `month` and `age`, with names cleaned as in
#'   [read_pnet_site_output()]. Tables with no rows are skipped.
#'
#' @family PnET Succession helpers
#'
#' @export
read_pnet_cohort_output <- function(run_dir, sites = NULL, species = NULL) {
  dirs <- .pnetSiteDirs(run_dir, sites)
  files <- lapply(names(dirs), function(s) {
    f <- list.files(dirs[[s]], pattern = "^Cohort_.+\\.csv$")
    cbind(data.frame(site = rep(s, length(f)), file = file.path(dirs[[s]], f)), .pnetCohortFile(f))
  })
  files <- do.call(rbind, files)
  if (!is.null(species)) {
    absent <- setdiff(species, files$species)
    if (length(absent) > 0L) {
      stop(
        "no PnET cohort output for species: ",
        paste(absent, collapse = ", "),
        ". Species present: ",
        paste(sort(unique(files$species)), collapse = ", ")
      )
    }
    files <- files[files$species %in% species, , drop = FALSE]
  }

  out <- lapply(seq_len(nrow(files)), function(i) {
    x <- .pnetReadCsv(files$file[i])
    cbind(
      data.table::data.table(
        site = rep(files$site[i], nrow(x)),
        species = rep(files$species[i], nrow(x)),
        birth_year = rep(files$birth_year[i], nrow(x))
      ),
      x
    )
  })
  out <- data.table::rbindlist(
    c(
      list(data.table::data.table(
        site = character(),
        species = character(),
        birth_year = integer()
      )),
      out
    ),
    fill = TRUE
  )
  tibble::as_tibble(out)
}

#' Read PnET-Succession establishment output
#'
#' Reads the establishment tables (`Establishment.csv`) PnET-Succession writes
#' at each output site: for each year and species, the probability of
#' establishment and the water and light terms it was computed from. Sites are
#' found as for [read_pnet_site_output()]; a site without the table is skipped.
#'
#' @inheritParams read_pnet_site_output
#'
#' @returns A tibble with columns `site`, `year` (the simulation year, counted
#'   from 1, not the calendar year that the site tables carry), `species`,
#'   `pest`, `fwater_avg`, `frad_avg`, `active_months` and `est` (logical:
#'   whether the species established).
#'
#' @family PnET Succession helpers
#'
#' @export
read_pnet_establishment <- function(run_dir, sites = NULL) {
  dirs <- .pnetSiteDirs(run_dir, sites)
  out <- lapply(names(dirs), function(s) {
    f <- file.path(dirs[[s]], "Establishment.csv")
    if (!file.exists(f)) {
      return(NULL)
    }
    x <- .pnetReadCsv(f)
    cbind(data.table::data.table(site = rep(s, nrow(x))), x)
  })
  tibble::as_tibble(data.table::rbindlist(out, fill = TRUE))
}

#' Units of PnET-Succession site and cohort output
#'
#' The units PnET-Succession gives in the column headers of its site and
#' cohort tables, which [read_pnet_site_output()] and
#' [read_pnet_cohort_output()] remove from the column names. Columns marked
#' unitless (`(-)`) or with no units in their header are not listed.
#'
#' @returns A tibble with columns `file` (`"Site.csv"` or `"Cohort_*.csv"`),
#'   `column` (the cleaned column name) and `units`.
#'
#' @source The headers as PnET-Succession v8 (PnETCohorts 2.4.2) writes them;
#'   their text is defined in `Library-PnET-Cohort/src/OutputHeaders.cs`
#'   (<https://github.com/LANDIS-II-Foundation/Library-PnET-Cohort>).
#'
#' @family PnET Succession helpers
#'
#' @export
#'
#' @examples
#' u <- pnet_output_units()
#' u[u$column == "wood", ]
pnet_output_units <- function() {
  tables <- list(`Site.csv` = .pnetSiteHeader, `Cohort_*.csv` = .pnetCohortHeader)
  out <- lapply(names(tables), function(f) {
    h <- tables[[f]]
    units <- .pnetHeaderUnits(h)
    keep <- !is.na(units) & units != "-"
    tibble::tibble(file = f, column = .pnetCleanNames(h)[keep], units = units[keep])
  })
  do.call(rbind, out)
}

## Internal helpers below the exported functions (see CLAUDE.md on roxygen block placement).

## Site output directories, named by site: Output/PNEToutputsites/<site>/ as the PnET-Succession
## source builds it, else Output/<site>/ as the released v8 images write it. A site directory is
## one that holds Site.csv.
.pnetSiteDirs <- function(run_dir, sites = NULL) {
  stopifnot(is.character(run_dir), length(run_dir) == 1L)
  dirs <- character(0)
  for (root in file.path(run_dir, "Output", c("PNEToutputsites", ""))) {
    d <- list.dirs(root, recursive = FALSE)
    dirs <- d[file.exists(file.path(d, "Site.csv"))]
    if (length(dirs) > 0L) {
      break
    }
  }
  if (length(dirs) == 0L) {
    stop(
      "no PnET site output in ",
      run_dir,
      ": no Site.csv under Output/PNEToutputsites/<site>/ or Output/<site>/. ",
      "PnET-Succession writes site output only when its input file sets PNEToutputsites."
    )
  }
  names(dirs) <- basename(dirs)
  dirs <- dirs[order(names(dirs))]
  if (!is.null(sites)) {
    absent <- setdiff(sites, names(dirs))
    if (length(absent) > 0L) {
      stop(
        "no PnET output for sites: ",
        paste(absent, collapse = ", "),
        ". Sites present: ",
        paste(names(dirs), collapse = ", ")
      )
    }
    dirs <- dirs[sites]
  }
  dirs
}

## Read one PnET output table. Cohort tables end every line with a comma, which a csv reader
## takes for an extra, empty column: keep only the columns the header names.
.pnetReadCsv <- function(file) {
  header <- trimws(strsplit(readLines(file, n = 1L, warn = FALSE), ",", fixed = TRUE)[[1L]])
  x <- data.table::fread(file, header = TRUE, fill = TRUE, sep = ",", showProgress = FALSE)
  x <- x[, seq_along(header), with = FALSE]
  data.table::setnames(x, .pnetCleanNames(header))
  x
}

## Clean PnET column names: drop the units in parentheses, then snake_case at each lower-case
## letter or digit followed by a capital (Tday(C) -> tday, FWater_Avg -> fwater_avg).
.pnetCleanNames <- function(x) {
  x <- trimws(gsub("\\([^)]*\\)", "", x))
  tolower(gsub("([a-z0-9])([A-Z])", "\\1_\\2", x))
}

## Units in a header's parentheses, or NA where it has none.
.pnetHeaderUnits <- function(x) {
  ifelse(grepl("\\(", x), sub("^[^(]*\\(([^)]*)\\).*$", "\\1", x), NA_character_)
}

## Species and birth year from cohort file names: Cohort_<species>_<year>.csv, or
## Cohort_<species>.csv for a spin-up cohort (Library-PnET-Cohort Cohort.cs).
.pnetCohortFile <- function(f) {
  dated <- grepl("^Cohort_.+_-?[0-9]+\\.csv$", f)
  birth_year <- rep(NA_integer_, length(f))
  birth_year[dated] <- as.integer(sub("^.+_(-?[0-9]+)\\.csv$", "\\1", f[dated]))
  data.frame(
    species = ifelse(
      dated,
      sub("^Cohort_(.+)_-?[0-9]+\\.csv$", "\\1", f),
      sub("^Cohort_(.+)\\.csv$", "\\1", f)
    ),
    birth_year = birth_year
  )
}

## Column headers of the site and cohort tables as PnET-Succession v8 (PnETCohorts 2.4.2) writes
## them; pnet_output_units() reads the units from these.
.pnetSiteHeader <- c(
  "Time",
  "Year",
  "Month",
  "Ecoregion",
  "SoilType",
  "NrOfCohorts",
  "MaxLayerRatio",
  "Layers",
  "SumCanopyProp",
  "PAR0",
  "Tmin(C)",
  "Tave(C)",
  "Tday(C)",
  "Tmax(C)",
  "Precip(mm/mo)",
  "CO2(ppm)",
  "O3(cum_ppb_h)",
  "RunOff(mm/mo)",
  "Leakage(mm)",
  "PotentialEvapotranspiration(mm)",
  "PotentialEvaporation(mm)",
  "Evaporation(mm)",
  "PotentialTranspiration(mm)",
  "Transpiration(mm)",
  "Interception(mm)",
  "PrecLoss(mm/mo)",
  "Water(m/m)",
  "PressureHead(m)",
  "SurfaceWater(mm)",
  "AvailableWater(mm)",
  "SnowPack(mm)",
  "LAI(m2)",
  "VPD(kPa)",
  "GrossPsn(gC_m2_mo)",
  "NetPsn(gC_m2_mo)",
  "MaintenanceRespiration(gC_mo)",
  "Wood(gDW)",
  "Root(gDW)",
  "Fol(gDW)",
  "NSC(gC)",
  "HeteroResp(gC_mo)",
  "Litter(gDW_m2)",
  "CWD(gDW_m2)",
  "WoodSenescence(gDW_m2)",
  "FoliageSenescence(gDW_m2)",
  "SubCanopyPAR",
  "SoilDiffusivity(mm2_s)",
  "ActiveLayerDepth(mm/mo)",
  "LeakageFrac(-)",
  "AverageAlbedo(ratio_W_m2)",
  "FrostDepth(mm/mo)",
  "SPEI"
)

.pnetCohortHeader <- c(
  "Time",
  "Year",
  "Month",
  "Age(yr)",
  "TopLayer(-)",
  "CanopyLayerProp",
  "CanopyGrowingSpace",
  "LAI(m2)",
  "SiteLAI(m2)",
  "GrossPsn(gC_m2_mo)",
  "FolResp(gC_m2_mo)",
  "MaintenanceRespiration(gC_mo)",
  "NetPsn(gC_m2_mo)",
  "Transpiration(mm)",
  "WUE(g_mm)",
  "Fol(gDW)",
  "Root(gDW)",
  "Wood(gDW)",
  "SiteFol(gDW)",
  "SiteRoot(gDW)",
  "SiteWood(gDW)",
  "NSC(gC)",
  "NSCfrac(-)",
  "fWater(-)",
  "Water(m/m)",
  "PressureHead(m)",
  "fRad(-)",
  "fOzone(-)",
  "DelAMax(-)",
  "fTemp_psn(-)",
  "fTemp_resp(-)",
  "fage(-)",
  "LeafOn(-)",
  "FActiveBiom(gDW_gDW)",
  "AdjFolN(gN_gC)",
  "AdjFracFol(-)",
  "CiModifier(-)",
  "AdjHalfSat",
  "LimitingFactor"
)
