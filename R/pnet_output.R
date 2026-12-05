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
#' at each output site: for each succession time step and species, the probability of
#' establishment and the water and light terms it was computed from. Sites are
#' found as for [read_pnet_site_output()]; a site without the table is skipped.
#'
#' @inheritParams read_pnet_site_output
#'
#' @returns A tibble with columns `site`, `year` (the LANDIS-II time of the
#'   succession time step, in years from the start of the run: with a 10-year
#'   time step it runs 10, 20, ...; not the calendar year the site tables
#'   carry), `species`,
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
  empty <- data.table::data.table(
    site = character(),
    year = integer(),
    species = character(),
    pest = numeric(),
    fwater_avg = numeric(),
    frad_avg = numeric(),
    active_months = integer(),
    est = logical()
  )
  tibble::as_tibble(data.table::rbindlist(c(list(empty), out), fill = TRUE))
}

#' Units of PnET-Succession and Output-PnET table columns
#'
#' The units PnET-Succession gives in the column headers of its site and
#' cohort tables, and Output-PnET in the header of its `CohortBalance` table,
#' which [read_pnet_site_output()], [read_pnet_cohort_output()] and
#' [read_pnet_output_tables()] remove from the column names. A name can have
#' different units in different tables: `litter` is in gDW_m2 in `Site.csv`
#' and in kgDW/m2 in `CohortBalance`. Columns marked unitless (`(-)`) or with
#' no units in their header are not listed.
#'
#' @returns A tibble with columns `file` (`"Site.csv"`, `"Cohort_*.csv"` or
#'   `"CohortBalance"`), `column` (the cleaned column name) and `units`.
#'
#' @source The headers as PnET-Succession v8 (PnETCohorts 2.4.2) writes them,
#'   defined in `Library-PnET-Cohort/src/OutputHeaders.cs`
#'   (<https://github.com/LANDIS-II-Foundation/Library-PnET-Cohort>), and the
#'   `CohortBalance` header Output-PnET writes, defined in
#'   `Extension-Output-Biomass-PnET/src/OutputAggregatedTable.cs`
#'   (<https://github.com/LANDIS-II-Foundation/Extension-Output-Biomass-PnET>).
#'
#' @family PnET Succession helpers
#' @family PnET Output helpers
#'
#' @export
#'
#' @examples
#' u <- pnet_output_units()
#' u[u$column == "wood", ]
pnet_output_units <- function() {
  tables <- list(
    `Site.csv` = .pnetSiteHeader,
    `Cohort_*.csv` = .pnetCohortHeader,
    CohortBalance = .pnetCohortBalanceHeader
  )
  out <- lapply(names(tables), function(f) {
    h <- tables[[f]]
    units <- .pnetHeaderUnits(h)
    keep <- !is.na(units) & units != "-"
    tibble::tibble(file = f, column = .pnetCleanNames(h)[keep], units = units[keep])
  })
  do.call(rbind, out)
}

#' Read Output-PnET summary tables
#'
#' Reads the tables the Output-PnET extension writes over a run: the landscape
#' summary named by `CohortBalance`; the `EstablishmentTable` and
#' `MortalityTable` counts; and the landscape summaries by species
#' (`<name>AllYears.csv`) and means by ecoregion (`<name>AllYears-eco.csv`)
#' that some map outputs write beside their maps. File names are worked out
#' from the templates in the extension's input file, as the extension does.
#'
#' Only some map outputs write these summaries: the biomass, senescence, NSC,
#' leaf area, cohort count and establishment outputs write the species file,
#' and the biomass, senescence, AET, leaf area and water outputs the
#' ecoregion file. The other summary files Output-PnET writes (for `PET`,
#' `AETAvg`, `AnnualPsn`, `AgeDistribution` and the monthly outputs) are not
#' read.
#'
#' @inheritParams read_pnet_site_output
#'
#' @param config The Output-PnET input file: an [OutputBiomassPnET] object, or
#'   the path to its file. `NULL` (the default) reads `output-biomass-pnet.txt`
#'   in `run_dir`.
#'
#' @returns A named list of tibbles:
#'   - `cohort_balance`: one row per output time, with columns `time`,
#'     `n_cohorts`, `average_age` and landscape means, named by the rules of
#'     [read_pnet_site_output()]. Their units are in [pnet_output_units()]
#'     and differ from the site table's for some names;
#'   - `establishment`: `time`, `method` (`Plant`, `Serotiny`, `Resprout` or
#'     `Seed`), `species` and `n`, the number of sites where the species
#'     established that way since the previous output time;
#'   - `mortality`: `time`, `cause` (`Succession`, `Cold`, `Harvest`, `Fire`,
#'     `Wind` or `Other`), `species` and `n`, the number of cohorts that died
#'     of that cause since the previous output time;
#'   - `all_years`: `keyword`, `time`, `species`, `value` and `units` (`NA`
#'     where the file gives none): a
#'     landscape summary for each species, and in `"AllSpp"` the sum over
#'     species. Most are means over the active sites, but `CohortsPerSpecies`
#'     is a sum, `LeafAreaIndex` is a mean over the sites where the species
#'     has leaf area, and `EstablishmentProbability` is a percentage, with no
#'     units in its file;
#'   - `all_years_eco`: `keyword`, `time`, `ecoregion` and `value`, the mean
#'     over the active sites in each ecoregion.
#'
#'   A table the input file does not ask for is `NULL`; one it asks for that
#'   is not in `run_dir` is an error. `all_years` and `all_years_eco` hold the
#'   map outputs whose summary files are present.
#'
#' @family PnET Output helpers
#'
#' @export
read_pnet_output_tables <- function(run_dir, config = NULL) {
  outputs <- .pnetOutputTemplates(run_dir, config)

  table_file <- function(key, file) {
    if (is.null(file)) {
      return(NULL)
    }
    f <- file.path(run_dir, file)
    if (!file.exists(f)) {
      stop("Output-PnET ", key, " table not found: ", f)
    }
    f
  }

  ## CohortBalance is named as a map's species "Overall" at time 0 (OutputAggregatedTable.cs)
  cb <- outputs[["CohortBalance"]]
  if (!is.null(cb)) {
    cb <- gsub("{species}", "Overall", cb, fixed = TRUE)
    cb <- gsub("{timestep}", "0", cb, fixed = TRUE)
    cb <- sub("\\.(img|txt)$", ".csv", cb)
  }
  cb <- table_file("CohortBalance", cb)
  est <- table_file("EstablishmentTable", outputs[["EstablishmentTable"]])
  mort <- table_file("MortalityTable", outputs[["MortalityTable"]])

  maps <- outputs[!names(outputs) %in% .pnetOutputTableKeywords]
  all_years <- lapply(names(maps), function(k) .pnetReadAllYears(run_dir, k, maps[[k]], FALSE))
  all_years_eco <- lapply(names(maps), function(k) .pnetReadAllYears(run_dir, k, maps[[k]], TRUE))

  list(
    cohort_balance = if (!is.null(cb)) tibble::as_tibble(.pnetReadCsv(cb)),
    establishment = if (!is.null(est)) .pnetReadCountTable(est, "method"),
    mortality = if (!is.null(mort)) .pnetReadCountTable(mort, "cause"),
    all_years = tibble::as_tibble(data.table::rbindlist(c(
      list(data.table::data.table(
        keyword = character(),
        time = integer(),
        species = character(),
        value = numeric(),
        units = character()
      )),
      all_years
    ))),
    all_years_eco = tibble::as_tibble(data.table::rbindlist(c(
      list(data.table::data.table(
        keyword = character(),
        time = integer(),
        ecoregion = character(),
        value = numeric()
      )),
      all_years_eco
    )))
  )
}

#' List Output-PnET maps
#'
#' Finds the maps the Output-PnET extension wrote, by matching each map
#' template in its input file against the files in `run_dir`. A template's
#' `{species}` is the species name, or `AllSpecies` for the total over
#' species; its `{timestep}` is the output time. The `Monthly*` outputs and
#' `Albedo` write one map per month, with the month's abbreviation (`jan` to
#' `dec`) added before the file extension. Open a listed map with [read_landis_raster()],
#' not [terra::rast()], which mirrors it vertically.
#'
#' @inheritParams read_pnet_output_tables
#'
#' @returns A tibble with one row per map: `keyword` (the output it belongs
#'   to), `species` (`NA` where the map is not by species: the template has no
#'   `{species}`, or the extension fills it with nothing, as it does for the
#'   monthly maps and for outputs such as `Water` and `AgeDistribution`),
#'   `timestep`
#'   (integer), `month` (integer, 1 to 12; `NA` for an annual map) and `path`.
#'
#' @family PnET Output helpers
#'
#' @export
list_pnet_output_maps <- function(run_dir, config = NULL) {
  outputs <- .pnetOutputTemplates(run_dir, config)
  maps <- outputs[!names(outputs) %in% .pnetOutputTableKeywords]
  out <- lapply(names(maps), function(k) .pnetMatchMaps(run_dir, k, maps[[k]]))
  out <- data.table::rbindlist(c(
    list(data.table::data.table(
      keyword = character(),
      species = character(),
      timestep = integer(),
      month = integer(),
      path = character()
    )),
    out
  ))
  o <- order(match(out$keyword, names(maps)), out$species, out$timestep, out$month)
  tibble::as_tibble(out[o])
}

## Internal helpers below the exported functions (see CLAUDE.md on roxygen block placement).

## Site output directories, named by site: Output/PNEToutputsites/<site>/ as the PnET-Succession
## source builds it, else Output/<site>/ as the released v8 images write it. A site directory is
## one that holds Site.csv.
.pnetSiteDirs <- function(run_dir, sites = NULL) {
  .pnetCheckRunDir(run_dir)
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
## takes for an extra, empty column: keep only the columns the header names. Ecoregion and soil
## type are names, read as text even when they look like numbers.
.pnetReadCsv <- function(file) {
  header <- .pnetHeader(file)
  x <- data.table::fread(
    file,
    header = TRUE,
    fill = TRUE,
    sep = ",",
    colClasses = list(character = intersect(header, c("Ecoregion", "SoilType"))),
    showProgress = FALSE
  )
  x <- x[, seq_along(header), with = FALSE]
  data.table::setnames(x, .pnetCleanNames(header))
  x
}

## Clean PnET column names: drop the units in parentheses, read a leading # as n_, keep a leading
## f (a PnET growth factor) joined to the next word, then snake_case at each lower-case letter or
## digit followed by a capital (Tday(C) -> tday, FWater_Avg -> fwater_avg, fTemp_psn ->
## ftemp_psn, #Cohorts -> n_cohorts).
.pnetCleanNames <- function(x) {
  x <- sub("^#", "n_", trimws(gsub("\\([^)]*\\)", "", x)))
  x <- sub("^f([A-Z])", "F\\1", x)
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

## The Output-PnET output keywords and their file templates: from an OutputBiomassPnET object, or
## read from its input file (`keyword  template` lines; `>>` starts a comment).
.pnetOutputTemplates <- function(run_dir, config = NULL) {
  .pnetCheckRunDir(run_dir)
  if (is.null(config)) {
    config <- file.path(run_dir, "output-biomass-pnet.txt")
  }
  if (inherits(config, "OutputBiomassPnET")) {
    return(config$Outputs)
  }
  if (!is.character(config) || length(config) != 1L) {
    stop("config must be an OutputBiomassPnET object or the path to its input file")
  }
  if (!file.exists(config)) {
    stop(
      "Output-PnET input file not found: ",
      config,
      ". Give its path, or the OutputBiomassPnET object, as config."
    )
  }
  lines <- trimws(sub(">>.*$", "", readLines(config, warn = FALSE)))
  tok <- strsplit(lines, "\\s+")
  key <- vapply(tok, `[`, character(1), 1L)
  value <- gsub('^"|"$', "", vapply(tok, `[`, character(1), 2L))
  keep <- key %in% .pnetOutputKeywords & !is.na(value)
  out <- as.list(value[keep])
  names(out) <- key[keep]
  out
}

## The trimmed fields of a csv file's first line.
.pnetHeader <- function(file) {
  trimws(strsplit(readLines(file, n = 1L, warn = FALSE), ",", fixed = TRUE)[[1L]])
}

## Read a wide table and stack the columns after its `id` columns, renamed to `names` and
## converted by `type`: one row per row and column, the column name in `variable` and the cell in
## `value`. Converting first keeps melt() from warning when a column of zeros was read as integer.
.pnetMelt <- function(file, id, names, variable, value, type = as.numeric) {
  x <- data.table::fread(file, header = TRUE, sep = ",", showProgress = FALSE)
  data.table::setnames(x, c(id, names))
  for (j in names) {
    data.table::set(x, j = j, value = type(x[[j]]))
  }
  data.table::melt(
    x,
    id.vars = id,
    variable.name = variable,
    value.name = value,
    variable.factor = FALSE
  )
}

## EstablishmentTable and MortalityTable: `Time, <by>, <species>...`, with a space after each
## comma (OutputEstablishmentTable.cs, OutputMortalityTable.cs).
.pnetReadCountTable <- function(file, by) {
  tibble::as_tibble(.pnetMelt(
    file,
    c("time", by),
    .pnetHeader(file)[-(1:2)],
    "species",
    "n",
    as.integer
  ))
}

## Summary file of a map output: the template with `{species}` empty and `{timestep}` replaced by
## AllYears; `.img` becomes `.csv`, or `-eco.csv` for the ecoregion means
## (OutputFilePerTStepPerSpecies.cs, OutputTableEcoregions.cs).
.pnetAllYearsFile <- function(template, eco) {
  f <- gsub("{species}", "", template, fixed = TRUE)
  f <- gsub(".img", if (eco) "-eco.csv" else ".csv", f, fixed = TRUE)
  gsub("{timestep}", "AllYears", f, fixed = TRUE)
}

## Read one map output's summary file, if present, in long form. The species file's header is
## `Time,<species>_<units>...,AllSpp_<units>`; units come from the last column because some
## contain an underscore (ratio_W/m2). The ecoregion file's header is `Time,<ecoregion>...`.
.pnetReadAllYears <- function(run_dir, keyword, template, eco) {
  f <- file.path(run_dir, .pnetAllYearsFile(template, eco))
  if (!file.exists(f)) {
    return(NULL)
  }
  h <- .pnetHeader(f)[-1L]
  if (eco) {
    x <- .pnetMelt(f, "time", h, "ecoregion", "value")
  } else {
    units <- sub("^AllSpp_", "", h[length(h)])
    x <- .pnetMelt(f, "time", substr(h, 1L, nchar(h) - nchar(units) - 1L), "species", "value")
    x$units <- rep(if (nzchar(units)) units else NA_character_, nrow(x))
  }
  cbind(data.table::data.table(keyword = rep(keyword, nrow(x))), x)
}

## Maps written for one output keyword, found by matching its template against the files under
## the template's fixed leading directory. Monthly outputs insert the month before the extension
## (WriteMonthlyOutput in PlugIn.cs). An empty `{species}` (as monthly maps write it) is NA.
.pnetMatchMaps <- function(run_dir, keyword, template) {
  months <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec")
  if (keyword == "Albedo" || startsWith(keyword, "Monthly")) {
    template <- sub("(\\.[^./]*)$", "{month}\\1", template)
  }
  ph <- regmatches(template, gregexpr("\\{(species|timestep|month)\\}", template))[[1L]]
  rx <- gsub("([.\\\\+*?^$()|{}\\[\\]])", "\\\\\\1", template, perl = TRUE)
  rx <- gsub("\\{species\\}", "(.*)", rx, fixed = TRUE)
  rx <- gsub("\\{timestep\\}", "([0-9]+)", rx, fixed = TRUE)
  rx <- gsub("\\{month\\}", paste0("(", paste(months, collapse = "|"), ")"), rx, fixed = TRUE)

  dir <- dirname(paste0(sub("\\{.*$", "", template), "x"))
  files <- list.files(file.path(run_dir, dir), recursive = TRUE)
  rel <- if (dir == ".") files else file.path(dir, files)
  m <- regmatches(rel, regexec(paste0("^", rx, "$"), rel, perl = TRUE))
  hit <- lengths(m) > 0L
  m <- m[hit]
  part <- function(name) {
    i <- match(paste0("{", name, "}"), ph)
    if (is.na(i)) rep(NA_character_, length(m)) else vapply(m, `[`, character(1), i + 1L)
  }
  species <- part("species")
  species[!is.na(species) & !nzchar(species)] <- NA_character_
  data.table::data.table(
    keyword = rep(keyword, length(m)),
    species = species,
    timestep = as.integer(part("timestep")),
    month = match(part("month"), months),
    path = file.path(run_dir, rel[hit])
  )
}

## Column header of the CohortBalance table, as Output-PnET writes it (OutputAggregatedTable.cs);
## pnet_output_units() reads the units from it.
.pnetCohortBalanceHeader <- c(
  "Time",
  "#Cohorts",
  "AverageAge",
  "AverageWoodRoot(g/m2)",
  "AverageLAI(m2)",
  "AverageWater(mm/m)",
  "SubCanopyPAR(W/m2_or_mmol/m2/s)",
  "Litter(kgDW/m2)",
  "WoodyDebris(kgDW/m2)",
  "AverageWoodFoliage(g/m2)",
  "AverageRoot(g/m2)",
  "AverageWood(g/m2)",
  "AverageFoliage(g/m2)",
  "AverageNSC(gC/m2)",
  "AverageAET(mm)"
)

## Stop unless `run_dir` is one existing directory.
.pnetCheckRunDir <- function(run_dir) {
  stopifnot(is.character(run_dir), length(run_dir) == 1L)
  if (!dir.exists(run_dir)) {
    stop("run directory not found: ", run_dir)
  }
}
