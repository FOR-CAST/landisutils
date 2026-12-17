#' Biomass Harvest Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Biomass Harvest v7 Extension User Guide
#'   <https://github.com/LANDIS-II-Foundation/Extension-Biomass-Harvest/blob/master/docs/LANDIS-II%20Harvest%20v7%20User%20Guide.pdf>
#'
#' @family Biomass Harvest helpers
#'
#' @export
BiomassHarvest <- R6Class(
  "BiomassHarvest",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer.
    #' @param ManagementAreas Character. Relative file path to the management areas raster.
    #' @param Stands Character. Relative file path to the stands raster.
    #' @param Prescriptions List of `HarvestPrescription` objects (see [harvestPrescription()]).
    #' @param HarvestImplementations `data.frame` with columns `MgmtArea`, `Prescription`,
    #'   `HarvestArea`, and optionally `BeginTime` and `EndTime` (`EndTime` only with
    #'   `BeginTime`). `HarvestArea` is a percentage of the management area, as a number
    #'   (`10` is 10%) or text such as `"10%"`; `"10%Stands"` is a share of its stands.
    #' @param PrescriptionMaps (Optional) Character. Filename pattern for prescription output
    #'   maps; must contain the literal `{timestep}`.
    #' @param BiomassMaps (Optional) Character. Filename pattern for biomass-removed output
    #'   maps; must contain the literal `{timestep}`.
    #' @param EventLog (Optional) Character. Path for the event-level CSV log.
    #'   Defaults to `<path>/biomass-harvest/log.csv`.
    #' @param SummaryLog (Optional) Character. Path for the summary CSV log.
    #'   Defaults to `<path>/biomass-harvest/summarylog.csv`.
    initialize = function(
      path,
      Timestep = NULL,
      ManagementAreas = NULL,
      Stands = NULL,
      Prescriptions = list(),
      HarvestImplementations = NULL,
      PrescriptionMaps = NULL,
      BiomassMaps = NULL,
      EventLog = NULL,
      SummaryLog = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      ## NOTE: the v7 user guide §3.1 states this value must be "Harvest",
      ## but the currently-released extension requires "Biomass Harvest",
      ## and explicitly errors otherwise. Use "Biomass Harvest".
      ## <https://github.com/LANDIS-II-Foundation/Extension-Biomass-Harvest/issues/67>
      private$.LandisData <- "Biomass Harvest"
      self$Timestep <- Timestep

      self$type <- "disturbance"
      self$path <- path
      self$files <- "biomass-harvest.txt" ## file won't exist yet

      ## additional fields for this extension
      self$ManagementAreas <- ManagementAreas
      self$Stands <- Stands
      self$Prescriptions <- Prescriptions
      self$HarvestImplementations <- HarvestImplementations
      self$PrescriptionMaps <- PrescriptionMaps %||% MapNames("prescripts", "harvest", self$path)
      self$BiomassMaps <- BiomassMaps %||% MapNames("biomass-removed", "harvest", self$path)
      ## Default to full paths so the `.relPath` active binding resolves them to
      ## scenario-relative paths; a bare relative-string default mangles through
      ## `.relPath` when `self$path` is deep or absolute (mirrors PrescriptionMaps).
      self$EventLog <- EventLog %||% file.path(self$path, "biomass-harvest", "log.csv")
      self$SummaryLog <- SummaryLog %||% file.path(self$path, "biomass-harvest", "summarylog.csv")
    },

    #' @param value `HarvestPrescription` object to append to `$Prescriptions`.
    add_prescription = function(value) {
      stopifnot(inherits(value, "HarvestPrescription"))
      self$Prescriptions <- c(private$.Prescriptions, list(value))
    },

    #' @description Write extension inputs to disk
    write = function() {
      stopifnot(
        !is.null(self$Timestep),
        !is.null(self$ManagementAreas),
        !is.null(self$Stands),
        length(self$Prescriptions) >= 1L,
        !is.null(self$HarvestImplementations),
        !is.null(self$EventLog),
        !is.null(self$SummaryLog)
      )
      rx <- .harvestRepeats(self$Prescriptions, self$Timestep)
      impl <- .checkHarvestImplementations(
        self$HarvestImplementations,
        vapply(rx, `[[`, "", "name")
      )

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertFile("ManagementAreas", self$ManagementAreas),
          insertFile("Stands", self$Stands),
          unlist(lapply(rx, insertPrescription)),
          insertHarvestImplementations(impl),
          insertValue("PrescriptionMaps", self$PrescriptionMaps),
          if (!is.null(self$BiomassMaps)) {
            insertValue("BiomassMaps", self$BiomassMaps)
          },
          insertFile("EventLog", self$EventLog),
          insertFile("SummaryLog", self$SummaryLog)
        ),
        file.path(self$path, self$files[1])
      )

      self$add_file(self$ManagementAreas)
      self$add_file(self$Stands)

      return(invisible(self))
    }
  ),

  private = list(
    .ManagementAreas = NULL,
    .Stands = NULL,
    .Prescriptions = list(),
    .HarvestImplementations = NULL,
    .PrescriptionMaps = NULL,
    .BiomassMaps = NULL,
    .EventLog = NULL,
    .SummaryLog = NULL
  ),

  active = list(
    #' @field ManagementAreas Character. Relative file path.
    ManagementAreas = function(value) {
      if (missing(value)) {
        return(private$.ManagementAreas)
      } else {
        private$.ManagementAreas <- .relPath(value, self$path)
      }
    },

    #' @field Stands Character. Relative file path.
    Stands = function(value) {
      if (missing(value)) {
        return(private$.Stands)
      } else {
        private$.Stands <- .relPath(value, self$path)
      }
    },

    #' @field Prescriptions List of `HarvestPrescription` objects.
    Prescriptions = function(value) {
      if (missing(value)) {
        return(private$.Prescriptions)
      } else {
        if (is.null(value)) {
          value <- list()
        } else if (inherits(value, "HarvestPrescription")) {
          value <- list(value)
        }
        stopifnot(is.list(value), all(vapply(value, inherits, logical(1), "HarvestPrescription")))
        ## HM src/InputParametersParser.cs:217-220: "The name {0} was previously used on line {1}"
        nm <- vapply(value, `[[`, "", "name")
        if (anyDuplicated(nm) > 0L) {
          stop(
            "Prescription names must be unique; repeated: ",
            paste(unique(nm[duplicated(nm)]), collapse = ", "),
            call. = FALSE
          )
        }
        private$.Prescriptions <- value
      }
    },

    #' @field HarvestImplementations `data.frame` with required columns `MgmtArea`,
    #'   `Prescription`, `HarvestArea`, and optional columns `BeginTime`, `EndTime`.
    HarvestImplementations = function(value) {
      if (missing(value)) {
        return(private$.HarvestImplementations)
      } else {
        if (!is.null(value)) {
          stopifnot(
            is.data.frame(value),
            all(c("MgmtArea", "Prescription", "HarvestArea") %in% colnames(value))
          )
        }
        private$.HarvestImplementations <- value
      }
    },

    #' @field PrescriptionMaps Character. File pattern with literal `{timestep}`
    #'   and no other variable. Required.
    PrescriptionMaps = function(value) {
      if (missing(value)) {
        return(private$.PrescriptionMaps)
      } else {
        ## HM src/InputParametersParser.cs:149-151 requires it; MapNames.cs:14-34 its template
        if (is.null(value)) {
          stop("PrescriptionMaps is required: Biomass Harvest has no default", call. = FALSE)
        }
        private$.PrescriptionMaps <- .checkTemplate(value, "PrescriptionMaps")
      }
    },

    #' @field BiomassMaps (Optional) Character. File pattern with literal
    #'   `{timestep}` and no other variable.
    BiomassMaps = function(value) {
      if (missing(value)) {
        return(private$.BiomassMaps)
      } else {
        private$.BiomassMaps <- .checkTemplate(value, "BiomassMaps")
      }
    },

    #' @field EventLog Character. Relative file path.
    EventLog = function(value) {
      if (missing(value)) {
        return(private$.EventLog)
      } else {
        private$.EventLog <- .relPath(.checkLogPath(value, "EventLog"), self$path)
      }
    },

    #' @field SummaryLog Character. Relative file path.
    SummaryLog = function(value) {
      if (missing(value)) {
        return(private$.SummaryLog)
      } else {
        private$.SummaryLog <- .relPath(.checkLogPath(value, "SummaryLog"), self$path)
      }
    },

    output_files = function(value) {
      if (!missing(value)) {
        stop("`output_files` is read-only", call. = FALSE)
      }
      c(self$EventLog, self$SummaryLog)
    }
  )
)

#' Allowed Biomass Harvest stand-ranking methods
#' @keywords internal
.harvestStandRanking <- c(
  "Economic",
  "MaxCohortAge",
  "RegulateAges",
  "Random",
  "FireHazard",
  "TimeSinceDisturbance"
)

#' Allowed Biomass Harvest site-selection methods
#' @keywords internal
.harvestSiteSelection <- c("Complete", "CompleteStandSpread", "PartialStandSpread", "PatchCutting")

#' Allowed Biomass Harvest cohort-removal methods
#' @keywords internal
.harvestCohortsRemoved <- c("ClearCut", "PlantOnly", "SpeciesList")

#' Allowed Biomass Harvest adjacency types
#' @keywords internal
.harvestAdjacencyType <- c("StandAge", "TimeSinceLastHarvested")

#' Construct a Biomass Harvest prescription
#'
#' Returns a validated prescription specification. One or more of these is passed
#' to [BiomassHarvest] via `Prescriptions`.
#'
#' @param name Character. Prescription name (no spaces); referenced from
#'   `HarvestImplementations`.
#' @param StandRanking Character. One of `"Economic"`, `"MaxCohortAge"`,
#'   `"RegulateAges"`, `"Random"`, `"FireHazard"`, or `"TimeSinceDisturbance"`.
#' @param EconomicRankTable `data.frame` with columns `Species`, `EconomicRank`,
#'   `MinimumAge`. Required when `StandRanking = "Economic"`.
#' @param FireHazardTable `data.frame` with columns `FuelType`, `FuelTypeRank`.
#'   Required when `StandRanking = "FireHazard"`.
#' @param TimeSinceLastFire,TimeSinceLastWind Integer. Years. At least one is
#'   required when `StandRanking = "TimeSinceDisturbance"`.
#' @param MinimumAge,MaximumAge (Optional) Integer years.
#' @param StandAdjacency (Optional) Integer. Years.
#' @param AdjacencyType (Optional) Character. One of `"StandAge"` or
#'   `"TimeSinceLastHarvested"`.
#' @param AdjacencyNeighborSetAside (Optional) Integer. Years.
#' @param MinimumTimeSinceLastHarvest (Optional) Integer. Years.
#' @param ForestTypeTable (Optional) `data.frame` with columns `InclusionRule`,
#'   `AgeRange`, `PercentCells`, `Species`. Multiple species may be
#'   space-separated in the `Species` column.
#' @param PresalvageYears (Optional) Integer. Years.
#' @param SiteSelection Character. One of `"Complete"`, `"CompleteStandSpread"`,
#'   `"PartialStandSpread"`, or `"PatchCutting"`.
#' @param MinTargetSize,MaxTargetSize Numeric (hectares). Required when
#'   `SiteSelection` is `"CompleteStandSpread"` or `"PartialStandSpread"`.
#' @param PatchPercentage Numeric in (0, 100]. Required when
#'   `SiteSelection = "PatchCutting"`.
#' @param PatchSize Numeric (hectares). Required when
#'   `SiteSelection = "PatchCutting"`.
#' @param AllowOverlap (Optional) Logical. Only with
#'   `SiteSelection = "PatchCutting"`; written on the `SiteSelection` line,
#'   which is the only place the parser reads it.
#' @param RepeatExactCells (Optional) Logical. Only with `MultipleRepeat`,
#'   after which the parser reads it; `FALSE` requires
#'   `SiteSelection = "PatchCutting"`.
#' @param MinTimeSinceDamage (Optional) Integer.
#' @param PreventEstablishment Logical. If `TRUE`, emits the bare
#'   `PreventEstablishment` keyword.
#' @param CohortsRemoved Character. One of `"ClearCut"`, `"PlantOnly"`, or
#'   `"SpeciesList"`.
#' @param SpeciesList `data.frame` with columns `Species` and `Cohorts`.
#'   Required when `CohortsRemoved = "SpeciesList"`.
#' @param Plant (Optional) Character vector of species codes to plant after harvest.
#' @param SingleRepeat (Optional) Integer. Interval (years) for a single-repeat
#'   harvest.
#' @param SingleRepeatCohortsRemoved (Optional) Character. `CohortsRemoved` method
#'   to use for the repeat entry; required when `SingleRepeat` is set.
#' @param SingleRepeatSpeciesList (Optional) `data.frame` like `SpeciesList`,
#'   used when `SingleRepeatCohortsRemoved = "SpeciesList"`.
#' @param SingleRepeatPlant (Optional) Character vector of species to plant on
#'   the repeat entry.
#' @param MultipleRepeat (Optional) Integer. Interval (years) for a multiple-repeat
#'   harvest.
#' @param TimesToRepeat (Optional) Integer. Caps the number of multiple-repeat
#'   iterations; 2 or more. Leave it out for no limit.
#'
#' @returns A list of class `"HarvestPrescription"`.
#'
#' @family Biomass Harvest helpers
#'
#' @export
harvestPrescription <- function(
  name,
  StandRanking = NULL,
  EconomicRankTable = NULL,
  FireHazardTable = NULL,
  TimeSinceLastFire = NULL,
  TimeSinceLastWind = NULL,
  MinimumAge = NULL,
  MaximumAge = NULL,
  StandAdjacency = NULL,
  AdjacencyType = NULL,
  AdjacencyNeighborSetAside = NULL,
  MinimumTimeSinceLastHarvest = NULL,
  ForestTypeTable = NULL,
  PresalvageYears = NULL,
  SiteSelection = NULL,
  MinTargetSize = NULL,
  MaxTargetSize = NULL,
  PatchPercentage = NULL,
  PatchSize = NULL,
  AllowOverlap = NULL,
  RepeatExactCells = NULL,
  MinTimeSinceDamage = NULL,
  PreventEstablishment = FALSE,
  CohortsRemoved = NULL,
  SpeciesList = NULL,
  Plant = NULL,
  SingleRepeat = NULL,
  SingleRepeatCohortsRemoved = NULL,
  SingleRepeatSpeciesList = NULL,
  SingleRepeatPlant = NULL,
  MultipleRepeat = NULL,
  TimesToRepeat = NULL
) {
  stopifnot(
    is.character(name),
    length(name) == 1L,
    !grepl("\\s", name),
    StandRanking %in% .harvestStandRanking,
    SiteSelection %in% .harvestSiteSelection,
    CohortsRemoved %in% .harvestCohortsRemoved
  )

  if (StandRanking == "Economic") {
    stopifnot(
      !is.null(EconomicRankTable),
      is.data.frame(EconomicRankTable),
      all(c("Species", "EconomicRank", "MinimumAge") %in% colnames(EconomicRankTable))
    )
  }
  if (StandRanking == "FireHazard") {
    stopifnot(
      !is.null(FireHazardTable),
      is.data.frame(FireHazardTable),
      all(c("FuelType", "FuelTypeRank") %in% colnames(FireHazardTable))
    )
  }
  at <- paste0("Prescription ", name, ": ")
  ## Library-Harvest-Mgmt 49c6f81, src/InputParametersParser.cs (HM below): the ranking
  ## requirements are InputVar<ushort> (:373-470), MinTimeSinceDamage InputVar<int> (:237-242).
  ushort <- mget(c(
    "PresalvageYears",
    "MinimumAge",
    "MaximumAge",
    "TimeSinceLastFire",
    "TimeSinceLastWind",
    "StandAdjacency",
    "AdjacencyNeighborSetAside",
    "MinimumTimeSinceLastHarvest"
  ))
  for (f in names(ushort)) {
    .checkValue(ushort[[f]], paste0(at, f), 0, 65535, whole = TRUE)
  }
  int <- .Machine$integer.max
  .checkValue(MinTimeSinceDamage, paste0(at, "MinTimeSinceDamage"), -int, int, whole = TRUE)
  ## HM :395-399
  if (!is.null(MinimumAge) && !is.null(MaximumAge) && MaximumAge < MinimumAge) {
    stop(at, "MaximumAge (", MaximumAge, ") is below MinimumAge (", MinimumAge, ")", call. = FALSE)
  }
  ## HM :373-380, 482-496: an Economic or FireHazard table is read until a name in a list that lacks
  ## PresalvageYears, which must come first, so its line is read as a table row.
  if (!is.null(PresalvageYears) && StandRanking %in% c("Economic", "FireHazard")) {
    stop(at, "PresalvageYears cannot follow a ", StandRanking, " ranking table", call. = FALSE)
  }
  ## HM :345-349 needs at least one; both are allowed.
  if (StandRanking == "TimeSinceDisturbance" && is.null(TimeSinceLastFire %||% TimeSinceLastWind)) {
    stop(
      at,
      "a TimeSinceDisturbance ranking needs TimeSinceLastFire or TimeSinceLastWind",
      call. = FALSE
    )
  }
  if (!is.null(AdjacencyType)) {
    stopifnot(AdjacencyType %in% .harvestAdjacencyType)
  }
  ## HM :425-452: AdjacencyType is required after StandAdjacency and read nowhere else, as is the
  ## set-aside. HM src/ManagementArea.cs:358-387 applies the set-aside only when the requirement's
  ## ToString() is "Landis.Harvest.StandAdjacency", which StandAdjacency never returns.
  if (is.null(StandAdjacency) != is.null(AdjacencyType)) {
    stop(at, "StandAdjacency and AdjacencyType must be given together", call. = FALSE)
  }
  if (!is.null(AdjacencyNeighborSetAside)) {
    if (is.null(StandAdjacency)) {
      stop(at, "AdjacencyNeighborSetAside is read only after StandAdjacency", call. = FALSE)
    }
    warning(
      at,
      "AdjacencyNeighborSetAside has no effect: this Biomass Harvest release never applies it",
      call. = FALSE
    )
  }

  ## HM src/site-selection/StandSpreading.cs:142-158 and PatchCutting.cs:38-77.
  if (SiteSelection %in% c("CompleteStandSpread", "PartialStandSpread")) {
    stopifnot(
      !is.null(MinTargetSize),
      !is.null(MaxTargetSize),
      is.finite(MinTargetSize),
      is.finite(MaxTargetSize),
      MinTargetSize >= 0,
      MaxTargetSize > 0,
      MaxTargetSize >= MinTargetSize
    )
  }
  if (SiteSelection == "PatchCutting") {
    stopifnot(
      !is.null(PatchPercentage),
      !is.null(PatchSize),
      PatchPercentage > 0,
      PatchPercentage <= 100,
      is.finite(PatchSize),
      PatchSize > 0
    )
  }

  if (CohortsRemoved == "SpeciesList") {
    stopifnot(
      !is.null(SpeciesList),
      is.data.frame(SpeciesList),
      all(c("Species", "Cohorts") %in% colnames(SpeciesList))
    )
  }
  if (!is.null(ForestTypeTable)) {
    stopifnot(
      is.data.frame(ForestTypeTable),
      all(c("InclusionRule", "AgeRange", "PercentCells", "Species") %in% colnames(ForestTypeTable))
    )
  }

  ## HM :252-296: repeat intervals are InputVar<int> above 0; TimesToRepeat 0 or 1 is refused, and
  ## leaving it out means no limit.
  .checkValue(SingleRepeat, paste0(at, "SingleRepeat"), 1, int, whole = TRUE)
  .checkValue(MultipleRepeat, paste0(at, "MultipleRepeat"), 1, int, whole = TRUE)
  .checkValue(TimesToRepeat, paste0(at, "TimesToRepeat"), 2, int, whole = TRUE)
  if (!is.null(TimesToRepeat) && is.null(MultipleRepeat)) {
    stop(at, "TimesToRepeat is read only after MultipleRepeat", call. = FALSE)
  }
  if (!is.null(SingleRepeat)) {
    stopifnot(
      !is.null(SingleRepeatCohortsRemoved),
      SingleRepeatCohortsRemoved %in% .harvestCohortsRemoved
    )
    if (SingleRepeatCohortsRemoved == "SpeciesList") {
      stopifnot(
        !is.null(SingleRepeatSpeciesList),
        is.data.frame(SingleRepeatSpeciesList),
        all(c("Species", "Cohorts") %in% colnames(SingleRepeatSpeciesList))
      )
    }
  }
  stopifnot(is.null(SingleRepeat) || is.null(MultipleRepeat))

  ## Library-Site-Harvest 525e886, src/BasicParameterParser.cs:377-415 refuses a species twice on a
  ## Plant line; src/cohort-selection/MultiSpeciesCohortSelector.cs:54-60: PlantOnly selects no
  ## cohorts, so it does nothing without species to plant.
  for (f in c("Plant", "SingleRepeatPlant")) {
    spp <- unlist(strsplit(trimws(as.character(get(f) %||% character(0))), "[[:space:]]+"))
    if (anyDuplicated(spp) > 0L) {
      stop(
        at,
        f,
        " lists a species more than once: ",
        paste(unique(spp[duplicated(spp)]), collapse = ", "),
        call. = FALSE
      )
    }
  }
  if (CohortsRemoved == "PlantOnly" && length(Plant) == 0L) {
    warning(at, "CohortsRemoved PlantOnly without Plant removes and plants nothing", call. = FALSE)
  }
  if (
    !is.null(SingleRepeat) &&
      SingleRepeatCohortsRemoved == "PlantOnly" &&
      !length(SingleRepeatPlant)
  ) {
    warning(
      at,
      "SingleRepeat CohortsRemoved PlantOnly without SingleRepeatPlant removes and plants nothing",
      call. = FALSE
    )
  }
  ## The parser would reject each of these at start-up.
  if (isTRUE(AllowOverlap) && SiteSelection != "PatchCutting") {
    stop("`AllowOverlap` applies only to `SiteSelection = \"PatchCutting\"`.", call. = FALSE)
  }
  if (!is.null(RepeatExactCells)) {
    stopifnot(is.logical(RepeatExactCells), length(RepeatExactCells) == 1L)
    if (is.null(MultipleRepeat)) {
      stop("`RepeatExactCells` is read only after `MultipleRepeat`.", call. = FALSE)
    }
    if (!RepeatExactCells && SiteSelection != "PatchCutting") {
      stop(
        "`RepeatExactCells = FALSE` applies only to `SiteSelection = \"PatchCutting\"`.",
        call. = FALSE
      )
    }
  }

  .checkPrescriptionTables(
    name,
    economic = if (StandRanking == "Economic") EconomicRankTable,
    fire = if (StandRanking == "FireHazard") FireHazardTable,
    forest = ForestTypeTable,
    lists = list(
      SpeciesList = if (CohortsRemoved == "SpeciesList") SpeciesList,
      SingleRepeatSpeciesList = if (
        !is.null(SingleRepeat) && SingleRepeatCohortsRemoved == "SpeciesList"
      ) {
        SingleRepeatSpeciesList
      }
    )
  )

  structure(
    list(
      name = name,
      StandRanking = StandRanking,
      EconomicRankTable = EconomicRankTable,
      FireHazardTable = FireHazardTable,
      TimeSinceLastFire = TimeSinceLastFire,
      TimeSinceLastWind = TimeSinceLastWind,
      MinimumAge = MinimumAge,
      MaximumAge = MaximumAge,
      StandAdjacency = StandAdjacency,
      AdjacencyType = AdjacencyType,
      AdjacencyNeighborSetAside = AdjacencyNeighborSetAside,
      MinimumTimeSinceLastHarvest = MinimumTimeSinceLastHarvest,
      ForestTypeTable = ForestTypeTable,
      PresalvageYears = PresalvageYears,
      SiteSelection = SiteSelection,
      MinTargetSize = MinTargetSize,
      MaxTargetSize = MaxTargetSize,
      PatchPercentage = PatchPercentage,
      PatchSize = PatchSize,
      AllowOverlap = AllowOverlap,
      RepeatExactCells = RepeatExactCells,
      MinTimeSinceDamage = MinTimeSinceDamage,
      PreventEstablishment = isTRUE(PreventEstablishment),
      CohortsRemoved = CohortsRemoved,
      SpeciesList = SpeciesList,
      Plant = Plant,
      SingleRepeat = SingleRepeat,
      SingleRepeatCohortsRemoved = SingleRepeatCohortsRemoved,
      SingleRepeatSpeciesList = SingleRepeatSpeciesList,
      SingleRepeatPlant = SingleRepeatPlant,
      MultipleRepeat = MultipleRepeat,
      TimesToRepeat = TimesToRepeat
    ),
    class = "HarvestPrescription"
  )
}

#' Specify a Biomass Harvest prescription block
#'
#' @param rx `HarvestPrescription` object (see [harvestPrescription()]).
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertPrescription <- function(rx) {
  stopifnot(inherits(rx, "HarvestPrescription"))

  c(
    glue::glue(">> ----------------------------------------------------------------"),
    glue::glue("Prescription    {rx$name}"),
    glue::glue(""),
    ## Keywords follow the order the Biomass Harvest parser reads them in
    ## (Library-Harvest-Mgmt InputParametersParser.cs, ReadRankingMethod() then
    ## ReadPrescriptions()): it reads each optional keyword once, in sequence,
    ## so one written out of order is not skipped but fails the parse.
    insertStandRanking(rx),
    insertValue("PresalvageYears", rx$PresalvageYears %||% NA),
    insertValue("MinimumAge", rx$MinimumAge %||% NA),
    insertValue("MaximumAge", rx$MaximumAge %||% NA),
    insertTimeSinceDisturbance(rx),
    insertValue("StandAdjacency", rx$StandAdjacency %||% NA),
    insertValue("AdjacencyType", rx$AdjacencyType %||% NA),
    insertValue("AdjacencyNeighborSetAside", rx$AdjacencyNeighborSetAside %||% NA),
    insertValue("MinimumTimeSinceLastHarvest", rx$MinimumTimeSinceLastHarvest %||% NA),
    insertForestTypeTable(rx$ForestTypeTable),
    insertSiteSelection(rx),
    insertValue("MinTimeSinceDamage", rx$MinTimeSinceDamage %||% NA),
    if (isTRUE(rx$PreventEstablishment)) c("PreventEstablishment", ""),
    insertCohortsRemoved(rx$CohortsRemoved, rx$SpeciesList),
    insertPlant(rx$Plant),
    insertSingleRepeat(rx),
    insertMultipleRepeat(rx)
  )
}

#' Specify the `StandRanking` portion of a Biomass Harvest prescription
#'
#' @param rx `HarvestPrescription` object.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertStandRanking <- function(rx) {
  method <- rx$StandRanking

  header <- glue::glue("StandRanking    {method}")

  if (method == "Economic") {
    c(header, "", insertEconomicRankTable(rx$EconomicRankTable))
  } else if (method == "FireHazard") {
    c(header, "", insertFireHazardTable(rx$FireHazardTable))
  } else {
    c(header, "")
  }
}

#' Specify the `EconomicRankTable` for a Biomass Harvest prescription
#'
#' @param df `data.frame` with columns `Species`, `EconomicRank`, `MinimumAge`.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertEconomicRankTable <- function(df) {
  c(
    glue::glue(">> Species    Economic Rank    Minimum Age"),
    glue::glue(">> -------    -------------    -----------"),
    apply(df[, c("Species", "EconomicRank", "MinimumAge")], 1, function(x) {
      glue::glue_collapse(x, sep = "    ")
    }),
    glue::glue("")
  )
}

#' Specify the `FireHazardTable` for a Biomass Harvest prescription
#'
#' @param df `data.frame` with columns `FuelType`, `FuelTypeRank`.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertFireHazardTable <- function(df) {
  c(
    glue::glue(">> Fuel Type Index    Fuel Type Rank"),
    glue::glue(">> ---------------    --------------"),
    apply(df[, c("FuelType", "FuelTypeRank")], 1, function(x) {
      glue::glue_collapse(x, sep = "    ")
    }),
    glue::glue("")
  )
}

#' Specify a `ForestTypeTable` for a Biomass Harvest prescription
#'
#' @param df (Optional) `data.frame` with columns `InclusionRule`, `AgeRange`,
#'   `PercentCells`, `Species`. When `NULL`, nothing is written.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertForestTypeTable <- function(df) {
  if (is.null(df)) {
    return(character(0))
  }
  stopifnot(
    is.data.frame(df),
    all(c("InclusionRule", "AgeRange", "PercentCells", "Species") %in% colnames(df))
  )

  c(
    glue::glue("ForestTypeTable"),
    glue::glue(">> InclusionRule    ageRange    percentCells    species"),
    glue::glue(">> -------------    --------    ------------    -------"),
    apply(df[, c("InclusionRule", "AgeRange", "PercentCells", "Species")], 1, function(x) {
      glue::glue_collapse(x, sep = "    ")
    }),
    glue::glue("")
  )
}

#' Specify the `TimeSinceLastFire` / `TimeSinceLastWind` requirement of a
#' Biomass Harvest prescription
#'
#' Written after `MaximumAge`, where the parser reads it, not beside
#' `StandRanking`.
#'
#' @param rx `HarvestPrescription` object.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertTimeSinceDisturbance <- function(rx) {
  c(
    insertValue(
      "TimeSinceLastFire",
      if (is.null(rx$TimeSinceLastFire)) NA else as.integer(rx$TimeSinceLastFire)
    ),
    insertValue(
      "TimeSinceLastWind",
      if (is.null(rx$TimeSinceLastWind)) NA else as.integer(rx$TimeSinceLastWind)
    )
  )
}

#' Specify the `SiteSelection` portion of a Biomass Harvest prescription
#'
#' @param rx `HarvestPrescription` object.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertSiteSelection <- function(rx) {
  method <- rx$SiteSelection

  line <- if (method %in% c("CompleteStandSpread", "PartialStandSpread")) {
    glue::glue("SiteSelection    {method}    {rx$MinTargetSize}    {rx$MaxTargetSize}")
  } else if (method == "PatchCutting") {
    pct <- appendPercent(as.character(rx$PatchPercentage))
    ## The parser reads AllowOverlap as a trailing word on this line and nowhere
    ## else; on a line of its own it fails the parse.
    overlap <- if (isTRUE(rx$AllowOverlap)) "    AllowOverlap" else ""
    glue::glue("SiteSelection    PatchCutting    {pct}    {rx$PatchSize}{overlap}")
  } else {
    glue::glue("SiteSelection    Complete")
  }

  c(line, "")
}

#' Specify the `CohortsRemoved` portion of a Biomass Harvest prescription
#'
#' @param method Character. One of `"ClearCut"`, `"PlantOnly"`, or `"SpeciesList"`.
#' @param species_list (Optional) `data.frame` with columns `Species` and `Cohorts`.
#'   Required when `method = "SpeciesList"`.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertCohortsRemoved <- function(method, species_list = NULL) {
  if (method == "SpeciesList") {
    c(
      glue::glue("CohortsRemoved    SpeciesList"),
      glue::glue(">> Species    Cohorts"),
      glue::glue(">> -------    ---------"),
      apply(species_list[, c("Species", "Cohorts")], 1, function(x) {
        glue::glue_collapse(x, sep = "    ")
      }),
      glue::glue("")
    )
  } else {
    c(glue::glue("CohortsRemoved    {method}"), glue::glue(""))
  }
}

#' Specify the `Plant` portion of a Biomass Harvest prescription
#'
#' @param species (Optional) Character vector of species codes.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertPlant <- function(species) {
  if (is.null(species) || length(species) == 0L) {
    return(character(0))
  }
  c(glue::glue("Plant    {glue::glue_collapse(species, sep = ' ')}"), glue::glue(""))
}

#' Specify a `SingleRepeat` harvest in a Biomass Harvest prescription
#'
#' @param rx `HarvestPrescription` object.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertSingleRepeat <- function(rx) {
  if (is.null(rx$SingleRepeat)) {
    return(character(0))
  }

  c(
    glue::glue("SingleRepeat    {as.integer(rx$SingleRepeat)}"),
    glue::glue(""),
    insertCohortsRemoved(rx$SingleRepeatCohortsRemoved, rx$SingleRepeatSpeciesList),
    insertPlant(rx$SingleRepeatPlant)
  )
}

#' Specify a `MultipleRepeat` harvest in a Biomass Harvest prescription
#'
#' @param rx `HarvestPrescription` object.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertMultipleRepeat <- function(rx) {
  if (is.null(rx$MultipleRepeat)) {
    return(character(0))
  }

  lines <- glue::glue("MultipleRepeat    {as.integer(rx$MultipleRepeat)}")
  if (!is.null(rx$TimesToRepeat)) {
    if (rx$TimesToRepeat < 0) {
      ## written by BiomassHarvest$write(), see .harvestRepeats()
      lines <- c(lines, ">> -1: no limit, not the TimesToRepeat of an earlier prescription")
    }
    lines <- c(lines, glue::glue("TimesToRepeat    {as.integer(rx$TimesToRepeat)}"))
  }
  ## Read only here, after MultipleRepeat and TimesToRepeat.
  if (!is.null(rx$RepeatExactCells)) {
    lines <- c(lines, glue::glue("RepeatExactCells    {yesno(rx$RepeatExactCells)}"))
  }
  c(lines, glue::glue(""))
}

#' Specify the `HarvestImplementations` table
#'
#' @param df `data.frame` with required columns `MgmtArea`, `Prescription`,
#'   `HarvestArea` and optional columns `BeginTime`, `EndTime`.
#'
#' @template return_insert
#'
#' @family Biomass Harvest helpers
#'
#' @keywords internal
insertHarvestImplementations <- function(df) {
  stopifnot(is.data.frame(df), all(c("MgmtArea", "Prescription", "HarvestArea") %in% colnames(df)))
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable

  has_begin <- "BeginTime" %in% colnames(df)
  has_end <- "EndTime" %in% colnames(df)
  cols <- c("MgmtArea", "Prescription", "HarvestArea")
  if (has_begin) {
    cols <- c(cols, "BeginTime")
  }
  if (has_end) {
    cols <- c(cols, "EndTime")
  }

  header <- if (has_end) {
    glue::glue(">> Mgmt Area    Prescription    Harvest Area    Begin Time    End Time")
  } else if (has_begin) {
    glue::glue(">> Mgmt Area    Prescription    Harvest Area    Begin Time")
  } else {
    glue::glue(">> Mgmt Area    Prescription    Harvest Area")
  }
  sep <- if (has_end) {
    glue::glue(">> ---------    ------------    ------------    ----------    --------")
  } else if (has_begin) {
    glue::glue(">> ---------    ------------    ------------    ----------")
  } else {
    glue::glue(">> ---------    ------------    ------------")
  }

  c(
    glue::glue("HarvestImplementations"),
    header,
    sep,
    apply(df[, cols, drop = FALSE], 1, function(x) {
      glue::glue_collapse(x, sep = "    ")
    }),
    glue::glue("")
  )
}

## One `Cohorts` value of a Biomass Harvest species list, as Library-Site-Harvest 525e886 reads it
## (src/BasicParameterParser.cs:140-262, 317-369; src/cohort-selection/AgeRangeParsing.cs:44-91)
## with Library-Biomass-Harvest db57937's partial-thinning percentages (src/PartialThinning.cs:
## 55-125): one keyword alone, or ages and ranges from 1 to 65535 that neither repeat nor overlap,
## each with an optional `(p%)` from 0 to 100. Spaces may come before `(` and inside it.
.harvestCohortsOk <- function(x) {
  x <- trimws(as.character(x))
  if (x %in% c("All", "Youngest", "AllExceptYoungest", "Oldest", "AllExceptOldest")) {
    return(TRUE)
  }
  if (startsWith(x, "1/")) {
    return(grepl("^1/[0-9]+$", x) && .wholeIn(substring(x, 3L), 1, 65535))
  }
  x <- gsub("[[:space:]]*\\([[:space:]]*", "(", x)
  x <- gsub("[[:space:]]*%[[:space:]]*\\)", "%)", x)
  tok <- strsplit(x, "[[:space:]]+")[[1L]]
  re <- "^([0-9]+)(-([0-9]+))?(\\(([0-9.]+)%\\))?$"
  if (length(tok) == 0L || !all(grepl(re, tok))) {
    return(FALSE)
  }
  lo <- as.numeric(sub(re, "\\1", tok))
  hi <- ifelse(grepl("^[0-9]+-", tok), as.numeric(sub(re, "\\3", tok)), lo)
  pct <- suppressWarnings(as.numeric(sub(re, "\\5", tok)))
  okPct <- !grepl("(", tok, fixed = TRUE) | (!is.na(pct) & pct <= 100)
  o <- order(lo)
  all(lo >= 1 & lo <= hi & hi <= 65535 & okPct) &&
    all(utils::tail(lo[o], -1L) > utils::head(hi[o], -1L))
}

## The tables of a Biomass Harvest prescription, as Library-Harvest-Mgmt 49c6f81 reads them
## (src/InputParametersParser.cs:500-536 economic ranks, :540-585 fuel types, :599-688 forest
## types; src/stand-ranking/InclusionRule.cs:33-41 reads any PercentCells but a whole number as
## `highest`) and the species lists as Library-Site-Harvest 525e886 does
## (src/BasicParameterParser.cs:67-139). `lists` names the species lists to check. NULL tables are
## not written, so not checked. Stops with every problem found.
.checkPrescriptionTables <- function(name, economic, fire, forest, lists) {
  p <- .landisProblems()
  none <- function(df, what) p$add(!is.null(df) && nrow(df) == 0L, what, "no rows")

  if (!is.null(economic)) {
    none(economic, "EconomicRankTable")
    sp <- as.character(economic$Species)
    p$add(duplicated(sp), "EconomicRankTable: species listed twice", sp)
    p$add(
      !.wholeIn(economic$EconomicRank, 0, 100),
      "EconomicRankTable: EconomicRank must be a whole number from 0 to 100",
      sp,
      economic$EconomicRank
    )
    p$add(
      !.wholeIn(economic$MinimumAge, 0, 65535),
      "EconomicRankTable: MinimumAge must be a whole number from 0 to 65535",
      sp,
      economic$MinimumAge
    )
  }

  if (!is.null(fire)) {
    none(fire, "FireHazardTable")
    ft <- fire$FuelType
    p$add(duplicated(ft), "FireHazardTable: fuel type listed twice", ft)
    ## the table is `new FireRiskParameters[150]` (src/stand-ranking/FireRiskTable.cs:14-29)
    p$add(
      !.wholeIn(ft, 0, 149),
      "FireHazardTable: FuelType must be a whole number from 0 to 149",
      ft
    )
    p$add(
      !.wholeIn(fire$FuelTypeRank, 0, 100),
      "FireHazardTable: FuelTypeRank must be a whole number from 0 to 100",
      ft,
      fire$FuelTypeRank
    )
  }

  if (!is.null(forest)) {
    row <- paste("row", seq_len(nrow(forest)))
    rule <- as.character(forest$InclusionRule)
    p$add(
      !rule %in% c("Optional", "Required", "Forbidden"),
      "ForestTypeTable: InclusionRule must be Optional, Required or Forbidden",
      row,
      rule
    )
    age <- trimws(as.character(forest$AgeRange))
    re <- "^([0-9]+)(-([0-9]+))?$"
    lo <- suppressWarnings(as.numeric(sub(re, "\\1", age)))
    hi <- ifelse(grepl("-", age), suppressWarnings(as.numeric(sub(re, "\\3", age))), lo)
    p$add(
      !(grepl(re, age) & lo >= 1 & lo <= hi & hi <= 65535),
      "ForestTypeTable: AgeRange must be an age or a range a-b, 1 <= a <= b <= 65535",
      row,
      age
    )
    pc <- trimws(as.character(forest$PercentCells))
    p$add(
      !(tolower(pc) == "highest" | (grepl("^[0-9]+%?$", pc) & .wholeIn(sub("%$", "", pc), 0, 100))),
      "ForestTypeTable: PercentCells must be highest or a whole number from 0 to 100",
      row,
      pc
    )
    twice <- vapply(
      strsplit(trimws(as.character(forest$Species)), "[[:space:]]+"),
      function(s) paste(unique(s[duplicated(s)]), collapse = " "),
      ""
    )
    p$add(nzchar(twice), "ForestTypeTable: species listed twice in a row", row, twice)
    p$add(
      sum(rule == "Optional") == 1L,
      "ForestTypeTable",
      "one Optional row, where LANDIS-II needs none or more than one"
    )
  }

  for (what in names(lists)) {
    df <- lists[[what]]
    if (is.null(df)) {
      next
    }
    none(df, what)
    sp <- as.character(df$Species)
    p$add(duplicated(sp), paste0(what, ": species listed twice"), sp)
    p$add(
      !vapply(df$Cohorts, .harvestCohortsOk, logical(1)),
      paste0(
        what,
        ": Cohorts LANDIS-II cannot read (one keyword alone, or ages and ranges from 1 to 65535",
        " that do not overlap, each with an optional (p%) from 0 to 100)"
      ),
      sp,
      df$Cohorts
    )
  }

  p$stop_if_any(paste0("Prescription ", name, " tables"))
}

## A Biomass Harvest log path: HM src/InputParameters.cs:129-175 refuses an empty or blank one
## ("Path is empty string", "Path is just whitespace"). NULL passes.
.checkLogPath <- function(value, name) {
  ok <- is.character(value) && length(value) == 1L && !is.na(value) && nzchar(trimws(value))
  if (!is.null(value) && !ok) {
    stop(name, " must be a non-blank file path", call. = FALSE)
  }
  value
}

## The prescriptions `rx` as Biomass Harvest should read them with harvest timestep `ts`. HM
## src/InputParametersParser.cs:874-891 rounds a repeat interval up to the next multiple of the
## timestep and logs a note; this warns the same. :209-213 and :277-306 keep TimesToRepeat and
## RepeatExactCells from one MultipleRepeat prescription for the next ones that leave them out, so
## those get them written: TimesToRepeat -1 means no limit, as leaving it out does
## (src/repeat-harvest/RepeatHarvest.cs:93-99), and RepeatExactCells yes is the default.
.harvestRepeats <- function(rx, ts) {
  times <- FALSE
  exact <- TRUE
  for (i in seq_along(rx)) {
    r <- rx[[i]]
    for (f in c("SingleRepeat", "MultipleRepeat")) {
      iv <- r[[f]]
      if (!is.null(iv) && iv %% ts != 0) {
        warning(
          sprintf(
            "Prescription %s: %s %s is not a multiple of Timestep %s; LANDIS-II rounds it up to %s",
            r$name,
            f,
            iv,
            ts,
            (iv %/% ts + 1) * ts
          ),
          call. = FALSE
        )
      }
    }
    if (is.null(r$MultipleRepeat)) {
      next
    }
    if (is.null(r$TimesToRepeat) && times) {
      r$TimesToRepeat <- -1L
    }
    if (is.null(r$RepeatExactCells) && !exact) {
      r$RepeatExactCells <- TRUE
    }
    times <- times || !is.null(r$TimesToRepeat)
    exact <- r$RepeatExactCells %||% exact
    rx[[i]] <- r
  }
  rx
}

## The HarvestImplementations rows as HM src/InputParametersParser.cs:904-1030 reads them: MgmtArea a
## ushort (:916-923), a defined prescription (:926-931), HarvestArea a percentage above 0 and at most
## 100, `%Stands` for a share of stands (:934-965; Library-Utilities src/Percentage.cs:105-118), and
## BeginTime and EndTime whole years read by position (:967-1030). A HarvestArea given as a number
## is a percentage. Returns the rows to write; stops with every problem found.
.checkHarvestImplementations <- function(df, prescriptions) {
  if ("EndTime" %in% colnames(df) && !"BeginTime" %in% colnames(df)) {
    stop(
      "HarvestImplementations: an EndTime column needs a BeginTime column ",
      "(the parser reads them by position)",
      call. = FALSE
    )
  }
  p <- .landisProblems()
  row <- paste("row", seq_len(nrow(df)))
  int <- .Machine$integer.max
  p$add(
    !.wholeIn(df$MgmtArea, 0, 65535),
    "MgmtArea must be a whole number from 0 to 65535",
    row,
    df$MgmtArea
  )
  p$add(
    !as.character(df$Prescription) %in% prescriptions,
    "Prescription not defined",
    row,
    df$Prescription
  )
  ha <- trimws(as.character(df$HarvestArea))
  ha <- ifelse(grepl("^[0-9]*\\.?[0-9]+$", ha), paste0(ha, "%"), ha)
  re <- "^([0-9]*\\.?[0-9]+)%(Stands)?$"
  pct <- suppressWarnings(as.numeric(sub(re, "\\1", ha)))
  p$add(
    !(grepl(re, ha) & pct > 0 & pct <= 100),
    "HarvestArea must be a percentage above 0 and at most 100, as a number or text such as 10% or 10%Stands",
    row,
    ha
  )
  if ("BeginTime" %in% colnames(df)) {
    p$add(
      !.wholeIn(df$BeginTime, 0, int),
      "BeginTime must be a whole number of years, 0 or more",
      row,
      df$BeginTime
    )
  }
  if ("EndTime" %in% colnames(df)) {
    b <- suppressWarnings(as.numeric(as.character(df$BeginTime)))
    e <- suppressWarnings(as.numeric(as.character(df$EndTime)))
    p$add(
      !.wholeIn(df$EndTime, 0, int) | (!is.na(b) & e < b),
      "EndTime must be a whole number, BeginTime or more",
      row,
      df$EndTime
    )
  }
  p$stop_if_any("HarvestImplementations")
  df$HarvestArea <- ha
  df
}
