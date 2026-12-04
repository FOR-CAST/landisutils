#' PnET Biomass Output Extension
#'
#' Companion output extension to [PnETSuccession]; both share the same user
#' guide. §11 of the v6.0 guide documents the `LandisData "Output-PnET"`
#' input file format and the supported output keywords (e.g. `WoodBiomass`,
#' `LeafAreaIndex`, the `Monthly*` keywords, etc.); §11.5 covers the
#' output-file-name templates and the `{species}` / `{timestep}` placeholders.
#' The keywords and template rules here follow the extension's parser
#' (Output-PnET 6.1), which differs from the guide in places.
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II PnET-Succession v6.0 Extension User Guide (§11
#'   covers the Output-PnET input file)
#'   <https://github.com/LANDIS-II-Foundation/Extension-Output-Biomass-PnET/blob/master/docs/LANDIS-II%20PnET-Succession%20v6.0%20User%20Guide%20Jan21%202026.pdf>
#'
#' @seealso
#' [PnETSuccession] (this extension's required succession backend; output
#' fields here consume PnET-specific cohort state).
#'
#' @family PnET Output helpers
#'
#' @export
OutputBiomassPnET <- R6Class(
  "OutputBiomassPnET",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer. Years between output snapshots.
    #' @param Species Character vector of species codes, or `"all"` / `"none"`.
    #' @param Outputs Named list mapping LANDIS-II output keywords (any of
    #'   `r paste0("\\code{", .pnetOutputKeywords, "}", collapse = ", ")`) to character file
    #'   templates. The only placeholders are `{species}` and `{timestep}`.
    #'   Tables (`r .fmtKeys(.pnetOutputTableKeywords)`) end in `.csv` or
    #'   `.txt`; every other output is a map ending in `.img`, and
    #'   `r .fmtKeys(.pnetOutputTimestepEndingKeywords)` must end in
    #'   `-{timestep}.img` or `_{timestep}.img`, from which the extension
    #'   derives the name of its summary CSV. No whitespace.
    #'   Use `defaultPnETOutputFiles()` for a sensible default set.
    initialize = function(path, Timestep = NULL, Species = "all", Outputs = NULL) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      private$.LandisData <- "Output-PnET"
      self$Timestep <- Timestep

      self$type <- "other"
      self$path <- path
      self$files <- "output-biomass-pnet.txt" ## file won't exist yet

      ## additional fields for this extension
      self$Species <- Species
      self$Outputs <- Outputs %||% defaultPnETOutputFiles()
    },

    #' @description Write extension inputs to disk
    write = function() {
      stopifnot(!is.null(self$Timestep), !is.null(self$Species))

      ## the parser reads the first species on the Species line, then one per line
      sp <- self$Species
      species_lines <- if (length(sp) == 1L && tolower(sp) %in% c("all", "none")) {
        paste("Species", toupper(sp))
      } else {
        c(paste("Species", sp[1L]), sp[-1L])
      }

      output_lines <- unlist(lapply(names(self$Outputs), function(nm) {
        insertValue(nm, self$Outputs[[nm]])
      }))

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          species_lines,
          glue::glue(""),
          output_lines
        ),
        file.path(self$path, self$files[1])
      )

      return(invisible(self))
    }
  ),

  private = list(.Species = NULL, .Outputs = NULL),

  active = list(
    #' @field Species Character vector of species codes, or `"all"` / `"none"`.
    Species = function(value) {
      if (missing(value)) {
        return(private$.Species)
      } else {
        if (!is.null(value)) {
          stopifnot(
            is.character(value),
            length(value) >= 1L,
            all(nzchar(value)),
            !anyNA(value),
            !anyDuplicated(value),
            !any(grepl("\\s", value))
          )
        }
        private$.Species <- value
      }
    },

    #' @field Outputs Named list mapping LANDIS-II output keywords to file
    #'   patterns.
    Outputs = function(value) {
      if (missing(value)) {
        return(private$.Outputs)
      } else {
        if (is.null(value)) {
          private$.Outputs <- list()
          return(invisible())
        }
        private$.Outputs <- .pnetCheckOutputs(value)
      }
    }
  )
)

#' Recognized output-keyword names for the PnET Output extension
#'
#' Names accepted by [OutputBiomassPnET]'s `Outputs` argument; mirrors the
#' upstream parser in `Extension-Output-Biomass-PnET/src/InputParametersParser.cs`.
#'
#' @keywords internal
.pnetOutputKeywords <- c(
  "Wood-RootBiomass",
  "Wood-FoliageBiomass",
  "WoodBiomass",
  "WoodySenescence",
  "FoliageSenescence",
  "AET",
  "AETAvg",
  "LeafAreaIndex",
  "Establishment",
  "EstablishmentProbability",
  "MonthlyNetPsn",
  "MonthlyFolResp",
  "MonthlyGrossPsn",
  "MonthlyMaintResp",
  "Albedo",
  "MonthlyActiveLayerDepth",
  "MonthlyFrostDepth",
  "MonthlyAvgSnowPack",
  "MonthlyAvgWater",
  "MonthlyAvgLAI",
  "MonthlyEvap",
  "MonthlyInterception",
  "MonthlyActualTrans",
  "MonthlyLeakage",
  "MonthlyRunoff",
  "MonthlyAET",
  "MonthlyPotentialEvap",
  "MonthlyPotentialTrans",
  "Water",
  "SubCanopyPAR",
  "RootBiomass",
  "FoliageBiomass",
  "CohortsPerSpecies",
  "AnnualPsn",
  "WoodyDebris",
  "Litter",
  "AgeDistribution",
  "CohortBalance",
  "EstablishmentTable",
  "MortalityTable",
  "NSC",
  "PET",
  "SiteMossDepth"
)

## Output-PnET keywords that write tables rather than maps.
.pnetOutputTableKeywords <- c("CohortBalance", "EstablishmentTable", "MortalityTable")

## Map keywords whose summary CSV name the extension derives by replacing `-{timestep}.img` or
## `_{timestep}.img` with `.csv` (PlugIn.cs); any other ending leaves the CSV unnamed.
.pnetOutputTimestepEndingKeywords <- c(
  "PET",
  "AETAvg",
  "AnnualPsn",
  "MonthlyNetPsn",
  "Albedo",
  "MonthlyActiveLayerDepth",
  "MonthlyFrostDepth"
)

#' Default `Outputs` list for the PnET Biomass Output extension
#'
#' Covers the most commonly enabled outputs, with the file templates of the
#' upstream PnET-Succession v8 example
#' (`deploy/examples/biomass-Pnet-succession-example-v8/biomass.outputPnET.txt`).
#'
#' @returns Named list mapping output keywords to relative file patterns.
#'
#' @family PnET Output helpers
#'
#' @export
defaultPnETOutputFiles <- function() {
  list(
    WoodBiomass = "output/WoodBiomass/WoodBiomass-{species}-{timestep}.img",
    LeafAreaIndex = "output/LeafAreaIndex/lai{timestep}.img",
    Water = "output/SoilWater/water{timestep}.img",
    SubCanopyPAR = "output/SubCanopyPar/SCpar-{timestep}.img",
    AgeDistribution = "output/AgeDist/Age{timestep}.img",
    CohortBalance = "output/TotalCohorts.csv"
  )
}

## Check an `Outputs` list against the Output-PnET parser's rules; returns it unchanged.
.pnetCheckOutputs <- function(x) {
  stopifnot(
    is.list(x),
    !is.null(names(x)),
    all(nzchar(names(x))),
    all(vapply(x, function(v) is.character(v) && length(v) == 1L && !is.na(v), logical(1)))
  )
  unknown <- setdiff(names(x), .pnetOutputKeywords)
  if (length(unknown) > 0L) {
    stop(
      "unknown Output-PnET keywords: ",
      paste(unknown, collapse = ", "),
      ". Allowed: ",
      paste(.pnetOutputKeywords, collapse = ", ")
    )
  }
  if (anyDuplicated(names(x))) {
    stop(
      "Output-PnET keywords given twice: ",
      paste(unique(names(x)[duplicated(names(x))]), collapse = ", ")
    )
  }

  problems <- character(0)
  for (k in names(x)) {
    v <- x[[k]]
    if (grepl("\\s", v)) {
      problems <- c(problems, sprintf("%s: '%s' contains whitespace", k, v))
    }
    ph <- setdiff(regmatches(v, gregexpr("\\{[^}]*\\}", v))[[1L]], c("{species}", "{timestep}"))
    if (length(ph) > 0L) {
      problems <- c(
        problems,
        sprintf(
          "%s: %s is not replaced; use only {species} and {timestep}",
          k,
          paste(ph, collapse = ", ")
        )
      )
    }
    if (k %in% .pnetOutputTableKeywords) {
      if (!grepl("\\.(csv|txt)$", v)) {
        problems <- c(problems, sprintf("%s: a table, so its file must end in .csv or .txt", k))
      }
    } else if (k %in% .pnetOutputTimestepEndingKeywords) {
      if (!grepl("[-_]\\{timestep\\}\\.img$", v)) {
        problems <- c(
          problems,
          sprintf(
            "%s: must end in -{timestep}.img or _{timestep}.img, from which its CSV is named",
            k
          )
        )
      }
    } else if (!grepl("\\.img$", v)) {
      problems <- c(problems, sprintf("%s: a map, so its file must end in .img", k))
    }
  }
  if (length(problems) > 0L) {
    stop("Output-PnET file templates:\n", paste0("  - ", problems, collapse = "\n"))
  }
  x
}
