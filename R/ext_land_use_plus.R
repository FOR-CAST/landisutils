#' Land Use Plus Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Land Use Plus v4 Extension User Guide
#'   <https://github.com/LANDIS-II-Foundation/Extension-Land-Use-Plus/blob/master/docs/Land%20Use%20Plus%20v4.0%20User%20Guide.pdf>
#'
#' @family Land Use Plus helpers
#'
#' @export
LandUsePlus <- R6Class(
  "LandUsePlus",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer. Years between land-use evaluations.
    #' @param InputMaps Character. Template path for the per-timestep land-use
    #'   rasters (e.g. `"landuse-{timestep}.tif"`), relative to `path`. `$write()`
    #'   registers the maps it finds.
    #' @param SiteLog (Optional) Character. Relative path to the per-site CSV
    #'   change log.
    #' @param ExternalScript,ExternalExecutable (Optional) Character. Used to
    #'   enable the LANDIS-Pause hook for an external script (user guide
    #'   sections 3.2.5 and 3.2.6). Give both: with only one, Land Use Plus
    #'   runs no script.
    #' @param LandUses List of `LandUseType` objects (see [landUseType()]).
    initialize = function(
      path,
      Timestep = NULL,
      InputMaps = NULL,
      SiteLog = NULL,
      ExternalScript = NULL,
      ExternalExecutable = NULL,
      LandUses = list()
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields. The v8-release Docker image registers this
      ## extension as "Land Use Change" in scenario.txt's extension list, but
      ## the parser inside the extension's own config file expects the legacy
      ## "Land Use" header. Both verified against
      ## ghcr.io/landis-ii-foundation/landis-ii-v8-release:main.
      private$.LandisData <- "Land Use"
      private$.scenarioName <- "Land Use Change"
      self$Timestep <- Timestep

      ## v8-release classifies "Land Use Change" as a disturbance extension
      ## (verified against the runtime parser); the v7 docs called it "other"
      ## but Core8 + parser say disturbance.
      self$type <- "disturbance"
      self$path <- path
      self$files <- "land-use.txt" ## file won't exist yet

      ## additional fields
      self$InputMaps <- InputMaps %||% "landuse-{timestep}.tif"
      self$SiteLog <- SiteLog
      self$ExternalScript <- ExternalScript
      self$ExternalExecutable <- ExternalExecutable
      self$LandUses <- LandUses
    },

    #' @param value `LandUseType` object to append to `$LandUses`.
    add_land_use = function(value) {
      stopifnot(inherits(value, "LandUseType"))
      private$.LandUses <- c(private$.LandUses, list(value))
    },

    #' @description Write extension inputs to disk
    write = function() {
      stopifnot(!is.null(self$InputMaps), length(self$LandUses) >= 1L)

      ## LUP 48bd05c src/ParameterParser.cs:107-125 refuses a name or map code used twice
      nms <- vapply(self$LandUses, function(lu) lu$name, character(1))
      codes <- vapply(self$LandUses, function(lu) lu$mapCode, integer(1))
      if (anyDuplicated(nms) > 0L) {
        stop(
          "Land use names must be unique; repeated: ",
          toString(unique(nms[duplicated(nms)])),
          call. = FALSE
        )
      }
      if (anyDuplicated(codes) > 0L) {
        stop(
          "Land use map codes must be unique; repeated: ",
          toString(unique(codes[duplicated(codes)])),
          call. = FALSE
        )
      }

      ## LUP src/Pause.cs:24-40 runs the external script only when both are given
      pause <- c(
        ExternalScript = !is.null(self$ExternalScript),
        ExternalExecutable = !is.null(self$ExternalExecutable)
      )
      if (sum(pause) == 1L) {
        warning(
          names(pause)[pause],
          " without ",
          names(pause)[!pause],
          ": Land Use Plus runs no external script",
          call. = FALSE
        )
      }

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertValue("InputMaps", self$InputMaps),
          if (!is.null(self$SiteLog)) insertValue("SiteLog", self$SiteLog),
          if (!is.null(self$ExternalScript)) {
            insertValue("ExternalScript", self$ExternalScript)
          },
          if (!is.null(self$ExternalExecutable)) {
            insertValue("ExternalExecutable", self$ExternalExecutable)
          },
          unlist(lapply(self$LandUses, insertLandUseType))
        ),
        file.path(self$path, self$files[1])
      )

      ## LUP src/Main.cs:152-158 reads the map for each year it runs; the years depend on the
      ## scenario's Duration, so register the maps present (validate_landis_scenario() checks them)
      for (f in .timestepFiles(self$InputMaps, self$path)) {
        self$add_file(f)
      }

      return(invisible(self))
    }
  ),

  private = list(
    .InputMaps = NULL,
    .SiteLog = NULL,
    .ExternalScript = NULL,
    .ExternalExecutable = NULL,
    .LandUses = list()
  ),

  active = list(
    #' @field InputMaps Character. Template for per-timestep land-use rasters;
    #'   must contain the literal placeholder `{timestep}` and end in `.tif`
    #'   (LU+ v4 only accepts GeoTIFF).
    InputMaps = function(value) {
      if (missing(value)) {
        return(private$.InputMaps)
      } else {
        if (!is.null(value)) {
          ## UT 1293ebe src/OutputPath.cs:39-54; LUP src/MapNames.cs:22-35 knows only {timestep}
          .checkTemplate(value, "InputMaps")
          if (!grepl("\\.tif$", value, ignore.case = TRUE)) {
            stop("`InputMaps` must end in `.tif` (LU+ v4 only accepts GeoTIFF).")
          }
        }
        private$.InputMaps <- value
      }
    },

    #' @field SiteLog (Optional) Character. Relative file path.
    SiteLog = function(value) {
      if (missing(value)) {
        return(private$.SiteLog)
      } else {
        if (!is.null(value)) {
          ## LUP src/Parameters.cs:73-75, 91-93, 109-111 refuse an empty value
          .checkLogPath(value, "SiteLog")
          private$.SiteLog <- .relPath(value, self$path)
        } else {
          private$.SiteLog <- NULL
        }
      }
    },

    #' @field ExternalScript (Optional) Character.
    ExternalScript = function(value) {
      if (missing(value)) {
        private$.ExternalScript
      } else {
        private$.ExternalScript <- .checkLogPath(value, "ExternalScript")
      }
    },

    #' @field ExternalExecutable (Optional) Character.
    ExternalExecutable = function(value) {
      if (missing(value)) {
        private$.ExternalExecutable
      } else {
        private$.ExternalExecutable <- .checkLogPath(value, "ExternalExecutable")
      }
    },

    #' @field LandUses List of `LandUseType` objects.
    LandUses = function(value) {
      if (missing(value)) {
        return(private$.LandUses)
      } else {
        if (is.null(value)) {
          private$.LandUses <- list()
          return(invisible())
        }
        if (inherits(value, "LandUseType")) {
          value <- list(value)
        }
        stopifnot(is.list(value), all(vapply(value, inherits, logical(1), "LandUseType")))
        private$.LandUses <- value
      }
    },

    output_files = function(value) {
      if (!missing(value)) {
        stop("`output_files` is read-only", call. = FALSE)
      }
      c(self$SiteLog) ## NULL when SiteLog not configured
    }
  )
)

#' Allowed Land Use Plus `LandCoverChange` types
#' @keywords internal
.landCoverChangeTypes <- c("NoChange", "RemoveTrees", "InsectDefoliation")

#' Construct a Land Use type
#'
#' Defines one land use entry for [LandUsePlus]. Each land use has a
#' unique `name` and `mapCode`, an `allowHarvest` flag, an optional
#' `preventEstablishment` flag, and one or more `landCoverChange()`
#' blocks describing what happens to existing trees.
#'
#' @param name Character. Land-use name. Written quoted, so it may contain
#'   spaces; it may not contain `<<`, which LANDIS-II reads as a comment.
#' @param mapCode Integer. Code of this land use in the input maps, a whole
#'   number from 0 to 65535.
#' @param allowHarvest Logical (or `"yes"`/`"no"`). Whether harvesting is
#'   permitted. Defaults to `TRUE` to match the LU+ v4 user-guide default.
#' @param preventEstablishment Logical. When `TRUE`, the keyword
#'   `PreventEstablishment` is emitted (which blocks tree establishment).
#' @param changes List of `LandCoverChange` objects (see [landCoverChange()]),
#'   each type at most once.
#' @param plant (Optional) Character vector of species codes to plant. Kept for
#'   compatibility: it is given to the last change, which must be a
#'   `"RemoveTrees"` or `"InsectDefoliation"` change without a `plant` of its
#'   own. Prefer `plant` in [landCoverChange()].
#'
#' @returns A list of class `"LandUseType"`.
#'
#' @family Land Use Plus helpers
#'
#' @export
landUseType <- function(
  name,
  mapCode,
  allowHarvest = TRUE,
  preventEstablishment = FALSE,
  changes = list(),
  plant = NULL
) {
  stopifnot(
    is.character(name),
    length(name) == 1L,
    !is.na(name),
    nzchar(name),
    !is.null(mapCode),
    !is.null(allowHarvest)
  )
  at <- paste0("Land use ", name, ": ")
  ## the name is written quoted (insertLandUseType()); Library-Core src/Core/Data.cs:58-70 cuts a
  ## line at `<<`, and Library-Utilities 1293ebe src/String.cs:50-96 drops a backslash before a quote
  if (grepl("<<", name, fixed = TRUE)) {
    stop(at, "`<<` starts a comment in LANDIS-II files", call. = FALSE)
  }
  if (grepl("\\\\('|$)", name)) {
    stop(
      at,
      "a backslash before ' or at the end of the name is dropped by LANDIS-II",
      call. = FALSE
    )
  }
  ## LUP 48bd05c src/ParameterParser.cs:97 reads MapCode as a ushort
  .checkValue(mapCode, "mapCode", 0, 65535, whole = TRUE)

  if (inherits(changes, "LandCoverChange")) {
    changes <- list(changes)
  }
  stopifnot(
    is.list(changes),
    length(changes) >= 1L,
    all(vapply(changes, inherits, logical(1), "LandCoverChange"))
  )
  ## LUP src/ParameterParser.cs:143-150
  types <- vapply(changes, function(x) x$type, "")
  if (anyDuplicated(types) > 0L) {
    stop(
      at,
      "each change type once; repeated: ",
      toString(unique(types[duplicated(types)])),
      call. = FALSE
    )
  }

  ## LUP src/ParameterParser.cs:194, 207 read Plant only straight after the cohort list of a
  ## RemoveTrees or InsectDefoliation change, as that change's planting
  if (!is.null(plant)) {
    n <- length(changes)
    if (changes[[n]]$type == "NoChange") {
      stop(
        at,
        "plant needs a RemoveTrees or InsectDefoliation change last; got NoChange",
        call. = FALSE
      )
    }
    if (!is.null(changes[[n]]$plant)) {
      stop(at, "give plant to landCoverChange() or landUseType(), not both", call. = FALSE)
    }
    changes[[n]]$plant <- .landUsePlant(plant, at)
  }

  structure(
    list(
      name = name,
      mapCode = as.integer(mapCode),
      allowHarvest = yesno(allowHarvest),
      preventEstablishment = isTRUE(preventEstablishment),
      changes = changes
    ),
    class = "LandUseType"
  )
}

#' Construct a Land Cover Change for a [landUseType()]
#'
#' One `landCoverChange()` describes what happens to existing tree cohorts
#' on a site that transitions to (or remains in) a particular land use.
#'
#' @param type Character. One of `"NoChange"`, `"RemoveTrees"`,
#'   `"InsectDefoliation"`.
#' @param repeatHarvest Logical (or `"yes"`/`"no"`). When `TRUE`, the
#'   removal/defoliation is re-applied each timestep.
#' @param cohorts (Required for `"RemoveTrees"` / `"InsectDefoliation"`)
#'   List of `CohortSelector` objects (see [cohortSelector()]), one per species.
#' @param plant (Optional, `"RemoveTrees"` / `"InsectDefoliation"` only)
#'   Character vector of species codes to plant after this change, each once.
#'
#' @returns A list of class `"LandCoverChange"`.
#'
#' @family Land Use Plus helpers
#'
#' @export
landCoverChange <- function(type, repeatHarvest = FALSE, cohorts = NULL, plant = NULL) {
  stopifnot(type %in% .landCoverChangeTypes)

  if (type == "NoChange") {
    if (!is.null(cohorts)) {
      stop("`cohorts` must be NULL when type = \"NoChange\".")
    }
    if (!is.null(plant)) {
      stop("plant needs a RemoveTrees or InsectDefoliation change; got NoChange", call. = FALSE)
    }
  } else {
    if (inherits(cohorts, "CohortSelector")) {
      cohorts <- list(cohorts)
    }
    stopifnot(
      is.list(cohorts),
      length(cohorts) >= 1L,
      all(vapply(cohorts, inherits, logical(1), "CohortSelector"))
    )
    ## Library-Site-Harvest 525e886 src/BasicParameterParser.cs:67-79 refuses a species twice
    spp <- vapply(cohorts, function(x) x$species, "")
    if (anyDuplicated(spp) > 0L) {
      stop(
        type,
        " lists a species more than once: ",
        toString(unique(spp[duplicated(spp)])),
        call. = FALSE
      )
    }
  }

  structure(
    list(
      type = type,
      repeatHarvest = yesno(repeatHarvest),
      cohorts = cohorts,
      plant = .landUsePlant(plant, paste0(type, ": "))
    ),
    class = "LandCoverChange"
  )
}

#' Construct a cohort selector for a Land Use Plus change block
#'
#' Bundles a species code with one or more `(low, high, percent)` age-range
#' selections. Multiple ranges may be passed for the same species.
#'
#' @param species Character. Species code.
#' @param ranges `data.frame` with columns `low`, `high`, `percent`. `low`
#'   may equal `high` (single age) and `percent` is the proportion (0-100)
#'   of cohorts in that range that are affected.
#'
#' @returns A list of class `"CohortSelector"`.
#'
#' @examples
#' cohortSelector(
#'   species = "querrubr",
#'   ranges = data.frame(low = c(1, 71), high = c(62, 200), percent = c(20, 25))
#' )
#'
#' @family Land Use Plus helpers
#'
#' @export
cohortSelector <- function(species, ranges) {
  stopifnot(
    is.character(species),
    length(species) == 1L,
    nzchar(species),
    is.data.frame(ranges),
    all(c("low", "high", "percent") %in% colnames(ranges))
  )
  at <- paste0("cohortSelector ", species, ": ")
  if (nrow(ranges) == 0L) {
    stop(at, "ranges has no rows", call. = FALSE)
  }
  ## Library-Site-Harvest 525e886 src/cohort-selection/AgeRangeParsing.cs:44-91 reads an age or
  ## range of whole numbers from 1 to 65535, low <= high; src/BasicParameterParser.cs:317-369
  ## refuses a repeated age and ranges that overlap
  lo <- ranges$low
  hi <- ranges$high
  got <- paste0(lo, "-", hi, collapse = ", ")
  if (!isTRUE(all(.wholeIn(lo, 1, 65535) & .wholeIn(hi, 1, 65535) & lo <= hi))) {
    stop(at, "ages must be whole numbers with 1 <= low <= high <= 65535; got ", got, call. = FALSE)
  }
  o <- order(lo)
  if (any(utils::tail(lo[o], -1L) <= utils::head(hi[o], -1L))) {
    stop(at, "age ranges overlap; got ", got, call. = FALSE)
  }
  pc <- suppressWarnings(as.numeric(as.character(ranges$percent)))
  if (!isTRUE(all(!is.na(pc) & pc >= 0 & pc <= 100))) {
    stop(at, "percent must be from 0 to 100; got ", toString(ranges$percent), call. = FALSE)
  }

  structure(
    list(
      species = species,
      ranges = data.frame(low = as.integer(lo), high = as.integer(hi), percent = pc)
    ),
    class = "CohortSelector"
  )
}

#' Specify a single `LandUse` block for the Land Use Plus extension
#'
#' @param lu `LandUseType` object.
#'
#' @template return_insert
#'
#' @family Land Use Plus helpers
#'
#' @keywords internal
insertLandUseType <- function(lu) {
  stopifnot(inherits(lu, "LandUseType"))

  name <- gsub("\"", "\\\"", lu$name, fixed = TRUE)
  c(
    glue::glue(">>------------------------------------"),
    glue::glue("LandUse          \"{name}\""),
    glue::glue("MapCode          {lu$mapCode}"),
    glue::glue("AllowHarvest?    {lu$allowHarvest}"),
    if (lu$preventEstablishment) glue::glue("PreventEstablishment"),
    unlist(lapply(lu$changes, insertLandCoverChange))
  )
}

#' Specify a single `LandCoverChange` block within a `LandUse`
#'
#' @param lcc `LandCoverChange` object.
#'
#' @template return_insert
#'
#' @family Land Use Plus helpers
#'
#' @keywords internal
insertLandCoverChange <- function(lcc) {
  stopifnot(inherits(lcc, "LandCoverChange"))

  if (lcc$type == "NoChange") {
    return(c(glue::glue("LandCoverChange  NoChange"), glue::glue("")))
  }

  c(
    glue::glue("LandCoverChange  {lcc$type}"),
    glue::glue("RepeatHarvest?   {lcc$repeatHarvest}"),
    unlist(lapply(lcc$cohorts, insertCohortSelector)),
    if (length(lcc$plant) > 0L) glue::glue("Plant            {paste(lcc$plant, collapse = ' ')}"),
    glue::glue("")
  )
}

#' Specify a single cohort-selector line within a `LandCoverChange`
#'
#' @param sel `CohortSelector` object.
#'
#' @template return_insert
#'
#' @family Land Use Plus helpers
#'
#' @keywords internal
insertCohortSelector <- function(sel) {
  stopifnot(inherits(sel, "CohortSelector"))

  rng_str <- paste(
    apply(sel$ranges, 1, function(r) {
      lo <- as.integer(r[["low"]])
      hi <- as.integer(r[["high"]])
      pc <- r[["percent"]]
      if (lo == hi) {
        sprintf("%d(%g%%)", lo, pc)
      } else {
        sprintf("%d-%d(%g%%)", lo, hi, pc)
      }
    }),
    collapse = " "
  )

  glue::glue("    {sel$species} {rng_str}")
}

## The species of a Land Use Plus `Plant` line, split on white space as Library-Site-Harvest 525e886
## src/BasicParameterParser.cs:377-415 reads them: at least one, each once. NULL passes. `at` starts
## a message.
.landUsePlant <- function(plant, at) {
  if (is.null(plant)) {
    return(NULL)
  }
  stopifnot(is.character(plant), !anyNA(plant))
  spp <- unlist(strsplit(trimws(plant), "[[:space:]]+"))
  spp <- spp[nzchar(spp)]
  if (length(spp) == 0L) {
    stop(at, "plant lists no species", call. = FALSE)
  }
  if (anyDuplicated(spp) > 0L) {
    stop(
      at,
      "plant lists a species more than once: ",
      toString(unique(spp[duplicated(spp)])),
      call. = FALSE
    )
  }
  spp
}

## The files present for a `{timestep}` file-name template, relative to `dir`: each name with a
## whole number in place of `{timestep}`. A template with `{timestep}` in its directory finds none.
.timestepFiles <- function(template, dir) {
  sub <- if (is.null(template)) "{timestep}" else dirname(template)
  if (grepl("{timestep}", sub, fixed = TRUE)) {
    return(character(0))
  }
  esc <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", basename(template))
  rx <- paste0("^", gsub("\\{timestep\\}", "[0-9]+", esc, fixed = TRUE), "$")
  found <- list.files(file.path(dir, sub), pattern = rx)
  if (sub == ".") found else file.path(sub, found)
}
