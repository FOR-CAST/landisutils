#' Original Fire Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Original Fire v5.0 Extension User Guide
#' <https://github.com/LANDIS-II-Foundation/Extension-Base-Fire/blob/master/docs/LANDIS-II%20Original%20Fire%20v5%20User%20Guide.pdf>
#'
#' @seealso
#' Helpers that prepare inputs for this extension:
#' [prepFireRegionParametersTable()],
#' [prepInitialFireRegionsMap()].
#'
#' @family Original Fire helpers
#'
#' @export
OriginalFire <- R6Class(
  "OriginalFire",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer.
    #' @param Species_CSV_File Character. Relative file path.
    #' @param FireRegionParametersTable `data.frame`.
    #' @param InitialFireRegionsMap `SpatRaster`.
    #' @param DynamicFireRegionTable `data.frame`.
    #' @param FuelCurveTable `data.frame`. Required before `write()`;
    #'   see [defaultFuelCurveTable()].
    #' @param WindCurveTable `data.frame`.
    #' @param FireDamageTable `data.frame`.
    #' @param MapNames Character. File pattern for writing outputs to disk.
    #' @param LogFile Character. Relative file path.
    #'   Defaults to `fire/log.csv` inside the scenario directory.
    #' @param SummaryLogFile Character. Relative file path.
    #'   Defaults to `fire/summary-log.csv` inside the scenario directory.
    initialize = function(
      path,
      Timestep = NULL,
      Species_CSV_File = NULL,
      FireRegionParametersTable = NULL,
      InitialFireRegionsMap = NULL,
      DynamicFireRegionTable = NULL,
      FuelCurveTable = NULL,
      WindCurveTable = NULL,
      FireDamageTable = NULL,
      MapNames = NULL,
      LogFile = NULL,
      SummaryLogFile = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      private$.LandisData <- "Original Fire"
      self$Timestep <- Timestep

      self$type <- "disturbance"
      self$path <- path
      self$files <- "original-fire.txt" ## file won't exist yet

      ## additional fields for this extension
      self$Species_CSV_File <- Species_CSV_File
      self$FireRegionParametersTable <- FireRegionParametersTable
      self$InitialFireRegionsMap <- InitialFireRegionsMap
      self$DynamicFireRegionTable <- DynamicFireRegionTable
      self$FuelCurveTable <- FuelCurveTable
      self$WindCurveTable <- WindCurveTable
      self$FireDamageTable <- FireDamageTable
      self$MapNames <- MapNames %||% MapNames("severity", "fire", self$path)
      ## Full paths, not bare relative ones: the active bindings below store
      ## `.relPath(value, self$path)`, so a bare "dir/file.csv" default would be made
      ## relative a SECOND time and land outside the scenario directory (mirrors
      ## `BiomassHarvest`). Passing the full path round-trips to "dir/file.csv".
      self$LogFile <- LogFile %||% file.path(self$path, "fire", "log.csv")
      self$SummaryLogFile <- SummaryLogFile %||% file.path(self$path, "fire", "summary-log.csv")
    },

    #' @description Write extension inputs to disk
    write = function() {
      stopifnot(
        !is.null(self$FireRegionParametersTable),
        !is.null(self$InitialFireRegionsMap),
        !is.null(self$LogFile),
        !is.null(self$Species_CSV_File),
        !is.null(self$SummaryLogFile)
      )

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertFile("Species_CSV_File", self$Species_CSV_File),
          insertFireRegionParametersTable(self$FireRegionParametersTable),
          insertFile("InitialFireRegionsMap", self$InitialFireRegionsMap),
          insertDynamicTable("DynamicFireRegionTable", self$DynamicFireRegionTable),
          insertFuelCurveTable(self$FuelCurveTable),
          insertWindCurveTable(self$WindCurveTable),
          insertFireDamageTable(self$FireDamageTable),
          insertFile("MapNames", self$MapNames),
          insertFile("LogFile", self$LogFile),
          insertFile("SummaryLogFile", self$SummaryLogFile)
        ),
        file.path(self$path, self$files[1])
      )

      self$add_file(self$InitialFireRegionsMap)
      self$add_file(self$Species_CSV_File)

      return(invisible(self))
    }
  ),

  private = list(
    .Species_CSV_File = NULL,
    .FireRegionParametersTable = NULL,
    .InitialFireRegionsMap = NULL,
    .DynamicFireRegionTable = NULL,
    .FuelCurveTable = NULL,
    .WindCurveTable = NULL,
    .FireDamageTable = NULL,
    .MapNames = NULL,
    .LogFile = NULL,
    .SummaryLogFile = NULL
  ),

  active = list(
    #' @field Species_CSV_File Character. Relative file path.
    Species_CSV_File = function(value) {
      if (missing(value)) {
        return(private$.Species_CSV_File)
      } else {
        private$.Species_CSV_File <- .relPath(value, self$path)
      }
    },

    #' @field FireRegionParametersTable `data.frame`.
    FireRegionParametersTable = function(value) {
      if (missing(value)) {
        return(private$.FireRegionParametersTable)
      } else {
        private$.FireRegionParametersTable <- value
      }
    },

    #' @field InitialFireRegionsMap Character. Relative file path.
    InitialFireRegionsMap = function(value) {
      if (missing(value)) {
        return(private$.InitialFireRegionsMap)
      } else {
        private$.InitialFireRegionsMap <- .relPath(value, self$path)
      }
    },

    #' @field DynamicFireRegionTable `data.frame`.
    DynamicFireRegionTable = function(value) {
      if (missing(value)) {
        return(private$.DynamicFireRegionTable)
      } else {
        private$.DynamicFireRegionTable <- value
      }
    },

    #' @field FuelCurveTable `data.frame`.
    FuelCurveTable = function(value) {
      if (missing(value)) {
        return(private$.FuelCurveTable)
      } else {
        private$.FuelCurveTable <- value
      }
    },

    #' @field WindCurveTable `data.frame`.
    WindCurveTable = function(value) {
      if (missing(value)) {
        return(private$.WindCurveTable)
      } else {
        private$.WindCurveTable <- value
      }
    },

    #' @field FireDamageTable `data.frame`.
    FireDamageTable = function(value) {
      if (missing(value)) {
        return(private$.FireDamageTable)
      } else {
        private$.FireDamageTable <- value
      }
    },

    #' @field MapNames Character. File pattern for writing outputs to disk.
    MapNames = function(value) {
      if (missing(value)) {
        return(private$.MapNames)
      } else {
        private$.MapNames <- value
      }
    },

    #' @field LogFile Character. Relative file path.
    LogFile = function(value) {
      if (missing(value)) {
        return(private$.LogFile)
      } else {
        private$.LogFile <- .relPath(value, self$path)
      }
    },

    #' @field SummaryLogFile Character. Relative file path.
    SummaryLogFile = function(value) {
      if (missing(value)) {
        return(private$.SummaryLogFile)
      } else {
        private$.SummaryLogFile <- .relPath(value, self$path)
      }
    },

    output_files = function(value) {
      if (!missing(value)) {
        stop("`output_files` is read-only", call. = FALSE)
      }
      c(self$LogFile, self$SummaryLogFile)
    }
  )
)

#' Prepare Original Fire Extension `FireRegionParameters` Table
#'
#' @param sf `sf` polygon object
#'
#' @returns data.frame
#'
#' @family Original Fire helpers
#'
#' @export
prepFireRegionParametersTable <- function(sf) {
  sf::st_drop_geometry(sf) |>
    dplyr::mutate(
      FireRegionName = glue::glue("FRT_{FRT}"), ## TODO: use 1st col, not hardcoded 'FRT'
      MapCode = PolyID,
      MeanSize = xBar * cellSize,
      MinSize = cellSize, ## always one pixel?
      MaxSize = emfs_ha,
      IgnitionProb = pIgnition,
      k = round(1.0 / (empiricalBurnRate))
    ) |>
    dplyr::select(FireRegionName, MapCode, MeanSize, MinSize, MaxSize, IgnitionProb, k) |>
    dplyr::bind_rows(
      ## must include values for mapcode 0 (i.e., the NAs)
      data.frame(
        FireRegionName = "FRT_0", ## TODO: use 1st col, not hardcoded 'FRT'
        MapCode = 0,
        MeanSize = 0,
        MinSize = 0, ## always one pixel?
        MaxSize = 0,
        IgnitionProb = 0,
        k = 0
      )
    )
}

#' Specify Fire Region Parameters Table
#'
#' @param df data.frame corresponding to Fire Region Parameters Table
#'
#' @template return_insert
#'
#' @family Original Fire helpers
#'
#' @export
insertFireRegionParametersTable <- function(df) {
  c(
    glue::glue(">> Fire Region Parameters"),
    glue::glue(">> "),
    glue::glue(">> Region  Map    Mean  Min   Max   Ignition  Fire"),
    glue::glue(">> Name    Code   Size  Size  Size  Prob      k"),
    glue::glue(">> -----------------------------------------------"),
    apply(df, 1, function(x) {
      glue::glue_collapse(x, sep = "    ")
    }),
    glue::glue("") ## add blank line after each item group
  )
}

#' Create Original Fire `InitialFireRegionsMap`
#'
#' @param r `SpatRaster` corresponding to initial fire regions map
#'
#' @template param_file
#'
#' @template return_file
#'
#' @family Original Fire helpers
#'
#' @export
prepInitialFireRegionsMap <- function(r, file = "fire-regions-map.tif") {
  terra::writeRaster(
    r,
    file,
    overwrite = TRUE,
    ## NOT INT2U: LANDIS-II's GDAL reader rejects the unsigned types (see landis_datatype()).
    datatype = landis_datatype(max(terra::minmax(r)[2], 0)),
    NAflag = 0L
  )

  return(file)
}

#' Create sample Fuel Curve Table
#'
#' @param frp `data.frame` corresponding to `FireRegionParametersTable`
#'   (see [prepFireRegionParametersTable()]).
#'
#' @returns `data.frame` with 5 columns:
#'   `FireRegimeName`, `S1`, `S2`, `S3`, `S4`, `S5`.
#'
#' @family Original Fire helpers
#'
#' @export
defaultFuelCurveTable <- function(frp) {
  n <- nrow(frp)
  data.frame(
    FireRegionName = frp$FireRegionName,
    S1 = rep(-1, n),
    S2 = rep(-1, n),
    S3 = rep(-1, n),
    S4 = rep(-1, n),
    S5 = rep(15, n)
  )
}

#' Specify Original Fire `FuelCurveTable`
#'
#' The table is required: Original Fire sets the severity of a fire from the
#' time since the last fire in each fire region. Unlike `WindCurveTable`, it
#' cannot be left empty.
#'
#' @param df data.frame, e.g. from [defaultFuelCurveTable()].
#'
#' @template return_insert
#'
#' @family Original Fire helpers
#'
#' @export
insertFuelCurveTable <- function(df) {
  if (is.null(df)) {
    stop(
      "`FuelCurveTable` is required: Original Fire sets fire severity from it ",
      "(see defaultFuelCurveTable()).",
      call. = FALSE
    )
  }
  c(
    glue::glue("FuelCurveTable"),
    glue::glue(">> Fireregion    S1  S2  S3  S4  S5"),
    glue::glue(">> --------------------------------"),
    apply(df, 1, function(x) {
      glue::glue_collapse(x, sep = "    ")
    }),
    glue::glue("") ## add blank line after each item group
  )
}

#' Specify Original Fire `WindCurveTable`
#'
#' @param df data.frame or NULL
#'
#' @template return_insert
#'
#' @family Original Fire helpers
#'
#' @export
insertWindCurveTable <- function(df) {
  c(
    glue::glue("WindCurveTable"),
    glue::glue(">> Ecoregion    S5  S4  S3  S2  S1"),
    glue::glue(">> -------------------------------"),
    if (!is.null(df)) {
      apply(df, 1, function(x) {
        glue::glue_collapse(x, sep = "  ")
      })
    },
    glue::glue("") ## add blank line after each item group
  )
}
