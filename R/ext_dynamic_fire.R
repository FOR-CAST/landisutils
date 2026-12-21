#' Dynamic Fire System Extension
#'
#' @include ext_utils.R
#'
#' @references LANDIS-II Dynamic Fire System Extension v4 User Guide
#'   <https://github.com/LANDIS-II-Foundation/Extension-Dynamic-Fire-System/blob/master/docs/LANDIS-II%20Dynamic%20Fire%20System%20v4%20User%20Guide.pdf>
#'
#' @seealso
#' Helpers that prepare inputs for this extension:
#' [prepFireSizesTable()],
#' [prepDynamicEcoregionTable()],
#' [prepTopographyFile()],
#' [prepGroundSlopeFile()],
#' [prepUphillAzimuthMap()],
#' [prepInitialWeatherDatabase()],
#' [prepDynamicWeatherTable()].
#'
#' @family Dynamic Fire helpers
#'
#' @export
#'
#' @examples
#' ## see vignette for usage examples
#'
DynamicFire <- R6Class(
  "DynamicFire",
  inherit = LandisExtension,
  public = list(
    #' @param path Character. Directory path.
    #' @param Timestep Integer.
    #' @param Species_CSV_File Character. Relative file path to the
    #'   per-species fire-coefficient CSV (must precede `EventSizeType` in
    #'   the emitted config).
    #' @param EventSizeType Character. One of "size_based" or "duration_based".
    #' @param BuildUpIndex Logical, or character indicating "yes" or "no".
    #' @param WeatherRandomizer Integer `[0, 4]`.
    #' @param FireSizesTable `data.frame`.
    #' @param InitialFireEcoregionsMap Character. Relative file path.
    #' @param DynamicEcoregionTable `data.frame` with columns `Year` and `FileName`
    #'   (see [prepDynamicEcoregionTable()]), or `NULL`. Each file must be under `path`.
    #' @param GroundSlopeFile Character. Relative file path.
    #' @param UphillSlopeAzimuthMap Character. Relative file path.
    #' @param SeasonTable `data.frame`.
    #' @param InitialWeatherDatabase Character. Relative file path.
    #' @param DynamicWeatherTable `data.frame` with columns `Year` and `FileName`
    #'   (see [prepDynamicWeatherTable()]), or `NULL`. Each file must be under `path`.
    #' @param FuelTypeTable `data.frame`.
    #' @param SeverityCalibrationFactor `data.frame`.
    #' @param FireDamageTable `data.frame`.
    #' @param MapNames Character. File pattern for writing outputs to disk.
    #' @param LogFile Character. Relative file path.
    #'   Defaults to `fire/log.csv` inside the scenario directory.
    #' @param SummaryLogFile Character. Relative file path.
    #'   Defaults to `fire/summary-log.csv` inside the scenario directory.
    initialize = function(
      path,
      Timestep = 10,
      Species_CSV_File = NULL,
      EventSizeType = NULL,
      BuildUpIndex = NULL,
      WeatherRandomizer = NULL,
      FireSizesTable = NULL,
      InitialFireEcoregionsMap = NULL,
      DynamicEcoregionTable = NULL,
      GroundSlopeFile = NULL,
      UphillSlopeAzimuthMap = NULL,
      SeasonTable = NULL,
      InitialWeatherDatabase = NULL,
      DynamicWeatherTable = NULL,
      FuelTypeTable = NULL,
      SeverityCalibrationFactor = NULL,
      FireDamageTable = NULL,
      MapNames = NULL,
      LogFile = NULL,
      SummaryLogFile = NULL
    ) {
      stopifnot(!is.null(path))

      ## LandisExtension fields
      private$.LandisData <- "Dynamic Fire System"
      self$Timestep <- Timestep

      self$type <- "disturbance"
      self$path <- path
      self$files <- "dynamic-fire.txt" ## file won't exist yet

      ## additional fields for this extension
      self$Species_CSV_File <- Species_CSV_File
      self$EventSizeType <- EventSizeType
      self$BuildUpIndex <- BuildUpIndex
      self$WeatherRandomizer <- WeatherRandomizer
      self$FireSizesTable <- FireSizesTable
      self$InitialFireEcoregionsMap <- InitialFireEcoregionsMap
      self$DynamicEcoregionTable <- DynamicEcoregionTable
      self$GroundSlopeFile <- GroundSlopeFile
      self$UphillSlopeAzimuthMap <- UphillSlopeAzimuthMap
      self$SeasonTable <- SeasonTable
      self$InitialWeatherDatabase <- InitialWeatherDatabase
      self$DynamicWeatherTable <- DynamicWeatherTable
      self$FuelTypeTable <- FuelTypeTable
      self$SeverityCalibrationFactor <- SeverityCalibrationFactor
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
        !is.null(self$BuildUpIndex),
        !is.null(self$FireDamageTable),
        !is.null(self$FireSizesTable),
        !is.null(self$FuelTypeTable),
        !is.null(self$InitialFireEcoregionsMap),
        !is.null(self$InitialWeatherDatabase),
        !is.null(self$LogFile),
        !is.null(self$SeasonTable),
        !is.null(self$SeverityCalibrationFactor),
        !is.null(self$Species_CSV_File), ## required (InputParameterParser.cs:57-58)
        !is.null(self$SummaryLogFile)
      )

      ## the azimuth map is read only after a slope file, and must follow it
      ## (InputParameterParser.cs:249-264)
      if (is.null(self$GroundSlopeFile) != is.null(self$UphillSlopeAzimuthMap)) {
        stop(
          "GroundSlopeFile and UphillSlopeAzimuthMap go together: Dynamic Fire reads the azimuth ",
          "map only after a slope file, and requires it there",
          call. = FALSE
        )
      }

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertFile("Species_CSV_File", self$Species_CSV_File),
          insertValue("EventSizeType", self$EventSizeType),
          insertBuildUpIndex(self$BuildUpIndex),
          if (!is.null(self$WeatherRandomizer)) {
            insertValue("WeatherRandomizer", self$WeatherRandomizer)
          },
          insertFireSizesTable(self$FireSizesTable),
          insertFile("InitialFireEcoregionsMap", self$InitialFireEcoregionsMap),
          insertDynamicTable("DynamicEcoregionTable", self$DynamicEcoregionTable),
          insertFile("GroundSlopeFile", self$GroundSlopeFile),
          insertFile("UphillSlopeAzimuthMap", self$UphillSlopeAzimuthMap),
          insertSeasonTable(self$SeasonTable),
          insertFile("InitialWeatherDatabase", self$InitialWeatherDatabase),
          insertDynamicTable("DynamicWeatherTable", self$DynamicWeatherTable),
          insertFuelTypeTable(self$FuelTypeTable),
          insertValue("SeverityCalibrationFactor", self$SeverityCalibrationFactor),
          insertFireDamageTable(self$FireDamageTable),
          insertFile("MapNames", self$MapNames),
          insertFile("LogFile", self$LogFile),
          insertFile("SummaryLogFile", self$SummaryLogFile)
        ),
        file.path(self$path, self$files[1])
      )

      self$add_file(self$InitialFireEcoregionsMap)
      if (!is.null(self$GroundSlopeFile)) {
        self$add_file(self$GroundSlopeFile)
        self$add_file(self$UphillSlopeAzimuthMap)
      }
      self$add_file(self$InitialWeatherDatabase)
      self$add_file(self$Species_CSV_File)
      ## the extension reads each map and database in the year its table gives, so they are staged
      if (NROW(self$DynamicEcoregionTable) > 0L) {
        self$add_file(self$DynamicEcoregionTable$FileName)
      }
      if (NROW(self$DynamicWeatherTable) > 0L) {
        self$add_file(self$DynamicWeatherTable$FileName)
      }

      return(invisible(self))
    }
  ),

  private = list(
    .Species_CSV_File = NULL,
    .EventSizeType = NULL,
    .BuildUpIndex = NULL,
    .WeatherRandomizer = NULL,
    .FireSizesTable = NULL,
    .InitialFireEcoregionsMap = NULL,
    .DynamicEcoregionTable = NULL,
    .GroundSlopeFile = NULL,
    .UphillSlopeAzimuthMap = NULL,
    .SeasonTable = NULL,
    .InitialWeatherDatabase = NULL,
    .DynamicWeatherTable = NULL,
    .FuelTypeTable = NULL,
    .SeverityCalibrationFactor = NULL,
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
        if (is.null(value)) {
          private$.Species_CSV_File <- NULL
        } else {
          private$.Species_CSV_File <- .relPath(value, self$path)
        }
      }
    },

    #' @field EventSizeType Character. One of "size_based" or "duration_based".
    EventSizeType = function(value) {
      if (missing(value)) {
        return(private$.EventSizeType)
      } else {
        ## required (InputParameterParser.cs:69-71), so NULL takes the first type
        allowed <- c("size_based", "duration_based")
        value <- tolower(value %||% allowed[1])
        if (length(value) != 1L || !value %in% allowed) {
          stop(
            "EventSizeType must be size_based or duration_based; got ",
            paste0("'", value, "'", collapse = ", "),
            call. = FALSE
          )
        }

        private$.EventSizeType <- value
      }
    },

    #' @field BuildUpIndex Logical, or character indicating "yes" or "no".
    BuildUpIndex = function(value) {
      if (missing(value)) {
        return(private$.BuildUpIndex)
      } else {
        private$.BuildUpIndex <- yesno(value)
      }
    },

    #' @field WeatherRandomizer  (Optional) Integer `[0,4]` controlling the strength of the
    #' linkage between fire size/duration distribution and weather distribution.
    WeatherRandomizer = function(value) {
      if (missing(value)) {
        return(private$.WeatherRandomizer)
      } else {
        ## optional (ReadOptionalVar, InputParameterParser.cs:77-87): NULL leaves the line out
        .checkValue(value, "WeatherRandomizer", 0, 4, whole = TRUE)
        private$.WeatherRandomizer <- if (is.null(value)) NULL else as.integer(value)
      }
    },

    #' @field FireSizesTable `data.frame`.
    FireSizesTable = function(value) {
      if (missing(value)) {
        return(private$.FireSizesTable)
      } else {
        if (!is.null(value)) {
          value <- prepFireSizesTable(value)
          .checkFireSizes(value)
        }
        private$.FireSizesTable <- value
      }
    },

    #' @field InitialFireEcoregionsMap Character. Relative file path.
    InitialFireEcoregionsMap = function(value) {
      if (missing(value)) {
        return(private$.InitialFireEcoregionsMap)
      } else {
        private$.InitialFireEcoregionsMap <- .relPath(value, self$path)
      }
    },

    #' @field DynamicEcoregionTable `data.frame` with columns `Year` and `FileName`, or `NULL`.
    #'   `FileName` is stored relative to `path` and must be under it; `write()` adds each file
    #'   to `files`.
    DynamicEcoregionTable = function(value) {
      if (missing(value)) {
        return(private$.DynamicEcoregionTable)
      } else {
        private$.DynamicEcoregionTable <- .dynamicFileTable(
          value,
          self$path,
          "DynamicEcoregionTable"
        )
      }
    },

    #' @field GroundSlopeFile Character. Relative file path.
    GroundSlopeFile = function(value) {
      if (missing(value)) {
        return(private$.GroundSlopeFile)
      } else {
        private$.GroundSlopeFile <- .relPath(value, self$path)
      }
    },

    #' @field UphillSlopeAzimuthMap Character. Relative file path.
    UphillSlopeAzimuthMap = function(value) {
      if (missing(value)) {
        return(private$.UphillSlopeAzimuthMap)
      } else {
        private$.UphillSlopeAzimuthMap <- .relPath(value, self$path)
      }
    },

    #' @field SeasonTable `data.frame`.
    SeasonTable = function(value) {
      if (missing(value)) {
        return(private$.SeasonTable)
      } else {
        private$.SeasonTable <- value
      }
    },

    #' @field InitialWeatherDatabase Character. Relative file path.
    InitialWeatherDatabase = function(value) {
      if (missing(value)) {
        return(private$.InitialWeatherDatabase)
      } else {
        private$.InitialWeatherDatabase <- .relPath(value, self$path)
      }
    },

    #' @field DynamicWeatherTable `data.frame` with columns `Year` and `FileName`, or `NULL`.
    #'   `FileName` is stored relative to `path` and must be under it; `write()` adds each file
    #'   to `files`.
    DynamicWeatherTable = function(value) {
      if (missing(value)) {
        return(private$.DynamicWeatherTable)
      } else {
        private$.DynamicWeatherTable <- .dynamicFileTable(value, self$path, "DynamicWeatherTable")
      }
    },

    #' @field FuelTypeTable `data.frame`.
    FuelTypeTable = function(value) {
      if (missing(value)) {
        return(private$.FuelTypeTable)
      } else {
        if (!is.null(value)) {
          .checkFuelTypeTable(value)
        }
        private$.FuelTypeTable <- value
      }
    },

    #' @field SeverityCalibrationFactor Numeric.
    SeverityCalibrationFactor = function(value) {
      if (missing(value)) {
        return(private$.SeverityCalibrationFactor)
      } else {
        .checkValue(value, "SeverityCalibrationFactor", 0) ## the parser sets no range
        private$.SeverityCalibrationFactor <- value
      }
    },

    #' @field FireDamageTable `data.frame`.
    FireDamageTable = function(value) {
      if (missing(value)) {
        return(private$.FireDamageTable)
      } else {
        ## the parser starts from -5, so -4 is the lowest class (InputParameterParser.cs:446)
        if (!is.null(value)) {
          value <- .checkFireDamageTable(value, lowest = -4)
        }
        private$.FireDamageTable <- value
      }
    },

    #' @field MapNames Character. File pattern for writing outputs to disk; must
    #'   contain the literal `{timestep}` placeholder, which the upstream parser
    #'   requires (`MapNames.cs`).
    MapNames = function(value) {
      if (missing(value)) {
        return(private$.MapNames)
      } else {
        stopifnot(
          "MapNames must contain the literal `{timestep}` placeholder." = is.character(value) &&
            length(value) == 1L &&
            grepl("{timestep}", value, fixed = TRUE)
        )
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

#' Specify Dynamic Fire Extension `BuildUpIndex`
#'
#' @param bui  Logical, indicating whether to turn on Build Up Index.
#'
#' @template return_insert
#'
#' @family Dynamic Fire helpers
#'
#' @export
insertBuildUpIndex <- function(bui = FALSE) {
  c(
    glue::glue("BuildUpIndex    {yesno(bui)}"),
    glue::glue("") ## add blank line after each item group
  )
}

#' Prepare Dynamic Fire Extension `FireSizes` Table
#'
#' @param df data.frame corresponding to `FireSizes` table. Omit it to get the empty table.
#'
#' @returns data.frame with the `FireSizes` columns in the order the extension reads them;
#'   other columns of `df` are dropped. Errors if `df` lacks any of them.
#'
#' @family Dynamic Fire helpers
#'
#' @export
prepFireSizesTable <- function(df) {
  tmpl <- data.frame(
    EcoCode = integer(0), ## 0 <= EcoCode < 65535;
    EcoName = character(0),
    Mu = numeric(0), ## Mu != 0: negative is valid, but the extension divides by Mu
    Sigma = numeric(0), ## Sigma >= 0
    Max = numeric(0), ## Max >= 0
    SpFMCLo = integer(0), ## percent
    SpFMCHi = integer(0), ## percent
    SpHiProp = numeric(0), ## proportion
    SumFMCLo = integer(0), ## percent
    SumFMCHi = integer(0), ## percent
    SumHiProp = numeric(0), ## proportion
    FallFMCLo = integer(0), ## percent
    FallFMCHi = integer(0), ## percent
    FallHiProp = numeric(0), ## proportion
    OpenFuelIndex = integer(0), ## 1 <= OpenFuelIndex <= N_fuel_types
    NumFires = numeric(0) ## NumFires >= 0
  )
  if (missing(df)) {
    return(tmpl)
  }

  missing_cols <- setdiff(names(tmpl), names(df))
  if (length(missing_cols) > 0L) {
    stop(
      "FireSizes table is missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  dplyr::select(df, dplyr::all_of(names(tmpl)))
}

#' Specify Fire Size Table
#'
#' @param df data.frame corresponding to Fire Sizes Table
#'
#' @template return_insert
#'
#' @family Dynamic Fire helpers
#'
#' @export
insertFireSizesTable <- function(df = NULL) {
  c(
    glue::glue(">> Fire Sizes (parameters applied for both size and duration based)"),
    glue::glue(">> "),
    glue::glue(">> {glue::glue_collapse(colnames(df), sep = '    ')}"),
    glue::glue(">> ----------------------------------------------------------------"),
    .landisTableLines(
      df,
      ints = c(
        "EcoCode",
        "Max",
        "SpFMCLo",
        "SpFMCHi",
        "SumFMCLo",
        "SumFMCHi",
        "FallFMCLo",
        "FallFMCHi",
        "OpenFuelIndex"
      ),
      subject = "FireSizesTable"
    ),
    glue::glue("") ## add blank line after each item group
  )
}

## A Dynamic Fire, Original Fire or Social Climate Fire `Year`/`FileName` table with its file names
## relative to `path`, as every other file field stores them. `write()` stages each file, so one
## outside `path` is refused here.
.dynamicFileTable <- function(value, path, field) {
  if (is.null(value)) {
    return(NULL)
  }
  if (!is.data.frame(value) || !all(c("Year", "FileName") %in% names(value))) {
    stop(sprintf("`%s` must be a data.frame with columns Year and FileName", field), call. = FALSE)
  }
  ## each Year above the one before it, from previousYear = 0; a blank FileName is refused
  ## (InputParameterParser.cs:215-235,331-350; DynamicFireRegion.cs:44-46; DynamicWeather.cs:30-47)
  year <- suppressWarnings(as.numeric(value$Year))
  ok <- !is.na(year) & year >= 1 & year == round(year)
  fn <- as.character(value$FileName)
  probs <- .landisProblems()
  probs$add(!ok, "Year must be a whole number of 1 or more", as.character(value$Year))
  probs$add(
    ok & c(FALSE, diff(year) <= 0),
    "Year must be greater than the Year before it",
    year,
    paste("after", c(NA, utils::head(year, -1L)))
  )
  probs$add(is.na(fn) | !nzchar(trimws(fn)), "FileName must name a file", paste("Year", value$Year))
  probs$stop_if_any(sprintf("`%s`", field))
  value$FileName <- .relPath(as.character(value$FileName), path)
  outside <- value$FileName[which(startsWith(value$FileName, ".."))]
  if (length(outside) > 0L) {
    stop(
      sprintf(
        "`%s`: every FileName must be under `path`; these are not: %s",
        field,
        paste(outside, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  value
}

#' Prepare Dynamic Fire Extension `DynamicEcoregionTable`
#'
#' @param year Integer vector of simulation years
#'
#' @param filename Character vector of file paths, one for each of `year`: absolute, or relative
#'   to the working directory, and under the scenario directory. `DynamicFire` stores them
#'   relative to its `path` and stages each one.
#'
#' @returns data.frame
#'
#' @family Dynamic Fire helpers
#'
#' @export
prepDynamicEcoregionTable <- function(year = NULL, filename = NULL) {
  if (is.null(year) && is.null(filename)) {
    df <- data.frame(Year = integer(0), FileName = character(0))
  } else {
    stopifnot(length(year) == length(filename))

    df <- data.frame(Year = year, FileName = filename)
  }

  return(df)
}

#' Prepare topographical raster files
#'
#' - `prepGroundSlopeFile` produces a raster of slope (degrees);
#' - `prepUphillAzimuthMap` produces a raster of slope direction (degrees);
#'
#' @param aoi `sf` polygon, `SpatVector` or `SpatRaster` object defining the area of interest.
#'
#' @param type Character. One of the allowed types for `v` in [terra::terrain],
#'             e.g., "slope" or "aspect".
#'
#' @template param_path
#'
#' @param filename Character specifying the output filename.
#'
#' @returns Character file path.
#'
#' @seealso Used by [DynamicFire] and [SocialClimateFire].
#'
#' @family Dynamic Fire helpers
#' @family Social Climate Fire helpers
#'
#' @export
#' @rdname prepTopographyFile
prepTopographyFile <- function(aoi, type, path = ".", filename = NULL) {
  ## allowed_types from `terra::terrain`
  allowed_types <- c("slope", "aspect", "TPI", "TRI", "TRIriley", "TRIrmsd", "roughness", "flowdir")

  stopifnot(
    requireNamespace("elevatr", quietly = TRUE),
    !is.null(aoi),
    isTRUE(type %in% allowed_types),
    dir.exists(path)
  )

  ## elevatr::get_elev_raster breaks with SpatVector, use sf
  if (inherits(aoi, "SpatVector")) {
    aoi <- sf::st_as_sf(aoi)
  }

  file <- file.path(path, filename)

  ## invoked for side-effect of writing raster to disk
  elev <- elevatr::get_elev_raster(aoi, z = 10) |> terra::rast() |> terra::project(aoi)

  if (inherits(aoi, "SpatRaster")) {
    elev <- terra::resample(elev, aoi)
  }

  terr <- terra::terrain(elev, v = type, unit = "degrees")

  if (type == "aspect") {
    ## reverse direction, because LANDIS-II wants uphill azimuth
    terr <- (terr + 180) %% 360
  }

  ## terra::terrain() leaves edge cells as NaN (no full 3x3 neighbourhood is
  ## available). When written as INT2S, NaN encodes as the -32768 sentinel,
  ## which LANDIS-II's Dynamic Fire reader rejects with
  ##   "Ground Slope invalid map code: -32768"
  ## for any active cell that lands on an edge. Replace NaN with 0 (flat /
  ## neutral) so LANDIS-II sees a valid value everywhere. This is a safe
  ## default: slope and azimuth on a 1-cell-wide edge contribute almost
  ## nothing to fire spread, and a flat default never breaks Dynamic Fire's
  ## rate-of-spread computation.
  terr <- terra::subst(terr, NA, 0)

  ## Write as Int16 (signed 16-bit integer): accepted by LANDIS-II Dynamic Fire as "short".
  ## Slope (0-90 deg) and azimuth (0-360 deg) fit safely within Int16 range (-32768..32767).
  terra::writeRaster(terra::as.int(terr), file, datatype = "INT2S", overwrite = TRUE)

  return(file)
}

#' @export
#' @rdname prepTopographyFile
prepGroundSlopeFile <- function(aoi = NULL, path = ".", filename = "ground_slope.tif") {
  prepTopographyFile(type = "slope", aoi = aoi, path = path, filename = filename)
}

#' @export
#' @rdname prepTopographyFile
prepUphillAzimuthMap <- function(aoi = NULL, path = ".", filename = "uphill_slope_azimuth.tif") {
  prepTopographyFile(type = "aspect", aoi = aoi, path = path, filename = filename)
}

#' Specify Dynamic Fire Extension `GroundSlopeFile`
#'
#' @template param_file
#'
#' @template return_insert
#'
#' @family Dynamic Fire helpers
#'
#' @export
insertGroundSlopeFile <- function(file) {
  insertFile("GroundSlopeFile", file)
}

#' Specify Dynamic Fire Extension `UphillSlopeAzimuthMap`
#'
#' @template param_file
#'
#' @template return_insert
#'
#' @family Dynamic Fire helpers
#'
#' @export
insertUphillSlopeAzimuthMap <- function(file) {
  insertFile("UphillSlopeAzimuthMap", file)
}

#' Specify Dynamic Fire Extension's Season Table
#'
#' @param df data.frame corresponding to `SeasonTable`.
#'
#' @template return_insert
#'
#' @family Dynamic Fire helpers
#'
#' @export
insertSeasonTable <- function(df) {
  season_table_cols <- c("Name", "LeafStatus", "PropFire", "PercentCuring", "DayLengthProp")
  stopifnot(
    identical(colnames(df), season_table_cols),
    nrow(df) == 3,
    identical(df[["Name"]], c("Spring", "Summer", "Fall")),
    identical(df[["LeafStatus"]], c("LeafOff", "LeafOn", "LeafOff")),
    all(dplyr::between(df[["PropFire"]], 0.0, 1.0)),
    all(dplyr::between(df[["PercentCuring"]], 0, 100)),
    all(dplyr::between(df[["DayLengthProp"]], 0.0, 1.0))
  )

  ## The Dynamic Fire System reads the season ProportionFire values as single-precision floats and
  ## rejects the table ("Season Probabilities don't add to 1.0") unless they sum to 1.0 with essentially
  ## zero tolerance. Arbitrary decimal proportions (e.g. NFDB counts / total) only sum to 1.0 in exact or
  ## double arithmetic, so they fail the float check unpredictably. Quantise to DYADIC 1/128 fractions:
  ## these are exactly representable in float (and double), sum to exactly 1.0 regardless of summation
  ## order, and have <= 7 significant figures so they survive the formatting below. The largest season
  ## absorbs the rounding so the three integer counts sum to 128. (1/128 ~= 0.8% granularity.)
  if (!(sum(df[["PropFire"]]) > 0)) {
    stop("SeasonTable PropFire must sum to more than 0", call. = FALSE)
  }
  pf <- df[["PropFire"]] / sum(df[["PropFire"]])
  denom <- 128L
  counts <- round(pf * denom)
  counts[which.max(counts)] <- counts[which.max(counts)] + (denom - sum(counts))
  df[["PropFire"]] <- counts / denom

  c(
    glue::glue("SeasonTable"),
    glue::glue(">>           Leaf      Proportion    Percent    DayLength"),
    glue::glue(">> Name      Status    Fire          Curing     Proportion"),
    glue::glue(">> -----------------------------------------------"),
    .landisTableLines(df, ints = "PercentCuring", subject = "SeasonTable"),
    glue::glue("") ## add blank line after each item group
  )
}

#' Create Dynamic Fire Extension's Initial Weather Database
#'
#' @param df data.frame with columns `Ecoregion` (a fire region name, or `All`),
#'   `Season`, `WSV`, `FFMC`, `BUI`, `WindDir` and `FWIBin`, matched ignoring
#'   case. Other columns are written as they are. `WSV`, `FFMC` and `BUI` must
#'   be numeric, `WindDir` and `FWIBin` whole numbers, and no cell may be `NA`.
#'   The ranges Dynamic Fire accepts depend on which rows each fire region reads,
#'   so [validate_landis_scenario()] checks them.
#'
#' @template param_path
#'
#' @param filename Character specifying the output filename.
#'
#' @template return_file
#'
#' @family Dynamic Fire helpers
#'
#' @export
prepInitialWeatherDatabase <- function(df, path, filename = "initial-weather-database.csv") {
  df <- .formatWeatherDatabase(df)
  quote <- which(vapply(df, function(x) is.character(x) || is.factor(x), logical(1)))
  quote <- setdiff(quote, attr(df, "numbers"))
  file <- file.path(path, filename)
  utils::write.csv(df, file, row.names = FALSE, quote = quote)

  return(file)
}

#' Prepare Dynamic Fire Extension `DynamicWeatherTable`
#'
#' @param year Integer vector of simulation years.
#'
#' @param filename Character vector of file paths, one for each of `year`: absolute, or relative
#'   to the working directory, and under the scenario directory. `DynamicFire` stores them
#'   relative to its `path` and stages each one.
#'
#' @returns data.frame
#'
#' @family Dynamic Fire helpers
#'
#' @export
prepDynamicWeatherTable <- function(year, filename) {
  stopifnot(length(year) == length(filename))

  data.frame(Year = year, FileName = filename)
}

#' Create default Fuel Type Table
#'
#' The Fuel Type Table specifies the rate of spread parameters for each base surface type,
#' following the Canadian Forest Fire Behavior Prediction System (Forestry Canada, 1992).
#' Default values from Tables 6, 7, 8 and Appendix 1.
#'
#' @returns `data.frame` with columns:
#' `r glue::glue_collapse(glue::glue("\\code{<colnames(defaultFuelTypeTable())>}", .open = "<", .close = ">"), sep = ", ", last = " and ")`.
#'
#' @references
#' Forestry Canada. 1992. Development and structure of the Canadian Forest Fire Behavior Prediction System.
#'   Forestry Canada, Headquarters, Fire Danger Group and Science and Sustainable Development Directorate, Ottawa.
#'   Information Report ST-X-3. 64 p. <https://ostrnrcan-dostrncan.canada.ca/handle/1845/235421>
#'
#' Natural Resources Canada. 2019. Fire Behavior Prediction System Fuel Type Descriptions.
#'   <https://cwfis.cfs.nrcan.gc.ca/background/fueltypes/c1>
#'
#' Wotton, B.M.; Alexander, M.E.; Taylor, S.W. 2009. Updates and revisions to the 1992 Canadian Forest
#'   Fire Behavior Prediction System. Natural Resources Canada, Canadian Forest Service,
#'   Great Lakes Forestry Centre, Sault Ste. Marie, Ontario. Information Report GLC-X-10. 45 p.
#'   <https://ostrnrcan-dostrncan.canada.ca/handle/1845/247839>
#'
#' @family Dynamic Fire helpers
#'
#' @export
defaultFuelTypeTable <- function() {
  ## NOTE: default table derived from Canadian Forest Fire Behavior Prediction System (1992):
  ## - Table 6 (p26): rate of spread parameters (a, b, c) except for mixedwood (M classes);
  ## - Table 7 (p34): additional rate of spread parameters (BUI, q, maxBE);
  ## - Table 8 (p35): crown base height (CBH) for fuel types subject to crowning;
  ## - Appendix 1 (p60): rate of spread parameters (a, b, c, q, BUI, CBH);
  ##
  ## NOTE: likely typo in LANDIS-II sample table for M1 CBH (used 0, but CFFBPS report uses 6);

  df <- tibble::tribble(
    ~Index , ~Base               , ~Surface , ~IgnProb , ~a  , ~b     , ~c  , ~q   , ~BUI , ~maxBE , ~CBH ,
         1 , "Conifer"           , "C1"     , 1.0      ,  90 , 0.0649 , 4.5 , 0.90 ,   72 , 1.076  ,    2 ,
         2 , "Conifer"           , "C2"     , 1.0      , 110 , 0.0282 , 1.5 , 0.70 ,   64 , 1.321  ,    3 ,
         3 , "Conifer"           , "C3"     , 1.0      , 110 , 0.0444 , 3.0 , 0.75 ,   62 , 1.261  ,    8 ,
         4 , "Conifer"           , "C4"     , 1.0      , 110 , 0.0293 , 1.5 , 0.80 ,   66 , 1.184  ,    4 ,
         5 , "Conifer"           , "C5"     , 1.0      ,  30 , 0.0697 , 4.0 , 0.80 ,   56 , 1.220  ,   18 ,
         6 , "ConiferPlantation" , "C6"     , 1.0      ,  30 , 0.0800 , 3.0 , 0.80 ,   62 , 1.197  ,    7 ,
         7 , "Conifer"           , "C7"     , 1.0      ,  45 , 0.0305 , 2.0 , 0.85 ,  106 , 1.134  ,   10 ,
         8 , "Deciduous"         , "D1"     , 0.5      ,  30 , 0.0232 , 1.6 , 0.90 ,   32 , 1.179  ,    0 ,
         9 , "Conifer"           , "M1"     , 1.0      ,   0 , 0.0000 , 0.0 , 0.80 ,   50 , 1.250  ,    6 ,
        10 , "Conifer"           , "M2"     , 1.0      ,   0 , 0.0000 , 0.0 , 0.80 ,   50 , 1.250  ,    6 ,
        11 , "Conifer"           , "M3"     , 1.0      ,   0 , 0.0000 , 0.0 , 0.80 ,   50 , 1.250  ,    6 ,
        12 , "Conifer"           , "M4"     , 1.0      ,   0 , 0.0000 , 0.0 , 0.80 ,   50 , 1.250  ,    6 ,
        13 , "Slash"             , "S1"     , 1.0      ,  75 , 0.0297 , 1.3 , 0.75 ,   38 , 1.460  ,    0 ,
        14 , "Slash"             , "S2"     , 1.0      ,  40 , 0.0438 , 1.7 , 0.75 ,   63 , 1.256  ,    0 ,
        15 , "Slash"             , "S3"     , 1.0      ,  55 , 0.0829 , 3.2 , 0.75 ,   31 , 1.590  ,    0 ,
        16 , "Open"              , "O1a"    , 1.0      , 190 , 0.0310 , 1.4 , 1.00 ,    1 , 1.000  ,    0 ,
        17 , "Open"              , "O1b"    , 1.0      , 250 , 0.0350 , 1.7 , 1.00 ,    1 , 1.000  ,    0
  ) |>
    as.data.frame()

  return(df)
}

#' Specify Dynamic Fire Extension `FuelTypeTable`
#'
#' @param df `data.frame` specifying the rate of spread parameters for each base surface type,
#'           following the Canadian Forest Fire Behavior Prediction System (Forestry Canada, 1992).
#'           See [defaultFuelTypeTable()].
#'
#' @template return_insert
#'
#' @family Dynamic Fire helpers
#'
#' @export
insertFuelTypeTable <- function(df = NULL) {
  if (is.null(df)) {
    df <- defaultFuelTypeTable()
  }
  df <- .checkFuelTypeTable(df)

  c(
    glue::glue("FuelTypeTable"),
    glue::glue(">> Allowed base types:     Conifer, ConiferPlantation, Deciduous, Slash, Open."),
    glue::glue(">> Allowed surface types:  See Canadian Fire Behavior System (CFBS)."),
    glue::glue(">> {glue::glue_collapse(colnames(df), sep = '    ')}"),
    glue::glue(">>          Type        Type   "),
    glue::glue(">> ----------------------------------------------------------------"),
    .landisTableLines(df, ints = c("Index", "a", "BUI", "CBH"), subject = "FuelTypeTable"),
    glue::glue("") ## add blank line after each item group
  )
}

## The FireSizes table as Dynamic Fire reads it (InputParameterParser.cs:96-199, FireRegion.cs:
## 88-291): EcoCode a ushort used once, EcoName one word used once (R writes cells unquoted, so a
## space splits a name in two), Max, the FMC columns and OpenFuelIndex ints, the proportions from 0
## to 1, and Sigma, Max, FMC and NumFires 0 or more. Mu may be negative, but not 0: the rate of spread
## is divided by it (EventRegion.cs:252-255).
.checkFireSizes <- function(df) {
  nm <- as.character(df$EcoName)
  id <- ifelse(is.na(nm) | !nzchar(nm), paste("row", seq_len(nrow(df))), nm)
  probs <- .landisProblems()
  range <- function(col, lo = -Inf, hi = Inf, whole = FALSE) {
    v <- suppressWarnings(as.numeric(df[[col]]))
    ok <- !is.na(v) & v >= lo & v <= hi & (!whole | v == round(v))
    what <- paste0(" must be ", if (whole) "a whole number" else "a number", .rangeText(lo, hi))
    probs$add(!ok, paste0(col, what), id, as.character(df[[col]]))
    ifelse(ok, v, NA)
  }
  code <- range("EcoCode", 0, 65535, whole = TRUE)
  probs$add(!is.na(code) & duplicated(code), "EcoCode listed twice", code)
  probs$add(
    is.na(nm) | !grepl("^[^[:space:]]+$", nm),
    "EcoName must be one word",
    paste0("'", nm, "'")
  )
  probs$add(!is.na(nm) & duplicated(nm), "EcoName listed twice", nm)
  mu <- suppressWarnings(as.numeric(df$Mu))
  probs$add(
    is.na(mu) | mu == 0,
    "Mu must be a number other than 0 (the extension divides by it)",
    id,
    as.character(df$Mu)
  )
  range("Sigma", 0)
  for (col in c("Max", "SpFMCLo", "SpFMCHi", "SumFMCLo", "SumFMCHi", "FallFMCLo", "FallFMCHi")) {
    range(col, 0, whole = TRUE)
  }
  for (col in c("SpHiProp", "SumHiProp", "FallHiProp")) {
    range(col, 0, 1)
  }
  range("OpenFuelIndex", whole = TRUE)
  range("NumFires", 0)
  probs$stop_if_any("FireSizesTable")
}

## The FuelTypeTable as Dynamic Fire reads it, column by column in this order (InputParameterParser.cs:
## 368-421; FuelType.cs:53-187). The fuel types are stored in `new FuelType[100]` (InputParameters.cs:
## 141), so Index 100, which the setter allows, overruns it; a repeated Index replaces the earlier
## row. The base and surface types are matched case-sensitively (InputParameterParser.cs:567-623).
## Returns `df` with the default column names, which the writer formats by.
.checkFuelTypeTable <- function(df) {
  cols <- names(defaultFuelTypeTable())
  if (!is.data.frame(df) || ncol(df) != length(cols)) {
    stop(
      "FuelTypeTable must have the 11 columns of defaultFuelTypeTable(): ",
      paste(cols, collapse = ", "),
      call. = FALSE
    )
  }
  names(df) <- cols
  idx <- suppressWarnings(as.numeric(df$Index))
  id <- paste("Index", df$Index)
  probs <- .landisProblems()
  range <- function(col, lo, hi, whole = FALSE) {
    v <- suppressWarnings(as.numeric(df[[col]]))
    ok <- !is.na(v) & v >= lo & v <= hi & (!whole | v == round(v))
    what <- paste0(" must be ", if (whole) "a whole number" else "a number", .rangeText(lo, hi))
    probs$add(!ok, paste0(col, what), id, as.character(df[[col]]))
  }
  ok <- !is.na(idx) & idx >= 1 & idx <= 99 & idx == round(idx)
  probs$add(!ok, "Index must be a whole number from 1 to 99", as.character(df$Index))
  probs$add(ok & duplicated(idx), "Index listed twice", idx)
  base <- c("Conifer", "ConiferPlantation", "Deciduous", "Open", "NoFuel", "Slash")
  probs$add(
    !df$Base %in% base,
    paste("Base must be one of", paste(base, collapse = ", ")),
    id,
    as.character(df$Base)
  )
  surface <- c(paste0("C", 1:7), "D1", paste0("S", 1:3), paste0("M", 1:4), "O1a", "O1b")
  probs$add(
    !df$Surface %in% surface,
    "Surface must be one of C1-C7, D1, S1-S3, M1-M4, O1a, O1b",
    id,
    as.character(df$Surface)
  )
  range("IgnProb", 0, 1)
  range("a", 0, 1000, whole = TRUE)
  range("b", 0, 1)
  range("c", 0, 10)
  range("q", 0, 1)
  range("BUI", 1, 700, whole = TRUE)
  range("maxBE", 0.9, 2)
  range("CBH", 0, 100, whole = TRUE)
  probs$stop_if_any("FuelTypeTable")
  df
}

## A Dynamic Fire weather database as Weather.ReadWeatherFile() reads it (Weather.cs:335-415). Its
## columns are found ignoring case, as a DataTable finds them. WindDir and FWIBin are read with
## Convert.ToInt32, which rounds a fraction, so they must be whole numbers. The CSVParser types each
## column from its first 5 rows and cannot store NA in a column of numbers (CSVParser.cs:42-152), so
## WSV, FFMC and BUI are written with a decimal point, as text; attribute "numbers" lists them.
.formatWeatherDatabase <- function(df) {
  stopifnot(is.data.frame(df))
  df <- as.data.frame(df) ## data.table's `[` does not select columns by a variable
  cols <- c("Ecoregion", "Season", "WSV", "FFMC", "BUI", "WindDir", "FWIBin")
  at <- match(tolower(cols), tolower(names(df)))
  probs <- .landisProblems()
  probs$add(is.na(at), "columns missing", cols)
  probs$stop_if_any("InitialWeatherDatabase")
  dbl <- at[3:5]
  ints <- at[6:7]
  rows <- paste("row", seq_len(nrow(df)))
  for (j in seq_along(df)) {
    probs$add(is.na(df[[j]]), paste(names(df)[j], "must not be NA"), rows)
  }
  for (j in ints) {
    x <- df[[j]]
    v <- suppressWarnings(as.numeric(as.character(x)))
    probs$add(
      !is.na(x) & (is.na(v) | v != round(v)),
      paste(names(df)[j], "must be a whole number"),
      rows,
      as.character(x)
    )
  }
  probs$add(!vapply(df[dbl], is.numeric, logical(1)), "columns must be numbers", names(df)[dbl])
  probs$stop_if_any("InitialWeatherDatabase")
  df[dbl] <- lapply(df[dbl], .as_landis_double)
  df[ints] <- lapply(df[ints], function(x) as.integer(as.character(x)))
  attr(df, "numbers") <- dbl
  df
}
