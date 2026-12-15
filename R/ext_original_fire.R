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
    #' @param WindCurveTable `data.frame`, or `NULL` to write -1 for every
    #'   severity of every fire region, so wind never sets the fire severity.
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

      ## the curves name fire regions (InputParameterParser.cs:379-396); a region without a fuel
      ## curve keeps severities of 0, so CalcSeverity gives 5 to every fire there (FireRegion.cs:201,
      ## FireEvent.cs:369-378). Without a wind curve, each region gets -1 throughout, so wind never
      ## sets the severity, rather than the zeros it would keep (FireEvent.cs:380-398).
      frp <- self$FireRegionParametersTable
      wind <- self$WindCurveTable %||%
        data.frame(
          FireRegionName = frp$FireRegionName,
          S5 = -1,
          S4 = -1,
          S3 = -1,
          S2 = -1,
          S1 = -1
        )[seq_len(nrow(frp)), , drop = FALSE]
      probs <- .landisProblems()
      for (tbl in c("FuelCurveTable", "WindCurveTable")) {
        nm <- (if (tbl == "FuelCurveTable") self$FuelCurveTable else wind)$FireRegionName
        probs$add(
          !nm %in% frp$FireRegionName,
          paste(
            tbl,
            "names not in FireRegionParametersTable (Original Fire stops with",
            "\"is not an ecoregion name\")"
          ),
          nm
        )
      }
      probs$stop_if_any("OriginalFire")
      ## a NULL FuelCurveTable stops in insertFuelCurveTable() below
      bare <- frp$IgnitionProb > 0 & !frp$FireRegionName %in% self$FuelCurveTable$FireRegionName
      if (!is.null(self$FuelCurveTable) && any(bare)) {
        warning(
          "fire regions with an IgnitionProb above 0 but no FuelCurveTable row, so every fire ",
          "there is severity 5: ",
          paste(frp$FireRegionName[bare], collapse = ", "),
          call. = FALSE
        )
      }

      writeLines(
        c(
          insertLandisData(private$.LandisData),
          insertValue("Timestep", self$Timestep),
          insertFile("Species_CSV_File", self$Species_CSV_File),
          insertFireRegionParametersTable(self$FireRegionParametersTable),
          insertFile("InitialFireRegionsMap", self$InitialFireRegionsMap),
          insertDynamicTable("DynamicFireRegionTable", self$DynamicFireRegionTable),
          insertFuelCurveTable(self$FuelCurveTable),
          insertWindCurveTable(wind),
          insertFireDamageTable(self$FireDamageTable),
          insertFile("MapNames", self$MapNames),
          insertFile("LogFile", self$LogFile),
          insertFile("SummaryLogFile", self$SummaryLogFile)
        ),
        file.path(self$path, self$files[1])
      )

      self$add_file(self$InitialFireRegionsMap)
      self$add_file(self$Species_CSV_File)
      self$add_file(self$DynamicFireRegionTable$FileName)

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
        if (!is.null(value)) {
          value <- .checkFireRegionParameters(value)
        }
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
        private$.DynamicFireRegionTable <- .dynamicFileTable(
          value,
          self$path,
          "DynamicFireRegionTable"
        )
      }
    },

    #' @field FuelCurveTable `data.frame`.
    FuelCurveTable = function(value) {
      if (missing(value)) {
        return(private$.FuelCurveTable)
      } else {
        if (!is.null(value)) {
          value <- .checkFireCurve(value, "FuelCurveTable", paste0("S", 1:5), ordered = TRUE)
        }
        private$.FuelCurveTable <- value
      }
    },

    #' @field WindCurveTable `data.frame`.
    WindCurveTable = function(value) {
      if (missing(value)) {
        return(private$.WindCurveTable)
      } else {
        if (!is.null(value)) {
          value <- .checkFireCurve(value, "WindCurveTable", paste0("S", 5:1), ordered = FALSE)
        }
        private$.WindCurveTable <- value
      }
    },

    #' @field FireDamageTable `data.frame`.
    FireDamageTable = function(value) {
      if (missing(value)) {
        return(private$.FireDamageTable)
      } else {
        ## Original Fire starts the previous difference at -4, so -4 itself stops it
        ## (InputParameterParser.cs:284-348)
        if (!is.null(value)) {
          value <- .checkFireDamageTable(value, lowest = -3)
        }
        private$.FireDamageTable <- value
      }
    },

    #' @field MapNames Character. File pattern for writing outputs to disk.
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
  df <- sf::st_drop_geometry(sf)
  rate <- df$empiricalBurnRate
  probs <- .landisProblems()
  probs$add(
    !(!is.na(rate) & rate > 0),
    "empiricalBurnRate must be above 0, since k is 1 / empiricalBurnRate",
    paste0("FRT_", df$FRT),
    as.character(rate)
  )
  probs$stop_if_any("prepFireRegionParametersTable()")

  df |>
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
    ) |>
    .checkFireRegionParameters()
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
    .landisTableLines(df, ints = names(df)[c(2L, 7L)], subject = "FireRegionParametersTable"),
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
    .landisTableLines(df, ints = names(df)[-1L], subject = "FuelCurveTable"),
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
    .landisTableLines(df, ints = names(df)[-1L], sep = "  ", subject = "WindCurveTable"),
    glue::glue("") ## add blank line after each item group
  )
}

## The FireRegionParametersTable as Original Fire reads it, by position (InputParameterParser.cs:
## 75-139; FireRegion.cs:55-170): a one-word name and a MapCode (a ushort), each used once; sizes of
## 0 or more; an ignition probability from 0 to 1; and k, the fire spread age, a whole number of 0
## or more (an int, so `Inf` stops it). Returns `df` with the names prepFireRegionParametersTable()
## gives.
.checkFireRegionParameters <- function(df) {
  cols <- c("FireRegionName", "MapCode", "MeanSize", "MinSize", "MaxSize", "IgnitionProb", "k")
  if (!is.data.frame(df) || ncol(df) != length(cols)) {
    stop(
      "FireRegionParametersTable must have 7 columns: ",
      paste(cols, collapse = ", "),
      call. = FALSE
    )
  }
  names(df) <- cols
  df$FireRegionName <- as.character(df$FireRegionName)
  nm <- df$FireRegionName
  id <- ifelse(is.na(nm) | !nzchar(nm), paste("row", seq_len(nrow(df))), nm)
  probs <- .landisProblems()
  range <- function(col, lo = -Inf, hi = Inf, whole = FALSE) {
    v <- suppressWarnings(as.numeric(as.character(df[[col]])))
    ok <- is.finite(v) & v >= lo & v <= hi & (!whole | v == round(v))
    what <- paste0(" must be ", if (whole) "a whole number" else "a number", .rangeText(lo, hi))
    probs$add(!ok, paste0(col, what), id, as.character(df[[col]]))
    ifelse(ok, v, NA)
  }
  probs$add(
    is.na(nm) | !grepl("^[^[:space:]]+$", nm),
    "FireRegionName must be one word",
    paste0("'", nm, "'")
  )
  probs$add(!is.na(nm) & duplicated(nm), "FireRegionName listed twice", nm)
  code <- range("MapCode", 0, 65535, whole = TRUE)
  probs$add(!is.na(code) & duplicated(code), "MapCode listed twice", code)
  for (col in c("MeanSize", "MinSize", "MaxSize")) {
    range(col, 0)
  }
  range("IgnitionProb", 0, 1)
  range("k", 0, whole = TRUE)
  probs$stop_if_any("FireRegionParametersTable")
  df
}

## FuelCurveTable and WindCurveTable rows as Original Fire reads them, by position
## (InputParameterParser.cs:194-279): a fire-region name, each once, then five whole numbers of -1
## or more (FuelCurve.cs:78-165, WindCurve.cs:78-165). In the fuel curve each of S2 to S5 is -1 or
## greater than the column before it. The wind curve's setters compare with severities the parser
## has not read yet, so its order is not enforced. Returns `df` with the names in `cols`.
.checkFireCurve <- function(df, table, cols, ordered) {
  cols <- c("FireRegionName", cols)
  if (!is.data.frame(df) || ncol(df) != length(cols)) {
    stop(table, " must have 6 columns: ", paste(cols, collapse = ", "), call. = FALSE)
  }
  names(df) <- cols
  df$FireRegionName <- as.character(df$FireRegionName)
  nm <- df$FireRegionName
  id <- ifelse(is.na(nm) | !nzchar(nm), paste("row", seq_len(nrow(df))), nm)
  probs <- .landisProblems()
  probs$add(
    is.na(nm) | !grepl("^[^[:space:]]+$", nm),
    "FireRegionName must be one word",
    paste0("'", nm, "'")
  )
  probs$add(!is.na(nm) & duplicated(nm), "FireRegionName listed twice", nm)
  v <- lapply(cols[-1L], function(col) {
    x <- suppressWarnings(as.numeric(as.character(df[[col]])))
    ok <- !is.na(x) & x >= -1 & x == round(x)
    probs$add(
      !ok,
      paste0(col, " must be a whole number", .rangeText(-1)),
      id,
      as.character(df[[col]])
    )
    ifelse(ok, x, NA)
  })
  if (ordered) {
    for (i in 2:5) {
      probs$add(
        v[[i]] > -1 & v[[i]] <= v[[i - 1L]],
        sprintf("%s must be -1 or greater than %s", cols[[i + 1L]], cols[[i]]),
        id,
        paste(v[[i]], "after", v[[i - 1L]])
      )
    }
  }
  probs$stop_if_any(table)
  df
}
