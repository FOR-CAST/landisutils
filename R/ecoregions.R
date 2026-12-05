#' Create `Ecoregions` and `EcoregionsMap` Files
#'
#' @param ecoregion `data.frame`
#'
#' @param ecoregionMap `SpatRaster`
#'
#' @template param_path
#'
#' @template return_file
#'
#' @export
prepEcoregionsFiles <- function(ecoregion, ecoregionMap, path = NULL) {
  stopifnot(!is.null(path))
  path <- .checkPath(path)

  ecoregionMap[is.na(ecoregionMap[]) | is.nan(ecoregionMap[])] <- 0L
  er_range <- terra::minmax(ecoregionMap)

  stopifnot(er_range[1] >= 0, er_range[2] <= 65535)

  ## checked before either file is written
  ecoregionsTable <- .ecoregionsTable(ecoregion, terra::unique(ecoregionMap)[[1]])

  ecoregionsMapFile <- file.path(path, "ecoregions.tif")
  ## NOT INT2U, which the stopifnot() range above might otherwise suggest: LANDIS-II's GDAL reader takes
  ## only byte/short/int/float/double and aborts on the unsigned types. See landis_datatype().
  terra::writeRaster(
    ecoregionMap,
    ecoregionsMapFile,
    overwrite = TRUE,
    datatype = landis_datatype(er_range[2])
  )

  ecoregionsFile <- file.path(path, "ecoregions.txt")
  writeLines(
    c(
      insertLandisData("Ecoregions"),
      glue::glue(">> Active  MapCode  Name      Description"),
      glue::glue(">> ------  -------  --------  -----------------------"),
      apply(
        ecoregionsTable,
        MARGIN = 1,
        FUN = function(x) {
          glue::glue("   {x}") |> glue::glue_collapse(sep = "   ")
        },
        simplify = TRUE
      ),
      glue::glue("")
    ),
    ecoregionsFile
  )

  return(c(ecoregionsFile, ecoregionsMapFile))
}

#' Specify `Ecoregions` and `EcoregionsMap` Files
#'
#' @param files character, specifying the paths to the ecoregions and ecoregions map files.
#'
#' @template return_insert
#'
#' @export
#' @family scenario-write
insertEcoregionsFiles <- function(files) {
  c(
    insertValue("Ecoregions", files[1], blank_line = FALSE),
    insertValue("EcoregionsMap", files[2], blank_line = FALSE),
    glue::glue("") ## add blank line after each item group
  )
}

## Build the ecoregions table, with the map code 0 "none" row, after checking it as the LANDIS-II
## v8 core reads it (Library-Core branch v8, 6da4194, src/Implementation/ecoregions/):
## - DatasetParser.cs:40,54-58: MapCode is a ushort and may not be used twice (0 is "none" here);
## - DatasetParser.cs:64-67, EditableParameters.cs:28-29: Name is not blank and not used twice;
## - DatasetParser.cs:41,49: Active is a yes/no value;
## - InputGrid.cs:49-57: every map code, on active and inactive cells alike, has a row.
## A factor `ecoregionGroup` gives its integer codes as map codes and its labels as names.
.ecoregionsTable <- function(ecoregion, mapCodes) {
  grp <- ecoregion$ecoregionGroup
  name <- as.character(grp)
  code <- if (is.factor(grp)) as.integer(grp) else suppressWarnings(as.numeric(name))
  active <- vapply(
    ecoregion$active,
    \(a) tryCatch(yesno(a), error = \(e) NA_character_),
    "",
    USE.NAMES = FALSE
  )

  probs <- .landisProblems()
  okCode <- !is.na(code) & code == round(code) & code >= 1 & code <= 65535
  probs$add(!okCode, "MapCode must be a whole number from 1 to 65535", name, code)
  probs$add(okCode & duplicated(code), "MapCode is duplicated", code)
  probs$add(is.na(name) | !nzchar(trimws(name)), "Name must not be blank", paste0("'", name, "'"))
  probs$add(name == "none", "Name 'none' is kept for map code 0", name)
  probs$add(!is.na(name) & duplicated(name), "Name is duplicated", name)
  probs$add(is.na(active), "Active must be yes or no", name, as.character(ecoregion$active))
  unknown <- sort(setdiff(mapCodes[mapCodes != 0], code[okCode]))
  probs$add(rep(TRUE, length(unknown)), "map codes with no row in the ecoregion table", unknown)
  probs$stop_if_any("ecoregion data")

  data.frame(
    Active = c(active, "no"),
    MapCode = c(as.integer(code), 0L),
    Name = c(paste0("\"", name, "\""), "none"),
    Description = c(paste0("\"", name, "\""), "\"non-forest or not in study area\"")
  )
}
