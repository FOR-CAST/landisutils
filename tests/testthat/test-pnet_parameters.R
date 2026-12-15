## NOTE: reference values from the LANDIS-II PnET-Succession v8 example input, copied
## verbatim into fixtures/pnet-v8-example/ (see the README there):
## deploy/examples/biomass-Pnet-succession-example-v8/
## <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/tree/master/deploy/examples/biomass-Pnet-succession-example-v8>

testthat::test_that("read_pnet_parameters reads the upstream v8 species file", {
  x <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))

  testthat::expect_identical(x$type, "PnETSpeciesParameters")
  testthat::expect_identical(names(x$table)[1], "SpeciesCode")
  testthat::expect_identical(nrow(x$table), 16L)
  testthat::expect_contains(names(x$table), "KWdLit")
  testthat::expect_identical(x$table$FolN[x$table$SpeciesCode == "abiebals"], 1.1)
  testthat::expect_identical(x$table$FrActWd[x$table$SpeciesCode == "thujocci"], 0.00006)
})

testthat::test_that("read_pnet_parameters reads the generic file", {
  x <- read_pnet_parameters(pnet_fixture("GenericPnETParameters.txt"))

  testthat::expect_identical(x$type, "PnETGenericParameters")
  testthat::expect_identical(names(x$table), c("name", "value"))
  testthat::expect_identical(x$table$value[x$table$name == "MaintResp"], "0.005")
  testthat::expect_contains(x$table$name, "CO2AmaxBeff")
})

testthat::test_that("read_pnet_parameters reads the ecoregion file", {
  x <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))

  testthat::expect_identical(x$type, "EcoregionParameters")
  testthat::expect_identical(names(x$table)[1], "EcoregionName")
  testthat::expect_identical(x$table$SoilType, c("CLAY", "SAND"))
  testthat::expect_identical(x$table$RootingDepth, c(1000, 800))
})

testthat::test_that("read_pnet_parameters reads the main file", {
  x <- read_pnet_parameters(pnet_fixture("PnET-succession.txt"))

  testthat::expect_identical(x$type, "PnET-Succession")
  testthat::expect_identical(x$table$value[x$table$name == "Latitude"], "42")
  testthat::expect_identical(
    x$table$value[x$table$name == "InitialCommunities"],
    "./initial-communities.csv"
  )
})

testthat::test_that(".pnetKeyMatch is case-insensitive", {
  testthat::expect_identical(
    .pnetKeyMatch(c("co2amaxbeff", "frActWD", "bogus"), .pnetSpeciesKeys),
    c("CO2AMaxBEff", "FrActWd", NA)
  )
})

testthat::test_that("check_pnet_parameters flags a key in both species and generic", {
  tmp <- withr::local_tempdir("test_check_pnet_dup_")
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  spp$MaintResp <- 0.002
  fs <- prepPnETSpeciesParameters(spp, path = tmp, filename = "spp.txt")
  fg <- prepPnETGenericParameters(list(MaintResp = 0.002), path = tmp, filename = "gen.txt")

  err <- testthat::expect_error(check_pnet_parameters(species = fs, generic = fg))
  testthat::expect_match(conditionMessage(err), "MaintResp")
  testthat::expect_match(conditionMessage(err), "spp.txt", fixed = TRUE)
  testthat::expect_match(conditionMessage(err), "gen.txt", fixed = TRUE)
})

testthat::test_that("check_pnet_parameters is case-insensitive", {
  tmp <- withr::local_tempdir("test_check_pnet_case_")
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  spp$MaintResp <- 0.002
  fs <- prepPnETSpeciesParameters(spp, path = tmp, filename = "spp.txt")
  fg <- file.path(tmp, "gen.txt")
  writeLines(
    c("LandisData  PnETGenericParameters", "PnETGenericParameters  Value", "maintresp  0.002"),
    fg
  )

  testthat::expect_error(check_pnet_parameters(species = fs, generic = fg), "MaintResp|maintresp")
})

testthat::test_that("check_pnet_parameters requires the no-default keys across files", {
  tmp <- withr::local_tempdir("test_check_pnet_required_")
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  fs <- prepPnETSpeciesParameters(spp[names(spp) != "k"], path = tmp, filename = "spp.txt")
  fg <- prepPnETGenericParameters(list(K = 0.5), path = tmp, filename = "gen.txt")
  fg0 <- prepPnETGenericParameters(list(MaintResp = 0.002), path = tmp, filename = "gen0.txt")

  testthat::expect_identical(check_pnet_parameters(species = fs, generic = fg), TRUE)
  testthat::expect_error(check_pnet_parameters(species = fs, generic = fg0), "\\bK\\b")
})

testthat::test_that("check_pnet_parameters requires Latitude exactly once", {
  tmp <- withr::local_tempdir("test_check_pnet_latitude_")
  main <- pnet_fixture("PnET-succession.txt")
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table
  eco$Latitude <- 42
  fe <- prepPnETEcoregionParameters(eco, path = tmp, filename = "eco.txt")
  main0 <- file.path(tmp, "main0.txt")
  writeLines(grep("^Latitude", readLines(main, warn = FALSE), value = TRUE, invert = TRUE), main0)

  testthat::expect_error(check_pnet_parameters(main = main, ecoregion = fe), "Latitude")
  testthat::expect_error(
    check_pnet_parameters(
      main = main0,
      generic = pnet_fixture("GenericPnETParameters.txt"),
      ecoregion = pnet_fixture("EcoregionParameters.txt")
    ),
    "Latitude"
  )
  testthat::expect_identical(
    check_pnet_parameters(
      main = main,
      species = pnet_fixture("PnETSpeciesParameters.txt"),
      generic = pnet_fixture("GenericPnETParameters.txt"),
      ecoregion = pnet_fixture("EcoregionParameters.txt")
    ),
    TRUE
  )
})

testthat::test_that("check_pnet_parameters requires ClimateFileName unless climate_config", {
  tmp <- withr::local_tempdir("test_check_pnet_climate_")
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table
  fe <- prepPnETEcoregionParameters(eco[names(eco) != "ClimateFileName"], path = tmp)

  testthat::expect_error(check_pnet_parameters(ecoregion = fe), "ClimateFileName")
  testthat::expect_identical(check_pnet_parameters(ecoregion = fe, climate_config = TRUE), TRUE)
})

testthat::test_that("read_pnet_parameters keeps row names as written", {
  tmp <- withr::local_tempdir("test_read_pnet_names_")
  f <- file.path(tmp, "eco.txt")
  writeLines(
    c(
      "LandisData  EcoregionParameters",
      "EcoregionParameters  RootingDepth  SoilType  PrecLossFrac",
      "01  1000  CLAY  0.0",
      "02  800  SAND  0.0"
    ),
    f
  )
  testthat::expect_identical(read_pnet_parameters(f)$table$EcoregionName, c("01", "02"))
})

testthat::test_that("check_pnet_parameters finds ClimateFileName in the generic file", {
  tmp <- withr::local_tempdir("test_check_pnet_climate_generic_")
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table
  fe <- prepPnETEcoregionParameters(eco[names(eco) != "ClimateFileName"], path = tmp)
  fg <- prepPnETGenericParameters(list(ClimateFileName = "climate.txt"), path = tmp)

  testthat::expect_identical(check_pnet_parameters(generic = fg, ecoregion = fe), TRUE)
})

testthat::test_that("check_pnet_parameters skips set-nowhere checks when a named file is not given", {
  tmp <- withr::local_tempdir("test_check_pnet_unseen_")
  main0 <- file.path(tmp, "main0.txt")
  writeLines(
    grep(
      "^Latitude",
      readLines(pnet_fixture("PnET-succession.txt"), warn = FALSE),
      value = TRUE,
      invert = TRUE
    ),
    main0
  )

  ## the main file names generic and ecoregion files, either of which could set Latitude
  testthat::expect_identical(check_pnet_parameters(main = main0), TRUE)
  testthat::expect_identical(
    check_pnet_parameters(main = main0, generic = pnet_fixture("GenericPnETParameters.txt")),
    TRUE
  )
})

testthat::test_that("read_pnet_parameters rejects malformed files", {
  tmp <- withr::local_tempdir("test_read_pnet_bad_")
  write <- function(name, lines) {
    f <- file.path(tmp, name)
    writeLines(lines, f)
    f
  }

  testthat::expect_error(
    read_pnet_parameters(write("nolandis.txt", "EcoregionParameters  RootingDepth")),
    "LandisData"
  )
  testthat::expect_error(
    read_pnet_parameters(write("noheader.txt", c("LandisData  EcoregionParameters", "eco1  1000"))),
    "no header line"
  )
  testthat::expect_error(
    read_pnet_parameters(write(
      "dups.txt",
      c(
        "LandisData  EcoregionParameters",
        "EcoregionParameters  RootingDepth  rootingdepth",
        "eco1  1000  1000"
      )
    )),
    "provided twice: rootingdepth"
  )
  testthat::expect_error(
    read_pnet_parameters(write(
      "short.txt",
      c(
        "LandisData  EcoregionParameters",
        "EcoregionParameters  RootingDepth  SoilType",
        "eco1  1000"
      )
    )),
    "line\\(s\\) 3 do not"
  )
})

testthat::test_that("check_pnet_parameters takes values from read_pnet_parameters", {
  tmp <- withr::local_tempdir("test_check_pnet_read_")
  species <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))
  generic <- read_pnet_parameters(prepPnETGenericParameters(
    list(MaintResp = 0.002, FolN = 1.5),
    path = tmp
  ))

  testthat::expect_error(
    check_pnet_parameters(species = species, generic = generic),
    "FolN is set in more than one file: species file, generic file"
  )
})

.pnet_lines <- function(dir, name, ...) {
  f <- file.path(dir, name)
  writeLines(c(...), f)
  f
}

## the upstream example's species table with values PnET-Succession would reject or misuse,
## written past prepPnETSpeciesParameters(), which refuses them
.pnet_bad_species <- function(dir) {
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  spp$Lifeform <- "tree"
  spp$Lifeform[1] <- "darkdecid"
  spp$HalfSat[3] <- 0
  spp$FrActWd[4] <- 0
  spp$FolN <- as.character(spp$FolN)
  spp$FolN[5] <- "abc"
  spp$MaxLAI <- -9999
  spp$MaxLAI[6] <- 0
  spp$FracBelowG <- 0.33
  spp$FracBelowG[7] <- 1
  spp$CFracBiomass <- 0.45
  spp$CFracBiomass[8] <- 0
  spp$DNSC <- 0.05
  spp$DNSC[9] <- -0.1
  spp$PreventEstablishment <- "false"
  spp$PreventEstablishment[10] <- "yes"
  .pnetWriteTable(spp, "PnETSpeciesParameters", file.path(dir, "spp.txt"))
}

testthat::test_that("check_pnet_parameters checks generic values as PnET-Succession reads them", {
  tmp <- withr::local_tempdir("test_check_pnet_generic_values_")
  fg <- .pnet_lines(
    tmp,
    "gen.txt",
    "LandisData  PnETGenericParameters",
    "PnETGenericParameters  Value",
    "MaxCanopyLayers  2.5",
    "IMAX  0",
    "LayerThreshRatio  -1",
    "CanopySumScale  1.5",
    "PARunits  umol/m2",
    "Wythers  yes",
    "SpinUpWaterStress  True",
    "PrecipEventsWithReplacement  No",
    "PrecipEvents  2.5",
    "MaintResp  abc",
    "Parallel  0",
    "DNSC  0"
  )

  msg <- conditionMessage(testthat::expect_error(check_pnet_parameters(generic = fg)))
  for (e in c(
    "MaxCanopyLayers must be a whole number from 0 to 20: 2.5",
    "IMAX must be a whole number from 1 to 65535: 0",
    "LayerThreshRatio must be a number of 0 or more: -1",
    "CanopySumScale must be a number from 0 to 1: 1.5",
    "PARunits must be umol or W/m2: umol/m2",
    "Wythers must be true or false: yes",
    "SpinUpWaterStress is read as false unless written true or yes, in lower case: True",
    "PrecipEventsWithReplacement is read as true unless written false or no, in lower case: No",
    "PrecipEvents must be a whole number from 1 to 100: 2.5",
    "MaintResp must be a number: abc",
    "Parallel must be true, false or a whole number of 1 or more: 0",
    "DNSC must be above 0: 0"
  )) {
    testthat::expect_match(msg, paste0("gen.txt: ", e), fixed = TRUE)
  }
})

testthat::test_that("check_pnet_parameters checks species values as PnET-Succession uses them", {
  tmp <- withr::local_tempdir("test_check_pnet_species_values_")
  fs <- .pnet_bad_species(tmp)

  msg <- conditionMessage(testthat::expect_error(check_pnet_parameters(species = fs)))
  for (e in c(
    "Lifeform names more than one of dark, light, decid, ground, open: abiebals (darkdecid)",
    "HalfSat must be above 0: acersacc (0)",
    "FrActWd must be above 0 where MaxLAI is -9999: betualle (0)",
    "FolN must be a number: betupapy (abc)",
    "MaxLAI must be above 0, or -9999 to derive it from FrActWd: fraxamer (0)",
    "FracBelowG must be below 1: piceglau (1)",
    "CFracBiomass must be above 0: pinubank (0)",
    "DNSC must be above 0: pinuresi (-0.1)",
    "PreventEstablishment must be true or false: pinustro (yes)"
  )) {
    testthat::expect_match(msg, paste0("spp.txt: ", e), fixed = TRUE)
  }
})

testthat::test_that("prepPnETSpeciesParameters refuses values PnET-Succession rejects", {
  tmp <- withr::local_tempdir("test_prep_pnet_species_values_")
  spp <- read_pnet_parameters(.pnet_bad_species(tmp))$table

  testthat::expect_error(
    prepPnETSpeciesParameters(spp, path = tmp, filename = "out.txt"),
    "HalfSat must be above 0: acersacc (0)",
    fixed = TRUE
  )
  testthat::expect_false(file.exists(file.path(tmp, "out.txt")))
})

testthat::test_that("check_pnet_parameters requires PsnTMin < PsnTOpt < PsnTMax", {
  tmp <- withr::local_tempdir("test_check_pnet_psnt_")
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  spp$PsnTMin[1] <- 19 ## abiebals PsnTOpt 19
  spp$PsnTMax[2] <- 26 ## acerrubr PsnTOpt 26
  spp$PsnTMax[3] <- -9999 ## derived from PsnTOpt and PsnTMin
  fs <- prepPnETSpeciesParameters(spp, path = tmp, filename = "spp.txt")

  msg <- conditionMessage(testthat::expect_error(check_pnet_parameters(species = fs)))
  testthat::expect_match(
    msg,
    "PsnTMin must be below PsnTOpt: abiebals (19, PsnTOpt 19)",
    fixed = TRUE
  )
  testthat::expect_match(
    msg,
    "PsnTMax must be above PsnTOpt, or -9999: acerrubr (26, PsnTOpt 26)",
    fixed = TRUE
  )
  testthat::expect_no_match(msg, "acersacc")

  ## a generic PsnTMax applies to every species without its own
  fs2 <- prepPnETSpeciesParameters(
    spp[-2, names(spp) != "PsnTMax"],
    path = tmp,
    filename = "s2.txt"
  )
  fg <- prepPnETGenericParameters(list(PsnTMax = 22), path = tmp, filename = "gen.txt")
  testthat::expect_error(
    check_pnet_parameters(species = fs2, generic = fg),
    "PsnTMax must be above PsnTOpt, or -9999: acersacc (22, PsnTOpt 23)",
    fixed = TRUE
  )
})

testthat::test_that("check_pnet_parameters warns when H1 to H4 are out of order", {
  tmp <- withr::local_tempdir("test_check_pnet_h_")
  fg <- prepPnETGenericParameters(list(H2 = 102), path = tmp, filename = "gen.txt")

  ## H1 and H2 come from the generic file and the shipped defaults, H3 and H4 from the species
  testthat::expect_warning(
    res <- check_pnet_parameters(species = pnet_fixture("PnETSpeciesParameters.txt"), generic = fg),
    "betupapy (H1 0, H2 102, H3 100, H4 140)",
    fixed = TRUE
  )
  testthat::expect_identical(res, TRUE)
  testthat::expect_no_warning(check_pnet_parameters(
    species = pnet_fixture("PnETSpeciesParameters.txt")
  ))
})

testthat::test_that("check_pnet_parameters checks Timestep and StartYear", {
  tmp <- withr::local_tempdir("test_check_pnet_main_")
  main <- readLines(pnet_fixture("PnET-succession.txt"), warn = FALSE)
  main <- sub("^Timestep.*", "Timestep  300", main)
  main <- sub("^StartYear.*", "StartYear  2000.5", main)
  fm <- .pnet_lines(tmp, "main.txt", main)

  msg <- conditionMessage(testthat::expect_error(check_pnet_parameters(main = fm)))
  testthat::expect_match(
    msg,
    "main.txt: Timestep must be a whole number from 1 to 255: 300",
    fixed = TRUE
  )
  testthat::expect_match(
    msg,
    "main.txt: StartYear must be a whole number from 1 to 9999: 2000.5",
    fixed = TRUE
  )
})

testthat::test_that("check_pnet_parameters checks ecoregion values it reads", {
  tmp <- withr::local_tempdir("test_check_pnet_eco_values_")
  fe <- .pnet_lines(
    tmp,
    "eco.txt",
    "LandisData  EcoregionParameters",
    "EcoregionParameters  RootingDepth  SoilType  PrecLossFrac  PrecipEvents  ClimateFileName",
    "eco1  2000  CLAY  0.0  11  climate.txt",
    "eco2  800  SAND  0.0  2.5  climate.txt"
  )

  msg <- conditionMessage(testthat::expect_error(check_pnet_parameters(ecoregion = fe)))
  testthat::expect_match(
    msg,
    "eco.txt: RootingDepth must be a number from 0 to 1000: eco1 (2000)",
    fixed = TRUE
  )
  testthat::expect_match(
    msg,
    "eco.txt: PrecipEvents must be a whole number from 1 to 100: eco2 (2.5)",
    fixed = TRUE
  )
})

testthat::test_that("check_pnet_parameters needs one Latitude with a ClimateConfigFile", {
  tmp <- withr::local_tempdir("test_check_pnet_latitude_config_")
  main0 <- .pnet_lines(
    tmp,
    "main0.txt",
    grep(
      "^Latitude",
      readLines(pnet_fixture("PnET-succession.txt"), warn = FALSE),
      value = TRUE,
      invert = TRUE
    )
  )
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table
  eco$Latitude <- c(42, 43)
  fe <- prepPnETEcoregionParameters(eco, path = tmp, filename = "eco.txt")
  gen <- pnet_fixture("GenericPnETParameters.txt")

  testthat::expect_error(
    check_pnet_parameters(main = main0, generic = gen, ecoregion = fe, climate_config = TRUE),
    "Latitude is set per ecoregion in eco.txt, but with a ClimateConfigFile",
    fixed = TRUE
  )
  testthat::expect_identical(
    check_pnet_parameters(main = main0, generic = gen, ecoregion = fe),
    TRUE
  )
})

testthat::test_that("prepPnETGenericParameters refuses values PnET-Succession rejects", {
  tmp <- withr::local_tempdir("test_prep_pnet_generic_values_")
  gen <- function(...) prepPnETGenericParameters(list(...), path = tmp)

  testthat::expect_error(gen(MaxCanopyLayers = 2.5), "MaxCanopyLayers must be a whole number")
  testthat::expect_error(gen(IMAX = 0), "IMAX must be a whole number from 1 to 65535")
  testthat::expect_error(gen(CanopySumScale = 2), "CanopySumScale must be a number from 0 to 1")
  testthat::expect_error(gen(PARunits = "umol/m2"), "PARunits must be umol or W/m2")
  testthat::expect_error(gen(Lifeform = "dark-decid"), "Lifeform names more than one")
  testthat::expect_identical(
    basename(gen(MaxCanopyLayers = 3, IMAX = 5, PARunits = "W/m2")),
    "PnETGenericParameters.txt"
  )
})

testthat::test_that("prepPnETEcoregionParameters refuses a fractional PrecipEvents", {
  tmp <- withr::local_tempdir("test_prep_pnet_eco_precip_")
  eco <- read_pnet_parameters(pnet_fixture("EcoregionParameters.txt"))$table
  eco$PrecipEvents <- c(11, 2.5)

  testthat::expect_error(
    prepPnETEcoregionParameters(eco, path = tmp),
    "PrecipEvents must be a whole number from 1 to 100: eco2 (2.5)",
    fixed = TRUE
  )
})

testthat::test_that("check_pnet_parameters warns on values PnET-Succession replaces or ignores", {
  tmp <- withr::local_tempdir("test_check_pnet_warn_values_")
  fg <- .pnet_lines(
    tmp,
    "gen.txt",
    "LandisData  PnETGenericParameters",
    "PnETGenericParameters  Value",
    "InitialCommunitiesSpinup  bogus",
    "SpinUpWaterStress  False",
    "PrecipEventsWithReplacement  YES"
  )
  testthat::expect_warning(
    res <- check_pnet_parameters(generic = fg),
    paste(
      "gen.txt: InitialCommunitiesSpinup is none of Spinup, NoSpinup, SpinupLayers or",
      "SpinupLayersRescale, so PnET-Succession uses SpinupLayers where a community gives biomass",
      "and Spinup elsewhere: bogus"
    ),
    fixed = TRUE
  )
  testthat::expect_identical(res, TRUE)

  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  spp$O3StomataSens <- "NA"
  spp$O3StomataSens[2] <- "sensitive"
  o3 <- paste(
    "O3StomataSens is none of Sensitive, Sens, Tolerant, Tol, Intermediate, Int or NA, so",
    "PnET-Succession stops if the climate has ozone: acerrubr (sensitive)"
  )
  testthat::expect_warning(
    fs <- prepPnETSpeciesParameters(spp, path = tmp, filename = "spp.txt"),
    o3,
    fixed = TRUE
  )
  testthat::expect_warning(
    check_pnet_parameters(species = fs),
    paste0("spp.txt: ", o3),
    fixed = TRUE
  )
})

testthat::test_that("check_pnet_parameters needs FrActWd above 0 only where MaxLAI is -9999", {
  tmp <- withr::local_tempdir("test_check_pnet_fractwd_")
  spp <- read_pnet_parameters(pnet_fixture("PnETSpeciesParameters.txt"))$table
  spp$FrActWd[1:2] <- 0
  spp$MaxLAI <- c(5, rep(-9999, nrow(spp) - 1L))
  fs <- prepPnETSpeciesParameters(spp, path = tmp, filename = "spp.txt")

  msg <- conditionMessage(testthat::expect_error(check_pnet_parameters(species = fs)))
  testthat::expect_match(
    msg,
    "spp.txt: FrActWd must be above 0 where MaxLAI is -9999: acerrubr (0)",
    fixed = TRUE
  )
  testthat::expect_no_match(msg, "abiebals")

  ## MaxLAI from the generic file
  fs2 <- prepPnETSpeciesParameters(spp[names(spp) != "MaxLAI"], path = tmp, filename = "s2.txt")
  fg <- prepPnETGenericParameters(list(MaxLAI = 5), path = tmp, filename = "gen.txt")
  testthat::expect_identical(check_pnet_parameters(species = fs2, generic = fg), TRUE)
})

testthat::test_that("read_pnet_parameters keeps text columns as written", {
  tmp <- withr::local_tempdir("test_read_pnet_text_columns_")
  fe <- .pnet_lines(
    tmp,
    "eco.txt",
    "LandisData  EcoregionParameters",
    "EcoregionParameters  RootingDepth  SoilType  PrecLossFrac  ClimateFileName",
    "eco1  1000  01  0.0  1990",
    "eco2  800  02  0.0  1991"
  )
  x <- read_pnet_parameters(fe)$table
  testthat::expect_identical(x$SoilType, c("01", "02"))
  testthat::expect_identical(x$ClimateFileName, c("1990", "1991"))
  testthat::expect_identical(x$RootingDepth, c(1000, 800))
})

testthat::test_that("check_pnet_parameters needs whole numbers written without a decimal point", {
  tmp <- withr::local_tempdir("test_check_pnet_whole_text_")
  fg <- .pnet_lines(
    tmp,
    "gen.txt",
    "LandisData  PnETGenericParameters",
    "PnETGenericParameters  Value",
    "IMAX  1e3",
    "MaxCanopyLayers  5.0",
    "Parallel  2.0"
  )
  main <- readLines(pnet_fixture("PnET-succession.txt"), warn = FALSE)
  fm <- .pnet_lines(tmp, "main.txt", sub("^Timestep.*", "Timestep  10.0", main))
  fe <- .pnet_lines(
    tmp,
    "eco.txt",
    "LandisData  EcoregionParameters",
    "EcoregionParameters  RootingDepth  SoilType  PrecLossFrac  PrecipEvents  ClimateFileName",
    "eco1  1000  CLAY  0.0  5.0  climate.txt",
    "eco2  800  SAND  0.0  11  climate.txt"
  )

  msg <- conditionMessage(testthat::expect_error(check_pnet_parameters(
    main = fm,
    generic = fg,
    ecoregion = fe
  )))
  why <- "must be written as a whole number, with no decimal point or exponent"
  for (e in c(
    paste0("gen.txt: IMAX ", why, ": 1e3"),
    paste0("gen.txt: MaxCanopyLayers ", why, ": 5.0"),
    "gen.txt: Parallel must be true, false or a whole number of 1 or more: 2.0",
    paste0("main.txt: Timestep ", why, ": 10.0"),
    paste0("eco.txt: PrecipEvents ", why, ": eco1 (5.0)")
  )) {
    testthat::expect_match(msg, e, fixed = TRUE)
  }
  testthat::expect_error(
    prepPnETGenericParameters(list(IMAX = "1e3"), path = tmp),
    paste("IMAX", why),
    fixed = TRUE
  )
})

testthat::test_that(".pnetOr lists values for a message", {
  testthat::expect_identical(.pnetOr("a"), "a")
  testthat::expect_identical(.pnetOr(c("a", "b", "c")), "a, b or c")
})
