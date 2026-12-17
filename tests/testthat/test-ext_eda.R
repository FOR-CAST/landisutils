testthat::test_that("EDA extension is properly created", {
  ## NOTE: reference values from the LANDIS-II Core8 / EDA v3 test input:
  ## tests/Core8.0-EDA3.0/EDA-input.txt and P_ramorum.txt
  ## <https://github.com/LANDIS-II-Foundation/Extension-Base-EDA/tree/master/tests/Core8.0-EDA3.0>

  tmp_pth <- withr::local_tempdir("test_EDA_")

  sp <- data.frame(
    Species = c("Umbecali", "Lithdens"),
    LowAge = c(5, 5),
    LowScore = c(3, 2),
    MediumAge = c(15, 20),
    MediumScore = c(6, 4),
    HighAge = c(40, 60),
    HighScore = c(10, 7),
    VulnLowAge = c(999, 5),
    VulnLowMortProb = c(0, 0.14),
    VulnMediumAge = c(999, 15),
    VulnMediumMortProb = c(0, 0.25),
    VulnHighAge = c(999, 30),
    VulnHighMortProb = c(0, 0.30),
    CFSConifer = c("no", "yes"),
    MortalityPlot = c("no", "yes")
  )

  agent <- edaAgent(
    name = "ramorum",
    SHIMode = "mean",
    TransmissionRate = 1.8,
    AcquisitionRate = 0.4,
    InitialEpidemMap = "initEpidem1.img",
    DispersalType = "STATIC",
    DispersalKernel = "PowerLaw",
    DispersalMaxDist = 1000,
    AlphaCoef = 3.55,
    EDASpeciesParameters = sp,
    IgnoredSpecies = c("Abiebrac", "Pinupond")
  )

  ext_eda <- EDA$new(
    path = tmp_pth,
    Timestep = 1L,
    Agents = list(agent),
    LogFile = "eda/eda-log.csv"
  )
  ext_eda$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_eda$files))))
  testthat::expect_length(ext_eda$files, 2L) ## main + one agent

  ## main file
  main <- readLines(file.path(tmp_pth, ext_eda$files[1]))
  testthat::expect_true(any(grepl("^LandisData\\s+\"EDA\"", main)))
  testthat::expect_true(any(grepl("^Timestep\\s+1", main)))
  testthat::expect_true(any(grepl("^MapNames\\s+eda/\\{agentName\\}-\\{timestep\\}", main)))
  testthat::expect_true(any(grepl("^MORTMapNames\\s+eda/\\{agentName\\}-MORT", main)))
  testthat::expect_true(any(grepl("eda-log\\.csv", main)))
  testthat::expect_true(any(grepl("^EDAInputFiles\\s+eda/ramorum\\.txt", main)))

  ## agent file
  agent_file <- file.path(tmp_pth, "eda", "ramorum.txt")
  testthat::expect_true(file.exists(agent_file))
  agent_lines <- readLines(agent_file)
  testthat::expect_true(any(grepl("^LandisData\\s+\"EDA Agent\"", agent_lines)))
  testthat::expect_true(any(grepl("^EDAAgentName\\s+ramorum$", agent_lines)))
  testthat::expect_true(any(grepl("^SHIMode\\s+mean$", agent_lines)))
  testthat::expect_true(any(grepl("^TransmissionRate\\s+1\\.8", agent_lines)))
  testthat::expect_true(any(grepl("^AcquisitionRate\\s+0\\.4", agent_lines)))
  testthat::expect_true(any(grepl("^DispersalType\\s+STATIC$", agent_lines)))
  testthat::expect_true(any(grepl("^DispersalKernel\\s+PowerLaw$", agent_lines)))
  testthat::expect_true(any(grepl("^DispersalMaxDist\\s+1000", agent_lines)))
  testthat::expect_true(any(grepl("^AlphaCoef\\s+3\\.55", agent_lines)))
  testthat::expect_true(any(grepl("^EDASpeciesParameters", agent_lines)))
  testthat::expect_true(any(grepl("^Umbecali", agent_lines)))
  testthat::expect_true(any(grepl("^Lithdens", agent_lines)))
  testthat::expect_true(any(grepl("^IgnoredSpecies", agent_lines)))
  testthat::expect_true(any(grepl("^Abiebrac$", agent_lines)))

  withr::deferred_run()
})

testthat::test_that("edaAgent rejects invalid inputs", {
  base_args <- list(
    name = "ramorum",
    SHIMode = "mean",
    TransmissionRate = 1.8,
    AcquisitionRate = 0.4,
    DispersalType = "STATIC",
    DispersalKernel = "PowerLaw",
    DispersalMaxDist = 1000,
    AlphaCoef = 3.55
  )

  ## missing EDASpeciesParameters
  testthat::expect_error(do.call(edaAgent, base_args))

  ## bad SHIMode
  bad_sp <- data.frame(matrix(0, nrow = 1, ncol = length(.edaSpeciesParameterCols)))
  colnames(bad_sp) <- .edaSpeciesParameterCols
  bad_sp$Species <- "Umbecali"
  bad_sp$CFSConifer <- "no"
  bad_sp$MortalityPlot <- "no"
  testthat::expect_error(do.call(
    edaAgent,
    c(base_args, list(SHIMode = "weighted", EDASpeciesParameters = bad_sp))
  ))
})

testthat::test_that("EDA rejects empty Agents list at write time", {
  tmp_pth <- withr::local_tempdir("test_EDA_")

  ext_eda <- EDA$new(path = tmp_pth, Timestep = 1L)
  testthat::expect_error(ext_eda$write())

  withr::deferred_run()
})

## A minimal valid agent; `...` overrides or adds arguments.
.eda_agent <- function(name = "ramorum", ...) {
  sp <- data.frame(
    Species = "Umbecali",
    LowAge = 5,
    LowScore = 3,
    MediumAge = 15,
    MediumScore = 6,
    HighAge = 40,
    HighScore = 10,
    VulnLowAge = 999,
    VulnLowMortProb = 0,
    VulnMediumAge = 999,
    VulnMediumMortProb = 0,
    VulnHighAge = 999,
    VulnHighMortProb = 0,
    CFSConifer = "no",
    MortalityPlot = "no"
  )
  args <- list(
    name = name,
    TransmissionRate = 1.8,
    AcquisitionRate = 0.4,
    DispersalMaxDist = 1000,
    AlphaCoef = 3.55,
    EDASpeciesParameters = sp
  )
  extra <- list(...)
  args[names(extra)] <- extra
  do.call(edaAgent, args)
}

testthat::test_that("an EDA agent writes its window, climate lines and disturbance modifiers", {
  tmp_pth <- withr::local_tempdir("test_EDA_full_")
  agent <- .eda_agent(
    StartYear = 2,
    EndYear = 30,
    extraClimateLines = c(
      "ClimateVariables",
      ">> Var  Source  Var  Transform",
      "PPT  Library  ppt  none"
    ),
    DisturbanceModifiers = data.frame(SHIModifier = -0.5, Duration = 10L, Type = "Fire")
  )
  ext_eda <- EDA$new(path = tmp_pth, Timestep = 1L, Agents = agent)
  testthat::expect_length(ext_eda$Agents, 1L)
  ext_eda$add_agent(.eda_agent("cinnamomi"))
  ext_eda$write()

  testthat::expect_identical(ext_eda$files, c("eda.txt", "eda/ramorum.txt", "eda/cinnamomi.txt"))
  main <- readLines(file.path(tmp_pth, "eda.txt"))
  i <- grep("^EDAInputFiles", main)
  ## further agents are aligned under the first, one per line
  testthat::expect_identical(
    main[i + 0:1],
    c("EDAInputFiles    eda/ramorum.txt", "                 eda/cinnamomi.txt")
  )

  lines <- readLines(file.path(tmp_pth, "eda", "ramorum.txt"))
  testthat::expect_true(all(c("StartYear    2", "EndYear    30") %in% lines))
  ## climate lines verbatim, closed by a blank line, before the transmission block
  j <- match("ClimateVariables", lines)
  testthat::expect_identical(
    lines[j + 0:3],
    c("ClimateVariables", ">> Var  Source  Var  Transform", "PPT  Library  ppt  none", "")
  )
  testthat::expect_lt(j, grep("^TransmissionRate", lines))
  k <- match("DisturbanceModifiers", lines)
  testthat::expect_identical(
    lines[k + 1:3],
    c(
      ">> SHI Modifier   Duration    Type",
      ">> ------------   --------    ----",
      "-0.5    10    Fire"
    )
  )
  ## no IgnoredSpecies given, none written
  testthat::expect_false("IgnoredSpecies" %in% lines)

  other <- readLines(file.path(tmp_pth, "eda", "cinnamomi.txt"))
  testthat::expect_false(any(grepl(
    "^(StartYear|EndYear|ClimateVariables|DisturbanceModifiers)",
    other
  )))
})

testthat::test_that("EDA refuses malformed modifiers and non-agents", {
  testthat::expect_error(
    .eda_agent(DisturbanceModifiers = data.frame(SHIModifier = -0.5, Duration = 10L)),
    "\"Type\"",
    fixed = TRUE
  )
  testthat::expect_error(
    .eda_agent(IgnoredSpecies = 1L),
    "is.character(IgnoredSpecies)",
    fixed = TRUE
  )

  tmp_pth <- withr::local_tempdir("test_EDA_agents_")
  ext_eda <- EDA$new(path = tmp_pth, Timestep = 1L, Agents = list(.eda_agent()))
  testthat::expect_error(ext_eda$add_agent(list(name = "x")), "EDAAgent")
  ext_eda$Agents <- NULL
  testthat::expect_identical(ext_eda$Agents, list())
  testthat::expect_error(ext_eda$Agents <- list("x"), "EDAAgent")

  testthat::expect_identical(insertEDADisturbanceModifiers(NULL), character(0))
  testthat::expect_identical(insertEDAIgnoredSpecies(NULL), character(0))
  testthat::expect_error(
    insertEDADisturbanceModifiers(data.frame(SHIModifier = 1)),
    "colnames(df)",
    fixed = TRUE
  )
})

testthat::test_that("EDA species parameters accept a data.table", {
  df <- data.frame(
    Species = c("Umbecali", "Quercus"),
    LowAge = 5,
    LowScore = 3,
    MediumAge = 15,
    MediumScore = 6,
    HighAge = 40,
    HighScore = 10,
    VulnLowAge = 999,
    VulnLowMortProb = 0,
    VulnMediumAge = 999,
    VulnMediumMortProb = 0,
    VulnHighAge = 999,
    VulnHighMortProb = 0,
    CFSConifer = "no",
    MortalityPlot = "no"
  )
  testthat::expect_identical(
    insertEDASpeciesParameters(data.table::as.data.table(df)),
    insertEDASpeciesParameters(df)
  )
})
