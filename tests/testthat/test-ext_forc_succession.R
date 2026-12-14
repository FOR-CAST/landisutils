testthat::test_that("Forest Carbon Succession (ForCS) inputs are properly created", {
  ## NOTE: sample values follow ForCS v4.0.2 (Sep 2025) user guide and the
  ## upstream v8 test scenario.
  ## <https://github.com/LANDIS-II-Foundation/Extension-ForCS-Succession/blob/master/deploy/installer/LANDIS-II%20CForC%20Succession%20v4.0.2%20User%20Guide%20September%202025.pdf>
  ## <https://github.com/LANDIS-II-Foundation/Extension-ForCS-Succession/blob/master/testing/v8%20Scenario/FORC-successionv4simpleroots.txt>

  tmp_pth <- withr::local_tempdir("test_ForCS_")

  clim_file <- prepClimateFile(
    df = tibble::tribble(
      ~year , ~ecoregion , ~avg_temp ,
          0 , "eco1"     , 5         ,
          0 , "eco2"     , 2         ,
          5 , "eco1"     , 5.5       ,
          5 , "eco2"     , 2.5       ,
         10 , "eco1"     , 6         ,
         10 , "eco2"     , 3         ,
         20 , "eco1"     , 7         ,
         20 , "eco2"     , 5
    ),
    path = tmp_pth,
    filename = "ForCS_climate.txt"
  )

  disturb_fire_dom <- tibble::tribble(
    ~intensity , ~from_dom , ~to_air , ~to_dom , ~to_fps ,
             1 ,         1 , 0.5     , 0.0     , 0.0     ,
             1 ,         3 , 0.2     , 0.0     , 0.0     ,
             2 ,         1 , 0.5     , 0.0     , 0.0     ,
             2 ,         2 , 0.25    , 0.0     , 0.0     ,
             2 ,         3 , 0.35    , 0.0     , 0.0     ,
             2 ,         8 , 0.0     , 0.5     , 0.0     ,
             2 ,         9 , 0.0     , 1.0     , 0.0     ,
             3 ,         1 , 0.65    , 0.0     , 0.0     ,
             3 ,         2 , 0.35    , 0.0     , 0.0     ,
             3 ,         3 , 0.4     , 0.0     , 0.0     ,
             3 ,         8 , 0.0     , 0.75    , 0.0     ,
             3 ,         9 , 0.5     , 0.5     , 0.0     ,
             4 ,         1 , 1.0     , 0.0     , 0.0     ,
             4 ,         2 , 0.5     , 0.0     , 0.0     ,
             4 ,         3 , 0.4     , 0.0     , 0.0     ,
             4 ,         5 , 0.1     , 0.0     , 0.0     ,
             4 ,         8 , 0.0     , 1.0     , 0.0     ,
             4 ,         9 , 0.7     , 0.3     , 0.0     ,
             5 ,         1 , 1.0     , 0.0     , 0.0     ,
             5 ,         2 , 0.65    , 0.0     , 0.0     ,
             5 ,         3 , 0.45    , 0.0     , 0.0     ,
             5 ,         5 , 0.1     , 0.0     , 0.0     ,
             5 ,         8 , 0.1     , 0.9     , 0.0     ,
             5 ,         9 , 0.7     , 0.3     , 0.0
  )

  disturb_other_dom <- tibble::tribble(
    ~disturb_type , ~from_dom , ~to_air , ~to_dom , ~to_fps ,
    "Clearcut"    ,         1 , 0.0     , 0.0     , 0.0     ,
    "Clearcut"    ,         8 , 0.0     , 0.4     , 0.6     ,
    "wind"        ,         8 , 0.0     , 0.8     , 0.0     ,
    "wind"        ,         9 , 0.0     , 1.0     , 0.0
  )

  disturb_fire_biomass <- tibble::tribble(
    ~intensity , ~from_biomass , ~to_air , ~to_fps , ~to_dom ,
             1 ,             1 , 0       ,       0 , 1       ,
             1 ,             2 , 0.5     ,       0 , 0.5     ,
             1 ,             3 , 0       ,       0 , 1       ,
             1 ,             5 , 0       ,       0 , 1       ,
             1 ,             6 , 0       ,       0 , 1       ,
             2 ,             1 , 0       ,       0 , 1       ,
             2 ,             2 , 0.7     ,       0 , 0.3     ,
             2 ,             3 , 0.1     ,       0 , 0.9     ,
             2 ,             5 , 0       ,       0 , 1       ,
             2 ,             6 , 0       ,       0 , 1       ,
             3 ,             1 , 0       ,       0 , 1       ,
             3 ,             2 , 0.75    ,       0 , 0.25    ,
             3 ,             3 , 0.1     ,       0 , 0.9     ,
             3 ,             5 , 0       ,       0 , 1       ,
             3 ,             6 , 0       ,       0 , 1       ,
             4 ,             1 , 0       ,       0 , 1       ,
             4 ,             2 , 1       ,       0 , 0       ,
             4 ,             3 , 0.2     ,       0 , 0.8     ,
             4 ,             5 , 0       ,       0 , 1       ,
             4 ,             6 , 0       ,       0 , 1       ,
             5 ,             1 , 0       ,       0 , 1       ,
             5 ,             2 , 1       ,       0 , 0       ,
             5 ,             3 , 0.3     ,       0 , 0.7     ,
             5 ,             5 , 0       ,       0 , 1       ,
             5 ,             6 , 0       ,       0 , 1
  )

  disturb_other_biomass <- tibble::tribble(
    ~disturb_type , ~from_biomass , ~to_air , ~to_fps , ~to_dom ,
    "Clearcut"    ,             1 , 0       ,       1 , 0       ,
    "Clearcut"    ,             2 , 0       ,       0 , 1       ,
    "Clearcut"    ,             3 , 0       ,       0 , 1       ,
    "Clearcut"    ,             5 , 0       ,       0 , 1       ,
    "Clearcut"    ,             6 , 0       ,       0 , 1       ,
    "wind"        ,             1 , 0       ,       0 , 1       ,
    "wind"        ,             2 , 0       ,       0 , 1       ,
    "wind"        ,             3 , 0       ,       0 , 1       ,
    "wind"        ,             5 , 0       ,       0 , 1       ,
    "wind"        ,             6 , 0       ,       0 , 1       ,
    "bda"         ,             1 , 0       ,       0 , 1       ,
    "bda"         ,             2 , 0.3     ,       0 , 0.7     ,
    "bda"         ,             3 , 0.2     ,       0 , 0.8     ,
    "bda"         ,             5 , 0       ,       0 , 1       ,
    "bda"         ,             6 , 0       ,       0 , 1
  )

  dm_file <- prepDisturbanceMatrixFile(
    DisturbFireTransferDOM = disturb_fire_dom,
    DisturbOtherTransferDOM = disturb_other_dom,
    DisturbFireTransferBiomass = disturb_fire_biomass,
    DisturbOtherTransferBiomass = disturb_other_biomass,
    path = tmp_pth,
    filename = "ForCS_DM.txt"
  )

  snag_file <- prepSnagFile(
    tibble::tribble(
      ~species   , ~age_at_death , ~time_since_death , ~cause  ,
      "querelli" ,            40 ,                 1 , "other" ,
      "pinubank" ,            88 ,                12 , "wind"
    ),
    path = tmp_pth,
    filename = "ForCS_snags.txt"
  )

  ## don't need working files, they just need to exist
  init_comm_files <- c(
    file.path(tmp_pth, "initial-communities.csv"),
    file.path(tmp_pth, "initial-communities.gis")
  )
  purrr::walk2(.x = rep("", length(init_comm_files)), .y = init_comm_files, .f = writeLines)

  output_tables <- data.frame(Biomass = 1, DOM_Pools = 1, Fluxes = 1, Summary = 1)

  for_cs_map_control <- data.frame(
    BiomassC = 1,
    SDOMC = 1,
    NBP = 1,
    NEP = 1,
    NPP = 1,
    RH = 1,
    ToFPS = 1
  )

  spin_up <- data.frame(Flag = 1, BiomassSpinUpFlag = 1, Tolerance = 1.0, MaxIter = 20)

  avail_light_biomass <- data.frame(
    Class = 1L:5L,
    eco1 = c(30, 35, 55, 80, 100),
    eco2 = c(30, 35, 55, 80, 100)
  )

  light_est <- data.frame(
    class = 1L:5L,
    X0 = c(1.0, 0.5, 0.0, 0.0, 0.0),
    X1 = c(0.0, 1.0, 0.5, 0.0, 0.0),
    X2 = c(0.0, 0.0, 1.0, 0.5, 0.0),
    X3 = c(0.0, 0.0, 0.5, 1.0, 0.5),
    X4 = c(0.0, 0.0, 0.0, 0.0, 1.0),
    X5 = c(0.0, 0.0, 0.0, 0.0, 0.5)
  )

  species_params <- tibble::tribble(
    ~species   , ~leaf_long , ~mort_shp , ~merch_min_age , ~merch_a , ~merch_b , ~prop_non_merch , ~growth_shp , ~shade_tol , ~fire_tol ,
    "pinubank" , 3.0        ,        10 ,              5 , 0.7546   , 0.983    , 0.25            , 0.9         , 1L         , 2L        ,
    "querelli" , 1.0        ,        10 ,              5 , 0.7546   , 0.983    , 0.25            , 0.9         , 2L         , 4L
  )

  dom_pools <- tibble::tribble(
    ~id , ~name                   , ~prop_to_atmosphere ,
      1 , "Very Fast Aboveground" , 0.815               ,
      2 , "Very Fast Belowground" , 0.83                ,
      3 , "Fast Aboveground"      , 0.83                ,
      4 , "Fast Belowground"      , 0.83                ,
      5 , "Medium"                , 0.83                ,
      6 , "Slow Aboveground"      , 0.83                ,
      7 , "Slow Belowground"      , 0.83                ,
      8 , "Stem Snag"             , 0.83                ,
      9 , "Other Snag"            , 0.83                ,
     10 , "Extra pool"            , 0.83
  )

  ## EcoSppDOMParameters: per v4.0.2 user guide §3 sample input
  ecosppdom_pinubank <- tibble::tribble(
    ~dom_pool , ~decay_rate , ~amt_t0 , ~q10 ,
            1 , 0.355       ,    1.49 , 2.65 ,
            2 , 0.5         ,    0.07 , 2    ,
            3 , 0.1435      ,  158.48 , 2    ,
            4 , 0.0374      ,  288.71 , 2    ,
            5 , 0.015       , 1349.40 , 2    ,
            6 , 0.0033      , 1927.71 , 2    ,
            7 , 0.0187      ,  851.21 , 2    ,
            8 , 0.07175     ,  314.88 , 2    ,
            9 , 0.07        ,   45.53 , 2    ,
           10 , 0           ,    0.00 , 2
  )
  ecosppdom_querelli <- tibble::tribble(
    ~dom_pool , ~decay_rate , ~amt_t0 , ~q10 ,
            1 , 0.355       ,    0.34 , 2.65 ,
            2 , 0.5         ,    0.02 , 2    ,
            3 , 0.1435      ,    5.15 , 2    ,
            4 , 0.0374      ,  143.23 , 2    ,
            5 , 0.015       , 2476.27 , 2    ,
            6 , 0.0033      , 4075.40 , 2    ,
            7 , 0.0187      , 2339.42 , 2    ,
            8 , 0.07175     ,    7.45 , 2    ,
            9 , 0.07        ,    1.97 , 2    ,
           10 , 0           ,    0.00 , 2
  )
  ecosppdom_params <- dplyr::bind_rows(
    dplyr::mutate(ecosppdom_pinubank, ecoregion = "eco1", species = "pinubank"),
    dplyr::mutate(ecosppdom_pinubank, ecoregion = "eco2", species = "pinubank"),
    dplyr::mutate(ecosppdom_querelli, ecoregion = "eco1", species = "querelli"),
    dplyr::mutate(ecosppdom_querelli, ecoregion = "eco2", species = "querelli")
  ) |>
    dplyr::select(ecoregion, species, dom_pool, decay_rate, amt_t0, q10)

  forcs_props <- data.frame(
    BiomassFine = 0.5,
    BiomassCoarse = 0.5,
    AnnualSlowAGtoSlowBG = 0.006,
    AnnualStemSnagToMedium = 0.032,
    AnnualBranchSnagToFastAG = 0.1
  )

  anpp_timeseries <- tibble::tribble(
    ~year , ~ecoregion , ~species   , ~anpp , ~anpp_std ,
        0 , "eco1"     , "pinubank" ,   648 , 0.1       ,
        0 , "eco1"     , "querelli" ,  1415 , 0.1       ,
        0 , "eco2"     , "pinubank" ,   648 , 0.1       ,
        0 , "eco2"     , "querelli" ,  1415 , 0.1
  )

  maxb_timeseries <- tibble::tribble(
    ~year , ~ecoregion , ~species   , ~maxb ,
        0 , "eco1"     , "pinubank" , 15000 ,
        0 , "eco1"     , "querelli" , 25000 ,
        0 , "eco2"     , "pinubank" , 15000 ,
        0 , "eco2"     , "querelli" , 25000
  )

  est_prob <- tibble::tribble(
    ~year , ~ecoregion , ~species   , ~probability ,
        0 , "eco1"     , "pinubank" , 0.1          ,
        0 , "eco1"     , "querelli" , 0.1          ,
        0 , "eco2"     , "pinubank" , 0.1          ,
        0 , "eco2"     , "querelli" , 0.1
  )

  root_dynamics <- tibble::tribble(
    ~ecoregion , ~species   , ~min_abio , ~root_abio , ~prop_fine_rt , ~fr_turnover , ~cr_turnover ,
    "eco1"     , "pinubank" ,         0 , 0.399      , 0.18          , 0.6          , 0.02         ,
    "eco1"     , "querelli" ,         0 , 0.403      , 0.18          , 1            , 0.02         ,
    "eco2"     , "pinubank" ,         0 , 0.399      , 0.18          , 0.6          , 0.02         ,
    "eco2"     , "querelli" ,         0 , 0.403      , 0.18          , 1            , 0.02
  )

  ext_forcs <- ForCS$new(
    path = tmp_pth,
    Timestep = 1,
    SeedingAlgorithm = "WardSeedDispersal",
    ForCSClimateFile = clim_file,
    InitialCommunitiesFiles = init_comm_files,
    DisturbanceMatrixFile = dm_file,
    SnagFile = snag_file,
    OutputTables = output_tables,
    ForCSMapControl = for_cs_map_control,
    MapOutputInterval = 1,
    SpinUp = spin_up,
    AvailableLightBiomass = avail_light_biomass,
    LightEstablishmentTable = light_est,
    SpeciesParameters = species_params,
    DOMPools = dom_pools,
    EcoSppDOMParameters = ecosppdom_params,
    ForCSProportions = forcs_props,
    ANPPTimeSeries = anpp_timeseries,
    MaxBiomassTimeSeries = maxb_timeseries,
    EstablishProbabilities = est_prob,
    RootDynamics = root_dynamics
  )

  ext_forcs$write()

  testthat::expect_true(all(file.exists(file.path(tmp_pth, ext_forcs$files))))

  contents <- readLines(file.path(tmp_pth, ext_forcs$files[1]))
  testthat::expect_true(any(grepl("^LandisData\\s+\"ForC Succession\"", contents)))
  testthat::expect_true(any(grepl("^SeedingAlgorithm\\s+WardSeedDispersal", contents)))
  testthat::expect_true(any(grepl("^ForCSClimateFile\\s+", contents)))
  testthat::expect_true(any(grepl("^ForCSMapControl", contents)))
  testthat::expect_true(any(grepl("^MapOutputInterval\\s+1", contents)))

  ## MapOutputInterval 0 turns ForCS maps off, and ForCS accepts it. The setter used to reject
  ## it, so a config asking for no maps could not be written at all. Exercise it through
  ## write() -- the path that failed -- not only the active binding, then restore the file.
  ext_forcs$MapOutputInterval <- 0
  ext_forcs$write()
  contents_nomaps <- readLines(file.path(tmp_pth, ext_forcs$files[1]))
  testthat::expect_true(any(grepl("^MapOutputInterval\\s+0\\s*$", contents_nomaps)))
  testthat::expect_error(ext_forcs$MapOutputInterval <- -1)
  ext_forcs$MapOutputInterval <- 1
  ext_forcs$write()
  testthat::expect_true(any(grepl("^SpinUp", contents)))
  testthat::expect_true(any(grepl("^SpeciesParameters", contents)))

  ## DOMPools: multi-word names must be wrapped in double-quotes (0.0.14)
  testthat::expect_true(any(grepl('"Very Fast Aboveground"', contents, fixed = TRUE)))
  testthat::expect_true(any(grepl('"Very Fast Belowground"', contents, fixed = TRUE)))
  testthat::expect_true(any(grepl('"Fast Aboveground"', contents, fixed = TRUE)))
  testthat::expect_true(any(grepl('"Stem Snag"', contents, fixed = TRUE)))

  ## ForCS v4 CSV keyword lines reference ForCS_-prefixed files (0.0.14)
  testthat::expect_true(any(grepl(
    '^EcoSppDOMParameters\\s+"ForCS_EcoSppDOMParameters\\.csv"',
    contents
  )))
  testthat::expect_true(any(grepl('^ANPPTimeSeries\\s+"ForCS_ANPPTimeSeries\\.csv"', contents)))
  testthat::expect_true(any(grepl(
    '^MaxBiomassTimeSeries\\s+"ForCS_MaxBiomassTimeSeries\\.csv"',
    contents
  )))
  testthat::expect_true(any(grepl(
    '^EstablishProbabilities\\s+"ForCS_EstablishProbabilities\\.csv"',
    contents
  )))

  ## ForCS_*.csv files are registered in ext_forcs$files (0.0.14)
  testthat::expect_true("ForCS_EcoSppDOMParameters.csv" %in% ext_forcs$files)
  testthat::expect_true("ForCS_ANPPTimeSeries.csv" %in% ext_forcs$files)
  testthat::expect_true("ForCS_MaxBiomassTimeSeries.csv" %in% ext_forcs$files)
  testthat::expect_true("ForCS_EstablishProbabilities.csv" %in% ext_forcs$files)

  withr::deferred_run()
})

testthat::test_that("ForCS can be written without a SnagFile", {
  tmp_pth <- withr::local_tempdir("test_ForCS_")

  clim_file <- prepClimateFile(
    df = tibble::tribble(
      ~year , ~ecoregion , ~avg_temp ,
          0 , "eco1"     ,         5
    ),
    path = tmp_pth,
    filename = "ForCS_climate.txt"
  )

  dm_file <- prepDisturbanceMatrixFile(
    DisturbFireTransferDOM = data.frame(
      intensity = 1,
      from_dom = 1,
      to_air = 0,
      to_dom = 0,
      to_fps = 0
    ),
    DisturbOtherTransferDOM = data.frame(
      disturb_type = "wind",
      from_dom = 8,
      to_air = 0,
      to_dom = 1,
      to_fps = 0
    ),
    DisturbFireTransferBiomass = data.frame(
      intensity = 1,
      from_biomass = 1,
      to_air = 0,
      to_fps = 0,
      to_dom = 1
    ),
    DisturbOtherTransferBiomass = data.frame(
      disturb_type = "wind",
      from_biomass = 1,
      to_air = 0,
      to_fps = 0,
      to_dom = 1
    ),
    path = tmp_pth,
    filename = "ForCS_DM.txt"
  )

  init_comm_files <- c(
    file.path(tmp_pth, "initial-communities.csv"),
    file.path(tmp_pth, "initial-communities.gis")
  )
  purrr::walk2(.x = rep("", length(init_comm_files)), .y = init_comm_files, .f = writeLines)

  ext_forcs <- ForCS$new(
    path = tmp_pth,
    Timestep = 1,
    SeedingAlgorithm = "WardSeedDispersal",
    ForCSClimateFile = clim_file,
    InitialCommunitiesFiles = init_comm_files,
    DisturbanceMatrixFile = dm_file,
    SnagFile = NULL,
    OutputTables = data.frame(Biomass = 1, DOM_Pools = 1, Fluxes = 1, Summary = 1),
    ForCSMapControl = data.frame(
      BiomassC = 1,
      SDOMC = 1,
      NBP = 1,
      NEP = 1,
      NPP = 1,
      RH = 1,
      ToFPS = 1
    ),
    MapOutputInterval = 1,
    SpinUp = data.frame(Flag = 1, BiomassSpinUpFlag = 1, Tolerance = 1.0, MaxIter = 20),
    AvailableLightBiomass = data.frame(
      Class = 1L:5L,
      eco1 = c(30, 35, 55, 80, 100),
      eco2 = c(30, 35, 55, 80, 100)
    ),
    LightEstablishmentTable = data.frame(
      class = 1L:5L,
      X0 = c(1, 0.5, 0, 0, 0),
      X1 = c(0, 1, 0.5, 0, 0),
      X2 = c(0, 0, 1, 0.5, 0),
      X3 = c(0, 0, 0.5, 1, 0.5),
      X4 = c(0, 0, 0, 0, 1),
      X5 = c(0, 0, 0, 0, 0.5)
    ),
    SpeciesParameters = data.frame(
      species = "pinubank",
      leaf_long = 3.0,
      mort_shp = 10,
      merch_min_age = 5,
      merch_a = 0.7546,
      merch_b = 0.983,
      prop_non_merch = 0.25,
      growth_shp = 0.9,
      shade_tol = 1L,
      fire_tol = 2L
    ),
    DOMPools = data.frame(
      id = 1:10,
      name = c(
        "Very Fast Aboveground",
        "Very Fast Belowground",
        "Fast Aboveground",
        "Fast Belowground",
        "Medium",
        "Slow Aboveground",
        "Slow Belowground",
        "Stem Snag",
        "Other Snag",
        "Extra pool"
      ),
      prop_to_atmosphere = c(0.815, rep(0.83, 9))
    ),
    EcoSppDOMParameters = data.frame(
      ecoregion = "eco1",
      species = "pinubank",
      dom_pool = 1:10,
      decay_rate = c(0.355, 0.5, 0.1435, 0.0374, 0.015, 0.0033, 0.0187, 0.07175, 0.07, 0),
      amt_t0 = c(1.49, 0.07, 158.48, 288.71, 1349.40, 1927.71, 851.21, 314.88, 45.53, 0),
      q10 = c(2.65, rep(2, 9))
    ),
    ForCSProportions = data.frame(
      BiomassFine = 0.5,
      BiomassCoarse = 0.5,
      AnnualSlowAGtoSlowBG = 0.006,
      AnnualStemSnagToMedium = 0.032,
      AnnualBranchSnagToFastAG = 0.1
    ),
    ANPPTimeSeries = data.frame(
      year = 0,
      ecoregion = "eco1",
      species = "pinubank",
      anpp = 648,
      anpp_std = 0.1
    ),
    MaxBiomassTimeSeries = data.frame(
      year = 0,
      ecoregion = "eco1",
      species = "pinubank",
      maxb = 15000
    ),
    EstablishProbabilities = data.frame(
      year = 0,
      ecoregion = "eco1",
      species = "pinubank",
      probability = 0.1
    ),
    RootDynamics = data.frame(
      ecoregion = "eco1",
      species = "pinubank",
      min_abio = 0,
      root_abio = 0.399,
      prop_fine_rt = 0.18,
      fr_turnover = 0.6,
      cr_turnover = 0.02
    )
  )

  testthat::expect_no_error(ext_forcs$write())

  contents <- readLines(file.path(tmp_pth, ext_forcs$files[1]))
  testthat::expect_false(any(grepl("^SnagFile", contents)))

  ## SpinupMortalityFraction: optional, written between DisturbanceMatrixFile and ForCSOutput
  ## (the order ForCS's InputParameterParser reads them in).
  testthat::expect_null(ext_forcs$SpinupMortalityFraction)
  testthat::expect_false(any(grepl("^SpinupMortalityFraction", contents)))
  testthat::expect_warning(
    ext_forcs$SpinupMortalityFraction <- 0.0025,
    "Mortality exceeds cohort biomass"
  )
  ext_forcs$write()
  contents_smf <- readLines(file.path(tmp_pth, ext_forcs$files[1]))
  i_smf <- grep("^SpinupMortalityFraction\\s+0\\.0025\\s*$", contents_smf)
  testthat::expect_length(i_smf, 1L)
  testthat::expect_gt(i_smf, grep("^DisturbanceMatrixFile", contents_smf))
  testthat::expect_lt(i_smf, grep("^ForCSOutput", contents_smf))
  testthat::expect_error(ext_forcs$SpinupMortalityFraction <- 1)
  testthat::expect_error(ext_forcs$SpinupMortalityFraction <- -0.1)
  testthat::expect_error(ext_forcs$SpinupMortalityFraction <- c(0.1, 0.2))
  testthat::expect_error(ext_forcs$SpinupMortalityFraction <- "0.1")

  ## SpinUpReturnIntervals / SpinUpLastDisturbanceMap: optional, between SpinUp and
  ## AvailableLightBiomass.
  ext_forcs$SpinupMortalityFraction <- NULL
  ext_forcs$write()
  base_contents <- readLines(file.path(tmp_pth, ext_forcs$files[1]))
  testthat::expect_false(any(grepl(
    "^SpinUpReturnIntervals|^SpinUpLastDisturbanceMap",
    base_contents
  )))

  ## only ForCS's integration/4.2.x builds read these
  withr::local_options(landisutils.forcs_return_interval_spinup = TRUE)
  file.create(file.path(tmp_pth, "ld.tif"))
  ri <- data.frame(
    Ecoregion = "eco1",
    ReturnInterval = 250L,
    CycleDisturbance = "fire 4",
    LastDisturbance = "harvest"
  )
  codes <- data.frame(Code = c(1L, 2L), LastDisturbance = c("harvest", "fire 4"))

  ## a map without a table errors
  ext_forcs$SpinUpLastDisturbanceMap <- file.path(tmp_pth, "ld.tif")
  testthat::expect_error(ext_forcs$write(), "SpinUpReturnIntervals")
  ext_forcs$SpinUpReturnIntervals <- ri
  testthat::expect_error(ext_forcs$write(), "SpinUpLastDisturbanceCodes")
  ext_forcs$SpinUpLastDisturbanceCodes <- codes
  ext_forcs$write()
  contents_ld <- readLines(file.path(tmp_pth, ext_forcs$files[1]))
  i_su <- grep("^SpinUp\\s*$", contents_ld)
  i_ri <- grep("^SpinUpReturnIntervals\\s*$", contents_ld)
  i_map <- grep("^SpinUpLastDisturbanceMap\\s+ld\\.tif\\s*$", contents_ld)
  i_alb <- grep("^AvailableLightBiomass", contents_ld)
  testthat::expect_length(c(i_su, i_ri, i_map, i_alb), 4L)
  testthat::expect_true(i_su < i_ri && i_ri < i_map && i_map < i_alb)
  testthat::expect_true("ld.tif" %in% ext_forcs$files)

  ## unsetting restores the previous output exactly
  ext_forcs$SpinUpLastDisturbanceMap <- NULL
  ext_forcs$SpinUpLastDisturbanceCodes <- NULL
  ext_forcs$SpinUpReturnIntervals <- NULL
  ext_forcs$write()
  testthat::expect_identical(readLines(file.path(tmp_pth, ext_forcs$files[1])), base_contents)

  ## the fixed-name logs ForCS writes at the scenario root, whatever the configuration
  testthat::expect_identical(
    ext_forcs$output_files,
    c(
      "log_BiomassC.csv",
      "log_Flux.csv",
      "log_FluxBio.csv",
      "log_FluxDOM.csv",
      "log_Pools.csv",
      "log_Summary.csv"
    )
  )
  testthat::expect_error(ext_forcs$output_files <- "x.csv", "read-only")

  withr::deferred_run()
})

## ---- insertSpinUpReturnIntervals / insertSpinUpLastDisturbanceMap ------------------------------

testthat::test_that("insertSpinUpReturnIntervals writes the table ForCS reads", {
  ri <- data.frame(
    Ecoregion = "eco1",
    ReturnInterval = 250L,
    CycleDisturbance = "fire 4",
    LastDisturbance = "harvest"
  )
  lines <- as.character(insertSpinUpReturnIntervals(ri))
  testthat::expect_identical(lines[1], "SpinUpReturnIntervals")
  testthat::expect_length(grep("^\\s*eco1\\s+250\\s+fire 4\\s+harvest\\s*$", lines), 1L)

  bad <- function(...) {
    insertSpinUpReturnIntervals(utils::modifyList(ri, list(...)))
  }
  testthat::expect_error(bad(CycleDisturbance = "fire 6"))
  testthat::expect_error(bad(CycleDisturbance = "fire"))
  testthat::expect_error(bad(LastDisturbance = ""))
  testthat::expect_error(bad(LastDisturbance = "land use"))
  testthat::expect_error(bad(ReturnInterval = 0L))
  testthat::expect_error(insertSpinUpReturnIntervals(rbind(ri, ri)))
  testthat::expect_no_error(bad(CycleDisturbance = "fire 1", LastDisturbance = "wind"))
})

testthat::test_that("insertSpinUpLastDisturbanceMap writes the map and its codes", {
  codes <- data.frame(Code = c(1L, 2L), LastDisturbance = c("harvest", "fire 4"))
  lines <- as.character(insertSpinUpLastDisturbanceMap("ld.tif", codes))
  testthat::expect_identical(lines[1], "SpinUpLastDisturbanceMap  ld.tif")
  testthat::expect_length(grep("^\\s*1\\s+harvest\\s*$", lines), 1L)
  testthat::expect_length(grep("^\\s*2\\s+fire 4\\s*$", lines), 1L)

  codes0 <- codes
  codes0$Code[1] <- 0L
  testthat::expect_error(insertSpinUpLastDisturbanceMap("ld.tif", codes0))
  codes_dup <- codes
  codes_dup$Code[2] <- 1L
  testthat::expect_error(insertSpinUpLastDisturbanceMap("ld.tif", codes_dup))
  codes_bad <- codes
  codes_bad$LastDisturbance[1] <- "fire 7"
  testthat::expect_error(insertSpinUpLastDisturbanceMap("ld.tif", codes_bad))
})

## ---- insertAvailableLightBiomass ----------------------------------------------------------------

testthat::test_that("insertAvailableLightBiomass handles a single ecoregion", {
  ## Regression: `apply(df[, -1], 2, ...)` collapsed to a vector with one
  ## ecoregion and died with "dim(X) must have a positive length".
  out <- insertAvailableLightBiomass(data.frame(Class = 1L:5L, eco1 = c(15, 35, 55, 80, 100)))

  testthat::expect_type(out, "character")
  testthat::expect_true(any(grepl("^AvailableLightBiomass$", out)))
  testthat::expect_true(any(grepl("15%", out)))
})

testthat::test_that("insertAvailableLightBiomass header lists ecoregions only", {
  ## LANDIS-II parses the row after the comment block as the ecoregion list, so
  ## the shade-class column must stay unlabelled or the run aborts with
  ## "Class is not an ecoregion name".
  out <- insertAvailableLightBiomass(data.frame(Class = 1L:2L, eco1 = c(15, 35), eco2 = c(15, 35)))
  header <- out[[which(grepl("Class   Ecoregions", out)) + 1L]]

  testthat::expect_false(grepl("Class", header))
  testthat::expect_match(header, "eco1")
  testthat::expect_match(header, "eco2")
})

testthat::test_that("insertAvailableLightBiomass keeps values already carrying a percent sign", {
  out <- insertAvailableLightBiomass(data.frame(Class = 1L:2L, eco1 = c("15%", "35%")))
  testthat::expect_false(any(grepl("%%", out)))
})

testthat::test_that("insertOutputTables writes every output each timestep by default", {
  out <- as.character(insertOutputTables())

  testthat::expect_identical(out[[1L]], "ForCSOutput")
  testthat::expect_identical(out[[5L]], "    1        1        1        1")
  every <- data.frame(Biomass = 1, DOM_Pools = 1, Fluxes = 1, Summary = 1)
  testthat::expect_identical(out, as.character(insertOutputTables(every)))
})

## ---- input checks -------------------------------------------------------------------------------
##
## NOTE: the rules come from Extension-ForCS-Succession@ca3d760 (the commit in the release image),
## src/utility/InputParameterParser.cs, InputParameters.cs, InputDMParser.cs, InputSnagParser.cs and
## InputClimateParser.cs; values follow the v8 test scenario cited at the top of this file.

## Valid ForCS arguments for one species (pinubank) on one ecoregion (eco1), with the climate,
## disturbance-matrix and initial-communities files written to `dir`.
.forcs_args <- function(dir) {
  init <- file.path(dir, c("initial-communities.csv", "initial-communities.gis"))
  purrr::walk(init, \(f) writeLines("", f))
  list(
    path = dir,
    Timestep = 1,
    ForCSClimateFile = prepClimateFile(
      data.frame(year = 0, ecoregion = "eco1", avg_temp = 5),
      path = dir
    ),
    InitialCommunitiesFiles = init,
    DisturbanceMatrixFile = prepDisturbanceMatrixFile(
      DisturbFireTransferDOM = data.frame(intensity = 1, from = 1, air = 0.5, dom = 0, fps = 0),
      DisturbOtherTransferDOM = data.frame(type = "wind", from = 8, air = 0, dom = 1, fps = 0),
      DisturbFireTransferBiomass = data.frame(intensity = 1, from = 1, air = 0, fps = 0, dom = 1),
      DisturbOtherTransferBiomass = data.frame(type = "wind", from = 1, air = 0, fps = 0, dom = 1),
      path = dir
    ),
    OutputTables = data.frame(Biomass = 1, DOM_Pools = 1, Fluxes = 1, Summary = 1),
    ForCSMapControl = data.frame(
      BiomassC = 1,
      SDOMC = 1,
      NBP = 1,
      NEP = 1,
      NPP = 1,
      RH = 1,
      ToFPS = 1
    ),
    MapOutputInterval = 1,
    SpinUp = data.frame(Flag = 1, BiomassSpinUpFlag = 1, Tolerance = 1.0, MaxIter = 20),
    AvailableLightBiomass = data.frame(Class = 1L:5L, eco1 = c(30, 35, 55, 80, 100)),
    LightEstablishmentTable = data.frame(
      class = 1L:5L,
      X0 = c(1, 0.5, 0, 0, 0),
      X1 = c(0, 1, 0.5, 0, 0),
      X2 = c(0, 0, 1, 0.5, 0),
      X3 = c(0, 0, 0.5, 1, 0.5),
      X4 = c(0, 0, 0, 0, 1),
      X5 = c(0, 0, 0, 0, 0.5)
    ),
    SpeciesParameters = data.frame(
      species = "pinubank",
      leaf_long = 3.0,
      mort_shp = 10,
      merch_min_age = 5,
      merch_a = 0.7546,
      merch_b = 0.983,
      prop_non_merch = 0.25,
      growth_shp = 0.9,
      shade_tol = 1L,
      fire_tol = 2L
    ),
    DOMPools = data.frame(
      id = 1:10,
      name = c(
        "Very Fast Aboveground",
        "Very Fast Belowground",
        "Fast Aboveground",
        "Fast Belowground",
        "Medium",
        "Slow Aboveground",
        "Slow Belowground",
        "Stem Snag",
        "Other Snag",
        "Extra pool"
      ),
      prop_to_atmosphere = c(0.815, rep(0.83, 9))
    ),
    EcoSppDOMParameters = data.frame(
      ecoregion = "eco1",
      species = "pinubank",
      dom_pool = 1:10,
      decay_rate = c(0.355, 0.5, 0.1435, 0.0374, 0.015, 0.0033, 0.0187, 0.07175, 0.07, 0),
      amt_t0 = c(1.49, 0.07, 158.48, 288.71, 1349.40, 1927.71, 851.21, 314.88, 45.53, 0),
      q10 = c(2.65, rep(2, 9))
    ),
    ForCSProportions = data.frame(
      BiomassFine = 0.5,
      BiomassCoarse = 0.5,
      AnnualSlowAGtoSlowBG = 0.006,
      AnnualStemSnagToMedium = 0.032,
      AnnualBranchSnagToFastAG = 0.1
    ),
    ANPPTimeSeries = data.frame(
      year = 0,
      ecoregion = "eco1",
      species = "pinubank",
      anpp = 648,
      anpp_std = 0.1
    ),
    MaxBiomassTimeSeries = data.frame(
      year = 0,
      ecoregion = "eco1",
      species = "pinubank",
      maxb = 15000
    ),
    EstablishProbabilities = data.frame(
      year = 0,
      ecoregion = "eco1",
      species = "pinubank",
      probability = 0.1
    ),
    RootDynamics = data.frame(
      ecoregion = "eco1",
      species = "pinubank",
      min_abio = 0,
      root_abio = 0.399,
      prop_fine_rt = 0.18,
      fr_turnover = 0.6,
      cr_turnover = 0.02
    )
  )
}

## ForCS$new() with `.forcs_args()`, some of them replaced.
.forcs <- function(dir, ...) {
  args <- .forcs_args(dir)
  args[names(list(...))] <- list(...) ## not modifyList(), which merges data.frames by column
  do.call(ForCS$new, args)
}

testthat::test_that("ForCS tables write each number on its own, as ForCS reads them", {
  ## apply() over a data.frame formats a whole column at once (as.matrix): a tiny value turns the
  ## column scientific (5e+00, 1e-05), and an integer field rejects 1e+05
  dir <- withr::local_tempdir("test_ForCS_")
  f <- prepClimateFile(
    data.frame(year = c(0, 100000), ecoregion = "eco1", avg_temp = c(5, 0.00001)),
    path = dir
  )
  lines <- trimws(readLines(f))
  testthat::expect_contains(lines, c("0  eco1  5", "100000  eco1  0.00001"))
})

testthat::test_that("ForCS refuses the return-interval spin-up unless the build reads it", {
  ## SpinUp is followed by ReadName(AvailableLightBiomass) (InputParameterParser.cs:256-275): only
  ## ForCS's integration/4.2.x builds read SpinUpReturnIntervals
  dir <- withr::local_tempdir("test_ForCS_")
  ri <- data.frame(
    Ecoregion = "eco1",
    ReturnInterval = 250L,
    CycleDisturbance = "fire 4",
    LastDisturbance = "harvest"
  )
  ext <- .forcs(dir, SpinUpReturnIntervals = ri)
  testthat::expect_error(ext$write(), "landisutils.forcs_return_interval_spinup", fixed = TRUE)
  withr::local_options(landisutils.forcs_return_interval_spinup = TRUE)
  testthat::expect_no_error(ext$write())
})

testthat::test_that("ForCS checks its scalar inputs and the files it loads", {
  dir <- withr::local_tempdir("test_ForCS_")
  ext <- .forcs(dir)

  ## at most 0.5 (InputParameters.cs:209-210); above 0, a cohort whose age mortality has reached
  ## its biomass stops the spin-up (CohortBiomass.cs:119-120, 198-206)
  testthat::expect_error(ext$SpinupMortalityFraction <- 0.6, "from 0 to 0.5")
  testthat::expect_warning(ext$SpinupMortalityFraction <- 0.5, "Mortality exceeds cohort biomass")
  testthat::expect_no_warning(ext$SpinupMortalityFraction <- 0)

  testthat::expect_error(ext$InitialCommunitiesFiles <- "ic.csv", "2 file paths")
  testthat::expect_error(ext$InitialCommunitiesFiles <- c("ic.csv", NA), "2 file paths")

  ## loaded at start-up (PlugIn.cs:49-58)
  ext$write()
  fs::file_delete(file.path(dir, ext$DisturbanceMatrixFile))
  testthat::expect_error(ext$write(), "DisturbanceMatrixFile")
})

testthat::test_that("ForCS checks its one-row tables", {
  dir <- withr::local_tempdir("test_ForCS_")
  ext <- .forcs(dir)

  ## each interval at least 1 (InputParameters.cs:426-461)
  testthat::expect_error(
    ext$OutputTables <- data.frame(Biomass = 0, DOM_Pools = 1, Fluxes = 1, Summary = 1),
    "intervals must be whole numbers of 1 or more: Biomass"
  )
  testthat::expect_error(ext$OutputTables <- data.frame(Biomass = 1, Fluxes = 1), "4 columns")
  testthat::expect_error(
    ext$OutputTables <- data.frame(Biomass = 1:2, DOM_Pools = 1, Fluxes = 1, Summary = 1),
    "needs 1 row; got 2"
  )
  testthat::expect_error(
    ext$SpinUp <- data.frame(Flag = 1, BiomassSpinUpFlag = 1, Tolerance = 1, MaxIter = 1:2),
    "SpinUp table needs 1 row; got 2"
  )
  ## each at least 0 (InputParameters.cs:978-1048)
  testthat::expect_error(
    ext$ForCSMapControl <- data.frame(a = 1, b = 1, c = 0.5, d = 1, e = 1, f = -1, g = 1),
    "whole numbers of 0 or more: NBP \\(0.5\\), RH \\(-1\\)"
  )
  ## tolerance 0-100, iterations at least 1 (InputParameters.cs:476-502)
  testthat::expect_error(
    ext$SpinUp <- data.frame(Flag = 2, BiomassSpinUpFlag = 1, Tolerance = 101, MaxIter = 0),
    "flags must be 0 or 1: SpinUpFlag \\(2\\)"
  )
  testthat::expect_error(
    ext$SpinUp <- data.frame(Flag = 1, BiomassSpinUpFlag = 1, Tolerance = 101, MaxIter = 0),
    "MaxIterations must be a whole number of 1 or more"
  )
})

testthat::test_that("ForCS checks the light tables", {
  dir <- withr::local_tempdir("test_ForCS_")
  ext <- .forcs(dir)

  ## 5 shade classes in order, each value a Percentage (InputParameterParser.cs:281-298), and above
  ## 0, or the first cohort stops the run (PlugIn.cs:428-433)
  alb <- data.frame(Class = 1L:5L, eco1 = c(30, 35, 55, 80, 100))
  testthat::expect_error(ext$AvailableLightBiomass <- alb[1:4, ], "5 rows")
  testthat::expect_error(
    ext$AvailableLightBiomass <- transform(alb, eco1 = c(0, 35, 55, NA, 101)),
    "values must be above 0% and at most 100%: class 1 eco1 \\(0\\), class 4 eco1 \\(NA\\)"
  )
  testthat::expect_error(
    ext$AvailableLightBiomass <- data.frame(Class = 1:5, a = 1, a = 2, check.names = FALSE),
    "ecoregion named twice: a"
  )
  testthat::expect_no_error(ext$AvailableLightBiomass <- transform(alb, eco1 = paste0(eco1, "%")))

  ## shade classes 1 to 5, 6 probabilities each (InputParameterParser.cs:331-363)
  le <- .forcs_args(dir)$LightEstablishmentTable
  testthat::expect_error(ext$LightEstablishmentTable <- le[1:4, ], "5 rows")
  le$X2[[3]] <- 1.5
  testthat::expect_error(ext$LightEstablishmentTable <- le, "from 0 to 1: class 3 light 2")
})

testthat::test_that("ForCS checks species parameters and DOM pools", {
  dir <- withr::local_tempdir("test_ForCS_")
  ext <- .forcs(dir)
  sp <- .forcs_args(dir)$SpeciesParameters

  ## InputParameters.cs:532-578, 706-714
  testthat::expect_error(ext$SpeciesParameters <- sp[1:9], "10 columns")
  testthat::expect_error(
    ext$SpeciesParameters <- transform(sp, leaf_long = 0.5, shade_tol = 6L, merch_min_age = 2.5),
    paste0(
      "LeafLong must be a number from 0.9 to 5: pinubank \\(0.5\\).*",
      "MerchMinAge must be a whole number of 0 or more: pinubank \\(2.5\\).*",
      "ShadeTolerance must be a whole number from 0 to 5: pinubank \\(6\\)"
    )
  )
  testthat::expect_error(ext$SpeciesParameters <- rbind(sp, sp), "species listed twice: pinubank")

  ## 10 pools with IDs 1 to 10 in order, PropAir 0 to 1 (InputParameterParser.cs:458-472)
  dp <- .forcs_args(dir)$DOMPools
  testthat::expect_error(ext$DOMPools <- dp[1:9, ], "10 rows")
  dp$prop_to_atmosphere[[2]] <- 1.2
  dp$id[[3]] <- 4
  testthat::expect_error(
    ext$DOMPools <- dp,
    "IDs must be 1 to 10 in order.*PropAir must be a number from 0 to 1: 2 \\(1.2\\)"
  )
})

testthat::test_that("ForCS CSV tables are matched by name when every ForCS name is given", {
  dir <- withr::local_tempdir("test_ForCS_")
  esd <- .forcs_args(dir)$EcoSppDOMParameters
  named <- stats::setNames(
    esd,
    c("Ecoregion", "Species", "DOMPool", "DecayRate", "AmountT0", "Q10")
  )
  ext <- .forcs(dir, EcoSppDOMParameters = named[c(6, 1, 3, 2, 5, 4)])
  ext$write()
  csv <- utils::read.csv(file.path(dir, "ForCS_EcoSppDOMParameters.csv"))
  testthat::expect_named(csv, names(named))
  testthat::expect_equal(csv$Q10, named$Q10)

  ## columns typed from their first 5 rows (CSVParser.cs:43-152): doubles with a decimal point
  raw <- readLines(file.path(dir, "ForCS_ANPPTimeSeries.csv"))
  testthat::expect_identical(raw[[2]], "0,eco1,pinubank,648.0,0.1")
})

testthat::test_that("ForCS checks the DOM and time-series CSV tables", {
  dir <- withr::local_tempdir("test_ForCS_")
  ext <- .forcs(dir)
  esd <- .forcs_args(dir)$EcoSppDOMParameters

  ## InputParameterParser.cs:486-507; InputParameters.cs:667-690
  bad <- esd
  bad$dom_pool[[1]] <- 11
  bad$decay_rate[[2]] <- 1.5
  bad$amt_t0[[3]] <- -1
  bad$q10[[4]] <- 0.5
  testthat::expect_error(
    ext$EcoSppDOMParameters <- bad,
    paste0(
      "DOMPool must be a whole number from 1 to 10: row 1 \\(11\\).*",
      "DecayRate must be a number from 0 to 1: row 2 \\(1.5\\).*",
      "AmountT0 must be a number of 0 or more: row 3 \\(-1\\).*",
      "Q10 must be a number from 1 to 5: row 4 \\(0.5\\)"
    )
  )
  testthat::expect_error(
    ext$EcoSppDOMParameters <- rbind(esd, esd[1, ]),
    "listed twice for one ecoregion, species and pool: eco1 pinubank 1"
  )
  ## a name that a numeric column would retype (01 -> 1) and a missing value (CSVParser.cs)
  testthat::expect_error(
    ext$EcoSppDOMParameters <- transform(esd, ecoregion = "01"),
    "names that LANDIS-II would read as numbers: 01"
  )
  testthat::expect_error(
    ext$EcoSppDOMParameters <- transform(esd, q10 = NA),
    "Q10 must be a number"
  )

  ## ANPP and MaxBiomass need Year 0 first (InputParameterParser.cs:558-583, 606-627); a repeated
  ## year replaces the earlier one (TimeInput.cs:91-97)
  anpp <- .forcs_args(dir)$ANPPTimeSeries
  testthat::expect_error(
    ext$ANPPTimeSeries <- rbind(anpp, transform(anpp, anpp = -1)),
    "ANPP must be a number of 0 or more: row 2 \\(-1\\).*listed twice for one year.*0 eco1 pinubank"
  )
  testthat::expect_error(
    ext$MaxBiomassTimeSeries <- transform(.forcs_args(dir)$MaxBiomassTimeSeries, year = 10),
    "no Year 0 row: eco1 pinubank"
  )
  ## Year 0 or later, Probability 0 to 1 (InputParameterParser.cs:647-662)
  testthat::expect_error(
    ext$EstablishProbabilities <- transform(
      .forcs_args(dir)$EstablishProbabilities,
      probability = 1.2
    ),
    "Probability must be a number from 0 to 1"
  )

  ## written sorted by year, so the first row is Year 0
  ext$ANPPTimeSeries <- rbind(transform(anpp, year = 10), anpp)
  ext$write()
  csv <- utils::read.csv(file.path(dir, "ForCS_ANPPTimeSeries.csv"))
  testthat::expect_equal(csv$Year, c(0, 10))
})

testthat::test_that("ForCS checks root dynamics", {
  dir <- withr::local_tempdir("test_ForCS_")
  ext <- .forcs(dir)
  rd <- .forcs_args(dir)$RootDynamics

  ## rates 0 to 1 (InputParameters.cs:741-770); at most 5 rows a pair, the first MinABio 0, then
  ## ascending (InputParameterParser.cs:678-710)
  testthat::expect_error(
    ext$RootDynamics <- transform(rd, prop_fine_rt = 1.5),
    "PropFine must be a number from 0 to 1"
  )
  testthat::expect_error(
    ext$RootDynamics <- transform(rd, min_abio = 100),
    "MinABio must start at 0 and rise for each ecoregion and species: eco1 pinubank \\(100\\)"
  )
  testthat::expect_error(
    ext$RootDynamics <- rbind(rd, transform(rd, min_abio = 5000), transform(rd, min_abio = 2000)),
    "start at 0 and rise.*eco1 pinubank \\(0, 5000, 2000\\)"
  )
  six <- do.call(rbind, lapply(0:5 * 1000, \(m) transform(rd, min_abio = m)))
  testthat::expect_error(ext$RootDynamics <- six, "more than 5 rows: eco1 pinubank \\(6\\)")
})

testthat::test_that("prepClimateFile checks the climate table", {
  dir <- withr::local_tempdir("test_ForCS_")
  ## Year 0 or later, whole (InputClimateParser.cs:67-94); a Year 0 row for every ecoregion
  ## (EcoregionData.cs:182-213)
  testthat::expect_error(
    prepClimateFile(
      data.frame(
        year = c(0, 2.5, -1, 5),
        ecoregion = c("eco1", "eco1", "eco2", "eco2"),
        t = c(5, 6, 1, NA)
      ),
      path = dir
    ),
    paste0(
      "Year must be a whole number of 0 or more: row 2 \\(2.5\\), row 3 \\(-1\\).*",
      "AvgT must be a number: row 4 \\(NA\\).*no Year 0 row: eco2"
    )
  )
})

testthat::test_that("prepDisturbanceMatrixFile checks the four transfer tables", {
  dir <- withr::local_tempdir("test_ForCS_")
  a <- .forcs_args(dir)
  dm <- function(...) {
    args <- list(
      DisturbFireTransferDOM = data.frame(intensity = 1, from = 1, air = 0.5, dom = 0, fps = 0),
      DisturbOtherTransferDOM = data.frame(type = "wind", from = 8, air = 0, dom = 1, fps = 0),
      DisturbFireTransferBiomass = data.frame(intensity = 1, from = 1, air = 0, fps = 0, dom = 1),
      DisturbOtherTransferBiomass = data.frame(type = "wind", from = 1, air = 0, fps = 0, dom = 1),
      path = dir
    )
    args[names(list(...))] <- list(...)
    do.call(prepDisturbanceMatrixFile, args)
  }
  ## intensities 1-5, DOM pools 1-10, biomass pools 1-6, proportions 0-1 (InputDMParser.cs:91-267;
  ## DisturbTransferFromPool.cs:115-203)
  testthat::expect_error(
    dm(DisturbFireTransferDOM = data.frame(intensity = 6, from = 11, air = 1.2, dom = 0, fps = 0)),
    paste0(
      "Intensity must be a whole number from 1 to 5: row 1 \\(6\\).*",
      "FromDOM must be a whole number from 1 to 10: row 1 \\(11\\).*",
      "ToAir must be a number from 0 to 1: row 1 \\(1.2\\)"
    )
  )
  testthat::expect_error(
    dm(
      DisturbOtherTransferBiomass = data.frame(type = "wind", from = 7, air = 0, fps = 0, dom = 1)
    ),
    "FromBiomass must be a whole number from 1 to 6: row 1 \\(7\\)"
  )
  ## ForCS only prints these (InputDMParser.cs:114-115, 173-174, 225-226, 283-284)
  testthat::expect_error(
    dm(
      DisturbOtherTransferDOM = data.frame(type = "wind", from = 8, air = 0.5, dom = 0.6, fps = 0)
    ),
    "DisturbOtherTransferDOM.*proportions must sum to 1 or less: row 1 \\(1.1\\)"
  )
  testthat::expect_error(
    dm(
      DisturbFireTransferBiomass = data.frame(intensity = 1, from = 1, air = 0, fps = 0, dom = 0.9)
    ),
    "DisturbFireTransferBiomass.*proportions must sum to 1: row 1 \\(0.9\\)"
  )
  ## whitespace-delimited, so a two-word name cannot be read (InputDMParser.cs:138-140)
  testthat::expect_error(
    dm(
      DisturbOtherTransferDOM = data.frame(type = "land use", from = 8, air = 0, dom = 1, fps = 0)
    ),
    "disturbance names must be one word: 'land use'"
  )
})

testthat::test_that("prepSnagFile checks the snag table", {
  dir <- withr::local_tempdir("test_ForCS_")
  ## ages 0-999 (InputSnagParser.cs:101-117); the cause is one of the types CheckDisturbanceType
  ## accepts, lowercase: it never matches "fire" and "land use" is two words (:130-146)
  testthat::expect_error(
    prepSnagFile(
      data.frame(sp = "pinubank", age = c(40, 1000), tsd = c(1, 2.5), cause = c("fire", "Wind")),
      path = dir
    ),
    paste0(
      "AgeAtDeath must be a whole number from 0 to 999: row 2 \\(1000\\).*",
      "TimeSinceDeath must be a whole number from 0 to 999: row 2 \\(2.5\\).*",
      "Cause must be harvest, wind, bda, drought or other: row 1 \\(fire\\), row 2 \\(Wind\\)"
    )
  )
  ## ForCS reads at most 20 (InputSnagParser.cs:84-85)
  testthat::expect_error(
    prepSnagFile(data.frame(sp = "pinubank", age = 1:21, tsd = 1, cause = "wind"), path = dir),
    "at most 20 rows; got 21"
  )
})
