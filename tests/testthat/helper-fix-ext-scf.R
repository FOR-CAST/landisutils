## A SocialClimateFire with every field write() requires, its input files created empty under
## `path`, so a test can write it and pass only the fields it is about in `...`. Values are
## placeholders, not a calibrated parameter set.
.scf_writable <- function(path, ...) {
  inputs <- file.path(
    path,
    c(
      "spp.csv",
      "acc-ign.tif",
      "ltg-ign.tif",
      "rx-ign.tif",
      "acc-supp.tif",
      "ltg-supp.tif",
      "rx-supp.tif",
      "slope.tif",
      "azimuth.tif",
      "clay.tif",
      "suppression.csv"
    )
  )
  for (f in inputs) {
    writeLines("", f)
  }

  SocialClimateFire$new(
    path = path,
    Timestep = 1,
    Species_CSV_File = inputs[[1L]],
    AccidentalIgnitionsMap = inputs[[2L]],
    LightningIgnitionsMap = inputs[[3L]],
    RxIgnitionsMap = inputs[[4L]],
    AccidentalSuppressionMap = inputs[[5L]],
    LightningSuppressionMap = inputs[[6L]],
    RxSuppressionMap = inputs[[7L]],
    GroundSlopeMap = inputs[[8L]],
    UphillSlopeAzimuthMap = inputs[[9L]],
    ClayMap = inputs[[10L]],
    LightningIgnitionsCoeffs = c(-8.5, 0.03),
    AccidentalIgnitionsCoeffs = c(-8.5, 0.03),
    IgnitionDistribution = "Poisson", ## so no binomial coefficients, which only ZIP reads
    MaximumFineFuels = 500,
    MaximumRxWindSpeed = 80,
    MaximumRxFireIntensity = 1,
    NumberRxAnnualFires = 0,
    NumberRxDailyFires = 1,
    FirstDayRxFires = 2,
    LastDayRxFires = 300,
    TargetRxSize = 40,
    MaximumSpreadAreaCoeffs = c(10, -2.5, -2.5),
    SpreadProbabilityCoeffs = c(-1.79, 0.06, -0.915, 0.0126),
    SiteMortalityCoeffs = c(0.0059, 0.0005, -0.00001, -0.00022, -0.0000005, 0, 0),
    CohortMortalityCoeffs = c(-0.703, -0.9908, 0.009),
    LadderFuelMaxAge = 40,
    LadderFuelSpeciesList = "PinuJeff",
    SuppressionMaxWindSpeed = 100,
    Suppression_CSV_File = inputs[[11L]],
    DeadWoodTable = data.frame(Species = "PinuJeff", Age = 22L),
    ...
  )
}

## The Core8 Example_Suppression_Input.csv, with its `Mapcode` spelling: the parser reads the
## columns by name, ignoring case (InputParameterParser.cs:480-501).
.core8_suppression <- function() {
  data.frame(
    IgnitionType = rep(c("Accidental", "Lightning", "Rx"), each = 3L),
    Mapcode = rep(1:3, 3L),
    Suppress_Category_0 = rep(c(10, 30, 95), 3L),
    FWI_Break_1 = 20,
    Suppress_Category_1 = rep(c(20, 95, 95), 3L),
    FWI_Break_2 = 30,
    Suppress_Category_2 = rep(c(0, 10, 75), 3L)
  )
}

## The Core8 DeadWoodTable.
.core8_dead_wood <- function() {
  data.frame(
    Species = c("PinuJeff", "CaloDecu", "PinuCont", "PinuLamb", "AbieMagn", "AbieConc"),
    Age = c(22L, 33L, 38L, 27L, 28L, 29L)
  )
}
