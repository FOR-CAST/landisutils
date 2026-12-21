## NOTE: reference values from the LANDIS-II PnET-Succession v6.0 user guide (Jan 21 2026),
## deploy/docs/LANDIS-II PnET-Succession v6.0 User Guide Jan21 2026.pdf (master a1b02ac):
## <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/blob/a1b02ac/deploy/docs/LANDIS-II%20PnET-Succession%20v6.0%20User%20Guide%20Jan21%202026.pdf>
## - appendix "Calibration tips", Table 1, pp. 74-75 (starting values by shade class);
## - appendix steps 5-7, p. 72, and sections 8.13-8.18, pp. 44-45 (H1-H4, PsnAgeRed, PsnT*).
## The age-related decline is fAge = max(0, 1 - (Age / Longevity)^PsnAgeRed), from
## Library-PnET-Cohort src/Cohort.cs:294 (main b45008f):
## <https://github.com/LANDIS-II-Foundation/Library-PnET-Cohort/blob/b45008f/src/Cohort.cs#L294>
## The senescence rule (decline at the typical age, death at the maximum age) follows
## Clement Hardy's PnET-Succession calibration tool, calibrate_senescence() in
## calibrationJupyterBook/StartingCalibrationTest/functionsForCalibration.py (commit 3eb0b2c):
## <https://github.com/Klemet/PnET-Succession_Calibration_Tool>

testthat::test_that("pnet_table1 transcribes Table 1 of the PnET guide", {
  t1 <- pnet_table1

  testthat::expect_identical(t1$shade, rep(5:1, each = 2L))
  testthat::expect_identical(t1$leaf, rep(c("deciduous", "conifer"), 5L))
  testthat::expect_equal(t1$FracFol[t1$leaf == "deciduous"], c(0.014, 0.014, 0.015, 0.017, 0.018))
  testthat::expect_equal(t1$FracFol[t1$leaf == "conifer"], c(0.05, 0.055, 0.06, 0.065, 0.07))

  mid <- t1[t1$shade == 3L, ]
  testthat::expect_equal(mid$HalfSat, c(212.5, 212.5))
  testthat::expect_equal(mid$FolN, c(2.6, 1.5))
  testthat::expect_equal(mid$SLWmax, c(80, 200))
  testthat::expect_equal(mid$FracBelowG, c(0.33, 0.33))
  testthat::expect_equal(mid$EstRad, c(0.928, 0.928))
  testthat::expect_equal(mid$BFolResp, c(0.1, 0.1))
  testthat::expect_equal(mid$lai_max, c(3.5, 3.5))
  testthat::expect_equal(mid$wood_age14, c(440, 440))
})

testthat::test_that("pnet_starting_params looks up Table 1 by shade class and leaf type", {
  p <- pnet_starting_params(c("Pice_mar", "Popu_tre"), c(2L, 1L), c("conifer", "deciduous"))

  testthat::expect_s3_class(p, "tbl_df")
  testthat::expect_named(
    p,
    c(
      "SpeciesCode",
      "HalfSat",
      "FolN",
      "SLWmax",
      "FracFol",
      "MaxFracFol",
      "FracBelowG",
      "EstRad",
      "BFolResp"
    )
  )
  testthat::expect_identical(p$SpeciesCode, c("Pice_mar", "Popu_tre"))
  testthat::expect_equal(p$FolN, c(1.7, 2.9))
  testthat::expect_equal(p$SLWmax, c(225, 90))
  testthat::expect_equal(p$FracFol, c(0.065, 0.018))
  testthat::expect_equal(p$HalfSat, c(244, 275))
  testthat::expect_equal(p$BFolResp, c(0.105, 0.11))
  testthat::expect_identical(p$MaxFracFol, p$FracFol)

  ## leaf type is matched ignoring case; shade may be a whole-number double
  p2 <- pnet_starting_params("Pice_mar", 2, "Conifer")
  testthat::expect_equal(p2$FolN, 1.7)
})

testthat::test_that("pnet_starting_params sets H1-H4 from a caller's water class table", {
  wt <- data.frame(
    class = c("tol", "intol"),
    H1 = c(-0.75, 0),
    H2 = c(3, 4),
    H3 = c(150, 105),
    H4 = c(160, 145)
  )
  p <- pnet_starting_params(
    c("Pice_mar", "Popu_tre"),
    c(2L, 1L),
    c("conifer", "deciduous"),
    water_class = c("intol", "tol"),
    water_table = wt
  )
  testthat::expect_identical(names(p)[10:13], c("H1", "H2", "H3", "H4"))
  testthat::expect_equal(p$H1, c(0, -0.75))
  testthat::expect_equal(p$H4, c(145, 160))

  p34 <- pnet_starting_params(
    c("Pice_mar", "Popu_tre"),
    c(2L, 1L),
    c("conifer", "deciduous"),
    water_class = c("intol", "tol"),
    water_table = wt[c("class", "H3", "H4")]
  )
  testthat::expect_identical(names(p34)[10:11], c("H3", "H4"))
  testthat::expect_length(p34, 11L)
})

testthat::test_that("pnet_starting_params rejects bad shade, leaf and species inputs", {
  for (s in list(2.5, 0, 6, NA)) {
    testthat::expect_error(
      pnet_starting_params("Pice_mar", s, "conifer"),
      "whole number from 1.*Pice_mar"
    )
  }
  testthat::expect_error(
    pnet_starting_params("Pice_mar", 2L, "evergreen"),
    "deciduous.*conifer"
  )
  testthat::expect_error(
    pnet_starting_params(c("Pice_mar", "Pice_mar"), c(2L, 2L), c("conifer", "conifer")),
    "Pice_mar"
  )
  testthat::expect_error(pnet_starting_params(NA_character_, 2L, "conifer"), "species")
  testthat::expect_error(
    pnet_starting_params(c("Pice_mar", "Popu_tre"), 2L, c("conifer", "deciduous")),
    "length"
  )
})

testthat::test_that("pnet_starting_params rejects incomplete water inputs", {
  wt <- data.frame(class = c("tol", "intol"), H1 = c(-0.75, 0), H2 = c(3, 4))
  sp <- c("Pice_mar", "Popu_tre")
  shade <- c(2L, 1L)
  leaf <- c("conifer", "deciduous")

  testthat::expect_error(
    pnet_starting_params(sp, shade, leaf, water_class = c("intol", "tol")),
    "water_table"
  )
  testthat::expect_error(pnet_starting_params(sp, shade, leaf, water_table = wt), "water_class")
  testthat::expect_error(
    pnet_starting_params(sp, shade, leaf, water_class = c("intol", "wet"), water_table = wt),
    "wet"
  )
  testthat::expect_error(
    pnet_starting_params(
      sp,
      shade,
      leaf,
      water_class = c("intol", "tol"),
      water_table = rbind(wt, wt[1, ])
    ),
    "duplicated.*tol"
  )
  testthat::expect_error(
    pnet_starting_params(sp, shade, leaf, water_class = c("intol", "tol"), water_table = wt[-1]),
    "class"
  )
  testthat::expect_error(
    pnet_starting_params(
      sp,
      shade,
      leaf,
      water_class = c("intol", "tol"),
      water_table = cbind(wt, H5 = 1)
    ),
    "H5"
  )
  testthat::expect_error(
    pnet_starting_params(sp, shade, leaf, water_class = c("intol", "tol"), water_table = wt[1]),
    "none of the columns"
  )
  ## a partial table is checked against the extension's defaults for the missing columns
  ## (H1 0, H2 3.64, H3 150, H4 150): H3 = 2 falls below the default H2
  testthat::expect_error(
    pnet_starting_params(
      sp,
      shade,
      leaf,
      water_class = c("dry", "dry"),
      water_table = data.frame(class = "dry", H3 = 2, H4 = 160)
    ),
    "dry.*H2 3.64.*H3 2"
  )
  testthat::expect_error(
    pnet_starting_params(
      sp,
      shade,
      leaf,
      water_class = c("dry", "dry"),
      water_table = data.frame(class = "dry", H3 = 160)
    ),
    "dry.*H3 160.*H4 150"
  )
  bad <- wt
  bad$H2[bad$class == "intol"] <- -1
  testthat::expect_error(
    pnet_starting_params(sp, shade, leaf, water_class = c("intol", "tol"), water_table = bad),
    "intol"
  )
  bad <- wt
  bad$H1[1] <- NA
  testthat::expect_error(
    pnet_starting_params(sp, shade, leaf, water_class = c("intol", "tol"), water_table = bad),
    "H1"
  )
})

testthat::test_that("pnet_starting_targets gives Table 1 LAI and wood targets", {
  tg <- pnet_starting_targets(c("Pice_mar", "Abie_bal"), c(2L, 5L))

  testthat::expect_s3_class(tg, "tbl_df")
  testthat::expect_named(tg, c("SpeciesCode", "lai_max", "wood_age14"))
  testthat::expect_equal(tg$lai_max, c(2.8, 5))
  testthat::expect_equal(tg$wood_age14, c(560, 235))
  testthat::expect_error(pnet_starting_targets("Pice_mar", 2.5), "whole number from 1.*Pice_mar")
})

testthat::test_that("pnet_temperature_params applies the guide's range-edge rules", {
  tp <- pnet_temperature_params(c("a", "b"), c(10, 6), c(22, 20), c(26, 24))

  testthat::expect_s3_class(tp, "tbl_df")
  testthat::expect_named(tp, c("SpeciesCode", "PsnTMin", "PsnTOpt", "PsnTMax"))
  testthat::expect_identical(tp$SpeciesCode, c("a", "b"))
  testthat::expect_equal(tp$PsnTMin, c(2.5, 1.5))
  testthat::expect_equal(tp$PsnTOpt, c(20.5, 18.5))
  testthat::expect_equal(tp$PsnTMax, c(30, 28))

  tp0 <- pnet_temperature_params("a", 10, 22, 26, opt_offset = 0, max_offset = 2)
  testthat::expect_equal(tp0$PsnTOpt, 22)
  testthat::expect_equal(tp0$PsnTMax, 28)

  testthat::expect_equal(pnet_temperature_params("a", -4, 22, 26)$PsnTMin, -1)
})

testthat::test_that("pnet_temperature_params rejects an inverted temperature order", {
  testthat::expect_error(
    pnet_temperature_params("Pice_mar", 80, 21, 30),
    "PsnTOpt must be greater than PsnTMin.*Pice_mar \\(PsnTMin 20, PsnTOpt 19.5, PsnTMax 34\\)"
  )
  testthat::expect_error(
    pnet_temperature_params("Pice_mar", 8, 30, 20),
    "PsnTMax must be greater than PsnTOpt.*Pice_mar \\(PsnTMin 2, PsnTOpt 28.5, PsnTMax 24\\)"
  )
  testthat::expect_error(pnet_temperature_params("a", NA, 21, 30), "tday_april_north")
  testthat::expect_error(pnet_temperature_params(c("a", "b"), 8, c(21, 20), c(30, 28)), "length")
  testthat::expect_error(pnet_temperature_params("a", 8, 21, 30, opt_offset = NA), "opt_offset")
  testthat::expect_error(
    pnet_temperature_params("a", 8, 21, 30, opt_offset = c(1, 2)),
    "single number"
  )
})

testthat::test_that("pnet_senescence_start places decline and death at the typical and maximum ages", {
  s <- pnet_senescence_start(c("a", "b"), c(100, 80), c(200, 120))

  testthat::expect_s3_class(s, "tbl_df")
  testthat::expect_named(s, c("SpeciesCode", "PsnAgeRed", "Longevity"))
  testthat::expect_equal(s$PsnAgeRed, c(2, 3.419023), tolerance = 1e-6)
  testthat::expect_identical(s$Longevity, c(316L, 157L))
  ## fAge = 1 - (Age / Longevity)^PsnAgeRed is 0.9 at the typical age, 0.6 at the maximum
  testthat::expect_equal(1 - (c(100, 200) / 316)^2, c(0.9, 0.6), tolerance = 1e-3)
})

testthat::test_that("pnet_senescence_start uses a common PsnAgeRed", {
  s <- pnet_senescence_start(c("a", "b"), c(100, 80), psn_age_red = 3)

  testthat::expect_equal(s$PsnAgeRed, c(3, 3))
  testthat::expect_identical(s$Longevity, c(215L, 172L))
})

testthat::test_that("pnet_senescence_start rejects impossible ages", {
  testthat::expect_error(
    pnet_senescence_start("Pice_mar", 100, 100),
    "max_age.*greater.*Pice_mar \\(100, 100\\)"
  )
  testthat::expect_error(
    pnet_senescence_start("Pice_mar", 100, 90),
    "max_age.*greater.*Pice_mar \\(100, 90\\)"
  )
  testthat::expect_error(pnet_senescence_start("a", 0, 100), "typical_age")
  testthat::expect_error(pnet_senescence_start("a", NA, 100), "typical_age")
  testthat::expect_error(pnet_senescence_start("a", 100, 200, psn_age_red = 2), "one of")
  testthat::expect_error(pnet_senescence_start("a", 100), "one of")
  testthat::expect_error(pnet_senescence_start("a", 100, psn_age_red = 0), "psn_age_red")
  testthat::expect_error(pnet_senescence_start("a", 100, psn_age_red = c(2, 3)), "psn_age_red")
  testthat::expect_error(pnet_senescence_start(c("a", "b"), 100, c(200, 150)), "length")
})

testthat::test_that("pnet_senescence_start rejects a Longevity beyond the integer range", {
  testthat::expect_error(
    pnet_senescence_start(c("Pice_mar", "Popu_tre"), c(100, 80), psn_age_red = 0.01),
    "Longevity.*Pice_mar.*Popu_tre"
  )
})

testthat::test_that("starting values write to a PnET species file and read back unchanged", {
  sp <- c("Pice_mar", "Popu_tre")
  wt <- data.frame(class = c("wet", "dry"), H1 = c(-0.75, 0), H2 = c(3, 4), H4 = c(160, 155))
  p <- cbind(
    pnet_starting_params(sp, c(2L, 1L), c("conifer", "deciduous"), c("dry", "wet"), wt),
    pnet_temperature_params(sp, c(4, 6), c(18, 20), c(24, 26))[-1],
    pnet_senescence_start(sp, c(150, 80), c(250, 120))["PsnAgeRed"]
  )
  f <- prepPnETSpeciesParameters(p, withr::local_tempdir())
  tab <- read_pnet_parameters(f)$table

  testthat::expect_identical(tab[[1]], sp)
  testthat::expect_equal(as.data.frame(tab[-1]), p[-1], ignore_attr = TRUE)
})
