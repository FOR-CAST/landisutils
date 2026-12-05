## NOTE: reference values from the LANDIS-II PnET-Succession v6.0 user guide (Jan 21 2026),
## deploy/docs/LANDIS-II PnET-Succession v6.0 User Guide Jan21 2026.pdf (master a1b02ac):
## <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/blob/master/deploy/docs/LANDIS-II%20PnET-Succession%20v6.0%20User%20Guide%20Jan21%202026.pdf>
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
