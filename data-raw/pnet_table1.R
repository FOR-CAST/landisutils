## Table 1 of the LANDIS-II PnET-Succession v6.0 user guide (Jan 21 2026), section 18,
## "Appendix. Calibration tips." (dated August 8, 2023), pp. 74-75: starting values for
## calibration by shade-tolerance class and leaf type.
## <https://github.com/LANDIS-II-Foundation/Extension-PnET-Succession/blob/a1b02ac/deploy/docs/LANDIS-II%20PnET-Succession%20v6.0%20User%20Guide%20Jan21%202026.pdf>
##
## Two FracFol cells are misprinted. "0.014/0.055-" (somewhat tolerant) is read as
## 0.014/0.055 and "0.017-0.065" (somewhat intolerant) as 0.017/0.065 (deciduous/conifer):
## every other cell uses a slash, and the conifer column then runs 0.05 to 0.07 in steps
## of 0.005.
##
## lai_max is printed as an upper limit ("<5.0" etc.). MaxFracFol ("start by setting this
## equal to FracFol") and CFracBiomass (no firm values) are left out.
##
## Run from the package root when the table changes; not part of the package build.

pnet_table1 <- tibble::tribble(
  ~shade , ~shade_class          , ~leaf       , ~HalfSat , ~FolN , ~SLWmax , ~FracFol , ~FracBelowG , ~EstRad , ~BFolResp , ~lai_max , ~wood_age14 ,
  5L     , "Tolerant"            , "deciduous" , 150      , 2.2   ,      70 , 0.014    , 0.37        , 0.976   , 0.090     , 5.0      ,         235 ,
  5L     , "Tolerant"            , "conifer"   , 150      , 1.1   ,     150 , 0.050    , 0.37        , 0.976   , 0.090     , 5.0      ,         235 ,
  4L     , "Somewhat tolerant"   , "deciduous" , 181      , 2.4   ,      75 , 0.014    , 0.35        , 0.954   , 0.095     , 4.5      ,         360 ,
  4L     , "Somewhat tolerant"   , "conifer"   , 181      , 1.3   ,     175 , 0.055    , 0.35        , 0.954   , 0.095     , 4.5      ,         360 ,
  3L     , "Intermediate"        , "deciduous" , 212.5    , 2.6   ,      80 , 0.015    , 0.33        , 0.928   , 0.100     , 3.5      ,         440 ,
  3L     , "Intermediate"        , "conifer"   , 212.5    , 1.5   ,     200 , 0.060    , 0.33        , 0.928   , 0.100     , 3.5      ,         440 ,
  2L     , "Somewhat intolerant" , "deciduous" , 244      , 2.8   ,      85 , 0.017    , 0.31        , 0.900   , 0.105     , 2.8      ,         560 ,
  2L     , "Somewhat intolerant" , "conifer"   , 244      , 1.7   ,     225 , 0.065    , 0.31        , 0.900   , 0.105     , 2.8      ,         560 ,
  1L     , "Intolerant"          , "deciduous" , 275      , 2.9   ,      90 , 0.018    , 0.29        , 0.870   , 0.110     , 2.5      ,         670 ,
  1L     , "Intolerant"          , "conifer"   , 275      , 1.9   ,     250 , 0.070    , 0.29        , 0.870   , 0.110     , 2.5      ,         670
)

usethis::use_data(pnet_table1, overwrite = TRUE)
