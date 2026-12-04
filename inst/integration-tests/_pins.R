## Shared upstream-source pins for the integration-test harness. Sourced
## by build_scenarios.R and install_landis_windows.R. Keep all upstream-pin
## constants here so bumping the snapshot upstream-source is one edit.
##
## Conventions:
##   * `*_REPO` is `owner/name` on github.com.
##   * `*_REF` is either a 40-char SHA or a branch/tag name. Prefer SHAs
##     for reproducibility (build_scenarios.R needs a stable tarball).
##   * Tests/extension-list YAMLs are fetched from raw.githubusercontent.com
##     at the pinned SHA.

## Tool-Docker-Apptainer is the source of truth for which extensions ship
## in each docker image (release vs UCL v2). Same SHA also pins the
## upstream test-input tarballs (tests/Test*/inputs/...).
TDA_REPO <- "LANDIS-II-Foundation/Tool-Docker-Apptainer"
TDA_REF <- "84741b53e29fc7108da5c77f87e163249744c789" ## 2026-12-04
## Bumped from 043b43e (2026-08-03) to the commit both images below were built from. The UCLv2 list
## gains Base BDA and Linear Wind, and its PnET-Succession moves to 6.1.3; the release list gains
## SOSIEL Harvest.

## The docker images the scenarios run in, pinned by digest. Each image records the
## Tool-Docker-Apptainer commit it was built from in its `org.opencontainers.image.revision` label,
## and both must record `TDA_REF`: the extension lists fetched at `TDA_REF` decide which scenarios
## run in which image. CI fails when they disagree and warns when `:main` has moved past the pinned
## digest. Bump all three together; the digest is the one printed by
##   docker buildx imagetools inspect ghcr.io/landis-ii-foundation/<image>:main
LANDIS_IMAGE_RELEASE <- "ghcr.io/landis-ii-foundation/landis-ii-v8-release@sha256:588f801bc6e76edaf1476cde03fb359ef767e997272f9b7809572db9328f7719"
LANDIS_IMAGE_UCLV2 <- "ghcr.io/landis-ii-foundation/landis-ii-v8-uclv2-release@sha256:7695c94f5551f1cd6594ae20963fabfe7011bd21855abcc160b65bb6388760fc"

## 043b43e was bumped from 6a546fb (2026-04-29). Two things moved with it:
##   * The UCLv2 list grows from 16 extensions to 20, gaining PnET-Succession,
##     Output-Biomass-PnET, Dynamic-Fire-System and Dynamic-Biomass-Fuels.
##   * `tests/TestNECN_UCLv2_AllExtension` is gone. Upstream stopped duplicating a whole test
##     directory per cohort generation and now keeps one set of inputs plus an extra scenario file
##     (`TestPnET_AllExtension/scenario_UCLv2.txt`). Nothing here consumed upstream's scenario.txt --
##     `build_scenarios.R` generates its own -- so the NECN builders simply repoint at
##     `tests/TestNECN_AllExtension/inputs`, whose file list is identical to the retired directory's.

## ForCS lives outside Tool-Docker-Apptainer; pinned to the same commit
## that the landis-ii-v8-release docker image references.
FORCS_REPO <- "LANDIS-II-Foundation/Extension-ForCS-Succession"
FORCS_REF <- "b761895100a7b30174dd78523d57cc63c592c887" ## 2026-05

## PnET-Succession's v8 example (deploy/examples/biomass-Pnet-succession-example-v8) supplies the
## species parameters of the `pnet_test_cells` scenario.
PNET_REPO <- "LANDIS-II-Foundation/Extension-PnET-Succession"
PNET_REF <- "a1b02ac0f28bd1843584fa7f16512e76b26295f8" ## 2026-11-19

## Core console Windows installer. WiX-built MSI checked into master of
## Core-Model-v8. Used by install_landis_windows.R.
CORE_MSI_REPO <- "LANDIS-II-Foundation/Core-Model-v8"
CORE_MSI_REF <- "master"
CORE_MSI_PATH <- "deploy/installer/en-us/LANDIS-II-8.0-setup64.msi"
CORE_MSI_URL <- sprintf(
  "https://github.com/%s/raw/%s/%s",
  CORE_MSI_REPO,
  CORE_MSI_REF,
  CORE_MSI_PATH
)
