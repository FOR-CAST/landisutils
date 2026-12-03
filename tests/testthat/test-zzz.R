## .onLoad() runs once, when the namespace loads, so by the time these tests run every option is
## already set. Calling it again with the options unset checks what it seeds.

.landisutils_options <- c(
  "landisutils.cache.path",
  "landisutils.landis.version",
  "landisutils.docker.console",
  "landisutils.docker.image",
  "landisutils.run.method"
)

.unset_options <- function(names) {
  stats::setNames(rep(list(NULL), length(names)), names)
}

test_that(".onLoad() sets every package option when none is set", {
  withr::local_options(.unset_options(.landisutils_options))
  for (o in .landisutils_options) {
    expect_null(getOption(o))
  }

  expect_null(.onLoad(libname = NULL, pkgname = "landisutils"))

  v <- .landis_version_default
  expect_identical(getOption("landisutils.cache.path"), tools::R_user_dir("landisutils", "cache"))
  expect_identical(getOption("landisutils.landis.version"), v)
  ## the console path and the image tag both follow the one core-generation constant
  expect_identical(
    getOption("landisutils.docker.console"),
    sprintf("/opt/landis-ii/Core-Model-v%d-LINUX/build/Release/Landis.Console.dll", v)
  )
  expect_identical(
    getOption("landisutils.docker.image"),
    sprintf("ghcr.io/landis-ii-foundation/landis-ii-v%d-release:main", v)
  )
  expect_identical(
    getOption("landisutils.run.method"),
    if (.Platform$OS.type == "windows") "local" else "docker"
  )
})

test_that(".onLoad() leaves an option the user already set alone", {
  withr::local_options(.unset_options(.landisutils_options))
  withr::local_options(
    landisutils.docker.image = "example.org/landis:pinned",
    landisutils.run.method = "local"
  )

  .onLoad(libname = NULL, pkgname = "landisutils")

  expect_identical(getOption("landisutils.docker.image"), "example.org/landis:pinned")
  expect_identical(getOption("landisutils.run.method"), "local")
  ## the unset ones are still seeded
  expect_identical(getOption("landisutils.landis.version"), .landis_version_default)
  expect_false(is.null(getOption("landisutils.docker.console")))
})

test_that("a preset cache path is kept rather than replaced by the default", {
  cache <- withr::local_tempdir("test_onload_cache_")
  withr::local_options(.unset_options(.landisutils_options))
  withr::local_options(landisutils.cache.path = cache)

  .onLoad(libname = NULL, pkgname = "landisutils")

  expect_identical(getOption("landisutils.cache.path"), cache)
})
