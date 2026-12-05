## The module's metadata is its public contract: a project using this module binds to these
## object names and classes. These are CHARACTERIZATION tests -- they pin today's contract
## so that a change to it has to be deliberate. When a change is intended, update this file
## in the same commit and bump the module version to match.

test_that("module metadata parses", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_type(md, "list")
  expect_identical(md$name, moduleName)
})

test_that("inputs are the expected names and classes", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  inputs <- stats::setNames(md$inputObjects$objectClass, md$inputObjects$objectName)
  expect_identical(
    inputs[order(names(inputs))],
    c(massAttacksStackFile = "RasterStack",
      rasterToMatch        = "RasterLayer",
      standAgeMap          = "RasterLayer",
      studyArea            = "SpatialPolygons")
  )
})

test_that("outputs are the expected names and classes", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  outputs <- stats::setNames(md$outputObjects$objectClass, md$outputObjects$objectName)
  expect_identical(
    outputs[order(names(outputs))],
    c(massAttacksStack = "RasterStack")
  )
})

test_that("parameters are the expected names", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_identical(
    sort(md$parameters$paramName),
    c(".maxMemory", ".plotInitialTime", ".plotInterval", ".saveInitialTime",
      ".saveInterval", ".tempdir", ".useCache", "endYear", "startYear",
      "stemsPerHaAvg")
  )
})

test_that("parameters have the expected classes and defaults", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  p <- md$parameters
  classes <- stats::setNames(vapply(p$paramClass, paste, "", collapse = "/"), p$paramName)
  expect_identical(
    classes[order(names(classes))],
    c(`.maxMemory` = "numeric",
      `.plotInitialTime` = "numeric",
      `.plotInterval` = "numeric",
      `.saveInitialTime` = "numeric",
      `.saveInterval` = "numeric",
      `.tempdir` = "character",
      `.useCache` = "logical",
      `endYear` = "numeric",
      `startYear` = "numeric",
      `stemsPerHaAvg` = "integer")
  )

  default <- function(name) p$default[[match(name, p$paramName)]]
  expect_identical(default(".maxMemory"), 1e+09)
  expect_true(is.na(default(".plotInitialTime")))
  expect_identical(default(".plotInterval"), 1)
  expect_true(is.na(default(".saveInitialTime")))
  expect_true(is.na(default(".saveInterval")))
  expect_null(default(".tempdir"))
  expect_identical(default(".useCache"), FALSE)
  expect_identical(as.vector(default("endYear")), 10)
  expect_identical(as.vector(default("startYear")), 0)
  expect_identical(default("stemsPerHaAvg"), 1125)
})
