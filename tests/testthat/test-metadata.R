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
    c(targetCRS = "character")
  )
})

test_that("outputs are the expected names and classes", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  outputs <- stats::setNames(md$outputObjects$objectClass, md$outputObjects$objectName)
  expect_identical(
    outputs[order(names(outputs))],
    c(absk                   = "sf",
      fireSenseForestedLCC   = "integer",
      flammableRTM           = "RasterLayer",
      LCC                    = "RasterLayer",
      missingLCCgroup        = "character",
      nonflammableLCC        = "integer",
      nonForestLCCGroups     = "list",
      nontreeClasses         = "integer",
      nonTreePixels          = "integer",
      rasterToMatch          = "RasterLayer",
      rasterToMatchLarge     = "RasterLayer",
      rasterToMatchReporting = "RasterLayer",
      speciesTable           = "data.table",
      sppColorVect           = "character",
      sppEquiv               = "data.table",
      sppEquivCol            = "character",
      standAgeMap            = "RasterLayer",
      standAgeMap2001        = "RasterLayer",
      standAgeMap2011        = "RasterLayer",
      studyArea              = "SpatialPolygonsDataFrame",
      studyAreaLarge         = "SpatialPolygonsDataFrame",
      studyAreaPSP           = "SpatialPolygonsDataFrame",
      studyAreaReporting     = "SpatialPolygons")
  )
})

test_that("parameters are the expected names", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_identical(
    sort(md$parameters$paramName),
    c(".plotInitialTime", ".plotInterval", ".plots", ".saveInitialTime",
      ".saveInterval", ".useCache", "bufferDist", "ecoregions4studyArea",
      "studyAreaName")
  )
})

test_that("parameters have the expected classes and defaults", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  p <- md$parameters
  classes <- stats::setNames(vapply(p$paramClass, paste, "", collapse = "/"), p$paramName)
  expect_identical(
    classes[order(names(classes))],
    c(`.plotInitialTime` = "numeric",
      `.plotInterval` = "numeric",
      `.plots` = "character",
      `.saveInitialTime` = "numeric",
      `.saveInterval` = "numeric",
      `.useCache` = "logical",
      `bufferDist` = "numeric",
      `ecoregions4studyArea` = "integer",
      `studyAreaName` = "character")
  )

  default <- function(name) p$default[[match(name, p$paramName)]]
  expect_true(is.na(default(".plotInitialTime")))
  expect_true(is.na(default(".plotInterval")))
  expect_identical(default(".plots"), c("screen", "png"))
  expect_true(is.na(default(".saveInitialTime")))
  expect_true(is.na(default(".saveInterval")))
  expect_identical(default(".useCache"), FALSE)
  expect_identical(default("bufferDist"), 20000)
  expect_identical(default("ecoregions4studyArea"), c(112, 120, 122, 124, 126))
  expect_identical(default("studyAreaName"), "ABSK_9.2")
})
