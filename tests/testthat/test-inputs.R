test_that("init's inputs are declared, so a cached init is not reused when they change", {
  ## 2026-12-17: rasterToMatch was not declared, so MPB "B" (Kevan's grid plus 25 km per side)
  ## got the 100 x 100 rasterToMatch of an earlier run from the init cache instead of its own 200 x 200
  ins <- SpaDES.core::moduleInputs("LandR_MPB_studyArea", dirname(normalizePath(test_path("..", ".."))))
  expect_true(all(c("rasterToMatch", "studyAreaLRG") %in% ins$objectName))
})
