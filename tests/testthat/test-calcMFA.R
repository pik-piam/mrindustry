writeSteelRoutes <- function(mfa, scenario = "SSP2", bof = 3e9, eafDri = 1e9, eafScrap = 2e9, maxScrapShare = 0.5) {
  writeSteel(mfa, scenario, bof, variable = "steel_production_bof")
  writeSteel(mfa, scenario, eafDri, variable = "steel_production_eaf_dri")
  writeSteel(mfa, scenario, eafScrap, variable = "steel_production_eaf_scrap")
  writeSteel(mfa, scenario, maxScrapShare, variable = "steel_max_scrap_share")
}

test_that("calcMFA adds up steel routes to primary and secondary production in Gt", {
  mfa <- withr::local_tempdir()
  writeSteelRoutes(mfa)

  x <- calcMFAFrom("steel_production", mfa)

  expect_setequal(magclass::getItems(x, dim = "pf"), c("ue_steel_primary", "ue_steel_secondary"))
  expect_true(all(x[, , "SSP2.ue_steel_primary"] == 4))
  expect_true(all(x[, , "SSP2.ue_steel_secondary"] == 2))
})

test_that("calcMFA weights the maximum secondary steel share by total production", {
  mfa <- withr::local_tempdir()
  writeSteelRoutes(mfa)

  x <- calcMFAFrom("steel_secondary_max_share", mfa, supplementary = TRUE)

  expect_equal(x$unit, "fraction")
  expect_true(all(x$x[, , "SSP2"] == 0.5))
  expect_true(all(x$weight[, , "SSP2"] == 6))
})

test_that("calcMFA stops if the maximum secondary steel share and production have different years", {
  mfa <- withr::local_tempdir()
  writeSteelRoutes(mfa)
  writeSteel(mfa, "SSP2", 0.5, variable = "steel_max_scrap_share", years = c(2000, 2005))

  expect_error(calcMFAFrom("steel_secondary_max_share", mfa), "different years")
})
