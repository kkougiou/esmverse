test_that("crete_load_env() loads aligned current, four scenarios, and 250 m relief rasters", {
  skip_if_not_installed("terra")

  env_full <- crete_load_env(include_relief = TRUE)
  expect_type(env_full, "list")
  expect_named(env_full, c("current", "scenarios", "relief"))
  expect_s4_class(env_full$current, "SpatRaster")
  expect_s4_class(env_full$relief, "SpatRaster")

  expected_layers <- c("temp", "temp_warm", "prec", "aridity",
                       "slope", "northness", "soil_ph", "dist_road")
  expect_identical(names(env_full$current), expected_layers)
  expect_equal(terra::nlyr(env_full$current), 8L)

  expected_scens <- c("gcm1_ssp245", "gcm2_ssp245", "gcm1_ssp585", "gcm2_ssp585")
  expect_named(env_full$scenarios, expected_scens)
  for (sc in expected_scens) {
    r_sc <- env_full$scenarios[[sc]]
    expect_s4_class(r_sc, "SpatRaster")
    expect_identical(names(r_sc), expected_layers)
    expect_true(terra::compareGeom(env_full$current, r_sc, lyrs = TRUE, stopOnError = FALSE))
  }

  expect_identical(names(env_full$relief), "elevation")
  expect_equal(as.numeric(terra::res(env_full$relief)), c(250, 250))

  env_no_rel <- crete_load_env(include_relief = FALSE)
  expect_named(env_no_rel, c("current", "scenarios"))
  expect_null(env_no_rel$relief)

  expect_error(crete_load_env(include_relief = NA), "single logical")
})
