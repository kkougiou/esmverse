# Citation routing for spatial and fitted forest objects
# Covers: GC-06 strictly using REAL producer objects (zero mocks!)

test_that("esmverse_cite() handles real fastnulls::null_landscape() SpatRaster & Higham2002 projection without crashing", {
  skip_if_not_installed("terra")

  r_tmpl <- terra::rast(nrows = 12, ncols = 12, xmin = 0, xmax = 12000, ymin = 0, ymax = 12000,
                        crs = "EPSG:32634")
  r_tmpl <- terra::setValues(r_tmpl, 1.0)

  # 1. Default n_rep = 1L, return_diagnostics = FALSE -> real S4 SpatRaster (previously crashed with [subset] invalid name(s)!)
  r_sim <- fastnulls::null_landscape(r_tmpl, type = "grf", range = 3000, seed = 101L)
  expect_true(inherits(r_sim, "SpatRaster"))
  c_grf <- esmverse_cite(r_sim)
  expect_s3_class(c_grf, "esmverse_citations")
  expect_true("fastnulls" %in% c_grf$packages)
  expect_true(all(c("Sciaini2018", "Wood1994", "Dietrich1997") %in% c_grf$method_keys))
  expect_false("Fourcade2018" %in% c_grf$method_keys)

  # 2. Real nearest_psd correlation projection triggers Higham2002 on BOTH default SpatRaster AND null_landscape!
  infeas_cor <- matrix(c(1.0, 0.9, 0.9,
                         0.9, 1.0, -0.9,
                         0.9, -0.9, 1.0), nrow = 3L, ncol = 3L)
  r_proj <- suppressWarnings(fastnulls::null_landscape(
    r_tmpl, type = "grf", n_layers = 3L, range = 3000,
    cor_matrix = infeas_cor, infeasible_action = "nearest_psd",
    return_diagnostics = FALSE, n_rep = 1L, seed = 102L
  ))
  expect_true(inherits(r_proj, "SpatRaster"))
  c_proj_r <- esmverse_cite(r_proj)
  expect_true("Higham2002" %in% c_proj_r$method_keys)

  s_proj <- suppressWarnings(fastnulls::null_landscape(
    r_tmpl, type = "grf", n_layers = 3L, range = 3000,
    cor_matrix = infeas_cor, infeasible_action = "nearest_psd",
    return_diagnostics = TRUE, n_rep = 1L, seed = 102L
  ))
  expect_s3_class(s_proj, "null_landscape")
  c_proj_s <- esmverse_cite(s_proj)
  expect_true("Higham2002" %in% c_proj_s$method_keys)
})

test_that("esmverse_cite() recognizes real bivrfexact S3 classes (biv_rf_compiled, biv_esm_bundle) and prediction outputs", {
  skip_if_not_installed("ranger")

  set.seed(8306L)
  df <- data.frame(
    y  = factor(sample(c("0", "1"), 60L, replace = TRUE)),
    x1 = stats::rnorm(60L),
    x2 = stats::rnorm(60L)
  )
  rf_fit <- ranger::ranger(y ~ x1 + x2, data = df, num.trees = 20L, probability = TRUE, seed = 1L)

  comp <- bivrfexact::compile_biv_rf(rf_fit)
  expect_s3_class(comp, "biv_rf_compiled")
  c_comp <- esmverse_cite(comp)
  expect_true("bivrfexact" %in% c_comp$packages)
  expect_true(all(c("Breiner2015", "Breiner2018", "Valavi2021", "Wright2017") %in% c_comp$method_keys))

  bundle <- bivrfexact::as_biv_esm_bundle(list(comp), weights = 1.0, positive_class = "1", compile = FALSE)
  expect_s3_class(bundle, "biv_esm_bundle")
  c_bun <- esmverse_cite(bundle)
  expect_true("bivrfexact" %in% c_bun$packages)
  expect_true(all(c("Breiner2015", "Breiner2018", "Valavi2021", "Wright2017") %in% c_bun$method_keys))

  pred_v <- bivrfexact::predict_biv_rf(comp, df[, c("x1", "x2")], positive_class = "1", return_stats = TRUE)
  c_pred <- esmverse_cite(pred_v)
  expect_true("bivrfexact" %in% c_pred$packages)
  expect_true(all(c("Breiner2015", "Breiner2018", "Valavi2021", "Wright2017") %in% c_pred$method_keys))
})
