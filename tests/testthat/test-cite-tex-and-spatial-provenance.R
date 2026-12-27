test_that("plain-text citations preserve protected titles and decode TeX macros cleanly", {
  db <- esmverse:::.esmverse_read_bib_db(force = TRUE)
  txt_all <- vapply(db, esmverse:::.esmverse_format_text_entry, character(1L))

  # Zero stray braces, raw TeX accents, double-hyphen dashes, or '?.' artifacts across entire registry
  expect_false(any(grepl("[{}]", txt_all)),
               info = paste("Braces leaked in:", paste(names(txt_all)[grepl("[{}]", txt_all)], collapse = ", ")))
  expect_false(any(grepl("\\\\['`\"^~cv]", txt_all)),
               info = paste("TeX accents leaked in:", paste(names(txt_all)[grepl("\\\\['`\"^~cv]", txt_all)], collapse = ", ")))
  expect_false(any(grepl("--", txt_all, fixed = TRUE)),
               info = paste("Raw -- leaked in:", paste(names(txt_all)[grepl("--", txt_all, fixed = TRUE)], collapse = ", ")))
  expect_false(any(grepl("\\?\\.|!\\.", txt_all)),
               info = paste("Double punctuation leaked in:", paste(names(txt_all)[grepl("\\?\\.|!\\.", txt_all)], collapse = ", ")))

  # Specific protected title & author checks
  expect_true(grepl("KISSMig", txt_all[["Nobis2014"]], fixed = TRUE))
  expect_true(grepl("R to account", txt_all[["Nobis2014"]], fixed = TRUE))
  expect_true(grepl("M\u00e1rcia", txt_all[["Real2006"]], fixed = TRUE))
  expect_true(grepl("Barve", txt_all[["Barve2011"]], fixed = TRUE))
  expect_true(all(c("Barve2011", "Pagel1999", "Blomberg2003") %in% names(db)))
})

test_that("esmverse_cite() routes direct sf, hybrid, convex, unused-alpha, and fallback accessible areas accurately", {
  skip_if_not_installed("fastesm")
  skip_if_not_installed("sf")
  skip_if_not_installed("terra")

  r_m <- terra::rast(
    nrows = 40L, ncols = 40L,
    xmin = 400000, xmax = 440000, ymin = 3880000, ymax = 3920000,
    crs = "EPSG:2100"
  )
  terra::values(r_m) <- 1.0
  theta <- seq(0.25 * pi, 1.75 * pi, length.out = 20L)
  occ <- data.frame(
    x = c(420000 + 15000 * cos(theta), 420000 + 10000 * cos(theta)),
    y = c(3900000 + 15000 * sin(theta), 3900000 + 10000 * sin(theta))
  )

  # 1. Direct alpha_hull sf object (Burgman & Fox 2003 max-edge Delaunay pruning; excludes Edelsbrunner1983)
  m_ah <- fastesm::esm_accessible_area(occ, r_m, method = "alpha_hull", alpha = 1.5)
  c_ah <- esmverse_cite(m_ah)
  expect_true("fastesm" %in% c_ah$packages)
  expect_true("esm_accessible_area" %in% c_ah$methods_detected)
  expect_setequal(c_ah$method_keys, c("Barve2011", "Burgman2003"))

  # 2. Hybrid EOO with eoo_hull = "alpha" (direct & nested in pseudo-absences)
  m_hyb_a <- fastesm::esm_accessible_area(
    occ, r_m, method = "hybrid_eoo", eoo_hull = "alpha", alpha = 1.5,
    eoo_threshold_km2 = 100, broad_buffer_m = 2000
  )
  c_ha <- esmverse_cite(m_hyb_a, include_packages = FALSE)
  expect_setequal(c_ha$method_keys, c("Barve2011", "Burgman2003"))

  r_env <- c(r_m, r_m)
  names(r_env) <- c("v1", "v2")
  terra::values(r_env[[1L]]) <- seq_len(terra::ncell(r_m))
  terra::values(r_env[[2L]]) <- rev(seq_len(terra::ncell(r_m)))
  ds_ha <- fastesm::esm_sample_pseudoabs(occ, r_env, accessible_area = m_hyb_a,
                                         method = "random", n_pa = 30L, seed = 1L)
  c_ds_ha <- esmverse_cite(ds_ha, include_packages = FALSE)
  expect_true(all(c("BarbetMassin2012", "Barve2011", "Burgman2003") %in% c_ds_ha$method_keys))
  expect_false("Edelsbrunner1983" %in% c_ds_ha$method_keys)
  expect_false("Velazco2022" %in% c_ds_ha$method_keys)
  expect_false("Breiner2015" %in% c_ds_ha$method_keys)

  # 3. Convex & unused-alpha must NOT cite Burgman2003 or Edelsbrunner1983
  m_conv <- fastesm::esm_accessible_area(occ, r_m, method = "convex_hull_buffer", buffer_m = 2000, alpha = 1.5)
  c_conv <- esmverse_cite(m_conv, include_packages = FALSE)
  expect_setequal(c_conv$method_keys, "Barve2011")

  # 4. Non-alpha fallback (n < 3 -> few_points_point_buffer) must NOT cite Burgman2003/Edelsbrunner1983
  m_fb_pts <- fastesm::esm_accessible_area(occ[1:2, ], r_m, method = "alpha_hull", buffer_m = 2000)
  expect_identical(attr(m_fb_pts, "provenance")$fallback, "few_points_point_buffer")
  c_fb_pts <- esmverse_cite(m_fb_pts, include_packages = FALSE)
  expect_setequal(c_fb_pts$method_keys, "Barve2011")

  # 5. Relaxed alpha-hull threshold still keeps alpha-hull triangles -> cites Burgman2003 (not Edelsbrunner1983)
  m_fb_rel <- suppressWarnings(
    fastesm::esm_accessible_area(occ, r_m, method = "alpha_hull", alpha_m = 10, buffer_m = 1000)
  )
  expect_identical(attr(m_fb_rel, "provenance")$fallback, "relaxed_min_triangle")
  c_fb_rel <- esmverse_cite(m_fb_rel, include_packages = FALSE)
  expect_setequal(c_fb_rel$method_keys, c("Barve2011", "Burgman2003"))
})

test_that("selective pseudo-absence, phylo imputation CNFA/signal, and CANAPE Curveball citations", {
  # A36: random vs sre_env_kmeans / geo_excl_kmeans
  ds_rand <- structure(
    list(provenance = list(stage = "sample_pseudoabs", method = "random")),
    class = "esm_dataset"
  )
  attr(ds_rand, "esmverse_meta") <- list(schema = "esmverse_meta_v1", package = "fastesm", function_name = "esm_sample_pseudoabs")
  c_rand <- esmverse_cite(ds_rand, include_packages = FALSE)
  expect_setequal(c_rand$method_keys, "BarbetMassin2012")
  expect_false("Velazco2022" %in% c_rand$method_keys)
  expect_false("Breiner2015" %in% c_rand$method_keys)

  ds_sre <- structure(
    list(provenance = list(stage = "sample_pseudoabs", method = "sre_env_kmeans")),
    class = "esm_dataset"
  )
  attr(ds_sre, "esmverse_meta") <- list(schema = "esmverse_meta_v1", package = "fastesm", function_name = "esm_sample_pseudoabs")
  c_sre <- esmverse_cite(ds_sre, include_packages = FALSE)
  expect_setequal(c_sre$method_keys, c("BarbetMassin2012", "Senay2013", "Velazco2022"))

  ds_geo <- structure(
    list(provenance = list(stage = "sample_pseudoabs", method = "geo_excl_kmeans")),
    class = "esm_dataset"
  )
  attr(ds_geo, "esmverse_meta") <- list(schema = "esmverse_meta_v1", package = "fastesm", function_name = "esm_sample_pseudoabs")
  c_geo <- esmverse_cite(ds_geo, include_packages = FALSE)
  expect_setequal(c_geo$method_keys, c("BarbetMassin2012", "Velazco2022"))

  # A37: esm_phylo_impute_niche routes Rinnan2019 + Pagel1999 + Blomberg2003 when computed
  enp_full <- structure(
    list(
      cnfa_models = list(sp1 = list()),
      phylo_signal = data.frame(predictor = "bio1", lambda = 0.72, blomberg_K = 0.85)
    ),
    class = "esm_phylo_impute_niche"
  )
  c_enp_full <- esmverse_cite(enp_full, include_packages = FALSE)
  expect_setequal(c_enp_full$method_keys, c("Mondanaro2023", "Rinnan2019", "Pagel1999", "Blomberg2003"))

  # A38: biodiv_canape routes Strona2014 when Curveball / grouped Curveball null ran
  for (nm in c("curveball", "curveball_grouped")) {
    can_obj <- structure(list(metadata = list(null_model = nm)), class = "biodiv_canape")
    attr(can_obj, "esmverse_meta") <- list(
      schema = "esmverse_meta_v1", package = "fastbiodiv",
      function_name = "biodiv_canape", null_model = nm
    )
    c_can <- esmverse_cite(can_obj, include_packages = FALSE)
    expect_setequal(c_can$method_keys, c("Mishler2014", "Nitta2023", "Strona2014"))
  }
})
