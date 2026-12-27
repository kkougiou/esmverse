test_that("ESM-verse v1.1.0 full end-to-end cross-package integration pipeline works cleanly", {
  # Every stage uses the same spatial fixture. The integration job requires both packages.
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  set.seed(2026110)

  # 1. Build projected EPSG:3035 environmental stack (numeric + categorical + DEM + LULC mask)
  r_tmpl <- terra::rast(nrows = 12, ncols = 12, xmin = 5300000, xmax = 5312000,
                        ymin = 1600000, ymax = 1612000, crs = "EPSG:3035")
  xy <- terra::crds(r_tmpl)
  v1 <- scale(xy[, 1])[, 1] + stats::rnorm(144, 0, 0.15)
  v2 <- scale(xy[, 2])[, 1] + stats::rnorm(144, 0, 0.15)
  v3 <- 0.5 * v1 - 0.4 * v2 + stats::rnorm(144, 0, 0.35)
  r_cur <- c(terra::setValues(r_tmpl, v1), terra::setValues(r_tmpl, v2), terra::setValues(r_tmpl, v3))
  names(r_cur) <- c("bio1", "bio12", "bio15")

  r_fut <- c(terra::setValues(r_tmpl, v1 + 2.0), terra::setValues(r_tmpl, v2 - 1.5), terra::setValues(r_tmpl, v3 + 0.5))
  names(r_fut) <- c("bio1", "bio12", "bio15")

  # Categorical substrate layer for mixed-type Gower Shape
  r_sub_cur <- terra::setValues(r_tmpl, factor(rep(c("limestone", "schist", "flysch"), length.out = 144)))
  names(r_sub_cur) <- "substrate"
  r_sub_fut <- terra::setValues(r_tmpl, factor(rep(c("schist", "limestone", "marble"), length.out = 144)))
  names(r_sub_fut) <- "substrate"

  r_dem  <- terra::setValues(r_tmpl, 400 + 1200 * (xy[, 2] - min(xy[, 2])) / diff(range(xy[, 2])))
  names(r_dem) <- "dem"
  r_lulc <- terra::setValues(r_tmpl, ifelse(seq_len(144) %% 11 == 0, 0.8, 0.0))
  names(r_lulc) <- "urban"

  # 2. Multi-species occurrences in WGS84 -> esm_clean_occurrences(crs_in = 4326) + esm_infer_target_absences()
  p_prob <- stats::plogis(1.4 * v1 + 1.1 * v2 - 0.6)
  p_idx  <- sample(seq_len(144), 24, prob = p_prob, replace = FALSE)
  bg_idx <- setdiff(seq_len(144), p_idx)[seq_len(32)]

  pts_3035 <- sf::st_as_sf(
    data.frame(
      species = c(rep("Focal_sp", length(p_idx)), rep("Comp_A", length(bg_idx)), rep("Comp_B", length(bg_idx))),
      x = c(xy[p_idx, 1], xy[bg_idx, 1], xy[bg_idx, 1]),
      y = c(xy[p_idx, 2], xy[bg_idx, 2], xy[bg_idx, 2])
    ),
    coords = c("x", "y"), crs = 3035L
  )
  pts_wgs <- sf::st_transform(pts_3035, 4326L)
  wgs_xy  <- sf::st_coordinates(pts_wgs)
  occ_df_wgs <- data.frame(
    species = pts_wgs$species,
    lon     = wgs_xy[, 1],
    lat     = wgs_xy[, 2],
    stringsAsFactors = FALSE
  )

  cl <- fastesm::esm_clean_occurrences(occ_df_wgs, r_cur, species = "species",
                                       min_occ = 5L, crs_in = 4326L)
  expect_true(all(c("Focal_sp", "Comp_A", "Comp_B") %in% cl$data$species))

  tga <- fastesm::esm_infer_target_absences(cl, r_cur, focal_species = "Focal_sp",
                                   min_other_species = 2L, min_dist_m = 1000, max_absences = 25L, seed = 7L)
  expect_identical(tga$provenance$absence_type, "inferred_target_group")
  expect_gt(nrow(tga$absences), 0L)

  # 3. Dataset, gradient_strat folds, multi-algorithm ESM fit, ensemble & evaluation
  focal_xy <- cl$data[cl$data$species == "Focal_sp", c("x", "y"), drop = FALSE]
  ds <- fastesm::esm_sample_pseudoabs(focal_xy, r_cur, method = "random",
                                      n_pa = 40L, n_replicates = 1L, seed = 42L)
  fl <- fastesm::esm_make_folds(ds, method = "gradient_strat", strat_var = "bio1", k = 3L, seed = 42L)
  expect_identical(fl$method_used, "gradient_strat")

  mf  <- fastesm::esm_fit_multi(ds, algorithms = c("glm", "rf"), folds = fl,
                                num_trees = 30L, cv_num_trees = 15L, seed = 42L)
  ens <- fastesm::esm_ensemble(mf, method = "weighted_mean", weighting = "somers_d")
  expect_warning(ev <- fastesm::esm_evaluate(ens, eval_design = "po"), "eval_design = 'po'")
  expect_true(is.finite(ev$metrics$AUC))
  expect_true(is.finite(ev$metrics$W_TPR_TNR))
  expect_true(is.finite(ev$metrics$CRPS_ens))
  expect_identical(ev$provenance$eval_design_resolved, "po")

  # 4. Universal clamping projection + non-analog eval strip + mixed-type Gower Shape
  pr <- fastesm::esm_project(ens, list(cur = r_cur, fut = r_fut), eval = ev,
                             baseline = "cur", clamp = "univariate", return_matrices = TRUE)
  expect_identical(pr$provenance$clamp, "univariate")

  es <- fastesm::esm_eval_strip(mf$fits$glm, vars = c("bio1", "bio12"),
                                transfer_env = r_fut, compare_clamp = TRUE,
                                show_density = TRUE, curve_type = "marginal")
  expect_s3_class(es, "esm_eval_strip")

  cal_mix  <- cbind(as.data.frame(terra::values(r_cur)), substrate = terra::values(r_sub_cur, dataframe = TRUE)[, 1])
  sh_gower <- fastesm::esm_calc_shape(cal_mix, c(r_fut, r_sub_fut), metric = "gower")
  expect_true(inherits(sh_gower, "SpatRaster"))
  expect_true(all(is.finite(terra::values(sh_gower, mat = FALSE))))

  # 5. MSDM LQ semi_binary + indicative AOH habitat masking
  r_suit <- terra::rast(r_tmpl)
  sv <- rep(NA_real_, 144)
  sv[pr$grid_meta$valid_cells] <- pr$suitability[, "cur"]
  terra::values(r_suit) <- sv
  names(r_suit) <- "suit"

  msdm <- fastesm::esm_restrict_projection(r_suit, focal_xy, method = "LQ",
                                       threshold = ev$thresholds$selected, output = "semi_binary")
  expect_s3_class(msdm, "esm_restricted_projection")

  expect_warning(
    aoh <- fastesm::esm_mask_habitat(msdm$raster, exclude_mask = r_lulc, max_cover = 0.25,
                                     dem = r_dem, elevation_range = c(500, 1550),
                                     threshold = ev$thresholds$selected, na_mask_action = "exclude"),
    "Declare `mask_type`. Using legacy exclusion above max_cover.", fixed = TRUE
  )
  expect_identical(aoh$summary$habitat_type, "indicative_projected_AOH_not_IUCN_AOO")
  expect_equal(aoh$summary$post_km2 + aoh$summary$removed_km2, aoh$summary$pre_km2, tolerance = 1e-12)

  # 6. Keeley resistance -> C++17 Circuit + Omniscape -> fastrelief publication map
  r_res <- fastcons::biodiv_suitability_to_resistance(r_suit, method = "keeley", c = 8, min_res = 1, max_res = 100)
  circ  <- fastcons::biodiv_connectivity(resistance = r_res, sources = focal_xy[1:3, , drop = FALSE],
                                         method = "circuit", tol = 1e-8, n_threads = 2L)
  expect_true(circ$circuit$all_converged)
  expect_lte(circ$circuit$max_kirchhoff_residual, 1e-8)

  omni <- fastcons::biodiv_connectivity(resistance = r_res, method = "omniscape",
                                        radius_cells = 3L, block_size = 3L,
                                        source_strength = r_suit, compute_null = TRUE,
                                        tol = 1e-8, n_threads = 2L)
  expect_true(omni$circuit$all_converged)
  expect_identical(names(omni$current), c("current", "flow_potential", "norm_current"))

  rel <- fastrelief::biodiv_relief(r_dem)
  mp  <- fastrelief::biodiv_map_connectivity(omni, layer = "norm_current", relief = rel)
  expect_s3_class(mp, "biodiv_map")
  expect_identical(mp$stretch, "log2_ratio")

  # 7. Self-contained esm_report (bundle, zero-Pandoc) + provenance-driven esmverse_cite
  rep_dir <- tempfile("esmverse_v110_int_")
  rep_obj <- fastesm::esm_report(
    out_dir = rep_dir, ensemble = ens, eval = ev, dataset = ds, folds = fl,
    projection = pr, eval_strip = es, habitat_mask = aoh, connectivity = omni,
    format = "bundle", use_pandoc = "never", write_xlsx = FALSE, dpi = 72L
  )
  expect_true(file.exists(rep_obj$html))
  expect_true(file.exists(rep_obj$r_script))
  expect_true(file.exists(rep_obj$replay_bundle))

  cites <- esmverse::esmverse_cite(ens, ev, pr, es, msdm, aoh, r_res, circ, omni, mp, rep_obj, format = "both")
  expect_true(all(c("bivrfexact", "fastesm", "fastcons", "fastrelief", "esmverse") %in% cites$packages))
  expect_true(all(c("Breiner2015", "Elith2005", "Pinilla2026", "Velazco2024", "Mendes2020",
                    "Brooks2019", "Keeley2016", "McRae2008", "Anantharaman2020",
                    "Landau2021", "Imhof1982", "Horn1981", "Wickham2016",
                    "Zurell2020") %in% cites$method_keys))
  expect_false(any(c("Crameri2020", "Merow2019") %in% cites$method_keys))
})
