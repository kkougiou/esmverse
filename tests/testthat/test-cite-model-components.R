test_that("conditional citation routing for varselect, AOA LPD, occurrences, dispersal engines, Humboldt, pseudo-absences, and NLMR", {
  # 1. esm_varselect: Dormann2013 + conditional usdm (Naimi2023usdm), FFS (Meyer2018), covsel (Adde2023), collinear (Benito2023)
  vs_vif <- structure(
    list(provenance = list(stage = "select_predictors", method = "vif_only",
                           cor_mixed = FALSE, preference_mode = "none")),
    class = "esm_varselect"
  )
  c_vif <- esmverse_cite(vs_vif, include_packages = FALSE)
  expect_setequal(c_vif$method_keys, c("Dormann2013", "Naimi2023usdm"))

  vs_ffs <- structure(
    list(provenance = list(stage = "select_predictors", method = "ffs",
                           cor_mixed = FALSE, preference_mode = "explicit")),
    class = "esm_varselect"
  )
  c_ffs <- esmverse_cite(vs_ffs, include_packages = FALSE)
  expect_setequal(c_ffs$method_keys, c("Dormann2013", "Meyer2018", "Benito2023"))

  vs_cov <- structure(
    list(provenance = list(stage = "select_predictors", method = "enet_rf_consensus",
                           cor_mixed = TRUE, preference_mode = "none")),
    class = "esm_varselect"
  )
  c_cov <- esmverse_cite(vs_cov, include_packages = FALSE)
  expect_setequal(c_cov$method_keys, c("Dormann2013", "Adde2023", "Benito2023"))

  # 2. esm_aoa: Schumacher2025 emitted strictly when compute_lpd = TRUE (or LPD present), never Meyer2022
  aoa_no <- structure(list(provenance = list(compute_lpd = FALSE)), class = "esm_aoa")
  expect_setequal(esmverse_cite(aoa_no, include_packages = FALSE)$method_keys, "Meyer2021")
  aoa_lpd <- structure(list(provenance = list(compute_lpd = TRUE)), class = "esm_aoa")
  expect_setequal(esmverse_cite(aoa_lpd, include_packages = FALSE)$method_keys, c("Meyer2021", "Schumacher2025"))

  # 3. esm_occurrences: Zizka2019 gated on use_coordinate_cleaner; AielloLammens2015 on spThin
  occ_plain <- structure(
    list(provenance = list(stage = "clean_occurrences", use_coordinate_cleaner = FALSE, thin_method = "fast_cpp")),
    class = "esm_occurrences"
  )
  expect_identical(esmverse_cite(occ_plain, include_packages = FALSE)$method_keys, character(0))

  occ_both <- structure(
    list(provenance = list(stage = "clean_occurrences", use_coordinate_cleaner = TRUE, thin_method = "spThin")),
    class = "esm_occurrences"
  )
  expect_setequal(esmverse_cite(occ_both, include_packages = FALSE)$method_keys, c("Zizka2019", "AielloLammens2015"))

  # 4. esm_dispersal_sim: engine-specific routing (migclim -> Engler2012, kissmig -> Nobis2014, megasdm -> Shipley2022)
  d_mc <- structure(list(metadata = list(engine = "radial_maturity")), class = "esm_dispersal_sim")
  d_km <- structure(list(metadata = list(engine = "moore_weighted")), class = "esm_dispersal_sim")
  d_ms <- structure(list(metadata = list(engine = "radial_suitability")), class = "esm_dispersal_sim")
  expect_setequal(esmverse_cite(d_mc, include_packages = FALSE)$method_keys, "Engler2012")
  expect_setequal(esmverse_cite(d_km, include_packages = FALSE)$method_keys, "Nobis2014")
  expect_setequal(esmverse_cite(d_ms, include_packages = FALSE)$method_keys, "Shipley2022")

  # 5. Humboldt Brown2019 for esm_niche_truncation & esm_niche_overlap when analogous_only != "all"
  nt_obj <- structure(list(), class = "esm_niche_truncation")
  expect_true("Brown2019" %in% esmverse_cite(nt_obj, include_packages = FALSE)$method_keys)
  no_all <- structure(list(provenance = list(analogous_only = "all")), class = "esm_niche_overlap")
  expect_false("Brown2019" %in% esmverse_cite(no_all, include_packages = FALSE)$method_keys)
  no_both <- structure(list(provenance = list(analogous_only = "both")), class = "esm_niche_overlap")
  expect_true("Brown2019" %in% esmverse_cite(no_both, include_packages = FALSE)$method_keys)

  # 6. Pseudo-absence method routing (Iturbide2015, DaRe2023, Varela2014, BarbetMassin2012)
  for (pair in list(c("geo_mahal_kmeans", "Iturbide2015"),
                    c("sre_env_grid", "DaRe2023"),
                    c("env_grid_balanced", "Varela2014"))) {
    ds_m <- structure(list(provenance = list(stage = "sample_pseudoabs", method = pair[1L])), class = "esm_dataset")
    ks <- esmverse_cite(ds_m, include_packages = FALSE)$method_keys
    expect_true(all(c("BarbetMassin2012", pair[2L]) %in% ks), info = pair[1L])
  }

  # 7. NLMR Sciaini2018 on neutral landscape generators (not variogram_match)
  nl_grf <- structure(list(provenance = list(type = "grf")), class = "null_landscape")
  nl_var <- structure(list(provenance = list(type = "variogram_match")), class = "null_landscape")
  expect_true("Sciaini2018" %in% esmverse_cite(nl_grf, include_packages = FALSE)$method_keys)
  expect_false("Sciaini2018" %in% esmverse_cite(nl_var, include_packages = FALSE)$method_keys)
})
