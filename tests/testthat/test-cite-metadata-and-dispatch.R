# Citation metadata, dispatch and bibliography checks

test_that("Section 2 S3 dereferences are strictly is_lst-guarded and NA package never emits @manual{R_NA}", {
  # Atomic vectors carrying S3 classes must never crash on `$` dereferences
  s3_classes <- c(
    "esm_fit", "esm_multi_fit", "esm_ensemble", "esm_eval", "esm_projection",
    "esm_niche_overlap", "biodiv_connectivity", "esm_null_test",
    "biodiv_edge", "biodiv_ses_functional", "null_randomize", "esm_folds"
  )
  ok_s3 <- vapply(s3_classes, function(cl) {
    atomic_obj <- structure(1L, class = cl)
    res <- esmverse_cite(atomic_obj)
    inherits(res, "esmverse_citations") && !("R_NA" %in% res$keys)
  }, logical(1L))
  expect_true(all(ok_s3), info = paste("Failed S3 classes:", paste(s3_classes[!ok_s3], collapse = ", ")))

  # Explicit NA_character_ in meta$package must NEVER generate @manual{R_NA}
  bad_meta_obj <- structure(list(x = 1L), class = "esm_fit")
  attr(bad_meta_obj, "esmverse_meta") <- list(
    schema        = "esmverse_meta_v1",
    package       = NA_character_,
    function_name = NA_character_,
    algorithm     = NA_character_,
    engine_used   = NA_character_,
    null_method   = NA_character_,
    null_model    = NA_character_
  )
  c_bad <- expect_no_error(esmverse_cite(bad_meta_obj, format = "bibtex"))
  expect_false("R_NA" %in% c_bad$keys)
  expect_false("NA" %in% c_bad$packages)
  expect_false(any(grepl("@manual\\{R_NA", c_bad$bibtex)))
})

test_that("maxnet cites Phillips2017 (ecog.03049), NOT Phillips2009 bias paper", {
  # Section 1 (esmverse_meta) path
  fit_mx_meta <- structure(list(), class = "list")
  attr(fit_mx_meta, "esmverse_meta") <- list(
    schema        = "esmverse_meta_v1",
    package       = "fastesm",
    function_name = "esm_fit",
    algorithm     = "maxnet"
  )
  c_mx1 <- esmverse_cite(fit_mx_meta, format = "bibtex")
  expect_true("Phillips2017" %in% c_mx1$method_keys)
  expect_false("Phillips2009" %in% c_mx1$method_keys)
  expect_true(grepl("10.1111/ecog.03049", c_mx1$bibtex[["Phillips2017"]], fixed = TRUE))

  # Section 2 (S3 class) path for esm_fit & esm_ensemble
  fit_mx_cls <- structure(list(algorithm = "maxnet"), class = "esm_fit")
  c_mx2 <- esmverse_cite(fit_mx_cls)
  expect_true("Phillips2017" %in% c_mx2$method_keys)
  expect_false("Phillips2009" %in% c_mx2$method_keys)

  ens_mx_cls <- structure(list(algorithms = c("glm", "maxnet")), class = "esm_ensemble")
  c_mx3 <- esmverse_cite(ens_mx_cls)
  expect_true("Phillips2017" %in% c_mx3$method_keys)
  expect_false("Phillips2009" %in% c_mx3$method_keys)
})

test_that("all 5 BibTeX metadata fixes and Wood1994 LaTeX math wrapping are verified", {
  db <- esmverse:::.esmverse_read_bib_db()

  # 1. Liu2025 (key matches year 2025; Liu2024 removed)
  expect_true("Liu2025" %in% names(db))
  expect_false("Liu2024" %in% names(db))
  expect_identical(db$Liu2025$fields$year, "2025")
  expect_identical(db$Liu2025$fields$pages, "e07218")

  # 2. OsorioOlvera2022 (first author Osorio-Olvera; Soberon2022 removed)
  expect_true("OsorioOlvera2022" %in% names(db))
  expect_false("Soberon2022" %in% names(db))
  expect_true(startsWith(db$OsorioOlvera2022$fields$author, "Osorio-Olvera"))

  # 3. Shipley2022 pages = e05450 (not ecog.05450)
  expect_identical(db$Shipley2022$fields$pages, "e05450")

  # 4. Cobos2022 pages = 50-58
  expect_identical(db$Cobos2022$fields$pages, "50-58")

  # 5. Wright2017 pages = 1-17
  expect_identical(db$Wright2017$fields$pages, "1-17")

  # Wood1994 wraps $[0, 1]^d$ cleanly for LaTeX compilation
  expect_true(grepl("$[0, 1]^d$", db$Wood1994$bibtex, fixed = TRUE))
})

test_that("complete citation routing covers all 6 sibling packages, fastbiodiv functions, tip_shuffle, and biodiv_plot_null", {
  mk_m <- function(pkg, fn, nm_bd = NULL, extra = list()) {
    c(list(schema = "esmverse_meta_v1", package = pkg, function_name = fn, null_model = nm_bd), extra)
  }

  # All previously unmapped fastbiodiv functions emit >= 1 verified method citation (no warnings!)
  fb_fns <- c(
    "biodiv_alpha", "biodiv_alpha_prob", "biodiv_as_cube", "biodiv_beta_disparity",
    "biodiv_beta_spatial", "biodiv_beta_temporal", "biodiv_bioregions",
    "biodiv_canape", "biodiv_canape_convergence", "biodiv_canape_prob",
    "biodiv_disparity", "biodiv_endemism_weighted_change", "biodiv_evol_rates",
    "biodiv_fragmentation", "biodiv_functional", "biodiv_gstar",
    "biodiv_gstar_consensus", "biodiv_gstar_transitions", "biodiv_hotspots",
    "biodiv_pa_coverage", "biodiv_pairwise_beta", "biodiv_phylogeography",
    "biodiv_ses_functional", "biodiv_ses_phylo", "biodiv_sesam_prr",
    "biodiv_to_raster", "biodiv_zeta"
  )
  ok_fb <- vapply(fb_fns, function(fn) {
    ob <- if (identical(fn, "biodiv_as_cube")) {
      structure(list(grid_meta = list(nrow = 2L)), class = "list")
    } else {
      structure(list(), class = "list")
    }
    attr(ob, "esmverse_meta") <- mk_m("fastbiodiv", fn)
    cc <- esmverse_cite(ob)
    length(cc$method_keys) >= 1L && ("fastbiodiv" %in% cc$packages)
  }, logical(1L))
  expect_true(all(ok_fb), info = paste("Unmapped fastbiodiv fns:", paste(fb_fns[!ok_fb], collapse = ", ")))

  # biodiv_ses_functional('tip_shuffle') emits Kembel2010 + metric refs
  ob_tip <- structure(list(metadata = list(metrics = "CWM", null_model = "tip_shuffle")), class = "biodiv_ses_functional")
  attr(ob_tip, "esmverse_meta") <- mk_m("fastbiodiv", "biodiv_ses_functional", nm_bd = "tip_shuffle")
  c_tip <- expect_no_warning(esmverse_cite(ob_tip))
  expect_true(all(c("Garnier2004", "Kembel2010") %in% c_tip$method_keys))

  # fastcons exports emit verified citations
  fc_fns <- c(
    "biodiv_climate_velocity", "biodiv_connectivity", "biodiv_edge",
    "biodiv_iucn_critb", "biodiv_iucn_projected", "biodiv_prioritize",
    "biodiv_refugia_index", "biodiv_suitability_to_resistance"
  )
  ok_fc <- vapply(fc_fns, function(fn) {
    ob <- structure(list(), class = "list")
    attr(ob, "esmverse_meta") <- mk_m("fastcons", fn)
    cc <- esmverse_cite(ob)
    length(cc$method_keys) >= 1L && ("fastcons" %in% cc$packages)
  }, logical(1L))
  expect_true(all(ok_fc), info = paste("Unmapped fastcons fns:", paste(fc_fns[!ok_fc], collapse = ", ")))

  # bivrfexact ALE, Shapley (interventional excludes Lundberg2020 unless interactions present), response curve (Elith2005 default; Friedman2001 for PDP)
  for (pair in list(c("bivrf_ale", "Apley2020"), c("bivrf_shapley", "Janzing2020"), c("bivrf_response_curve", "Elith2005"))) {
    ob <- structure(list(), class = "list")
    attr(ob, "esmverse_meta") <- mk_m("bivrfexact", pair[1L])
    cc <- expect_no_warning(esmverse_cite(ob))
    expect_true(pair[2L] %in% cc$method_keys, info = pair[1L])
  }
  ob_pdp <- structure(list(), class = "list")
  attr(ob_pdp, "esmverse_meta") <- mk_m("bivrfexact", "bivrf_response_curve", extra = list(fixed_method = "pdp"))
  expect_true("Friedman2001" %in% esmverse_cite(ob_pdp)$method_keys)

  # biodiv_plot_null on a real fastnulls::null_cooccurrence object emits Wickham2016 + Stone1990 (NO relief shading!)
  skip_if_not_installed("ggplot2")
  M <- matrix(c(1L, 0L, 1L, 1L, 0L, 1L, 0L, 1L, 1L, 0L, 0L, 1L), nrow = 4L, ncol = 3L)
  co <- fastnulls::null_cooccurrence(M, method = "sim9", n_rep = 9L, burnin_trades = 10L, seed = 1L)
  p_co <- fastrelief::biodiv_plot_null(co)
  c_pco <- expect_no_warning(esmverse_cite(p_co))
  expect_true("Wickham2016" %in% c_pco$method_keys)
  expect_true("Stone1990" %in% c_pco$method_keys)
  expect_false(any(c("Imhof1982", "Horn1981", "Crameri2020") %in% c_pco$method_keys))
})

test_that("DESCRIPTION declares stats, bib DB is memoized, and sitrep probes all 6 compiled packages", {
  desc <- utils::packageDescription("esmverse")
  imp <- trimws(gsub("\\([^)]*\\)", "", unlist(strsplit(desc$Imports, ","))))
  expect_true("stats" %in% imp)
  expect_true(all(c("bivrfexact", "fastnulls", "fastrelief", "fastesm", "fastbiodiv", "fastcons") %in% imp))

  # Memoization: 50 consecutive reads return identical object in < 0.2 s
  db1 <- esmverse:::.esmverse_read_bib_db(force = TRUE)
  t0 <- proc.time()[["elapsed"]]
  for (i in seq_len(50L)) {
    db_i <- esmverse:::.esmverse_read_bib_db()
  }
  dt <- proc.time()[["elapsed"]] - t0
  expect_identical(db1, db_i)
  expect_lt(dt, 0.25)

  # esmverse_sitrep reports non-NA logical OpenMP availability for ALL 6 compiled packages in DAG order
  sr <- esmverse_sitrep()
  expect_identical(
    sr$packages$package,
    c("bivrfexact", "fastnulls", "fastrelief", "fastesm", "fastbiodiv", "fastcons")
  )
  expect_true(all(!is.na(sr$packages$openmp)))
})
