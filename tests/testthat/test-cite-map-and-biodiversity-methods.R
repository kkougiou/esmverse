test_that("fastrelief: maps, diagnostic plotters, and biodiv_plot_null route accurately without over-citing", {
  skip_if_not_installed("terra")
  skip_if_not_installed("ggplot2")

  r <- terra::rast(nrows = 8, ncols = 8, xmin = 0, xmax = 8000, ymin = 0, ymax = 8000, crs = "EPSG:2100")
  r_val <- terra::setValues(r, seq(1, 64))
  r_cat <- terra::setValues(r, rep(1:4, length.out = 64))
  r_dem <- terra::setValues(r, seq(50, 1400, length.out = 64))
  rel <- fastrelief::biodiv_relief(r_dem, sea_style = "flat", n_threads = 1L)

  # 1. biodiv_relief emits relief/EDT/SAT keys, NEVER Crameri2020
  c_rel <- expect_no_warning(esmverse_cite(rel, include_packages = FALSE))
  expect_setequal(c_rel$method_keys, c("Crow1984", "Felzenszwalb2012", "Horn1981", "Imhof1982"))
  expect_false("Crameri2020" %in% c_rel$method_keys)

  # 2. Plain categorical map with NO relief emits Wickham2016 ONLY (no Imhof/Horn/Crameri)
  mp_cat <- fastrelief::biodiv_map_categorical(
    r_cat, class_codes = 1:4, class_labels = LETTERS[1:4],
    class_colours = c("#111111", "#222222", "#333333", "#444444")
  )
  c_cat <- expect_no_warning(esmverse_cite(mp_cat, include_packages = FALSE))
  expect_setequal(c_cat$method_keys, "Wickham2016")

  # 3. Continuous map with spectral_diverging and NO relief emits Wickham2016 ONLY
  mp_sp <- fastrelief::biodiv_map_continuous(r_val, palette = "spectral_diverging")
  expect_setequal(esmverse_cite(mp_sp, include_packages = FALSE)$method_keys, "Wickham2016")

  # 4. Continuous map with batlow + relief emits Wickham2016 + Imhof1982 + Horn1981 + Crameri2020
  mp_bt <- fastrelief::biodiv_map_continuous(r_val, relief = rel, palette = "batlow", n_threads = 1L)
  expect_setequal(esmverse_cite(mp_bt, include_packages = FALSE)$method_keys,
                  c("Crameri2020", "Horn1981", "Imhof1982", "Wickham2016"))

  # 5. Specialized maps recover family & palette credits cleanly without spurious Crameri2020
  r_can <- terra::setValues(r, rep(c(0L, 1L, 2L, 3L, 4L), length.out = 64))
  mp_can <- fastrelief::biodiv_map_canape(r_can)
  expect_setequal(esmverse_cite(mp_can, include_packages = FALSE)$method_keys,
                  c("Mishler2014", "Nitta2023", "Okabe2008", "Wickham2016"))
  mp_can_cust <- fastrelief::biodiv_map_canape(r_can, palette = c("#DDDDDD", "#D55E00", "#507FFF", "#009E73", "#CC79A7"))
  expect_setequal(esmverse_cite(mp_can_cust, include_packages = FALSE)$method_keys,
                  c("Mishler2014", "Nitta2023", "Wickham2016"))

  r_gs <- terra::setValues(r, rep(1:7, length.out = 64))
  mp_gs <- fastrelief::biodiv_map_gstar(r_gs)
  expect_setequal(esmverse_cite(mp_gs, include_packages = FALSE)$method_keys,
                  c("Ord1995", "Wickham2016"))

  mp_biv <- fastrelief::biodiv_map_bivariate(r_val, terra::setValues(r, rev(seq(1, 64))))
  expect_setequal(esmverse_cite(mp_biv, include_packages = FALSE)$method_keys,
                  c("Prener2025", "Wickham2016"))

  # 6. A02: Diagnostic plotters attach esmverse_meta_v1 and route exact method keys (zero relief credits)
  p_rc <- fastrelief::biodiv_plot_raincloud(data.frame(g = rep(c("A", "B"), each = 10), v = rnorm(20)), "g", "v")
  expect_setequal(esmverse_cite(p_rc, include_packages = FALSE)$method_keys, c("Allen2021", "Wickham2016"))

  p_bt <- fastrelief::biodiv_plot_beta(data.frame(
    metric = c("Brepl_TD", "Brich_TD"), median = c(0.4, 0.1)
  ))
  expect_setequal(esmverse_cite(p_bt, include_packages = FALSE)$method_keys,
                  c("Carvalho2012", "Podani2011", "Wickham2016"))

  p_es <- fastrelief::biodiv_plot_elev_shift(list(
    per_species = data.frame(Shift_MinDisp = c(50, 90), Shift_Uncon = c(80, 120))
  ))
  expect_setequal(esmverse_cite(p_es, include_packages = FALSE)$method_keys,
                  c("Allen2021", "Wickham2016"))

  p_pr <- fastrelief::biodiv_plot_prioritize(structure(list(
    curves = data.frame(
      pct_protected = c(0, 50, 100),
      mean_prop = c(0, 0.6, 1),
      median_prop = c(0, 0.5, 1),
      min_prop = c(0, 0.3, 1)
    )
  ), class = "biodiv_priority"))
  expect_setequal(esmverse_cite(p_pr, include_packages = FALSE)$method_keys,
                  c("Moilanen2005", "Wickham2016"))

  # 7. A03: biodiv_plot_null recovers enriched source metadata (pairwise, sampler, rangebreak alias, ellipsoid mcd)
  co_mock <- structure(
    list(
      summary = data.frame(metric = "C_score", observed = 1.5, null_mean = 1.0,
                           status = "ok", p_two_sided = 0.04, stringsAsFactors = FALSE),
      null_dist = data.frame(C_score = rnorm(19, 1.0, 0.1)),
      pairwise = data.frame(sp1 = "A", sp2 = "B", p_adj = 0.04),
      metadata = list(method = "env_constrained", sampler = "pps_successive")
    ),
    class = "null_cooccurrence"
  )
  p_co <- fastrelief::biodiv_plot_null(co_mock)
  c_pco <- expect_no_warning(esmverse_cite(p_co, include_packages = FALSE))
  expect_true(all(c("Wickham2016", "Stone1990", "PeresNeto2001", "Efraimidis2006", "Benjamini1995") %in% c_pco$method_keys))
  expect_false("DiCola2017" %in% c_pco$method_keys)

  rb_alias <- structure(
    list(
      summary = data.frame(contrast = "sp1_sp2", obs_D = 0.2, p_D_lower = 0.03, stringsAsFactors = FALSE),
      null_dist = data.frame(D_12 = runif(19, 0.4, 0.9))
    ),
    class = "esm_rangebreak_test"
  )
  p_rb <- fastrelief::biodiv_plot_null(rb_alias)
  expect_true(all(c("Wickham2016", "Glor2011", "Warren2008", "Warren2021") %in%
                    esmverse_cite(p_rb, include_packages = FALSE)$method_keys))
})

test_that("fastbiodiv & fastcons: conditional citations and ordinary output tagging work end-to-end", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("ape")

  r <- terra::rast(nrows = 6, ncols = 6, xmin = 0, xmax = 6000, ymin = 0, ymax = 6000, crs = "EPSG:2100")
  set.seed(11)
  sp1 <- terra::setValues(r, sample(0:1, 36, TRUE))
  sp2 <- terra::setValues(r, sample(0:1, 36, TRUE))
  sp3 <- terra::setValues(r, sample(0:1, 36, TRUE))
  sp4 <- terra::setValues(r, sample(0:1, 36, TRUE))
  stk <- c(sp1, sp2, sp3, sp4)
  names(stk) <- c("sp1", "sp2", "sp3", "sp4")
  tr <- ape::read.tree(text = "((sp1:1,sp2:1):1,(sp3:1,sp4:1):1);")

  # I01: Ordinary outputs carry esmverse_meta_v1; PA coverage emits geometry refs (NOT Daru2020)
  frag <- fastbiodiv::biodiv_fragmentation(sp1)
  expect_setequal(esmverse_cite(frag, include_packages = FALSE)$method_keys, "Hesselbarth2019")

  pw <- fastbiodiv::biodiv_pairwise_beta(stk)
  expect_setequal(esmverse_cite(pw, include_packages = FALSE)$method_keys, c("Baselga2010", "Daru2020"))
  pw_tr <- fastbiodiv::biodiv_pairwise_beta(stk, tree = tr)
  expect_true("Leprieur2012" %in% esmverse_cite(pw_tr, include_packages = FALSE)$method_keys)

  dom_poly <- sf::st_sf(name = "Domain", geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(6000, 0), c(6000, 6000), c(0, 6000), c(0, 0)))),
    crs = 2100
  ))
  poly <- sf::st_sf(name = "PA1", geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(3000, 0), c(3000, 3000), c(0, 3000), c(0, 0)))),
    crs = 2100
  ))
  pa <- fastbiodiv::biodiv_pa_coverage(sp1, dom_poly, list(PA1 = poly))
  c_pa <- expect_no_warning(esmverse_cite(pa, include_packages = FALSE))
  expect_setequal(c_pa$method_keys, c("Hijmans2026", "Pebesma2018"))
  expect_false("Daru2020" %in% c_pa$method_keys)

  # I02: Binary CANAPE adds CRAN phylospatial (Kling2026phylospatial) ONLY on random_grid / random_hex, NEVER nullcat (Kling2025)
  can_hex <- structure(list(metadata = list(null_model = "curveball_grouped", site_groups_mode = "random_hex")),
                       class = "biodiv_canape")
  attr(can_hex, "esmverse_meta") <- list(
    schema = "esmverse_meta_v1", package = "fastbiodiv",
    function_name = "biodiv_canape", null_model = "curveball_grouped", site_groups_mode = "random_hex"
  )
  c_hex <- esmverse_cite(can_hex, include_packages = FALSE)
  expect_setequal(c_hex$method_keys, c("Mishler2014", "Nitta2023", "Strona2014", "Kling2026phylospatial"))
  expect_false("Kling2025" %in% c_hex$method_keys)
  can_stat <- can_hex
  can_stat$metadata$site_groups_mode <- "static"
  attr(can_stat, "esmverse_meta")$site_groups_mode <- "static"
  expect_false(any(c("Kling2025", "Kling2025phylospatial", "Kling2026phylospatial") %in%
                     esmverse_cite(can_stat, include_packages = FALSE)$method_keys))

  # I03: Spatial beta (epm_multisite vs divraster, jaccard vs sorensen, phylogenetic) & zeta (Hui + Latombe)
  sb_epm <- fastbiodiv::biodiv_beta_spatial(stk, aggregation = "epm_multisite", family = "sorensen")
  c_sb <- expect_no_warning(esmverse_cite(sb_epm, include_packages = FALSE))
  expect_setequal(c_sb$method_keys, c("Baselga2010", "Title2022"))
  expect_false("Mota2023" %in% c_sb$method_keys)
  sb_jac <- fastbiodiv::biodiv_beta_spatial(stk, family = "jaccard")
  expect_setequal(esmverse_cite(sb_jac, include_packages = FALSE)$method_keys, c("Carvalho2012", "Mota2023", "Podani2011"))

  zt <- fastbiodiv::biodiv_zeta(stk, max_order = 2L, sam = 20L, seed = 1L)
  expect_setequal(esmverse_cite(zt, include_packages = FALSE)$method_keys, c("Hui2014", "Latombe2018"))

  # I04: IUCN CritB (IUCN2024+Bachman2011+Dauby2017), Projected (IUCN2024+Thuiller2005), EDGE1 vs EDGE2
  occ <- data.frame(species = rep("sp1", 4), lon = c(24.0, 24.5, 25.0, 24.2), lat = c(35.1, 35.2, 35.4, 35.5))
  cb <- fastcons::biodiv_iucn_critb(occ)
  expect_setequal(esmverse_cite(cb, include_packages = FALSE)$method_keys,
                  c("Bachman2011", "Dauby2017", "IUCN2024"))
  pr_iucn <- fastcons::biodiv_iucn_projected(data.frame(species = "sp1", PercLoss = 60))
  expect_setequal(esmverse_cite(pr_iucn, include_packages = FALSE)$method_keys,
                  c("IUCN2024", "Thuiller2005"))

  cats <- data.frame(
    species = c("sp1", "sp2", "sp3", "sp4"),
    category = c("CR", "EN", "VU", "LC"),
    stringsAsFactors = FALSE
  )
  e1 <- fastcons::biodiv_edge(tr, cats, method = "edge1")
  e2 <- fastcons::biodiv_edge(tr, cats, method = "edge2", n_pext_draws = 5L, seed = 1L)
  expect_setequal(esmverse_cite(e1, include_packages = FALSE)$method_keys, "Isaac2007")
  expect_setequal(esmverse_cite(e2, include_packages = FALSE)$method_keys, "Gumbs2023")

  # I05: Prioritize conditional Hanson2025 & Kling2025phylospatial
  pr_nat <- fastcons::biodiv_prioritize(stk, rule = "caz", export_prioritizr = FALSE)
  expect_setequal(esmverse_cite(pr_nat, include_packages = FALSE)$method_keys, "Moilanen2005")
  pr_ph <- fastcons::biodiv_prioritize(stk, tree = tr, rule = "caz", export_prioritizr = TRUE)
  expect_setequal(esmverse_cite(pr_ph, include_packages = FALSE)$method_keys,
                  c("Hanson2025", "Kling2025phylospatial", "Moilanen2005"))
  pr_ex <- fastcons::biodiv_prioritize(stk, export_prioritizr = TRUE, export_only = TRUE)
  expect_setequal(esmverse_cite(pr_ex, include_packages = FALSE)$method_keys, "Hanson2025")

  # I07: Hotspots (Prendergast1993 + Williams1996 + Kougioumoutzis2025 + conditional Keppel2012, never Myers2000),
  #      Gi* (conditional Benjamini1995), SES phylo (spatial_swap omits Heming2024), Functional (conditional Gower1971)
  hs_cur <- fastbiodiv::biodiv_hotspots(sp1 + sp2, top_pcts = 20)
  expect_setequal(esmverse_cite(hs_cur, include_packages = FALSE)$method_keys,
                  c("Kougioumoutzis2025", "Prendergast1993", "Williams1996"))
  hs_fut <- fastbiodiv::biodiv_hotspots(sp1 + sp2, futures = list(s1 = sp1 + sp3), top_pcts = 20)
  expect_setequal(esmverse_cite(hs_fut, include_packages = FALSE)$method_keys,
                  c("Keppel2012", "Kougioumoutzis2025", "Prendergast1993", "Williams1996"))

  gs_no <- fastbiodiv::biodiv_gstar(sp1 + sp2, nsim = 0L, p_adjust = "none")
  expect_false("Benjamini1995" %in% esmverse_cite(gs_no, include_packages = FALSE)$method_keys)
  gs_bh <- fastbiodiv::biodiv_gstar(sp1 + sp2, nsim = 0L, p_adjust = "BH")
  expect_true("Benjamini1995" %in% esmverse_cite(gs_bh, include_packages = FALSE)$method_keys)

  ses_tip <- structure(list(metadata = list(null_model = "tip_shuffle")), class = "biodiv_ses")
  attr(ses_tip, "esmverse_meta") <- list(
    schema = "esmverse_meta_v1", package = "fastbiodiv",
    function_name = "biodiv_ses_phylo", null_model = "tip_shuffle"
  )
  expect_false("Heming2024" %in% esmverse_cite(ses_tip, include_packages = FALSE)$method_keys)
  ses_sw <- ses_tip
  ses_sw$metadata$null_model <- "spatial_swap"
  attr(ses_sw, "esmverse_meta")$null_model <- "spatial_swap"
  c_ses_sw <- esmverse_cite(ses_sw, include_packages = FALSE)
  expect_false("Heming2024" %in% c_ses_sw$method_keys)
  expect_setequal(c_ses_sw$method_keys, c("Gotelli2000", "Kembel2010", "Strona2014"))
  expect_true(any(grepl("spatial_swap", c_ses_sw$extensions, fixed = TRUE)))

  tr_df <- data.frame(t1 = c(1, 2, 3, 4), t2 = factor(c("a", "a", "b", "b")), row.names = c("sp1", "sp2", "sp3", "sp4"))
  fn_g <- fastbiodiv::biodiv_functional(stk, tr_df, metrics = "FDis", dist_method = "gower")
  expect_setequal(esmverse_cite(fn_g, include_packages = FALSE)$method_keys, c("Gower1971", "Laliberte2010"))
})

test_that("Bibliography remediation invariants: DAmen2015 PRR identity, Heming2024/Hijmans2026 keys, and primary metadata", {
  db <- esmverse:::.esmverse_read_bib_db(force = TRUE)

  # 1. DAmen2015 routed by biodiv_sesam_prr() points to J. Biogeogr. 42(7):1255-1266 (10.1111/jbi.12485), NOT geb.12357
  sesam_obj <- structure(list(), class = "list")
  attr(sesam_obj, "esmverse_meta") <- list(
    schema = "esmverse_meta_v1", package = "fastbiodiv",
    function_name = "biodiv_sesam_prr"
  )
  c_sesam <- expect_no_warning(esmverse_cite(sesam_obj, include_packages = FALSE, format = "both"))
  expect_setequal(c_sesam$method_keys, c("Guisan2011", "DAmen2015", "DiCola2017"))
  expect_true(grepl("10.1111/jbi.12485", c_sesam$bibtex[["DAmen2015"]], fixed = TRUE))
  expect_false(grepl("10.1111/geb.12357", c_sesam$bibtex[["DAmen2015"]], fixed = TRUE))
  expect_true(grepl("Journal of Biogeography", c_sesam$text[["DAmen2015"]], fixed = TRUE))
  expect_true(grepl("1255", c_sesam$text[["DAmen2015"]], fixed = TRUE))

  # 2. Heming2024 key/year alignment (Heming2023 removed)
  expect_true("Heming2024" %in% names(db))
  expect_false("Heming2023" %in% names(db))
  expect_identical(db$Heming2024$fields$year, "2024")

  # 3. Hijmans2026 unified 6-author terra 1.9-67 (Hijmans2024 removed)
  expect_true("Hijmans2026" %in% names(db))
  expect_false("Hijmans2024" %in% names(db))
  expect_identical(db$Hijmans2026$fields$year, "2026")
  expect_true(grepl("Sumner, Michael D.", db$Hijmans2026$fields$author, fixed = TRUE))

  # 4. Porter1984 journal DOI, Benito2023 DataCite title, Enmpa2023 Peterson, AriasGiraldo2024 pages, Latombe2018 no pages
  expect_identical(db$Porter1984$fields$doi, "10.1145/964965.808606")
  expect_true(grepl("BlasBenito/collinear: CRAN release v1.0.1", db$Benito2023$fields$title, fixed = TRUE))
  expect_true(grepl("Peterson, A. Townsend", db$Enmpa2023$fields$author, fixed = TRUE))
  expect_identical(db$AriasGiraldo2024$fields$pages, "28-42")
  expect_null(db$Latombe2018$fields$pages)
})

test_that("Semantic remediation: application swaps (Smith2026enmSdmX+Ordonez2013, Dormann2013+Naimi2023usdm, Shapley, Schumacher2025, N-SDM)", {
  db <- esmverse:::.esmverse_read_bib_db(force = TRUE)
  expect_false(any(c("Smith2023enmSdmX", "Naimi2014", "Gallien2012", "Bauman2018") %in% names(db)))
  expect_true(all(c("Smith2026enmSdmX", "Ordonez2013", "Dormann2013", "Naimi2023usdm",
                    "Shapley1953", "Lundberg2017", "Janzing2020", "Chen2020", "Aas2021",
                    "Schumacher2025", "Mateo2019", "Adde2023nsdm", "Guisan2025",
                    "Lotwick1982", "Harms2001", "Merckx2011", "Barber2022", "Guillaumot2021",
                    "Elith2005", "Breiman2001", "Levins1968", "Warren2010", "Moilanen2007",
                    "Prendergast1993", "Williams1996", "Kougioumoutzis2025", "Cardoso2014",
                    "Kling2019", "Kling2026phylospatial", "Okabe2008", "Senay2013",
                    "Schoener1968", "Guisan2011", "Cressie1985", "Phillips2006",
                    "Cobos2020ellipsenm", "Wood2011") %in% names(db)))

  mk <- function(pkg, fn, ...) {
    c(list(schema = "esmverse_meta_v1", package = pkg, function_name = fn), list(...))
  }

  # 1. biodiv_biotic_velocity in BOTH meta & S3 branches
  bv_dist <- structure(list(metadata = list(mode = "distribution")), class = "biodiv_biotic_velocity")
  attr(bv_dist, "esmverse_meta") <- mk("fastcons", "biodiv_biotic_velocity", mode = "distribution")
  expect_setequal(esmverse_cite(bv_dist, include_packages = FALSE)$method_keys,
                  c("Carroll2015", "Ordonez2013", "Smith2026enmSdmX"))
  bv_comm <- structure(list(metadata = list(mode = "community")), class = "biodiv_biotic_velocity")
  attr(bv_comm, "esmverse_meta") <- mk("fastcons", "biodiv_biotic_velocity", mode = "community")
  expect_setequal(esmverse_cite(bv_comm, include_packages = FALSE)$method_keys,
                  c("Carroll2015", "Liu2025BioticVelocity"))

  # 2. Shapley: interventional vs conditional vs 2D tree interactions
  sh_int <- structure(list(), class = "esm_shapley")
  expect_setequal(esmverse_cite(sh_int, include_packages = FALSE)$method_keys,
                  c("Breiner2015", "Chen2020", "Janzing2020", "Lundberg2017", "Shapley1953"))
  sh_cond <- structure(list(metadata = list(type = "conditional")), class = "esm_shapley")
  expect_setequal(esmverse_cite(sh_cond, include_packages = FALSE)$method_keys,
                  c("Aas2021", "Breiner2015", "Chen2020", "Lundberg2017", "Shapley1953"))
  sh_biv_2d <- structure(list(interactions = matrix(0, 2, 2)), class = "bivrf_shapley")
  expect_true("Lundberg2020" %in% esmverse_cite(sh_biv_2d, include_packages = FALSE)$method_keys)
  sh_biv_1d <- structure(list(), class = "bivrf_shapley")
  expect_false("Lundberg2020" %in% esmverse_cite(sh_biv_1d, include_packages = FALSE)$method_keys)
  sh_shift <- structure(list(), class = "esm_explain_shift")
  c_shift <- esmverse_cite(sh_shift, include_packages = FALSE)
  expect_false("Lundberg2020" %in% c_shift$method_keys)
  expect_true(all(c("Shapley1953", "Lundberg2017", "Janzing2020", "Chen2020", "Velazco2024", "Mesgaran2014") %in% c_shift$method_keys))

  # 3. Nested ESM (Mateo2019 + Adde2023nsdm + Guisan2025, never Gallien2012)
  nf <- structure(list(), class = "esm_nested")
  np <- structure(list(), class = "esm_nested_projection")
  expect_setequal(esmverse_cite(nf, include_packages = FALSE)$method_keys,
                  c("Adde2023nsdm", "Breiner2015", "Guisan2025", "Mateo2019"))
  expect_setequal(esmverse_cite(np, include_packages = FALSE)$method_keys,
                  c("Adde2023nsdm", "Breiner2015", "Guisan2025", "Mateo2019"))

  # 4. GAM learner cites Wood2011 in both meta & S3 branches
  fit_gam_m <- structure(list(), class = "list")
  attr(fit_gam_m, "esmverse_meta") <- mk("fastesm", "esm_fit", algorithm = "gam")
  expect_true("Wood2011" %in% esmverse_cite(fit_gam_m, include_packages = FALSE)$method_keys)
  fit_gam_s3 <- structure(list(algorithm = "gam"), class = "esm_fit")
  expect_true("Wood2011" %in% esmverse_cite(fit_gam_s3, include_packages = FALSE)$method_keys)

  # 5. eval_keys: Liu2025 gated strictly on sfbi_method_used == "gam"
  ev_gam <- structure(list(provenance = list(sfbi_method_used = "gam")), class = "esm_eval")
  ev_kde <- structure(list(provenance = list(sfbi_method_used = "kde_pe_proxy")), class = "esm_eval")
  expect_true("Liu2025" %in% esmverse_cite(ev_gam, include_packages = FALSE)$method_keys)
  expect_false("Liu2025" %in% esmverse_cite(ev_kde, include_packages = FALSE)$method_keys)
})

test_that("Semantic remediation: decomposed buckets, folds, nulls, climate velocity, and fastbiodiv/fastcons scoping", {
  mk <- function(pkg, fn, ...) {
    c(list(schema = "esmverse_meta_v1", package = pkg, function_name = fn), list(...))
  }

  # 1. Decomposed fastesm buckets
  expect_setequal(
    esmverse_cite(structure(list(), esmverse_meta = mk("fastesm", "esm_calc_src")), include_packages = FALSE)$method_keys,
    c("Thuiller2005", "Thuiller2009")
  )
  expect_setequal(
    esmverse_cite(structure(list(), esmverse_meta = mk("fastesm", "esm_varimp_perm")), include_packages = FALSE)$method_keys,
    c("Breiman2001", "Thuiller2009")
  )
  expect_setequal(
    esmverse_cite(structure(list(), class = "esm_cube"), include_packages = FALSE)$method_keys,
    "Hijmans2026"
  )
  expect_identical(
    esmverse_cite(structure(list(), class = "esm_preflight"), include_packages = FALSE)$method_keys,
    character(0)
  )
  expect_setequal(
    esmverse_cite(structure(list(), class = "esm_niche_breadth"), include_packages = FALSE)$method_keys,
    c("Levins1968", "Warren2010")
  )
  expect_setequal(
    esmverse_cite(structure(list(), class = "esm_niche_truncation"), include_packages = FALSE)$method_keys,
    c("Broennimann2012", "Brown2019")
  )
  expect_setequal(
    esmverse_cite(structure(list(), class = "esm_report"), include_packages = FALSE)$method_keys,
    "Zurell2020"
  )
  expect_setequal(
    esmverse_cite(structure(list(), esmverse_meta = mk("fastesm", "esm_extract_odmap", format = "rmm")), include_packages = FALSE)$method_keys,
    c("Merow2019", "Zurell2020")
  )
  expect_setequal(
    esmverse_cite(structure(list(), esmverse_meta = mk("fastesm", "esm_truncate_extrapolation")), include_packages = FALSE)$method_keys,
    "Velazco2024"
  )
  expect_setequal(
    esmverse_cite(structure(list(), esmverse_meta = mk("fastesm", "esm_jackknife")), include_packages = FALSE)$method_keys,
    "Phillips2006"
  )

  # 2. esm_project clamping vs unclamped vs Shape
  pr_none <- structure(list(provenance = list(clamp = "none")), class = "esm_projection")
  expect_identical(esmverse_cite(pr_none, include_packages = FALSE)$method_keys, character(0))
  pr_cl <- structure(list(provenance = list(clamp = "univariate")), class = "esm_projection")
  expect_setequal(esmverse_cite(pr_cl, include_packages = FALSE)$method_keys, c("Kass2021", "Pinilla2026"))
  pr_sh <- structure(list(provenance = list(clamp = "none", compute_shape = TRUE)), class = "esm_projection")
  expect_setequal(esmverse_cite(pr_sh, include_packages = FALSE)$method_keys, "Velazco2024")

  # 3. esm_make_folds: non-spatial emits 0, gradient_strat -> Thuiller2009, knndm -> Linnenbrink2024+2026
  expect_identical(
    esmverse_cite(structure(list(method_used = "stratified_k"), class = "esm_folds"), include_packages = FALSE)$method_keys,
    character(0)
  )
  expect_setequal(
    esmverse_cite(structure(list(method_used = "gradient_strat"), class = "esm_folds"), include_packages = FALSE)$method_keys,
    "Thuiller2009"
  )
  expect_setequal(
    esmverse_cite(structure(list(method_used = "knndm"), class = "esm_folds"), include_packages = FALSE)$method_keys,
    c("Linnenbrink2024", "Linnenbrink2026")
  )
  expect_setequal(
    esmverse_cite(structure(list(method_used = "env_block", provenance = list(env_block_scope = "all")), class = "esm_folds"), include_packages = FALSE)$method_keys,
    "Velazco2022"
  )
  expect_setequal(
    esmverse_cite(structure(list(method_used = "env_block", provenance = list(env_block_scope = "presences")), class = "esm_folds"), include_packages = FALSE)$method_keys,
    "Valavi2019"
  )

  # 4. esm_null_test methods: torus, bias_matched vs visited_sites, Bohl2019 gating
  nt_torus <- structure(list(provenance = list(method = "torus", partition_mode = "refit_folds")), class = "esm_null_test")
  expect_setequal(esmverse_cite(nt_torus, include_packages = FALSE)$method_keys, c("Harms2001", "Lotwick1982"))
  nt_bias <- structure(list(provenance = list(method = "bias_matched", partition_mode = "empirical_folds")), class = "esm_null_test")
  expect_setequal(esmverse_cite(nt_bias, include_packages = FALSE)$method_keys, c("Barber2022", "Bohl2019", "Phillips2009"))
  nt_vis <- structure(list(provenance = list(method = "visited_sites", partition_mode = "refit_folds")), class = "esm_null_test")
  expect_setequal(esmverse_cite(nt_vis, include_packages = FALSE)$method_keys, c("Guillaumot2021", "Merckx2011", "Phillips2009"))
  nt_rnd <- structure(list(provenance = list(method = "random", partition_mode = "empirical_folds")), class = "esm_null_test")
  expect_setequal(esmverse_cite(nt_rnd, include_packages = FALSE)$method_keys, c("Bohl2019", "Kass2021", "Raes2007"))

  # 5. Climate velocity separation in both meta & S3
  v_grad <- structure(list(metadata = list(method = "gradient")), class = "biodiv_vocc")
  attr(v_grad, "esmverse_meta") <- mk("fastcons", "biodiv_climate_velocity", method = "gradient")
  expect_setequal(esmverse_cite(v_grad, include_packages = FALSE)$method_keys,
                  c("Burrows2011", "GarciaMolinos2019", "Loarie2009"))
  v_ana <- structure(list(metadata = list(method = "analogue", metric = "sigma")), class = "biodiv_vocc")
  attr(v_ana, "esmverse_meta") <- mk("fastcons", "biodiv_climate_velocity", method = "analogue", metric = "sigma")
  expect_setequal(esmverse_cite(v_ana, include_packages = FALSE)$method_keys,
                  c("GarciaMolinos2019", "Hamann2015", "Mahony2017"))
  v_mce0 <- structure(list(metadata = list(method = "mce", warm_penalty = 0)), class = "biodiv_vocc")
  attr(v_mce0, "esmverse_meta") <- mk("fastcons", "biodiv_mce", method = "mce", warm_penalty = 0)
  expect_setequal(esmverse_cite(v_mce0, include_packages = FALSE)$method_keys, "Dobrowski2016")
  v_multi <- structure(list(no_analog_pct = 12), class = "biodiv_vocc")
  attr(v_multi, "esmverse_meta") <- mk("fastcons", "biodiv_multidim_velocity")
  expect_setequal(esmverse_cite(v_multi, include_packages = FALSE)$method_keys, c("Hamann2015", "Taheri2024"))

  # 6. fastcons ABF (Moilanen2007) + fastbiodiv alpha_prob / cube / endemism_change / jaccard phylo / canape_prob
  pr_abf <- structure(list(metadata = list(rule = "abf")), class = "biodiv_priority")
  expect_setequal(esmverse_cite(pr_abf, include_packages = FALSE)$method_keys, "Moilanen2007")
  ap_tr <- structure(list(metadata = list(has_tree = TRUE)), class = "biodiv_alpha_prob")
  c_ap <- esmverse_cite(ap_tr, include_packages = FALSE)
  expect_setequal(c_ap$method_keys, c("Faith1992", "Kling2019", "Kling2025phylospatial", "Mishler2014", "Rosauer2009"))
  expect_false(any(c("Daru2020", "AlvesFerreira2024") %in% c_ap$method_keys))
  expect_setequal(
    esmverse_cite(structure(list(grid_meta = list(nrow = 2L)), esmverse_meta = mk("fastbiodiv", "biodiv_as_cube")), include_packages = FALSE)$method_keys,
    "Hijmans2026"
  )
  ec_bin <- structure(list(metadata = list(probabilistic = FALSE, has_tree = TRUE)), class = "biodiv_endemism_change")
  expect_setequal(esmverse_cite(ec_bin, include_packages = FALSE)$method_keys,
                  c("AlvesFerreira2024", "Crisp2001", "Faith1992", "Mishler2014", "Rosauer2009"))
  ec_prb <- structure(list(metadata = list(probabilistic = TRUE, has_tree = FALSE)), class = "biodiv_endemism_change")
  expect_setequal(esmverse_cite(ec_prb, include_packages = FALSE)$method_keys,
                  c("Crisp2001", "Kling2025phylospatial", "Rosauer2009"))
  jb_ph <- structure(list(metadata = list(family = "jaccard", has_tree = TRUE)), class = "biodiv_beta")
  expect_setequal(esmverse_cite(jb_ph, include_packages = FALSE)$method_keys,
                  c("Cardoso2014", "Carvalho2012", "Mota2023", "Podani2011"))
  cp_s3 <- structure(list(metadata = list(probabilistic = TRUE)), class = "biodiv_canape")
  expect_setequal(esmverse_cite(cp_s3, include_packages = FALSE)$method_keys,
                  c("Kling2025", "Kling2025phylospatial", "Mishler2014", "Nitta2023", "Strona2014"))
  gs_s3 <- structure(list(), class = "biodiv_gradient_shift")
  expect_setequal(esmverse_cite(gs_s3, include_packages = FALSE)$method_keys, "Lenoir2008")
})

test_that("Delta fix pass: real-object regression tests for runtime bugs, metadata, Podani2011, Hijmans2026 gating, and S3 parities", {
  skip_if_not_installed("terra")
  skip_if_not_installed("ape")

  # 0. BibTeX orphan removal & Podani2011 presence
  db <- esmverse:::.esmverse_read_bib_db(force = TRUE)
  expect_true("Podani2011" %in% names(db))
  expect_false(any(c("Chevalier2021", "Kling2026") %in% names(db)))
  expect_true("Kling2026phylospatial" %in% names(db))

  # Shared projected raster fixture
  r_g <- terra::rast(nrows = 8, ncols = 8, xmin = 0, xmax = 8000, ymin = 0, ymax = 8000, crs = "EPSG:32634")
  xy_g <- terra::xyFromCell(r_g, seq_len(terra::ncell(r_g)))
  v1 <- (xy_g[, 1L] - 4000) / 4000
  v2 <- (xy_g[, 2L] - 4000) / 4000
  stk_g <- c(terra::setValues(r_g, v1), terra::setValues(r_g, v2))
  names(stk_g) <- c("v1", "v2")

  # Real dataset + GLM ESM fit (used for Bug #1 esm_extract_odmap & Bug #3 esm_null_study)
  set.seed(7101L)
  p_idx <- c(1:10, 17:22)
  a_idx <- setdiff(seq_len(64L), p_idx)[seq_len(32L)]
  ac <- c(p_idx, a_idx)
  ds_g <- structure(list(
    coords = data.frame(x = xy_g[ac, 1L], y = xy_g[ac, 2L], cell = ac),
    env_data = as.data.frame(terra::extract(stk_g, ac)),
    y = c(rep(1L, length(p_idx)), rep(0L, length(a_idx))),
    pa_table = matrix(TRUE, nrow = length(ac), ncol = 1L, dimnames = list(NULL, "PA1")),
    n_pres = length(p_idx), n_pa_per_rep = length(a_idx), n_replicates = 1L,
    accessible_area = NULL, provenance = list(stage = "test")
  ), class = "esm_dataset")
  fl_g <- fastesm::esm_make_folds(ds_g, method = "stratified_k", k = 3L, seed = 1L)
  fit_glm <- fastesm::esm_fit(ds_g, folds = fl_g, algorithm = "glm", seed = 1L, n_threads = 1L)

  # Runtime Bug #1: real esm_extract_odmap() -> Zurell2020 (without Merow2019); real RMM -> Zurell2020 + Merow2019
  od_real <- fastesm::esm_extract_odmap(fit_glm)
  expect_s3_class(od_real, "esm_odmap")
  c_od <- expect_no_warning(esmverse_cite(od_real, include_packages = FALSE))
  expect_setequal(c_od$method_keys, "Zurell2020")
  expect_false("Merow2019" %in% c_od$method_keys)
  expect_true("fastesm" %in% c_od$packages)
  expect_true("esm_extract_odmap" %in% c_od$methods_detected)
  if (requireNamespace("rangeModelMetadata", quietly = TRUE)) {
    rmm_real <- fastesm::esm_extract_odmap(fit_glm, format = "rmm")
    expect_s3_class(rmm_real, "RMM")
    c_rmm <- expect_no_warning(esmverse_cite(rmm_real, include_packages = FALSE))
    expect_setequal(c_rmm$method_keys, c("Merow2019", "Zurell2020"))
    expect_true("fastesm" %in% c_rmm$packages)
  }

  # Runtime Bug #2 + Podani2011: real biodiv_pairwise_beta(..., metric = "jaccard") with and without tree
  set.seed(7102L)
  sp_r <- c(
    terra::setValues(r_g, sample(0:1, 64L, TRUE)),
    terra::setValues(r_g, sample(0:1, 64L, TRUE)),
    terra::setValues(r_g, sample(0:1, 64L, TRUE)),
    terra::setValues(r_g, sample(0:1, 64L, TRUE))
  )
  names(sp_r) <- c("sp1", "sp2", "sp3", "sp4")
  tr <- ape::read.tree(text = "((sp1:1,sp2:1):1,(sp3:1,sp4:1):1);")

  pw_jac <- fastbiodiv::biodiv_pairwise_beta(sp_r, metric = "jaccard", n_threads = 1L)
  c_pw_jac <- expect_no_warning(esmverse_cite(pw_jac, include_packages = FALSE))
  expect_setequal(c_pw_jac$method_keys, c("Carvalho2012", "Daru2020", "Podani2011"))
  expect_false(any(c("Baselga2010", "Leprieur2012", "Cardoso2014") %in% c_pw_jac$method_keys))

  pw_jac_tr <- fastbiodiv::biodiv_pairwise_beta(sp_r, tree = tr, metric = "jaccard", n_threads = 1L)
  c_pw_jtr <- expect_no_warning(esmverse_cite(pw_jac_tr, include_packages = FALSE))
  expect_setequal(c_pw_jtr$method_keys, c("Cardoso2014", "Carvalho2012", "Daru2020", "Podani2011"))
  expect_false(any(c("Baselga2010", "Leprieur2012") %in% c_pw_jtr$method_keys))

  # Runtime Bug #3: real esm_null_study(..., partition_mode = "empirical_folds") vs "refit_folds" + legacy fallback
  ns_emp <- fastesm::esm_null_study(
    species_inputs = list(spA = list(dataset = ds_g, folds = fl_g)),
    env_raster = stk_g, method = "random", n_rep = 2L,
    partition_mode = "empirical_folds", algorithm = "glm",
    compute_or10 = FALSE, n_workers = 1L, seed = 11L
  )
  expect_identical(ns_emp$provenance$partition_mode, "empirical_folds")
  expect_identical(attr(ns_emp, "esmverse_meta")$partition_mode, "empirical_folds")
  c_ns_emp <- expect_no_warning(esmverse_cite(ns_emp, include_packages = FALSE))
  expect_true("Bohl2019" %in% c_ns_emp$method_keys)

  ns_ref <- fastesm::esm_null_study(
    species_inputs = list(spA = list(dataset = ds_g, folds = fl_g)),
    env_raster = stk_g, method = "random", n_rep = 2L,
    partition_mode = "refit_folds", algorithm = "glm",
    compute_or10 = FALSE, n_workers = 1L, seed = 11L
  )
  expect_identical(ns_ref$provenance$partition_mode, "refit_folds")
  c_ns_ref <- expect_no_warning(esmverse_cite(ns_ref, include_packages = FALSE))
  expect_false("Bohl2019" %in% c_ns_ref$method_keys)

  # Saved legacy esm_null_study without top-level partition_mode still recovers Bohl2019 via species_results
  ns_legacy <- ns_emp
  ns_legacy$provenance$partition_mode <- NULL
  attr(ns_legacy, "esmverse_meta")$partition_mode <- NA_character_
  expect_true("Bohl2019" %in% esmverse_cite(ns_legacy, include_packages = FALSE)$method_keys)
  attr(ns_legacy, "esmverse_meta") <- NULL
  expect_true("Bohl2019" %in% esmverse_cite(ns_legacy, include_packages = FALSE)$method_keys)

  # Runtime Bug #4: real biodiv_multidim_velocity(..., method = "gradient") vs "analogue"
  stk_fut <- c(terra::setValues(r_g, v1 + 0.6), terra::setValues(r_g, v2 - 0.3))
  names(stk_fut) <- c("v1", "v2")
  mv_grad <- suppressWarnings(
    fastcons::biodiv_multidim_velocity(stk_g, stk_fut, elapsed_years = 50, method = "gradient", n_threads = 1L)
  )
  c_mvg <- expect_no_warning(esmverse_cite(mv_grad, include_packages = FALSE))
  expect_setequal(c_mvg$method_keys, c("Burrows2011", "GarciaMolinos2019", "Loarie2009", "Taheri2024"))
  expect_false("Hamann2015" %in% c_mvg$method_keys)

  mv_ana <- fastcons::biodiv_multidim_velocity(stk_g, stk_fut, elapsed_years = 50, method = "analogue", n_threads = 1L)
  c_mva <- expect_no_warning(esmverse_cite(mv_ana, include_packages = FALSE))
  expect_setequal(c_mva$method_keys, c("Hamann2015", "Taheri2024"))

  # Real esm_thin_env() metadata triggers Varela2014
  th_real <- fastesm:::esm_thin_env(
    coords = data.frame(x = xy_g[p_idx, 1L], y = xy_g[p_idx, 2L]),
    env_raster = stk_g, nbins = 4L, seed = 1L
  )
  c_th <- expect_no_warning(esmverse_cite(th_real, include_packages = FALSE))
  expect_setequal(c_th$method_keys, "Varela2014")

  # Real biodiv_sesam_prr() matrix & sparse returns trigger Guisan2011 + DAmen2015 + DiCola2017
  prob_m <- matrix(stats::runif(40L, 0.1, 0.9), nrow = 10L, ncol = 4L,
                   dimnames = list(paste0("s", 1:10), c("sp1", "sp2", "sp3", "sp4")))
  prr_mat <- fastbiodiv::biodiv_sesam_prr(prob_m, seed = 1L, n_threads = 1L)
  expect_true(is.matrix(prr_mat))
  c_prr <- expect_no_warning(esmverse_cite(prr_mat, include_packages = FALSE))
  expect_setequal(c_prr$method_keys, c("DAmen2015", "DiCola2017", "Guisan2011"))
  if (requireNamespace("Matrix", quietly = TRUE)) {
    prr_sp <- fastbiodiv::biodiv_sesam_prr(prob_m, seed = 1L, n_threads = 1L, return_sparse = TRUE)
    expect_setequal(esmverse_cite(prr_sp, include_packages = FALSE)$method_keys,
                    c("DAmen2015", "DiCola2017", "Guisan2011"))
  }

  # Matrix-only biodiv_slice omits Hijmans2026; raster-backed biodiv_slice emits Hijmans2026
  bin_m <- matrix(as.integer(prob_m > 0.5), nrow = 10L, ncol = 4L,
                  dimnames = dimnames(prob_m))
  sl_mat <- fastbiodiv::biodiv_as_cube(bin_m)
  expect_identical(esmverse_cite(sl_mat, include_packages = FALSE)$method_keys, character(0))
  sl_ras <- fastbiodiv::biodiv_as_cube(sp_r)
  expect_setequal(esmverse_cite(sl_ras, include_packages = FALSE)$method_keys, "Hijmans2026")

  # esm_explain_shift with engine_used = "shift_kde" emits Janzing2020 + Chen2020 + Aas2021
  sh_shift_meta <- structure(list(), class = "esm_explain_shift")
  attr(sh_shift_meta, "esmverse_meta") <- list(
    schema = "esmverse_meta_v1", package = "fastesm",
    function_name = "esm_explain_shift", engine_used = "shift_kde"
  )
  c_sh_kde <- esmverse_cite(sh_shift_meta, include_packages = FALSE)
  expect_true(all(c("Shapley1953", "Lundberg2017", "Janzing2020", "Chen2020", "Aas2021",
                    "Velazco2024", "Mesgaran2014") %in% c_sh_kde$method_keys))

  # S3 parities with esmverse_meta stripped on real objects
  # (a) null_landscape S3 Higham2002
  r_one <- terra::setValues(r_g, 1.0)
  infeas_cor <- matrix(c(1.0, 0.9, 0.9, 0.9, 1.0, -0.9, 0.9, -0.9, 1.0), nrow = 3L, ncol = 3L)
  nl_s3 <- suppressWarnings(fastnulls::null_landscape(
    r_one, type = "grf", n_layers = 3L, range = 2000,
    cor_matrix = infeas_cor, infeasible_action = "nearest_psd",
    return_diagnostics = TRUE, n_rep = 1L, seed = 201L
  ))
  attr(nl_s3, "esmverse_meta") <- NULL
  expect_true("Higham2002" %in% esmverse_cite(nl_s3, include_packages = FALSE)$method_keys)

  # (b) null_distance_matched S3 rare_endemic extension note
  dm_s3 <- fastnulls::null_distance_matched(
    coords = data.frame(x = xy_g[p_idx[1:8], 1L], y = xy_g[p_idx[1:8], 2L]),
    mask_raster = r_one, variant = "rare_endemic",
    n_rep = 1L, max_iter = 25L, patience = 15L, seed = 202L, n_threads = 1L
  )
  attr(dm_s3, "esmverse_meta") <- NULL
  c_dm_s3 <- esmverse_cite(dm_s3, include_packages = FALSE)
  expect_true("Osborne2022" %in% c_dm_s3$method_keys)
  expect_true(any(grepl("rare_endemic", c_dm_s3$extensions, fixed = TRUE)))

  # (c) null_randomize S3 strata_shuffle extension note
  nr_s3 <- fastnulls::null_randomize(prob_m, method = "strata_shuffle", n_rep = 2L, seed = 203L, n_threads = 1L)
  attr(nr_s3, "esmverse_meta") <- NULL
  c_nr_s3 <- esmverse_cite(nr_s3, include_packages = FALSE)
  expect_identical(c_nr_s3$method_keys, character(0))
  expect_true(any(grepl("strata_shuffle", c_nr_s3$extensions, fixed = TRUE)))

  # (d) biodiv_endemism_change S3 $phylo fallback
  ec_phylo_s3 <- structure(
    list(phylo = tr, metadata = list(probabilistic = FALSE)),
    class = "biodiv_endemism_change"
  )
  c_ec_ph <- esmverse_cite(ec_phylo_s3, include_packages = FALSE)
  expect_true(all(c("Faith1992", "Mishler2014", "Crisp2001", "Rosauer2009", "AlvesFerreira2024") %in% c_ec_ph$method_keys))
})
