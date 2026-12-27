test_that("esmverse_methods.bib integrity and exact v1.2.0 citation inclusions & exclusions", {
  expect_true(utils::packageVersion("esmverse") >= "1.2.0")

  # 1. Verify authors, title, year and the identifier provided by the publisher.
  db <- esmverse:::.esmverse_read_bib_db()
  expect_gte(length(db), 55L)
  keys_db <- names(db)
  ok_fields <- vapply(keys_db, function(k) {
    f <- db[[k]]$fields
    txt <- esmverse:::.esmverse_format_text_entry(db[[k]])
    has_doi <- !is.null(f$doi) && nzchar(f$doi) && grepl(f$doi, txt, fixed = TRUE)
    # Primary records published without a minted DOI carry verified archive/official URLs.
    archive_urls <- c(
      Liaw2002          = "https://cran.r-project.org/doc/Rnews/Rnews_2002-3.pdf",
      IUCN2024          = "https://www.iucnredlist.org/documents/RedListGuidelines.pdf",
      Lundberg2017      = "https://proceedings.neurips.cc/paper/2017/hash/8a20a8621978632d76c43dfd28b67767-Abstract.html",
      Janzing2020       = "https://proceedings.mlr.press/v108/janzing20a.html",
      Guillaumot2021    = "https://CRAN.R-project.org/package=SDMPlay",
      Okabe2008         = "https://jfly.uni-koeln.de/color/",
      Cobos2020ellipsenm = "https://github.com/marlonecobos/ellipsenm"
    )
    has_archive <- k %in% names(archive_urls) && is.null(f$doi) &&
      identical(f$url, unname(archive_urls[k])) &&
      grepl(unname(archive_urls[k]), db[[k]]$bibtex, fixed = TRUE) &&
      (identical(k, "Liaw2002") || grepl(unname(archive_urls[k]), txt, fixed = TRUE))
    !is.null(f$author) && nzchar(f$author) &&
      !is.null(f$title)  && nzchar(f$title) &&
      !is.null(f$year)   && nzchar(f$year) &&
      nzchar(txt) && (has_doi || has_archive)
  }, logical(1L))
  expect_true(all(ok_fields), info = paste("Failed entries:", paste(keys_db[!ok_fields], collapse = ", ")))

  mk_meta <- function(pkg, fn, nm_esm = NULL, nm_bd = NULL, eng = NULL) {
    list(schema = "esmverse_meta_v1", package = pkg, version = "1.2.0",
         function_name = fn, null_method = nm_esm, null_model = nm_bd, engine_used = eng)
  }

  # 2. fastrelief::biodiv_plot_null() MUST NOT emit Imhof1982 / Horn1981 / Crameri2020!
  p_null <- structure(list(), class = c("gg", "ggplot"))
  attr(p_null, "esmverse_meta") <- mk_meta("fastrelief", "biodiv_plot_null", eng = "ggplot2_null_diagnostic")
  c_pnull <- esmverse_cite(p_null)
  expect_false(any(c("Imhof1982", "Horn1981", "Crameri2020") %in% c_pnull$method_keys))
  expect_true("R_fastrelief" %in% c_pnull$keys)

  # Relief-backed batlow maps cite Imhof1982 / Horn1981 / Crameri2020; bare maps without relief do NOT!
  p_map_rel <- structure(list(relief = list(relief_style = "imhof_classic")), class = "biodiv_map")
  attr(p_map_rel, "esmverse_meta") <- list(
    schema = "esmverse_meta_v1", package = "fastrelief",
    function_name = "biodiv_map_continuous", family = "continuous",
    relief_style = "imhof_classic", palette_name = "batlow"
  )
  c_pmap <- esmverse_cite(p_map_rel)
  expect_true(all(c("Wickham2016", "Imhof1982", "Horn1981", "Crameri2020") %in% c_pmap$method_keys))
  p_map_bare <- structure(list(), class = "biodiv_map")
  c_pbare <- esmverse_cite(p_map_bare)
  expect_true("Wickham2016" %in% c_pbare$method_keys)
  expect_false(any(c("Imhof1982", "Horn1981", "Crameri2020") %in% c_pbare$method_keys))

  # 3. MSR graph-MEM emits Wagner2015 + Dray2012 (never Bauman2018 SWM optimization); DCT emits Wagner2015 only
  obj_msr_mem <- structure(list(provenance = list(engine = "exact_mem")), class = "null_msr")
  attr(obj_msr_mem, "esmverse_meta") <- mk_meta("fastnulls", "null_msr", nm_esm = "msr", eng = "msr_exact_mem")
  c_msr_mem <- esmverse_cite(obj_msr_mem)
  expect_true(all(c("Wagner2015", "Dray2012") %in% c_msr_mem$method_keys))
  expect_false("Bauman2018" %in% c_msr_mem$method_keys)
  expect_true("fastnulls" %in% c_msr_mem$packages)

  obj_msr_dct <- structure(list(provenance = list(engine = "dct_spectral")), class = "null_msr")
  attr(obj_msr_dct, "esmverse_meta") <- mk_meta("fastnulls", "null_msr", nm_esm = "msr", eng = "msr_dct_spectral")
  c_msr_dct <- esmverse_cite(obj_msr_dct)
  expect_true("Wagner2015" %in% c_msr_dct$method_keys)
  expect_false(any(c("Bauman2018", "Dray2012") %in% c_msr_dct$method_keys))

  # 4. NLMR variogram_match vs grf (standalone null_landscape excludes Fourcade2018)
  obj_var <- structure(list(provenance = list(type = "variogram_match")), class = "null_landscape")
  attr(obj_var, "esmverse_meta") <- mk_meta("fastnulls", "null_landscape", nm_esm = "nlm_variogram", eng = "nlmr_variogram_match")
  c_var <- esmverse_cite(obj_var)
  expect_true(all(c("Cressie1985", "Beale2008", "Wood1994", "Dietrich1997") %in% c_var$method_keys))
  expect_false("Fourcade2018" %in% c_var$method_keys)

  obj_grf <- structure(list(provenance = list(type = "grf")), class = "null_landscape")
  attr(obj_grf, "esmverse_meta") <- mk_meta("fastnulls", "null_landscape", nm_esm = "grf", eng = "nlmr_grf")
  c_grf <- esmverse_cite(obj_grf)
  expect_true(all(c("Sciaini2018", "Wood1994", "Dietrich1997") %in% c_grf$method_keys))
  expect_false(any(c("Beale2008", "Fourcade2018") %in% c_grf$method_keys))

  # 5. fauxcurrence rare_endemic extension vs osborne
  obj_fx <- structure(list(provenance = list(variant = "rare_endemic")), class = "null_distance_matched")
  attr(obj_fx, "esmverse_meta") <- mk_meta("fastnulls", "null_distance_matched", nm_esm = "distance_matched", eng = "distance_matched_rare_endemic")
  c_fx <- esmverse_cite(obj_fx)
  expect_true("Osborne2022" %in% c_fx$method_keys)
  expect_true(any(grepl("rare_endemic", c_fx$extensions, fixed = TRUE)))

  # 6. esm_geo_null, esm_null_study, esm_rangebreak_test, esm_ellipsoid_overlap, esm_niche_signal
  obj_geo <- structure(list(), class = "esm_geo_null")
  attr(obj_geo, "esmverse_meta") <- mk_meta("fastesm", "esm_geo_null", nm_esm = "geo_dist", eng = "geo_geo_dist")
  expect_identical(esmverse_cite(obj_geo)$method_keys, "Hijmans2012")

  obj_st <- structure(list(provenance = list(method = "shift_rotate", partition_mode = "empirical_folds")), class = "esm_null_study")
  attr(obj_st, "esmverse_meta") <- mk_meta("fastesm", "esm_null_study", nm_esm = "shift_rotate", eng = "null_study_shift_rotate")
  c_st <- esmverse_cite(obj_st)
  expect_true(all(c("Bohl2019", "Ridder2024", "Benjamini1995") %in% c_st$method_keys))
  expect_false(any(c("Shipley2022", "Osborne2022") %in% c_st$method_keys))

  obj_rb <- structure(list(), class = "esm_rangebreak")
  attr(obj_rb, "esmverse_meta") <- mk_meta("fastesm", "esm_rangebreak_test", nm_esm = "rangebreak_ribbon", eng = "rangebreak_ribbon_pca_env")
  expect_true(all(c("Glor2011", "Warren2008", "Warren2021") %in% esmverse_cite(obj_rb)$method_keys))

  obj_mcd <- structure(list(provenance = list(method = "mcd")), class = "esm_ellipsoid_overlap")
  attr(obj_mcd, "esmverse_meta") <- mk_meta("fastesm", "esm_ellipsoid_overlap", eng = "ellipsoid_mcd")
  expect_true(all(c("OsorioOlvera2020", "Cobos2020ellipsenm", "Rousseeuw1999") %in% esmverse_cite(obj_mcd)$method_keys))

  obj_cov <- structure(list(provenance = list(method = "cov")), class = "esm_ellipsoid_overlap")
  attr(obj_cov, "esmverse_meta") <- mk_meta("fastesm", "esm_ellipsoid_overlap", eng = "ellipsoid_cov")
  expect_true(all(c("OsorioOlvera2020", "Cobos2020ellipsenm") %in% esmverse_cite(obj_cov)$method_keys))
  expect_false("Rousseeuw1999" %in% esmverse_cite(obj_cov)$method_keys)

  obj_ns <- structure(list(), class = "esm_niche_signal")
  attr(obj_ns, "esmverse_meta") <- mk_meta("fastesm", "esm_niche_signal", nm_esm = "niche_signal_permutation")
  expect_true(all(c("Cobos2022", "AriasGiraldo2024", "Benjamini1995") %in% esmverse_cite(obj_ns)$method_keys))
  expect_false("Enmpa2023" %in% esmverse_cite(obj_ns)$method_keys)

  # 7. fastnulls: strata_shuffle EXCLUDES Kling2025 & Gotelli2000; quantize INCLUDES Kling2025!
  obj_ss <- structure(list(metadata = list(method = "strata_shuffle")), class = "null_randomize")
  attr(obj_ss, "esmverse_meta") <- mk_meta("fastnulls", "null_randomize", nm_bd = "strata_shuffle")
  c_ss <- esmverse_cite(obj_ss)
  expect_false("Kling2025" %in% c_ss$method_keys)
  expect_false("Gotelli2000" %in% c_ss$method_keys)
  expect_true(any(grepl("strata_shuffle", c_ss$extensions, fixed = TRUE)))

  obj_q <- structure(list(metadata = list(method = "binned_curveball")), class = "null_randomize")
  attr(obj_q, "esmverse_meta") <- mk_meta("fastnulls", "null_randomize", nm_bd = "binned_curveball")
  expect_true(all(c("Kling2025", "Strona2014") %in% esmverse_cite(obj_q)$method_keys))

  # 8. null_cooccurrence: ecospat_rank includes DiCola2017; pps_successive excludes DiCola2017!
  obj_ce <- structure(list(metadata = list(method = "env_constrained", sampler = "ecospat_rank")), class = "null_cooccurrence")
  attr(obj_ce, "esmverse_meta") <- mk_meta("fastnulls", "null_cooccurrence", nm_bd = "env_constrained_ecospat_rank")
  expect_true(all(c("Stone1990", "PeresNeto2001", "DiCola2017") %in% esmverse_cite(obj_ce)$method_keys))

  obj_cp <- structure(list(metadata = list(method = "env_constrained", sampler = "pps_successive")), class = "null_cooccurrence")
  attr(obj_cp, "esmverse_meta") <- mk_meta("fastnulls", "null_cooccurrence", nm_bd = "env_constrained_pps_successive")
  expect_true(all(c("Stone1990", "PeresNeto2001") %in% esmverse_cite(obj_cp)$method_keys))
  expect_false("DiCola2017" %in% esmverse_cite(obj_cp)$method_keys)

  # 9. null_pam & biodiv_ses_functional
  obj_pam <- structure(list(metadata = list(method = "sim9")), class = "null_pam")
  attr(obj_pam, "esmverse_meta") <- mk_meta("fastnulls", "null_pam", nm_bd = "sim9")
  expect_true(all(c("Arita2008", "Arita2012", "OsorioOlvera2022", "Gotelli2000", "Strona2014") %in% esmverse_cite(obj_pam)$method_keys))

  obj_sf <- structure(list(metadata = list(metrics = "FDis", null_model = "trait_shuffle")), class = "biodiv_ses_functional")
  attr(obj_sf, "esmverse_meta") <- mk_meta("fastbiodiv", "biodiv_ses_functional", nm_bd = "trait_shuffle")
  c_sf <- esmverse_cite(obj_sf)
  expect_true("Laliberte2010" %in% c_sf$method_keys)
  expect_false("Petchey2002" %in% c_sf$method_keys)
  expect_false("Gotelli2000" %in% c_sf$method_keys)

  # 10. Saved v1.1.0 golden compatibility: biodiv_canape stays exact Mishler2014 + Nitta2023
  obj_can <- structure(list(), class = "biodiv_canape")
  expect_identical(esmverse_cite(obj_can)$method_keys, c("Mishler2014", "Nitta2023"))

  # 11. verify new primary-verified keys & exact exclusions!
  expect_true(all(c("Efraimidis2006", "Higham2002", "Wood1994", "Dietrich1997",
                    "Rousseeuw1985", "Warren2008", "Dray2012", "Schluter1984",
                    "Whittaker1960", "Benjamini1995") %in% names(db)))
  # pps_successive emits Efraimidis2006 (and excludes DiCola2017)
  expect_true("Efraimidis2006" %in% esmverse_cite(obj_cp)$method_keys)
  # swapcat emits Kling2025 but EXCLUDES Strona2014 (L22)
  obj_sw <- structure(list(metadata = list(method = "categorical_swap")), class = "null_randomize")
  attr(obj_sw, "esmverse_meta") <- mk_meta("fastnulls", "null_randomize", nm_bd = "categorical_swap")
  c_sw <- esmverse_cite(obj_sw)
  expect_true("Kling2025" %in% c_sw$method_keys)
  expect_false("Strona2014" %in% c_sw$method_keys)
  # MVE emits Rousseeuw1985 (NOT Rousseeuw1999)
  obj_mve <- structure(list(provenance = list(method = "mve")), class = "esm_ellipsoid_overlap")
  attr(obj_mve, "esmverse_meta") <- mk_meta("fastesm", "esm_ellipsoid_overlap", eng = "ellipsoid_mve")
  c_mve <- esmverse_cite(obj_mve)
  expect_true(all(c("OsorioOlvera2020", "Rousseeuw1985") %in% c_mve$method_keys))
  expect_false("Rousseeuw1999" %in% c_mve$method_keys)
  # Real-producer integration checks when fastesm >= 2.0.0 & fastnulls >= 1.0.0 are installed
  if (requireNamespace("fastesm", quietly = TRUE) && utils::packageVersion("fastesm") >= "2.0.0" &&
      requireNamespace("fastnulls", quietly = TRUE) && utils::packageVersion("fastnulls") >= "1.0.0") {
    M_p <- matrix(c(1L, 0L, 1L, 1L, 0L, 1L, 0L, 1L, 1L, 0L, 0L, 1L), nrow = 4L, ncol = 3L)
    r_s4 <- fastnulls::null_randomize(M_p, method = "sim4", n_rep = 3L, seed = 1L)
    expect_true(all(c("Gotelli2000", "Efraimidis2006") %in% esmverse_cite(r_s4)$method_keys))
    expect_true("fastnulls" %in% esmverse_cite(r_s4)$packages)
    r_pam <- fastnulls::null_pam(M_p, method = "sim9", n_rep = 3L, burnin_trades = 10L, seed = 1L)
    expect_true(all(c("Arita2008", "Schluter1984", "Whittaker1960", "Strona2014") %in% esmverse_cite(r_pam)$method_keys))
    e_mve <- fastesm::esm_ellipsoid_overlap(
      matrix(c(0, 1, -1, 0.5, -0.5, 0.2, 0.1, -0.3, 0.4, -0.2, 0.5, -0.4), ncol = 2L),
      matrix(c(0.2, 1.2, -0.8, 0.7, -0.3, 0.4, 0.3, -0.1, 0.6, 0.0, 0.7, -0.2), ncol = 2L),
      method = "mve", n_qmc = 256L, seed = 1L
    )
    expect_true(all(c("OsorioOlvera2020", "Rousseeuw1985") %in% esmverse_cite(e_mve)$method_keys))
    if (requireNamespace("terra", quietly = TRUE)) {
      # Real esm_null_test(method = "msr") exposes msr_engine -> Wagner2015 + Dray2012 (never Bauman2018)!
      r_g <- terra::rast(nrows = 6, ncols = 6, xmin = 0, xmax = 6000, ymin = 0, ymax = 6000, crs = "EPSG:32634")
      xy_g <- terra::xyFromCell(r_g, 1:36)
      stk_g <- c(terra::setValues(r_g, (xy_g[, 1] - 3000) / 3000), terra::setValues(r_g, (xy_g[, 2] - 3000) / 3000))
      names(stk_g) <- c("v1", "v2")
      ac <- c(1:6, 7:30)
      ds_g <- structure(list(
        coords = data.frame(x = xy_g[ac, 1], y = xy_g[ac, 2], cell = ac),
        env_data = as.data.frame(terra::extract(stk_g, ac)),
        y = c(rep(1L, 6L), rep(0L, 24L)),
        pa_table = matrix(TRUE, nrow = length(ac), ncol = 1L, dimnames = list(NULL, "PA1")),
        n_pres = 6L, n_pa_per_rep = 24L, n_replicates = 1L,
        accessible_area = NULL, provenance = list(stage = "test")
      ), class = "esm_dataset")
      nt_msr <- fastesm::esm_null_test(ds_g, n_rep = 2L, method = "msr", env_raster = stk_g,
                                       algorithm = "glm", compute_or10 = FALSE, n_workers = 1L,
                                       method_args = list(engine = "exact_mem"), seed = 1L)
      c_nt_msr <- esmverse_cite(nt_msr)
      expect_true(all(c("Wagner2015", "Dray2012") %in% c_nt_msr$method_keys))
      expect_false("Bauman2018" %in% c_nt_msr$method_keys)
    }
  }
})
