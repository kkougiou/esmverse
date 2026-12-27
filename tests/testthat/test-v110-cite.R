test_that("esmverse_cite recognizes all 6 core packages and emits verified BibTeX + plain text", {
  # 1. Zero-argument default cites umbrella + core packages
  c0 <- esmverse_cite()
  expect_s3_class(c0, "esmverse_citations")
  expect_true(all(c("bivrfexact", "fastnulls", "fastrelief", "fastesm", "fastbiodiv", "fastcons", "esmverse") %in% c0$packages))
  expect_true(all(c("Breiner2015", "Breiner2018") %in% c0$method_keys))

  if (requireNamespace("terra", quietly = TRUE)) {
    # 2. Full provenance across fastesm, bivrfexact, fastcons (Keeley + Omniscape), fastrelief
    r_tmpl <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 10000, ymin = 0, ymax = 10000, crs = "EPSG:3035")
    set.seed(1)
    r_suit <- terra::setValues(r_tmpl, runif(100, 0.1, 0.9))
    names(r_suit) <- "suit"

    r_res  <- fastcons::biodiv_suitability_to_resistance(r_suit, method = "keeley", c = 8)
    om     <- fastcons::biodiv_connectivity(resistance = r_res, method = "omniscape",
                                            radius_cells = 3L, block_size = 3L, compute_null = TRUE)
    r_dem  <- terra::setValues(r_tmpl, seq(100, 1200, length.out = 100))
    rel    <- fastrelief::biodiv_relief(r_dem, sea_style = "flat", n_threads = 1L)
    mp     <- fastrelief::biodiv_map_connectivity(om, layer = "current", relief = rel, n_threads = 1L)
    mp_nr  <- fastrelief::biodiv_map_connectivity(om, layer = "norm_current", n_threads = 1L)
    hm     <- fastesm::esm_mask_habitat(r_suit, threshold = 0.5)
    biv_ok <- structure(list(dummy = TRUE), class = "bivrf_model")

    c_all <- esmverse_cite(r_res, om, mp, hm, biv_ok, format = "both")
    expect_true(all(c("bivrfexact", "fastesm", "fastcons", "fastrelief", "esmverse") %in% c_all$packages))
    expect_true(all(c("Keeley2016", "Landau2021", "McRae2008", "Anantharaman2020",
                      "Imhof1982", "Horn1981", "Crameri2020", "Wickham2016",
                      "Brooks2019", "Breiner2015", "Valavi2021") %in% c_all$method_keys))
    # Non-relief spectral_diverging norm_current map must NOT emit relief or Batlow credits
    c_nr <- esmverse_cite(mp_nr, include_packages = FALSE)
    expect_true(all(c("Wickham2016", "McRae2008", "Landau2021") %in% c_nr$method_keys))
    expect_false(any(c("Imhof1982", "Horn1981", "Crameri2020") %in% c_nr$method_keys))

    # File export works cleanly
    bib_tmp <- tempfile(fileext = ".bib")
    esmverse_cite(om, mp, format = "bibtex", file = bib_tmp)
    expect_true(file.exists(bib_tmp))
    b_txt <- paste(readLines(bib_tmp, warn = FALSE), collapse = "\n")
    expect_true(grepl("@article\\{Landau2021,", b_txt))
    expect_true(grepl("10.21105/joss.02829", b_txt, fixed = TRUE))
  }

  # Verify Elith2005 / Pinilla2026 & Atwater2018 resolution on v1.1.0 fastesm objects
  strip_plain <- structure(list(), class = "esm_eval_strip")
  c_strip_plain <- esmverse_cite(strip_plain, include_packages = FALSE)
  expect_setequal(c_strip_plain$method_keys, "Elith2005")
  expect_false("Pinilla2026" %in% c_strip_plain$method_keys)

  strip_mock <- structure(list(provenance = list(compare_clamp = TRUE)), class = "esm_eval_strip")
  niche_mock <- structure(list(niche_dyn = c(abandonment = 0.1, pioneering = 0.2)), class = "esm_niche_overlap")
  c_v11 <- esmverse_cite(strip_mock, niche_mock, format = "bibtex")
  expect_true(all(c("Elith2005", "Pinilla2026", "Atwater2018", "Broennimann2012", "Schoener1968", "Warren2008") %in% c_v11$method_keys))
  expect_true(grepl("10.1002/ecog.08590", c_v11$bibtex[["Pinilla2026"]], fixed = TRUE))
  expect_true(grepl("10.1038/s41559-017-0396-z", c_v11$bibtex[["Atwater2018"]], fixed = TRUE))
})
