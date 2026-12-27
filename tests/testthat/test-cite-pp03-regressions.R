test_that("PP-03: esm_proc() attaches esmverse_meta_v1 and routes exact keys (meta + legacy) without claiming enmpa ran", {
  set.seed(41L)
  bg <- stats::runif(200)
  tp <- stats::runif(25, 0.55, 0.99)
  pr <- fastesm::esm_proc(bg, tp, n_iter = 25L, seed = 1L)

  meta <- attr(pr, "esmverse_meta")
  expect_true(is.list(meta))
  expect_identical(meta$schema, "esmverse_meta_v1")
  expect_identical(meta$package, "fastesm")
  expect_identical(meta$function_name, "esm_proc")

  # Real producer object: exact expected set + forbidden keys absent
  c_real <- expect_no_warning(esmverse_cite(pr))
  expect_setequal(c_real$method_keys, c("Peterson2008", "AriasGiraldo2024"))
  expect_setequal(c_real$packages, c("esmverse", "fastesm"))
  expect_false(any(c("Breiner2015", "Velazco2022", "Cobos2022", "Enmpa2023") %in% c_real$method_keys))
  expect_false("enmpa" %in% c_real$packages)

  # Legacy pre-v2.4.0 esm_proc object lacking esmverse_meta attribute
  pr_legacy <- pr
  attr(pr_legacy, "esmverse_meta") <- NULL
  c_leg <- expect_no_warning(esmverse_cite(pr_legacy))
  expect_setequal(c_leg$method_keys, c("Peterson2008", "AriasGiraldo2024"))
  expect_setequal(c_leg$packages, c("esmverse", "fastesm"))
  expect_false(any(c("Breiner2015", "Velazco2022", "Enmpa2023") %in% c_leg$method_keys))
  expect_false("enmpa" %in% c_leg$packages)
})

test_that("PP-03: untagged target-encoding lookalike emits zero heuristic credit; explicit meta routes exact MicciBarreca2001+Benito2023", {
  df <- data.frame(cat = factor(c("A", "A", "B", "B", "C", "C")), x = 1:6)
  te_plain <- list(
    data = transform(df, cat = c(0.6, 0.6, 0.4, 0.4, 0.5, 0.5)),
    encoded_cols = "cat",
    mapping = list(cat = c(A = 0.6, B = 0.4, C = 0.5)),
    prior = 0.5,
    method = "loo"
  )

  # Untagged legacy/lookalike plain list: zero heuristic match
  expect_null(attr(te_plain, "esmverse_meta"))
  expect_identical(class(te_plain), "list")
  c_plain <- expect_no_warning(esmverse_cite(te_plain, include_packages = FALSE))
  expect_identical(c_plain$method_keys, character(0))
  expect_identical(c_plain$keys, character(0))

  # Explicit esmverse_meta_v1 routes exact MicciBarreca2001 + Benito2023 (zero Breiner2015/Velazco2022)
  te_meta <- te_plain
  attr(te_meta, "esmverse_meta") <- list(
    schema = "esmverse_meta_v1",
    package = "fastesm",
    function_name = "esm_target_encode"
  )
  c_meta <- expect_no_warning(esmverse_cite(te_meta, include_packages = FALSE))
  expect_setequal(c_meta$method_keys, c("MicciBarreca2001", "Benito2023"))
  expect_false(any(c("Breiner2015", "Velazco2022", "Peterson2008", "Real2006") %in% c_meta$method_keys))
})

test_that("PP-03: real producers (esm_favourability, cons_audit_milp_solution, cons_compare_caz_milp, esm_cohort_bh, null_msr_test) route exact sets and plain manual_only outputs emit zero keys", {
  # 1. esm_favourability: plain vector = manual_only (0 keys); details = TRUE -> exact Real2006
  fit_stub <- structure(list(algorithm = "glm", prediction_scale = "probability"), class = "esm_fit")
  fav_vec <- fastesm::esm_favourability(c(0.2, 0.5, 0.8), fit_stub,
                                        effective_prior = 0.25, evidence = "Unweighted 25/100")
  expect_identical(esmverse_cite(fav_vec, include_packages = FALSE)$method_keys, character(0))
  fav_det <- fastesm::esm_favourability(c(0.2, 0.5, 0.8), fit_stub,
                                        effective_prior = 0.25, evidence = "Unweighted 25/100",
                                        details = TRUE)
  c_fav <- expect_no_warning(esmverse_cite(fav_det, include_packages = FALSE))
  expect_setequal(c_fav$method_keys, "Real2006")
  expect_false(any(c("Breiner2015", "Velazco2022") %in% c_fav$method_keys))
  expect_setequal(c_fav$packages, c("esmverse", "fastesm"))

  # 2. esm_calc_shape plain numeric return -> honestly manual_only (0 method_keys without meta)
  cal_df <- data.frame(a = c(0, 1, 2, 3, 4), b = c(1, 0, 2, 1, 3))
  prj_df <- data.frame(a = c(0.5, 5), b = c(0.5, 4))
  sh_plain <- fastesm::esm_calc_shape(cal_df, prj_df, metric = "euclidean")
  expect_null(attr(sh_plain, "esmverse_meta"))
  expect_identical(esmverse_cite(sh_plain, include_packages = FALSE)$method_keys, character(0))

  # 3. cons_audit_milp_solution (meta + legacy class fallback -> exact Hanson2025) & cons_compare_caz_milp (-> exact Moilanen2005)
  ids <- LETTERS[1:6]
  units <- data.frame(pu_id = ids, eligible = TRUE, mandatory = FALSE, area_km2 = 1)
  features <- data.frame(feature_id = "h1", source_id = "s1", target = 2)
  problem <- list(units = units, features = features,
                  amount = matrix(1, 6, dimnames = list(ids, "h1")),
                  sources = data.frame(source_id = "s1", invariant = TRUE, ssp = NA_character_))
  sol <- list(selected = stats::setNames(ids %in% c("A", "B"), ids),
              features = features, feasible = TRUE, solver_status = "timeout")
  aud <- fastcons::cons_audit_milp_solution(sol, problem)
  c_aud <- expect_no_warning(esmverse_cite(aud, include_packages = FALSE))
  expect_setequal(c_aud$method_keys, "Hanson2025")
  expect_false(any(c("Moilanen2005", "Breiner2015") %in% c_aud$method_keys))

  aud_leg <- aud
  attr(aud_leg, "esmverse_meta") <- NULL
  c_aud_leg <- expect_no_warning(esmverse_cite(aud_leg, include_packages = FALSE))
  expect_setequal(c_aud_leg$method_keys, "Hanson2025")

  cmp <- fastcons::cons_compare_caz_milp(stats::setNames(6:1, ids), aud)
  c_cmp <- expect_no_warning(esmverse_cite(cmp, include_packages = FALSE))
  expect_setequal(c_cmp$method_keys, c("Moilanen2005", "Hanson2025"))

  # 4. esm_cohort_bh -> exact Benjamini1995
  plan <- data.frame(species = c("a", "b"), design = "d1", algorithm = "rf",
                     test = "null", variable = "AUC", stringsAsFactors = FALSE)
  cbh <- fastesm::esm_cohort_bh(plan, transform(plan, p_high = c(0.01, 0.08)))
  c_bh <- expect_no_warning(esmverse_cite(cbh, include_packages = FALSE))
  expect_setequal(c_bh$method_keys, "Benjamini1995")
  expect_false("Breiner2015" %in% c_bh$method_keys)

  # 5. null_msr_test -> exact Wagner2015 + Dray2012 + Benjamini1995 (never Bauman2018)
  set.seed(16L)
  xy <- expand.grid(x = 1:5, y = 1:4)
  msr <- fastnulls::null_msr_test(stats::rnorm(20), stats::rnorm(20), xy, n_rep = 19L, seed = 1L)
  c_msr <- expect_no_warning(esmverse_cite(msr, include_packages = FALSE))
  expect_setequal(c_msr$method_keys, c("Wagner2015", "Dray2012", "Benjamini1995"))
  expect_false(any(c("Bauman2018", "Osborne2022", "Strona2014", "Breiner2015") %in% c_msr$method_keys))
})

test_that("PP-03: negative controls, missing optional peers, invalid key warning, nested lists, include_packages=FALSE, formats, file output, and zero-arg suite label", {
  # Unknown class / arbitrary object -> zero method keys, zero crash
  unk <- structure(list(a = 1), class = "completely_unknown_s3_class")
  c_unk <- expect_no_warning(esmverse_cite(unk, include_packages = FALSE))
  expect_identical(c_unk$method_keys, character(0))
  expect_identical(c_unk$keys, character(0))

  # Unknown / non-ESM-verse optional peer package in esmverse_meta warns cleanly without fabricating R_pkg entry
  ext_pkg <- structure(list(), esmverse_meta = list(
    schema = "esmverse_meta_v1", package = "not_an_esmverse_pkg", function_name = "foo"
  ))
  expect_warning(c_ext <- esmverse_cite(ext_pkg), "No ESM-verse software entry")
  expect_false("R_not_an_esmverse_pkg" %in% c_ext$keys)

  # Missing optional peer check: object citing an optional peer method works cleanly even if optional peer package is absent
  c_enp <- expect_no_warning(esmverse_cite(structure(list(), class = "esm_phylo_impute_niche"), include_packages = FALSE))
  expect_setequal(c_enp$method_keys, "Mondanaro2023")
  expect_false("RRgeo" %in% c_enp$packages)

  # Invalid bibliography key warning check via internal db integrity path
  orig_db <- get("bib_db", envir = esmverse:::.esmverse_cache, inherits = FALSE)
  on.exit(assign("bib_db", orig_db, envir = esmverse:::.esmverse_cache), add = TRUE)
  assign("bib_db", orig_db[setdiff(names(orig_db), "Real2006")], envir = esmverse:::.esmverse_cache)
  fav_fake <- structure(list(), esmverse_meta = list(
    schema = "esmverse_meta_v1", package = "fastesm", function_name = "esm_favourability"
  ))
  expect_warning(c_miss <- esmverse_cite(fav_fake, include_packages = FALSE), "Unresolved bibliography key.*Real2006")
  expect_identical(c_miss$method_keys, character(0))
  assign("bib_db", orig_db, envir = esmverse:::.esmverse_cache)

  # Nested mixed plain list container traverses elements cleanly with exact union
  nested <- list(
    list(structure(list(), class = "esm_proc")),
    list(structure(list(), class = "cons_milp_audit")),
    unk
  )
  c_nest <- expect_no_warning(esmverse_cite(nested, include_packages = FALSE))
  expect_setequal(c_nest$method_keys, c("Peterson2008", "AriasGiraldo2024", "Hanson2025"))
  expect_false(any(grepl("^R_", c_nest$keys)))

  # Zero-argument suite-wide bibliography clearly distinguishes itself in print()
  c0 <- esmverse_cite(format = "both")
  p0 <- paste(utils::capture.output(print(c0)), collapse = "\n")
  expect_true(grepl("Suite-Wide Bibliography", p0, fixed = TRUE))
  expect_setequal(c0$method_keys, c("Breiner2015", "Breiner2018"))
  expect_setequal(c0$packages, c("bivrfexact", "esmverse", "fastbiodiv", "fastcons", "fastesm", "fastnulls", "fastrelief"))

  # File output works for text, bibtex, both
  for (fmt in c("text", "bibtex", "both")) {
    tf <- tempfile(fileext = ".txt")
    on.exit(unlink(tf), add = TRUE)
    esmverse_cite(nested, format = fmt, file = tf, include_packages = FALSE)
    expect_true(file.exists(tf) && file.info(tf)$size > 50)
  }

  # Invalid file argument rejected cleanly
  expect_error(esmverse_cite(file = ""), "non-empty path")
  expect_error(esmverse_cite(file = NA_character_), "non-empty path")
})
