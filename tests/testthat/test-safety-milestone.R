test_that("the umbrella identifies the suite release and its methods", {
  report <- esmverse_sitrep()
  expect_identical(report$milestone, "2.4.0")
  expect_true(all(report$packages$minimum_met))
  expect_identical(report$packages$minimum_version,
                   c("1.1.0", "1.2.0", "2.2.0", "2.4.0", "2.3.0", "1.3.0"))
  set.seed(16)
  xy <- expand.grid(x = 1:6, y = 1:4)
  msr <- fastnulls::null_msr_test(rnorm(24), rnorm(24), xy, n_rep = 49L)
  cite <- esmverse_cite(msr, format = "both")
  expect_true(all(c("Wagner2015", "Benjamini1995", "Dray2012") %in% cite$method_keys))
  expect_true("null_msr_test" %in% cite$methods_detected)
  expect_true("fastnulls" %in% cite$packages)
  ids <- LETTERS[1:10]
  units <- data.frame(pu_id = ids, eligible = TRUE, mandatory = FALSE, area_km2 = 1)
  features <- data.frame(feature_id = "habitat", source_id = "map1", target = 2)
  problem <- list(units = units, features = features,
                  amount = matrix(1, 10, dimnames = list(ids, "habitat")),
                  sources = data.frame(source_id = "map1", invariant = TRUE))
  sol <- list(selected = stats::setNames(ids %in% c("A", "D"), ids),
              features = features, solver_status = "timeout", feasible = TRUE)
  audit <- fastcons::cons_audit_milp_solution(sol, problem)
  comparison <- fastcons::cons_compare_caz_milp(stats::setNames(10:1, ids), audit)
  credit <- esmverse_cite(audit, comparison, format = "both")
  expect_true(all(c("cons_audit_milp_solution", "cons_compare_caz_milp") %in% credit$methods_detected))
  expect_true("Moilanen2005" %in% credit$method_keys)
  expect_true("fastcons" %in% credit$packages)
  expect_equal(comparison$area_matched_jaccard, 1/3)
})
