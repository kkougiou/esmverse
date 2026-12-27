test_that("Results identify the applicable climate and refugia methods", {
  fixtures <- list(
    structure(list(metadata = list(method = "mce", metric = "sigma", warm_penalty = 2)),
              class = "biodiv_vocc"),
    structure(list(metadata = list(mode = "distribution")), class = "biodiv_biotic_velocity"),
    structure(list(), class = "biodiv_biotic_refugia"),
    structure(list(), class = "biodiv_climate_stability"),
    structure(list(), class = "biodiv_climate_rep"),
    structure(list(metadata = list(metric = "cnfa")), class = "esm_niche_exposure")
  )
  result <- esmverse_cite(fixtures, include_packages = FALSE)
  expect_true(all(c("Dobrowski2016", "McGuire2016", "Mahony2017", "Carroll2015",
                    "Ordonez2013", "Smith2026enmSdmX", "Liu2025BioticVelocity", "Owens2019",
                    "Mingarro2018", "Mingarro2021", "He2026climniche", "Rinnan2019") %in%
                  result$method_keys))
  expect_false("Smith2023enmSdmX" %in% result$method_keys)
  expect_true(all(c("fastcons", "fastesm") %in% result$packages))
  expect_match(result$bibtex[["Mingarro2021"]], "year = \\{2021\\}")
  expect_false("Liu2025BioticVelocity" %in% esmverse_cite(fixtures[[2L]])$method_keys)
  expect_false(any(c("GarciaMolinos2019", "Loarie2009", "Burrows2011", "Hamann2015") %in%
                     esmverse_cite(fixtures[[1L]], include_packages = FALSE)$method_keys))
})

test_that("packed draws retain sampler citation and report the shared data format", {
  x <- rbind(c(1L, 0L, 0L, 1L), c(0L, 1L, 0L, 1L),
             c(0L, 1L, 1L, 0L), c(1L, 0L, 1L, 0L))
  community <- fastbiodiv::biodiv_as_bitmat(x)
  draws <- fastnulls::null_randomize(community, method = "curveball", output = "bitpacked",
                                      n_rep = 2L, burnin_trades = 25L, thin_trades = 7L, seed = 41L)
  result <- esmverse_cite(draws)
  expect_true("Strona2014" %in% result$method_keys)
  expect_identical(result$extensions, "esmverse_bitmat_v1")
  expect_identical(esmverse_cite(draws$matrices[[1L]])$extensions, "esmverse_bitmat_v1")
  expect_length(esmverse_cite(community)$method_keys, 0L)
})
