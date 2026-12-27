# esmverse 2.4.0

* Added `crete_load_env(include_relief = TRUE)` (export count `4 -> 5`) and
  consolidated the single authoritative 250 m Copernicus DEM GLO-90 relief
  surface (`inst/extdata/crete_relief.tif`, modified WorldDEM™-90 data with
  Article 6(b), 6(c) and 6(e) notices in `inst/COPYRIGHTS`)
  into `esmverse`, removing duplicated copies from downstream article folders.
* Extended `esmverse_cite()` and `inst/references/esmverse_methods.bib` across
  the full 161-export surface of the seven ESM-verse packages, including
  conditional metadata routing for `esm_select_predictors()`, `esm_aoa()`,
  `esm_clean_occurrences()`, `esm_simulate_dispersal()`, `esm_niche_overlap()`,
  `esm_niche_truncation()`, `esm_sample_pseudoabs()`, `esm_proc()`,
  `esm_favourability(..., details = TRUE)`, `null_landscape()`,
  `biodiv_functional()`, `biodiv_hotspots()`, `biodiv_gstar()`,
  `biodiv_connectivity()`, `biodiv_climate_stability()`, `biodiv_iucn_critb()`,
  `biodiv_iucn_projected()`, `biodiv_edge()`, `biodiv_prioritize()`,
  `cons_audit_milp_solution()`, and `fastrelief` relief and palette layers.
* Added a self-contained CRAN `Get started` vignette (`vignettes/esmverse.Rmd`)
  and three cross-package Crete Virtual Flora website case studies covering
  single-species modelling to ODMAP v1.0, multi-species CANAPE to 30x30
  conservation planning, and multi-ecosystem interoperability and benchmarks.
* Minimum compatible core versions checked by `esmverse_sitrep()` are
  `bivrfexact 1.1.0`, `fastnulls 1.2.0`, `fastrelief 2.2.0`, `fastesm 2.4.0`,
  `fastbiodiv 2.3.0`, and `fastcons 1.3.0` (compatible with patch updates
  `fastrelief 2.2.1`, `fastbiodiv 2.3.1`, and `fastcons 1.3.1`).
* Public release of the seven-package ESM-verse suite licensed under GNU GPL
  v3.0 only (`GPL-3` / SPDX `GPL-3.0-only`).
* `null_msr_test()` fits the spatial kernel to the randomised field, with
  explicit alternatives `graph = "inv_dist"` and `graph = "knn"`.
* Curveball randomisation scales trades with post-filter presences; pass
  `burnin_trades` and `thin_trades` explicitly when reproducing legacy fixed
  trade counts.
* Validate externally solved mixed-integer linear programming incumbents with
  `cons_audit_milp_solution()` before comparing ranked selections with
  `cons_compare_caz_milp()`.

# esmverse 2.3.0

* Synchronised software references with package citations and recorded package
  versions where available.
* Credited `randomForest` and `ranger` according to recorded fit metadata,
  suppressed the SFBI reference when evaluation disables that metric, and
  included a methodological reference for regularised QDA.

# esmverse 2.2.0

* Updated suite metadata routing for additional bivariate learners, prediction
  scales, bit-packed biodiversity range cubes, and biotic velocity routines.
* Expanded the bundled methodological BibTeX reference library.

# esmverse 2.1.1

* Updated package citation and attribution metadata.

# esmverse 2.1.0

* Updated minimum supported component versions and citation routing for
  climate exposure, analogue velocity, biotic refugia, and climate stability.
* Recorded shared bit-packed range-cube metadata in result objects.

# esmverse 2.0.0

* Attaches all six core packages in dependency order and reports installed
  versions, namespace conflicts, OpenMP availability, and recommended thread
  limits via `esmverse_sitrep()`.
* Extended `esmverse_cite()` to emit primary methodological and software
  citations directly from returned result objects.

# esmverse 1.1.0

* Added object-driven citations for individual result objects and lists of
  results.

# esmverse 1.0.0

* Initial umbrella loader and inspection utilities for the ecological
  modelling suite.
