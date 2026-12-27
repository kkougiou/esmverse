# esmverse <img src="man/figures/logo.png" align="right" height="138" alt="esmverse hex logo" />

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25688062.svg)](https://doi.org/10.5281/zenodo.25688062)

**Website:** [kkougiou.github.io/esmverse](https://kkougiou.github.io/esmverse/) · [Get started](https://kkougiou.github.io/esmverse/articles/esmverse.html) · [Reference](https://kkougiou.github.io/esmverse/reference/index.html) · [Case Studies](https://kkougiou.github.io/esmverse/articles/01-case-study-rare-species-to-odmap.html)

`esmverse` is the umbrella loader, environment diagnostics helper (`esmverse_sitrep()`), object-driven citation generator (`esmverse_cite()`), and Crete Virtual Flora tutorial dataset (`crete_load_env()`) for the seven-package **ESM-verse** ecological modelling suite. Attaching `library(esmverse)` loads all six compiled C++17 / OpenMP component packages in dependency order over shared `terra`, `sf`, `ape`, and 64-bit `esm_cube` structures.

<div align="center" style="text-align: center; margin: 1.25rem 0 1.45rem 0;">
<div style="margin-bottom: 6px;">
<a href="https://kkougiou.github.io/esmverse/" title="esmverse 2.4.0: Suite Hub, Diagnostics, Citations &amp; Crete Virtual Flora" style="display: inline-block; margin: 3px 6px; text-decoration: none;"><img src="man/figures/logo.png" height="118" alt="esmverse package hex logo" style="height: 118px; width: auto; display: inline-block; border: none; box-shadow: none; background: transparent;" /></a>
<a href="https://kkougiou.github.io/bivrfexact/" title="bivrfexact 1.1.0: Exact Compiled Bivariate Random Forests, Shapley &amp; ALE" style="display: inline-block; margin: 3px 6px; text-decoration: none;"><img src="man/figures/hex_bivrfexact.png" height="118" alt="bivrfexact package hex logo" style="height: 118px; width: auto; display: inline-block; border: none; box-shadow: none; background: transparent;" /></a>
<a href="https://kkougiou.github.io/fastesm/" title="fastesm 2.4.0: End-to-End Bivariate Ensembles of Small Models" style="display: inline-block; margin: 3px 6px; text-decoration: none;"><img src="man/figures/hex_fastesm.png" height="118" alt="fastesm package hex logo" style="height: 118px; width: auto; display: inline-block; border: none; box-shadow: none; background: transparent;" /></a>
<a href="https://kkougiou.github.io/fastnulls/" title="fastnulls 1.2.0: Spatial, Environmental &amp; Community Null Models" style="display: inline-block; margin: 3px 6px; text-decoration: none;"><img src="man/figures/hex_fastnulls.png" height="118" alt="fastnulls package hex logo" style="height: 118px; width: auto; display: inline-block; border: none; box-shadow: none; background: transparent;" /></a>
</div>
<div>
<a href="https://kkougiou.github.io/fastbiodiv/" title="fastbiodiv 2.3.1: Bit-Packed Alpha/Beta/Zeta Diversity, CANAPE &amp; Hotspots" style="display: inline-block; margin: 3px 6px; text-decoration: none;"><img src="man/figures/hex_fastbiodiv.png" height="118" alt="fastbiodiv package hex logo" style="height: 118px; width: auto; display: inline-block; border: none; box-shadow: none; background: transparent;" /></a>
<a href="https://kkougiou.github.io/fastcons/" title="fastcons 1.3.1: Climate Velocity, Connectivity, IUCN, EDGE2 &amp; Prioritisation" style="display: inline-block; margin: 3px 6px; text-decoration: none;"><img src="man/figures/hex_fastcons.png" height="118" alt="fastcons package hex logo" style="height: 118px; width: auto; display: inline-block; border: none; box-shadow: none; background: transparent;" /></a>
<a href="https://kkougiou.github.io/fastrelief/" title="fastrelief 2.2.1: SwissTopo Imhof Relief Cartography &amp; Diagnostic Plots" style="display: inline-block; margin: 3px 6px; text-decoration: none;"><img src="man/figures/hex_fastrelief.png" height="118" alt="fastrelief package hex logo" style="height: 118px; width: auto; display: inline-block; border: none; box-shadow: none; background: transparent;" /></a>
</div>
</div>

## Packages in the Suite

| Package | Focus | Website |
| :--- | :--- | :--- |
| **`bivrfexact`** | Exact compiled bivariate Random Forest projection, Shapley & ALE | [kkougiou.github.io/bivrfexact](https://kkougiou.github.io/bivrfexact/) |
| **`fastnulls`** | Spatial SDM, spectral (MSR), and community null models | [kkougiou.github.io/fastnulls](https://kkougiou.github.io/fastnulls/) |
| **`fastesm`** | End-to-end Ensembles of Small Models, extrapolation, dispersal & ODMAP | [kkougiou.github.io/fastesm](https://kkougiou.github.io/fastesm/) |
| **`fastbiodiv`** | Alpha/beta/zeta diversity, CANAPE, bioregions, `Gi*`, fragmentation & PAs | [kkougiou.github.io/fastbiodiv](https://kkougiou.github.io/fastbiodiv/) |
| **`fastcons`** | Climate/biotic velocity, refugia, connectivity, IUCN screening, `EDGE2` & prioritisation | [kkougiou.github.io/fastcons](https://kkougiou.github.io/fastcons/) |
| **`fastrelief`** | Imhof topographic relief maps, palettes, and diagnostic plots | [kkougiou.github.io/fastrelief](https://kkougiou.github.io/fastrelief/) |

## Ecosystem Architecture

<a href="https://kkougiou.github.io/esmverse/reference/figures/esmverse_architecture.svg" target="_blank" rel="noopener" title="Open full-resolution vector schematic in a new tab">
<img src="man/figures/esmverse_architecture.svg" class="esm-hero-diagram" alt="Seven-package ecosystem architecture of esmverse 2.4.0 coordinating bivrfexact 1.1.0, fastnulls 1.2.0, fastesm 2.4.0, fastbiodiv 2.3.1, fastcons 1.3.1, and fastrelief 2.2.1 across shared SpatRaster, sf, phylo, and 64-bit esm_cube data structures with object-driven esmverse_cite() references" width="100%" />
</a>

## Installation

Install the complete suite from R-universe (**R >= 4.4.0**; pre-built binaries avoid local compilation):

```r
install.packages("esmverse", repos = c(
  "https://kkougiou.r-universe.dev", "https://cloud.r-project.org"
))
```

<details>
<summary>Alternative installation (GitHub source, platform tools, and release archives)</summary>

**GitHub source (once public; install in dependency order):**

```r
install.packages("remotes", repos = "https://cloud.r-project.org")
cran <- "https://cloud.r-project.org"
remotes::install_github("kkougiou/bivrfexact@main", repos = cran, upgrade = "never")
remotes::install_github("kkougiou/fastnulls@main", repos = cran, upgrade = "never")
remotes::install_github("kkougiou/fastrelief@main", repos = cran, upgrade = "never")
remotes::install_github("kkougiou/fastbiodiv@main", repos = cran, upgrade = "never")
remotes::install_github("kkougiou/fastesm@main", repos = cran, upgrade = "never")
remotes::install_github("kkougiou/fastcons@main", repos = cran, upgrade = "never")
remotes::install_github("kkougiou/esmverse@main", repos = cran, upgrade = "never")
```

**Source-build tools:** Windows requires Rtools matching your R version; macOS requires Xcode Command Line Tools and matching GNU Fortran (`gfortran`); Linux requires R development headers, `make`, a C++17 compiler, Fortran, GDAL/GEOS/PROJ/UDUNITS libraries, and FreeType/Fontconfig/HarfBuzz/FriBidi/PNG/JPEG/TIFF/WebP headers for `ragg`.

**Archived release tarballs (`esmverse 2.4.0`):** Download the `R CMD build` source archives from the [GitHub releases](https://github.com/kkougiou/esmverse/releases) or Zenodo records, verify checksums, install CRAN prerequisites first, and install in dependency order:

```r
install.packages(
  c("Rcpp", "ape", "digest", "ggplot2", "ggspatial", "gtable", "ranger", "sf", "terra"),
  repos = "https://cloud.r-project.org"
)
install.packages("path/to/bivrfexact_1.1.0.tar.gz", repos = NULL, type = "source")
install.packages("path/to/fastnulls_1.2.0.tar.gz", repos = NULL, type = "source")
install.packages("path/to/fastrelief_2.2.1.tar.gz", repos = NULL, type = "source")
install.packages("path/to/fastbiodiv_2.3.1.tar.gz", repos = NULL, type = "source")
install.packages("path/to/fastesm_2.4.0.tar.gz", repos = NULL, type = "source")
install.packages("path/to/fastcons_1.3.1.tar.gz", repos = NULL, type = "source")
install.packages("path/to/esmverse_2.4.0.tar.gz", repos = NULL, type = "source")
```

For production scripts or downstream packages, depend only on the individual component package(s) you need. Check each component's release notes for experimental functions.

</details>

## Minimal Example

Attach the suite, check runtime diagnostics, map simulated baseline richness across Crete over 250 m relief, and generate verified references directly from the returned objects (uses `Palatino Linotype`; for PDF export use `grDevices::cairo_pdf()`):

```r
library(esmverse)
library(terra)

esmverse_sitrep()

env <- crete_load_env(include_relief = TRUE)
data("crete_community_probs", "crete_tree", "crete_boundary", package = "esmverse")

tmpl <- env$current[[1L]]
cur_prob <- do.call(c, lapply(seq_len(ncol(crete_community_probs$present)), function(j) {
  r <- rast(tmpl)
  vals <- rep(NA_real_, ncell(r))
  vals[crete_community_probs$cells] <- crete_community_probs$present[, j]
  values(r) <- vals
  names(r) <- colnames(crete_community_probs$present)[j]
  r
}))

cube_cur <- biodiv_as_cube(
  cur_prob >= 0.45, valid_cells = crete_community_probs$cells, binary_policy = "strict_binary"
)
alpha_res <- biodiv_alpha(cube_cur, tree = crete_tree, as_raster = TRUE, n_threads = 1L)

rel_crete <- biodiv_relief(
  env$relief, relief_style = "hypso_swiss", sea_style = "coastal",
  z_factor = 3.2, shade_k = c(0.24, 0.92), local_relief_radius_m = 3000, n_threads = 1L
)
mp_sr <- biodiv_map_continuous(
  alpha_res$raster[["SR"]], relief = rel_crete, boundary = crete_boundary,
  palette = rev(biodiv_palette("spectral_diverging", 100L)),
  limits = c(0, 6), breaks = c(0, 2, 4, 6), overlay_alpha = 0.66,
  legend_title = "Virtual flora local species richness (0 to 6 taxa)",
  furniture_loc = "bl", font_family = "Palatino Linotype", n_threads = 1L
)

mp_sr$plot
refs <- esmverse_cite(alpha_res, mp_sr, format = "text")
head(refs$text, 4L)
```

<img src="man/figures/esmverse_quickstart_preview.svg" alt="Swiss-style Imhof 250 m relief map of Crete draped with baseline local species richness across the 12 simulated taxa of the Crete Virtual Flora, showing haloed labels for Lefka Ori, Mt. Psiloritis, Mt. Dikti, the Cretan Sea, and the Libyan Sea, a 25 km scalebar and north arrow, and a frame-locked bottom colour bar" width="100%" />

*Crete baseline species-richness plate produced above (`biodiv_verify_map(mp_sr)$pass == TRUE`; simulated flora over 250 m topography derived from Copernicus WorldDEM™-90).*

## Ecosystem & Interoperability

The ESM-verse builds gratefully upon the broader R and Julia spatial-ecology community (`terra`, `sf`, `ape`, `Rcpp`, `ranger`, `randomForest`, `ecospat`, `biomod2`, `flexsdm`, `CAST`, `blockCV`, `canaper`, `phyloregion`, `phylospatial`, `nullcat`, `divraster`, `picante`, `FD`, `fundiversity`, `sfdep`, `VoCC`, `Circuitscape.jl`, `Omniscape.jl`, `prioritizr`, and `tidyterra`) and is designed to interoperate with those packages without replacing them.

Cross-package interoperability demonstrations and external ecosystem bridges are documented in [Case Study 3: Interoperability and ecosystem bridges](https://kkougiou.github.io/esmverse/articles/03-scaling-interop-and-benchmarks.html). Call `esmverse_cite()` on any recognised result object (or with no arguments for the full reference library) to emit verified BibTeX and plain-text citations.

## Documentation

- [Package website](https://kkougiou.github.io/esmverse/) · [Get started with esmverse](https://kkougiou.github.io/esmverse/articles/esmverse.html)
- [1. Rare species to spatial nulls and ODMAP v1.0](https://kkougiou.github.io/esmverse/articles/01-case-study-rare-species-to-odmap.html)
- [2. Crete flora to CANAPE, refugia, and 30x30](https://kkougiou.github.io/esmverse/articles/02-case-study-flora-canape-to-30x30.html)
- [3. Interoperability and ecosystem bridges](https://kkougiou.github.io/esmverse/articles/03-scaling-interop-and-benchmarks.html)
- [Function & Dataset Reference](https://kkougiou.github.io/esmverse/reference/index.html) · [Changelog](https://kkougiou.github.io/esmverse/news/index.html)

## Data Attribution & Licence

The bundled 250 m Crete elevation surface (`inst/extdata/crete_relief.tif`, loaded via `crete_load_env(include_relief = TRUE)`) uses modified Copernicus data. All Crete Virtual Flora species occurrences, community probabilities, phylogenies, traits, IUCN categories, climate projections, and reserve boundaries are simulated teaching datasets.

produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.

The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.

GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.

Licensed under **GNU GPL v3.0 only** (`GPL-3` / SPDX `GPL-3.0-only`). See `inst/COPYRIGHTS` for third-party data and embedded webfont notices.
