##============================================================================##
## Build Crete Virtual Flora Datasets for ESM-verse
##
## Provenance:
##   - Topography: modified Copernicus DEM GLO-90, 250 m in EPSG:2100.
##     The 1 km land mask supplies the coastline geometry. See inst/COPYRIGHTS
##     for the licence and the Article 6(e) downstream obligations.
##
## produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
##
## The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
##
## GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
##
##   - Climate, occurrences, species, phylogeny, traits, reserves: 100% seeded
##     synthetic/virtual ecological fixtures (never real Cretan occurrences or
##     redistributed WorldClim rasters).
##============================================================================##

suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(ape)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(tibble)
})

## Paths and deterministic setup ----
root_dir <- normalizePath(".", mustWork = TRUE)
dem_src <- file.path(root_dir, "inst", "extdata", "crete_relief.tif")
if (!file.exists(dem_src)) {
  stop("Canonical Copernicus GLO-90 relief input not found at: ", dem_src, call. = FALSE)
}
pkg_stage <- root_dir
data_dir <- file.path(pkg_stage, "data")
ext_dir <- file.path(pkg_stage, "inst", "extdata")
dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(ext_dir, recursive = TRUE, showWarnings = FALSE)

set.seed(20261217L)

## Aggregate Copernicus GLO-90 DEM to 1 km grid ----
dem_250 <- terra::rast(dem_src)
dem_1000 <- terra::aggregate(dem_250, fact = 4L, fun = "mean", na.rm = TRUE)
names(dem_1000) <- "elev"

land_mask <- !is.na(dem_1000)
land_cells <- which(terra::values(land_mask, mat = FALSE))
xy_land <- as_tibble(terra::xyFromCell(dem_1000, land_cells)) |>
  mutate(
    cell = land_cells,
    elev = terra::values(dem_1000, mat = FALSE)[land_cells]
  )

# Normalised horizontal coordinates across Crete (west = 0, east = 1)
x_norm <- (xy_land$x - min(xy_land$x)) / (max(xy_land$x) - min(xy_land$x))
y_norm <- (xy_land$y - min(xy_land$y)) / (max(xy_land$y) - min(xy_land$y))

## Derive topographic and seeded synthetic climatic predictors ----
slope_r <- terra::terrain(dem_1000, v = "slope", unit = "degrees")
slope_r[is.na(slope_r) & land_mask] <- 0
aspect_r <- terra::terrain(dem_1000, v = "aspect", unit = "radians")
north_r <- cos(aspect_r)
north_r[is.na(north_r) & land_mask] <- 0

# Smooth spatial harmonics for realistic synoptic climate and substrate gradients
field_a <- 0.55 * sin(2 * pi * x_norm * 1.4 + 0.4) + 0.45 * cos(2 * pi * y_norm * 1.8)
field_b <- 0.60 * cos(2 * pi * x_norm * 2.1 - 0.7) + 0.40 * sin(2 * pi * y_norm * 1.5 + 0.3)

# Synthetic coastal-highway and valley access corridor (northern coast + central valley)
road_pts <- tibble(
  x = seq(min(xy_land$x) + 12000, max(xy_land$x) - 12000, length.out = 24),
  y = min(xy_land$y) +
    (max(xy_land$y) - min(xy_land$y)) *
      (0.68 - 0.14 * sin(seq(0, pi, length.out = 24)))
)
dist_road_km <- map_dbl(
  seq_len(nrow(xy_land)),
  \(i) min(sqrt((xy_land$x[i] - road_pts$x)^2 + (xy_land$y[i] - road_pts$y)^2)) / 1000
)

# Baseline predictors (including strongly collinear temp_warm to test VIF/correlation screening)
temp_val <- 18.8 - 0.0061 * xy_land$elev - 0.85 * y_norm + 0.65 * x_norm + 0.35 * field_a
temp_warm_val <- temp_val + 7.4 + 0.45 * x_norm + rnorm(nrow(xy_land), 0, 0.18)
prec_val <- pmax(
  320,
  920 + 0.18 * xy_land$elev - 560 * x_norm + 110 * y_norm + 85 * field_b
)
aridity_val <- prec_val / (temp_val + 10)
soil_ph_val <- pmin(8.2, pmax(5.8, 7.15 + 0.42 * field_b - 0.25 * field_a + 0.00018 * xy_land$elev))

make_layer <- function(vals, nm) {
  r <- terra::rast(dem_1000)
  v <- rep(NA_real_, terra::ncell(r))
  v[land_cells] <- vals
  terra::values(r) <- round(v, 3)
  names(r) <- nm
  r
}

crete_env_cur <- c(
  make_layer(temp_val, "temp"),
  make_layer(temp_warm_val, "temp_warm"),
  make_layer(prec_val, "prec"),
  make_layer(aridity_val, "aridity"),
  terra::mask(round(slope_r, 2), land_mask),
  terra::mask(round(north_r, 3), land_mask),
  make_layer(soil_ph_val, "soil_ph"),
  make_layer(dist_road_km, "dist_road")
)
names(crete_env_cur) <- c(
  "temp",
  "temp_warm",
  "prec",
  "aridity",
  "slope",
  "northness",
  "soil_ph",
  "dist_road"
)

## Four synthetic future climate scenarios (2 GCMs x 2 SSPs, 2071-2100) ----
scenario_specs <- tibble(
  scenario = c("gcm1_ssp245", "gcm2_ssp245", "gcm1_ssp585", "gcm2_ssp585"),
  gcm = c("GCM1", "GCM2", "GCM1", "GCM2"),
  ssp = c("SSP245", "SSP245", "SSP585", "SSP585"),
  dt_base = c(1.75, 2.25, 3.55, 4.35),
  dt_east = c(0.25, 0.45, 0.55, 0.85),
  dp_mult = c(0.92, 0.86, 0.82, 0.74),
  dp_east = c(-0.04, -0.07, -0.08, -0.12)
)

build_future_climate <- function(row_i) {
  sp <- scenario_specs[row_i, ]
  t_f <- temp_val + sp$dt_base + sp$dt_east * x_norm + 0.15 * field_a
  tw_f <- temp_warm_val + sp$dt_base * 1.12 + sp$dt_east * x_norm
  p_f <- pmax(210, prec_val * (sp$dp_mult + sp$dp_east * x_norm))
  a_f <- p_f / (t_f + 10)
  out <- c(
    make_layer(t_f, paste0(sp$scenario, "__temp")),
    make_layer(tw_f, paste0(sp$scenario, "__temp_warm")),
    make_layer(p_f, paste0(sp$scenario, "__prec")),
    make_layer(a_f, paste0(sp$scenario, "__aridity"))
  )
  out
}

crete_future_clim <- do.call(c, map(seq_len(nrow(scenario_specs)), build_future_climate))

# Save compact 32-bit float GeoTIFFs with deflate compression for CRAN-safe bundling
terra::writeRaster(
  crete_env_cur,
  file.path(ext_dir, "crete_env_current.tif"),
  overwrite = TRUE,
  datatype = "FLT4S",
  gdal = c("COMPRESS=DEFLATE", "ZLEVEL=9", "PREDICTOR=3")
)
terra::writeRaster(
  crete_future_clim,
  file.path(ext_dir, "crete_env_future.tif"),
  overwrite = TRUE,
  datatype = "FLT4S",
  gdal = c("COMPRESS=DEFLATE", "ZLEVEL=9", "PREDICTOR=3")
)

## Build rooted ultrametric phylogeny (neo- and palaeo-endemic clades) ----
# Clade B (palaeo-relicts, deep long branches): Creta_samariae, Creta_chaniensis, Creta_gramvousae
# Clade C (mid-elevation regional endemics): Creta_lasithii, Creta_sitiae, Creta_messarae,
#                                            Creta_rethymnii, Creta_heraklii
# Clade A (alpine young neo-endemics, short tips): Creta_lefkensis, Creta_psiloritica,
#                                                  Creta_diktiana, Creta_orophila
newick_str <- paste0(
  "((Creta_samariae:42.0,(Creta_chaniensis:31.0,Creta_gramvousae:31.0):11.0):18.0,",
  "(((Creta_sitiae:16.0,Creta_lasithii:16.0):14.0,",
  "(Creta_messarae:19.0,(Creta_rethymnii:12.0,Creta_heraklii:12.0):7.0):11.0):18.0,",
  "((Creta_lefkensis:2.4,Creta_orophila:2.4):1.8,",
  "(Creta_psiloritica:2.1,Creta_diktiana:2.1):2.1):43.8):12.0);"
)
crete_tree <- ape::read.tree(text = newick_str)
stopifnot(ape::is.ultrametric(crete_tree, tol = 1e-6))

# Posterior set of 10 slightly perturbed ultrametric trees via bounded node-age jitter
jitter_ultrametric <- function(tree, sd_frac = 0.08) {
  n_tip <- length(tree$tip.label)
  ages <- ape::branching.times(tree)
  new_ages <- ages
  # Perturb non-root internal node heights while preserving strict parent > child ordering
  order_nodes <- order(ages)
  for (idx in order_nodes) {
    nd <- as.integer(names(ages)[idx])
    if (nd == n_tip + 1L) {
      next
    }
    parent_edge <- which(tree$edge[, 2] == nd)
    parent_nd <- tree$edge[parent_edge, 1]
    child_nds <- tree$edge[tree$edge[, 1] == nd, 2]
    child_max <- max(ifelse(child_nds <= n_tip, 0, new_ages[as.character(child_nds)]))
    parent_age <- new_ages[as.character(parent_nd)]
    lo <- child_max + 0.15 * (ages[idx] - child_max)
    hi <- parent_age - 0.15 * (parent_age - ages[idx])
    cand <- ages[idx] * exp(rnorm(1, 0, sd_frac))
    new_ages[idx] <- min(hi, max(lo, cand))
  }
  out <- tree
  for (e in seq_len(nrow(out$edge))) {
    p_age <- new_ages[as.character(out$edge[e, 1])]
    c_nd <- out$edge[e, 2]
    c_age <- if (c_nd <= n_tip) 0 else new_ages[as.character(c_nd)]
    out$edge.length[e] <- p_age - c_age
  }
  out
}

crete_trees <- map(seq_len(10L), \(k) jitter_ultrametric(crete_tree, sd_frac = 0.09))
class(crete_trees) <- "multiPhylo"
stopifnot(all(map_lgl(crete_trees, \(tr) ape::is.ultrametric(tr, tol = 1e-6))))

## Define 12 virtual endemic plant niches, traits, and preliminary IUCN status ----
env_df <- as_tibble(terra::extract(crete_env_cur, land_cells)) |>
  bind_cols(xy_land |> select(cell, x, y, elev)) |>
  mutate(x_norm = x_norm, y_norm = y_norm)

species_specs <- tibble(
  species = c(
    "Creta_orophila",
    "Creta_lefkensis",
    "Creta_psiloritica",
    "Creta_diktiana",
    "Creta_samariae",
    "Creta_chaniensis",
    "Creta_gramvousae",
    "Creta_lasithii",
    "Creta_sitiae",
    "Creta_messarae",
    "Creta_rethymnii",
    "Creta_heraklii"
  ),
  clade = c(
    "Alpine_neo",
    "Alpine_neo",
    "Alpine_neo",
    "Alpine_neo",
    "Western_palaeo",
    "Western_palaeo",
    "Western_palaeo",
    "Regional_endemic",
    "Regional_endemic",
    "Regional_endemic",
    "Regional_endemic",
    "Regional_endemic"
  ),
  t_opt = c(9.5, 9.0, 9.2, 10.2, 13.8, 15.2, 17.5, 13.5, 16.8, 17.8, 15.5, 16.4),
  t_sd = c(2.4, 2.2, 2.1, 2.3, 2.2, 2.4, 1.9, 2.5, 2.3, 2.4, 2.5, 2.6),
  p_opt = c(1150, 1280, 1180, 940, 1120, 1050, 820, 860, 560, 620, 900, 740),
  p_sd = c(240, 230, 230, 210, 210, 210, 180, 200, 170, 180, 210, 210),
  ph_opt = c(7.4, 7.5, 7.6, 7.5, 7.3, 6.8, 7.6, 7.4, 7.7, 7.2, 7.0, 7.3),
  x_center = c(0.45, 0.19, 0.48, 0.72, 0.17, 0.22, 0.08, 0.76, 0.90, 0.54, 0.36, 0.62),
  x_sd = c(0.32, 0.11, 0.11, 0.12, 0.09, 0.13, 0.09, 0.14, 0.12, 0.20, 0.16, 0.18),
  n_occ = c(52L, 28L, 30L, 24L, 14L, 22L, 12L, 32L, 26L, 46L, 38L, 42L),
  iucn = c("VU", "EN", "EN", "EN", "CR", "VU", "CR", "VU", "EN", "NT", "LC", "LC"),
  sla = c(9.2, 8.4, 8.8, 9.6, 14.5, 16.2, 11.4, 12.1, 10.3, 13.8, 15.1, 14.2),
  seed_mass = c(1.8, 1.5, 1.6, 1.9, 5.4, 4.8, 3.9, 2.7, 2.3, 3.1, 3.5, 2.9),
  height_cm = c(14, 11, 12, 16, 42, 48, 22, 26, 19, 34, 38, 31)
)

compute_true_suit <- function(sp_row, df) {
  lp <- -0.5 *
    ((df$temp - sp_row$t_opt) / sp_row$t_sd)^2 -
    0.5 * ((df$prec - sp_row$p_opt) / sp_row$p_sd)^2 -
    0.35 * ((df$soil_ph - sp_row$ph_opt) / 0.55)^2 -
    0.5 * ((df$x_norm - sp_row$x_center) / sp_row$x_sd)^2 +
    0.25 * (df$slope / 25)
  p <- exp(lp)
  p / max(p)
}

# Sample clean virtual occurrences (plus deliberate raw-data imperfections for focal Creta_orophila)
occ_list <- map(seq_len(nrow(species_specs)), \(i) {
  sp <- species_specs[i, ]
  suit <- compute_true_suit(sp, env_df)
  prob <- suit^2.4
  # Moderate realistic road accessibility weighting for sampling
  access_w <- exp(-env_df$dist_road / 24)
  w <- prob * (0.45 + 0.55 * access_w)
  idx <- sample.int(nrow(env_df), size = sp$n_occ, replace = FALSE, prob = w)
  tibble(
    species = sp$species,
    x = env_df$x[idx] + rnorm(sp$n_occ, 0, 280),
    y = env_df$y[idx] + rnorm(sp$n_occ, 0, 280),
    clade = sp$clade
  )
})

crete_occurrences <- bind_rows(occ_list)

# Add 4 duplicate cells and 2 offshore/coastal coordinate errors to Creta_orophila_raw
# for realistic Track 1 esm_clean_occurrences() demonstration
focal_clean <- crete_occurrences |> filter(species == "Creta_orophila")
crete_focal_raw <- bind_rows(
  focal_clean,
  focal_clean |> slice(1:4) |> mutate(x = x + 35, y = y - 25),
  tibble(
    species = "Creta_orophila",
    x = c(min(xy_land$x) - 4500, max(xy_land$x) + 4500),
    y = c(max(xy_land$y) + 3000, min(xy_land$y) - 3000),
    clade = "Alpine_neo"
  )
)

# Strongly road-biased focal occurrences & target-group survey effort (Track 5 nulls)
suit_focal <- compute_true_suit(species_specs[1, ], env_df)
road_bias_w <- exp(-env_df$dist_road / 5.5)
idx_biased <- sample.int(
  nrow(env_df),
  size = 44L,
  replace = FALSE,
  prob = (0.15 + 0.85 * suit_focal^1.5) * road_bias_w^1.8
)
crete_biased_occ <- tibble(
  species = "Creta_orophila",
  x = env_df$x[idx_biased],
  y = env_df$y[idx_biased]
)
idx_tg <- sample.int(nrow(env_df), size = 450L, replace = FALSE, prob = road_bias_w^1.6)
crete_target_group <- tibble(
  x = env_df$x[idx_tg],
  y = env_df$y[idx_tg]
)

## Pre-computed true-suitability community snapshots (for fast CRAN @examples) ----
true_cur_mat <- sapply(
  seq_len(nrow(species_specs)),
  \(i) round(compute_true_suit(species_specs[i, ], env_df), 3)
)
colnames(true_cur_mat) <- species_specs$species

env_df_585 <- env_df |>
  mutate(
    temp = terra::extract(crete_future_clim[["gcm2_ssp585__temp"]], land_cells)[[1]],
    prec = terra::extract(crete_future_clim[["gcm2_ssp585__prec"]], land_cells)[[1]]
  )
true_fut_mat <- sapply(
  seq_len(nrow(species_specs)),
  \(i) round(compute_true_suit(species_specs[i, ], env_df_585), 3)
)
colnames(true_fut_mat) <- species_specs$species

crete_community_probs <- list(
  cells = land_cells,
  coords = env_df |> select(x, y),
  present = true_cur_mat,
  future_ssp585 = true_fut_mat
)

## Synthetic Protected Area polygons and exact unsimplified 250 m Crete coastline (EPSG:2100) ----
crete_boundary <- terra::as.polygons(!is.na(dem_250), dissolve = TRUE) |>
  sf::st_as_sf() |>
  filter(if_all(1, \(v) v == 1)) |>
  select(geometry)

make_reserve_poly <- function(cx_frac, cy_frac, rx_m, ry_m, label) {
  cx <- min(xy_land$x) + cx_frac * (max(xy_land$x) - min(xy_land$x))
  cy <- min(xy_land$y) + cy_frac * (max(xy_land$y) - min(xy_land$y))
  ang <- seq(0, 2 * pi, length.out = 40)
  ring <- cbind(cx + rx_m * cos(ang), cy + ry_m * sin(ang))
  ring[nrow(ring), ] <- ring[1, ]
  sf::st_sf(
    reserve_id = label,
    geometry = sf::st_sfc(sf::st_polygon(list(ring)), crs = sf::st_crs(crete_boundary))
  )
}

crete_reserves_raw <- bind_rows(
  make_reserve_poly(0.19, 0.56, 15500, 10500, "PA_Lefka_Ori"),
  make_reserve_poly(0.49, 0.45, 14500, 9500, "PA_Psiloritis"),
  make_reserve_poly(0.73, 0.37, 13000, 9000, "PA_Dikti"),
  make_reserve_poly(0.07, 0.72, 8500, 7500, "PA_West_Coast"),
  make_reserve_poly(0.61, 0.53, 9000, 7000, "PA_Central_Hills")
)
sf::st_agr(crete_reserves_raw) <- "constant"
sf::st_agr(crete_boundary) <- "constant"
crete_reserves <- sf::st_intersection(crete_reserves_raw, crete_boundary) |>
  sf::st_make_valid()

## Species metadata, traits, and preliminary IUCN status tables ----
crete_traits <- species_specs |>
  select(species, clade, sla, seed_mass, height_cm)
crete_iucn <- species_specs |>
  select(species, category = iucn)

## Save CRAN-safe compressed .rda files ----
save(crete_occurrences, file = file.path(data_dir, "crete_occurrences.rda"), compress = "xz")
save(crete_focal_raw, file = file.path(data_dir, "crete_focal_raw.rda"), compress = "xz")
save(crete_biased_occ, file = file.path(data_dir, "crete_biased_occ.rda"), compress = "xz")
save(crete_target_group, file = file.path(data_dir, "crete_target_group.rda"), compress = "xz")
save(crete_tree, file = file.path(data_dir, "crete_tree.rda"), compress = "xz")
save(crete_trees, file = file.path(data_dir, "crete_trees.rda"), compress = "xz")
save(crete_traits, file = file.path(data_dir, "crete_traits.rda"), compress = "xz")
save(crete_iucn, file = file.path(data_dir, "crete_iucn.rda"), compress = "xz")
save(crete_reserves, file = file.path(data_dir, "crete_reserves.rda"), compress = "xz")
save(crete_boundary, file = file.path(data_dir, "crete_boundary.rda"), compress = "xz")
save(
  crete_community_probs,
  file = file.path(data_dir, "crete_community_probs.rda"),
  compress = "xz"
)

## Validation and size report ----
all_files <- c(
  list.files(data_dir, full.names = TRUE),
  list.files(ext_dir, full.names = TRUE)
)
sizes_tbl <- tibble(
  file = basename(all_files),
  dir = basename(dirname(all_files)),
  kb = round(file.info(all_files)$size / 1024, 1)
)
print(sizes_tbl, n = Inf)
cat(sprintf(
  "\nTotal staged package data size: %.1f KB (land cells = %d, taxa = %d, total occ = %d)\n",
  sum(sizes_tbl$kb),
  length(land_cells),
  nrow(species_specs),
  nrow(crete_occurrences)
))
##============================================================================##
