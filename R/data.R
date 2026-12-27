#' Virtual plant occurrences on Crete
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format A tibble of 366 virtual occurrence records for 12
#'     virtual Cretan endemic plant taxa (`species`, `x`, `y`, `clade`,
#'     EPSG:2100 metres).
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for the simulation.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_occurrences
#' @docType data
NULL

#' Uncleaned records of a virtual Cretan endemic
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format A tibble of 58 raw virtual records for
#'     `Creta_orophila`, including four near-duplicate coordinates and two
#'     offshore errors for demonstrating occurrence cleaning.
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for the simulation.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_focal_raw
#' @docType data
NULL

#' Road-biased presence records
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format A tibble of 44 road-biased virtual presence
#'     records for `Creta_orophila`.
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for the simulation.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_biased_occ
#' @docType data
NULL

#' Target-group survey locations
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format A tibble of 450 virtual target-group botanical
#'     survey locations sharing the same road accessibility bias.
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for the simulation.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_target_group
#' @docType data
NULL

#' Phylogeny of the virtual flora
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format A rooted ultrametric `phylo` tree for the 12 virtual
#'     taxa, comprising an alpine neo-endemic radiation, a western gorge
#'     palaeo-endemic clade, and five regional mid-elevation endemics.
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for the simulation.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_tree
#' @docType data
NULL

#' Alternative trees for the virtual flora
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format A `multiPhylo` simulated set of 10 ultrametric trees.
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for the simulation.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_trees
#' @docType data
NULL

#' Functional traits of the virtual flora
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format A tibble of three virtual functional traits (`sla`,
#'     `seed_mass`, `height_cm`) for the 12 taxa.
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for the simulation.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_traits
#' @docType data
NULL

#' Simulated Red List categories
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format A tibble of preliminary virtual Red List categories
#'     (`species`, `category`) for demonstrating EDGE2 scoring.
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for the simulation.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_iucn
#' @docType data
NULL

#' Synthetic protected areas on Crete
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format An `sf` polygon layer of five synthetic protected
#'     areas clipped to Crete (EPSG:2100).
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for the simulation.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_reserves
#' @docType data
NULL

#' Crete coastline
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format A simplified `sf` coastline polygon of Crete
#'     (EPSG:2100).
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for polygonisation of the land mask.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_boundary
#' @docType data
NULL

#' Community suitability on Crete
#'
#' Part of the Crete Virtual Flora. The biological records, climate scenarios
#' and reserve boundaries are synthetic. Coordinates use the Greek Grid
#' (EPSG:2100) in metres.
#'
#' @format A list containing baseline and future
#'     SSP585 suitability matrices across all 1 km terrestrial cells for rapid
#'     `fastbiodiv` and `fastcons` examples.
#' @source The geographic reference for the teaching data is the
#'   DEM-derived Crete land mask. See [crete_load_env()] and
#'   `system.file("COPYRIGHTS", package = "esmverse")` for the data terms.
#'   See `data-raw/build_crete_virtual_flora.R` for the simulation.
#'
#'   produced using Copernicus WorldDEM™-90 © DLR e.V. 2010-2014 and © Airbus Defence and Space GmbH 2014-2018 provided under COPERNICUS by the European Union and ESA; all rights reserved.
#'
#'   The organisations in charge of the Copernicus programme by law or by delegation do not incur any liability for any use of the Copernicus WorldDEM™-90.
#'
#'   GPL-3 covers the package code. The Copernicus licence governs the elevation data and their derivatives. If you grant others the right to distribute the original or modified data or communicate them to the public, you must bind them to Article 6(a)–(d), including the applicable source and liability notices and the prohibition on implying official endorsement.
#' @name crete_community_probs
#' @docType data
NULL
