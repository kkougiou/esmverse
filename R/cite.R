# Package-private memoization cache for parsed reference database
.esmverse_cache <- new.env(parent = emptyenv())

# Safe non-NA scalar string extractor (prevents nzchar(NA_character_) == TRUE -> @manual{R_NA})
.esmverse_str1 <- function(x) {
  if (is.null(x) || length(x) == 0L) return("")
  s <- as.character(x)[1L]
  if (is.na(s)) "" else trimws(s)
}

# First non-empty string across candidates (immune to NA_character_ masking %||%)
.esmverse_first_str <- function(...) {
  for (x in list(...)) {
    s <- .esmverse_str1(x)
    if (nzchar(s)) return(s)
  }
  ""
}

# Detect whether a biodiv_slice / cube / unpack object carries spatial grid/raster backing
.esmverse_is_raster_backed <- function(obj, meta, meta_o, is_lst) {
  inherits(obj, "SpatRaster") ||
    (is_lst && !is.null(obj$grid_meta)) ||
    (is_lst && is.list(obj$source) && .esmverse_str1(obj$source$type) %in% c("SpatRaster", "esm_cube")) ||
    (is.list(meta) && !isS4(meta) &&
       (isTRUE(meta$has_grid_meta) || !is.null(meta$grid_meta) ||
          .esmverse_str1(meta$source_type) %in% c("SpatRaster", "esm_cube"))) ||
    (!is.null(meta_o) && (isTRUE(meta_o$has_grid_meta) || !is.null(meta_o$grid_meta)))
}

# Recover partition_mode for esm_null_study objects (including saved objects lacking top-level provenance$partition_mode)
.esmverse_null_study_prov <- function(obj, prov, is_lst) {
  if (!is.null(prov) && nzchar(.esmverse_str1(prov$partition_mode))) return(prov)
  pm_fb <- ""
  if (is_lst && is.list(obj$species_results) && length(obj$species_results) > 0L) {
    for (sr in obj$species_results) {
      if (is.list(sr) && !isS4(sr)) {
        sr_p <- if (is.list(sr$provenance) && !isS4(sr$provenance)) sr$provenance else NULL
        sr_m <- attr(sr, "esmverse_meta")
        pm_cand <- .esmverse_first_str(
          if (!is.null(sr_p)) sr_p$partition_mode else NULL,
          if (is.list(sr_m) && !isS4(sr_m)) sr_m$partition_mode else NULL
        )
        if (nzchar(pm_cand)) {
          pm_fb <- pm_cand
          break
        }
      }
    }
  }
  if (!nzchar(pm_fb)) return(prov)
  out_p <- if (is.list(prov)) prov else list()
  out_p$partition_mode <- pm_fb
  out_p
}

# Detect Higham (2002) nearest-PSD correlation projection in null_landscape objects (meta & S3 parity)
.esmverse_null_landscape_cor_proj <- function(obj, prov, is_lst) {
  diag_attr <- attr(obj, "esm_landscape_diagnostics") %||% attr(obj, "null_landscape_diagnostics")
  sa_diag <- if (is.list(diag_attr) && !isS4(diag_attr) && is.list(diag_attr$spectral_admissibility)) diag_attr$spectral_admissibility else NULL
  sa_obj  <- if (is_lst && is.list(obj$spectral_admissibility)) obj$spectral_admissibility else NULL
  sa_prov <- if (!is.null(prov) && is.list(prov$spectral_admissibility)) prov$spectral_admissibility else NULL
  dg_obj  <- if (is_lst && is.list(obj$diagnostics)) obj$diagnostics else NULL
  isTRUE(if (!is.null(sa_diag)) sa_diag$cor_projected else FALSE) ||
    isTRUE(if (!is.null(sa_obj)) sa_obj$cor_projected else FALSE) ||
    isTRUE(if (!is.null(sa_prov)) sa_prov$cor_projected else FALSE) ||
    isTRUE(if (!is.null(dg_obj)) dg_obj$cor_projected else FALSE)
}

# Pure base-R BibTeX parser for inst/references/esmverse_methods.bib (zero extra deps, vectorized)
.esmverse_read_bib_db <- function(force = FALSE) {
  if (!isTRUE(force) && exists("bib_db", envir = .esmverse_cache, inherits = FALSE)) {
    return(get("bib_db", envir = .esmverse_cache, inherits = FALSE))
  }
  bib_path <- system.file("references", "esmverse_methods.bib", package = "esmverse")
  if (!nzchar(bib_path) || !file.exists(bib_path)) {
    stop("Bundled reference database `inst/references/esmverse_methods.bib` not found.", call. = FALSE)
  }
  lines <- readLines(bib_path, encoding = "UTF-8", warn = FALSE)
  tr <- trimws(lines)
  hdr_idx <- which(grepl("^@[A-Za-z]+\\{[^,]+,$", tr))
  entries <- vector("list", length(hdr_idx))
  entry_keys <- character(length(hdr_idx))

  for (j in seq_along(hdr_idx)) {
    s_i <- hdr_idx[j]
    e_i <- if (j < length(hdr_idx)) hdr_idx[j + 1L] - 1L else length(lines)
    close_rel <- which(tr[s_i:e_i] == "}")
    if (length(close_rel) > 0L) e_i <- s_i + close_rel[1L] - 1L

    hdr <- tr[s_i]
    cur_type <- sub("^@([A-Za-z]+)\\{.*$", "\\1", hdr)
    cur_key  <- sub("^@[A-Za-z]+\\{([^,]+),$", "\\1", hdr)
    if (cur_key %in% entry_keys[seq_len(j - 1L)]) {
      warning(sprintf("Duplicate bibliography key '%s' in `esmverse_methods.bib`.", cur_key), call. = FALSE)
    }
    entry_keys[j] <- cur_key

    body_tr <- tr[(s_i + 1L):(e_i - 1L)]
    f_idx <- which(grepl("^[A-Za-z_]+\\s*=\\s*\\{", body_tr))
    cur_fields <- list()
    if (length(f_idx) > 0L) {
      flns <- body_tr[f_idx]
      fnms <- tolower(trimws(sub("=.*$", "", flns)))
      vals <- sub(",$", "", trimws(sub("^[A-Za-z_]+\\s*=\\s*", "", flns)))
      # Strip only a single outer BibTeX value delimiter pair so inner {Protected} braces stay balanced
      vals <- sub("^\\{", "", sub("\\}$", "", vals))
      vals <- gsub("\\\\&", "&", vals)
      cur_fields <- stats::setNames(as.list(vals), fnms)
    }

    entries[[j]] <- list(
      key    = cur_key,
      type   = cur_type,
      fields = cur_fields,
      bibtex = paste(lines[s_i:e_i], collapse = "\n")
    )
  }
  names(entries) <- entry_keys
  assign("bib_db", entries, envir = .esmverse_cache)
  entries
}

# Decode TeX accents/dashes and strip BibTeX case-protection braces for plain-text citations
.esmverse_clean_tex_text <- function(x) {
  if (is.null(x) || length(x) == 0L) return("")
  s <- as.character(x)[1L]
  if (is.na(s) || !nzchar(s)) return("")
  acc_map <- list(
    c("\\\\'a", "\u00e1"), c("\\\\'e", "\u00e9"), c("\\\\'i", "\u00ed"), c("\\\\'\\\\i", "\u00ed"),
    c("\\\\'o", "\u00f3"), c("\\\\'u", "\u00fa"), c("\\\\'y", "\u00fd"), c("\\\\'c", "\u0107"),
    c("\\\\'n", "\u0144"), c("\\\\'s", "\u015b"), c("\\\\'z", "\u017a"),
    c("\\\\'A", "\u00c1"), c("\\\\'E", "\u00c9"), c("\\\\'I", "\u00cd"), c("\\\\'O", "\u00d3"),
    c("\\\\'U", "\u00da"), c("\\\\'Y", "\u00dd"),
    c("\\\\`a", "\u00e0"), c("\\\\`e", "\u00e8"), c("\\\\`i", "\u00ec"), c("\\\\`o", "\u00f2"), c("\\\\`u", "\u00f9"),
    c("\\\\`A", "\u00c0"), c("\\\\`E", "\u00c8"), c("\\\\`I", "\u00cc"), c("\\\\`O", "\u00d2"), c("\\\\`U", "\u00d9"),
    c('\\\\"a', "\u00e4"), c('\\\\"e', "\u00eb"), c('\\\\"i', "\u00ef"), c('\\\\"o', "\u00f6"), c('\\\\"u', "\u00fc"), c('\\\\"y', "\u00ff"),
    c('\\\\"A', "\u00c4"), c('\\\\"E', "\u00cb"), c('\\\\"I', "\u00cf"), c('\\\\"O', "\u00d6"), c('\\\\"U', "\u00dc"),
    c("\\\\\\^a", "\u00e2"), c("\\\\\\^e", "\u00ea"), c("\\\\\\^i", "\u00ee"), c("\\\\\\^o", "\u00f4"), c("\\\\\\^u", "\u00fb"),
    c("\\\\~a", "\u00e3"), c("\\\\~n", "\u00f1"), c("\\\\~o", "\u00f5"),
    c("\\\\~A", "\u00c3"), c("\\\\~N", "\u00d1"), c("\\\\~O", "\u00d5"),
    c("\\\\c\\{c\\}", "\u00e7"), c("\\\\c\\{C\\}", "\u00c7"),
    c("\\\\v\\{c\\}", "\u010d"), c("\\\\v\\{s\\}", "\u0161"), c("\\\\v\\{z\\}", "\u017e"), c("\\\\v\\{r\\}", "\u0159"),
    c("\\\\v\\{C\\}", "\u010c"), c("\\\\v\\{S\\}", "\u0160"), c("\\\\v\\{Z\\}", "\u017d"),
    c("\\\\o\\b", "\u00f8"), c("\\\\O\\b", "\u00d8"), c("\\\\l\\b", "\u0142"), c("\\\\L\\b", "\u0141"),
    c("\\\\aa\\b", "\u00e5"), c("\\\\AA\\b", "\u00c5"), c("\\\\ss\\b", "\u00df")
  )
  for (pair in acc_map) {
    # Handle braced forms like {\'a} or \'{a} as well as bare \'a
    pat_braced <- paste0("\\{", pair[1L], "\\}")
    s <- gsub(pat_braced, pair[2L], s, perl = TRUE)
    s <- gsub(pair[1L], pair[2L], s, perl = TRUE)
  }
  s <- gsub("\\\\&", "&", s)
  s <- gsub("\\\\%", "%", s)
  s <- gsub("\\\\_", "_", s)
  s <- gsub("[{}]", "", s)
  s <- gsub("---", "\u2014", s, fixed = TRUE)
  s <- gsub("--", "\u2013", s, fixed = TRUE)
  trimws(gsub("[[:space:]]+", " ", s))
}

.esmverse_format_text_entry <- function(e) {
  f <- e$fields
  auth <- .esmverse_clean_tex_text(f$author %||% "")
  if (nzchar(auth)) {
    parts <- trimws(strsplit(auth, "\\s+and\\s+")[[1L]])
    if (length(parts) > 6L) {
      auth_str <- paste0(paste(parts[1:5], collapse = ", "), ", ... & ", parts[length(parts)])
    } else if (length(parts) > 1L) {
      auth_str <- paste0(paste(parts[-length(parts)], collapse = ", "), " & ", parts[length(parts)])
    } else {
      auth_str <- parts[1L]
    }
  } else {
    auth_str <- "Unknown"
  }
  yr  <- .esmverse_clean_tex_text(f$year %||% "n.d.")
  ttl <- .esmverse_clean_tex_text(f$title %||% "")
  ttl_sep <- if (grepl("[.?!]$", ttl)) "" else "."
  if (identical(e$type, "book")) {
    pub <- .esmverse_clean_tex_text(f$publisher %||% "")
    ref_part <- if (!is.null(f$doi) && nzchar(f$doi)) {
      paste0(" https://doi.org/", f$doi)
    } else if (!is.null(f$url) && nzchar(f$url)) {
      paste0(" ", f$url)
    } else {
      ""
    }
    return(sprintf("%s (%s). %s%s %s.%s", auth_str, yr, ttl, ttl_sep, pub, ref_part))
  }
  if (identical(e$type, "incollection")) {
    bk  <- .esmverse_clean_tex_text(f$booktitle %||% "")
    pub <- .esmverse_clean_tex_text(f$publisher %||% "")
    pg_part <- if (!is.null(f$pages) && nzchar(f$pages)) paste0(", pp. ", .esmverse_clean_tex_text(f$pages)) else ""
    ref_part <- if (!is.null(f$doi) && nzchar(f$doi)) {
      paste0(" https://doi.org/", f$doi)
    } else if (!is.null(f$url) && nzchar(f$url)) {
      paste0(" ", f$url)
    } else {
      ""
    }
    return(sprintf("%s (%s). %s%s In %s%s. %s.%s", auth_str, yr, ttl, ttl_sep, bk, pg_part, pub, ref_part))
  }
  if (identical(e$type, "inproceedings")) {
    bk <- .esmverse_clean_tex_text(f$booktitle %||% "")
    vol_part <- if (!is.null(f$volume) && nzchar(f$volume)) paste0(", ", .esmverse_clean_tex_text(f$volume)) else ""
    pg_part <- if (!is.null(f$pages) && nzchar(f$pages)) paste0(", ", .esmverse_clean_tex_text(f$pages)) else ""
    ref_part <- if (!is.null(f$doi) && nzchar(f$doi)) {
      paste0(" https://doi.org/", f$doi)
    } else if (!is.null(f$url) && nzchar(f$url)) {
      paste0(" ", f$url)
    } else {
      ""
    }
    return(sprintf("%s (%s). %s%s %s%s%s.%s", auth_str, yr, ttl, ttl_sep, bk, vol_part, pg_part, ref_part))
  }
  if (identical(e$type, "manual")) {
    nt_part <- if (!is.null(f$note) && nzchar(f$note)) paste0(" ", .esmverse_clean_tex_text(f$note), ".") else ""
    doi_part <- if (!is.null(f$doi) && nzchar(f$doi)) {
      paste0(" https://doi.org/", f$doi)
    } else if (!is.null(f$url) && nzchar(f$url)) {
      paste0(" ", f$url)
    } else {
      ""
    }
    return(sprintf("%s (%s). %s%s%s%s", auth_str, yr, ttl, ttl_sep, nt_part, doi_part))
  }
  jrn <- .esmverse_clean_tex_text(f$journal %||% "")
  vol_part <- ""
  if (!is.null(f$volume) && nzchar(f$volume)) {
    vol_part <- paste0(", ", .esmverse_clean_tex_text(f$volume))
    if (!is.null(f$number) && nzchar(f$number)) vol_part <- paste0(vol_part, "(", .esmverse_clean_tex_text(f$number), ")")
  }
  pg_part <- if (!is.null(f$pages) && nzchar(f$pages)) paste0(", ", .esmverse_clean_tex_text(f$pages)) else ""
  ref_part <- if (!is.null(f$doi) && nzchar(f$doi)) {
    paste0(" https://doi.org/", f$doi)
  } else if (!is.null(f$url) && nzchar(f$url)) {
    paste0(" ", f$url)
  } else {
    ""
  }
  sprintf("%s (%s). %s%s %s%s%s.%s", auth_str, yr, ttl, ttl_sep, jrn, vol_part, pg_part, ref_part)
}

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0L) a else b

# Use the package's software citation and the generating version if recorded.
.esmverse_pkg_citation_entry <- function(pkg, recorded = character()) {
  ver <- .esmverse_pkg_version(pkg)
  key <- paste0("R_", pkg)
  manual <- tryCatch({
    entries <- utils::citation(package = pkg)
    software <- Filter(function(entry) identical(tolower(attr(entry, "bibtype")), "manual"),
                       unclass(entries))
    if (length(software)) software[[1L]] else NULL
  }, error = function(e) NULL)
  ttl <- .esmverse_str1(manual$title)
  if (!nzchar(ttl)) {
    title <- tryCatch(suppressWarnings(utils::packageDescription(pkg, fields = "Title")),
                      error = function(e) NULL)
    title <- gsub("[[:space:]]+", " ", .esmverse_str1(title))
    ttl <- paste0(pkg, ": ", if (nzchar(title)) title else "R Package")
  }
  yr <- .esmverse_str1(manual$year)
  if (!nzchar(yr)) yr <- "2026"  # the seven supplied software records
  versions <- sort(unique(recorded[grepl("^[0-9]+([.-][0-9]+)+$", recorded)]))
  ver_str <- if (length(versions)) paste(versions, collapse = ", ") else
    if (is.na(ver)) "unavailable" else ver
  version_label <- if (length(versions) > 1L) "versions" else "version"
  doi_val <- .esmverse_str1(manual$doi)
  doi_bib <- if (nzchar(doi_val)) sprintf("  doi    = {%s},", doi_val) else NULL
  bib <- paste(
    c(
      sprintf("@manual{%s,", key),
      "  author = {Kougioumoutzis, Konstantinos},",
      sprintf("  title  = {{%s}},", ttl),
      sprintf("  year   = {%s},", yr),
      sprintf("  note   = {R package %s %s},", version_label, ver_str),
      doi_bib,
      sprintf("  url    = {https://github.com/kkougiou/%s}", pkg),
      "}"
    ),
    collapse = "\n"
  )
  doi_txt <- if (nzchar(doi_val)) paste0(" https://doi.org/", doi_val) else ""
  txt <- sprintf("Kougioumoutzis, K. (%s). %s. R package %s %s. https://github.com/kkougiou/%s%s",
                 yr, ttl, version_label, ver_str, pkg, doi_txt)
  list(key = key, bibtex = bib, text = txt)
}

# Helper: resolve community/matrix null model citation keys cleanly
.esmverse_comm_null_keys <- function(m_use) {
  m_use <- .esmverse_str1(m_use)
  if (!nzchar(m_use)) return(character(0))
  if (m_use %in% c("sim4", "sim5", "sim6", "sim7", "sim8")) {
    c("Gotelli2000", "Efraimidis2006")
  } else if (m_use %in% c("sim1", "sim2", "sim3")) {
    "Gotelli2000"
  } else if (m_use %in% c("sim9", "curveball", "curveball_grouped", "spatial_swap")) {
    c("Gotelli2000", "Strona2014")
  } else if (m_use %in% c("binned_curveball", "categorical_curveball")) {
    c("Kling2025", "Strona2014")
  } else if (identical(m_use, "categorical_swap")) {
    "Kling2025"
  } else if (identical(m_use, "tip_shuffle")) {
    "Kembel2010"
  } else if (identical(m_use, "trait_shuffle")) {
    "Swenson2014"
  } else {
    character(0)
  }
}

# Helper: resolve biodiv_functional / biodiv_ses_functional metrics + null_model + distance keys
.esmverse_ses_func_keys <- function(ms, nm_bd = "", dist_method = "") {
  keys <- character(0)
  if (is.null(ms) || length(ms) == 0L) {
    keys <- c(keys, "Laliberte2010", "BottaDukat2005", "Petchey2002")
  } else {
    ms_c <- as.character(ms)
    if ("FDis" %in% ms_c) keys <- c(keys, "Laliberte2010")
    if ("RaoQ" %in% ms_c) keys <- c(keys, "BottaDukat2005")
    if (any(c("FD", "FE") %in% ms_c)) keys <- c(keys, "Petchey2002")
    if ("CWM" %in% ms_c) keys <- c(keys, "Garnier2004")
  }
  dm_s <- tolower(.esmverse_str1(dist_method))
  if (identical(dm_s, "gower")) {
    keys <- c(keys, "Gower1971")
  }
  nm_s <- .esmverse_str1(nm_bd)
  if (nzchar(nm_s)) {
    keys <- c(keys, .esmverse_comm_null_keys(nm_s))
  }
  keys
}

# Helper: resolve accessible-area (M) geometry & ecological rationale keys strictly from what ran
.esmverse_accessible_area_keys <- function(ap) {
  if (!is.list(ap) || isS4(ap)) return(character(0))
  ks <- "Barve2011"
  m  <- .esmverse_str1(ap$method)
  eh <- .esmverse_str1(ap$eoo_hull)
  fb <- .esmverse_str1(ap$fallback)
  nt <- suppressWarnings(as.integer(ap$n_triangles_kept))
  alpha_requested <- identical(m, "alpha_hull") ||
    (identical(m, "hybrid_eoo") && identical(eh, "alpha"))
  non_alpha_fb <- fb %in% c(
    "few_points_convex_hull", "few_points_point_buffer",
    "collinear_convex_hull", "convex_hull_fallback"
  )
  if (alpha_requested && !non_alpha_fb &&
      (length(nt) == 0L || is.na(nt[1L]) || nt[1L] > 0L)) {
    ks <- c(ks, "Burgman2003")
  }
  ks
}

# Helper: resolve exact interventional / conditional Shapley keys (Lundberg2020 strictly for 2D tree interactions)
.esmverse_shapley_keys <- function(obj, meta, meta_o, eng, is_lst, allow_tree_interactions = FALSE) {
  ks <- c("Shapley1953", "Lundberg2017")
  t_meta <- if (is.list(meta) && !isS4(meta)) .esmverse_str1(meta$type) else ""
  t_mo   <- if (!is.null(meta_o)) .esmverse_str1(meta_o$type) else ""
  is_shift <- grepl("^shift_", eng, ignore.case = TRUE) || inherits(obj, "esm_explain_shift")
  is_cond <- grepl("conditional|shift_kde|shift_knn", eng, ignore.case = TRUE) ||
    identical(t_meta, "conditional") || identical(t_mo, "conditional") ||
    (!is.null(meta_o) && !is.null(meta_o$conditional)) ||
    (is_lst && !is.null(obj$cond_log_density))
  if (is_shift) {
    ks <- c(ks, "Janzing2020", "Chen2020", "Aas2021")
  } else if (is_cond) {
    ks <- c(ks, "Chen2020", "Aas2021")
  } else {
    ks <- c(ks, "Janzing2020", "Chen2020")
  }
  has_inter <- (is_lst && !is.null(obj$interactions)) ||
    (is.list(meta) && !isS4(meta) && isTRUE(meta$interactions))
  if (isTRUE(allow_tree_interactions) && has_inter) {
    ks <- c(ks, "Lundberg2020")
  }
  ks
}

# Helper: resolve CV fold partitioning keys strictly by method
.esmverse_folds_keys <- function(fm, prov = NULL) {
  fm <- .esmverse_str1(fm)
  if (!nzchar(fm)) return(character(0))
  if (identical(fm, "knndm")) {
    c("Linnenbrink2024", "Linnenbrink2026")
  } else if (identical(fm, "gradient_strat")) {
    "Thuiller2009"
  } else if (fm %in% c("spatial_block_opt", "spatial_band")) {
    "Velazco2022"
  } else if (identical(fm, "env_block")) {
    sc <- if (!is.null(prov)) .esmverse_str1(prov$env_block_scope) else ""
    if (identical(sc, "all")) "Velazco2022" else "Valavi2019"
  } else if (fm %in% c("spatial_block", "spatial_autocor", "spatial_checkerboard",
                       "spatial_cluster", "buffered_loo")) {
    "Valavi2019"
  } else {
    character(0)
  }
}

# Helper: resolve esm_eval_strip keys (Elith2005 always; Pinilla2026 only when clamping/transfer comparison ran)
.esmverse_eval_strip_keys <- function(meta, prov) {
  ks <- "Elith2005"
  cc <- (is.list(meta) && !isS4(meta) && isTRUE(meta$compare_clamp)) ||
    (!is.null(prov) && isTRUE(prov$compare_clamp))
  te <- (is.list(meta) && !isS4(meta) && isTRUE(meta$has_transfer_env)) ||
    (!is.null(prov) && isTRUE(prov$has_transfer_env))
  cl <- .esmverse_str1(
    (if (is.list(meta) && !isS4(meta)) meta$clamp else NULL) %||%
      (if (!is.null(prov)) prov$clamp else NULL)
  )
  cl_modes <- if (!is.null(prov) && is.character(prov$clamp_modes)) prov$clamp_modes else character(0)
  has_cl <- (nzchar(cl) && !cl %in% c("none", "unconstrained")) ||
    (length(cl_modes) > 0L && any(!cl_modes %in% c("none", "unconstrained")))
  if (cc || te || has_cl) {
    ks <- c(ks, "Pinilla2026")
  }
  ks
}

# Helper: resolve esm_project clamping & Shape keys strictly when active
.esmverse_project_keys <- function(obj, meta, prov, is_lst) {
  ks <- character(0)
  cl <- .esmverse_str1(
    (if (is.list(meta) && !isS4(meta)) meta$clamp else NULL) %||%
      (if (!is.null(prov)) prov$clamp else NULL)
  )
  if (nzchar(cl) && !cl %in% c("none", "unconstrained")) {
    ks <- c(ks, "Pinilla2026", "Kass2021")
  }
  has_sh <- (is.list(meta) && !isS4(meta) &&
               (isTRUE(meta$compute_shape) || isTRUE(meta$truncate_extrapolation))) ||
    (!is.null(prov) && (isTRUE(prov$compute_shape) || isTRUE(prov$truncate_extrapolation) ||
                          !is.null(prov$shape_threshold))) ||
    (is_lst && (!is.null(obj$shape) || !is.null(obj$extrapolation)))
  if (has_sh) {
    ks <- c(ks, "Velazco2024")
  }
  ks
}

# Helper: resolve climate velocity / MCE / MED / multidimensional velocity keys uniformly across meta & S3
.esmverse_climate_velocity_keys <- function(fn, obj, meta, meta_o, is_lst) {
  cv_m <- tolower(.esmverse_first_str(
    if (is.list(meta) && !isS4(meta)) meta$method else NULL,
    if (!is.null(meta_o)) meta_o$method else NULL
  ))
  cv_met <- tolower(.esmverse_first_str(
    if (is.list(meta) && !isS4(meta)) meta$metric else NULL,
    if (!is.null(meta_o)) meta_o$metric else NULL
  ))
  wp <- (if (is.list(meta) && !isS4(meta)) meta$warm_penalty else NULL) %||%
    (if (!is.null(meta_o)) meta_o$warm_penalty else NULL)
  is_mce   <- fn %in% c("biodiv_mce", "biodiv_med") || cv_m %in% c("mce", "med")
  is_multi <- identical(fn, "biodiv_multidim_velocity") || (is_lst && "no_analog_pct" %in% names(obj))
  ks <- character(0)
  if (is_mce) {
    ks <- c(ks, "Dobrowski2016")
    if (is.numeric(wp) && length(wp) == 1L && is.finite(wp) && wp > 0) {
      ks <- c(ks, "McGuire2016")
    }
  } else if (identical(cv_m, "gradient")) {
    ks <- c(ks, "GarciaMolinos2019", "Loarie2009", "Burrows2011")
    if (is_multi) {
      ks <- c(ks, "Taheri2024")
    }
  } else if (is_multi) {
    ks <- c(ks, "Hamann2015", "Taheri2024")
  } else if (identical(cv_m, "analogue")) {
    ks <- c(ks, "GarciaMolinos2019", "Hamann2015")
  } else {
    ks <- c(ks, "GarciaMolinos2019", "Loarie2009", "Burrows2011", "Hamann2015")
  }
  if (identical(cv_met, "sigma")) {
    ks <- c(ks, "Mahony2017")
  }
  ks
}

# Helper: resolve esm_null_test / esm_null_study keys strictly by method & partition_mode
.esmverse_esm_null_keys <- function(m_use, prov, meta, eng = "") {
  m_use <- .esmverse_str1(m_use)
  pm <- .esmverse_first_str(
    if (is.list(meta) && !isS4(meta)) meta$partition_mode else NULL,
    if (!is.null(prov)) prov$partition_mode else NULL
  )
  ks <- if (identical(pm, "empirical_folds")) "Bohl2019" else character(0)
  if (identical(m_use, "random")) {
    ks <- c(ks, "Raes2007", "Kass2021")
  } else if (identical(m_use, "torus")) {
    ks <- c(ks, "Lotwick1982", "Harms2001")
  } else if (identical(m_use, "bias_matched")) {
    ks <- c(ks, "Phillips2009", "Barber2022")
  } else if (m_use %in% c("visited_sites", "target_group")) {
    ks <- c(ks, "Merckx2011", "Guillaumot2021", "Phillips2009")
  } else if (identical(m_use, "shift_rotate")) {
    ks <- c(ks, "Ridder2024")
  } else if (identical(m_use, "distance_matched")) {
    ks <- c(ks, "Osborne2022")
  } else if (identical(m_use, "msr")) {
    ks <- c(ks, "Wagner2015")
    msr_e <- .esmverse_str1(if (!is.null(prov)) prov$msr_engine %||% prov$engine else "")
    if (msr_e %in% c("exact_mem", "lanczos_mem") || grepl("exact_mem|lanczos_mem", eng)) {
      ks <- c(ks, "Dray2012")
    }
  } else if (identical(m_use, "nlm_variogram")) {
    ks <- c(ks, "Cressie1985", "Beale2008", "Wood1994", "Dietrich1997")
    pd <- if (!is.null(prov) && is.list(prov$predictor_diagnostics)) prov$predictor_diagnostics else NULL
    if (!is.null(pd) && (isTRUE(pd$projected) || isTRUE(pd$cor_projected))) {
      ks <- c(ks, "Higham2002")
    }
  } else if (m_use %in% c("nlm_grf", "nlm_fbm")) {
    ks <- c(ks, "Sciaini2018", "Wood1994", "Dietrich1997")
  }
  ks
}

# Helper: resolve esm_phylo_impute_niche CNFA + phylogenetic signal methods when computed (A37)
.esmverse_phylo_impute_keys <- function(obj) {
  ks <- "Mondanaro2023"
  if (!is.list(obj) || isS4(obj)) return(ks)
  if (is.list(obj$cnfa_models) && length(obj$cnfa_models) > 0L) {
    ks <- c(ks, "Rinnan2019")
  }
  ps <- obj$phylo_signal
  if (is.data.frame(ps) && nrow(ps) > 0L) {
    if ("lambda" %in% names(ps) && any(is.finite(ps$lambda))) {
      ks <- c(ks, "Pagel1999")
    }
    if ("blomberg_K" %in% names(ps) && any(is.finite(ps$blomberg_K))) {
      ks <- c(ks, "Blomberg2003")
    }
  }
  ks
}

# Recursively inspect provenance, esmverse_meta, S3 classes, and method slots
.esmverse_collect_provenance <- function(obj, acc, depth = 0L) {
  if (is.null(obj) || depth > 8L) return(acc)

  # Guard all `$` accesses so S4 objects (e.g., SpatRaster) and atomic vectors never crash
  # Also read attr(obj, "provenance") so sf objects (e.g. esm_accessible_area()) are routed cleanly
  is_lst    <- is.list(obj) && !isS4(obj)
  prov_attr <- attr(obj, "provenance")
  prov_attr <- if (is.list(prov_attr) && !isS4(prov_attr)) prov_attr else NULL
  prov      <- if (is_lst && !is.data.frame(obj) && is.list(obj$provenance) && !isS4(obj$provenance)) {
    obj$provenance
  } else {
    prov_attr
  }
  meta_o <- if (is_lst && !is.data.frame(obj) && is.list(obj$metadata) && !isS4(obj$metadata)) obj$metadata else NULL

  # Route forest references from explicit backend information. The historical
  # default remains for legacy objects that contain no backend information.
  rf_keys <- function() {
    backend <- function(x) {
      if (!is.list(x) || isS4(x)) return(character())
      direct <- x[["backend"]]
      provenance <- x[["provenance"]]
      nested <- if (is.list(provenance) && !isS4(provenance)) provenance[["backend"]]
      c(.esmverse_str1(direct), .esmverse_str1(nested))
    }
    sources <- backend(obj)
    if (is_lst && inherits(obj, "biv_esm_bundle"))
      sources <- c(sources, unlist(lapply(obj[["models"]], backend), use.names = FALSE))
    if (is_lst && inherits(obj, c("esm_ensemble", "esm_multi_fit")))
      sources <- c(sources, unlist(lapply(obj[["fits"]], backend), use.names = FALSE))
    if (is.list(meta) && !isS4(meta) && identical(meta$package, "bivrfexact")) {
      info <- strsplit(.esmverse_str1(meta$parity_ref), ";", fixed = TRUE)[[1L]]
      sources <- c(sources, sub(" .*", "", trimws(info)))
    }
    sources <- tolower(sources)
    if (!"randomforest" %in% sources) return("Wright2017")
    c("Liaw2002", if ("ranger" %in% sources) "Wright2017")
  }
  eval_keys <- function() {
    used <- .esmverse_str1(prov$sfbi_method_used)
    c("Allouche2006", "Hirzel2006", if (identical(used, "gam")) "Liu2025", "Leroy2018")
  }

  # Read the esmverse_meta_v1 attribute shared by the six core packages.
  meta <- attr(obj, "esmverse_meta")
  # Binary alpha records the tree flag on the result in current releases.
  # Use one decision for the attribute route and the class fallback.
  alpha_tree <- if (is.list(meta) && !isS4(meta) && !is.null(meta[["has_tree"]])) {
    isTRUE(meta[["has_tree"]])
  } else {
    isTRUE(meta_o[["has_tree"]])
  }
  alpha_keys <- c("Daru2020", "AlvesFerreira2024", "Crisp2001")
  tree_keys <- c("Faith1992", "Rosauer2009")
  if (is.list(meta) && !isS4(meta)) {
    pkg_m <- .esmverse_str1(meta$package)
    if (nzchar(pkg_m)) {
      acc$packages <- unique(c(acc$packages, pkg_m))
      if (pkg_m %in% c(.esmverse_core, "esmverse")) {
        recorded <- .esmverse_str1(meta[["pkg_version"]] %||% meta[["version"]])
        if (nzchar(recorded))
          acc$versions[[pkg_m]] <- unique(c(acc$versions[[pkg_m]], recorded))
      }
    }
    fn     <- .esmverse_str1(meta$function_name)
    alg    <- .esmverse_str1(meta$algorithm)
    eng    <- .esmverse_str1(meta$engine_used)
    m_meth <- .esmverse_str1(meta$method)
    nm_esm <- .esmverse_str1(meta$null_method)
    nm_bd  <- .esmverse_str1(meta$null_model)
    if (nzchar(fn)) acc$methods <- unique(c(acc$methods, fn))

    # --- bivrfexact ---
    is_bivrf_meta <- identical(pkg_m, "bivrfexact") ||
      grepl("^(bivrf|biv_rf|biv_esm|predict_biv_)", fn)
    if (identical(fn, "esm_fit") || identical(fn, "esm_fit_multi") ||
        identical(fn, "bivrf_fit") || is_bivrf_meta) {
      acc$keys <- c(acc$keys, "Breiner2015", "Breiner2018")
      alg_vec <- tolower(as.character(meta$algorithm %||% character(0)))
      if (is_bivrf_meta || any(grepl("rf", alg_vec)) || grepl("bivrf", eng, ignore.case = TRUE)) {
        acc$packages <- unique(c(acc$packages, "bivrfexact"))
        acc$keys <- c(acc$keys, "Valavi2021", rf_keys())
      }
      if (any(grepl("maxnet", alg_vec))) {
        acc$keys <- c(acc$keys, "Phillips2017")
      }
      if ("gam" %in% alg_vec) {
        acc$keys <- c(acc$keys, "Wood2011")
      }
    }
    if (identical(fn, "bivrf_ale") || identical(fn, "esm_ale")) {
      acc$keys <- c(acc$keys, "Apley2020", "Breiner2015")
    }
    if (identical(fn, "bivrf_shapley")) {
      acc$keys <- c(acc$keys, .esmverse_shapley_keys(obj, meta, meta_o, eng, is_lst, allow_tree_interactions = TRUE), "Breiner2015")
    }
    if (identical(fn, "esm_shapley")) {
      acc$keys <- c(acc$keys, .esmverse_shapley_keys(obj, meta, meta_o, eng, is_lst, allow_tree_interactions = FALSE), "Breiner2015")
    }
    if (identical(fn, "bivrf_response_curve")) {
      fm_rc <- tolower(.esmverse_str1(meta$fixed_method %||% (if (!is.null(meta_o)) meta_o$fixed_method else NULL)))
      if (identical(fm_rc, "pdp") || grepl("pdp", eng, ignore.case = TRUE)) {
        acc$keys <- c(acc$keys, "Friedman2001")
      } else {
        acc$keys <- c(acc$keys, "Elith2005")
      }
    }
    if (identical(fn, "esm_response_curves")) {
      acc$keys <- c(acc$keys, "Elith2005")
    }

    # --- fastesm ---
    if (identical(fn, "esm_ensemble")) {
      acc$keys <- c(acc$keys, "Thuiller2009", "Velazco2022", "Breiner2015")
      alg_vec <- tolower(as.character(meta$algorithm %||% character(0)))
      if (any(grepl("rf", alg_vec))) {
        acc$packages <- unique(c(acc$packages, "bivrfexact"))
        acc$keys <- c(acc$keys, "Valavi2021", rf_keys())
      }
      if (any(grepl("maxnet", alg_vec))) {
        acc$keys <- c(acc$keys, "Phillips2017")
      }
      if ("gam" %in% alg_vec) {
        acc$keys <- c(acc$keys, "Wood2011")
      }
    }
    if (identical(fn, "esm_evaluate")) {
      acc$keys <- c(acc$keys, eval_keys())
    }
    if (identical(fn, "esm_sfbi")) {
      acc$keys <- c(acc$keys, "Liu2025", "Hirzel2006")
    }
    if (identical(fn, "esm_proc")) {
      acc$keys <- c(acc$keys, "Peterson2008", "AriasGiraldo2024")
    }
    if (identical(fn, "esm_jackknife")) {
      acc$keys <- c(acc$keys, "Phillips2006")
    }
    if (identical(fn, "esm_favourability")) {
      acc$keys <- c(acc$keys, "Real2006")
    }
    if (identical(fn, "esm_target_encode")) {
      acc$keys <- c(acc$keys, "MicciBarreca2001", "Benito2023")
    }
    if (identical(fn, "esm_project")) {
      acc$keys <- c(acc$keys, .esmverse_project_keys(obj, meta, prov, is_lst))
    }
    if (identical(fn, "esm_project_nested")) {
      acc$keys <- c(acc$keys, "Breiner2015", "Mateo2019", "Adde2023nsdm", "Guisan2025")
    }
    if (identical(fn, "esm_eval_strip")) {
      acc$keys <- c(acc$keys, .esmverse_eval_strip_keys(meta, prov))
    }
    if (identical(fn, "esm_truncate_extrapolation")) {
      acc$keys <- c(acc$keys, "Velazco2024")
    }
    if (identical(fn, "esm_calc_shape")) {
      acc$keys <- c(acc$keys, "Velazco2024", "Velazco2022")
    }
    if (identical(fn, "esm_calc_exdet")) {
      acc$keys <- c(acc$keys, "Mesgaran2014")
    }
    if (identical(fn, "esm_calc_mess") || identical(fn, "esm_limiting_factor")) {
      acc$keys <- c(acc$keys, "Elith2010")
    }
    if (identical(fn, "esm_aoa") || identical(fn, "esm_calc_aoa")) {
      acc$keys <- c(acc$keys, "Meyer2021")
      if ((!is.null(prov) && isTRUE(prov$compute_lpd)) || (is_lst && !is.null(obj$LPD))) {
        acc$keys <- c(acc$keys, "Schumacher2025")
      }
    }
    if (identical(fn, "esm_make_folds")) {
      fm <- .esmverse_str1(if (!is.null(prov)) prov$method_used %||% prov$method else m_meth)
      acc$keys <- c(acc$keys, .esmverse_folds_keys(fm, prov))
    }
    if (identical(fn, "esm_select_predictors")) {
      acc$keys <- c(acc$keys, "Dormann2013")
      if (!is.null(prov)) {
        vs_m <- .esmverse_str1(prov$method)
        if (identical(vs_m, "vif_only") || grepl("vif", vs_m, ignore.case = TRUE)) {
          acc$keys <- c(acc$keys, "Naimi2023usdm")
        }
        if (identical(vs_m, "ffs")) acc$keys <- c(acc$keys, "Meyer2018")
        if (identical(vs_m, "enet_rf_consensus")) acc$keys <- c(acc$keys, "Adde2023")
        vs_pm <- .esmverse_str1(prov$preference_mode)
        if (isTRUE(prov$cor_mixed) || (nzchar(vs_pm) && !identical(vs_pm, "none"))) {
          acc$keys <- c(acc$keys, "Benito2023")
        }
      }
    }
    if (identical(fn, "esm_clean_occurrences")) {
      if (!is.null(prov) && isTRUE(prov$use_coordinate_cleaner)) {
        acc$keys <- c(acc$keys, "Zizka2019")
      }
      if (!is.null(prov) && identical(.esmverse_str1(prov$thin_method), "spThin")) {
        acc$keys <- c(acc$keys, "AielloLammens2015")
      }
    }
    if (identical(fn, "esm_thin_env")) {
      acc$keys <- c(acc$keys, "Varela2014")
    }
    if (identical(fn, "esm_sample_pseudoabs")) {
      acc$keys <- c(acc$keys, "BarbetMassin2012")
    }
    if (identical(fn, "esm_accessible_area")) {
      acc$keys <- c(acc$keys, if (!is.null(prov)) .esmverse_accessible_area_keys(prov) else "Barve2011")
    }
    if (identical(fn, "esm_select_thinning")) {
      acc$keys <- c(acc$keys, "Velazco2022")
    }
    if (identical(fn, "esm_infer_target_absences") || identical(fn, "esm_kde_bias")) {
      acc$keys <- c(acc$keys, "Phillips2009")
    }
    if (identical(fn, "esm_restrict_projection")) {
      acc$keys <- c(acc$keys, "Mendes2020", "Velazco2022")
    }
    if (identical(fn, "esm_dispersal_constrain")) {
      acc$keys <- c(acc$keys, "Engler2012", "Shipley2022")
    }
    if (identical(fn, "esm_simulate_dispersal")) {
      eng_d <- .esmverse_str1(if (!is.null(meta_o)) meta_o$engine else "")
      if (identical(eng_d, "radial_maturity")) {
        acc$keys <- c(acc$keys, "Engler2012")
      } else if (identical(eng_d, "moore_weighted")) {
        acc$keys <- c(acc$keys, "Nobis2014")
      } else if (identical(eng_d, "radial_suitability")) {
        acc$keys <- c(acc$keys, "Shipley2022")
      } else {
        acc$keys <- c(acc$keys, "Engler2012", "Nobis2014", "Shipley2022")
      }
    }
    if (identical(fn, "esm_explain_shift")) {
      acc$keys <- c(acc$keys, .esmverse_shapley_keys(obj, meta, meta_o, eng, is_lst, allow_tree_interactions = FALSE),
                    "Velazco2024", "Mesgaran2014")
    }
    if (identical(fn, "esm_variance_partition")) {
      acc$keys <- c(acc$keys, "Thuiller2019")
    }
    if (identical(fn, "esm_cnfa")) {
      acc$keys <- c(acc$keys, "Rinnan2019")
    }
    if (identical(fn, "esm_phylo_impute_niche")) {
      acc$keys <- c(acc$keys, .esmverse_phylo_impute_keys(obj))
    }
    if (identical(fn, "esm_fit_nested")) {
      acc$keys <- c(acc$keys, "Breiner2015", "Mateo2019", "Adde2023nsdm", "Guisan2025")
    }
    if (identical(fn, "esm_fit_nested_ffs")) {
      acc$keys <- c(acc$keys, "Breiner2015", "Meyer2018")
    }
    if (identical(fn, "esm_niche_breadth")) {
      acc$keys <- c(acc$keys, "Levins1968", "Warren2010")
    }
    if (identical(fn, "esm_niche_truncation")) {
      acc$keys <- c(acc$keys, "Brown2019", "Broennimann2012")
    }
    if (identical(fn, "esm_niche_overlap") || identical(fn, "esm_niche_matrix")) {
      acc$keys <- c(acc$keys, "Broennimann2012", "DiCola2017", "Schoener1968", "Warren2008")
      if ((!is.null(prov) && .esmverse_str1(prov$analogous_only) %in% c("both", "shared")) ||
          (is_lst && (!is.null(obj$NOT) || !is.null(obj$NDT) || !is.null(obj$PNTI)))) {
        acc$keys <- c(acc$keys, "Brown2019")
      }
    }
    if (identical(fn, "esm_niche_exposure")) {
      acc$keys <- c(acc$keys, "He2026climniche")
      if (identical(.esmverse_str1(meta$metric %||% (if (!is.null(meta_o)) meta_o$metric else NULL)), "cnfa")) {
        acc$keys <- c(acc$keys, "Rinnan2019")
      }
    }
    if (identical(fn, "esm_mask_habitat")) {
      acc$keys <- c(acc$keys, "Brooks2019")
    }
    if (identical(fn, "esm_report")) {
      acc$keys <- c(acc$keys, "Zurell2020")
    }
    if (identical(fn, "esm_extract_odmap")) {
      acc$keys <- c(acc$keys, "Zurell2020")
      fmt_od <- tolower(.esmverse_str1(meta$format %||% (if (!is.null(prov)) prov$format else NULL)))
      if (identical(fmt_od, "rmm") || inherits(obj, "RMM")) {
        acc$keys <- c(acc$keys, "Merow2019")
      }
    }
    if (identical(fn, "esm_calc_src") || identical(fn, "esm_plot_src")) {
      acc$keys <- c(acc$keys, "Thuiller2005", "Thuiller2009")
    }
    if (identical(fn, "esm_varimp_perm")) {
      acc$keys <- c(acc$keys, "Thuiller2009", "Breiman2001")
    }
    if (identical(fn, "esm_tune") || identical(fn, "esm_compare_algorithms")) {
      acc$keys <- c(acc$keys, "Breiner2015", "Breiner2018", "Allouche2006")
    }
    if (identical(fn, "esm_run_study")) {
      acc$keys <- c(acc$keys, "Breiner2015")
    }
    if (identical(fn, "esm_uncertainty_map")) {
      acc$keys <- c(acc$keys, "Velazco2022")
    }
    if (grepl("^esm_cube_", fn)) {
      acc$keys <- c(acc$keys, "Hijmans2026")
    }

    # --- fastcons ---
    if (identical(fn, "biodiv_suitability_to_resistance")) {
      acc$keys <- c(acc$keys, "Keeley2016")
    }
    if (identical(fn, "biodiv_connectivity")) {
      if (identical(m_meth, "circuit")) {
        acc$keys <- c(acc$keys, "McRae2008", "Anantharaman2020")
      } else if (identical(m_meth, "omniscape")) {
        acc$keys <- c(acc$keys, "Landau2021", "McRae2008", "Anantharaman2020")
      } else {
        has_p <- meta$has_patches
        has_c <- isTRUE(meta$has_corridor) || (is_lst && !is.null(obj$corridor))
        if (isTRUE(has_p) || (is.null(has_p) && !has_c)) {
          acc$keys <- c(acc$keys, "PascualHortal2006", "Saura2007", "Saura2010")
        }
        if (has_c) {
          acc$keys <- c(acc$keys, "vanEtten2017")
        }
      }
    }
    if (fn %in% c("biodiv_climate_velocity", "biodiv_multidim_velocity", "biodiv_mce", "biodiv_med")) {
      acc$keys <- c(acc$keys, .esmverse_climate_velocity_keys(fn, obj, meta, meta_o, is_lst))
    }
    if (identical(fn, "biodiv_biotic_velocity")) {
      bv_m <- .esmverse_str1(meta$mode %||% (if (!is.null(meta_o)) meta_o$mode else NULL))
      if (identical(bv_m, "distribution")) {
        acc$keys <- c(acc$keys, "Carroll2015", "Ordonez2013", "Smith2026enmSdmX")
      } else {
        acc$keys <- c(acc$keys, "Carroll2015", "Liu2025BioticVelocity")
      }
    }
    if (identical(fn, "biodiv_biotic_refugia") || identical(fn, "biodiv_functional_refugia")) {
      acc$keys <- c(acc$keys, "Carroll2015", "Liu2025BioticVelocity")
    }
    if (identical(fn, "biodiv_climate_stability")) {
      acc$keys <- c(acc$keys, "Owens2019")
      acc$extensions <- unique(c(acc$extensions, "biodiv_climate_stability uses linear 1 - minmax(|dx|/dt) transform (distinct from climateStability reciprocal-deviation rescaling)"))
    }
    if (identical(fn, "biodiv_climate_rep")) {
      acc$keys <- c(acc$keys, "Mingarro2018", "Mingarro2021")
    }
    if (identical(fn, "biodiv_refugia_index")) {
      acc$keys <- c(acc$keys, "Keppel2012", "Michalak2018")
    }
    if (identical(fn, "biodiv_iucn_critb")) {
      acc$keys <- c(acc$keys, "IUCN2024", "Bachman2011", "Dauby2017")
    }
    if (identical(fn, "biodiv_iucn_projected")) {
      acc$keys <- c(acc$keys, "IUCN2024", "Thuiller2005")
    }
    if (identical(fn, "biodiv_edge2") || identical(fn, "biodiv_edge")) {
      em_m <- .esmverse_str1(
        meta$method %||%
        (if (is_lst) obj$method else NULL) %||%
        (if (!is.null(meta_o)) meta_o$method else NULL)
      )
      if (identical(em_m, "edge1")) {
        acc$keys <- c(acc$keys, "Isaac2007")
      } else {
        acc$keys <- c(acc$keys, "Gumbs2023")
        nd_m <- suppressWarnings(as.integer(meta$n_pext_draws %||% (if (!is.null(meta_o)) meta_o$n_pext_draws else NA_integer_)))
        det_m <- !is.null(meta_o) && isTRUE(meta_o$deterministic_pext)
        if (!det_m && length(nd_m) >= 1L && is.finite(nd_m[1L]) && nd_m[1L] > 1L) {
          acc$extensions <- unique(c(acc$extensions, "EDGE2 category-based GE2 draws use fastcons uniform-quintile monotone Fritsch-Carlson spline"))
        }
      }
    }
    if (identical(fn, "biodiv_prioritize")) {
      exp_only_m <- isTRUE(meta$export_only) || (!is.null(meta_o) && isTRUE(meta_o$export_only))
      exp_pz_m   <- isTRUE(meta$export_prioritizr) ||
        (!is.null(meta_o) && isTRUE(meta_o$export_prioritizr)) ||
        (is_lst && !is.null(obj$prioritizr_inputs))
      is_phylo_m <- isTRUE(meta$phylogenetic) || (!is.null(meta_o) && isTRUE(meta_o$phylogenetic))
      rule_m     <- tolower(.esmverse_str1(meta$rule %||% (if (!is.null(meta_o)) meta_o$rule else NULL)))
      if (!exp_only_m) {
        acc$keys <- c(acc$keys, if (identical(rule_m, "abf")) "Moilanen2007" else "Moilanen2005")
      }
      if (exp_pz_m) {
        acc$keys <- c(acc$keys, "Hanson2025")
      }
      if (is_phylo_m) {
        acc$keys <- c(acc$keys, "Kling2025phylospatial")
      }
    }
    if (identical(fn, "cons_audit_milp_solution")) {
      acc$keys <- c(acc$keys, "Hanson2025")
    }

    # --- fastbiodiv ---
    if (identical(fn, "biodiv_canape") || identical(fn, "biodiv_canape_multiphylo")) {
      acc$keys <- c(acc$keys, "Mishler2014", "Nitta2023")
      m_can <- if (nzchar(nm_bd)) nm_bd else .esmverse_str1(if (!is.null(meta_o)) meta_o$null_model else "")
      if (m_can %in% c("curveball", "curveball_grouped")) {
        acc$keys <- c(acc$keys, "Strona2014")
      } else if (nzchar(m_can)) {
        acc$keys <- c(acc$keys, .esmverse_comm_null_keys(m_can))
      }
      sg_mode <- .esmverse_str1(meta$site_groups_mode %||% (if (!is.null(meta_o)) meta_o$site_groups_mode else NULL))
      if (sg_mode %in% c("random_grid", "random_hex")) {
        acc$keys <- c(acc$keys, "Kling2026phylospatial")
        acc$extensions <- unique(c(acc$extensions, "biodiv_canape spatial tiling uses fixed-orientation planar tiles (no random grid rotation)"))
      }
    }
    if (identical(fn, "biodiv_canape_prob")) {
      acc$keys <- c(acc$keys, "Mishler2014", "Nitta2023", "Kling2025", "Kling2025phylospatial", "Strona2014")
    }
    if (identical(fn, "biodiv_canape_convergence")) {
      acc$keys <- c(acc$keys, "Mishler2014", "Nitta2023", "Strona2014")
    }
    if (identical(fn, "biodiv_alpha") || identical(fn, "biodiv_phylo")) {
      acc$keys <- c(acc$keys, alpha_keys)
      if (alpha_tree || identical(fn, "biodiv_phylo")) acc$keys <- c(acc$keys, tree_keys)
    }
    if (identical(fn, "biodiv_alpha_prob")) {
      acc$keys <- c(acc$keys, "Kling2025phylospatial")
      no_tr_p <- isFALSE(meta$has_tree) || (!is.null(meta_o) && isFALSE(meta_o$has_tree))
      if (!no_tr_p) {
        acc$keys <- c(acc$keys, "Kling2019", "Faith1992", "Rosauer2009", "Mishler2014")
      } else {
        acc$keys <- c(acc$keys, "Crisp2001")
      }
    }
    if (identical(fn, "biodiv_hotspots")) {
      acc$keys <- c(acc$keys, "Prendergast1993", "Williams1996", "Kougioumoutzis2025")
      n_fut_m <- suppressWarnings(as.integer(meta$n_futures %||% (if (!is.null(meta_o)) meta_o$n_futures else NA_integer_)))
      if ((length(n_fut_m) >= 1L && is.finite(n_fut_m[1L]) && n_fut_m[1L] > 0L) ||
          (is_lst && !is.null(obj$refugia))) {
        acc$keys <- c(acc$keys, "Keppel2012")
      }
    }
    if (identical(fn, "biodiv_beta") || identical(fn, "biodiv_beta_temporal") ||
        identical(fn, "biodiv_beta_spatial")) {
      fam_b <- tolower(.esmverse_str1(meta$family %||% (if (!is.null(meta_o)) meta_o$family else NULL)))
      agg_b <- tolower(.esmverse_str1(meta$aggregation %||% (if (!is.null(meta_o)) meta_o$aggregation else NULL)))
      has_tr_b <- isTRUE(meta$has_tree) ||
        (!is.null(meta_o) && isTRUE(meta_o$has_tree)) ||
        (is.numeric(meta$n_trees) && length(meta$n_trees) >= 1L && is.finite(meta$n_trees[1L]) && meta$n_trees[1L] > 0L)
      fam_key <- if (identical(fam_b, "jaccard")) c("Carvalho2012", "Podani2011") else "Baselga2010"
      if (identical(agg_b, "epm_multisite")) {
        acc$keys <- c(acc$keys, "Title2022", fam_key)
      } else {
        acc$keys <- c(acc$keys, "Mota2023", fam_key)
      }
      if (has_tr_b) {
        acc$keys <- c(acc$keys, if (identical(fam_b, "jaccard")) "Cardoso2014" else "Leprieur2012")
      }
    }
    if (identical(fn, "biodiv_pairwise_beta")) {
      fam_pw <- tolower(.esmverse_first_str(
        meta$metric, meta$family,
        if (!is.null(meta_o)) meta_o$metric else NULL,
        if (!is.null(meta_o)) meta_o$family else NULL
      ))
      fam_pw_key <- if (identical(fam_pw, "jaccard")) c("Carvalho2012", "Podani2011") else "Baselga2010"
      acc$keys <- c(acc$keys, fam_pw_key, "Daru2020")
      if (isTRUE(meta$phylogenetic) ||
          (is.numeric(meta$n_trees) && length(meta$n_trees) >= 1L && is.finite(meta$n_trees[1L]) && meta$n_trees[1L] > 0L)) {
        acc$keys <- c(acc$keys, if (identical(fam_pw, "jaccard")) "Cardoso2014" else "Leprieur2012")
      }
    }
    if (identical(fn, "biodiv_gradient_shift")) {
      acc$keys <- c(acc$keys, "Lenoir2008")
    }
    if (identical(fn, "biodiv_bioregions")) {
      acc$keys <- c(acc$keys, "Daru2020", "Kreft2010")
      if (isTRUE(meta$compute_indval) || (is_lst && !is.null(obj$indval))) {
        acc$keys <- c(acc$keys, "Dufrene1997")
      }
    }
    if (identical(fn, "biodiv_gstar") || identical(fn, "biodiv_gstar_consensus") ||
        identical(fn, "biodiv_gstar_transitions")) {
      acc$keys <- c(acc$keys, "Ord1995", "Bivand2018", "Parry2024")
      padj_g <- toupper(.esmverse_str1(meta$p_adjust %||% (if (!is.null(meta_o)) meta_o$p_adjust else NULL)))
      if (padj_g %in% c("BH", "FDR") || isTRUE(meta$use_adjusted)) {
        acc$keys <- c(acc$keys, "Benjamini1995")
      }
    }
    if (identical(fn, "biodiv_pa_coverage")) {
      acc$keys <- c(acc$keys, "Pebesma2018", "Hijmans2026")
    }
    if (identical(fn, "biodiv_ses_phylo")) {
      acc$keys <- c(acc$keys, "Kembel2010")
      m_sp <- if (nzchar(nm_bd)) nm_bd else .esmverse_str1(if (!is.null(meta_o)) meta_o$null_model else "")
      if (identical(m_sp, "spatial_swap")) {
        acc$extensions <- unique(c(acc$extensions, "local distance-constrained Curveball spatial_swap (distinct from SESraster weighted placement)"))
      }
      acc$keys <- c(acc$keys, .esmverse_comm_null_keys(m_sp))
    }
    if (identical(fn, "biodiv_functional")) {
      ms_f <- meta$metrics %||% (if (!is.null(meta_o)) meta_o$metrics else NULL)
      dm_f <- meta$dist_method %||% (if (!is.null(meta_o)) meta_o$dist_method else NULL)
      acc$keys <- c(acc$keys, .esmverse_ses_func_keys(ms_f, "", dm_f))
    }
    if (identical(fn, "biodiv_ses_functional")) {
      ms <- meta$metrics %||% (if (!is.null(meta_o)) meta_o$metrics else NULL)
      m_sf <- if (nzchar(nm_bd)) nm_bd else .esmverse_str1(if (!is.null(meta_o)) meta_o$null_model else "")
      dm_sf <- meta$dist_method %||% (if (!is.null(meta_o)) meta_o$dist_method else NULL)
      acc$keys <- c(acc$keys, .esmverse_ses_func_keys(ms, m_sf, dm_sf))
      if (identical(m_sf, "spatial_swap")) {
        acc$extensions <- unique(c(acc$extensions, "local distance-constrained Curveball spatial_swap (distinct from SESraster weighted placement)"))
      }
    }
    if (identical(fn, "biodiv_sesam_prr")) {
      acc$keys <- c(acc$keys, "Guisan2011", "DAmen2015", "DiCola2017")
    }
    if (identical(fn, "biodiv_evol_rates")) {
      acc$keys <- c(acc$keys, "Jetz2012", "Title2022")
    }
    if (identical(fn, "biodiv_disparity") || identical(fn, "biodiv_beta_disparity")) {
      acc$keys <- c(acc$keys, "Title2022")
    }
    if (identical(fn, "biodiv_phylogeography")) {
      acc$keys <- c(acc$keys, "Mondanaro2025", "Schoener1968")
    }
    if (identical(fn, "biodiv_endemism_weighted_change")) {
      acc$keys <- c(acc$keys, "Crisp2001", "Rosauer2009")
      is_pr_ec <- isTRUE(meta$probabilistic) || (!is.null(meta_o) && isTRUE(meta_o$probabilistic))
      if (is_pr_ec) {
        acc$keys <- c(acc$keys, "Kling2025phylospatial")
      } else {
        acc$keys <- c(acc$keys, "AlvesFerreira2024")
      }
      has_tr_ec <- isTRUE(meta$has_tree) ||
        (is.numeric(meta$n_trees) && length(meta$n_trees) >= 1L && is.finite(meta$n_trees[1L]) && meta$n_trees[1L] > 0L) ||
        (!is.null(meta_o) && isTRUE(meta_o$has_tree)) ||
        (is_lst && !is.null(obj$phylo))
      if (has_tr_ec) {
        acc$keys <- c(acc$keys, "Faith1992", "Mishler2014")
      }
    }
    if (identical(fn, "biodiv_fragmentation")) {
      acc$keys <- c(acc$keys, "Hesselbarth2019")
    }
    if (identical(fn, "biodiv_zeta")) {
      acc$keys <- c(acc$keys, "Hui2014", "Latombe2018")
    }
    if (identical(fn, "biodiv_to_raster")) {
      acc$keys <- c(acc$keys, "Hijmans2026")
    } else if (identical(fn, "biodiv_as_cube") || identical(fn, "biodiv_unpack")) {
      if (.esmverse_is_raster_backed(obj, meta, meta_o, is_lst)) {
        acc$keys <- c(acc$keys, "Hijmans2026")
      }
    }

    # --- fastrelief ---
    non_relief_plots <- c(
      "biodiv_plot_null", "biodiv_plot_raincloud", "biodiv_plot_beta",
      "biodiv_plot_elev_shift", "biodiv_plot_prioritize"
    )
    if (identical(fn, "biodiv_relief")) {
      acc$keys <- c(acc$keys, "Imhof1982", "Horn1981", "Crow1984", "Felzenszwalb2012")
    } else if (identical(fn, "biodiv_composite_native")) {
      acc$keys <- c(acc$keys, "Porter1984")
    } else if (identical(pkg_m, "fastrelief") && grepl("^biodiv_map_", fn)) {
      acc$keys <- c(acc$keys, "Wickham2016")
      rel_st <- .esmverse_str1(meta$relief_style)
      if (nzchar(rel_st) || (is_lst && is.list(obj$relief))) {
        acc$keys <- c(acc$keys, "Imhof1982", "Horn1981")
      }
      pal_n <- .esmverse_str1(meta$palette_name)
      if (identical(pal_n, "batlow")) {
        acc$keys <- c(acc$keys, "Crameri2020")
        acc$extensions <- unique(c(acc$extensions, "batlow uses base R grDevices::hcl.colors() HCL approximation"))
      } else if (identical(pal_n, "canape_okabe")) {
        acc$keys <- c(acc$keys, "Okabe2008", "Nitta2023")
        acc$extensions <- unique(c(acc$extensions, "canape_okabe includes two local colour substitutions (#507FFF Paleo, #D9D9D9 NS)"))
      } else if (identical(pal_n, "bivariate_3x3")) {
        acc$keys <- c(acc$keys, "Prener2025")
      }
      fam_m <- .esmverse_str1(meta$family)
      if (identical(fam_m, "canape") || identical(fn, "biodiv_map_canape")) {
        acc$keys <- c(acc$keys, "Mishler2014", "Nitta2023")
      } else if (identical(fam_m, "gstar") || identical(fn, "biodiv_map_gstar")) {
        acc$keys <- c(acc$keys, "Ord1995")
      } else if (identical(fam_m, "bioregions") || identical(fn, "biodiv_map_bioregions")) {
        acc$keys <- c(acc$keys, "Daru2020", "Kreft2010")
      } else if (identical(fam_m, "connectivity") || identical(fn, "biodiv_map_connectivity")) {
        lyr_m <- .esmverse_str1(meta$layer)
        if (identical(lyr_m, "corridor")) {
          acc$keys <- c(acc$keys, "vanEtten2017")
        } else if (identical(lyr_m, "norm_current")) {
          acc$keys <- c(acc$keys, "McRae2008", "Landau2021")
        } else if (identical(lyr_m, "dpc")) {
          acc$keys <- c(acc$keys, "Saura2007", "Saura2010")
        } else {
          acc$keys <- c(acc$keys, "McRae2008")
        }
      }
    }
    if (fn %in% non_relief_plots) {
      # Diagnostic ggplots NEVER cite relief shading; cite ggplot2 + plot method
      acc$keys <- c(acc$keys, "Wickham2016")
      if (identical(fn, "biodiv_plot_raincloud")) {
        acc$keys <- c(acc$keys, "Allen2021")
      } else if (identical(fn, "biodiv_plot_beta")) {
        acc$keys <- c(acc$keys, "Carvalho2012", "Podani2011")
      } else if (identical(fn, "biodiv_plot_elev_shift")) {
        acc$keys <- c(acc$keys, "Allen2021")
      } else if (identical(fn, "biodiv_plot_prioritize")) {
        acc$keys <- c(acc$keys, "Moilanen2005")
      } else if (identical(fn, "biodiv_plot_null")) {
        src_fn      <- .esmverse_str1(meta$source_function)
        src_cls_raw <- meta$source_classes %||% meta$source_class
        src_cls     <- as.character(src_cls_raw)
        src_cls     <- src_cls[!is.na(src_cls) & nzchar(trimws(src_cls))]
        src_meth    <- .esmverse_str1(meta$source_method)
        src_nm      <- .esmverse_str1(meta$source_null_method)
        src_smp     <- .esmverse_str1(meta$source_sampler)
        src_pw      <- isTRUE(meta$source_pairwise)
        if (nzchar(src_fn) || length(src_cls) > 0L) {
          proxy_body <- list()
          if (nzchar(src_meth) || nzchar(src_nm) || nzchar(src_smp)) {
            proxy_body$metadata <- list(
              method     = if (nzchar(src_meth)) src_meth else NA_character_,
              null_model = if (nzchar(src_nm)) src_nm else NA_character_,
              sampler    = if (nzchar(src_smp)) src_smp else NA_character_
            )
            proxy_body$provenance <- list(
              method = if (nzchar(src_meth)) src_meth else if (nzchar(src_nm)) src_nm else NA_character_
            )
          }
          if (src_pw) proxy_body$pairwise <- TRUE
          proxy <- structure(proxy_body, class = if (length(src_cls) > 0L) src_cls else "list")
          if (nzchar(src_fn)) {
            attr(proxy, "esmverse_meta") <- list(
              schema        = "esmverse_meta_v1",
              package       = NA_character_,
              function_name = src_fn,
              method        = if (nzchar(src_meth)) src_meth else NA_character_,
              null_method   = if (nzchar(src_nm)) src_nm else NA_character_,
              null_model    = if (nzchar(src_nm)) src_nm else if (nzchar(src_meth)) src_meth else NA_character_
            )
          }
          acc <- .esmverse_collect_provenance(proxy, acc, depth = depth + 1L)
        }
      }
    }

    # --- v1.2.0 / fastnulls + fastesm Null-Model Suite exact resolution ---
    if (identical(fn, "esm_null_test")) {
      m_use <- if (nzchar(nm_esm)) nm_esm else .esmverse_str1(if (!is.null(prov)) prov$method else "")
      acc$keys <- c(acc$keys, .esmverse_esm_null_keys(m_use, prov, meta, eng))
    }
    if (identical(fn, "null_distance_matched")) {
      var_f <- .esmverse_str1(if (!is.null(prov)) prov$variant else "")
      acc$keys <- c(acc$keys, "Osborne2022")
      if (identical(var_f, "rare_endemic") || grepl("rare_endemic", eng)) {
        acc$extensions <- unique(c(acc$extensions, "distance_matched rare_endemic variant (ESM-verse extension)"))
      }
    }
    if (fn %in% c("esm_cohort_bh", "null_msr_test")) {
      acc$keys <- c(acc$keys, "Benjamini1995")
    }
    if (identical(fn, "cons_compare_caz_milp")) {
      acc$keys <- c(acc$keys, "Moilanen2005", "Hanson2025")
    }
    if (fn %in% c("null_msr", "null_msr_test")) {
      acc$keys <- c(acc$keys, "Wagner2015")
      msr_p_eng <- .esmverse_str1(if (!is.null(prov)) prov$engine else "")
      if (grepl("exact_mem|lanczos_mem", eng) || msr_p_eng %in% c("exact_mem", "lanczos_mem")) {
        acc$keys <- c(acc$keys, "Dray2012")
      }
    }
    if (identical(fn, "null_landscape")) {
      diag_attr <- attr(obj, "esm_landscape_diagnostics") %||% attr(obj, "null_landscape_diagnostics")
      tp_l <- .esmverse_str1(
        meta$type %||%
        (if (!is.null(prov)) prov$type else NULL) %||%
        (if (is.list(diag_attr) && !isS4(diag_attr)) diag_attr$type else NULL)
      )
      if (grepl("variogram", eng) || identical(tp_l, "variogram_match")) {
        acc$keys <- c(acc$keys, "Cressie1985", "Beale2008", "Wood1994", "Dietrich1997")
      } else if (grepl("grf|fbm", eng) || tp_l %in% c("grf", "fbm")) {
        acc$keys <- c(acc$keys, "Wood1994", "Dietrich1997", "Sciaini2018")
      } else if (grepl("gradient|mosaic", eng) || tp_l %in% c("gradient", "mosaic")) {
        acc$keys <- c(acc$keys, "Sciaini2018")
      }
      if (.esmverse_null_landscape_cor_proj(obj, prov, is_lst)) acc$keys <- c(acc$keys, "Higham2002")
    }
    if (identical(fn, "esm_geo_null") || identical(fn, "esm_pwd_sample")) {
      acc$keys <- c(acc$keys, "Hijmans2012")
    }
    if (identical(fn, "esm_null_study")) {
      p_adj_s <- .esmverse_str1(if (!is.null(prov)) prov$p_adjust else "BH")
      if (!nzchar(p_adj_s)) p_adj_s <- "BH"
      if (identical(p_adj_s, "BH")) {
        acc$keys <- c(acc$keys, "Benjamini1995")
      }
      m_use <- if (nzchar(nm_esm)) nm_esm else .esmverse_str1(if (!is.null(prov)) prov$method else "")
      prov_ns <- .esmverse_null_study_prov(obj, prov, is_lst)
      acc$keys <- c(acc$keys, .esmverse_esm_null_keys(m_use, prov_ns, meta, eng))
    }
    if (identical(fn, "esm_rangebreak_test")) {
      acc$keys <- c(acc$keys, "Glor2011", "Warren2008", "Warren2021")
    }
    if (identical(fn, "esm_ellipsoid_overlap")) {
      acc$keys <- c(acc$keys, "OsorioOlvera2020", "Cobos2020ellipsenm")
      em_m <- .esmverse_str1(if (!is.null(prov)) prov$method else "")
      if (grepl("mcd", eng) || identical(em_m, "mcd")) {
        acc$keys <- c(acc$keys, "Rousseeuw1999")
      } else if (grepl("mve", eng) || identical(em_m, "mve")) {
        acc$keys <- c(acc$keys, "Rousseeuw1985")
      }
    }
    if (identical(fn, "esm_niche_signal")) {
      acc$keys <- c(acc$keys, "Cobos2022", "AriasGiraldo2024", "Benjamini1995")
    }
    if (identical(fn, "null_randomize") || identical(fn, "null_community_test")) {
      m_use <- if (nzchar(nm_bd)) nm_bd else .esmverse_str1(if (!is.null(meta_o)) meta_o$method else "")
      if (identical(m_use, "strata_shuffle")) {
        acc$extensions <- unique(c(acc$extensions, "strata_shuffle continuous quantile permutation (ESM-verse extension; not nullcat)"))
      } else {
        acc$keys <- c(acc$keys, .esmverse_comm_null_keys(m_use))
        if (identical(m_use, "spatial_swap")) {
          acc$extensions <- unique(c(acc$extensions, "local distance-constrained Curveball spatial_swap (distinct from SESraster weighted placement)"))
        }
      }
    }
    if (identical(fn, "null_cooccurrence")) {
      acc$keys <- c(acc$keys, "Stone1990")
      if (is_lst && !is.null(obj$pairwise)) acc$keys <- c(acc$keys, "Benjamini1995")
      m_use <- .esmverse_str1(if (!is.null(meta_o)) meta_o$method else nm_bd)
      if (!nzchar(m_use)) m_use <- nm_bd
      if (identical(m_use, "env_constrained") || grepl("^env_constrained", nm_bd)) {
        acc$keys <- c(acc$keys, "PeresNeto2001")
        smp <- .esmverse_str1(if (!is.null(meta_o)) meta_o$sampler else "")
        if (identical(smp, "ecospat_rank") || grepl("ecospat_rank", nm_bd)) {
          acc$keys <- c(acc$keys, "DiCola2017")
        } else if (identical(smp, "pps_successive") || grepl("pps_successive", nm_bd)) {
          acc$keys <- c(acc$keys, "Efraimidis2006")
        }
      } else if (m_use %in% c("sim9", "curveball", "spatial_swap")) {
        acc$keys <- c(acc$keys, "Gotelli2000", "Strona2014")
        if (identical(m_use, "spatial_swap")) {
          acc$extensions <- unique(c(acc$extensions, "local distance-constrained Curveball spatial_swap (distinct from SESraster weighted placement)"))
        }
      } else {
        acc$keys <- c(acc$keys, "Gotelli2000")
      }
    }
    if (identical(fn, "null_pam")) {
      acc$keys <- c(acc$keys, "Arita2008", "Arita2012", "OsorioOlvera2022", "Schluter1984", "Whittaker1960")
      m_use <- if (nzchar(nm_bd)) nm_bd else .esmverse_str1(if (!is.null(meta_o)) meta_o$method else "")
      acc$keys <- c(acc$keys, .esmverse_comm_null_keys(m_use))
    }
  }

  # Guard list access with `is_lst` during class-based resolution.
  cls <- class(obj)
  eng_s3 <- if (is.list(meta) && !isS4(meta)) .esmverse_str1(meta$engine_used) else ""
  if (any(grepl("^(bivrf|biv_rf|biv_esm)", cls))) {
    acc$packages <- unique(c(acc$packages, "bivrfexact"))
    acc$methods  <- unique(c(acc$methods, cls[1L]))
    acc$keys     <- c(acc$keys, "Breiner2015", "Breiner2018", "Valavi2021", rf_keys())
    if (inherits(obj, "bivrf_ale")) acc$keys <- c(acc$keys, "Apley2020")
    if (inherits(obj, "bivrf_shapley")) {
      acc$keys <- c(acc$keys, .esmverse_shapley_keys(obj, meta, meta_o, eng_s3, is_lst, allow_tree_interactions = TRUE))
    }
  }
  fastesm_classes <- c(
    "esm_fit", "esm_multi_fit", "esm_ensemble", "esm_eval", "esm_proc",
    "esm_projection", "esm_eval_strip", "esm_folds", "esm_dataset", "esm_absences", "esm_restricted_projection",
    "esm_habitat_mask", "esm_niche_overlap", "esm_niche_truncation", "esm_niche_breadth",
    "esm_niche_matrix", "esm_report", "esm_occurrences", "esm_aoa",
    "esm_ale", "esm_shapley", "esm_explain_shift", "esm_variance_partition",
    "esm_cnfa", "esm_cnfa_batch", "esm_phylo_impute_niche", "esm_nested",
    "esm_nested_fit", "esm_nested_projection", "esm_dispersal",
    "esm_dispersal_sim", "esm_varselect", "esm_tune", "esm_varimp_perm",
    "esm_uncertainty", "esm_preflight", "esm_thinning_selection", "esm_cube",
    "esm_study", "esm_factorial", "esm_formulations", "esm_biv_bundle"
  )
  if (any(cls %in% fastesm_classes)) {
    acc$packages <- unique(c(acc$packages, "fastesm"))
    acc$methods  <- unique(c(acc$methods, cls[1L]))
  }
  if (is_lst && inherits(obj, c("esm_fit", "esm_multi_fit", "esm_ensemble"))) {
    learners <- tolower(as.character(obj$algorithm %||% obj$algorithms %||% character()))
    if ("gam" %in% learners) {
      acc$keys <- c(acc$keys, "Wood2011")
    }
    if ("firth_glm" %in% learners) {
      acc$keys <- c(acc$keys, "Firth1993", "Kosmidis2009")
    }
    if ("qda" %in% learners) {
      acc$keys <- c(acc$keys, "Friedman1989")
    }
    if ("ppm" %in% learners) {
      acc$keys <- c(acc$keys, "Berman1992", "Warton2010", "Renner2015")
      ppm_fit <- if (inherits(obj, "esm_fit")) obj else obj$fits[["ppm"]]
      if (is.list(ppm_fit) && isTRUE(ppm_fit$provenance$algo_args$alpha > 0)) {
        acc$keys <- c(acc$keys, "Friedman2010")
      }
    }
  }
  if (inherits(obj, "esm_fit") || inherits(obj, "esm_multi_fit")) {
    acc$keys <- c(acc$keys, "Breiner2015", "Breiner2018")
    if (is_lst) {
      alg_v <- tolower(as.character(obj$algorithm %||% obj$algorithms %||% character(0)))
      if ("rf" %in% alg_v) {
        acc$packages <- unique(c(acc$packages, "bivrfexact"))
        acc$keys <- c(acc$keys, "Valavi2021", rf_keys())
      }
      if ("maxnet" %in% alg_v) {
        acc$keys <- c(acc$keys, "Phillips2017")
      }
    }
  }
  if (inherits(obj, "esm_ensemble")) {
    acc$keys <- c(acc$keys, "Thuiller2009", "Velazco2022", "Breiner2015")
    if (is_lst) {
      algs_e <- tolower(as.character(obj$algorithms %||% character(0)))
      if ("rf" %in% algs_e) {
        acc$packages <- unique(c(acc$packages, "bivrfexact"))
        acc$keys <- c(acc$keys, "Valavi2021", rf_keys())
      }
      if ("maxnet" %in% algs_e) {
        acc$keys <- c(acc$keys, "Phillips2017")
      }
    }
  }
  if (inherits(obj, "esm_eval")) {
    acc$keys <- c(acc$keys, eval_keys())
    if (is_lst && is.data.frame(obj$metrics) && "CRPS_ens" %in% names(obj$metrics) &&
        nrow(obj$metrics) >= 1L && is.finite(obj$metrics$CRPS_ens[1L])) {
      acc$keys <- c(acc$keys, "Gneiting2007")
    }
  }
  if (inherits(obj, "esm_proc")) {
    acc$keys <- c(acc$keys, "Peterson2008", "AriasGiraldo2024")
  }
  if (inherits(obj, "esm_projection")) {
    acc$keys <- c(acc$keys, .esmverse_project_keys(obj, meta, prov, is_lst))
  }
  if (inherits(obj, "esm_nested_projection")) {
    acc$keys <- c(acc$keys, "Breiner2015", "Mateo2019", "Adde2023nsdm", "Guisan2025")
  }
  if (inherits(obj, "esm_eval_strip")) {
    acc$keys <- c(acc$keys, .esmverse_eval_strip_keys(meta, prov))
  }
  if (inherits(obj, "esm_niche_breadth")) {
    acc$keys <- c(acc$keys, "Levins1968", "Warren2010")
  }
  if (inherits(obj, "esm_niche_truncation")) {
    acc$keys <- c(acc$keys, "Brown2019", "Broennimann2012")
  }
  if (inherits(obj, "esm_niche_overlap") || inherits(obj, "esm_niche_matrix")) {
    acc$keys <- c(acc$keys, "Broennimann2012", "DiCola2017", "Schoener1968", "Warren2008")
    if (is_lst && !is.null(obj$niche_dyn)) acc$keys <- c(acc$keys, "Atwater2018")
    if ((!is.null(prov) && .esmverse_str1(prov$analogous_only) %in% c("both", "shared")) ||
        (is_lst && (!is.null(obj$NOT) || !is.null(obj$NDT) || !is.null(obj$PNTI)))) {
      acc$keys <- c(acc$keys, "Brown2019")
    }
  }
  if (inherits(obj, "esm_restricted_projection")) {
    acc$keys <- c(acc$keys, "Mendes2020", "Velazco2022")
  }
  if (inherits(obj, "esm_absences")) {
    acc$keys <- c(acc$keys, "Phillips2009")
  }
  if (inherits(obj, "esm_habitat_mask")) {
    acc$keys <- c(acc$keys, "Brooks2019")
  }
  if (inherits(obj, "esm_aoa")) {
    acc$keys <- c(acc$keys, "Meyer2021")
    if ((!is.null(prov) && isTRUE(prov$compute_lpd)) || (is_lst && !is.null(obj$LPD))) {
      acc$keys <- c(acc$keys, "Schumacher2025")
    }
  }
  if (inherits(obj, "esm_ale")) {
    acc$keys <- c(acc$keys, "Apley2020", "Breiner2015")
  }
  if (inherits(obj, "esm_shapley")) {
    acc$keys <- c(acc$keys, .esmverse_shapley_keys(obj, meta, meta_o, eng_s3, is_lst, allow_tree_interactions = FALSE), "Breiner2015")
  }
  if (inherits(obj, "esm_explain_shift")) {
    acc$keys <- c(acc$keys, .esmverse_shapley_keys(obj, meta, meta_o, eng_s3, is_lst, allow_tree_interactions = FALSE),
                  "Velazco2024", "Mesgaran2014")
  }
  if (inherits(obj, "esm_variance_partition")) {
    acc$keys <- c(acc$keys, "Thuiller2019")
  }
  if (inherits(obj, "esm_cnfa") || inherits(obj, "esm_cnfa_batch")) {
    acc$keys <- c(acc$keys, "Rinnan2019")
  }
  if (inherits(obj, "esm_phylo_impute_niche")) {
    acc$keys <- c(acc$keys, .esmverse_phylo_impute_keys(obj))
  }
  if (inherits(obj, "esm_nested")) {
    acc$keys <- c(acc$keys, "Breiner2015", "Mateo2019", "Adde2023nsdm", "Guisan2025")
  }
  if (inherits(obj, "esm_nested_fit")) {
    acc$keys <- c(acc$keys, "Breiner2015", "Meyer2018")
  }
  if (inherits(obj, "esm_dispersal")) {
    acc$keys <- c(acc$keys, "Engler2012", "Shipley2022")
  }
  if (inherits(obj, "esm_dispersal_sim")) {
    eng_d <- .esmverse_str1(if (!is.null(meta_o)) meta_o$engine else "")
    if (identical(eng_d, "radial_maturity")) {
      acc$keys <- c(acc$keys, "Engler2012")
    } else if (identical(eng_d, "moore_weighted")) {
      acc$keys <- c(acc$keys, "Nobis2014")
    } else if (identical(eng_d, "radial_suitability")) {
      acc$keys <- c(acc$keys, "Shipley2022")
    } else {
      acc$keys <- c(acc$keys, "Engler2012", "Nobis2014", "Shipley2022")
    }
  }
  if (inherits(obj, "esm_folds")) {
    fm <- .esmverse_str1(if (is_lst) obj$method_used %||% (if (!is.null(prov)) prov$method_used else NULL) else NULL)
    acc$keys <- c(acc$keys, .esmverse_folds_keys(fm, prov))
  }
  if (inherits(obj, "esm_occurrences")) {
    if (!is.null(prov) && isTRUE(prov$use_coordinate_cleaner)) {
      acc$keys <- c(acc$keys, "Zizka2019")
    }
    if (!is.null(prov) && identical(.esmverse_str1(prov$thin_method), "spThin")) {
      acc$keys <- c(acc$keys, "AielloLammens2015")
    }
  }
  if (inherits(obj, "esm_varselect")) {
    acc$keys <- c(acc$keys, "Dormann2013")
    if (!is.null(prov)) {
      vs_m <- .esmverse_str1(prov$method)
      if (identical(vs_m, "vif_only") || grepl("vif", vs_m, ignore.case = TRUE)) {
        acc$keys <- c(acc$keys, "Naimi2023usdm")
      }
      if (identical(vs_m, "ffs")) acc$keys <- c(acc$keys, "Meyer2018")
      if (identical(vs_m, "enet_rf_consensus")) acc$keys <- c(acc$keys, "Adde2023")
      vs_pm <- .esmverse_str1(prov$preference_mode)
      if (isTRUE(prov$cor_mixed) || (nzchar(vs_pm) && !identical(vs_pm, "none"))) {
        acc$keys <- c(acc$keys, "Benito2023")
      }
    }
  }
  if (inherits(obj, "esm_thinning_selection") || inherits(obj, "esm_uncertainty")) {
    acc$keys <- c(acc$keys, "Velazco2022")
  }
  if (inherits(obj, "esm_varimp_perm")) {
    acc$keys <- c(acc$keys, "Thuiller2009", "Breiman2001")
  }
  if (inherits(obj, "esm_tune")) {
    acc$keys <- c(acc$keys, "Breiner2015", "Breiner2018", "Allouche2006")
  }
  if (inherits(obj, "esm_study")) {
    acc$keys <- c(acc$keys, "Breiner2015")
  }
  if (inherits(obj, "esm_cube")) {
    acc$keys <- c(acc$keys, "Hijmans2026")
  }
  if (inherits(obj, "esm_dataset") &&
      (is.null(prov) || !identical(.esmverse_str1(prov$stage), "sample_pseudoabs"))) {
    acc$keys <- c(acc$keys, "BarbetMassin2012")
  }
  if (inherits(obj, "esm_report")) {
    acc$keys <- c(acc$keys, "Zurell2020")
  }
  if (inherits(obj, "esm_odmap")) {
    acc$packages <- unique(c(acc$packages, "fastesm"))
    acc$methods  <- unique(c(acc$methods, "esm_extract_odmap"))
    acc$keys     <- c(acc$keys, "Zurell2020")
  }
  if (inherits(obj, "RMM")) {
    acc$packages <- unique(c(acc$packages, "fastesm"))
    acc$methods  <- unique(c(acc$methods, "esm_extract_odmap"))
    acc$keys     <- c(acc$keys, "Zurell2020", "Merow2019")
  }
  if (inherits(obj, "esm_niche_exposure") || inherits(obj, "esm_niche_exposure_batch")) {
    acc$packages <- unique(c(acc$packages, "fastesm"))
    acc$methods <- unique(c(acc$methods, "esm_niche_exposure"))
    acc$keys <- c(acc$keys, "He2026climniche")
    if (identical(.esmverse_str1(meta_o$metric), "cnfa")) {
      acc$keys <- c(acc$keys, "Rinnan2019")
    }
  }

  # --- fastcons classes ---
  if (inherits(obj, "biodiv_connectivity")) {
    acc$packages <- unique(c(acc$packages, "fastcons"))
    acc$methods  <- unique(c(acc$methods, "biodiv_connectivity"))
    if (is_lst) {
      if (!is.null(obj$n_patches) && is.numeric(obj$n_patches) && length(obj$n_patches) >= 1L &&
          is.finite(obj$n_patches[1L]) && obj$n_patches[1L] > 0L) {
        acc$keys <- c(acc$keys, "PascualHortal2006", "Saura2007", "Saura2010")
      }
      if (!is.null(obj$corridor)) {
        acc$keys <- c(acc$keys, "vanEtten2017")
      }
      if (is.list(obj$circuit) && !isS4(obj$circuit)) {
        if (identical(.esmverse_str1(obj$circuit$mode), "omniscape")) {
          acc$keys <- c(acc$keys, "Landau2021", "McRae2008", "Anantharaman2020")
        } else {
          acc$keys <- c(acc$keys, "McRae2008", "Anantharaman2020")
        }
      }
      if (!is.null(obj$resistance)) {
        acc <- .esmverse_collect_provenance(obj$resistance, acc, depth = depth + 1L)
      }
    }
  }
  if (inherits(obj, "biodiv_vocc")) {
    acc$packages <- unique(c(acc$packages, "fastcons"))
    acc$methods  <- unique(c(acc$methods, "biodiv_vocc"))
    fn_vocc <- if (is.list(meta) && !isS4(meta)) .esmverse_str1(meta$function_name) else ""
    acc$keys <- c(acc$keys, .esmverse_climate_velocity_keys(fn_vocc, obj, meta, meta_o, is_lst))
    if (is_lst && "no_analog_pct" %in% names(obj)) {
      acc$methods <- unique(c(acc$methods, "biodiv_multidim_velocity"))
    }
  }
  if (inherits(obj, "biodiv_biotic_velocity")) {
    acc$packages <- unique(c(acc$packages, "fastcons"))
    acc$methods <- unique(c(acc$methods, "biodiv_biotic_velocity"))
    bv_m_c <- .esmverse_str1(meta_o$mode)
    if (identical(bv_m_c, "distribution")) {
      acc$keys <- c(acc$keys, "Carroll2015", "Ordonez2013", "Smith2026enmSdmX")
    } else {
      acc$keys <- c(acc$keys, "Carroll2015", "Liu2025BioticVelocity")
    }
  }
  if (inherits(obj, "biodiv_biotic_refugia") || inherits(obj, "biodiv_functional_refugia")) {
    acc$packages <- unique(c(acc$packages, "fastcons"))
    acc$methods <- unique(c(acc$methods, cls[1L]))
    acc$keys <- c(acc$keys, "Carroll2015", "Liu2025BioticVelocity")
  }
  if (inherits(obj, "biodiv_climate_stability")) {
    acc$packages <- unique(c(acc$packages, "fastcons"))
    acc$methods <- unique(c(acc$methods, "biodiv_climate_stability"))
    acc$keys <- c(acc$keys, "Owens2019")
    acc$extensions <- unique(c(acc$extensions, "biodiv_climate_stability uses linear 1 - minmax(|dx|/dt) transform (distinct from climateStability reciprocal-deviation rescaling)"))
  }
  if (inherits(obj, "biodiv_climate_rep")) {
    acc$packages <- unique(c(acc$packages, "fastcons"))
    acc$methods <- unique(c(acc$methods, "biodiv_climate_rep"))
    acc$keys <- c(acc$keys, "Mingarro2018", "Mingarro2021")
  }
  if (inherits(obj, "biodiv_edge")) {
    acc$packages <- unique(c(acc$packages, "fastcons"))
    acc$methods  <- unique(c(acc$methods, "biodiv_edge"))
    em_c <- .esmverse_str1(
      (if (is_lst) obj$method else NULL) %||%
      (if (!is.null(meta_o)) meta_o$method else NULL)
    )
    if (identical(em_c, "edge1")) {
      acc$keys <- c(acc$keys, "Isaac2007")
    } else {
      acc$keys <- c(acc$keys, "Gumbs2023")
      nd_c <- suppressWarnings(as.integer(if (!is.null(meta_o)) meta_o$n_pext_draws else NA_integer_))
      det_c <- !is.null(meta_o) && isTRUE(meta_o$deterministic_pext)
      if (!det_c && length(nd_c) >= 1L && is.finite(nd_c[1L]) && nd_c[1L] > 1L) {
        acc$extensions <- unique(c(acc$extensions, "EDGE2 category-based GE2 draws use fastcons uniform-quintile monotone Fritsch-Carlson spline"))
      }
    }
  }
  if (inherits(obj, "biodiv_priority")) {
    acc$packages <- unique(c(acc$packages, "fastcons"))
    acc$methods  <- unique(c(acc$methods, "biodiv_priority"))
    exp_only_c <- !is.null(meta_o) && isTRUE(meta_o$export_only)
    exp_pz_c   <- (!is.null(meta_o) && isTRUE(meta_o$export_prioritizr)) ||
      (is_lst && !is.null(obj$prioritizr_inputs))
    is_phylo_c <- !is.null(meta_o) && isTRUE(meta_o$phylogenetic)
    rule_c     <- tolower(.esmverse_str1(if (!is.null(meta_o)) meta_o$rule else NULL))
    if (!exp_only_c) {
      acc$keys <- c(acc$keys, if (identical(rule_c, "abf")) "Moilanen2007" else "Moilanen2005")
    }
    if (exp_pz_c) {
      acc$keys <- c(acc$keys, "Hanson2025")
    }
    if (is_phylo_c) {
      acc$keys <- c(acc$keys, "Kling2025phylospatial")
    }
  }
  if (inherits(obj, "biodiv_refugia")) {
    acc$packages <- unique(c(acc$packages, "fastcons"))
    acc$methods  <- unique(c(acc$methods, "biodiv_refugia"))
    acc$keys     <- c(acc$keys, "Keppel2012", "Michalak2018")
  }
  if (inherits(obj, "cons_milp_audit")) {
    acc$packages <- unique(c(acc$packages, "fastcons"))
    acc$methods  <- unique(c(acc$methods, "cons_audit_milp_solution"))
    acc$keys     <- c(acc$keys, "Hanson2025")
  }

  # --- fastbiodiv classes ---
  if (inherits(obj, "biodiv_canape")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    if (!is.null(meta_o) && isTRUE(meta_o$probabilistic)) {
      acc$methods <- unique(c(acc$methods, "biodiv_canape_prob"))
      acc$keys    <- c(acc$keys, "Mishler2014", "Nitta2023", "Kling2025", "Kling2025phylospatial", "Strona2014")
    } else {
      acc$methods  <- unique(c(acc$methods, "biodiv_canape"))
      acc$keys     <- c(acc$keys, "Mishler2014", "Nitta2023")
      m_can <- .esmverse_str1(if (!is.null(meta_o)) meta_o$null_model else "")
      if (m_can %in% c("curveball", "curveball_grouped")) {
        acc$keys <- c(acc$keys, "Strona2014")
      } else if (nzchar(m_can)) {
        acc$keys <- c(acc$keys, .esmverse_comm_null_keys(m_can))
      }
      sg_c <- .esmverse_str1(if (!is.null(meta_o)) meta_o$site_groups_mode else "")
      if (sg_c %in% c("random_grid", "random_hex")) {
        acc$keys <- c(acc$keys, "Kling2026phylospatial")
        acc$extensions <- unique(c(acc$extensions, "biodiv_canape spatial tiling uses fixed-orientation planar tiles (no random grid rotation)"))
      }
    }
  }
  if (inherits(obj, "biodiv_canape_convergence")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_canape_convergence"))
    acc$keys     <- c(acc$keys, "Mishler2014", "Nitta2023", "Strona2014")
  }
  if (inherits(obj, "biodiv_alpha")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_alpha"))
    acc$keys <- c(acc$keys, alpha_keys)
    if (alpha_tree) acc$keys <- c(acc$keys, tree_keys)
  }
  if (inherits(obj, "biodiv_alpha_prob")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_alpha_prob"))
    acc$keys     <- c(acc$keys, "Kling2025phylospatial")
    if (!is.null(meta_o) && isFALSE(meta_o$has_tree)) {
      acc$keys <- c(acc$keys, "Crisp2001")
    } else {
      acc$keys <- c(acc$keys, "Kling2019", "Faith1992", "Rosauer2009", "Mishler2014")
    }
  }
  if (inherits(obj, "biodiv_hotspots")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_hotspots"))
    acc$keys     <- c(acc$keys, "Prendergast1993", "Williams1996", "Kougioumoutzis2025")
    n_fut_c <- suppressWarnings(as.integer(if (!is.null(meta_o)) meta_o$n_futures else NA_integer_))
    if ((length(n_fut_c) >= 1L && is.finite(n_fut_c[1L]) && n_fut_c[1L] > 0L) ||
        (is_lst && !is.null(obj$refugia))) {
      acc$keys <- c(acc$keys, "Keppel2012")
    }
  }
  if (inherits(obj, "biodiv_beta")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_beta"))
    fam_bc <- tolower(.esmverse_str1(if (!is.null(meta_o)) meta_o$family else ""))
    agg_bc <- tolower(.esmverse_str1(if (!is.null(meta_o)) meta_o$aggregation else ""))
    has_tr_bc <- !is.null(meta_o) && isTRUE(meta_o$has_tree)
    fam_key_c <- if (identical(fam_bc, "jaccard")) c("Carvalho2012", "Podani2011") else "Baselga2010"
    if (identical(agg_bc, "epm_multisite")) {
      acc$keys <- c(acc$keys, "Title2022", fam_key_c)
    } else {
      acc$keys <- c(acc$keys, "Mota2023", fam_key_c)
    }
    if (has_tr_bc) {
      acc$keys <- c(acc$keys, if (identical(fam_bc, "jaccard")) "Cardoso2014" else "Leprieur2012")
    }
  }
  if (inherits(obj, "biodiv_gradient_shift")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_gradient_shift"))
    acc$keys     <- c(acc$keys, "Lenoir2008")
  }
  if (inherits(obj, "biodiv_bioregions")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_bioregions"))
    acc$keys     <- c(acc$keys, "Daru2020", "Kreft2010")
    if (is_lst && !is.null(obj$indval)) {
      acc$keys <- c(acc$keys, "Dufrene1997")
    }
  }
  if (inherits(obj, "biodiv_gstar")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_gstar"))
    acc$keys     <- c(acc$keys, "Ord1995", "Bivand2018", "Parry2024")
    padj_c <- toupper(.esmverse_str1(if (!is.null(meta_o)) meta_o$p_adjust else ""))
    if (padj_c %in% c("BH", "FDR")) {
      acc$keys <- c(acc$keys, "Benjamini1995")
    }
  }
  if (inherits(obj, "biodiv_ses")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_ses_phylo"))
    acc$keys     <- c(acc$keys, "Kembel2010")
    if (!is.null(meta_o)) {
      m_sp_c <- .esmverse_str1(meta_o$null_model)
      if (identical(m_sp_c, "spatial_swap")) {
        acc$extensions <- unique(c(acc$extensions, "local distance-constrained Curveball spatial_swap (distinct from SESraster weighted placement)"))
      }
      acc$keys <- c(acc$keys, .esmverse_comm_null_keys(m_sp_c))
    }
  }
  if (inherits(obj, "biodiv_functional")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_functional"))
    ms_fc <- if (!is.null(meta_o)) meta_o$metrics else NULL
    dm_fc <- if (!is.null(meta_o)) meta_o$dist_method else ""
    acc$keys <- c(acc$keys, .esmverse_ses_func_keys(ms_fc, "", dm_fc))
  }
  if (inherits(obj, "biodiv_ses_functional")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_ses_functional"))
    ms   <- if (!is.null(meta_o)) meta_o$metrics else NULL
    m_sf <- if (!is.null(meta_o)) meta_o$null_model else ""
    dm_sf <- if (!is.null(meta_o)) meta_o$dist_method else ""
    acc$keys <- c(acc$keys, .esmverse_ses_func_keys(ms, m_sf, dm_sf))
    if (identical(.esmverse_str1(m_sf), "spatial_swap")) {
      acc$extensions <- unique(c(acc$extensions, "local distance-constrained Curveball spatial_swap (distinct from SESraster weighted placement)"))
    }
  }
  if (inherits(obj, "biodiv_evol_rates")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_evol_rates"))
    acc$keys     <- c(acc$keys, "Jetz2012", "Title2022")
  }
  if (inherits(obj, "biodiv_disparity") || inherits(obj, "biodiv_beta_disparity")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, cls[1L]))
    acc$keys     <- c(acc$keys, "Title2022")
  }
  if (inherits(obj, "biodiv_phylogeography")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_phylogeography"))
    acc$keys     <- c(acc$keys, "Mondanaro2025", "Schoener1968")
  }
  if (inherits(obj, "biodiv_endemism_change")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_endemism_weighted_change"))
    acc$keys     <- c(acc$keys, "Crisp2001", "Rosauer2009")
    if (!is.null(meta_o) && isTRUE(meta_o$probabilistic)) {
      acc$keys <- c(acc$keys, "Kling2025phylospatial")
    } else {
      acc$keys <- c(acc$keys, "AlvesFerreira2024")
    }
    if ((!is.null(meta_o) && isTRUE(meta_o$has_tree)) || (is_lst && !is.null(obj$phylo))) {
      acc$keys <- c(acc$keys, "Faith1992", "Mishler2014")
    }
  }
  if (inherits(obj, "biodiv_zeta")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_zeta"))
    acc$keys     <- c(acc$keys, "Hui2014", "Latombe2018")
  }
  if (inherits(obj, "biodiv_slice")) {
    acc$packages <- unique(c(acc$packages, "fastbiodiv"))
    acc$methods  <- unique(c(acc$methods, "biodiv_slice"))
    if (.esmverse_is_raster_backed(obj, meta, meta_o, is_lst)) {
      acc$keys <- c(acc$keys, "Hijmans2026")
    }
  }

  # --- fastrelief classes ---
  if (inherits(obj, "biodiv_relief")) {
    acc$packages <- unique(c(acc$packages, "fastrelief"))
    acc$methods  <- unique(c(acc$methods, "biodiv_relief"))
    acc$keys     <- c(acc$keys, "Imhof1982", "Horn1981", "Crow1984", "Felzenszwalb2012")
  }
  if (inherits(obj, "biodiv_native_composite")) {
    acc$packages <- unique(c(acc$packages, "fastrelief"))
    acc$methods  <- unique(c(acc$methods, "biodiv_native_composite"))
    acc$keys     <- c(acc$keys, "Porter1984")
  }
  if (inherits(obj, "biodiv_map")) {
    acc$packages <- unique(c(acc$packages, "fastrelief"))
    acc$methods  <- unique(c(acc$methods, "biodiv_map"))
    acc$keys     <- c(acc$keys, "Wickham2016")
    if (is_lst && is.list(obj$relief)) {
      acc$keys <- c(acc$keys, "Imhof1982", "Horn1981")
    }
  }

  # --- v1.2.0 / fastnulls + fastesm null classes ---
  if (inherits(obj, "esm_null_test")) {
    acc$packages <- unique(c(acc$packages, "fastesm"))
    acc$methods  <- unique(c(acc$methods, "esm_null_test"))
    m_nt <- .esmverse_str1(if (!is.null(prov)) prov$method else "")
    acc$keys <- c(acc$keys, .esmverse_esm_null_keys(m_nt, prov, meta, eng_s3))
    if (is_lst && is.list(obj$by_algorithm) && length(obj$by_algorithm) > 0L) {
      acc <- .esmverse_collect_provenance(obj$by_algorithm[[1L]], acc, depth = depth + 1L)
    }
  }
  if (inherits(obj, "esm_null_study")) {
    acc$packages <- unique(c(acc$packages, "fastesm"))
    acc$methods  <- unique(c(acc$methods, "esm_null_study"))
    p_adj_c <- .esmverse_str1(if (!is.null(prov)) prov$p_adjust else "BH")
    if (!nzchar(p_adj_c)) p_adj_c <- "BH"
    if (identical(p_adj_c, "BH")) {
      acc$keys <- c(acc$keys, "Benjamini1995")
    }
    m_ns <- .esmverse_str1(if (!is.null(prov)) prov$method else "")
    prov_ns <- .esmverse_null_study_prov(obj, prov, is_lst)
    acc$keys <- c(acc$keys, .esmverse_esm_null_keys(m_ns, prov_ns, meta, eng_s3))
  }
  if (inherits(obj, "esm_geo_null") || inherits(obj, "esm_pwd_sample")) {
    acc$packages <- unique(c(acc$packages, "fastesm"))
    acc$methods  <- unique(c(acc$methods, cls[1L]))
    acc$keys     <- c(acc$keys, "Hijmans2012")
  }
  if (inherits(obj, "esm_rangebreak") || inherits(obj, "esm_rangebreak_test")) {
    acc$packages <- unique(c(acc$packages, "fastesm"))
    acc$methods  <- unique(c(acc$methods, "esm_rangebreak_test"))
    acc$keys     <- c(acc$keys, "Glor2011", "Warren2008", "Warren2021")
  }
  if (inherits(obj, "esm_ellipsoid_overlap")) {
    acc$packages <- unique(c(acc$packages, "fastesm"))
    acc$methods  <- unique(c(acc$methods, "esm_ellipsoid_overlap"))
    acc$keys     <- c(acc$keys, "OsorioOlvera2020", "Cobos2020ellipsenm")
    em_m_c <- .esmverse_str1(if (!is.null(prov)) prov$method else if (!is.null(meta_o)) meta_o$method else "")
    if (identical(em_m_c, "mcd")) {
      acc$keys <- c(acc$keys, "Rousseeuw1999")
    } else if (identical(em_m_c, "mve")) {
      acc$keys <- c(acc$keys, "Rousseeuw1985")
    }
  }
  if (inherits(obj, "esm_niche_signal")) {
    acc$packages <- unique(c(acc$packages, "fastesm"))
    acc$methods  <- unique(c(acc$methods, "esm_niche_signal"))
    acc$keys     <- c(acc$keys, "Cobos2022", "AriasGiraldo2024", "Benjamini1995")
  }
  if (inherits(obj, "null_cooccurrence")) {
    acc$packages <- unique(c(acc$packages, "fastnulls"))
    acc$methods  <- unique(c(acc$methods, "null_cooccurrence"))
    acc$keys     <- c(acc$keys, "Stone1990")
    if (is_lst && !is.null(obj$pairwise)) acc$keys <- c(acc$keys, "Benjamini1995")
    if (!is.null(meta_o)) {
      m_co_c <- .esmverse_str1(meta_o$method)
      if (identical(m_co_c, "env_constrained")) {
        acc$keys <- c(acc$keys, "PeresNeto2001")
        smp_c <- .esmverse_str1(meta_o$sampler)
        if (identical(smp_c, "ecospat_rank")) acc$keys <- c(acc$keys, "DiCola2017")
        else if (identical(smp_c, "pps_successive")) acc$keys <- c(acc$keys, "Efraimidis2006")
      } else if (m_co_c %in% c("sim9", "curveball", "spatial_swap")) {
        acc$keys <- c(acc$keys, "Gotelli2000", "Strona2014")
        if (identical(m_co_c, "spatial_swap")) {
          acc$extensions <- unique(c(acc$extensions, "local distance-constrained Curveball spatial_swap (distinct from SESraster weighted placement)"))
        }
      } else if (nzchar(m_co_c)) {
        acc$keys <- c(acc$keys, "Gotelli2000")
      }
    }
  }
  if (inherits(obj, "null_pam")) {
    acc$packages <- unique(c(acc$packages, "fastnulls"))
    acc$methods  <- unique(c(acc$methods, "null_pam"))
    acc$keys     <- c(acc$keys, "Arita2008", "Arita2012", "OsorioOlvera2022", "Schluter1984", "Whittaker1960")
    if (!is.null(meta_o)) {
      acc$keys <- c(acc$keys, .esmverse_comm_null_keys(meta_o$method))
    }
  }
  if (inherits(obj, "null_community_test") || inherits(obj, "null_randomize")) {
    acc$packages <- unique(c(acc$packages, "fastnulls"))
    acc$methods  <- unique(c(acc$methods, cls[1L]))
    if (!is.null(meta_o)) {
      m_use <- .esmverse_str1(meta_o$method)
      if (identical(m_use, "strata_shuffle")) {
        acc$extensions <- unique(c(acc$extensions, "strata_shuffle continuous quantile permutation (ESM-verse extension; not nullcat)"))
      } else {
        acc$keys <- c(acc$keys, .esmverse_comm_null_keys(m_use))
        if (identical(m_use, "spatial_swap")) {
          acc$extensions <- unique(c(acc$extensions, "local distance-constrained Curveball spatial_swap (distinct from SESraster weighted placement)"))
        }
      }
    }
    if (is_lst && is.list(obj$matrices) && length(obj$matrices) > 0L &&
        inherits(obj$matrices[[1L]], "esmverse_bitmat_v1")) {
      acc$extensions <- unique(c(acc$extensions, "esmverse_bitmat_v1"))
    }
  }
  if (inherits(obj, "esmverse_bitmat_v1")) {
    acc$extensions <- unique(c(acc$extensions, "esmverse_bitmat_v1"))
  }
  if (inherits(obj, "null_msr")) {
    acc$packages <- unique(c(acc$packages, "fastnulls"))
    acc$methods  <- unique(c(acc$methods, "null_msr"))
    acc$keys     <- c(acc$keys, "Wagner2015")
    msr_c_eng <- .esmverse_str1(if (!is.null(prov)) prov$engine else "")
    if (msr_c_eng %in% c("exact_mem", "lanczos_mem")) {
      acc$keys <- c(acc$keys, "Dray2012")
    }
  }
  if (inherits(obj, "null_landscape")) {
    acc$packages <- unique(c(acc$packages, "fastnulls"))
    acc$methods  <- unique(c(acc$methods, "null_landscape"))
    tp_c <- .esmverse_str1(if (!is.null(prov)) prov$type else "")
    if (identical(tp_c, "variogram_match")) {
      acc$keys <- c(acc$keys, "Cressie1985", "Beale2008", "Wood1994", "Dietrich1997")
    } else if (tp_c %in% c("grf", "fbm")) {
      acc$keys <- c(acc$keys, "Sciaini2018", "Wood1994", "Dietrich1997")
    } else if (tp_c %in% c("gradient", "mosaic")) {
      acc$keys <- c(acc$keys, "Sciaini2018")
    }
    if (.esmverse_null_landscape_cor_proj(obj, prov, is_lst)) {
      acc$keys <- c(acc$keys, "Higham2002")
    }
  }
  if (inherits(obj, "null_distance_matched")) {
    acc$packages <- unique(c(acc$packages, "fastnulls"))
    acc$methods  <- unique(c(acc$methods, "null_distance_matched"))
    acc$keys     <- c(acc$keys, "Osborne2022")
    var_fc <- .esmverse_str1(if (!is.null(prov)) prov$variant else "")
    if (identical(var_fc, "rare_endemic") || grepl("rare_endemic", eng_s3)) {
      acc$extensions <- unique(c(acc$extensions, "distance_matched rare_endemic variant (ESM-verse extension)"))
    }
  }

  # 3. Traverse provenance (both $provenance and attr(obj, "provenance"), including sf objects) and plain lists
  if (!is.null(prov)) {
    if (identical(.esmverse_str1(prov$stage), "accessible_area")) {
      acc$packages <- unique(c(acc$packages, "fastesm"))
      acc$methods  <- unique(c(acc$methods, "esm_accessible_area"))
      acc$keys     <- c(acc$keys, .esmverse_accessible_area_keys(prov))
    }
    if (identical(.esmverse_str1(prov$stage), "sample_pseudoabs")) {
      acc$keys <- c(acc$keys, "BarbetMassin2012")
      pa_m <- .esmverse_str1(prov$method)
      if (pa_m %in% c("env_sre", "env_geo_buffer", "env_kmeans", "sre_env_kmeans",
                      "geo_excl_kmeans", "geo_sre_joint_kmeans")) {
        acc$keys <- c(acc$keys, "Velazco2022")
      }
      if (pa_m %in% c("env_sre", "env_kmeans", "sre_env_kmeans")) {
        acc$keys <- c(acc$keys, "Senay2013")
      }
      if (identical(pa_m, "target_group")) acc$keys <- c(acc$keys, "Phillips2009")
      if (identical(pa_m, "geo_mahal_kmeans")) acc$keys <- c(acc$keys, "Iturbide2015")
      if (identical(pa_m, "sre_env_grid")) acc$keys <- c(acc$keys, "DaRe2023")
      if (identical(pa_m, "env_grid_balanced")) acc$keys <- c(acc$keys, "Varela2014")
      if (is.list(prov$accessible_area) && !isS4(prov$accessible_area)) {
        acc$keys <- c(acc$keys, .esmverse_accessible_area_keys(prov$accessible_area))
      }
    }
    if (identical(.esmverse_str1(prov$stage), "clean_occurrences")) {
      if (isTRUE(prov$use_coordinate_cleaner)) acc$keys <- c(acc$keys, "Zizka2019")
      if (identical(.esmverse_str1(prov$thin_method), "spThin")) acc$keys <- c(acc$keys, "AielloLammens2015")
    }
    if (identical(.esmverse_str1(prov$stage), "make_folds")) {
      acc$keys <- c(acc$keys, .esmverse_folds_keys(prov$method_used %||% prov$method, prov))
    }
    if (is.list(prov$upstream) && !isS4(prov$upstream)) {
      acc <- .esmverse_collect_provenance(list(provenance = prov$upstream), acc, depth = depth + 1L)
    }
  }
  if (is_lst && !is.data.frame(obj)) {
    # If passed an unclassed list container of result objects, inspect its elements
    if (identical(cls, "list")) {
      for (el in obj) {
        acc <- .esmverse_collect_provenance(el, acc, depth = depth + 1L)
      }
    }
  }
  acc
}

#' Generate Object-Driven Methodological & Software Citations
#'
#' Inspects one or more ESM-verse result objects (from \pkg{bivrfexact},
#' \pkg{fastnulls}, \pkg{fastrelief}, \pkg{fastesm}, \pkg{fastbiodiv}, or
#' \pkg{fastcons}) via their `esmverse_meta_v1` attributes, recognised S3
#' classes, and `$provenance` chains, and emits verified BibTeX and/or
#' plain-text methodological references for the detected objects alongside
#' software citations for the corresponding ESM-verse packages.
#'
#' @details
#' Methodological references in the bundled registry
#' (`inst/references/esmverse_methods.bib`) are verified against primary
#' bibliographic records (CrossRef/DataCite DOIs where assigned, or official
#' institutional/journal records where no DOI was minted). Objects lacking
#' `esmverse_meta_v1` attributes or recognised S3 classes (such as plain
#' numeric vectors, plain `SpatRaster` returns from
#' `esm_calc_shape()` or internal `esm_msdm_priori()`, bare `fastrelief`
#' palette vectors/layers/patchwork grids, or untagged lists) are `manual_only`
#' and are not matched heuristically; bare `"biodiv_map"` objects lacking
#' `esmverse_meta_v1` emit only `ggplot2` (plus relief citations when `$relief`
#' is present) and do not guess palette or producer families. Users remain
#' responsible for citing any external packages or methods invoked directly.
#' Calling `esmverse_cite()` with no objects returns a suite-wide bibliography
#' for the ESM-verse umbrella, its six core packages, and the foundational ESM
#' papers instead of a metadata-traced workflow citation list.
#'
#' Inspect `refs <- esmverse_cite(x)` and `refs$extensions` for local method
#' notes, such as the EDGE2 category spline, `strata_shuffle` or fixed-orientation
#' tiles, when the corresponding metadata are present. Printing shows the notes
#' (as comments for BibTeX). Text and combined files include them. A BibTeX
#' file contains entries only, so retain the notes separately.
#'
#' @param ... Zero or more ESM-verse result objects (or lists of objects), e.g.,
#'   `"esm_fit"`, `"esm_ensemble"`, `"esm_eval"`, `"esm_projection"`,
#'   `"esm_eval_strip"`, `"esm_niche_overlap"`, `"esm_restricted_projection"`,
#'   `"esm_habitat_mask"`, `"esm_absences"`, `"esm_report"`,
#'   `"biodiv_connectivity"`, `"biodiv_map"`, `"biodiv_relief"`,
#'   `"biv_rf_compiled"`, `"biv_esm_bundle"`, or `"bivrf_model"`.
#' @param format Output formatting: `"text"` (default; formatted plain-text
#'   references), `"bibtex"` (BibTeX entries), or `"both"`.
#' @param file Optional file path to write the formatted bibliography (e.g.,
#'   `"references.bib"` when `format = "bibtex"`).
#' @param include_packages Logical; if `TRUE` (default), includes software
#'   citations for the detected ESM-verse packages alongside methodological
#'   references.
#'
#' @return An object of class `"esmverse_citations"` with `$keys`, `$packages`,
#'   `$method_keys`, `$methods_detected`, `$extensions`, `$text`, `$bibtex`, and `$format`.
#' @export
esmverse_cite <- function(...,
                          format = c("text", "bibtex", "both"),
                          file = NULL,
                          include_packages = TRUE) {
  format <- match.arg(format)
  objs <- list(...)
  db <- .esmverse_read_bib_db()

  acc <- list(versions = list(), packages = character(0), methods = character(0), keys = character(0), extensions = character(0))
  if (length(objs) == 0L) {
    acc$packages <- c("esmverse", .esmverse_core)
    acc$keys <- c("Breiner2015", "Breiner2018")
  } else {
    for (ob in objs) {
      acc <- .esmverse_collect_provenance(ob, acc, depth = 0L)
    }
    acc$packages <- unique(c(acc$packages, "esmverse"))
  }

  # Clean any accidental NA / empty strings before resolving keys or packages
  acc$packages   <- sort(unique(acc$packages[!is.na(acc$packages) & nzchar(acc$packages)]))
  acc$methods    <- sort(unique(acc$methods[!is.na(acc$methods) & nzchar(acc$methods)]))
  acc$extensions <- sort(unique(acc$extensions[!is.na(acc$extensions) & nzchar(acc$extensions)]))
  raw_keys       <- unique(acc$keys[!is.na(acc$keys) & nzchar(acc$keys)])

  # Warn if any mapped key is absent from the bundled bib database
  miss_keys <- setdiff(raw_keys, names(db))
  if (length(miss_keys) > 0L) {
    warning(sprintf("Unresolved bibliography key(s) in `esmverse_cite()`: %s",
                    paste(miss_keys, collapse = ", ")), call. = FALSE)
  }
  valid_keys <- sort(unique(intersect(raw_keys, names(db))))
  text_vec <- vapply(valid_keys, function(k) .esmverse_format_text_entry(db[[k]]), character(1))
  bib_vec  <- vapply(valid_keys, function(k) db[[k]]$bibtex, character(1))

  pkg_keys <- character(0)
  if (isTRUE(include_packages) && length(acc$packages) > 0L) {
    for (p in acc$packages) {
      if (!p %in% c(.esmverse_core, "esmverse")) {
        warning(sprintf("No ESM-verse software entry for '%s'. Cite it separately.", p),
                call. = FALSE)
        next
      }
      pe <- .esmverse_pkg_citation_entry(p, acc$versions[[p]])
      pkg_keys <- c(pkg_keys, pe$key)
      text_vec <- c(text_vec, stats::setNames(pe$text, pe$key))
      bib_vec  <- c(bib_vec,  stats::setNames(pe$bibtex, pe$key))
    }
  }

  if (!is.null(file)) {
    if (!is.character(file) || length(file) != 1L || is.na(file) || !nzchar(file)) {
      stop("`file` must be NULL or a single non-empty path.", call. = FALSE)
    }
    # Keep exported BibTeX entries separate from readable method notes.
    readable <- c(text_vec, .esmverse_extension_notes(acc$extensions))
    out_lines <- switch(format,
      bibtex = paste(bib_vec, collapse = "\n\n"),
      text   = paste(readable, collapse = "\n"),
      both   = paste(c(paste(readable, collapse = "\n"), "", paste(bib_vec, collapse = "\n\n")), collapse = "\n")
    )
    writeLines(out_lines, con = file, useBytes = TRUE)
  }

  structure(
    list(
      keys             = c(valid_keys, pkg_keys),
      method_keys      = valid_keys,
      packages         = acc$packages,
      methods_detected = acc$methods,
      extensions       = acc$extensions,
      text             = text_vec,
      bibtex           = bib_vec,
      format           = format
    ),
    class = "esmverse_citations"
  )
}

# Each extension qualifies the method, independently of reference count.
.esmverse_extension_notes <- function(extensions) {
  notes <- unique(trimws(extensions))
  notes <- notes[!is.na(notes) & nzchar(notes)]
  if (!length(notes)) return(character())
  c("", "--- Method notes ---", paste0("- ", notes))
}

#' @exportS3Method base::print
print.esmverse_citations <- function(x, ...) {
  is_suite_default <- length(x$methods_detected) == 0L &&
    identical(sort(x$packages), sort(c("esmverse", .esmverse_core))) &&
    identical(sort(x$method_keys), c("Breiner2015", "Breiner2018"))
  if (is_suite_default) {
    cat(sprintf("ESM-verse Suite-Wide Bibliography (no result objects supplied; %d foundational ref(s), %d package(s))\n",
                length(x$method_keys), length(x$packages)))
  } else {
    cat(sprintf("ESM-verse Provenance Citations (%d method ref(s), %d package(s))\n",
                length(x$method_keys), length(x$packages)))
  }
  if (x$format %in% c("text", "both")) {
    cat("\n--- References ---\n")
    cat(paste0("- ", unname(x$text), collapse = "\n"), "\n")
  }
  notes <- .esmverse_extension_notes(x$extensions)
  if (length(notes)) {
    if (identical(x$format, "bibtex")) notes <- paste0("% ", notes)
    writeLines(notes)
  }
  if (x$format %in% c("bibtex", "both")) {
    cat("\n--- BibTeX ---\n")
    cat(paste(unname(x$bibtex), collapse = "\n\n"), "\n")
  }
  invisible(x)
}
