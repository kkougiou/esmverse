.esmverse_pkg_openmp <- function(pkg) {
  probe_map <- list(
    bivrfexact = c("bivrfexact_has_openmp", "bivrf_has_openmp"),
    fastnulls  = "fastnulls_has_openmp",
    fastrelief = "fastrelief_has_openmp",
    fastesm    = "fastesm_has_openmp",
    fastbiodiv = "fastbiodiv_has_openmp",
    fastcons   = "fastcons_has_openmp"
  )
  if (!(pkg %in% names(probe_map))) {
    return(NA)
  }
  tryCatch({
    ns <- asNamespace(pkg)
    for (fn_name in probe_map[[pkg]]) {
      fn <- get0(fn_name, envir = ns, mode = "function", inherits = FALSE)
      if (is.function(fn)) return(isTRUE(fn()))
    }
    NA
  }, error = function(e) NA)
}

# A single positive decimal limit can constrain the initial OpenMP team.
.esmverse_thread_limit <- function(variable) {
  value <- trimws(Sys.getenv(variable))
  if (!grepl("^[0-9]+$", value)) return(NA_integer_)
  limit <- as.double(value)
  if (!is.finite(limit) || limit < 1 || limit > .Machine$integer.max) return(NA_integer_)
  as.integer(limit)
}

#' Report ESM-verse runtime, package, OpenMP, and thread diagnostics
#'
#' Summarizes the active R version, operating system, platform, installed and
#' attached status of the six core ESM-verse packages, OpenMP availability,
#' active search-path conflicts and the recommended maximum number of threads.
#' The recommendation is the minimum of the detected logical core count
#' (one if unknown), valid `OMP_NUM_THREADS` and `OMP_THREAD_LIMIT` values
#' and the two-core cap during a limited CRAN check. The `threads` list
#' reports each environment limit as an integer or `NA` if unset or invalid.
#'
#' @return A list of class `"esmverse_sitrep"` with elements `esmverse_version`,
#'   `r_version`, `r_version_string`, `os`, `platform`, `packages`, `threads`,
#'   `conflicts` and `milestone`. The package table includes the minimum
#'   compatible version and whether the installed version meets it.
#'
#' @examples
#' sr <- esmverse_sitrep()
#' sr
#'
#' @export
esmverse_sitrep <- function() {
  core <- .esmverse_core
  installed <- vapply(core, function(p) requireNamespace(p, quietly = TRUE), logical(1L))
  versions <- vapply(core, .esmverse_pkg_version, character(1L))
  attached <- .esmverse_is_attached(core)
  openmp <- vapply(core, function(p) {
    if (installed[[p]]) .esmverse_pkg_openmp(p) else NA
  }, logical(1L))

  minimum <- c(bivrfexact = "1.1.0", fastnulls = "1.2.0", fastrelief = "2.2.0",
               fastesm = "2.4.0", fastbiodiv = "2.3.0", fastcons = "1.3.0")
  meets <- vapply(core, function(p) {
    installed[[p]] && !is.na(versions[[p]]) &&
      utils::compareVersion(versions[[p]], minimum[[p]]) >= 0L
  }, logical(1))
  pkg_df <- data.frame(
    package   = core,
    version   = unname(versions),
    installed = unname(installed),
    attached  = unname(attached),
    openmp    = unname(openmp),
    minimum_version = unname(minimum[core]),
    minimum_met = unname(meets),
    stringsAsFactors = FALSE
  )

  logical_cores <- suppressWarnings(as.integer(parallel::detectCores(logical = TRUE)))
  physical_cores <- suppressWarnings(as.integer(parallel::detectCores(logical = FALSE)))
  omp_num_threads <- .esmverse_thread_limit("OMP_NUM_THREADS")
  omp_thread_limit <- .esmverse_thread_limit("OMP_THREAD_LIMIT")
  cran_limit_cores <- tolower(trimws(Sys.getenv("_R_CHECK_LIMIT_CORES_", unset = ""))) %in%
    c("true", "warn", "1")

  rec_threads <- if (!is.na(logical_cores) && logical_cores >= 1L) logical_cores else 1L
  if (!is.na(omp_num_threads) && omp_num_threads >= 1L) {
    rec_threads <- min(rec_threads, omp_num_threads)
  }
  if (!is.na(omp_thread_limit)) rec_threads <- min(rec_threads, omp_thread_limit)
  if (isTRUE(cran_limit_cores)) {
    rec_threads <- min(rec_threads, 2L)
  }

  si <- Sys.info()
  res <- list(
    esmverse_version = .esmverse_pkg_version("esmverse"),
    r_version        = as.character(getRversion()),
    r_version_string = R.version.string,
    os               = paste(si[["sysname"]], si[["release"]]),
    platform         = R.version$platform,
    packages         = pkg_df,
    threads          = list(
      logical_cores           = logical_cores,
      physical_cores          = physical_cores,
      omp_num_threads         = omp_num_threads,
      omp_thread_limit        = omp_thread_limit,
      cran_limit_cores        = cran_limit_cores,
      recommended_max_threads = as.integer(rec_threads)
    ),
    conflicts        = esmverse_conflicts(),
    milestone        = "2.4.0"
  )
  structure(res, class = "esmverse_sitrep")
}

#' @exportS3Method base::print
print.esmverse_sitrep <- function(x, ...) {
  cat(sprintf("ESM-verse situation report (esmverse %s)\n", x$esmverse_version))
  cat(sprintf("  R        : %s\n", x$r_version_string))
  cat(sprintf("  OS       : %s (%s)\n", x$os, x$platform))
  cat(sprintf(
    "  Threads  : logical=%s, physical=%s, OMP_NUM_THREADS=%s, OMP_THREAD_LIMIT=%s, CRAN_cap=%s, max_safe=%d\n",
    ifelse(is.na(x$threads$logical_cores), "NA", x$threads$logical_cores),
    ifelse(is.na(x$threads$physical_cores), "NA", x$threads$physical_cores),
    ifelse(is.na(x$threads$omp_num_threads), "unset", x$threads$omp_num_threads),
    if (is.na(x$threads$omp_thread_limit)) "unset/invalid" else x$threads$omp_thread_limit,
    if (isTRUE(x$threads$cran_limit_cores)) "TRUE (<=2)" else "FALSE",
    x$threads$recommended_max_threads
  ))
  cat("  Core packages -\n")
  for (i in seq_len(nrow(x$packages))) {
    row <- x$packages[i, ]
    omp_lbl <- if (is.na(row$openmp)) "n/a" else if (isTRUE(row$openmp)) "yes" else "no"
    cat(sprintf(
      "    %-12s %-8s installed=%-5s attached=%-5s openmp=%s\n",
      row$package,
      ifelse(is.na(row$version), "NA", row$version),
      row$installed,
      row$attached,
      omp_lbl
    ))
  }
  cat(sprintf("  Conflicts: %d\n", length(x$conflicts)))
  invisible(x)
}
