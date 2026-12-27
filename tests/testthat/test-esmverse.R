test_that("esmverse exports exact 5 helpers and reports core packages cleanly", {
  ex <- sort(getNamespaceExports("esmverse"))
  expect_identical(
    ex,
    sort(c("crete_load_env", "esmverse_packages", "esmverse_conflicts", "esmverse_sitrep", "esmverse_cite"))
  )
  pkgs <- esmverse::esmverse_packages(include_self = FALSE)
  expect_true(is.character(pkgs))
  expect_identical(pkgs, c("bivrfexact", "fastnulls", "fastrelief", "fastesm", "fastbiodiv", "fastcons"))
  expect_true(all(c("bivrfexact", "fastnulls", "fastrelief", "fastesm", "fastbiodiv", "fastcons") %in% pkgs))

  pkgs_self <- esmverse::esmverse_packages(include_self = TRUE)
  expect_identical(pkgs_self, c("bivrfexact", "fastnulls", "fastrelief", "fastesm", "fastbiodiv", "fastcons", "esmverse"))
})

test_that("esmverse_packages validates include_self strictly", {
  expect_error(esmverse::esmverse_packages(include_self = NA), "logical")
  expect_error(esmverse::esmverse_packages(include_self = c(TRUE, FALSE)), "logical")
  expect_error(esmverse::esmverse_packages(include_self = "yes"), "logical")
})

test_that("attaching esmverse attaches all four core packages without internal conflicts", {
  suppressPackageStartupMessages(library(esmverse))
  expect_true(all(paste0("package:", esmverse::esmverse_packages(include_self = FALSE)) %in% search()))
  conf_core <- esmverse::esmverse_conflicts(only = esmverse::esmverse_packages(include_self = TRUE))
  expect_s3_class(conf_core, "esmverse_conflicts")

  # The four core packages themselves share zero duplicate export names
  core_ex <- unlist(lapply(esmverse::esmverse_packages(include_self = FALSE), getNamespaceExports))
  expect_identical(anyDuplicated(core_ex), 0L)
})

test_that("esmverse_conflicts detects a genuine masking conflict and ignores identical re-exports", {
  suppressPackageStartupMessages(library(esmverse))
  fake_fn <- function(...) "masked"
  base::attach(list(esm_fit = fake_fn), pos = 2L, name = "package:esmverse_dummy_mask", warn.conflicts = FALSE)
  on.exit(
    if ("package:esmverse_dummy_mask" %in% search()) {
      detach("package:esmverse_dummy_mask", character.only = TRUE)
    },
    add = TRUE
  )

  conf <- esmverse::esmverse_conflicts()
  expect_s3_class(conf, "esmverse_conflicts")
  expect_true("esm_fit" %in% names(conf))
  expect_identical(conf[["esm_fit"]][1:2], c("esmverse_dummy_mask", "fastesm"))

  printed <- capture.output(ret <- print(conf))
  expect_identical(ret, conf)
  expect_true(any(grepl("esmverse_dummy_mask::esm_fit\\(\\) masks fastesm::esm_fit\\(\\)", printed)))

  # Identical re-export should not be flagged as a conflict
  base::attach(list(biodiv_alpha = fastbiodiv::biodiv_alpha), pos = 2L, name = "package:esmverse_dummy_reexport", warn.conflicts = FALSE)
  on.exit(
    if ("package:esmverse_dummy_reexport" %in% search()) {
      detach("package:esmverse_dummy_reexport", character.only = TRUE)
    },
    add = TRUE
  )
  conf2 <- esmverse::esmverse_conflicts()
  expect_false("biodiv_alpha" %in% names(conf2))

  expect_error(esmverse::esmverse_conflicts(only = character(0L)), "non-empty character")
  expect_error(esmverse::esmverse_conflicts(only = NA_character_), "non-empty character")
})

test_that("esmverse_sitrep reports R, OS, core package versions, OpenMP, and CRAN thread cap", {
  suppressPackageStartupMessages(library(esmverse))
  old_limit <- Sys.getenv("_R_CHECK_LIMIT_CORES_", unset = NA_character_)
  old_omp <- Sys.getenv("OMP_NUM_THREADS", unset = NA_character_)
  on.exit({
    if (is.na(old_limit)) Sys.unsetenv("_R_CHECK_LIMIT_CORES_") else Sys.setenv(`_R_CHECK_LIMIT_CORES_` = old_limit)
    if (is.na(old_omp)) Sys.unsetenv("OMP_NUM_THREADS") else Sys.setenv(OMP_NUM_THREADS = old_omp)
  }, add = TRUE)

  Sys.setenv(`_R_CHECK_LIMIT_CORES_` = "true")
  Sys.unsetenv("OMP_NUM_THREADS")
  sr <- esmverse::esmverse_sitrep()
  expect_s3_class(sr, "esmverse_sitrep")
  expect_identical(sr$packages$package, c("bivrfexact", "fastnulls", "fastrelief", "fastesm", "fastbiodiv", "fastcons"))
  expect_true(all(sr$packages$installed))
  expect_true(all(sr$packages$attached))
  expect_true(all(vapply(sr$packages$version, function(v) utils::compareVersion(v, "1.0.0") >= 0L, logical(1L))))
  expect_true(isTRUE(sr$threads$cran_limit_cores))
  expect_lte(sr$threads$recommended_max_threads, 2L)
  expect_gte(sr$threads$recommended_max_threads, 1L)

  out <- capture.output(ret <- print(sr))
  expect_identical(ret, sr)
  expect_true(any(grepl("ESM-verse situation report", out, fixed = TRUE)))
  expect_true(any(grepl("CRAN_cap=TRUE", out, fixed = TRUE)))

  # OMP_NUM_THREADS = 1 overrides cleanly
  Sys.setenv(OMP_NUM_THREADS = "1")
  sr1 <- esmverse::esmverse_sitrep()
  expect_identical(sr1$threads$omp_num_threads, 1L)
  expect_identical(sr1$threads$recommended_max_threads, 1L)
})

test_that("options(esmverse.quiet = TRUE) silences startup banner in a fresh R subprocess", {
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  skip_if_not(file.exists(rscript))

  libs_expr <- paste(deparse(.libPaths()), collapse = "")
  f_quiet <- tempfile(fileext = ".R")
  f_loud <- tempfile(fileext = ".R")
  on.exit(unlink(c(f_quiet, f_loud), force = TRUE), add = TRUE)

  writeLines(c(
    sprintf(".libPaths(%s)", libs_expr),
    "options(esmverse.quiet = TRUE)",
    "library(esmverse)",
    "pkgs <- esmverse_packages(include_self = FALSE)",
    "cat('ATTACHED=', paste(pkgs[paste0('package:', pkgs) %in% search()], collapse = ','), '\\n', sep = '')"
  ), f_quiet)
  out_q <- system2(rscript, c("--vanilla", f_quiet), stdout = TRUE, stderr = TRUE)
  expect_true(any(grepl("^ATTACHED=bivrfexact,fastnulls,fastrelief,fastesm,fastbiodiv,fastcons$", out_q)))
  expect_false(any(grepl("Attaching core esmverse", out_q, fixed = TRUE)))

  writeLines(c(
    sprintf(".libPaths(%s)", libs_expr),
    "options(esmverse.quiet = FALSE)",
    "library(esmverse)"
  ), f_loud)
  out_l <- system2(rscript, c("--vanilla", f_loud), stdout = TRUE, stderr = TRUE)
  expect_true(any(grepl("Attaching core esmverse", out_l, fixed = TRUE)))
})

test_that("inst/CITATION parses cleanly with utils::readCitationFile", {
  cit_path <- system.file("CITATION", package = "esmverse")
  expect_true(nzchar(cit_path) && file.exists(cit_path))
  cit <- utils::readCitationFile(cit_path, meta = utils::packageDescription("esmverse"))
  expect_s3_class(cit, "bibentry")
  expect_true(length(cit) >= 1L)
})
