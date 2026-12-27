##============================================================================##
## Installed package and thread diagnostics ----
##============================================================================##

test_that("the installed suite reports its own compiled capabilities without using the RNG", {
  core <- esmverse_packages()
  expect_setequal(esmverse_packages(include_self = TRUE), c(core, "esmverse"))
  expect_length(core, 6L)
  expect_s3_class(esmverse_conflicts(), "esmverse_conflicts")
  expect_setequal(esmverse_cite()$packages, c(core, "esmverse"))

  # Probe the installed wrappers directly to check the package-to-row mapping.
  wrappers <- c(
    bivrfexact = "bivrf_has_openmp",
    fastnulls = "fastnulls_has_openmp",
    fastrelief = "fastrelief_has_openmp",
    fastesm = "fastesm_has_openmp",
    fastbiodiv = "fastbiodiv_has_openmp",
    fastcons = "fastcons_has_openmp"
  )
  capabilities <- vapply(
    core,
    function(pkg) {
      probe <- get(wrappers[[pkg]], envir = asNamespace(pkg), inherits = FALSE)
      probe()
    },
    logical(1)
  )
  original <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(
    {
      if (!is.null(original)) {
        assign(".Random.seed", original, envir = globalenv())
      } else if (
        exists(".Random.seed", envir = globalenv(), inherits = FALSE)
      ) {
        rm(".Random.seed", envir = globalenv())
      }
    },
    add = TRUE
  )
  if (!is.null(original)) {
    rm(".Random.seed", envir = globalenv())
  }
  report <- esmverse_sitrep()
  absent <- !exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  expect_true(absent)
  expect_identical(report$packages$package, unname(core))
  expect_true(all(report$packages$installed & report$packages$minimum_met))
  expect_identical(report$packages$openmp, unname(capabilities))
  set.seed(701)
  before <- get(".Random.seed", globalenv())
  invisible(esmverse_sitrep())
  expect_identical(get(".Random.seed", globalenv()), before)
})

test_that("thread advice respects both OpenMP settings and the check cap", {
  variables <- c("OMP_THREAD_LIMIT", "OMP_NUM_THREADS", "_R_CHECK_LIMIT_CORES_")
  original <- Sys.getenv(variables, unset = NA_character_)
  on.exit(
    {
      Sys.unsetenv(variables)
      if (any(!is.na(original))) {
        do.call(Sys.setenv, as.list(original[!is.na(original)]))
      }
    },
    add = TRUE
  )
  Sys.unsetenv(variables)
  threads <- esmverse_sitrep()$threads
  expect_true(is.na(threads$omp_thread_limit))
  cores <- threads$logical_cores
  if (is.na(cores) || cores < 1L) {
    cores <- 1L
  }
  expect_identical(threads$recommended_max_threads, cores)
  for (limit in c(1L, 2L)) {
    Sys.setenv(OMP_THREAD_LIMIT = limit, OMP_NUM_THREADS = 8)
    report <- esmverse_sitrep()
    expect_identical(report$threads$omp_thread_limit, limit)
    expect_identical(report$threads$recommended_max_threads, min(cores, limit))
    expect_match(
      paste(utils::capture.output(print(report)), collapse = " "),
      paste0("OMP_THREAD_LIMIT=", limit)
    )
  }
  Sys.setenv(OMP_THREAD_LIMIT = 8, OMP_NUM_THREADS = 1)
  expect_identical(esmverse_sitrep()$threads$recommended_max_threads, 1L)
  Sys.setenv(OMP_NUM_THREADS = 4, "_R_CHECK_LIMIT_CORES_" = "TRUE")
  expect_identical(
    esmverse_sitrep()$threads$recommended_max_threads,
    min(2L, cores)
  )
  for (invalid in c("0", "-1", "1.5", "2x", "2147483648")) {
    Sys.setenv(OMP_THREAD_LIMIT = invalid)
    threads <- esmverse_sitrep()$threads
    expect_true(is.na(threads$omp_thread_limit))
    expect_identical(threads$recommended_max_threads, min(2L, cores))
  }
})

##============================================================================##

##============================================================================##
## Result metadata and citation output ----
##============================================================================##

test_that("binary alpha citations follow tree use through both routing paths", {
  community <- diag(3)
  colnames(community) <- letters[1:3]
  # The tree-free route also runs in a minimal test library.
  has_ape <- requireNamespace("ape", quietly = TRUE)
  if (has_ape) {
    tree <- ape::read.tree(text = "((a:1,b:1):1,c:2);")
  }
  tree_keys <- c("Faith1992", "Rosauer2009")
  method_keys <- function(x) {
    esmverse_cite(x, include_packages = FALSE)$method_keys
  }
  for (has_tree in c(FALSE, if (has_ape) TRUE)) {
    result <- fastbiodiv::biodiv_alpha(
      community,
      tree = if (has_tree) tree else NULL
    )
    expect_identical(result$metadata$has_tree, has_tree)
    expected <- c(
      "Daru2020",
      "AlvesFerreira2024",
      "Crisp2001",
      if (has_tree) tree_keys
    )
    expect_setequal(method_keys(result), expected)

    # Exercise attribute-only, class-only and explicit-flag precedence.
    expect_setequal(method_keys(unclass(result)), expected)
    fallback <- result
    attr(fallback, "esmverse_meta") <- NULL
    expect_setequal(method_keys(fallback), expected)
    attr(result, "esmverse_meta")$has_tree <- FALSE
    expect_false(any(tree_keys %in% method_keys(result)))
  }

  # The historical phylo method always requires a tree.
  phylo <- structure(
    list(),
    esmverse_meta = list(package = "fastbiodiv", function_name = "biodiv_phylo")
  )
  expect_true(all(tree_keys %in% method_keys(phylo)))
})

test_that("method qualifications are distinct and BibTeX files contain only entries", {
  folder <- tempfile("suite \u03b4\u03bf\u03ba\u03b9\u03bc\u03ae ")
  dir.create(folder)
  previous <- setwd(folder)
  on.exit(setwd(previous), add = TRUE)
  expect_false(any(grepl(
    "Method notes",
    utils::capture.output(print(esmverse_cite()))
  )))
  expect_s3_class(esmverse_sitrep(), "esmverse_sitrep")
  expect_length(esmverse_packages(), 6L)
  expect_s3_class(esmverse_conflicts(), "esmverse_conflicts")

  # The EDGE2 fixture needs ape to read its tree.
  if (requireNamespace("ape", quietly = TRUE)) {
    tree <- ape::read.tree(text = "((a:1,b:1):1,c:2);")
    table <- data.frame(species = letters[1:3], category = c("LC", "EN", "CR"))
    edge <- fastcons::biodiv_edge(
      tree,
      table,
      method = "edge2",
      n_pext_draws = 3L
    )
    for (style in c("text", "both", "bibtex")) {
      path <- file.path(folder, paste0(style, ".txt"))
      result <- esmverse_cite(edge, edge, format = style, file = path)
      printed <- utils::capture.output(print(result))
      saved <- readLines(path, encoding = "UTF-8")
      expect_length(result$extensions, 1L)
      expect_equal(sum(grepl("Fritsch-Carlson", printed)), 1L)
      expect_equal(
        sum(grepl("Fritsch-Carlson", saved)),
        as.integer(style != "bibtex")
      )
      expect_identical(any(grepl("^@", saved)), style != "text")
      if (style == "bibtex") {
        expect_identical(
          paste(saved, collapse = "\n"),
          paste(unname(result$bibtex), collapse = "\n\n")
        )
        expect_true(any(grepl("^% .*Fritsch-Carlson", printed)))
      }
    }
  }
})

##============================================================================##
