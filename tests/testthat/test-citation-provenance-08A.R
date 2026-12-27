test_that("citations use recorded versions and distinguish forest implementations", {
  x <- structure(list(algorithm = "rf", provenance = list(backend = "randomForest")),
                 class = "esm_fit")
  attr(x, "esmverse_meta") <- list(package = "fastesm", pkg_version = "2.1.0",
                                    function_name = "esm_fit", algorithm = "rf")
  a <- esmverse_cite(x)
  expect_true("Liaw2002" %in% a$method_keys)
  expect_false("Wright2017" %in% a$method_keys)
  expect_match(a$bibtex[["R_fastesm"]], "version 2.1.0", fixed = TRUE)
  expect_match(a$bibtex[["R_fastesm"]],
               unclass(utils::citation("fastesm"))[[1L]]$title, fixed = TRUE)
  y <- x
  y$provenance$backend <- "ranger"
  attr(y, "esmverse_meta")$pkg_version <- "2.2.0"
  b <- esmverse_cite(x, y)
  expect_true(all(c("Liaw2002", "Wright2017") %in% b$method_keys))
  expect_match(b$bibtex[["R_fastesm"]], "versions 2.1.0, 2.2.0", fixed = TRUE)
  z <- structure(list(provenance = list(sfbi_method_used = "none")), class = "esm_eval")
  attr(z, "esmverse_meta") <- list(package = "fastesm", function_name = "esm_evaluate")
  expect_false("Liu2025" %in% esmverse_cite(z)$method_keys)
  expect_true("Hirzel2006" %in% esmverse_cite(z)$method_keys)
})

test_that("regularised QDA carries its methodological reference", {
  fit <- structure(list(algorithm = "qda"), class = "esm_fit")
  expect_true("Friedman1989" %in% esmverse_cite(fit)$method_keys)
})
