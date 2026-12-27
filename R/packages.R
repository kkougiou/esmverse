.esmverse_core <- c("bivrfexact", "fastnulls", "fastrelief", "fastesm", "fastbiodiv", "fastcons")

#' List core ESM-verse packages
#'
#' Returns the names of the six core packages attached by \pkg{esmverse} in
#' DAG dependency order: \pkg{bivrfexact}, \pkg{fastnulls}, \pkg{fastrelief},
#' \pkg{fastesm}, \pkg{fastbiodiv}, and \pkg{fastcons}.
#'
#' @param include_self Logical scalar. If `TRUE`, `"esmverse"` is appended to
#'   the returned vector. Defaults to `FALSE`.
#'
#' @return A character vector of package names.
#'
#' @examples
#' esmverse_packages()
#' esmverse_packages(include_self = TRUE)
#'
#' @export
esmverse_packages <- function(include_self = FALSE) {
  if (!is.logical(include_self) || length(include_self) != 1L || is.na(include_self)) {
    stop("`include_self` must be a single non-NA logical value.", call. = FALSE)
  }
  if (isTRUE(include_self)) {
    c(.esmverse_core, "esmverse")
  } else {
    .esmverse_core
  }
}
