#' @keywords internal
"_PACKAGE"

# Reference one exported symbol from each imported core package so R CMD check
# registers every declared Imports namespace as used (never executed).
.esmverse_import_anchor <- function() {
  list(
    bivrfexact::compile_biv_rf,
    fastnulls::null_msr,
    fastrelief::biodiv_relief,
    fastesm::esm_fit,
    fastbiodiv::biodiv_alpha,
    fastcons::biodiv_connectivity
  )
}
