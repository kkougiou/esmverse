.esmverse_is_attached <- function(x) {
  paste0("package:", x) %in% search()
}

.esmverse_pkg_version <- function(pkg) {
  tryCatch(
    as.character(utils::packageVersion(pkg)),
    error = function(e) NA_character_
  )
}

.esmverse_attach_one <- function(pkg) {
  loc <- if (pkg %in% loadedNamespaces()) {
    dirname(getNamespaceInfo(pkg, "path"))
  } else {
    NULL
  }
  suppressPackageStartupMessages(
    do.call(
      "library",
      list(pkg, lib.loc = loc, character.only = TRUE, warn.conflicts = FALSE)
    )
  )
}

.esmverse_attach <- function() {
  to_load <- .esmverse_core[!.esmverse_is_attached(.esmverse_core)]
  if (length(to_load) == 0L) {
    return(character(0L))
  }
  for (pkg in to_load) {
    .esmverse_attach_one(pkg)
  }
  to_load
}

.onAttach <- function(libname, pkgname) {
  attached <- .esmverse_attach()
  if (isTRUE(getOption("esmverse.quiet"))) {
    return(invisible())
  }
  vers <- vapply(.esmverse_core, .esmverse_pkg_version, character(1L))
  header <- sprintf("-- Attaching core esmverse %s packages --", .esmverse_pkg_version("esmverse"))
  lines <- c(
    header,
    sprintf("  v %-12s %s", .esmverse_core, ifelse(is.na(vers), "<not installed>", vers))
  )
  conf <- esmverse_conflicts()
  if (length(conf) > 0L) {
    lines <- c(lines, "-- Conflicts --", .esmverse_format_conflicts(conf))
  }
  packageStartupMessage(paste(lines, collapse = "\n"))
  invisible(attached)
}
