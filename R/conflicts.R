.esmverse_invert <- function(x) {
  if (length(x) == 0L) {
    return(list())
  }
  vals <- unlist(x, use.names = FALSE)
  keys <- rep(names(x), lengths(x))
  split(keys, vals)
}

.esmverse_format_conflicts <- function(x) {
  if (length(x) == 0L) {
    return(character(0L))
  }
  syms <- names(x)
  vapply(seq_along(x), function(i) {
    pkgs <- x[[i]]
    winner <- pkgs[1L]
    losers <- paste(sprintf("%s::%s()", pkgs[-1L], syms[i]), collapse = ", ")
    sprintf("  x %s::%s() masks %s", winner, syms[i], losers)
  }, character(1L))
}

#' Detect namespace conflicts involving ESM-verse packages
#'
#' Inspects attached package environments on the current [base::search()] path
#' and reports exported objects whose names collide with at least one core
#' ESM-verse package, ignoring identical re-exports.
#'
#' @param only Optional character vector of package names to focus on.
#'   Defaults to `esmverse_packages(include_self = TRUE)`.
#'
#' @return A named list of class `"esmverse_conflicts"` where each element is a
#'   character vector of package names in `search()` order (first package masks
#'   the subsequent packages).
#'
#' @examples
#' esmverse_conflicts()
#'
#' @export
esmverse_conflicts <- function(only = NULL) {
  if (is.null(only)) {
    only <- esmverse_packages(include_self = TRUE)
  } else if (!is.character(only) || length(only) == 0L || anyNA(only)) {
    stop("`only` must be NULL or a non-empty character vector without NAs.", call. = FALSE)
  }

  envs <- grep("^package:", search(), value = TRUE)
  objs <- lapply(envs, function(e) ls(pos = e))
  names(objs) <- envs
  by_sym <- .esmverse_invert(objs)

  out <- list()
  for (sym in sort(names(by_sym))) {
    sym_envs <- by_sym[[sym]]
    if (length(sym_envs) < 2L) {
      next
    }
    sym_pkgs <- sub("^package:", "", sym_envs)
    if (!any(sym_pkgs %in% only)) {
      next
    }
    vals <- lapply(sym_envs, function(e) get(sym, pos = e, inherits = FALSE))
    keep <- rep(TRUE, length(vals))
    for (i in seq_along(vals)) {
      if (i == 1L) next
      for (j in seq_len(i - 1L)) {
        if (keep[j] && identical(vals[[i]], vals[[j]])) {
          keep[i] <- FALSE
          break
        }
      }
    }
    if (sum(keep) >= 2L) {
      out[[sym]] <- sym_pkgs[keep]
    }
  }
  structure(out, class = "esmverse_conflicts")
}

#' @exportS3Method base::print
print.esmverse_conflicts <- function(x, ...) {
  if (length(x) == 0L) {
    cat("No esmverse conflicts detected.\n")
  } else {
    cat("-- ESM-verse conflicts --\n")
    cat(paste(.esmverse_format_conflicts(x), collapse = "\n"), "\n", sep = "")
  }
  invisible(x)
}
