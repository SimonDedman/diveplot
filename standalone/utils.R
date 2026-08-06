#' Shared helpers for the standalone diveplot functions
#'
#' These are internal utilities used by every `add*()` / `flag*()` function in
#' `standalone/`. They exist so each function can validate its inputs in one
#' line rather than repeating boilerplate.
#'
#' @keywords internal
#' @name diveplot-utils
NULL


#' Check that required columns are present in a data frame
#'
#' @param df Data frame to check.
#' @param cols Named character vector or list. Names are the human-readable role
#'   (e.g. "depth"), values are the actual column names expected in `df`. Unnamed
#'   elements are treated as literal column names. `NULL` elements are skipped,
#'   which lets a caller pass optional columns straight through.
#' @param fnName Character, name of the calling function, used in the error
#'   message.
#'
#' @return Invisibly `TRUE`. Errors if any column is missing.
#' @keywords internal
checkCols <- function(df, cols, fnName = "function") {
  if (!is.data.frame(df)) stop(fnName, ": `df` must be a data.frame (or data.table / tibble).")
  cols <- cols[!vapply(cols, is.null, logical(1))]
  cols <- unlist(cols, use.names = TRUE)
  if (!length(cols)) return(invisible(TRUE))
  missingCols <- cols[!cols %in% names(df)]
  if (length(missingCols)) {
    roles <- names(missingCols)
    labels <- if (is.null(roles)) missingCols else
      ifelse(nzchar(roles), paste0(missingCols, " (", roles, ")"), missingCols)
    stop(fnName, ": required column(s) not found in `df`: ",
         paste(labels, collapse = ", "), ".\n",
         "  Columns present: ", paste(names(df), collapse = ", "))
  }
  invisible(TRUE)
}


#' Require a package, with an informative error
#'
#' @param pkgs Character vector of package names.
#' @param fnName Character, name of the calling function.
#'
#' @return Invisibly `TRUE`. Errors listing any packages that are not installed.
#' @keywords internal
needPkgs <- function(pkgs, fnName = "function") {
  have <- vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
  if (!all(have)) {
    stop(fnName, ": the following package(s) are required but not installed: ",
         paste(pkgs[!have], collapse = ", "), ".\n",
         "  install.packages(c(", paste0('"', pkgs[!have], '"', collapse = ", "), "))")
  }
  invisible(TRUE)
}


#' Warn (once) about columns that will be overwritten
#'
#' Every function in `standalone/` appends its outputs to the input data frame.
#' If a column of the same name already exists it is silently replaced, which is
#' usually what you want on a re-run, but worth flagging.
#'
#' @param df Data frame.
#' @param newCols Character vector of column names about to be written.
#' @param fnName Character, name of the calling function.
#'
#' @return Invisibly `TRUE`.
#' @keywords internal
warnOverwrite <- function(df, newCols, fnName = "function") {
  clash <- newCols[newCols %in% names(df)]
  if (length(clash)) {
    warning(fnName, ": overwriting existing column(s): ",
            paste(clash, collapse = ", "), ".", call. = FALSE)
  }
  invisible(TRUE)
}


#' Return `df` with the same class it came in as
#'
#' Internally most functions coerce to `data.frame` or `data.table`. This
#' restores the caller's original type so a tibble in gives a tibble out.
#'
#' @param out Data frame to return.
#' @param original The data frame originally passed in by the user.
#'
#' @return `out`, coerced to the class of `original`.
#' @keywords internal
matchClass <- function(out, original) {
  if (inherits(original, "data.table")) {
    if (!inherits(out, "data.table")) out <- data.table::as.data.table(out)
  } else if (inherits(original, "tbl_df")) {
    out <- tibble::as_tibble(out)
  } else {
    out <- as.data.frame(out, stringsAsFactors = FALSE)
  }
  out
}
