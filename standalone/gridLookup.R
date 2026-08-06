#' Nearest-node lookup into a gridded environmental product
#'
#' Internal helper shared by [addDO2()] and [addSSH()]. Both answer the same
#' question, "what does this gridded product say at the animal's position?", and
#' both answer it the same way: snap the query to the nearest node of the
#' product's grid along every axis, then read the value stored there. Only the
#' axes differ. The World Ocean Atlas oxygen climatology is indexed by month,
#' latitude, longitude, and depth bin; the CMEMS sea-level product by longitude,
#' latitude, and date.
#'
#' This generalises the `nearestIndex()` helper in `addBathymetry.R` to an
#' arbitrary number of axes, to products supplied as a long-format table rather
#' than an array, to per-axis snapping tolerances, and to the "floor" snapping
#' the original `DO2Append.R` used (see [addDO2()]).
#'
#' @param queries Named list of numeric vectors, one per grid axis, all of the
#'   same length `n`. When `grid` is a data frame the names must be the axis
#'   *column names* in `grid`; when `grid` is an array they are labels, and
#'   their order must match the order of the array's dimensions.
#' @param grid The product. Either a long-format data frame holding one column
#'   per axis plus one or more value columns, or a numeric array (or a named
#'   list of numeric arrays, one per variable) whose dimensions run in the order
#'   of `names(queries)`.
#' @param values Character vector of value column names (data-frame `grid`) or
#'   of array names (list `grid`). Required for a data frame.
#' @param axes Named list of strictly ascending numeric axis vectors, one per
#'   element of `queries`. Required when `grid` is an array; inferred as
#'   `sort(unique(grid[[axis]]))` when `grid` is a data frame.
#' @param tol Snapping tolerance per axis, in the axis's own units: a query
#'   further than this from the nearest node returns `NA` rather than being
#'   clamped to the grid edge. Named numeric vector, or a single value applied
#'   to every axis; `Inf` means clamp without limit, `0` means require an exact
#'   node, and `NA` means "auto", half the largest gap in that axis, so a query
#'   can never snap further than one cell. Default `NULL` is `Inf` everywhere.
#' @param method Snapping rule per axis, `"nearest"` (default) or `"floor"`
#'   (the largest node less than or equal to the query). Named character vector,
#'   or a single value applied to every axis.
#' @param fnName Character, name of the calling function, used in errors.
#'
#' @return A data frame of `n` rows and one column per element of `values`,
#'   `NA` where any axis failed to snap. Row order matches `queries`.
#'
#' @details Where the product is a data frame with duplicate axis tuples the
#'   first matching row wins. Looking the values up by index rather than joining
#'   them on is what guarantees the caller's row count is preserved: the
#'   `dplyr::left_join()` the original scripts used would silently multiply rows
#'   against a duplicated key.
#'
#' @seealso [addDO2()] and [addSSH()], the two wrappers; `nearestIndex()` in
#'   `addBathymetry.R`, the two-axis special case this generalises.
#' @keywords internal
gridLookup <- function(queries,
                       grid,
                       values = NULL,
                       axes = NULL,
                       tol = NULL,
                       method = "nearest",
                       fnName = "gridLookup") {

  if (!is.list(queries) || is.null(names(queries)) || !all(nzchar(names(queries)))) {
    stop(fnName, ": `queries` must be a fully named list, one element per grid axis.")
  }
  axisNames <- names(queries)
  queries <- lapply(queries, as.numeric)
  n <- unique(lengths(queries))
  if (length(n) != 1L) {
    stop(fnName, ": every element of `queries` must be the same length; got ",
         paste(lengths(queries), collapse = ", "), ".")
  }

  isTable <- is.data.frame(grid)
  arrays <- NULL

  if (isTable) {
    if (is.null(values)) {
      stop(fnName, ": `values` is required when the product is a data frame.")
    }
    checkCols(grid, c(axisNames, values), paste0(fnName, " (product)"))
  } else {
    arrays <- if (is.list(grid)) grid else list(grid)
    if (is.null(names(arrays))) {
      names(arrays) <- if (!is.null(values) && length(values) == length(arrays))
        values else paste0("value", seq_along(arrays))
    }
    if (!is.null(values)) {
      absent <- setdiff(values, names(arrays))
      if (length(absent)) {
        stop(fnName, ": the product has no array named: ", paste(absent, collapse = ", "),
             ". Present: ", paste(names(arrays), collapse = ", "), ".")
      }
      arrays <- arrays[values]
    }
  }

  if (is.null(axes)) {
    if (!isTable) stop(fnName, ": `axes` is required when the product is an array.")
    axes <- lapply(axisNames, function(a) sort(unique(as.numeric(grid[[a]]))))
    names(axes) <- axisNames
  } else {
    absent <- setdiff(axisNames, names(axes))
    if (length(absent)) {
      stop(fnName, ": `axes` has no entry for: ", paste(absent, collapse = ", "), ".")
    }
    axes <- lapply(axes[axisNames], as.numeric)
    names(axes) <- axisNames
  }
  for (a in axisNames) {
    if (length(axes[[a]]) > 1L && is.unsorted(axes[[a]], strictly = TRUE)) {
      stop(fnName, ": axis '", a, "' must be strictly ascending; reverse or reorder ",
           "the product (and its array dimension) first.")
    }
  }

  if (!isTable) {
    want <- vapply(axes, length, integer(1))
    for (nm in names(arrays)) {
      d <- dim(arrays[[nm]])
      if (is.null(d)) d <- length(arrays[[nm]])
      if (length(d) != length(want) || any(d != want)) {
        stop(fnName, ": dim of product array '", nm, "' is ", paste(d, collapse = " x "),
             ", which does not match the axis lengths ", paste(want, collapse = " x "),
             " for axes ", paste(axisNames, collapse = ", "), ".")
      }
    }
  }

  # tol / method may be given per axis, or once for all axes
  perAxis <- function(x, a, default) {
    if (is.null(x)) return(default)
    if (!is.null(names(x)) && a %in% names(x)) return(unname(x[[a]]))
    if (length(x) == 1L) return(unname(x[[1L]]))
    default
  }

  idx <- lapply(axisNames, function(a) {
    thisTol <- perAxis(tol, a, Inf)
    if (is.na(thisTol)) {
      # "auto": half the largest gap, so a query can never snap more than one cell
      thisTol <- if (length(axes[[a]]) > 1L) max(diff(axes[[a]])) / 2 else Inf
    }
    snapIndex(queries[[a]], axes[[a]],
              method = perAxis(method, a, "nearest"),
              tol = thisTol)
  })
  names(idx) <- axisNames

  outNames <- if (isTable) values else names(arrays)
  out <- as.data.frame(matrix(NA_real_, nrow = n, ncol = length(outNames)))
  names(out) <- outNames   # as.data.frame() would otherwise make the names syntactic

  ok <- Reduce(`&`, lapply(idx, function(z) !is.na(z)))
  if (!length(ok) || !any(ok)) return(out)

  if (isTable) {
    # collapse the axis tuple to one integer key on both sides, then match()
    mult <- cumprod(c(1, vapply(axes, length, integer(1))))[seq_along(axisNames)]
    keyOf <- function(ix) {
      k <- rep(0, length(ix[[1L]]))
      for (j in seq_along(axisNames)) k <- k + (ix[[j]] - 1) * mult[j]
      k
    }
    gridIdx <- lapply(axisNames, function(a) match(as.numeric(grid[[a]]), axes[[a]]))
    hit <- match(keyOf(lapply(idx, function(z) z[ok])), keyOf(gridIdx))
    for (v in values) out[ok, v] <- as.numeric(grid[[v]])[hit]
  } else {
    cellIdx <- do.call(cbind, lapply(idx, function(z) z[ok]))
    for (nm in names(arrays)) out[ok, nm] <- as.numeric(arrays[[nm]][cellIdx])
  }

  out
}


#' Index of the nearest (or preceding) node of an ascending grid
#'
#' Vectorised equivalent of `which.min(abs(grid - x))`, plus a `"floor"` mode
#' and a snapping tolerance.
#'
#' @param x Numeric vector of query values.
#' @param grid Numeric vector, strictly ascending.
#' @param method `"nearest"` or `"floor"`.
#' @param tol Numeric. Queries further than `tol` from the chosen node return
#'   `NA`. `Inf` (the default) clamps to the grid edge instead.
#'
#' @return Integer vector of indices into `grid`, the same length as `x`, `NA`
#'   where `x` is `NA` or falls outside `tol`.
#' @keywords internal
snapIndex <- function(x, grid, method = c("nearest", "floor"), tol = Inf) {
  method <- match.arg(method)
  x <- as.numeric(x)
  idx <- rep(NA_integer_, length(x))
  ok <- !is.na(x)

  if (any(ok)) {
    if (method == "floor") {
      raw <- findInterval(x[ok], grid)
      raw[raw == 0L] <- NA_integer_   # below the first node: no preceding node exists
      idx[ok] <- raw
    } else if (length(grid) == 1L) {
      idx[ok] <- 1L
    } else {
      lo <- findInterval(x[ok], grid, all.inside = TRUE)   # clamped to [1, n - 1]
      hi <- lo + 1L
      idx[ok] <- ifelse(abs(x[ok] - grid[lo]) <= abs(grid[hi] - x[ok]), lo, hi)
    }
  }

  if (!is.null(tol) && is.finite(tol)) {
    far <- !is.na(idx) & abs(x - grid[idx]) > tol
    idx[far] <- NA_integer_
  }
  as.integer(idx)
}
