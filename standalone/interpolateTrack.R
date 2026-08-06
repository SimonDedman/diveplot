#' Interpolate daily geolocation and age onto a high-frequency tag record
#'
#' Standalone extraction of the core machinery of `R/DiveInterpolateLoop.R`,
#' step 5 of the Blocklab pipeline. Geolocations come from a state-space model
#' at one position per day, but the dive record is sampled every couple of
#' minutes, so the upstream join (`R/MolaExtractedLoadLoop.R`) leaves `lat`,
#' `lon`, and `age` populated on one row per day and `NA` on every other row.
#' This fills those gaps by interpolating between successive known values,
#' independently for each animal and each column.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the loadlist/savelist incremental-merge block, the `doMC` cluster, the
#' progress bar, `gc()`, beeps) has been stripped: this takes a data frame in
#' and returns the same data frame with the gaps filled.
#'
#' @param df Data frame of the high-frequency tag record, one row per sample, in
#'   time order within each animal.
#' @param fishID Character, name of the individual-animal identifier column.
#'   Interpolation runs within each animal, so no interpolated value ever
#'   straddles the boundary between two deployments. Pass `NULL` if `df` holds a
#'   single animal (as each of the original's per-fish `.Rds` files did).
#'   Default `"fishID"`.
#' @param datetime Character, name of the timestamp column (`POSIXct`, `Date`,
#'   or numeric), used as the axis interpolated against. Pass `NULL` to
#'   interpolate against row order instead, which is what the original did; see
#'   the Corrected behaviour section. Default `"DateTimeUTCmin5"`.
#' @param cols Character vector of the columns to interpolate, the original's
#'   `tointerpol`. Default `c("lat", "lon", "age")`. All must be present and
#'   numeric.
#' @param method Character, the interpolation method. `"linear"` (default,
#'   matching the original's use of [stats::approx()] at its defaults) or
#'   `"constant"`, both via [stats::approx()]; or `"spline"`, a Forsythe-Malcolm-
#'   Moler cubic spline via [stats::spline()], which is smoother but can
#'   overshoot between widely separated positions.
#' @param outCols Character vector the same length as `cols`, naming the columns
#'   to write. The default `NULL` fills `cols` in place, which is what the
#'   pipeline did and what everything downstream expects. Supply names to keep
#'   the sparse daily columns intact alongside the dense interpolated ones.
#' @param legacyRowIndex Logical. `FALSE` (default) interpolates against
#'   `datetime`. `TRUE` restores the original's behaviour of interpolating
#'   against row number, ignoring `datetime` entirely. See the Corrected
#'   behaviour section.
#' @param verbose Logical. `TRUE` reports each animal-column combination that
#'   was skipped for want of two known values. Default `FALSE`.
#'
#' @return `df` with the `cols` gaps filled (or, if `outCols` is supplied, with
#'   those extra columns appended). Rows that already held a value keep it
#'   untouched; rows before the first and after the last known value of an
#'   animal stay `NA`, because nothing is extrapolated beyond the range of the
#'   state-space-model track. Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `cols` (by default `lat`, `lon`, `age`); `fishID` and `datetime` unless
#' either is `NULL`.
#'
#' @section Produced columns:
#' `lat`, `lon`, `age`, filled in place, unless `outCols` redirects them.
#'
#' @details Runs on the high-frequency record after `R/MolaFoldersExtractLoop.R`
#'   has extracted it and `R/MolaExtractedLoadLoop.R` has joined the daily
#'   state-space-model track to it. That join blanks duplicate `Date` values
#'   before a left join, so the daily position lands on the *first* row of each
#'   day: interpolation therefore runs from one local midnight to the next, and
#'   a day's SSM position is in effect pinned to the start of that day rather
#'   than its centre. Days present in the track but absent from the dive record
#'   have no rows to fill; days present in the record but absent from the track
#'   are filled from the positions either side of them.
#'
#'   Nothing here is expensive. The original farmed the work out to twelve cores
#'   because it looped over ~170 files, each one re-reading and re-writing an
#'   `.Rds`; the arithmetic itself is a single vectorised [stats::approx()] call
#'   per animal per column.
#'
#'   Longitudes are interpolated as plain numbers, so a track crossing the
#'   antimeridian would be interpolated the long way round the globe. The
#'   original had the same limitation and the North Atlantic study area never
#'   exercised it; wrap longitudes to a continuous range first if yours does.
#'
#' @section Corrected behaviour:
#' Two departures from `R/DiveInterpolateLoop.R`, both visible in the arguments.
#'
#' *Interpolating against time, not row number.* The original walked pairs of
#' known rows and dropped `n = row2 - row1 + 1` equally spaced values between
#' them, i.e. it interpolated against row index and implicitly assumed every row
#' represents the same elapsed time. The pipeline's own note that the record
#' "doesn't have to be 2 minutes" is exactly when that fails: across a change of
#' sampling rate, or a gap in the record, evenly spacing by row puts the fish in
#' the wrong place. This version interpolates against `datetime`, which is
#' identical whenever sampling really is regular and correct when it is not. Set
#' `legacyRowIndex = TRUE` (or `datetime = NULL`) to reproduce a previous run
#' exactly.
#'
#' *Columns with a single known value no longer error.* When a column had
#' exactly one non-`NA` value for a fish, the original's
#' `vec[1:(length(vec) - 1)]` and `vec[2:length(vec)]` produced mismatched
#' vectors that recycled into an `NA` row count and killed the task (its
#' `foreach(.errorhandling = "pass")` swallowed the failure, so the file was
#' silently never written). One position cannot define an interpolation, so that
#' animal-column pair is now left as it stands and reported when
#' `verbose = TRUE`. No `legacy` argument restores this: the original produced
#' no output at all, so there is nothing to reproduce.
#'
#' @examples
#' \dontrun{
#' rec <- interpolateTrack(rec)
#' sum(is.na(rec$lat))                       # only the un-tracked head and tail
#' rec <- interpolateTrack(rec, method = "spline")
#' rec <- interpolateTrack(rec, legacyRowIndex = TRUE)   # reproduce a 2019 run
#' }
#'
#' @seealso `R/DiveInterpolateLoop.R` for the original pipeline version;
#'   `R/MolaExtractedLoadLoop.R` for the upstream join that creates the sparse
#'   daily values; [addTransitMetrics()] and [addBathymetry()], which consume
#'   the interpolated positions.
#' @export
interpolateTrack <- function(df,
                             fishID = "fishID",
                             datetime = "DateTimeUTCmin5",
                             cols = c("lat", "lon", "age"),
                             method = c("linear", "constant", "spline"),
                             outCols = NULL,
                             legacyRowIndex = FALSE,
                             verbose = FALSE) {

  fnName <- "interpolateTrack"
  method <- match.arg(method)

  cols <- as.character(cols)
  if (!length(cols)) stop(fnName, ": `cols` must name at least one column to interpolate.")
  checkCols(df, unname(cols), fnName)   # unnamed: the role and the name are the same thing here

  useTime <- !legacyRowIndex && !is.null(datetime)
  checkCols(df, list(fishID = fishID, datetime = if (useTime) datetime else NULL), fnName)

  if (is.null(outCols)) {
    outCols <- cols                       # fill in place, as the pipeline did
  } else {
    outCols <- as.character(outCols)
    if (length(outCols) != length(cols)) {
      stop(fnName, ": `outCols` must be the same length as `cols` (", length(cols), ").")
    }
    warnOverwrite(df, setdiff(outCols, cols), fnName)
  }

  original <- df
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  n <- nrow(df)
  if (!n) return(matchClass(df, original))

  if (useTime) {
    tm <- df[[datetime]]
    if (!inherits(tm, c("POSIXct", "POSIXt", "Date")) && !is.numeric(tm)) {
      stop(fnName, ": column `", datetime, "` must be POSIXct, Date, or numeric, not ",
           class(tm)[1], ".\n",
           "  Pass `datetime = NULL` to interpolate against row order instead.")
    }
    xAll <- as.numeric(tm)
  }

  vals <- lapply(cols, function(k) as.numeric(df[[k]]))

  # match() keeps a missing fishID as its own group rather than dropping those
  # rows, which split() on the raw ids would do
  ids <- if (is.null(fishID)) rep(1L, n) else df[[fishID]]
  groups <- split(seq_len(n), match(ids, unique(ids)))

  for (rows in groups) {

    # within an animal, row order is the fallback axis: the original's row
    # numbers, since each of its files held one fish in contiguous time order
    x <- if (useTime) xAll[rows] else seq_along(rows)

    for (ci in seq_along(cols)) {

      v <- vals[[ci]][rows]
      known <- which(!is.na(v) & !is.na(x))
      if (length(known) < 2L) {
        if (verbose) {
          message(fnName, ": ", cols[ci], " has ", length(known),
                  " known value(s) for ", if (is.null(fishID)) "this record" else ids[rows[1]],
                  "; left as is.")
        }
        next
      }

      gaps <- which(is.na(v) & !is.na(x))
      if (!length(gaps)) next

      vals[[ci]][rows[gaps]] <- interpGap(x[known], v[known], x[gaps], method)
    }
  }

  for (ci in seq_along(cols)) df[[outCols[ci]]] <- vals[[ci]]

  matchClass(df, original)
}


#' Interpolate a gap, without extrapolating past the known values
#'
#' @param x,y Numeric vectors of the known positions and their values.
#' @param xout Numeric vector of positions to interpolate at.
#' @param method One of `"linear"`, `"constant"`, `"spline"`.
#'
#' @return Numeric vector the length of `xout`, `NA` outside `range(x)`.
#' @keywords internal
interpGap <- function(x, y, xout, method = "linear") {
  if (method == "spline") {
    yi <- stats::spline(x = x, y = y, xout = xout, method = "fmm")$y
    # spline() extrapolates happily; approx(rule = 1) does not, so match it
    yi[xout < min(x) | xout > max(x)] <- NA_real_
    yi
  } else {
    stats::approx(x = x, y = y, xout = xout, method = method, rule = 1)$y
  }
}
