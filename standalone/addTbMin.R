#' Estimate resting visceral temperature from quiet, shallow, night-time samples
#'
#' Standalone extraction of the "Find TbMin" and "Min monthly TbMin" blocks of
#' `Blocklab-work/HIF_SDA_process.R` (pipeline step 19). Every thermal-excess
#' measure in the heat-increment-of-feeding literature is stated as degrees
#' above a resting baseline, and this is the pipeline's only estimator of that
#' baseline from the tag record itself. A sample qualifies as resting when the
#' animal is at the surface, at night, has not been diving deep that hour, and
#' its internal temperature has been flat for the hour, i.e. it is neither
#' digesting nor exchanging heat with a thermocline. The coldest qualifying
#' reading of each month is then interpolated across the record to give a
#' slowly varying baseline that tracks the seasonal and latitudinal drift in
#' ambient temperature.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the `loadlistcompare` savelist/difflist block, the `doMC` cluster, the
#' per-file loop, beeps, package loading/unloading) has been stripped: this
#' takes a data frame in and returns the same data frame with the new columns
#' appended.
#'
#' @param df Data frame with one row per tag sample, in time order within each
#'   animal.
#' @param fishID Character, name of the individual-animal identifier column.
#'   The baseline is estimated within each animal independently. Default
#'   `"fishID"`.
#' @param dateTime Character, name of the timestamp column (`POSIXct`). Default
#'   `"DateTimeUTCmin5"`.
#' @param date Character, name of the date column (`Date`). Default `"Date"`.
#' @param depth Character, name of the animal's depth column, metres
#'   positive-down. Default `"Depth.m."`.
#' @param intTemp Character, name of the internal (visceral) temperature column,
#'   degrees C. Default `"IntTemp.C."`.
#' @param isDay Character, name of the logical day/night column produced by
#'   [addSolarTimes()]. Default `"isday"`.
#' @param maxSurfaceDepth Numeric, maximum depth in metres for a sample to
#'   qualify. Default `3` (the original's `TbMinSurface`).
#' @param maxHrDepth Numeric, maximum depth in metres reached anywhere in the
#'   sample's clock hour. Default `50` (the original's `TbMinHrMaxDepth`,
#'   annotated "make shallower?").
#' @param maxHrITempRange Numeric, maximum range of internal temperature in
#'   degrees C over the sample's clock hour. Default `0.15` (the original's
#'   `TbMiniTempRange`, "lowered from 0.2, wasn't discriminatory enough").
#' @param skipFirstDays Numeric, number of days at the start of each animal's
#'   record to exclude, on the grounds that post-tagging stress makes the
#'   temperature trace unrepresentative. Default `6`, matching [addHIFSDA()],
#'   which is where the original applied it. Rows in that window are left `NA`
#'   or `FALSE` rather than deleted, so the row count is unchanged. Set to `0`
#'   to use the whole record.
#' @param legacyITempRangeNA Logical. The original computed the hourly internal
#'   temperature range with `diff(range(IntTemp.C.))` and no `na.rm`, so one
#'   missing sample disqualified the whole hour. `TRUE` reproduces that; `FALSE`
#'   (default) ignores missing values, as every other statistic in the script
#'   does. See Details.
#'
#' @return `df` with four extra columns:
#'   \describe{
#'     \item{`HrMaxDepth`}{Maximum depth in the row's clock hour, m. `-Inf` for
#'       an hour with no depth data.}
#'     \item{`iTempRange`}{Range of internal temperature in the row's clock
#'       hour, degrees C. The original's spelling is kept.}
#'     \item{`TbMin`}{Logical, `TRUE` where the row meets all four resting
#'       criteria. Never `NA`: the test is `which()`-assigned, so a missing
#'       depth, day/night flag, or hourly statistic gives `FALSE`.}
#'     \item{`MinItemp`}{Resting visceral temperature baseline, degrees C,
#'       linearly interpolated between the coldest qualifying reading of each
#'       month and held constant beyond the first and last of them. `NA`
#'       throughout for an animal with fewer than two monthly minima.}
#'   }
#'   Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `fishID`, `dateTime`, `date`, `depth`, `intTemp`, `isDay`.
#'
#' @section Produced columns:
#' `HrMaxDepth`, `iTempRange`, `TbMin`, `MinItemp`.
#'
#' @details Requires [addSolarTimes()] for `isday`. Rows must be in time order
#'   within each animal, since the hourly statistics are taken over contiguous
#'   runs of equal hour.
#'
#'   The monthly minimum is reached by a three-step cascade: the coldest
#'   qualifying reading of each day, then the coldest of those per week, then
#'   the coldest of those per month, each step carrying the timestamp of its
#'   winner forward. That is not quite the same as taking the coldest reading of
#'   each calendar month directly, because a week straddling a month boundary is
#'   credited whole to whichever month its own minimum fell in. The cascade is
#'   preserved as written. Weeks begin on the day [lubridate::floor_date()]
#'   uses, Sunday unless `lubridate.week.start` says otherwise.
#'
#'   Interpolation is linear between successive monthly minima, with the first
#'   and last values extended flat to the ends of the record: the behaviour of
#'   `imputeTS::na_interpolation()`, which the original called, reproduced here
#'   with [stats::approx()] so the dependency is not needed. Like it, this
#'   interpolates over row position rather than elapsed time, which is the same
#'   thing on a regularly sampled record and means a data gap is crossed as
#'   though it were densely sampled. An animal with a single monthly minimum is
#'   left as the original left it, one value and the rest `NA`, because a single
#'   point cannot be interpolated.
#'
#'   This block was dead code in the original: `TbMin` and `MinItemp` were
#'   computed on the working record, which was then discarded, and the author
#'   noted "Don't think I use TbMin for anything?!". It is carried over because
#'   the baseline is what `mean_thermal_excess` and
#'   `mean_max_thermal_increment_during_hif` are measured against in the
#'   external HIF model, so anyone reproducing those quantities from the tag
#'   record alone needs it. Subtract it from `IntTemp.C.` for a thermal excess
#'   over resting, as distinct from the `ExcessTemp.C.` of [addVelocities()],
#'   which is over ambient water temperature.
#'
#'   Two quirks are preserved. An hour with no depth data gives `HrMaxDepth` of
#'   `-Inf`, which passes the `<= 50` test, matching `max(na.rm = TRUE)` though
#'   without its warning. And the four criteria are combined inside `which()`,
#'   so any `NA` among them collapses to `FALSE` rather than propagating; that
#'   is load-bearing, since `isday` is `NA` on days [addSolarTimes()] could not
#'   place.
#'
#' @section Corrected behaviour:
#' `legacyITempRangeNA` covers one genuine bug. The original summarised each
#' hour with `iTempRange = diff(range(IntTemp.C.))`, alone among the script's
#' statistics in omitting `na.rm = TRUE`, so an hour containing a single missing
#' internal temperature returned `NA` and every row in it failed the resting
#' test. On a patchy archival record that silently discards a large share of the
#' candidate resting samples, and it biases what survives towards intact hours.
#' `FALSE` (default) takes the range over the non-missing values, returning `NA`
#' only when the hour has none; `TRUE` restores the original.
#'
#' @examples
#' \dontrun{
#' record <- addTbMin(record)
#' record$ThermalExcessOverResting <- record$IntTemp.C. - record$MinItemp
#'
#' # how much of the record qualifies as resting
#' tapply(record$TbMin, record$fishID, mean)
#'
#' # exactly as published
#' record <- addTbMin(record, legacyITempRangeNA = TRUE)
#' }
#'
#' @seealso `Blocklab-work/HIF_SDA_process.R` for the original pipeline version;
#'   [addHIFSDA()] and [addSDAMetrics()] for the feeding-event machinery of the
#'   same script; [addSolarTimes()] for `isday`; [addVelocities()] for
#'   `ExcessTemp.C.`, the excess over ambient rather than over resting.
#' @export
addTbMin <- function(df,
                     fishID = "fishID",
                     dateTime = "DateTimeUTCmin5",
                     date = "Date",
                     depth = "Depth.m.",
                     intTemp = "IntTemp.C.",
                     isDay = "isday",
                     maxSurfaceDepth = 3,
                     maxHrDepth = 50,
                     maxHrITempRange = 0.15,
                     skipFirstDays = 6,
                     legacyITempRangeNA = FALSE) {

  fnName <- "addTbMin"
  checkCols(df, c(fishID = fishID, dateTime = dateTime, date = date,
                  depth = depth, intTemp = intTemp, isDay = isDay), fnName)
  needPkgs("lubridate", fnName)

  outCols <- c("HrMaxDepth", "iTempRange", "TbMin", "MinItemp")
  warnOverwrite(df, outCols, fnName)

  maxOrNegInf <- function(x) if (all(is.na(x))) -Inf else max(x, na.rm = TRUE)
  rangeOrNA <- function(x) {
    if (legacyITempRangeNA) return(diff(range(x)))
    if (all(is.na(x))) NA_real_ else diff(range(x, na.rm = TRUE))
  }
  # index of the minimum, or NA if there is nothing to minimise
  whichMinOrNA <- function(x) {
    w <- which.min(x)
    if (length(w)) w else NA_integer_
  }

  n <- nrow(df)
  ids <- df[[fishID]]
  times <- df[[dateTime]]
  depths <- as.numeric(df[[depth]])
  itemps <- as.numeric(df[[intTemp]])
  day <- as.logical(df[[isDay]])
  dates <- df[[date]]
  if (!inherits(dates, "Date")) dates <- as.Date(dates)

  hrDepth <- rep(NA_real_, n)
  hrRange <- rep(NA_real_, n)
  tbMin <- rep(FALSE, n)
  baseline <- rep(NA_real_, n)

  for (id in unique(ids)) {

    allRows <- which(ids == id)
    if (!length(allRows)) next
    # tagging-stress exclusion, on the first row's date as the original had it
    rows <- allRows[dates[allRows] >= (dates[allRows][1L] + skipFirstDays)]
    if (!length(rows)) next

    t <- times[rows]
    d <- depths[rows]
    ti <- itemps[rows]

    # hourly statistics over contiguous runs of equal hour: times are in order
    hourKey <- as.numeric(lubridate::floor_date(t, unit = "hour"))
    grp <- cumsum(c(TRUE, diff(hourKey) != 0))
    hd <- vapply(split(d, grp), maxOrNegInf, numeric(1))
    hr <- vapply(split(ti, grp), rangeOrNA, numeric(1))
    hrDepth[rows] <- hd[grp]
    hrRange[rows] <- hr[grp]

    # which(): any NA among the four criteria becomes FALSE, not NA
    qualifies <- which(d <= maxSurfaceDepth &
                         day[rows] == FALSE &
                         hd[grp] <= maxHrDepth &
                         hr[grp] <= maxHrITempRange)
    tbMin[rows[qualifies]] <- TRUE
    if (!length(qualifies)) next

    # coldest qualifying reading per day, then per week, then per month, each
    # step keeping the row its winner came from
    keepMin <- function(sel, val, keys) {
      by <- split(seq_along(val), keys)
      w <- vapply(by, function(z) {
        k <- whichMinOrNA(val[z])
        if (is.na(k)) NA_integer_ else z[k]
      }, integer(1))
      w <- w[!is.na(w)]
      list(sel = sel[w], val = val[w])
    }
    st <- keepMin(qualifies, ti[qualifies],
                  as.integer(dates[rows][qualifies]))
    st <- keepMin(st$sel, st$val,
                  as.numeric(lubridate::floor_date(t[st$sel], unit = "week")))
    st <- keepMin(st$sel, st$val,
                  as.numeric(lubridate::floor_date(t[st$sel], unit = "month")))

    # linear interpolation between the monthly minima, held flat beyond the
    # first and last: imputeTS::na_interpolation(), which works in row position
    # rather than elapsed time
    if (length(st$val) >= 2L) {
      baseline[rows] <- stats::approx(x = st$sel, y = st$val,
                                      xout = seq_along(rows),
                                      method = "linear", rule = 2)$y
    } else if (length(st$val) == 1L) {
      baseline[rows[st$sel]] <- st$val
    }
  }

  df[["HrMaxDepth"]] <- hrDepth
  df[["iTempRange"]] <- hrRange
  df[["TbMin"]] <- tbMin
  df[["MinItemp"]] <- baseline
  df
}
