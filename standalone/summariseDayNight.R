#' Collapse a high-frequency tag record into daily day/night summary statistics
#'
#' Standalone extraction of the core machinery of `R/Daynightstats.R`, the step
#' that builds the daily data frame the rest of the pipeline appends to. It
#' takes the 2-minutely (or whatever the tag's sampling interval is) archival
#' record and collapses it to one row per fish-day, with each statistic computed
#' over the whole 24 hours and, separately, over the daylight and night-time
#' portions of that day.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the loadlist/savelist incremental-merge block, the `AllDailies` rbind and
#' double-tag collapse, the `foreach`/`doMC` cluster, beeps, package
#' loading/unloading) has been stripped: this takes a data frame in and returns
#' a new daily data frame.
#'
#' @param df Data frame of high-frequency tag records, in time order within each
#'   animal, one row per sampling interval.
#' @param fishID Character, name of the individual-animal identifier column.
#'   Statistics are computed within each animal independently. Unlike the other
#'   column arguments this one must exist if named, since silently pooling two
#'   fish into one day would be a nasty way to find out. Pass `NULL` when `df`
#'   holds a single animal: the original ran one file per fish and pasted
#'   `fishID` on from the file name afterwards, so per-fish frames will not have
#'   the column. Default `"fishID"`.
#' @param date Character, name of the local date column defining the 24-hour
#'   window. Default `"Date"`.
#' @param dateTime Character, name of the local date-time column, used only to
#'   split the day into hours for `Hrs50mLesDepRange`. Pass `NULL` (or omit the
#'   column) to skip that one output. Default `"DateTimeUTCmin5"`.
#' @param isDay Character, name of the logical day/night column: `TRUE` by day,
#'   `FALSE` by night, `NA` where unknown. `NA` rows count towards neither, as
#'   in the original. If the column is absent, every day/night column is
#'   returned as `NA`, matching the original's all-`NA` fallback branch. Default
#'   `"isday"`.
#' @param depth Character, name of the depth column, metres positive-down.
#'   Default `"Depth.m."`.
#' @param light Character, name of the light-level column. Default `"Lt"`.
#' @param intTemp Character, name of the internal (body) temperature column,
#'   degrees C. Default `"IntTemp.C."`.
#' @param extTemp Character, name of the external (ambient) temperature column,
#'   degrees C. Default `"ExtTemp.C."`.
#' @param excessTemp Character, name of the thermal-excess column (internal
#'   minus external), degrees C. Default `"ExcessTemp.C."`.
#' @param vertVelo Character, name of the vertical velocity column. Summarised
#'   as absolute values, so ascent and descent count alike. Default
#'   `"VertVelo"`.
#' @param tempVelo Character, name of the temperature-change-rate column, also
#'   summarised as absolute values. Default `"TempVelo"`.
#' @param sst Character, name of the remote-sensed sea-surface temperature
#'   column. Default `"mean_sst_gl"`.
#' @param ildDepth Character, name of the isothermal-layer-depth column. Default
#'   `"ild_depth_gl"`.
#' @param ildTemp Character, name of the isothermal-layer temperature column.
#'   Default `"ild_temp_gl"`.
#' @param ildDiveCount Character, name of the descending-dive count column.
#'   Default `"ild_dive_cnt_desc_gl"`.
#' @param meanCols Character vector of columns that are already daily (or
#'   near-daily) values repeated down the high-frequency rows, and are therefore
#'   carried through as the daily mean under their own names. Defaults to the
#'   Blocklab set: `lat`, `lon`, `age`, `dawn`, `sunrise`, `sunset`, `dusk`,
#'   `daylength`, `DawnSpike`, `DuskSpike`, `SpikeDives`, and `DO2`. Taking the
#'   mean of a one-value-per-day column is a no-op that conveniently drops the
#'   `NA`s. `POSIXct` columns keep their class. Pass `NULL` for none.
#' @param surfaceDepth Numeric, depth in metres at or above which a record
#'   counts as a surface visit, for `SurfFreq24h` / `SurfFreqDay` /
#'   `SurfFreqNight`. Default `10`.
#' @param hourRangeThreshold Numeric, hourly depth range in metres at or below
#'   which an hour counts towards `Hrs50mLesDepRange`. Default `50`.
#' @param shallowTempDepth Numeric vector of length 2, the two depths in metres
#'   defining the near-surface ambient temperature means: the first gives
#'   `MeanETemp24hU1M`, the second `MeanETemp24hU2M` and the day/night
#'   `MeanETempU2M*` pair. Default `c(1, 2)`.
#' @param legacyMinTemp Logical. `FALSE` (default) returns true minima in
#'   `MinITempDay`/`MinITempNight` and `MinETempDay`/`MinETempNight`, so those
#'   columns hold what their names say and are comparable with the 24-hour
#'   `MinITemp24h` and `MinETemp24h`. `TRUE` restores the original behaviour, in
#'   which all four hold means, for reproducing previously published runs. See
#'   the Details section.
#' @param legacyEmptyHourRange Logical. `FALSE` (default) gives an hour whose
#'   depths are all missing a range of `NA`, so it is excluded from
#'   `Hrs50mLesDepRange` rather than counted. `TRUE` restores the original
#'   behaviour, in which such an hour got a range of `-Inf` and so counted as a
#'   calm hour, for reproducing previously published runs. See the Details
#'   section.
#' @param verbose Logical. `TRUE` reports which optional input columns were not
#'   found, and hence which outputs were skipped. Default `FALSE`.
#'
#' @return **A new data frame, one row per fish-day**, sorted by `fishID` then
#'   `date`. This is the one function in `standalone/` that does not return its
#'   input with columns appended: it aggregates, so the row count changes from
#'   one per sampling interval to one per fish-day. The columns are the
#'   identifier pair (`fishID`, `date`), then any `meanCols` under their own
#'   names, then the 24-hour statistics, then the day/night pairs:
#'   \describe{
#'     \item{`MinDepth24h`, `MeanDepth24h`, `MaxDepth24h`}{Depth extremes and
#'       mean over the whole day, metres.}
#'     \item{`NaPctDepth24h`, `NaPctLt24h`, `NaPctITemp24h`,
#'       `NaPctETemp24h`}{Percentage (0-100) of the day's records missing that
#'       sensor, a data-quality flag for the downstream classifiers.}
#'     \item{`Hrs50mLesDepRange`}{Count (0-24) of hours whose within-hour depth
#'       range was at most `hourRangeThreshold` metres, i.e. hours of vertically
#'       inactive behaviour.}
#'     \item{`MeanLt24h`}{Mean light level.}
#'     \item{`MaxITemp24h`, `MeanITemp24h`, `MinITemp24h`,
#'       `RangeITemp24h`}{Internal (body) temperature summaries, degrees C.}
#'     \item{`MaxETemp24h`, `MeanETemp24h`, `MinETemp24h`}{Ambient temperature
#'       summaries, degrees C.}
#'     \item{`MeanETemp24hU1M`, `MeanETemp24hU2M`}{Mean ambient temperature over
#'       records shallower than `shallowTempDepth`, a tag-borne proxy for sea
#'       surface temperature.}
#'     \item{`MaxXsTemp24h`, `MeanXsTemp24h`, `MinXsTemp24h`}{Thermal excess
#'       (internal minus ambient) summaries, degrees C.}
#'     \item{`MeanVV24h`, `MaxVV24h`}{Absolute vertical velocity summaries.}
#'     \item{`MeanTV24h`, `MaxTV24h`}{Absolute temperature-change-rate
#'       summaries.}
#'     \item{`SurfFreq24h`}{Proportion (0-1) of the day's records at or above
#'       `surfaceDepth`. A proportion rather than a count, so tags of differing
#'       sampling interval stay comparable.}
#'     \item{`MinSST24h`, `MeanSST24h`, `MaxSST24h`, `MeanILD24h`,
#'       `MeanILDtemp24h`}{Remote-sensed oceanography joined upstream.}
#'     \item{`ild_dive_cnt_desc_gl_midnight`,
#'       `ild_dive_cnt_desc_gl_Sum`}{First (midnight) and summed descending-dive
#'       counts.}
#'     \item{`MeanDepthNight`/`MeanDepthDay`, `MaxDepthNight`/`MaxDepthDay`,
#'       `NaPctDepthNight`/`NaPctDepthDay`, `MeanLtNight`/`MeanLtDay`,
#'       `NaPctLtNight`/`NaPctLtDay`, `MinITempNight`/`MinITempDay`,
#'       `RangeITempNight`/`RangeITempDay`, `NaPctITempNight`/`NaPctITempDay`,
#'       `MeanETempNight`/`MeanETempDay`,
#'       `MeanETempU2MNight`/`MeanETempU2MDay`,
#'       `MinETempNight`/`MinETempDay`, `NaPctETempNight`/`NaPctETempDay`,
#'       `MeanVVNight`/`MeanVVDay`, `MaxVVNight`/`MaxVVDay`,
#'       `MeanTVNight`/`MeanTVDay`, `MaxTVNight`/`MaxTVDay`,
#'       `SurfFreqNight`/`SurfFreqDay`}{The same statistics computed over the
#'       night (`isDay == FALSE`) and day (`isDay == TRUE`) records of each day.}
#'   }
#'   Any output whose input column is absent from `df` is silently omitted, so
#'   the function works on a partial pipeline record. `NaN` and `+/-Inf` (from
#'   all-`NA` or empty groups) are converted to `NA` throughout, as in the
#'   original.
#'
#' @section Note:
#' **This function changes the shape of the data.** Every other function in
#' `standalone/` returns its input with columns appended and the same number of
#' rows; this one aggregates many high-frequency rows down to one row per
#' fish-day, so `nrow(out)` is far smaller than `nrow(df)` and the original
#' high-frequency columns are gone. It is the step that *creates* the daily data
#' frame that [addBathymetry()], [addTransitMetrics()], [addDeepDive()] and the
#' rest then append to.
#'
#' @section Required input columns:
#' `date`, `depth`. Everything else is optional: any absent optional column
#' simply drops its outputs.
#'
#' @section Produced columns:
#' `fishID`, `date`, the `meanCols` under their own names, `MinDepth24h`,
#' `MeanDepth24h`, `MaxDepth24h`, `NaPctDepth24h`, `Hrs50mLesDepRange`,
#' `MeanLt24h`, `NaPctLt24h`, `MaxITemp24h`, `MeanITemp24h`, `MinITemp24h`,
#' `RangeITemp24h`, `NaPctITemp24h`, `MaxETemp24h`, `MeanETemp24h`,
#' `MeanETemp24hU1M`, `MeanETemp24hU2M`, `MinETemp24h`, `NaPctETemp24h`,
#' `MaxXsTemp24h`, `MeanXsTemp24h`, `MinXsTemp24h`, `MeanVV24h`, `MaxVV24h`,
#' `MeanTV24h`, `MaxTV24h`, `SurfFreq24h`, `MinSST24h`, `MeanSST24h`,
#' `MaxSST24h`, `MeanILD24h`, `MeanILDtemp24h`,
#' `ild_dive_cnt_desc_gl_midnight`, `ild_dive_cnt_desc_gl_Sum`, and the 34
#' `*Day` / `*Night` columns listed under Value.
#'
#' @details Upstream dependencies, in pipeline order. The dive-record cleaning
#'   step (`R/DeadSensor.R`) supplies `ExcessTemp.C.`, `VertVelo`, and
#'   `TempVelo`; the spike classifier (`R/diveClassify8spike.R`) supplies
#'   `isday`, `dawn`, `sunrise`, `sunset`, `dusk`, `daylength`, `DawnSpike`,
#'   `DuskSpike`, and `SpikeDives`; the dissolved-oxygen step supplies `DO2`;
#'   and the ILD table join supplies `mean_sst_gl`, `ild_depth_gl`,
#'   `ild_temp_gl`, and `ild_dive_cnt_desc_gl`. None is required: the
#'   corresponding outputs are simply not produced.
#'
#'   \strong{Corrected behaviour.} Two departures from the original are worth
#'   flagging. Both are corrected by default, and both remain reachable, so a
#'   published run can still be reproduced exactly.
#'
#'   `legacyMinTemp`: in the original's day/night `summarise()` block,
#'   `DNMinITemp` and `DNMinETemp` are both defined as `mean(...)` rather than
#'   `min(...)`, evidently copy-paste from the lines above them. The columns
#'   therefore shipped as `MinITempDay`/`MinITempNight` and
#'   `MinETempDay`/`MinETempNight` while holding means, so `MinETempDay` equalled
#'   `MeanETempDay` exactly. That is wrong because the 24-hour equivalents
#'   (`MinITemp24h`, `MinETemp24h`) are genuine minima: any analysis comparing a
#'   day's minimum body temperature with its 24-hour minimum was comparing a mean
#'   with a minimum, and the daily minima never reached the cold tail they were
#'   meant to capture. The default now returns true minima; pass
#'   `legacyMinTemp = TRUE` to restore the means, and expect any model fitted on
#'   the legacy columns to shift.
#'
#'   `legacyEmptyHourRange`: the hourly depth range is
#'   `max(depth, na.rm = TRUE) - min(depth, na.rm = TRUE)`, which for an hour of
#'   entirely missing depths gives `-Inf - Inf = -Inf`. That was then tested with
#'   `<= 50`, which `-Inf` satisfies, so hours with no depth data at all were
#'   counted as calm hours. The practical consequence is that
#'   `Hrs50mLesDepRange` rose towards 24 exactly when the depth sensor was
#'   failing, turning a data outage into an apparent day of vertical inactivity.
#'   The default now returns `NA` for such an hour, which the count drops; pass
#'   `legacyEmptyHourRange = TRUE` to restore the inflated count. Cross-check
#'   against `NaPctDepth24h` either way.
#'
#'   Deliberately not reproduced: `Stock` and `fishID`, which the original
#'   derived from the file name (`str_sub(i, -6, -6)` and `str_remove(i,
#'   ".Rds")`) rather than from the data; the `Index` column; and the
#'   `AllDailies` build at the end of the original, which rbinds every saved
#'   file and then collapses double-tagged fish to one row per `toppid`-day by
#'   averaging. That last one is a real operation, but it belongs to the
#'   multi-tag database rather than to this summary, so do it yourself
#'   afterwards if you have double-tagged animals.
#'
#'   The hour boundaries for `Hrs50mLesDepRange` come from flooring
#'   `dateTime` to whole epoch hours, identical to
#'   `lubridate::floor_date(unit = "hour")` for any timezone with a whole-hour
#'   UTC offset (`DateTimeUTCmin5` is UTC-5). An hour is attributed to the
#'   `date` of its first record, as in the original.
#'
#'   Rows whose `isDay` is `NA` contribute to the 24-hour statistics but to
#'   neither the day nor the night ones, matching the original's
#'   `select(-contains("_NA"))`. Where a day has no records of one kind (polar
#'   summer, or a tag that failed overnight) that day's columns of that kind are
#'   `NA`, matching the missing `pivot_wider()` group.
#'
#'   The original spends most of its runtime in per-group `max()`/`min()` calls
#'   on all-`NA` vectors, each emitting a "no non-missing arguments" warning.
#'   The internal helpers here short-circuit to `NA` instead, which is the same
#'   number after the original's `Inf`-to-`NA` conversion, without the warning
#'   storm.
#'
#' @examples
#' \dontrun{
#' # high-frequency record in, one row per fish-day out
#' daily <- summariseDayNight(dives)
#' nrow(dives); nrow(daily)
#'
#' # the diel vertical migration signal the daily frame exists to expose
#' plot(daily$MeanDepthDay - daily$MeanDepthNight, type = "l")
#'
#' # the original's mislabelled means, and its all-NA hours counted as calm,
#' # for reproducing a previously published run
#' daily <- summariseDayNight(dives, legacyMinTemp = TRUE,
#'                            legacyEmptyHourRange = TRUE)
#'
#' # then the rest of the pipeline appends to it
#' daily <- addDeepDive(daily)
#' }
#'
#' @seealso `R/Daynightstats.R` for the original pipeline version;
#'   [addBathymetry()], [addTransitMetrics()], and [addDeepDive()] for the
#'   downstream steps that append to the daily data frame this creates.
#' @export
summariseDayNight <- function(df,
                              fishID = "fishID",
                              date = "Date",
                              dateTime = "DateTimeUTCmin5",
                              isDay = "isday",
                              depth = "Depth.m.",
                              light = "Lt",
                              intTemp = "IntTemp.C.",
                              extTemp = "ExtTemp.C.",
                              excessTemp = "ExcessTemp.C.",
                              vertVelo = "VertVelo",
                              tempVelo = "TempVelo",
                              sst = "mean_sst_gl",
                              ildDepth = "ild_depth_gl",
                              ildTemp = "ild_temp_gl",
                              ildDiveCount = "ild_dive_cnt_desc_gl",
                              meanCols = c("lat", "lon", "age", "dawn", "sunrise",
                                           "sunset", "dusk", "daylength", "DawnSpike",
                                           "DuskSpike", "SpikeDives", "DO2"),
                              surfaceDepth = 10,
                              hourRangeThreshold = 50,
                              shallowTempDepth = c(1, 2),
                              legacyMinTemp = FALSE,
                              legacyEmptyHourRange = FALSE,
                              verbose = FALSE) {

  fnName <- "summariseDayNight"
  checkCols(df, c(date = date, depth = depth, fishID = fishID), fnName)
  needPkgs("data.table", fnName)
  # no warnOverwrite: this function returns a new daily data frame rather than
  # appending to `df`, so there is nothing of the caller's to overwrite.

  if (length(shallowTempDepth) != 2) {
    stop(fnName, ": `shallowTempDepth` must be of length 2 (the U1M and U2M depths).")
  }

  # optional columns: present, use it; absent, drop its outputs
  optional <- c(isDay, light, intTemp, extTemp, excessTemp, vertVelo, tempVelo,
                sst, ildDepth, ildTemp, ildDiveCount, dateTime, meanCols)
  absent <- setdiff(optional, names(df))
  pick <- function(nm) if (!is.null(nm) && nm %in% names(df)) df[[nm]] else NULL

  work <- list(depth = as.numeric(df[[depth]]))
  work$light        <- pick(light)
  work$intTemp      <- pick(intTemp)
  work$extTemp      <- pick(extTemp)
  work$excessTemp   <- pick(excessTemp)
  work$vertVelo     <- pick(vertVelo)
  work$tempVelo     <- pick(tempVelo)
  work$sst          <- pick(sst)
  work$ildDepth     <- pick(ildDepth)
  work$ildTemp      <- pick(ildTemp)
  work$ildDiveCount <- pick(ildDiveCount)
  work$isDay        <- pick(isDay)

  # daily-repeated columns carried through as means, keeping their own names.
  # Only classes mean() can handle: a character column would give NA and a
  # warning per group.
  meanCols <- meanCols[!is.na(meanCols) & nzchar(meanCols)]
  keepMean <- character(0)
  for (cc in meanCols) {
    v <- pick(cc)
    if (is.null(v)) next
    if (!(is.numeric(v) || is.logical(v) || inherits(v, "POSIXt") || inherits(v, "Date"))) {
      absent <- c(absent, paste0(cc, " (not numeric, logical, or a date/time, so no mean)"))
      next
    }
    work[[paste0("mc_", cc)]] <- v
    keepMean <- c(keepMean, cc)
  }

  if (verbose && length(absent)) {
    message(fnName, ": optional column(s) not used, their outputs are omitted: ",
            paste(absent, collapse = ", "), ".")
  }

  work$.fish <- if (is.null(fishID)) rep(1L, nrow(df)) else df[[fishID]]
  work$.date <- df[[date]]
  dt <- data.table::setDT(work)

  out <- dt[, .dnDayStats(.SD,
                          surfaceDepth = surfaceDepth,
                          shallowTempDepth = shallowTempDepth,
                          legacyMinTemp = legacyMinTemp,
                          meanNames = keepMean),
            keyby = c(".fish", ".date")]

  # Hours of low vertical activity: one depth range per clock hour, then count
  # the calm ones per day. Computed separately from the main aggregation because
  # it needs an intermediate hourly grouping.
  hourCol <- pick(dateTime)
  if (!is.null(hourCol)) {
    # whole epoch hours: identical to lubridate::floor_date(unit = "hour") for
    # any whole-hour UTC offset, and immune to the column's tzone attribute
    hrs <- data.table::data.table(.fish = work$.fish,
                                  .date = work$.date,
                                  .hour = floor(as.numeric(hourCol) / 3600),
                                  .depth = work$depth)
    hourRange <- hrs[, list(.date = .date[1L],   # an hour belongs to its first record's day
                            .rng = .depthRange(.depth, legacyEmptyHourRange)),
                     by = list(.fish, .hour)]
    hourRange <- hourRange[, list(Hrs50mLesDepRange = sum(.rng <= hourRangeThreshold, na.rm = TRUE)),
                           by = list(.fish, .date)]
    out <- merge(out, hourRange, by = c(".fish", ".date"), all.x = TRUE)
    # put it back where the original had it, after the depth NA percentage
    nms <- names(out)
    nms <- nms[nms != "Hrs50mLesDepRange"]
    after <- match("NaPctDepth24h", nms)
    if (is.na(after)) after <- length(nms)
    data.table::setcolorder(out, append(nms, "Hrs50mLesDepRange", after = after))
  }

  # Inf / -Inf / NaN to NA, as the original's two is.na<- lines did. Done on the
  # assembled result so POSIXct and Date columns keep their class.
  for (cc in names(out)) {
    v <- out[[cc]]
    if (!is.double(v)) next
    bad <- is.nan(v) | is.infinite(v)
    if (any(bad)) {
      v[bad] <- NA
      data.table::set(out, j = cc, value = v)
    }
  }

  if (is.null(fishID)) {
    out[, ".fish" := NULL]
    data.table::setnames(out, ".date", date)
  } else {
    data.table::setnames(out, c(".fish", ".date"), c(fishID, date))
  }
  data.table::setkey(out, NULL)
  matchClass(out, df)
}


#' All the per-day statistics for one fish-day
#'
#' Called once per group by [summariseDayNight()]. Computes the 24-hour block
#' and then the same statistics again over the night (`isDay == FALSE`) and day
#' (`isDay == TRUE`) subsets, interleaved night-then-day to match the original's
#' `pivot_wider()` / `rename()` column order.
#'
#' @param s Data frame or `data.table` of one fish-day's records, with the
#'   canonical internal column names (`depth`, `light`, `intTemp`, ...).
#' @param surfaceDepth,shallowTempDepth,legacyMinTemp As in
#'   [summariseDayNight()].
#' @param meanNames Character vector of the `meanCols` actually present, whose
#'   values live in `s` under a `mc_` prefix.
#'
#' @return Named list of length-1 elements, one per output column.
#' @keywords internal
.dnDayStats <- function(s, surfaceDepth, shallowTempDepth, legacyMinTemp, meanNames) {

  o <- list()
  for (cc in meanNames) o[[cc]] <- .aMean(s[[paste0("mc_", cc)]])

  depth <- s$depth
  o$MinDepth24h   <- .aMin(depth)
  o$MeanDepth24h  <- .aMean(depth)
  o$MaxDepth24h   <- .aMax(depth)
  o$NaPctDepth24h <- .aNaPct(depth)
  # Hrs50mLesDepRange is merged in by the caller, it needs an hourly grouping

  if (!is.null(s$light)) {
    o$MeanLt24h  <- .aMean(s$light)
    o$NaPctLt24h <- .aNaPct(s$light)
  }
  if (!is.null(s$intTemp)) {
    o$MaxITemp24h   <- .aMax(s$intTemp)
    o$MeanITemp24h  <- .aMean(s$intTemp)
    o$MinITemp24h   <- .aMin(s$intTemp)
    o$RangeITemp24h <- .aRange(s$intTemp)
    o$NaPctITemp24h <- .aNaPct(s$intTemp)
  }
  if (!is.null(s$extTemp)) {
    o$MaxETemp24h     <- .aMax(s$extTemp)
    o$MeanETemp24h    <- .aMean(s$extTemp)
    # NA depths index to NA elements, which the mean's na.rm then drops
    o$MeanETemp24hU1M <- .aMean(s$extTemp[depth <= shallowTempDepth[1]])
    o$MeanETemp24hU2M <- .aMean(s$extTemp[depth <= shallowTempDepth[2]])
    o$MinETemp24h     <- .aMin(s$extTemp)
    o$NaPctETemp24h   <- .aNaPct(s$extTemp)
  }
  if (!is.null(s$excessTemp)) {
    o$MaxXsTemp24h  <- .aMax(s$excessTemp)
    o$MeanXsTemp24h <- .aMean(s$excessTemp)
    o$MinXsTemp24h  <- .aMin(s$excessTemp)
  }
  if (!is.null(s$vertVelo)) {
    o$MeanVV24h <- .aMean(abs(s$vertVelo))
    o$MaxVV24h  <- .aMax(abs(s$vertVelo))
  }
  if (!is.null(s$tempVelo)) {
    o$MeanTV24h <- .aMean(abs(s$tempVelo))
    o$MaxTV24h  <- .aMax(abs(s$tempVelo))
  }
  o$SurfFreq24h <- .aSurfFreq(depth, surfaceDepth)
  if (!is.null(s$sst)) {
    o$MinSST24h  <- .aMin(s$sst)
    o$MeanSST24h <- .aMean(s$sst)
    o$MaxSST24h  <- .aMax(s$sst)
  }
  if (!is.null(s$ildDepth)) o$MeanILD24h     <- .aMean(s$ildDepth)
  if (!is.null(s$ildTemp))  o$MeanILDtemp24h <- .aMean(s$ildTemp)
  if (!is.null(s$ildDiveCount)) {
    # 00:00 value only, which covers the 00:00-06:00 window
    o$ild_dive_cnt_desc_gl_midnight <- s$ildDiveCount[1L]
    o$ild_dive_cnt_desc_gl_Sum      <- sum(s$ildDiveCount, na.rm = TRUE)
  }

  # day / night split. NA isDay rows fall into neither, as which() drops them,
  # matching the original's dropped "_NA" pivot columns.
  isDay <- s$isDay
  nightRows <- if (is.null(isDay)) integer(0) else which(!isDay)
  dayRows   <- if (is.null(isDay)) integer(0) else which(isDay)

  night <- .dnBlock(s, nightRows, surfaceDepth, shallowTempDepth[2], legacyMinTemp)
  day   <- .dnBlock(s, dayRows,   surfaceDepth, shallowTempDepth[2], legacyMinTemp)

  for (k in seq_along(night)) {
    o[[paste0(names(night)[k], "Night")]] <- night[[k]]
    o[[paste0(names(day)[k], "Day")]]     <- day[[k]]
  }
  o
}


#' One half of the day/night split
#'
#' @param s Data frame of one fish-day's records, canonical column names.
#' @param rows Integer vector of the rows of `s` belonging to this half. May be
#'   empty, in which case every statistic is `NaN` or `NA` and the caller's
#'   cleanup turns it into `NA`, matching the group that `pivot_wider()` would
#'   simply not have created.
#' @param surfaceDepth,legacyMinTemp As in [summariseDayNight()].
#' @param shallowDepth Numeric, the depth for `MeanETempU2M`.
#'
#' @return Named list of length-1 elements, unsuffixed names.
#' @keywords internal
.dnBlock <- function(s, rows, surfaceDepth, shallowDepth, legacyMinTemp) {

  o <- list()
  depth <- s$depth[rows]
  o$MeanDepth  <- .aMean(depth)
  o$MaxDepth   <- .aMax(depth)
  o$NaPctDepth <- .aNaPct(depth)

  if (!is.null(s$light)) {
    o$MeanLt  <- .aMean(s$light[rows])
    o$NaPctLt <- .aNaPct(s$light[rows])
  }
  if (!is.null(s$intTemp)) {
    # legacy: the original wrote mean() here, under a Min* output name
    o$MinITemp   <- if (legacyMinTemp) .aMean(s$intTemp[rows]) else .aMin(s$intTemp[rows])
    o$RangeITemp <- .aRange(s$intTemp[rows])
    o$NaPctITemp <- .aNaPct(s$intTemp[rows])
  }
  if (!is.null(s$extTemp)) {
    eTemp <- s$extTemp[rows]
    o$MeanETemp    <- .aMean(eTemp)
    o$MeanETempU2M <- .aMean(eTemp[depth <= shallowDepth])
    o$MinETemp     <- if (legacyMinTemp) .aMean(eTemp) else .aMin(eTemp)
    o$NaPctETemp   <- .aNaPct(eTemp)
  }
  if (!is.null(s$vertVelo)) {
    o$MeanVV <- .aMean(abs(s$vertVelo[rows]))
    o$MaxVV  <- .aMax(abs(s$vertVelo[rows]))
  }
  if (!is.null(s$tempVelo)) {
    o$MeanTV <- .aMean(abs(s$tempVelo[rows]))
    o$MaxTV  <- .aMax(abs(s$tempVelo[rows]))
  }
  o$SurfFreq <- .aSurfFreq(depth, surfaceDepth)
  o
}


#' Warning-free aggregation helpers
#'
#' `min()` and `max()` on an all-`NA` vector return `-Inf` / `Inf` with a
#' warning; the original then converted those to `NA` wholesale. These
#' short-circuit to `NA` instead: same numbers, no warning per group. `.aMean()`
#' keeps `mean()`'s `NaN` for an empty vector, which the caller's cleanup turns
#' into `NA`, and dispatches on class so a `POSIXct` mean stays a `POSIXct`.
#'
#' @param x Vector to summarise.
#' @param depth Numeric depth vector, metres positive-down.
#' @param surfaceDepth Numeric, surface-visit threshold in metres.
#' @param legacy Logical, see `legacyEmptyHourRange` in [summariseDayNight()].
#'
#' @return Length-1 summary.
#' @keywords internal
#' @name dnAggregators
NULL

#' @rdname dnAggregators
.aMean <- function(x) mean(x, na.rm = TRUE)

#' @rdname dnAggregators
.aMin <- function(x) {
  x <- x[!is.na(x)]
  # always double, so an integer input column cannot make one group's type
  # disagree with another's empty-group NA
  if (!length(x)) NA_real_ else as.numeric(min(x))
}

#' @rdname dnAggregators
.aMax <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) NA_real_ else as.numeric(max(x))
}

#' @rdname dnAggregators
.aRange <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) NA_real_ else as.numeric(max(x) - min(x))
}

#' @rdname dnAggregators
.aNaPct <- function(x) length(which(is.na(x))) / length(x) * 100   # NaN when empty

#' @rdname dnAggregators
.aSurfFreq <- function(depth, surfaceDepth) {
  # proportion of records at or above the surface threshold; the denominator
  # includes missing depths, as the original's length(Depth.m.) did
  sum(depth <= surfaceDepth, na.rm = TRUE) / length(depth)
}

#' @rdname dnAggregators
.depthRange <- function(depth, legacy) {
  d <- depth[!is.na(depth)]
  if (!length(d)) {
    # legacy: max(NA, na.rm = TRUE) - min(NA, na.rm = TRUE) is -Inf, and
    # -Inf <= 50 is TRUE, so an hour with no depth data counts as a calm hour
    return(if (legacy) -Inf else NA_real_)
  }
  max(d) - min(d)
}
