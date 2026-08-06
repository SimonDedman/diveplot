#' Flag dead tag sensors and the date each channel died
#'
#' Standalone extraction of the core machinery of `R/DeadSensor.R`. Archival and
#' pop-up tags routinely outlive one or more of their sensors: a channel starts
#' returning out-of-range values, a manufacturer's dead code (a constant such as
#' `3.2` degrees or `979.5` m), a flatline, or nothing at all. This screens each
#' of the four sensor channels (depth, internal temperature, external
#' temperature, and light) per animal and flags, row by row, which readings are
#' unusable, plus the last date on which each channel was still alive.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the loadlist/savelist incremental-merge block, the `tblfgarchivaldeployment`
#' / `tblfgsatrecovery` / `tblfgprocessingstatus` database pulls, the `molasave`
#' CSV export, the parallel `doMC` cluster, progress bars, and the per-fish
#' hand-tuning notes) has been stripped: this takes a data frame in and returns
#' the same data frame with the new columns appended. Nothing is dropped,
#' reordered, or written to disk.
#'
#' @param df Data frame of high-frequency (per-record) tag data, in time order
#'   within each animal.
#' @param fishID Character, name of the individual-animal identifier column.
#'   Every channel is assessed within each animal independently. Pass `NULL` to
#'   treat the whole data frame as one deployment. Default `"fishID"`.
#' @param date Character, name of the date column. Coerced to `Date` if it is
#'   `POSIXct` (using `tz`) or character. The original built it as
#'   `as.Date(DateTimeUTCmin5, tz = "America/New_York")`. Default `"Date"`.
#' @param dateTime Character, name of the record timestamp column, used only to
#'   split day from night for the light flatline test. Pass `NULL` to skip that
#'   test. Default `"DateTimeUTCmin5"`.
#' @param depth Character, name of the depth column in metres, positive down.
#'   Pass `NULL` if you have no depth channel. Default `"Depth.m."`.
#' @param intTemp Character, name of the internal (body) temperature column in
#'   degrees C. Pass `NULL` if absent, as for most PAT tags. Default
#'   `"IntTemp.C."`.
#' @param extTemp Character, name of the external (water) temperature column in
#'   degrees C. Pass `NULL` if absent. Default `"ExtTemp.C."`.
#' @param light Character, name of the light-level column (raw tag units). Pass
#'   `NULL` if absent. Default `"Lt"`.
#' @param depthMax Numeric, depth in metres above which a reading is impossible
#'   and a day's maximum is not credible. Deepest genuine ABFT record seen was
#'   1522 m. Default `1600`.
#' @param depthDeadValue Numeric, a daily maximum depth exactly equal to this
#'   value is a PAT-tag dead code, killing that whole day. Default `979.5`.
#' @param depthDailyMinDead Numeric, if a day's *minimum* depth is at or below
#'   the surface side of this the tag is fine; a daily minimum at or above it
#'   means the animal never came shallower all day, i.e. a stuck-deep sensor.
#'   Default `200` m.
#' @param depthDailyMaxAlive Numeric, the depth sensor is presumed alive only up
#'   to the last day whose maximum depth exceeded this. Default `20` m.
#' @param depthDailyMaxStart Numeric, the deployment is presumed to start on the
#'   first day whose maximum depth exceeded this, before which the tag was on
#'   the boat. Default `5` m.
#' @param lightMin,lightMax Numeric, light readings at or below `lightMin`, or
#'   above `lightMax`, are dead codes (the observed junk value is 2047).
#'   Defaults `1` and `500`.
#' @param lightDailyMinAlive Numeric, the light sensor is presumed alive only up
#'   to the last day whose minimum light exceeded this. Default `1`.
#' @param lightDayRangeDead Numeric, a daytime light range (max minus min) at or
#'   below this means the light stalk has flatlined. Default `22`. The test is
#'   applied by default; see `legacyLightFlatline`.
#' @param dayHours Numeric length 2, the hours bounding "day" as `[start, end)`
#'   in the timezone of `dateTime`. Default `c(6, 18)`.
#' @param intTempMin Numeric, internal temperatures at or below this are dead
#'   codes. Default `0.01`.
#' @param intTempDeadValue Numeric, an internal temperature exactly equal to
#'   this is a dead code. Default `45`.
#' @param intTempDailyMinAlive Numeric, the internal temperature sensor is
#'   presumed alive only up to the last day whose minimum exceeded this. Lowest
#'   legitimate daily minimum seen was 8.11 degrees C, so `7` carries a safety
#'   buffer. Default `7`.
#' @param extTempMin,extTempMax Numeric, external temperatures at or below
#'   `extTempMin`, or above `extTempMax`, are implausible. Saline water freezes
#'   around -2.4 degrees C, and 40.25 is the sensor ceiling (values above it are
#'   the tag's ">40.25" overflow string). Defaults `-2.4` and `40.25`.
#' @param extTempDeadValues Numeric vector of external temperature dead codes.
#'   The 5197-era Wildlife Computers tags report `3` or `3.2` when the sensor
#'   has failed. Default `c(3, 3.2)`.
#' @param xsTempDailyMin Numeric, daily mean thermal excess (internal minus
#'   external) below this is discarded before the whole-channel test; a negative
#'   excess means the fish is dead or the tag is not yet implanted. Default `0`.
#' @param xsTempDeadMax Numeric, if an animal's largest daily mean thermal
#'   excess is below this, the internal sensor is simply reporting water
#'   temperature and the whole channel is dead. Default `1` degree C.
#' @param naPctMax Numeric, a day with this percentage or more of missing values
#'   in a channel is not a good day for that channel. Default `10`.
#' @param priorDates Optional data frame of externally known last-good dates,
#'   one row per animal, with a column named as `fishID` plus any of
#'   `date_last_depth`, `date_last_itemp`, `date_last_etemp`, `date_last_light`.
#'   These are `min()`-combined with the dates detected here, exactly as the
#'   original combined its `tblfgprocessingstatus` pull. Default `NULL`.
#' @param maskValues Logical. `FALSE` (default) appends flags only, leaving the
#'   sensor columns untouched. `TRUE` additionally sets each flagged reading to
#'   `NA` in its own column, reproducing the original's destructive cleaning.
#' @param legacyDeadCodeOrder Logical. `FALSE` (default) takes the earliest day
#'   matching any value in `extTempDeadValues` as the external temperature
#'   channel's death date. `TRUE` restores the original behaviour, which
#'   preferred the first day matching the first listed value over any earlier day
#'   matching a later one, for reproducing previously published runs. See
#'   `@details`.
#' @param legacyLightFlatline Logical. `FALSE` (default) actually applies the
#'   daytime light flatline test, condemning the light readings of every day
#'   whose daytime light range is at or below `lightDayRangeDead`. `TRUE`
#'   restores the original behaviour, in which the test computed its condemned
#'   days and then masked nothing at all, for reproducing previously published
#'   runs. See `@details`.
#' @param tz Character timezone used to coerce `date`/`dateTime` when needed.
#'   Default `"America/New_York"`, the pipeline's UTC-5.
#'
#' @return `df` with, for each channel assessed, a logical flag column and the
#'   channel's last good date, plus one deployment-window column:
#'   \describe{
#'     \item{`DepthDead`, `IntTempDead`, `ExtTempDead`, `LightDead`}{Logical,
#'       `TRUE` where that reading is not usable: out of range, on a day the
#'       channel was condemned, after the channel died, or outside the good
#'       deployment window.}
#'     \item{`DepthDateLast`, `IntTempDateLast`, `ExtTempDateLast`,
#'       `LightDateLast`}{`Date`, constant within an animal: the last date on
#'       which that channel was still working, so the channel is dead from the
#'       following day. `NA` means no death was detected (or, in the pathological
#'       all-missing case, that none could be located; see `@details`).}
#'     \item{`DepthDateFirst`}{`Date`, constant within an animal: the first date
#'       the depth sensor recorded a real dive, i.e. the start of the
#'       deployment.}
#'     \item{`OutsideGoodWindow`}{Logical, `TRUE` for rows before
#'       `DepthDateFirst` or after the last date any channel was alive. These are
#'       the rows the original deleted outright.}
#'   }
#'   Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `date`, plus at least one of `depth`, `intTemp`, `extTemp`, `light`;
#' `fishID` unless `NULL`; `dateTime` only for the light flatline test.
#'
#' @section Produced columns:
#' `DepthDead`, `DepthDateFirst`, `DepthDateLast`, `IntTempDead`,
#' `IntTempDateLast`, `ExtTempDead`, `ExtTempDateLast`, `LightDead`,
#' `LightDateLast`, `OutsideGoodWindow` — each pair only for the channels
#' actually assessed.
#'
#' @section External data required:
#' None. `priorDates` optionally accepts the Blocklab `tblfgprocessingstatus`
#' `date_last_*` fields (curated last-good dates recorded by whoever processed
#' the tag), which the original read from the database and folded into the same
#' `min()`. Without it the dates are detected from the data alone.
#'
#' @details This is a data-cleaning step and belongs very early in a pipeline,
#'   before anything derived from a sensor channel is computed. Vertical
#'   velocity, thermal excess, dive classification, and every daily summary
#'   should be built from readings this function has not condemned.
#'
#'   \strong{Order matters.} Rules are applied in the original's sequence, each
#'   operating on the values left alive by the previous one: per-record range
#'   checks, then the external temperature dead-code sweep, then the light
#'   flatline test, then one pass of daily summaries, then the thermal-excess
#'   test, the condemned-day tests, and finally the per-channel last-good dates.
#'   The daily summaries are computed once, so the last-good dates use the
#'   missing-value percentages from *before* the condemned-day rules fire, as in
#'   the original.
#'
#'   \strong{Thermal excess.} There is no `ExcessTempDead` column: the original
#'   killed thermal excess after whichever of the two temperature channels died
#'   first, which is exactly `IntTempDead | ExtTempDead`.
#'
#'   \strong{Corrected behaviour: `legacyDeadCodeOrder`.} The original located
#'   the first external temperature dead code with
#'   `first(c(which(mean == 3), which(mean == 3.2)))`, which returns the first
#'   day equal to `3` if any exists and only otherwise the first day equal to
#'   `3.2`, rather than the earlier of the two. That is wrong because the two
#'   values are the same failure reported by the same tag, so their order in
#'   `extTempDeadValues` should not matter. The practical consequence is that a
#'   tag which flatlined at 3.2 in April but touched 3 in September was called
#'   dead in September, and five months of dead-sensor readings were carried
#'   through the pipeline as real water temperatures, thermal excess included.
#'   The default now takes the earliest day matching any value in
#'   `extTempDeadValues`; pass `legacyDeadCodeOrder = TRUE` to restore the
#'   original.
#'
#'   \strong{Corrected behaviour: `legacyLightFlatline`.} The original's light
#'   flatline test computed its condemned dates correctly and then applied them
#'   with `df_i[which(df_i$DateNight %in% DeadLightDays), "Lt"] <- NA`, against a
#'   `DateNight` column whose construction had been commented out. `df_i$DateNight`
#'   is `NULL`, so the subset was always empty and the test never masked
#'   anything. That is wrong because the whole point of the test is to catch a
#'   light stalk that has stopped responding while the fish is still moving, a
#'   failure none of the range checks detect: a stalk stuck mid-scale returns
#'   perfectly plausible values all day. The practical consequence is that
#'   flatlined light was passed through to geolocation and to every day/night
#'   light statistic. The default now applies the condemned days against `date`,
#'   as evidently intended, masking those days' light readings and letting them
#'   flow into `LightDateLast` through the missing-value percentage; pass
#'   `legacyLightFlatline = TRUE` to restore the no-op. Note that the test is
#'   applied exactly as the original computed it, so a day with a single usable
#'   daytime reading has a range of zero and is condemned; the daily light
#'   coverage in `NaPctLtDay` (see [summariseDayNight()]) is worth checking
#'   alongside it, and `lightDayRangeDead` is an argument precisely so that the
#'   threshold can be revisited.
#'
#'   \strong{Known hole, carried over.} If a channel is missing or junk for the
#'   entire deployment, no last-good date can be found, `*DateLast` is `NA`, and
#'   nothing is masked on that basis; only the per-record and per-day rules
#'   apply. The original noted this ("if all are NA, need to ensure code NAs out
#'   everything") and never fixed it.
#'
#'   \strong{Quirks preserved.} Every rule is applied through `which()`, so a
#'   comparison against `NA` never flags a row. If no day's maximum depth
#'   exceeds `depthDailyMaxStart` the original's date interval cropped the
#'   animal to zero rows; here the whole animal is flagged
#'   `OutsideGoodWindow`. Rows with a missing date are never flagged and take no
#'   part in the daily summaries. The window needs a depth channel to define its
#'   start, so with `depth = NULL` nothing is flagged `OutsideGoodWindow`.
#'
#'   \strong{Not extracted.} The original also removed one-row and multi-row
#'   depth spikes via vertical velocity (isolated excursions above 300 or 600
#'   m/min paired with a matching return). That is per-record artefact removal
#'   rather than sensor death, and it needs a vertical velocity column, so it
#'   stays in `R/DeadSensor.R`. The original's own "PROBLEM / STILL TO FIX"
#'   notes about uncaught deep flatlines (fish 5105027, 5105041, 5105065) refer
#'   to that block, not to the rules here.
#'
#' @examples
#' \dontrun{
#' # all four channels, flags only
#' ts <- flagDeadSensor(ts)
#' table(ts$ExtTempDead)
#' unique(ts[, c("fishID", "DepthDateFirst", "DepthDateLast", "ExtTempDateLast")])
#'
#' # a PAT tag with no internal temperature, reproducing the original's NA-ing
#' ts <- flagDeadSensor(ts, intTemp = NULL, maskValues = TRUE)
#'
#' # fold in curated dates from tblfgprocessingstatus
#' ts <- flagDeadSensor(ts, priorDates = processing)
#'
#' # bug-for-bug with the original, for reproducing a previously published run:
#' # the dead-code search order preserved and the light flatline test inert
#' ts <- flagDeadSensor(ts, legacyDeadCodeOrder = TRUE, legacyLightFlatline = TRUE)
#'
#' # thermal excess is dead wherever either temperature channel is
#' ts$ExcessTempDead <- ts$IntTempDead | ts$ExtTempDead
#' }
#'
#' @seealso `R/DeadSensor.R` for the original pipeline version, which also
#'   cropped rows and wrote a `sensordates.csv`.
#' @export
flagDeadSensor <- function(df,
                           fishID = "fishID",
                           date = "Date",
                           dateTime = "DateTimeUTCmin5",
                           depth = "Depth.m.",
                           intTemp = "IntTemp.C.",
                           extTemp = "ExtTemp.C.",
                           light = "Lt",
                           depthMax = 1600,
                           depthDeadValue = 979.5,
                           depthDailyMinDead = 200,
                           depthDailyMaxAlive = 20,
                           depthDailyMaxStart = 5,
                           lightMin = 1,
                           lightMax = 500,
                           lightDailyMinAlive = 1,
                           lightDayRangeDead = 22,
                           dayHours = c(6, 18),
                           intTempMin = 0.01,
                           intTempDeadValue = 45,
                           intTempDailyMinAlive = 7,
                           extTempMin = -2.4,
                           extTempMax = 40.25,
                           extTempDeadValues = c(3, 3.2),
                           xsTempDailyMin = 0,
                           xsTempDeadMax = 1,
                           naPctMax = 10,
                           priorDates = NULL,
                           maskValues = FALSE,
                           legacyDeadCodeOrder = FALSE,
                           legacyLightFlatline = FALSE,
                           tz = "America/New_York") {

  fnName <- "flagDeadSensor"
  channels <- c(depth = depth, intTemp = intTemp, extTemp = extTemp, light = light)  # c() drops NULLs
  if (!length(channels)) {
    stop(fnName, ": at least one of `depth`, `intTemp`, `extTemp` or `light` must name a column.")
  }
  checkCols(df, c(fishID = fishID, date = date), fnName)
  checkCols(df, channels, fnName)
  useDayNight <- !is.null(light) && !is.null(dateTime)
  if (useDayNight) checkCols(df, c(dateTime = dateTime), fnName)

  outCols <- character(0)
  if (!is.null(depth))   outCols <- c(outCols, "DepthDead", "DepthDateFirst", "DepthDateLast")
  if (!is.null(intTemp)) outCols <- c(outCols, "IntTempDead", "IntTempDateLast")
  if (!is.null(extTemp)) outCols <- c(outCols, "ExtTempDead", "ExtTempDateLast")
  if (!is.null(light))   outCols <- c(outCols, "LightDead", "LightDateLast")
  outCols <- c(outCols, "OutsideGoodWindow")
  warnOverwrite(df, outCols, fnName)

  n <- nrow(df)
  if (!n) return(df)

  dates <- df[[date]]
  if (inherits(dates, "POSIXt")) dates <- as.Date(dates, tz = tz) else
    if (!inherits(dates, "Date")) dates <- as.Date(dates)

  hours <- if (useDayNight) as.POSIXlt(df[[dateTime]])$hour else NULL

  ids <- if (is.null(fishID)) rep("all", n) else df[[fishID]]

  # per-row flags, per-animal dates broadcast back over that animal's rows
  deadDepth <- deadInt <- deadExt <- deadLight <- outside <- logical(n)
  dateFirstDepthOut <- dateLastDepthOut <- dateLastIntOut <-
    dateLastExtOut <- dateLastLightOut <- as.Date(rep(NA, n))

  for (id in unique(ids)) {

    rows <- which(ids == id)
    d <- dates[rows]

    # working copies: each rule NAs what it condemns, so later rules see only
    # what earlier ones left alive, exactly as the original's in-place cleaning did
    dep <- if (!is.null(depth))   as.numeric(df[[depth]][rows])   else NULL
    it  <- if (!is.null(intTemp)) as.numeric(df[[intTemp]][rows]) else NULL
    et  <- if (!is.null(extTemp)) as.numeric(df[[extTemp]][rows]) else NULL
    lt  <- if (!is.null(light))   as.numeric(df[[light]][rows])   else NULL

    kDepth <- kInt <- kExt <- kLight <- logical(length(rows))

    # day grouping, ascending; rows with a missing date take no part
    udates <- sort(unique(d[!is.na(d)]))
    grp <- factor(as.character(d), levels = as.character(udates))
    inDay <- !is.na(grp)

    #### per-record range checks ####
    if (!is.null(dep)) {
      i <- which(dep > depthMax)
      kDepth[i] <- TRUE; dep[i] <- NA_real_
    }
    if (!is.null(lt)) {
      i <- which(lt <= lightMin | lt > lightMax)
      kLight[i] <- TRUE; lt[i] <- NA_real_
    }
    if (!is.null(it)) {
      i <- which(it <= intTempMin | it == intTempDeadValue)
      kInt[i] <- TRUE; it[i] <- NA_real_
    }
    if (!is.null(et)) {
      # the low clip runs before the dead-code sweep and the high clip after it,
      # as in the original; the high values are post-mortem junk from tags that
      # have already started reporting 3 / 3.2
      i <- which(et <= extTempMin)
      kExt[i] <- TRUE; et[i] <- NA_real_
    }

    #### external temperature: dead from the first blank day or dead code ####
    if (!is.null(et) && length(udates)) {
      dayMinEt  <- dayStat(et[inDay], grp[inDay], min, finiteOnly = FALSE)  # Inf = whole day missing
      dayMeanEt <- dayStat(et[inDay], grp[inDay], mean)
      deadFrom1 <- udates[whichFirst(is.infinite(dayMinEt))]
      codeHits  <- unlist(lapply(extTempDeadValues, function(v) which(dayMeanEt == v)))
      # legacy: the first hit on the FIRST dead value listed wins over an earlier
      # hit on a later one, because the which() results are simply concatenated
      codeIdx <- if (legacyDeadCodeOrder) codeHits[1] else
        if (length(codeHits)) min(codeHits) else NA_integer_
      deadFrom2 <- if (is.na(codeIdx)) as.Date(NA) else udates[codeIdx]
      deadFrom <- combineDates(c(deadFrom1, deadFrom2), min)
      # aggressive and acknowledged as such: one whole missing day, or one daily
      # mean of exactly 3 or 3.2, condemns the rest of the deployment
      if (!is.na(deadFrom)) {
        i <- which(d >= deadFrom)
        kExt[i] <- TRUE; et[i] <- NA_real_
      }
      i <- which(et > extTempMax)
      kExt[i] <- TRUE; et[i] <- NA_real_
    }

    #### light: stalk flatlined while the fish was still moving ####
    if (!is.null(lt) && useDayNight && length(udates)) {
      isDay <- hours[rows] >= dayHours[1] & hours[rows] < dayHours[2]
      keep <- inDay & !is.na(isDay) & isDay
      if (any(keep)) {
        dayRange <- dayStat(lt[keep], factor(as.character(d[keep]), levels = as.character(udates)),
                            function(v) diff(range(v, na.rm = TRUE)))
        flatDays <- udates[which(dayRange <= lightDayRangeDead)]
        # a day with no daytime light at all has a range of -Inf, which dayStat's
        # finiteOnly turns into NA, so which() drops it rather than condemning it.
        # The original applied the condemned days against df_i$DateNight, a column
        # whose construction was commented out, so it masked nothing at all; that
        # no-op is now behind legacyLightFlatline = TRUE
        if (!legacyLightFlatline && length(flatDays)) {
          i <- which(d %in% flatDays)
          kLight[i] <- TRUE; lt[i] <- NA_real_
        }
      }
    }

    #### daily summaries, computed once ####
    dailyMinDepth <- dailyMaxDepth <- dailyNaDepth <- NULL
    dailyMinLight <- dailyNaLight <- NULL
    dailyMinInt <- dailyNaInt <- dailyNaExt <- dailyMeanXs <- NULL
    if (length(udates)) {
      g <- grp[inDay]
      if (!is.null(dep)) {
        dailyMinDepth <- dayStat(dep[inDay], g, min)
        dailyMaxDepth <- dayStat(dep[inDay], g, max)
        dailyNaDepth  <- dayStat(dep[inDay], g, function(v) mean(is.na(v)) * 100)
      }
      if (!is.null(lt)) {
        dailyMinLight <- dayStat(lt[inDay], g, min)
        dailyNaLight  <- dayStat(lt[inDay], g, function(v) mean(is.na(v)) * 100)
      }
      if (!is.null(it)) {
        dailyMinInt <- dayStat(it[inDay], g, min)
        dailyNaInt  <- dayStat(it[inDay], g, function(v) mean(is.na(v)) * 100)
      }
      if (!is.null(et)) {
        dailyNaExt <- dayStat(et[inDay], g, function(v) mean(is.na(v)) * 100)
      }
      if (!is.null(it) && !is.null(et)) {
        dailyMeanXs <- dayStat((it - et)[inDay], g, mean)
      }
    }

    #### internal temperature reading water temperature = sensor dead ####
    if (!is.null(dailyMeanXs) && !all(is.na(dailyMeanXs))) {
      # a negative thermal excess means the fish is dead or the tag is not in it
      dailyMeanXs[which(dailyMeanXs < xsTempDailyMin)] <- NA_real_
      # all-NA gives -Inf here, which is < xsTempDeadMax, so the channel dies:
      # original behaviour, kept deliberately
      if (suppressWarnings(max(dailyMeanXs, na.rm = TRUE)) < xsTempDeadMax) {
        kInt[] <- TRUE; it[] <- NA_real_
      }
    }

    #### condemned depth days ####
    if (!is.null(dailyMaxDepth)) {
      badDays <- udates[c(which(dailyMaxDepth == depthDeadValue),
                          which(dailyMinDepth >= depthDailyMinDead))]
      if (length(badDays)) {
        i <- which(d %in% badDays)
        kDepth[i] <- TRUE; dep[i] <- NA_real_
      }
    }

    #### last good date per channel ####
    dateLastDepth <- dateLastInt <- dateLastExt <- dateLastLight <- as.Date(NA)
    dateFirstDepth <- as.Date(NA)

    if (!is.null(dep)) {
      dateLastDepth <- combineDates(c(priorDate(priorDates, fishID, id, "date_last_depth"),
                                      udates[whichLast(dailyNaDepth < naPctMax)],
                                      udates[whichLast(dailyMaxDepth > depthDailyMaxAlive)],
                                      udates[whichLast(dailyMaxDepth < depthMax)]), min)
      dateFirstDepth <- udates[whichFirst(dailyMaxDepth > depthDailyMaxStart)]
    }
    if (!is.null(et)) {
      # the original's equivalent daily-minimum test for external temperature is
      # commented out there: cold-but-legitimate readings off the Grand Banks
      # were indistinguishable from a failed sensor
      dateLastExt <- combineDates(c(priorDate(priorDates, fishID, id, "date_last_etemp"),
                                    udates[whichLast(dailyNaExt < naPctMax)]), min)
    }
    if (!is.null(it)) {
      dateLastInt <- combineDates(c(priorDate(priorDates, fishID, id, "date_last_itemp"),
                                    udates[whichLast(dailyNaInt < naPctMax)],
                                    udates[whichLast(dailyMinInt > intTempDailyMinAlive)]), min)
    }
    if (!is.null(lt)) {
      dateLastLight <- combineDates(c(priorDate(priorDates, fishID, id, "date_last_light"),
                                      udates[whichLast(dailyNaLight < naPctMax)],
                                      udates[whichLast(dailyMinLight > lightDailyMinAlive)]), min)
    }

    #### everything after a channel's last good date is dead ####
    if (!is.null(dep))  kDepth[which(d > dateLastDepth)] <- TRUE
    if (!is.null(lt))   kLight[which(d > dateLastLight)] <- TRUE
    if (!is.null(it))   kInt[which(d > dateLastInt)] <- TRUE
    if (!is.null(et)) {
      kExt[which(d > dateLastExt)] <- TRUE
      # on the last working day itself, drop only the readings that are dead codes
      kExt[which(d == dateLastExt & et %in% extTempDeadValues)] <- TRUE
    }

    #### good deployment window: first real dive to last surviving channel ####
    dateLastAll <- combineDates(c(dateLastDepth, dateLastExt, dateLastInt, dateLastLight), max)
    if (!is.na(dateLastAll) && !is.null(dep)) {
      if (is.na(dateFirstDepth)) {
        # no day ever exceeded depthDailyMaxStart: the original's interval crop
        # silently emptied the animal
        outsideI <- seq_along(rows)
      } else {
        outsideI <- which(d < dateFirstDepth | d > dateLastAll)
      }
      outside[rows[outsideI]] <- TRUE
      kDepth[outsideI] <- TRUE
      kInt[outsideI] <- TRUE
      kExt[outsideI] <- TRUE
      kLight[outsideI] <- TRUE
    }

    deadDepth[rows] <- kDepth
    deadInt[rows]   <- kInt
    deadExt[rows]   <- kExt
    deadLight[rows] <- kLight
    dateFirstDepthOut[rows] <- dateFirstDepth
    dateLastDepthOut[rows]  <- dateLastDepth
    dateLastIntOut[rows]    <- dateLastInt
    dateLastExtOut[rows]    <- dateLastExt
    dateLastLightOut[rows]  <- dateLastLight
  }

  if (!is.null(depth)) {
    df[["DepthDead"]] <- deadDepth
    df[["DepthDateFirst"]] <- dateFirstDepthOut
    df[["DepthDateLast"]] <- dateLastDepthOut
    if (maskValues) df[[depth]][deadDepth] <- NA
  }
  if (!is.null(intTemp)) {
    df[["IntTempDead"]] <- deadInt
    df[["IntTempDateLast"]] <- dateLastIntOut
    if (maskValues) df[[intTemp]][deadInt] <- NA
  }
  if (!is.null(extTemp)) {
    df[["ExtTempDead"]] <- deadExt
    df[["ExtTempDateLast"]] <- dateLastExtOut
    if (maskValues) df[[extTemp]][deadExt] <- NA
  }
  if (!is.null(light)) {
    df[["LightDead"]] <- deadLight
    df[["LightDateLast"]] <- dateLastLightOut
    if (maskValues) df[[light]][deadLight] <- NA
  }
  df[["OutsideGoodWindow"]] <- outside
  df
}


#' Summarise a vector by day
#'
#' @param x Numeric vector.
#' @param grp Factor of day labels, levels in ascending date order.
#' @param FUN Summary function returning a length-1 numeric.
#' @param finiteOnly Logical, convert non-finite results (the `Inf` / `-Inf` /
#'   `NaN` that `min`, `max`, and `mean` return for an all-missing day) to `NA`,
#'   as the original did with its `is.na(x) <- is.infinite(x)` sweep. `FALSE`
#'   keeps them, which the external-temperature test relies on.
#'
#' @return Named numeric vector, one element per level of `grp`.
#' @keywords internal
dayStat <- function(x, grp, FUN, finiteOnly = TRUE) {
  out <- vapply(split(x, grp), function(v) suppressWarnings(as.numeric(FUN(v))), numeric(1))
  if (finiteOnly) out[!is.finite(out)] <- NA_real_
  out
}


#' First / last `TRUE`, ignoring `NA`
#'
#' @param x Logical vector.
#' @return Integer index, or `NA_integer_` if there is no `TRUE`.
#' @keywords internal
whichFirst <- function(x) {
  i <- which(x)
  if (length(i)) i[1] else NA_integer_
}

#' @rdname whichFirst
#' @keywords internal
whichLast <- function(x) {
  i <- which(x)
  if (length(i)) i[length(i)] else NA_integer_
}


#' Reduce a set of candidate dates, ignoring `NA`
#'
#' @param dates Vector of `Date`s, possibly all `NA`.
#' @param fun `min` or `max`.
#'
#' @return A length-1 `Date`, `NA` if every candidate was `NA`. The original
#'   returned `Inf` / `-Inf` here, which behaves identically in every downstream
#'   comparison but prints alarmingly.
#' @keywords internal
combineDates <- function(dates, fun = min) {
  dates <- dates[!is.na(dates)]
  if (!length(dates)) return(as.Date(NA))
  fun(dates)
}


#' Look up an externally curated last-good date for one animal
#'
#' @param priorDates Data frame or `NULL`.
#' @param fishID Character, name of the identifier column in `priorDates`.
#' @param id The animal's identifier value.
#' @param column Character, name of the date column to read.
#'
#' @return A length-1 `Date`, `NA` if unavailable. Several rows for one animal
#'   are reduced with `min()`, as in the original.
#' @keywords internal
priorDate <- function(priorDates, fishID, id, column) {
  if (is.null(priorDates) || is.null(fishID)) return(as.Date(NA))
  if (!all(c(fishID, column) %in% names(priorDates))) return(as.Date(NA))
  v <- priorDates[[column]][which(priorDates[[fishID]] == id)]
  if (!length(v)) return(as.Date(NA))
  combineDates(as.Date(v), min)
}
