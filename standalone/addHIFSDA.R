#' Detect specific dynamic action (SDA) feeding events in a visceral temperature record
#'
#' Standalone extraction of the SDA-detection machinery of
#' `Blocklab-work/HIF_SDA_process.R` (pipeline step 19). When a tuna eats, the
#' heat increment of feeding (HIF) raises its visceral temperature above the
#' resting baseline for hours, so a sustained rise in internal temperature is a
#' detectable feeding event. The original found those events by differencing
#' internal temperature to a rate of change, smoothing it with a 30-minute
#' trailing mean, run-length-encoding "the smoothed rate is positive", keeping
#' runs at least two hours long, and then taking the highest internal
#' temperature between each event's start and the next event's start as that
#' event's SDA peak. This function does the same and labels the rows of each
#' event.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the `loadlistcompare` savelist/difflist block, the `doMC` cluster and its
#' `log.txt` `cat()` calls, the per-file loop, the `AllDailies` data.table
#' update-by-reference join, the `read.csv()` of the external HIF product, the
#' progress bars, beeps, package loading/unloading) has been stripped: this
#' takes a data frame in and returns the same data frame with the new columns
#' appended.
#'
#' @param df Data frame with one row per tag sample, in time order within each
#'   animal.
#' @param fishID Character, name of the individual-animal identifier column.
#'   Events never span two animals. Default `"fishID"`.
#' @param dateTime Character, name of the timestamp column (`POSIXct`). Default
#'   `"DateTimeUTCmin5"`.
#' @param date Character, name of the date column (`Date`), used for the
#'   tagging-stress exclusion and the minimum-record-length test. Default
#'   `"Date"`.
#' @param intTemp Character, name of the internal (visceral) temperature column,
#'   degrees C. Default `"IntTemp.C."`.
#' @param rollMins Numeric, width in minutes of the trailing rolling mean
#'   applied to the internal-temperature rate of change before run-length
#'   encoding, to remove per-sample jitter. Default `30` (the original's
#'   `rollmins`, chosen after trying various).
#' @param minSdaMins Numeric, minimum unbroken duration in minutes of positive
#'   smoothed internal-temperature velocity for a run to count as an SDA event.
#'   Default `120` (the original's `posItempRLEmins`).
#' @param skipFirstDays Numeric, number of days at the start of each animal's
#'   record to exclude, on the grounds that post-tagging stress makes the
#'   temperature trace unrepresentative. Default `6`. Rows in that window are
#'   left `NA` for every output column rather than deleted, so the row count is
#'   unchanged. Set to `0` to use the whole record.
#' @param minDays Numeric, minimum number of distinct dates an animal must have
#'   before it is processed at all. Default `7`, i.e. at least one usable day
#'   after `skipFirstDays`.
#' @param pollingMins Numeric, the record's sampling interval in minutes, used
#'   to convert `rollMins` and `minSdaMins` into row counts and run lengths into
#'   durations. `NULL` (default) estimates it per animal as the median gap
#'   between samples. Ignored when `legacyRollWindow = TRUE`.
#' @param tz Character, time zone for the returned `SdaStartTime` and
#'   `SdaPeakItempTime`. `NULL` (default) inherits the time zone of `dateTime`.
#'   The original hard-coded `"America/New_York"`.
#' @param legacyRollWindow Logical. The original sized its rolling window by
#'   counting how many rows fell in the first `rollMins` of the record. `TRUE`
#'   reproduces that; `FALSE` (default) derives it from `pollingMins`. See
#'   Details.
#' @param legacyPeakNA Logical. The original took each event's peak internal
#'   temperature with `max()` and no `na.rm`, so a single missing sample
#'   anywhere between one event's start and the next returned `NA`. `TRUE`
#'   reproduces that; `FALSE` (default) uses `na.rm = TRUE`. See Details.
#' @param verbose Logical, report animals skipped for want of internal
#'   temperature, record length, or detected events. Default `FALSE`.
#'
#' @return `df` with eight extra columns. Three describe every row of the
#'   record:
#'   \describe{
#'     \item{`ITempVelo`}{Rate of change of internal temperature, degrees C per
#'       minute, aligned to the end of each interval so the value on row `i` is
#'       the change between rows `i - 1` and `i`.}
#'     \item{`ITempVeloSm`}{`ITempVelo` under a trailing `rollMins` rolling mean.
#'       `NA` for the first window of each animal, and for any window containing
#'       a missing value.}
#'     \item{`HrMeanITempVeloSm`}{Mean `ITempVeloSm` over the clock hour the row
#'       falls in; `NaN` for an hour with no smoothed values. Consumed by
#'       [addSDAMetrics()] as its "internal temperature is still rising" test.}
#'   }
#'   Five are filled on the rows belonging to a detected event and `NA`
#'   everywhere else:
#'   \describe{
#'     \item{`SdaID`}{Integer, events numbered in order of occurrence across the
#'       whole data frame. `!is.na(SdaID)` is the "this row is inside an SDA
#'       heating phase" flag.}
#'     \item{`SdaStartTime`}{`POSIXct`, time of the first sample of the event.}
#'     \item{`SdaDurMins`}{Duration of the positive-velocity run, minutes. The
#'       original called this `durMins`.}
#'     \item{`SdaPeakItemp`}{Highest internal temperature between this event's
#'       start and the next event's start (or the end of the record), degrees C.}
#'     \item{`SdaPeakItempTime`}{`POSIXct`, when that peak occurred.}
#'   }
#'   Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `fishID`, `dateTime`, `date`, `intTemp`.
#'
#' @section Produced columns:
#' `ITempVelo`, `ITempVeloSm`, `HrMeanITempVeloSm`, `SdaID`, `SdaStartTime`,
#' `SdaDurMins`, `SdaPeakItemp`, `SdaPeakItempTime`.
#'
#' @section External data required:
#' None. Note however that the six *HIF* columns listed for this pipeline step
#' in `script_order.R` are not computed here and never were: `total_hif_area`
#' (degrees C hours), `mean_hif_duration` (hours, runs over multiple days),
#' `mean_max_thermal_increment_during_hif` (degrees C above resting),
#' `mean_thermal_excess` (daily, degrees C above resting), `centered_sst`
#' (tag ambient water temperature between 20:00 and 04:00 in the top 3 m,
#' centred on 18 C), and `centered_light` (tag ambient light over the same
#' window, divided by 100 and centred on 3.1). Those are the output of a
#' separate Bayesian HIF-to-kcal model (`hif-pbft2`, B. Whitlock), which the
#' original read from `HIF_all_joined.csv` and left-joined onto the daily table
#' by `id` and `Date`. That join is file plumbing, so it is not reproduced; join
#' the product yourself if you have it.
#'
#' The model itself is a JAGS fit (`HIFdiffmodel.txt`, monitoring `x_temp`,
#' `pred_hif`, and `pred_hif_obs`) run from `Convert_HIF_area_to_kcals.R` in
#' Whitlock's `hif-pbft2` repository, originally built for Pacific bluefin; the
#' original pipeline kept it under
#' `Blocklab/Code/HIF Kcal BWhitlock/hif-pbft2_Gitlab/kcal/`. Neither the model
#' nor its inputs are in this repository or in the Blocklab code dump, so those
#' six columns cannot be regenerated from anything here. `HIF_all_joined.csv`
#' was itself assembled by hand from `HIF_test_with_headers.txt` and
#' `dates_test_with_headers.txt`, joined on `tag_run`, with dates assigned by
#' sequence.
#'
#' @details Rows must be in time order within each animal. Run-length encoding,
#'   the trailing smoother, the hourly means, and the peak search all assume it,
#'   and the peak search additionally exploits it to resolve each event's search
#'   window by row index instead of re-scanning the record once per event, which
#'   is what made the original slow enough to need a cluster.
#'
#'   Missing internal temperatures break a run twice over: `NA > 0` is `NA` and
#'   [rle()] treats every `NA` as unequal to its neighbours, so each one ends the
#'   current run and forms a run of its own, and the trailing smoother
#'   propagates one missing sample across a whole window. That is the original's
#'   behaviour and it is conservative, which is what you want here.
#'
#'   An animal is skipped entirely if it has no internal temperature at all
#'   (a PAT tag rather than an archival tag), if it has fewer than `minDays`
#'   distinct dates, or if no run qualifies.
#'
#'   Detection lags the true onset of feeding. The smoother is trailing rather
#'   than centred, so a run of positive smoothed velocity cannot begin until
#'   `rollMins` after the temperature actually started to rise; the original
#'   compensated downstream by opening [addSDAMetrics()]'s foraging window
#'   `minsBefore` = 30 minutes before `SdaStartTime`. That choice is preserved
#'   rather than re-centred, because the published thresholds were tuned against
#'   it.
#'
#' @section Corrected behaviour:
#' Two genuine bugs are fixed by default.
#'
#' `legacyRollWindow` covers the window sizing. The original counted the rows
#' falling in the first `rollMins` of the record and used that count, minus one,
#' both as the smoother width and, divided by `rollMins`, as its rows-per-minute
#' conversion for durations and for the `minSdaMins` threshold. On a clean
#' 2-minutely record that is exactly right, but the first half hour is the worst
#' possible sample: it is immediately post-deployment, and on a duty-cycled or
#' gappy tag it can hold one row, which gives a smoother width of zero and an
#' error, or a handful, which silently inflates every reported duration.
#' `FALSE` (default) takes the sampling interval from `pollingMins`, defaulting
#' to the median gap across the animal's whole record. `TRUE` restores the
#' original.
#'
#' `legacyPeakNA` covers the peak temperature. The original wrote
#' `max(looptmp$IntTemp.C.)` with no `na.rm`, while the very next line took the
#' peak's timestamp with `which.max()`, which does drop `NA`. So a single
#' missing internal temperature anywhere in a window that can span days returned
#' `SdaPeakItemp = NA` alongside a perfectly good `SdaPeakItempTime`, and the
#' `NaN`/`Inf` scrubbing applied immediately afterwards only makes sense if
#' `na.rm = TRUE` was meant. `FALSE` (default) uses `na.rm = TRUE`; `TRUE`
#' restores the original. Under both settings an all-missing window returns `NA`
#' rather than the `-Inf` and warning that `max(na.rm = TRUE)` would give.
#'
#' Two further faults are simply repaired, with no argument, because the
#' original's behaviour was an error rather than a result. Its guard against a
#' record that run-length-encodes to a single run skipped the work but not the
#' `select(SdaStartTime, durMins)` that followed, so such an animal aborted the
#' whole run; here it is skipped. And an event whose window held only missing
#' temperatures hit `which.max()` returning `integer(0)` and failed on
#' "replacement has length zero"; here it yields `NA`.
#'
#' Not carried over: the original also computed hourly means of `ITempVelo` and
#' of raw internal temperature (`HrMeanITempVelo`, `HrMeanITemp`) and never used
#' them.
#'
#' @examples
#' \dontrun{
#' record <- addHIFSDA(record)
#'
#' # one row per detected event
#' events <- unique(record[!is.na(record$SdaID),
#'                         c("fishID", "SdaID", "SdaStartTime", "SdaDurMins",
#'                           "SdaPeakItemp", "SdaPeakItempTime")])
#' hist(events$SdaDurMins / 60)   # SDA heating phases, hours
#'
#' # a 30-second archival record, with the original's window sizing
#' record <- addHIFSDA(record, pollingMins = 0.5)
#' record <- addHIFSDA(record, legacyRollWindow = TRUE, legacyPeakNA = TRUE)
#'
#' # the full step 19 chain
#' record <- addHIFSDA(record) |> addSDAMetrics()
#' }
#'
#' @seealso `Blocklab-work/HIF_SDA_process.R` for the original pipeline version;
#'   [addSDAMetrics()] for the per-event foraging and depth statistics that
#'   consume these columns; [addTbMin()] for the resting-temperature baseline
#'   block of the same script; [addUDive()] for the same run-length-encoding
#'   approach applied to the depth record.
#' @export
addHIFSDA <- function(df,
                      fishID = "fishID",
                      dateTime = "DateTimeUTCmin5",
                      date = "Date",
                      intTemp = "IntTemp.C.",
                      rollMins = 30,
                      minSdaMins = 120,
                      skipFirstDays = 6,
                      minDays = 7,
                      pollingMins = NULL,
                      tz = NULL,
                      legacyRollWindow = FALSE,
                      legacyPeakNA = FALSE,
                      verbose = FALSE) {

  fnName <- "addHIFSDA"
  checkCols(df, c(fishID = fishID, dateTime = dateTime, date = date,
                  intTemp = intTemp), fnName)
  needPkgs(c("lubridate", "RcppRoll"), fnName)

  outCols <- c("ITempVelo", "ITempVeloSm", "HrMeanITempVeloSm", "SdaID",
               "SdaStartTime", "SdaDurMins", "SdaPeakItemp", "SdaPeakItempTime")
  warnOverwrite(df, outCols, fnName)

  n <- nrow(df)
  ids <- df[[fishID]]
  times <- df[[dateTime]]
  itemps <- as.numeric(df[[intTemp]])
  dates <- df[[date]]
  if (!inherits(dates, "Date")) dates <- as.Date(dates)
  if (is.null(tz)) {
    tz <- attr(times, "tzone")
    if (is.null(tz) || !nzchar(tz[1L])) tz <- ""
  }

  itv <- rep(NA_real_, n)
  itvSm <- rep(NA_real_, n)
  hrItvSm <- rep(NA_real_, n)
  sdaID <- rep(NA_integer_, n)
  sdaStart <- rep(NA_real_, n)      # numeric seconds; re-typed to POSIXct at the end
  sdaDur <- rep(NA_real_, n)
  sdaPeak <- rep(NA_real_, n)
  sdaPeakTime <- rep(NA_real_, n)
  eventCount <- 0L

  for (id in unique(ids)) {

    allRows <- which(ids == id)
    if (!length(allRows)) next

    if (all(is.na(itemps[allRows]))) {
      # a PAT tag rather than an archival tag: nothing to detect
      if (verbose) message(fnName, ": ", id, " has no internal temperature data.")
      next
    }
    if (length(unique(dates[allRows])) < minDays) {
      if (verbose) message(fnName, ": ", id, " has fewer than ", minDays, " days.")
      next
    }

    # tagging-stress exclusion, on the first row's date as the original had it
    rows <- allRows[dates[allRows] >= (dates[allRows][1L] + skipFirstDays)]
    m <- length(rows)
    if (m < 2L) next

    t <- times[rows]
    ti <- itemps[rows]

    gapMins <- as.numeric(difftime(t[-1L], t[-m], units = "mins"))
    v <- c(NA_real_, diff(ti) / gapMins)
    itv[rows] <- v

    if (legacyRollWindow) {
      # rows falling in the first rollMins of the record, less one
      roll <- sum(as.numeric(difftime(t, t[1L], units = "mins")) <= rollMins,
                  na.rm = TRUE) - 1L
      rowsPerMin <- roll / rollMins
    } else {
      poll <- pollingMins
      if (is.null(poll)) poll <- stats::median(gapMins, na.rm = TRUE)
      if (is.na(poll) || poll <= 0) next
      rowsPerMin <- 1 / poll
      roll <- max(1L, as.integer(round(rollMins * rowsPerMin)))
    }
    if (is.na(roll) || roll < 1L || roll > m || !is.finite(rowsPerMin) ||
        rowsPerMin <= 0) {
      if (verbose) {
        message(fnName, ": ", id, " gives an unusable smoothing window (",
                roll, " rows); skipped.")
      }
      next
    }

    vs <- as.numeric(RcppRoll::roll_meanr(v, n = roll))
    itvSm[rows] <- vs

    # hourly means, by contiguous run of equal hour: times are in order
    hourKey <- as.numeric(lubridate::floor_date(t, unit = "hour"))
    grp <- cumsum(c(TRUE, diff(hourKey) != 0))
    hrMeans <- vapply(split(vs, grp), function(z) mean(z, na.rm = TRUE),
                      numeric(1))
    hrItvSm[rows] <- hrMeans[grp]

    runs <- rle(vs > 0)
    # the original's guard against a record encoding to a single run
    if (length(runs$lengths) < 2L) next

    lastRow <- cumsum(runs$lengths)
    firstRow <- lastRow - runs$lengths + 1L
    # all(lengths >= threshold, values): an NA run is always length 1, so fails
    keep <- which(!is.na(runs$values) & runs$values &
                    runs$lengths >= (rowsPerMin * minSdaMins))
    if (!length(keep)) {
      if (verbose) message(fnName, ": no SDAs found for ", id, ".")
      next
    }

    startRow <- firstRow[keep]
    startTime <- t[startRow]
    durMins <- runs$lengths[keep] / rowsPerMin
    # peak search runs from each event's start to the next event's start,
    # inclusive at both ends, and to the end of the record for the last event
    endRow <- c(startRow[-1L], m)
    nextFeed <- t[endRow]

    for (k in seq_along(startRow)) {

      pk <- NA_real_
      pkTime <- NA_real_
      # skip the peak search on reversed timestamps, as the original did
      if (isTRUE(startTime[k] < nextFeed[k])) {
        w <- ti[startRow[k]:endRow[k]]
        if (!all(is.na(w))) {
          pk <- if (legacyPeakNA) max(w) else max(w, na.rm = TRUE)
          if (is.nan(pk) || (!is.na(pk) && is.infinite(pk))) pk <- NA_real_
          pkTime <- as.numeric(t[startRow[k] + which.max(w) - 1L])
        }
      }

      eventCount <- eventCount + 1L
      eventRows <- rows[firstRow[keep[k]]:lastRow[keep[k]]]
      sdaID[eventRows] <- eventCount
      sdaStart[eventRows] <- as.numeric(startTime[k])
      sdaDur[eventRows] <- durMins[k]
      sdaPeak[eventRows] <- pk
      sdaPeakTime[eventRows] <- pkTime
    }
  }

  df[["ITempVelo"]] <- itv
  df[["ITempVeloSm"]] <- itvSm
  df[["HrMeanITempVeloSm"]] <- hrItvSm
  df[["SdaID"]] <- sdaID
  df[["SdaStartTime"]] <- as.POSIXct(sdaStart, origin = "1970-01-01", tz = tz)
  df[["SdaDurMins"]] <- sdaDur
  df[["SdaPeakItemp"]] <- sdaPeak
  df[["SdaPeakItempTime"]] <- as.POSIXct(sdaPeakTime, origin = "1970-01-01",
                                         tz = tz)
  df
}
