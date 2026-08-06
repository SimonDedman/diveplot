#' Summarise the foraging behaviour that preceded each SDA event, and each day
#'
#' Standalone extraction of the "SDA areas metrics" and "Multiple SDAs per day"
#' blocks of `Blocklab-work/HIF_SDA_process.R` (pipeline step 19). Given the
#' events detected by [addHIFSDA()], it describes what the animal was doing
#' while it fed: for each event it opens a window from `minsBefore` minutes
#' before the event started to the moment of peak visceral temperature, keeps
#' only the hours in which internal temperature was still rising, and over those
#' rows counts surface and thermocline descents, and summarises vertical
#' velocity, duration, depth, and a depth histogram. It then aggregates the
#' events of each animal-day, since a day can hold several meals.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the `loadlistcompare` savelist/difflist block, the `doMC` cluster and its
#' `log.txt` `cat()` calls, the per-file loop, the second pass that merged each
#' fish's saved event table into `AllDailies` by reference, the abandoned
#' `lapply` and non-equi-join experiments left in comments, the progress bars,
#' beeps, package loading/unloading) has been stripped: this takes a data frame
#' in and returns the same data frame with the new columns appended.
#'
#' @param df Data frame with one row per tag sample, in time order within each
#'   animal, already passed through [addHIFSDA()].
#' @param fishID Character, name of the individual-animal identifier column.
#'   Default `"fishID"`.
#' @param dateTime Character, name of the timestamp column (`POSIXct`). Default
#'   `"DateTimeUTCmin5"`.
#' @param date Character, name of the date column (`Date`), used to broadcast
#'   the daily columns back onto rows. Default `"Date"`.
#' @param depth Character, name of the animal's depth column, metres
#'   positive-down. Default `"Depth.m."`.
#' @param vertVelo Character, name of the vertical velocity column, metres per
#'   minute, signed, as produced by [addVelocities()]. The original recomputed
#'   it; here it is taken as an input. Default `"VertVelo"`.
#' @param ild Character, name of the isothermal layer depth (mixed layer depth)
#'   column, metres, as supplied 6-hourly by the geolocation product. Pass
#'   `NULL`, or leave a column of all `NA`, to skip `SdaNDivesILD`. Default
#'   `"ild_depth_gl"`.
#' @param sdaID,sdaStartTime,sdaPeakItempTime Character, names of the event
#'   columns produced by [addHIFSDA()]. Defaults `"SdaID"`, `"SdaStartTime"`,
#'   `"SdaPeakItempTime"`.
#' @param hrMeanITempVeloSm Character, name of the hourly mean smoothed
#'   internal-temperature velocity column produced by [addHIFSDA()]. Default
#'   `"HrMeanITempVeloSm"`.
#' @param sdaPeakItemp,sdaDurMins Character, names of the two further
#'   [addHIFSDA()] columns that are aggregated to the day. Required only when
#'   `daily = TRUE`; pass `NULL` to drop the corresponding daily column.
#'   Defaults `"SdaPeakItemp"`, `"SdaDurMins"`.
#' @param minsBefore Numeric, how many minutes before the event's start time to
#'   open the foraging window, on the grounds that the animal was already
#'   hunting before its temperature began to rise. Default `30`.
#' @param minHrITempVeloSm Numeric, the hourly mean smoothed
#'   internal-temperature velocity above which an hour counts as still heating
#'   and so is kept in the window; "more than a negligible amount" in the
#'   original. Default `0.001` degrees C per minute.
#' @param surfaceDepth Numeric, the depth in metres a descent must cross to
#'   count as a dive from the surface. Default `3`.
#' @param depthBreaks Numeric vector of the interior cut points of the depth
#'   histogram, metres, in increasing order. Default
#'   `c(2, 5, 10, 25, 50, 100, 250, 500)`, "Sammy's bins", which give the
#'   original's nine columns `SdaDepBinU2` through `SdaDepBinO500`. Output
#'   column names are built from the values, so a different set renames them.
#' @param daily Logical, also append the per-animal-day aggregate of the events
#'   starting that day. Default `TRUE`.
#' @param legacySurfaceDiveGate Logical. The original counted surface descents
#'   inside the `if (!all(is.na(ild_depth_gl)))` branch, though they do not
#'   depend on the isothermal layer at all, so an animal with no geolocation
#'   product scored zero dives. `TRUE` reproduces that; `FALSE` (default) counts
#'   them regardless. See Details.
#' @param legacyNaWindow Logical. The original selected its foraging window with
#'   `[` on a condition that could be `NA`, which admits a row of `NA`s rather
#'   than dropping the row, and so returned `NA` for `SdaForageDur`. `TRUE`
#'   reproduces that; `FALSE` (default) drops those rows. See Details.
#' @param legacyDepthBins Logical. The original built its interior depth bins
#'   with `dplyr::between()`, which is closed at both ends, so a sample at
#'   exactly a cut point was counted in two bins. `TRUE` reproduces that;
#'   `FALSE` (default) uses half-open bins. See Details.
#'
#' @return `df` with the following extra columns. Two describe every row of the
#'   record, and are `TRUE` or `NA`, never `FALSE`, as in the original:
#'   \describe{
#'     \item{`surface_dive_cnt_sd`}{`TRUE` where the animal was above
#'       `surfaceDepth` and the next sample was below it, i.e. the start of a
#'       dive from the surface.}
#'     \item{`ild_dive_cnt_desc_sd`}{`TRUE` for the same crossing of the
#'       isothermal layer depth. The `_sd` suffix is the original's, marking
#'       these as computed here rather than supplied by the geolocation product
#'       as `ild_dive_cnt_desc_gl`.}
#'   }
#'   Fifteen are filled on the rows of each detected event and `NA` elsewhere:
#'   \describe{
#'     \item{`SdaNDives`}{Number of descents through `surfaceDepth` in the
#'       window.}
#'     \item{`SdaNDivesILD`}{Number of descents through the isothermal layer
#'       depth in the window.}
#'     \item{`SdaMeanVV`}{Mean absolute vertical velocity in the window, m/min.}
#'     \item{`SdaForageDur`}{Time from the first to the last row of the window,
#'       minutes. Not the same as the window's nominal width, because
#'       non-heating hours are cut out of the middle.}
#'     \item{`SdaMeanDep`}{Mean depth in the window, m.}
#'     \item{`SdaForageDep`}{Midpoint of `SdaMeanDep` and the window's maximum
#'       depth, m, taken as the depth of the prey layer being worked.}
#'     \item{`SdaDepBinU2` ... `SdaDepBinO500`}{Nine counts of samples per depth
#'       bin. Counts of samples, not of time: divide by the sampling rate for
#'       minutes.}
#'   }
#'   When `daily = TRUE`, seventeen more repeat on every row of an animal-day on
#'   which at least one event started, and are `NA` on days with none:
#'   `SdaNDivesDay`, `SdaNDivesILDDay`, `SdaForageDurDay`, and `SdaDurMinsDay`
#'   are sums over that day's events; `SdaMeanVVDay`, `SdaMeanDepDay`,
#'   `SdaForageDepDay`, and the nine `...Day` depth bins are means;
#'   `SdaPeakItempDay` is the maximum. Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `fishID`, `dateTime`, `date`, `depth`, `vertVelo`, `sdaID`, `sdaStartTime`,
#' `sdaPeakItempTime`, `hrMeanITempVeloSm`; `ild` unless `NULL`;
#' `sdaPeakItemp` and `sdaDurMins` when `daily = TRUE`.
#'
#' @section Produced columns:
#' `surface_dive_cnt_sd`, `ild_dive_cnt_desc_sd`, `SdaNDives`, `SdaNDivesILD`,
#' `SdaMeanVV`, `SdaForageDur`, `SdaMeanDep`, `SdaForageDep`, `SdaDepBinU2`,
#' `SdaDepBin2_5`, `SdaDepBin5_10`, `SdaDepBin10_25`, `SdaDepBin25_50`,
#' `SdaDepBin50_100`, `SdaDepBin100_250`, `SdaDepBin250_500`, `SdaDepBinO500`,
#' and, when `daily = TRUE`, the same with a `Day` suffix plus
#' `SdaPeakItempDay` and `SdaDurMinsDay`.
#'
#' @details Requires [addHIFSDA()] for the event columns, [addVelocities()] for
#'   `vertVelo`, and the geolocation / isothermal layer depth append (the
#'   pipeline's `6_GL_ILD_append` stage) for `ild`. Rows must be in time order
#'   within each animal: the window lookup is a binary search on the timestamps
#'   and the descent tests compare each row with the next.
#'
#'   The 6-hourly isothermal layer depths are carried forward and then backward
#'   over the leading run of `NA`s before the descent test, as the original did
#'   with `imputeTS::na_locf()`; the input column is not modified.
#'
#'   The window is not contiguous. It runs from `minsBefore` before the event
#'   start to the peak, but every hour whose mean smoothed internal-temperature
#'   velocity is at or below `minHrITempVeloSm` is dropped out of the middle of
#'   it, so a long digestion punctuated by cooling contributes only its heating
#'   hours. `SdaForageDur` therefore measures first row to last row of what
#'   survives, and an event with no surviving rows, or whose peak time is
#'   missing, returns zero counts and `NA` statistics, matching the original.
#'
#'   Rows in the first `skipFirstDays` of a record are excluded implicitly
#'   rather than explicitly. [addHIFSDA()] leaves `HrMeanITempVeloSm` as `NA`
#'   there, so those rows fail the heating test and never enter a window, which
#'   reproduces the original's behaviour of having deleted them outright.
#'
#'   The daily aggregation keys on the date each event *started*, so an event
#'   that runs past midnight is credited entirely to the day it began, exactly
#'   as the original's `floor_date(SdaStartTime, "days")` join key did. Note the
#'   asymmetry the original chose deliberately: dive counts and durations are
#'   summed across the day's events, but the depth-bin counts are averaged, so
#'   `SdaDepBinU2Day` is a per-event mean while `SdaNDivesDay` is a total. A day
#'   whose events all have missing values gives `0` for the summed columns
#'   (`sum(na.rm = TRUE)` of nothing), `NaN` for the averaged ones, and `-Inf`
#'   for `SdaPeakItempDay`, all as in the original, though without its warnings.
#'
#'   Not carried over: the original's `SdaDepBins` list column, holding all nine
#'   bin counts in one cell, and the `SdaStartTime` and `SdaPeakItempTime` list
#'   columns of one element per event per day. A list column broadcast onto
#'   every row of a 2-minutely record stores the same short vector 720 times a
#'   day for no gain, and the row-level columns carry strictly more information.
#'   Rebuild the first, if an archived daily table needs it, with
#'   `asplit(as.matrix(df[, grep("^SdaDepBin.*[^y]$", names(df))]), 1)`.
#'
#' @section Corrected behaviour:
#' Three genuine bugs are fixed by default.
#'
#' `legacySurfaceDiveGate`. Both descent counters were computed inside
#' `if (!all(is.na(df_i$ild_depth_gl)))`, a guard that exists only because
#' `na_locf()` errors on an all-`NA` vector. The surface counter uses a fixed
#' 3 m threshold and has nothing to do with the isothermal layer, so any animal
#' lacking the geolocation product silently scored `SdaNDives = 0` rather than
#' its real dive count. `FALSE` (default) counts surface descents whatever the
#' state of `ild`; `TRUE` restores the gate.
#'
#' `legacyNaWindow`. The window was selected with
#' `df_i[(within interval) & df_i$HrMeanITempVeloSm > 0.001, ]`. Where the
#' hourly velocity is `NaN`, which it is for any hour holding no smoothed
#' values, the condition is `NA`, and subsetting a data frame with an `NA`
#' inserts a row of `NA`s instead of dropping the row. Counts and means survive
#' that unharmed, because they go through `which()` or `na.rm = TRUE`, but
#' `SdaForageDur` is `difftime(last, first)` of the timestamps, so an event
#' whose window begins or ends on such a row reported `NA` duration. `FALSE`
#' (default) drops rows of unknown heating state; `TRUE` restores them.
#'
#' `legacyDepthBins`. The interior bins used `between(Depth.m., 2, 5)`,
#' `between(Depth.m., 5, 10)` and so on, and `between()` is closed at both ends,
#' so a sample at exactly 5, 10, 25, 50, 100, 250, or 500 m was counted in two
#' adjacent bins and the nine counts summed to more than the window's sample
#' count. Tags quantise depth, so exact hits on round cut points are common.
#' `FALSE` (default) makes the interior bins half-open, `[lo, hi)`, and the last
#' bin `>= 500` so that no sample is lost either; `TRUE` restores the overlap,
#' including its original `> 500` top bin, which drops a sample at exactly
#' 500 m out of the histogram.
#'
#' @examples
#' \dontrun{
#' record <- addHIFSDA(record) |> addSDAMetrics()
#'
#' # one row per event
#' events <- unique(record[!is.na(record$SdaID),
#'                         c("fishID", "SdaID", "SdaNDives", "SdaMeanVV",
#'                           "SdaForageDur", "SdaForageDep")])
#' plot(events$SdaForageDur, events$SdaNDives)
#'
#' # the daily table the original saved, one row per animal-day
#' daily <- unique(record[!is.na(record$SdaNDivesDay),
#'                        c("fishID", "Date", "SdaNDivesDay", "SdaMeanVVDay",
#'                          "SdaForageDurDay", "SdaPeakItempDay")])
#'
#' # exactly as published
#' record <- addSDAMetrics(record, legacySurfaceDiveGate = TRUE,
#'                         legacyNaWindow = TRUE, legacyDepthBins = TRUE)
#' }
#'
#' @seealso `Blocklab-work/HIF_SDA_process.R` for the original pipeline version;
#'   [addHIFSDA()] for the event detection this consumes; [addTbMin()] for the
#'   resting-temperature baseline block of the same script; [addVelocities()]
#'   for `vertVelo`; [addForageDive()] for the hourly oscillation-dive
#'   classification, whose `ForageDepth` is the same mean-to-maximum midpoint
#'   as `SdaForageDep`.
#' @export
addSDAMetrics <- function(df,
                          fishID = "fishID",
                          dateTime = "DateTimeUTCmin5",
                          date = "Date",
                          depth = "Depth.m.",
                          vertVelo = "VertVelo",
                          ild = "ild_depth_gl",
                          sdaID = "SdaID",
                          sdaStartTime = "SdaStartTime",
                          sdaPeakItempTime = "SdaPeakItempTime",
                          hrMeanITempVeloSm = "HrMeanITempVeloSm",
                          sdaPeakItemp = "SdaPeakItemp",
                          sdaDurMins = "SdaDurMins",
                          minsBefore = 30,
                          minHrITempVeloSm = 0.001,
                          surfaceDepth = 3,
                          depthBreaks = c(2, 5, 10, 25, 50, 100, 250, 500),
                          daily = TRUE,
                          legacySurfaceDiveGate = FALSE,
                          legacyNaWindow = FALSE,
                          legacyDepthBins = FALSE) {

  fnName <- "addSDAMetrics"
  checkCols(df, c(fishID = fishID, dateTime = dateTime, date = date,
                  depth = depth, vertVelo = vertVelo, ild = ild,
                  sdaID = sdaID, sdaStartTime = sdaStartTime,
                  sdaPeakItempTime = sdaPeakItempTime,
                  hrMeanITempVeloSm = hrMeanITempVeloSm), fnName)
  if (daily) {
    checkCols(df, c(sdaPeakItemp = sdaPeakItemp, sdaDurMins = sdaDurMins),
              fnName)
  }
  needPkgs("zoo", fnName)

  nb <- length(depthBreaks)
  if (nb < 2L || is.unsorted(depthBreaks, strictly = TRUE)) {
    stop(fnName, ": `depthBreaks` must be at least two strictly increasing values.")
  }
  binNames <- c(paste0("SdaDepBinU", depthBreaks[1L]),
                paste0("SdaDepBin", depthBreaks[-nb], "_", depthBreaks[-1L]),
                paste0("SdaDepBinO", depthBreaks[nb]))

  rowCols <- c("surface_dive_cnt_sd", "ild_dive_cnt_desc_sd")
  eventCols <- c("SdaNDives", "SdaNDivesILD", "SdaMeanVV", "SdaForageDur",
                 "SdaMeanDep", "SdaForageDep", binNames)
  dayCols <- if (daily) {
    c(paste0(c("SdaNDives", "SdaNDivesILD", "SdaMeanVV", "SdaForageDur",
               "SdaMeanDep", "SdaForageDep", binNames), "Day"),
      if (!is.null(sdaPeakItemp)) "SdaPeakItempDay",
      if (!is.null(sdaDurMins)) "SdaDurMinsDay")
  } else character(0)
  warnOverwrite(df, c(rowCols, eventCols, dayCols), fnName)

  # sum() of counts summed per day, mean() of everything measured per event:
  # the original's deliberate per-column choice
  daySum <- c("SdaNDives", "SdaNDivesILD", "SdaForageDur")
  # max(na.rm = TRUE) without the warning, preserving the original's -Inf
  maxOrNegInf <- function(x) if (all(is.na(x))) -Inf else max(x, na.rm = TRUE)
  maxOrNA <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
  meanOrNA <- function(x) if (!length(x) || all(is.na(x))) NA_real_ else
    mean(x, na.rm = TRUE)
  firstNonNA <- function(x) {
    w <- which(!is.na(x))
    if (length(w)) x[w[1L]] else x[NA_integer_]
  }

  n <- nrow(df)
  ids <- df[[fishID]]
  timeNum <- as.numeric(df[[dateTime]])
  depths <- as.numeric(df[[depth]])
  velos <- as.numeric(df[[vertVelo]])
  ilds <- if (is.null(ild)) rep(NA_real_, n) else as.numeric(df[[ild]])
  eventIDs <- df[[sdaID]]
  starts <- df[[sdaStartTime]]
  startNum <- as.numeric(starts)
  peakNum <- as.numeric(df[[sdaPeakItempTime]])
  heating <- as.numeric(df[[hrMeanITempVeloSm]])
  peakVals <- if (is.null(sdaPeakItemp)) NULL else as.numeric(df[[sdaPeakItemp]])
  durVals <- if (is.null(sdaDurMins)) NULL else as.numeric(df[[sdaDurMins]])
  dates <- df[[date]]
  if (!inherits(dates, "Date")) dates <- as.Date(dates)
  dateKey <- as.integer(dates)

  # the day an event is credited to is the day it started, in the time zone the
  # timestamps carry, matching the original's floor_date(SdaStartTime, "days")
  tzStart <- attr(starts, "tzone")
  if (is.null(tzStart) || !nzchar(tzStart[1L])) tzStart <- ""
  startDateKey <- if (inherits(starts, "POSIXt")) {
    as.integer(as.Date(starts, tz = tzStart))
  } else as.integer(as.Date(starts))

  surfDesc <- rep(NA, n)
  ildDesc <- rep(NA, n)
  res <- stats::setNames(rep(list(rep(NA_real_, n)), length(eventCols)),
                         eventCols)
  resDay <- stats::setNames(rep(list(rep(NA_real_, n)), length(dayCols)),
                            dayCols)

  for (id in unique(ids)) {

    rows <- which(ids == id)
    m <- length(rows)
    if (m < 2L) next

    tn <- timeNum[rows]
    d <- depths[rows]
    dLead <- c(d[-1L], NA_real_)

    haveIld <- !all(is.na(ilds[rows]))
    if (haveIld) {
      # 6-hourly values carried forward, then backward over the leading NAs
      iv <- zoo::na.locf(ilds[rows], na.rm = FALSE)
      iv <- zoo::na.locf(iv, na.rm = FALSE, fromLast = TRUE)
      ildDesc[rows[which(d < iv & dLead > iv)]] <- TRUE
    }
    # the original nested this inside `if (haveIld)`, though it uses no ILD
    if (haveIld || !legacySurfaceDiveGate) {
      surfDesc[rows[which(d < surfaceDepth & dLead > surfaceDepth)]] <- TRUE
    }

    evRows <- split(seq_len(m), eventIDs[rows])  # drops NA, ascending event order
    if (!length(evRows)) next
    nEv <- length(evRows)

    hv <- heating[rows]
    vv <- velos[rows]
    sd1 <- surfDesc[rows]
    sd2 <- ildDesc[rows]
    ev <- stats::setNames(
      rep(list(rep(NA_real_, nEv)), length(eventCols)), eventCols)
    evDateKey <- rep(NA_integer_, nEv)

    for (k in seq_len(nEv)) {

      these <- evRows[[k]]
      s <- firstNonNA(startNum[rows][these])
      p <- firstNonNA(peakNum[rows][these])
      evDateKey[k] <- firstNonNA(startDateKey[rows][these])

      # window from minsBefore before the start to the peak, both ends
      # inclusive; timestamps are ordered, so this is a binary search
      idx <- integer(0)
      if (!is.na(s) && !is.na(p)) {
        lo <- findInterval(s - (minsBefore * 60) - 1e-3, tn) + 1L
        hi <- findInterval(p, tn)
        if (hi >= lo) idx <- lo:hi
      }

      cond <- hv[idx] > minHrITempVeloSm
      member <- if (legacyNaWindow) (is.na(cond) | cond) else
        (!is.na(cond) & cond)
      inWin <- idx[which(member)]
      # in legacy mode an NA condition contributed a row of NAs, not a real row
      isPhantom <- is.na(cond)[which(member)]
      dataRows <- inWin[!isPhantom]

      ev[["SdaNDives"]][k] <- sum(sd1[dataRows], na.rm = TRUE)
      ev[["SdaNDivesILD"]][k] <- sum(sd2[dataRows], na.rm = TRUE)
      ev[["SdaMeanVV"]][k] <- meanOrNA(abs(vv[dataRows]))
      if (length(inWin)) {
        winTimes <- tn[inWin]
        winTimes[isPhantom] <- NA_real_
        ev[["SdaForageDur"]][k] <-
          (winTimes[length(winTimes)] - winTimes[1L]) / 60
      }
      dw <- d[dataRows]
      meanDep <- meanOrNA(dw)
      ev[["SdaMeanDep"]][k] <- meanDep
      ev[["SdaForageDep"]][k] <- meanOrNA(c(meanDep, maxOrNA(dw)))

      ev[[binNames[1L]]][k] <- sum(dw < depthBreaks[1L], na.rm = TRUE)
      for (b in seq_len(nb - 1L)) {
        ev[[binNames[b + 1L]]][k] <- if (legacyDepthBins) {
          sum(dw >= depthBreaks[b] & dw <= depthBreaks[b + 1L], na.rm = TRUE)
        } else {
          sum(dw >= depthBreaks[b] & dw < depthBreaks[b + 1L], na.rm = TRUE)
        }
      }
      ev[[binNames[nb + 1L]]][k] <- if (legacyDepthBins) {
        sum(dw > depthBreaks[nb], na.rm = TRUE)
      } else {
        sum(dw >= depthBreaks[nb], na.rm = TRUE)
      }
    }

    for (cc in eventCols) {
      for (k in seq_len(nEv)) res[[cc]][rows[evRows[[k]]]] <- ev[[cc]][k]
    }

    if (!daily) next

    byDay <- split(seq_len(nEv), evDateKey)
    if (!length(byDay)) next
    dayKeys <- as.integer(names(byDay))
    hit <- match(dateKey[rows], dayKeys)
    pk <- peakVals[rows]
    du <- durVals[rows]
    peakEv <- if (is.null(peakVals)) NULL else
      vapply(evRows, function(z) firstNonNA(pk[z]), numeric(1))
    durEv <- if (is.null(durVals)) NULL else
      vapply(evRows, function(z) firstNonNA(du[z]), numeric(1))

    for (cc in eventCols) {
      agg <- vapply(byDay, function(z) {
        if (cc %in% daySum) sum(ev[[cc]][z], na.rm = TRUE) else
          mean(ev[[cc]][z], na.rm = TRUE)
      }, numeric(1))
      resDay[[paste0(cc, "Day")]][rows] <- agg[hit]
    }
    if (!is.null(peakEv)) {
      agg <- vapply(byDay, function(z) maxOrNegInf(peakEv[z]), numeric(1))
      resDay[["SdaPeakItempDay"]][rows] <- agg[hit]
    }
    if (!is.null(durEv)) {
      agg <- vapply(byDay, function(z) sum(durEv[z], na.rm = TRUE), numeric(1))
      resDay[["SdaDurMinsDay"]][rows] <- agg[hit]
    }
  }

  df[["surface_dive_cnt_sd"]] <- surfDesc
  df[["ild_dive_cnt_desc_sd"]] <- ildDesc
  for (cc in eventCols) df[[cc]] <- res[[cc]]
  for (cc in dayCols) df[[cc]] <- resDay[[cc]]
  df
}
