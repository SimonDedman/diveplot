#' Classify dawn and dusk spike dives
#'
#' Standalone extraction of the classification half of `R/diveClassify8spike.R`
#' (dive type 8 of the eight-type "BB8" scheme: the rapid deep excursion animals
#' make around twilight). For each animal-day it finds the record whose light
#' level is closest to the day's 50 per cent light threshold within an hour of
#' dawn and of dusk, takes the deepest point within a window either side of that
#' record as the candidate spike, and accepts it if the spike was deep enough and
#' was accompanied by a near-surface visit shortly after (dawn) or before (dusk)
#' it.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`, the
#' loadlist/savelist incremental-merge block, the `foreach`/`doMC` cluster, the
#' per-iteration `rm()`/`exists()` dance, beeps, package loading/unloading) has
#' been stripped: this takes a data frame in and returns the same data frame with
#' the new columns appended.
#'
#' @param df Data frame of high-frequency (2-minutely in the original) tag
#'   records, in time order within each animal, already carrying `dawn` and
#'   `dusk` from [addSolarTimes()].
#' @param date Character, name of the date column. Default `"Date"`.
#' @param dateTime Character, name of the record time-stamp column, `POSIXct`.
#'   Default `"DateTimeUTCmin5"`.
#' @param depth Character, name of the depth column, metres positive-down.
#'   Default `"Depth.m."`.
#' @param light Character, name of the tag light-level column. Default `"Lt"`.
#' @param dawn Character, name of the dawn column, `POSIXct`. Default `"dawn"`.
#' @param dusk Character, name of the dusk column, `POSIXct`. Default `"dusk"`.
#' @param fishID Character, name of the individual-animal identifier column, or
#'   `NULL` (default) when `df` holds a single animal, as in the original
#'   one-file-per-fish pipeline. When supplied, the depth windows never search
#'   across animals.
#' @param searchMins Numeric, half-width in minutes of the window around dawn and
#'   dusk in which the light threshold is sought. Default `60`.
#' @param spikeMins Numeric, half-width in minutes of the window around the
#'   threshold-crossing record in which the deepest point is taken as the spike.
#'   Default `16`, Willis et al. (2009): approximately the shortest duration of
#'   the characteristic profile.
#' @param surfaceMins Numeric length 2, start and end in minutes of the window in
#'   which the near-surface visit is sought, after the spike at dawn and before
#'   it at dusk. Default `c(12, 28)`, i.e. 20 +/- 8 minutes.
#' @param spikeDepth Numeric, minimum depth in metres for the spike to count.
#'   Default `50`, the shallow end of the 50-605 m range in Willis et al. (2009).
#' @param surfaceDepth Numeric, maximum depth in metres for the near-surface
#'   visit to count. Default `20`.
#' @param fillDaily One of `"first"` (default) or `"all"`. The original wrote the
#'   three per-day values onto the *first row of each day only*, leaving the rest
#'   of that day `NA`. `"all"` repeats each value down every row of its day.
#' @param outCols Character vector of length 3, names of the columns to write, in
#'   order. Default `c("DawnSpike", "DuskSpike", "SpikeDives")`.
#'
#' @return `df` with three extra columns:
#'   \describe{
#'     \item{`DawnSpike`}{Logical, was there a spike dive at dawn.}
#'     \item{`DuskSpike`}{Logical, was there a spike dive at dusk.}
#'     \item{`SpikeDives`}{Integer 0, 1, or 2, the number of spike dives that
#'       day.}
#'   }
#'   Days with no `dawn` and no `dusk` (i.e. no position) get `NA`. Row order and
#'   row count are unchanged.
#'
#' @section Required input columns:
#' `date`, `dateTime`, `depth`, `light`, `dawn`, `dusk`; `fishID` only if several
#' animals are stacked.
#'
#' @section Produced columns:
#' `DawnSpike`, `DuskSpike`, `SpikeDives`.
#'
#' @details Run [addSolarTimes()] first: `dawn` and `dusk` are its outputs, and
#'   this function reads the first non-missing value of each within a day, so
#'   either `fillDaily` setting there works. It also borrows that file's internal
#'   `groupRows()` helper, so source both.
#'
#'   The algorithm, per day and per twilight, is: the day's threshold is the mean
#'   of its minimum and maximum light, the 50 per cent level of Willis et al.
#'   (2009); the anchor record is the one within `searchMins` of dawn or dusk
#'   whose light is closest to that threshold; the spike is the deepest record
#'   within `spikeMins` of the anchor; the surface visit is the shallowest record
#'   in the `surfaceMins` window on the far side of the spike; and the day scores
#'   a spike if the spike reached `spikeDepth` and the surface visit came within
#'   `surfaceDepth`. Vertical velocity is deliberately not used as a test, as in
#'   the original: the deep-and-then-shallow pair already constrains it.
#'
#'   Missing data is scored as absence, not as unknown. Duty-cycled tags skip
#'   whole blocks of hours, so a day can exist with no records at all near dawn;
#'   the original's `length(...) == 0` and `exists()` guards then left the flag
#'   `FALSE`, and that is preserved. The spike and surface windows are searched
#'   across the whole record, not just the calendar day, so a dusk window may
#'   legitimately run past midnight.
#'
#'   The original computed its dawn/dusk search window as
#'   `abs((DateTimeUTCmin5 - dawn) / 60) < 60`, relying on the subtraction of two
#'   `POSIXct` vectors returning seconds. `difftime` picks its units from the
#'   *smallest* absolute difference in the vector, so that expression silently
#'   becomes minutes, and the window silently widens to the entire day, whenever
#'   no record falls within a minute of dawn: exactly the duty-cycled gap the
#'   guards above are there to catch. This version works in explicit seconds, so
#'   it differs from the original only in those pathological cases, where the
#'   original was searching a 24-hour window it did not intend to.
#'
#'   The original's `Index` column, used to translate positions within a subset
#'   back to positions in the whole file, is simply the row number, so it is not
#'   needed here and is not a required input. Non-finite depths and light levels
#'   are treated as missing; the original swept `Inf`/`-Inf` to `NA` across every
#'   column of the data frame, and that sweep is narrowed here to the columns
#'   this function reads.
#'
#'   Cost is one pass over each animal's time stamps plus a binary search per
#'   window, so it is linear in the record and needs no parallel cluster.
#'
#' @references
#' Willis J, Phillips J, Muheim R, Diego-Rasilla FJ, Hobday AJ (2009) Spike dives
#' of juvenile southern bluefin tuna (*Thunnus maccoyii*): a navigational role?
#' *Behavioral Ecology and Sociobiology* 64:57-68.
#'
#' @examples
#' \dontrun{
#' rec <- addSolarTimes(rec)
#' rec <- addSpikeDive(rec)
#' table(rec$SpikeDives, useNA = "ifany")
#' }
#'
#' @seealso `R/diveClassify8spike.R` for the original pipeline version;
#'   [addSolarTimes()] for the `dawn`/`dusk`/`isday` columns this consumes;
#'   [addDeepDive()] for dive type 7.
#' @export
addSpikeDive <- function(df,
                         date = "Date",
                         dateTime = "DateTimeUTCmin5",
                         depth = "Depth.m.",
                         light = "Lt",
                         dawn = "dawn",
                         dusk = "dusk",
                         fishID = NULL,
                         searchMins = 60,
                         spikeMins = 16,
                         surfaceMins = c(12, 28),
                         spikeDepth = 50,
                         surfaceDepth = 20,
                         fillDaily = c("first", "all"),
                         outCols = c("DawnSpike", "DuskSpike", "SpikeDives")) {

  fnName <- "addSpikeDive"
  checkCols(df, c(date = date, `date-time` = dateTime, depth = depth,
                  light = light, dawn = dawn, dusk = dusk, fishID = fishID),
            fnName)
  warnOverwrite(df, outCols, fnName)

  fillDaily <- match.arg(fillDaily)
  if (length(outCols) != 3L) stop(fnName, ": `outCols` must be of length 3.")
  if (length(surfaceMins) != 2L) stop(fnName, ": `surfaceMins` must be of length 2.")

  times <- df[[dateTime]]
  if (!inherits(times, "POSIXct")) {
    stop(fnName, ": `", dateTime, "` must be POSIXct, not ", class(times)[1], ".")
  }

  tn  <- as.numeric(times)
  dep <- as.numeric(df[[depth]]); dep[!is.finite(dep)] <- NA_real_
  lt  <- as.numeric(df[[light]]); lt[!is.finite(lt)]   <- NA_real_
  dawnNum <- as.numeric(df[[dawn]])
  duskNum <- as.numeric(df[[dusk]])

  dawnSpike <- rep(NA, nrow(df))
  duskSpike <- rep(NA, nrow(df))
  nSpikes   <- rep(NA_integer_, nrow(df))

  dayRows <- groupRows(df, date, fishID)
  if (!length(dayRows)) {
    message(fnName, ": no usable dates; nothing to do.")
    df[[outCols[1]]] <- dawnSpike
    df[[outCols[2]]] <- duskSpike
    df[[outCols[3]]] <- nSpikes
    return(df)
  }

  # search domains: the depth windows may cross midnight but must never cross
  # animals, so each animal's rows are indexed separately
  fishKey <- if (is.null(fishID)) rep("1", nrow(df)) else as.character(df[[fishID]])
  domains <- lapply(split(seq_len(nrow(df)), fishKey), function(rows) {
    tnD <- tn[rows]
    list(rows = rows, tn = tnD, sorted = !anyNA(tnD) && !is.unsorted(tnD))
  })
  firstRow  <- vapply(dayRows, function(r) r[1L], integer(1))
  domainKey <- fishKey[firstRow]

  searchSec <- searchMins * 60
  spikeSec  <- spikeMins * 60
  surfSec   <- surfaceMins * 60

  for (g in seq_along(dayRows)) {

    rows <- dayRows[[g]]
    dom  <- domains[[domainKey[g]]]

    dawnT <- firstNonNA(dawnNum[rows])
    duskT <- firstNonNA(duskNum[rows])
    if (is.na(dawnT) && is.na(duskT)) next   # unlocated day: leave NA, as the original did

    # 50% light threshold (Willis 2009): the mean of the day's min and max, not
    # half their difference, which would be skewed low by the minimum.
    # An all-NA day gives NaN here, and so no spike, as in the original.
    ltMid <- suppressWarnings(mean(range(lt[rows], na.rm = TRUE)))

    dawnTF <- spikeFlag(dom, rows, dawnT, ltMid, lt, dep, tn, searchSec, spikeSec,
                        surfSec, spikeDepth, surfaceDepth, side = "dawn")
    duskTF <- spikeFlag(dom, rows, duskT, ltMid, lt, dep, tn, searchSec, spikeSec,
                        surfSec, spikeDepth, surfaceDepth, side = "dusk")

    target <- if (fillDaily == "first") rows[1L] else rows
    dawnSpike[target] <- dawnTF
    duskSpike[target] <- duskTF
    nSpikes[target]   <- as.integer(dawnTF + duskTF)
  }

  df[[outCols[1]]] <- dawnSpike
  df[[outCols[2]]] <- duskSpike
  df[[outCols[3]]] <- nSpikes
  df
}


#' Test one twilight of one day for a spike dive
#'
#' @param dom List of `rows`, `tn`, and `sorted` for the animal being searched,
#'   as built by [addSpikeDive()].
#' @param dayRows Integer row numbers of the day being tested.
#' @param anchor Numeric, the dawn or dusk time in seconds since the epoch.
#' @param ltMid Numeric, the day's 50 per cent light threshold.
#' @param lt,dep,tn Numeric vectors of light, depth, and time for the whole `df`.
#' @param searchSec,spikeSec,surfSec Numeric window sizes in seconds.
#' @param spikeDepth,surfaceDepth Numeric depth thresholds in metres.
#' @param side One of `"dawn"` (surface visit follows the spike) or `"dusk"`
#'   (surface visit precedes it).
#'
#' @return A single `TRUE` or `FALSE`. Anything missing returns `FALSE`, matching
#'   the original's `length(...) == 0` guards.
#' @keywords internal
spikeFlag <- function(dom, dayRows, anchor, ltMid, lt, dep, tn,
                      searchSec, spikeSec, surfSec, spikeDepth, surfaceDepth,
                      side = c("dawn", "dusk")) {

  side <- match.arg(side)
  if (is.na(anchor) || is.na(ltMid)) return(FALSE)

  sel <- dayRows[!is.na(tn[dayRows]) & abs(tn[dayRows] - anchor) < searchSec]
  if (!length(sel)) return(FALSE)          # duty-cycled tags skip whole twilights

  i <- which.min(abs(ltMid - lt[sel]))     # integer(0) if the day's light is all NA
  if (!length(i)) return(FALSE)
  anchorRow <- sel[i]

  spike <- extremeRow(windowRows(dom, tn[anchorRow] - spikeSec,
                                 tn[anchorRow] + spikeSec), dep, which.max)
  if (!length(spike)) return(FALSE)

  surfWin <- if (side == "dawn") {
    windowRows(dom, tn[spike] + surfSec[1], tn[spike] + surfSec[2])
  } else {
    windowRows(dom, tn[spike] - surfSec[2], tn[spike] - surfSec[1])
  }
  surf <- extremeRow(surfWin, dep, which.min)
  if (!length(surf)) return(FALSE)

  dep[spike] >= spikeDepth && dep[surf] <= surfaceDepth
}


#' Row numbers of one animal falling in a closed time window
#'
#' Inclusive at both ends, matching `lubridate::%within%`. Uses a binary search
#' when the animal's time stamps are already in ascending order, which they are
#' for a resampled tag record, and falls back to a scan when they are not.
#'
#' @param dom List of `rows`, `tn`, and `sorted` for one animal.
#' @param from,to Numeric window bounds, seconds since the epoch.
#'
#' @return Integer vector of row numbers into the original data frame.
#' @keywords internal
windowRows <- function(dom, from, to) {
  if (is.na(from) || is.na(to)) return(integer(0))
  if (dom$sorted) {
    lo <- findInterval(from, dom$tn, left.open = TRUE) + 1L
    hi <- findInterval(to, dom$tn)
    if (hi < lo) return(integer(0))
    dom$rows[lo:hi]
  } else {
    dom$rows[!is.na(dom$tn) & dom$tn >= from & dom$tn <= to]
  }
}


#' Row number of the extreme value within a set of rows
#'
#' @param rows Integer vector of row numbers, possibly empty.
#' @param v Numeric vector indexed by `rows`.
#' @param fun Either [which.max()] or [which.min()]; both ignore `NA`.
#'
#' @return A single row number, or `integer(0)` if `rows` is empty or `v` is all
#'   `NA` there.
#' @keywords internal
extremeRow <- function(rows, v, fun) {
  if (!length(rows)) return(integer(0))
  i <- fun(v[rows])
  if (!length(i)) integer(0) else rows[i]
}


#' First non-missing element of a vector
#'
#' @param v Vector.
#'
#' @return The first non-`NA` element, or `NA` of `v`'s type if there is none.
#' @keywords internal
firstNonNA <- function(v) {
  i <- which(!is.na(v))
  if (!length(i)) v[NA_integer_][1L] else v[i[1L]]
}
