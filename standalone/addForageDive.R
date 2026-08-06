#' Classify forage (oscillation / bounce) diving hours and days
#'
#' Standalone extraction of the core machinery of `R/diveClassify345forageTMP.R`
#' (pipeline step 17; dive types 3, 4, and 5 of the eight-type "BB8" scheme).
#' Working on the high-frequency tag record, it summarises each clock hour of
#' each animal (mean absolute vertical velocity, maximum, mean, and range of
#' depth, mean isothermal layer depth, and seafloor depth), calls the energetic
#' hours forage hours, and then splits those into the three oscillation types:
#' \describe{
#'   \item{A (type 3)}{shallow bouncing to about 100 m through a very steep
#'     thermocline.}
#'   \item{B (type 4)}{bouncing to about 300 m, with the thermocline reaching
#'     down to the bottom of the dive profile.}
#'   \item{C (type 5)}{working the seafloor itself, feeding on cod and other
#'     demersal prey.}
#' }
#' Per-day counts of each are appended alongside, broadcast onto every row of
#' that animal-day.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the loadlist/savelist incremental-merge block, the `foreach`/`doMC` cluster
#' and its `log.txt` `cat()` calls, the `AllDailies` join that fetched
#' `OceanDepth`, the `modify_if(is.null, ~NA)` list-column tidying, beeps,
#' package loading/unloading) has been stripped: this takes a data frame in and
#' returns the same data frame with the new columns appended.
#'
#' @param df Data frame with one row per tag sample, in time order within each
#'   animal.
#' @param fishID Character, name of the individual-animal identifier column.
#'   Everything is computed within each animal independently. Default
#'   `"fishID"`.
#' @param dateTime Character, name of the timestamp column (`POSIXct`). Default
#'   `"DateTimeUTCmin5"`.
#' @param date Character, name of the date column, used to aggregate hours into
#'   days and to broadcast the daily columns back onto rows. Default `"Date"`.
#' @param depth Character, name of the animal's depth column, metres
#'   positive-down. Default `"Depth.m."`.
#' @param vertVelo Character, name of the vertical velocity column, metres per
#'   minute, signed. If the column is absent, or the animal's record is
#'   downsampled (see `downsampleBelowMins`), it is recomputed from `depth` and
#'   `dateTime`. Default `"VertVelo"`.
#' @param ild Character, name of the isothermal layer depth (mixed layer depth)
#'   column, metres, as supplied 6-hourly by the geolocation product and carried
#'   forward here. Default `"ild_depth_gl"`.
#' @param oceanDepth Character, name of the seafloor depth column, metres
#'   positive-down, as produced by [addBathymetry()]. Default `"OceanDepth"`.
#' @param vvForageMin Numeric, mean absolute vertical velocity in metres per
#'   minute at or above which an hour counts as a forage hour. Default `4.5`,
#'   described in the original as "a reasonably compelling threshold" after
#'   visual checking against time-series plots.
#' @param forageDepthMaxA Numeric, maximum forage depth in metres for type A.
#'   Default `120`, i.e. 1.2 times the nominal 100 m.
#' @param ildMaxA Numeric, maximum mean isothermal layer depth in metres for
#'   type A, the "very steep thermocline" criterion. Default `40`.
#' @param forageDepthRangeB Numeric length-2 vector, inclusive forage-depth
#'   range in metres for type B. Default `c(120, 360)`, 360 being 1.2 times the
#'   nominal 300 m.
#' @param bottomBuffer Numeric, distance in metres from the seafloor that
#'   separates "not foraging near the bottom" (types A and B) from "foraging on
#'   the bottom" (type C). Default `30`, a stated guess.
#' @param forageDepthMinC Numeric, minimum forage depth in metres for type C, so
#'   that an animal cruising at the surface over shallow ground does not
#'   qualify. Default `25`, a stated guess.
#' @param vvMaxC Numeric, maximum mean absolute vertical velocity in metres per
#'   minute for type C: bottom feeding is slow. Default `3`, a stated guess.
#' @param downsampleBelowMins Numeric. If an animal's mean sampling interval is
#'   below this many minutes, hourly statistics are computed from an internally
#'   downsampled copy of its record rather than from every sample, because
#'   vertical velocity, and hence the forage-hour test, is otherwise inflated by
#'   fast polling. Default `1.9`. Set to `0` to disable.
#' @param downsampleUnit Character, the [lubridate::floor_date()] unit that
#'   downsampling bins to, taking the first sample of each bin. Default
#'   `"2 minutes"`, the pipeline's canonical resolution.
#' @param legacyBottomBuffer Logical. `FALSE` (default) applies the evidently
#'   intended `abs(OceanDepth - ForageDepth) > bottomBuffer`, so seafloor
#'   proximity is judged on the magnitude of the gap. `TRUE` restores the
#'   original behaviour, in which the comparison sat inside `abs()` rather than
#'   around it and the test was therefore signed, for reproducing previously
#'   published runs. See Details.
#' @param verbose Logical, report which animals were downsampled. Default
#'   `FALSE`.
#'
#' @return `df` with seventeen extra columns. Eleven describe the clock hour
#'   each row falls in:
#'   \describe{
#'     \item{`HourFloor`}{`POSIXct`, the hour the row belongs to.}
#'     \item{`MeanVVHr`}{Mean absolute vertical velocity that hour, m/min. An
#'       hour with no velocity data gives `0`, not `NaN`.}
#'     \item{`MaxDepthHr`}{Maximum depth that hour, m. `-Inf` if the hour has no
#'       depth data.}
#'     \item{`MeanDepthHr`}{Mean depth that hour, m; `0` if no depth data.}
#'     \item{`DepthDiffHr`}{Depth range (maximum minus minimum) that hour, m.}
#'     \item{`IldHr`}{Mean isothermal layer depth that hour, m, after carrying
#'       the 6-hourly values forward and backward.}
#'     \item{`ForageDepth`}{Midpoint of `MeanDepthHr` and `MaxDepthHr`, m, taken
#'       as the depth of the prey layer being worked.}
#'     \item{`Foragehour`}{Logical, `MeanVVHr >= vvForageMin`.}
#'     \item{`ForagehourA`, `ForagehourB`, `ForagehourC`}{Logical, the three
#'       oscillation types.}
#'   }
#'   Six describe the animal-day, repeated on every row of that day:
#'   \describe{
#'     \item{`ForageHours`}{Number of forage hours that day, 0 to 24.}
#'     \item{`ForageHoursA`, `ForageHoursB`, `ForageHoursC`}{Number of hours of
#'       each type that day.}
#'     \item{`ForageDepthDay`}{Mean `ForageDepth` across that day's forage hours,
#'       m; `NA` if there were none.}
#'     \item{`ForageDepthDiffDay`}{Mean `DepthDiffHr` across that day's forage
#'       hours, m; `NA` if there were none.}
#'   }
#'   Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `fishID`, `dateTime`, `date`, `depth`, `ild`, `oceanDepth`; `vertVelo` is
#' used if present and recomputed if not.
#'
#' @section Produced columns:
#' `HourFloor`, `MeanVVHr`, `MaxDepthHr`, `MeanDepthHr`, `DepthDiffHr`, `IldHr`,
#' `ForageDepth`, `Foragehour`, `ForagehourA`, `ForagehourB`, `ForagehourC`,
#' `ForageHours`, `ForageHoursA`, `ForageHoursB`, `ForageHoursC`,
#' `ForageDepthDay`, `ForageDepthDiffDay`.
#'
#' @details Requires the geolocation / isothermal layer depth append (the
#'   pipeline's `6_GL_ILD_append` stage) for `ild`, and [addBathymetry()] for
#'   `oceanDepth`, which in the original arrived by joining the daily summary
#'   table back onto the 2-minutely record by `Date` and `fishID`. Here it is
#'   simply expected as a column, so a daily seafloor depth must already have
#'   been broadcast onto the high-frequency rows.
#'
#'   Rows must be in time order within each animal: run lengths, differences,
#'   and the carry-forward all assume it.
#'
#'   The criteria, in the original's words and thresholds, are:
#'   \itemize{
#'     \item A: a forage hour, `ForageDepth <= 120`, `IldHr <= 40`, and more than
#'       `bottomBuffer` above the seafloor.
#'     \item B: a forage hour, `ForageDepth` between 120 and 360, the isothermal
#'       layer at least as deep as the forage depth, and more than `bottomBuffer`
#'       above the seafloor.
#'     \item C: `ForageDepth > 25`, within `bottomBuffer` of the seafloor, and
#'       `MeanVVHr <= 3`. Note that C deliberately does *not* require
#'       `Foragehour`, and its velocity ceiling of 3 m/min sits below the forage
#'       threshold of 4.5, so C is mutually exclusive with A and B.
#'   }
#'   A `Shelf` criterion for type C was written and then commented out in the
#'   original, on the grounds that it was subsumed by the seafloor-proximity test
#'   and would disallow off-shelf bottom hunting; it is not carried over.
#'
#'   \strong{Corrected behaviour.} `legacyBottomBuffer` covers a genuine bug.
#'   Because `-` binds tighter than `>`, the original's
#'   `abs(OceanDepth - ForageDepth > 30)` evaluated the comparison first and then
#'   took `abs()` of the resulting `TRUE`/`FALSE`, so the test was really
#'   `(OceanDepth - ForageDepth) > 30` for A and B and
#'   `(OceanDepth - ForageDepth) < 30` for C. That is wrong because `abs()` was
#'   plainly meant to wrap the difference: as written it does nothing at all, a
#'   logical value being its own absolute value. For A and B the practical
#'   consequence is nil, the animal being above the seafloor. For C it matters:
#'   the signed test also admits every hour in which the recorded depth exceeds
#'   the gridded seafloor depth by any amount whatever, which happens wherever
#'   geolocation error puts an animal over ground shallower than it really was,
#'   so hours hundreds of metres "below the seabed" counted as bottom foraging.
#'   The default now compares the magnitude of the gap; pass
#'   `legacyBottomBuffer = TRUE` to restore the signed test, which is also the
#'   more lenient one where the bathymetry is untrustworthy.
#'
#'   Several `NaN`/`Inf` quirks are preserved deliberately: `MeanVVHr` and
#'   `MeanDepthHr` are forced to `0` when an hour holds no data, whereas `IldHr`
#'   is left `NaN`, so an hour with no isothermal layer estimate returns `NA` for
#'   `ForagehourA` and `ForagehourB` rather than `FALSE`. `MaxDepthHr` and
#'   `DepthDiffHr` are `-Inf` for an empty hour, matching `max()` and `range()`
#'   with `na.rm = TRUE`, though without the warnings. Infinite daily forage
#'   depths are converted to `NA`, as the original did on the assembled table.
#'
#'   Vertical velocity is recomputed rather than trusted whenever an animal's
#'   mean sampling interval is under `downsampleBelowMins`. This was added after
#'   fast-polling tags (5 s and 30 s records) produced flat-looking days scoring
#'   24 forage hours purely as an artefact of the polling rate. The original
#'   downsampled the record itself, permanently; this version downsamples an
#'   internal copy so that row count is preserved, and broadcasts the resulting
#'   hourly classification back onto every original row of that hour.
#'
#'   The original also aggregated the flagged hours into per-day list-columns of
#'   hour-of-day (`WhichForageHours`, `WhichForageHoursA/B/C`) purely so that
#'   [divePlot()] could annotate with them. Those are not appended here: a
#'   list-column broadcast onto every row of a 2-minutely record stores the same
#'   short vector 720 times a day for no gain, and the row-level flags carry
#'   strictly more information. [divePlot()] reads `Foragehour` and
#'   `ForagehourA`/`B`/`C` directly and derives the hours itself, so the chain
#'   `addForageDive() |> addUDive() |> divePlot()` composes on default arguments.
#'   Rebuild the original shape, if an archived daily table needs it, with
#'   `lapply(split(df$HourFloor[df$ForagehourA], df$Date[df$ForagehourA]), unique)`.
#'
#' @references
#' Wilson SG, Stewart BS, Polovina JJ, Meekan MG, Stevens JD, Galuardi B (2009)
#' Accuracy and precision of archival tag data. *Fisheries Oceanography*
#' 16:547-560.
#'
#' Lawson GL, Castleton MR, Block BA (2010) Movements and diving behavior of
#' Atlantic bluefin tuna *Thunnus thynnus* in relation to water column
#' structure in the northwestern Atlantic. *Marine Ecology Progress Series*
#' 400:245-265.
#'
#' @examples
#' \dontrun{
#' record <- addForageDive(record)
#' table(record$ForagehourA, record$ForagehourB, useNA = "ifany")
#'
#' # daily summary, as the original saved
#' daily <- unique(record[, c("fishID", "Date", "ForageHours", "ForageHoursA",
#'                            "ForageHoursB", "ForageHoursC", "ForageDepthDay")])
#'
#' # with the original's signed seafloor-proximity comparison, for reproducing
#' # a previously published run
#' record <- addForageDive(record, legacyBottomBuffer = TRUE)
#' }
#'
#' @seealso `R/diveClassify345forageTMP.R` for the original pipeline version;
#'   [addUDive()] for the U-shaped dive detection that shares that script;
#'   [addBathymetry()] for `OceanDepth`; [addDVM()] and [addDeepDive()] for the
#'   other BB8 dive types.
#' @export
addForageDive <- function(df,
                          fishID = "fishID",
                          dateTime = "DateTimeUTCmin5",
                          date = "Date",
                          depth = "Depth.m.",
                          vertVelo = "VertVelo",
                          ild = "ild_depth_gl",
                          oceanDepth = "OceanDepth",
                          vvForageMin = 4.5,
                          forageDepthMaxA = 120,
                          ildMaxA = 40,
                          forageDepthRangeB = c(120, 360),
                          bottomBuffer = 30,
                          forageDepthMinC = 25,
                          vvMaxC = 3,
                          downsampleBelowMins = 1.9,
                          downsampleUnit = "2 minutes",
                          legacyBottomBuffer = FALSE,
                          verbose = FALSE) {

  fnName <- "addForageDive"
  checkCols(df, c(fishID = fishID, dateTime = dateTime, date = date,
                  depth = depth, ild = ild, oceanDepth = oceanDepth), fnName)
  needPkgs(c("data.table", "lubridate", "zoo"), fnName)

  hourCols <- c("MeanVVHr", "MaxDepthHr", "MeanDepthHr", "DepthDiffHr", "IldHr",
                "ForageDepth", "Foragehour", "ForagehourA", "ForagehourB",
                "ForagehourC")
  dayCols <- c("ForageHours", "ForageHoursA", "ForageHoursB", "ForageHoursC",
               "ForageDepthDay", "ForageDepthDiffDay")
  warnOverwrite(df, c("HourFloor", hourCols, dayCols), fnName)

  if (length(forageDepthRangeB) != 2L) {
    stop(fnName, ": `forageDepthRangeB` must be length 2.")
  }

  # Aggregation helpers reproducing the original's NaN / Inf behaviour without
  # its warnings: max() and range() of an all-NA hour give -Inf, but the two
  # means were explicitly floored to 0.
  maxOrNegInf <- function(x) if (all(is.na(x))) -Inf else max(x, na.rm = TRUE)
  rangeOrNegInf <- function(x) if (all(is.na(x))) -Inf else diff(range(x, na.rm = TRUE))
  meanOrZero <- function(x) {
    m <- mean(x, na.rm = TRUE)
    if (is.nan(m)) 0 else m
  }
  minOrNA <- function(x) if (all(is.na(x))) x[1L] else min(x, na.rm = TRUE)
  # dplyr's filter(Foragehour) dropped NA hours, so which() is the match here
  meanForage <- function(x) if (!length(x)) NA_real_ else mean(x, na.rm = TRUE)
  # match() on POSIXct / Date goes via character; numeric is exact and faster
  matchKey <- function(x) if (inherits(x, "Date") || inherits(x, "POSIXt")) as.numeric(x) else x

  n <- nrow(df)
  ids <- df[[fishID]]
  times <- df[[dateTime]]
  dates <- df[[date]]
  depths <- as.numeric(df[[depth]])
  ilds <- as.numeric(df[[ild]])
  seafloor <- as.numeric(df[[oceanDepth]])
  haveVV <- !is.null(vertVelo) && vertVelo %in% names(df)
  velos <- if (haveVV) as.numeric(df[[vertVelo]]) else rep(NA_real_, n)

  hourAll <- lubridate::floor_date(times, unit = "hour")
  hourKey <- matchKey(hourAll)
  dateKey <- matchKey(dates)

  res <- list(MeanVVHr = rep(NA_real_, n), MaxDepthHr = rep(NA_real_, n),
              MeanDepthHr = rep(NA_real_, n), DepthDiffHr = rep(NA_real_, n),
              IldHr = rep(NA_real_, n), ForageDepth = rep(NA_real_, n),
              Foragehour = rep(NA, n), ForagehourA = rep(NA, n),
              ForagehourB = rep(NA, n), ForagehourC = rep(NA, n),
              ForageHours = rep(NA_integer_, n), ForageHoursA = rep(NA_integer_, n),
              ForageHoursB = rep(NA_integer_, n), ForageHoursC = rep(NA_integer_, n),
              ForageDepthDay = rep(NA_real_, n), ForageDepthDiffDay = rep(NA_real_, n))

  for (id in unique(ids)) {

    rows <- which(ids == id)
    if (!length(rows)) next

    sub <- data.table::data.table(t = times[rows],
                                  Date = dates[rows],
                                  Depth = depths[rows],
                                  VV = velos[rows],
                                  Ild = ilds[rows],
                                  OceanDepth = seafloor[rows])

    # Polling rate as the original computed it: the mean of every gap in the
    # record, so a 2-minutely tag with long data gaps averages above the
    # threshold and is left alone.
    pr <- if (nrow(sub) > 1L) {
      mean(as.numeric(difftime(sub$t[-1L], sub$t[-nrow(sub)], units = "mins")),
           na.rm = TRUE)
    } else NA_real_

    downsampled <- !is.na(pr) && pr < downsampleBelowMins
    if (downsampled) {
      sub[, "bin" := lubridate::floor_date(sub$t, unit = downsampleUnit)]
      sub <- sub[, lapply(.SD, function(z) z[1L]), by = "bin"]
      sub[, "bin" := NULL]
      if (verbose) {
        message(fnName, ": ", id, " polls every ", signif(pr, 3),
                " min; hourly statistics taken from a ", downsampleUnit,
                " downsample.")
      }
    }

    if (downsampled || !haveVV) {
      m <- nrow(sub)
      gapMins <- if (m > 1L) {
        as.numeric(difftime(sub$t[-1L], sub$t[-m], units = "mins"))
      } else numeric(0)
      # leading NA so each velocity describes the move into that row, not out of it
      sub[, "VV" := c(NA_real_, diff(sub$Depth) / gapMins)]
    }

    # 6-hourly isothermal layer depths carried forward, then backward over the
    # leading run of NAs
    if (!all(is.na(sub$Ild))) {
      ildv <- zoo::na.locf(sub$Ild, na.rm = FALSE)
      ildv <- zoo::na.locf(ildv, na.rm = FALSE, fromLast = TRUE)
      sub[, "Ild" := ildv]
    }

    sub[, "HourFloor" := lubridate::floor_date(sub$t, unit = "hour")]

    hr <- sub[, list(Date = minOrNA(Date),
                     MeanVVHr = meanOrZero(abs(VV)),
                     MaxDepthHr = maxOrNegInf(Depth),
                     MeanDepthHr = meanOrZero(Depth),
                     DepthDiffHr = rangeOrNegInf(Depth),
                     IldHr = mean(Ild, na.rm = TRUE),
                     OceanDepth = OceanDepth[1L]),
              by = "HourFloor"]

    # midpoint between the hour's mean and maximum depth: the zone being worked
    hr[, "ForageDepth" := rowMeans(cbind(hr$MeanDepthHr, hr$MaxDepthHr), na.rm = TRUE)]
    hr[, "Foragehour" := hr$MeanVVHr >= vvForageMin]

    bottomGap <- hr$OceanDepth - hr$ForageDepth
    if (legacyBottomBuffer) {
      offBottom <- bottomGap > bottomBuffer   # abs() applied to the comparison, not the difference
      onBottom <- bottomGap < bottomBuffer
    } else {
      offBottom <- abs(bottomGap) > bottomBuffer
      onBottom <- abs(bottomGap) < bottomBuffer
    }

    # all(a, b, c) on scalars is a & b & c under three-valued logic, NAs included
    hr[, "ForagehourA" := hr$Foragehour &
         hr$ForageDepth <= forageDepthMaxA &
         hr$IldHr <= ildMaxA &
         offBottom]
    hr[, "ForagehourB" := hr$Foragehour &
         hr$ForageDepth >= forageDepthRangeB[1L] &
         hr$ForageDepth <= forageDepthRangeB[2L] &
         hr$IldHr >= hr$ForageDepth &
         offBottom]
    # C omits the Foragehour requirement by design: bottom feeding is slow
    hr[, "ForagehourC" := hr$ForageDepth > forageDepthMinC &
         onBottom &
         hr$MeanVVHr <= vvMaxC]

    dy <- hr[, list(ForageHours = sum(Foragehour, na.rm = TRUE),
                    ForageHoursA = sum(ForagehourA, na.rm = TRUE),
                    ForageHoursB = sum(ForagehourB, na.rm = TRUE),
                    ForageHoursC = sum(ForagehourC, na.rm = TRUE),
                    ForageDepthDay = meanForage(ForageDepth[which(Foragehour)]),
                    ForageDepthDiffDay = meanForage(DepthDiffHr[which(Foragehour)])),
             by = "Date"]
    dy$ForageDepthDay[is.infinite(dy$ForageDepthDay)] <- NA_real_
    dy$ForageDepthDiffDay[is.infinite(dy$ForageDepthDiffDay)] <- NA_real_

    hitHour <- match(hourKey[rows], matchKey(hr$HourFloor))
    for (cc in hourCols) res[[cc]][rows] <- hr[[cc]][hitHour]

    hitDay <- match(dateKey[rows], matchKey(dy$Date))
    for (cc in dayCols) res[[cc]][rows] <- dy[[cc]][hitDay]
  }

  df[["HourFloor"]] <- hourAll
  for (cc in names(res)) df[[cc]] <- res[[cc]]
  df
}
