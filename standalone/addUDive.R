#' Detect U-shaped (square, "top hat") dives in a high-frequency record
#'
#' Standalone extraction of the U-dive detection block of
#' `R/diveClassify345forageTMP.R` (pipeline step 17). A U-dive is the negative
#' space in the dive profile: the animal leaves the surface, stays deep for a
#' long unbroken stretch, and comes back. The original found them by
#' run-length-encoding "deeper than 10 m", keeping runs of at least 30 minutes
#' whose mean depth was at least 150 m, and recorded the midpoint time, duration,
#' and mean depth of each. This function does the same and labels the rows of
#' each qualifying dive.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the loadlist/savelist incremental-merge block, the `foreach`/`doMC` cluster,
#' the list-column-per-day `summarise()` and its join into `AllDailies`, the
#' abandoned rowwise/`sapply` experiments left in comments, beeps, package
#' loading/unloading) has been stripped: this takes a data frame in and returns
#' the same data frame with the new columns appended.
#'
#' @param df Data frame with one row per tag sample, in time order within each
#'   animal.
#' @param fishID Character, name of the individual-animal identifier column.
#'   Runs never span two animals. Default `"fishID"`.
#' @param dateTime Character, name of the timestamp column (`POSIXct`). Default
#'   `"DateTimeUTCmin5"`.
#' @param depth Character, name of the animal's depth column, metres
#'   positive-down. Default `"Depth.m."`.
#' @param depthThreshold Numeric, depth in metres that must be exceeded for a
#'   sample to count as off the surface. Default `10`, the threshold used by
#'   Greg Lawson's analyses; 5, 15, and 20 m were discussed as alternatives.
#' @param minDurMins Numeric, minimum unbroken duration in minutes below
#'   `depthThreshold` for a run to be a dive. Default `30`.
#' @param minMeanDepth Numeric, minimum mean depth in metres over the run for the
#'   dive to be kept. Default `150`.
#' @param pollingMins Numeric, the record's sampling interval in minutes, used to
#'   convert `minDurMins` into a run length and run lengths into durations.
#'   Default `2`, the pipeline's canonical resolution. Pass `NULL` to estimate it
#'   per animal as the mean gap between samples.
#' @param roundMeanDepth Logical, round `Umeandepth` to whole metres, as the
#'   original did when storing it. Default `TRUE`. The `minMeanDepth` test is
#'   applied before rounding either way.
#' @param legacyMidpoint Logical. `FALSE` (default) takes the midpoint sample of
#'   a run as `floor((firstrow + lastrow) / 2)`, the true middle of the dive.
#'   `TRUE` restores the original's `floor(lastrow - lengths / 2)`, which lands
#'   one sample early on odd-length runs, for reproducing previously published
#'   runs. Affects `Umidtime` only, by at most one sampling interval. See
#'   Details.
#'
#' @return `df` with four extra columns, filled on the rows belonging to a
#'   qualifying dive and `NA` everywhere else:
#'   \describe{
#'     \item{`UdiveID`}{Integer, dives numbered in order of occurrence across the
#'       whole data frame. `!is.na(UdiveID)` is the "this row is inside a U-dive"
#'       flag.}
#'     \item{`UdurMins`}{Duration of the dive, minutes.}
#'     \item{`Umeandepth`}{Mean depth over the dive, metres.}
#'     \item{`Umidtime`}{Time of day of the dive's midpoint sample, minutes since
#'       local midnight. See Details.}
#'   }
#'   Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `fishID`, `dateTime`, `depth`.
#'
#' @section Produced columns:
#' `UdiveID`, `UdurMins`, `Umeandepth`, `Umidtime`.
#'
#' @details Rows must be in time order within each animal, and gaps in the record
#'   are invisible to run-length encoding, so a dive spanning a data gap is
#'   reported as one long dive. Missing depths break a run: `NA > 10` is `NA`,
#'   and [rle()] treats every `NA` as unequal to its neighbours, so each one ends
#'   the current run and forms a run of its own. That is the original's
#'   behaviour and it is conservative, which is what you want here.
#'
#'   \strong{Corrected behaviour.} The original located a dive's midpoint sample
#'   as `floor(lastrow - lengths / 2)`. For a run of `L` samples ending at row
#'   `lastrow` the middle sample is `lastrow - (L - 1) / 2`, so subtracting
#'   `L / 2` is half a sample too far back. After the `floor()` the two agree on
#'   even-length runs and the original lands one whole sample early on odd-length
#'   ones. The practical consequence is small but systematic: roughly half of all
#'   `Umidtime` values were biased towards the start of the dive by one sampling
#'   interval, two minutes at the pipeline's canonical resolution, always in the
#'   same direction, which matters when midpoints are pooled to ask what time of
#'   day U-dives happen. The default now uses the midpoint of the run's first and
#'   last rows; pass `legacyMidpoint = TRUE` to restore the original. Nothing
#'   else is affected: `UdiveID`, `UdurMins`, and `Umeandepth` are identical
#'   either way.
#'
#'   `Umidtime` is minutes since midnight rather than a timestamp because the
#'   original converted it that way, for adding onto a date axis when annotating
#'   time-series plots. Recover the timestamp with
#'   `as.Date(DateTimeUTCmin5) + Umidtime * 60`, or take the dive's own
#'   `median(DateTimeUTCmin5)` from the labelled rows.
#'
#'   Column names and shape. `Umidtime`, `UdurMins`, and `Umeandepth` are the
#'   names the original wrote, and are what [divePlot()], the published figures,
#'   and the archived `AllDailies_ForageDive.Rds` all expect, so they are kept
#'   verbatim. The original held them as per-day list-columns, one element per
#'   dive that day; here they are ordinary row-level columns, repeated on every
#'   row of a dive, which is what the standalone SPEC's one-row-in-one-row-out
#'   contract requires and which also keeps `UdiveID` meaningful. [divePlot()]
#'   accepts either shape, so both the archived daily tables and this function's
#'   output annotate correctly with no column mapping. Rebuild the original
#'   shape, if you need it, with
#'   `lapply(split(df$Umidtime, df$Date), function(x) unique(x[!is.na(x)]))`.
#'
#'   Two further quirks are preserved. A record consisting of a single run, i.e.
#'   one entirely above or entirely below `depthThreshold`, is skipped
#'   altogether; in practice only an animal that never surfaced would be lost.
#'   And the qualifying test is on the mean depth of the whole run including its
#'   descent and ascent, so a long shallow-bottomed dive with one deep excursion
#'   can pass while a genuinely square 140 m dive cannot.
#'
#'   The original ran this on a record already downsampled to 2 minutes where the
#'   tag polled faster (see [addForageDive()], which shares the source script and
#'   that downsampling step). This function does not downsample: it scales the
#'   run-length threshold and the reported durations by `pollingMins` instead.
#'   The two agree at 2-minutely resolution. On a faster record the full-rate
#'   version is stricter, because any single shallow or missing sample breaks a
#'   run that first-of-bin downsampling might have skipped over. Downsample
#'   first if you need the original's numbers exactly.
#'
#' @references
#' Wilson SG, Stewart BS, Polovina JJ, Meekan MG, Stevens JD, Galuardi B (2009)
#' Accuracy and precision of archival tag data. *Fisheries Oceanography*
#' 16:547-560.
#'
#' @examples
#' \dontrun{
#' record <- addUDive(record)
#'
#' # one row per dive
#' dives <- unique(record[!is.na(record$UdiveID),
#'                        c("fishID", "UdiveID", "UdurMins",
#'                          "Umeandepth", "Umidtime")])
#' hist(dives$UdurMins)
#'
#' # a 30-second archival record
#' record <- addUDive(record, pollingMins = 0.5)
#'
#' # the original's early midpoint, for reproducing a previously published run
#' record <- addUDive(record, legacyMidpoint = TRUE)
#'
#' # the whole chain, on default column names
#' plots <- addForageDive(record) |> addUDive() |> divePlot()
#' }
#'
#' @seealso `R/diveClassify345forageTMP.R` for the original pipeline version;
#'   [addForageDive()] for the forage-hour classification that shares it;
#'   [divePlot()], which labels each dive with its `UdurMins` and `Umeandepth`;
#'   [addDeepDive()] for the daily deep-dive flag.
#' @export
addUDive <- function(df,
                     fishID = "fishID",
                     dateTime = "DateTimeUTCmin5",
                     depth = "Depth.m.",
                     depthThreshold = 10,
                     minDurMins = 30,
                     minMeanDepth = 150,
                     pollingMins = 2,
                     roundMeanDepth = TRUE,
                     legacyMidpoint = FALSE) {

  fnName <- "addUDive"
  checkCols(df, c(fishID = fishID, dateTime = dateTime, depth = depth), fnName)
  needPkgs("lubridate", fnName)

  # the original's names, kept verbatim: divePlot() and the archived daily
  # tables both key off them
  outCols <- c("UdiveID", "UdurMins", "Umeandepth", "Umidtime")
  warnOverwrite(df, outCols, fnName)

  n <- nrow(df)
  ids <- df[[fishID]]
  times <- df[[dateTime]]
  depths <- as.numeric(df[[depth]])

  diveID <- rep(NA_integer_, n)
  diveDur <- rep(NA_real_, n)
  diveDepth <- rep(NA_real_, n)
  diveMid <- rep(NA_real_, n)
  diveCount <- 0L

  for (id in unique(ids)) {

    rows <- which(ids == id)
    if (length(rows) < 2L) next

    poll <- pollingMins
    if (is.null(poll)) {
      poll <- mean(as.numeric(difftime(times[rows][-1L],
                                       times[rows][-length(rows)],
                                       units = "mins")), na.rm = TRUE)
    }
    if (is.na(poll) || poll <= 0) next
    minRows <- minDurMins / poll

    runs <- rle(depths[rows] > depthThreshold)
    # the original skipped a record with a single run, i.e. one with no surface
    # intervals at all, or none deeper than the threshold
    if (length(runs$lengths) < 2L) next

    lastRow <- cumsum(runs$lengths)
    firstRow <- lastRow - runs$lengths + 1L
    # all(lengths >= minRows, values): an NA run is always length 1, so fails
    keep <- which(!is.na(runs$values) & runs$values & runs$lengths >= minRows)
    if (!length(keep)) next

    for (k in keep) {

      diveRows <- rows[firstRow[k]:lastRow[k]]
      meanDepth <- mean(depths[diveRows], na.rm = TRUE)
      if (is.na(meanDepth) || meanDepth < minMeanDepth) next
      if (roundMeanDepth) meanDepth <- round(meanDepth)

      midRow <- if (legacyMidpoint) {
        floor(lastRow[k] - (runs$lengths[k] / 2))
      } else {
        floor((firstRow[k] + lastRow[k]) / 2)
      }
      midTime <- times[rows[midRow]]

      diveCount <- diveCount + 1L
      diveID[diveRows] <- diveCount
      diveDur[diveRows] <- runs$lengths[k] * poll
      diveDepth[diveRows] <- meanDepth
      diveMid[diveRows] <- as.numeric(difftime(
        midTime, lubridate::floor_date(midTime, unit = "days"), units = "mins"))
    }
  }

  df[[outCols[1]]] <- diveID
  df[[outCols[2]]] <- diveDur
  df[[outCols[3]]] <- diveDepth
  df[[outCols[4]]] <- diveMid
  df
}
