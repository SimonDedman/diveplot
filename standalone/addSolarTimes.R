#' Append daily dawn, sunrise, sunset, dusk, daylength, and a day/night flag
#'
#' Standalone extraction of the solar-geometry half of `R/diveClassify8spike.R`
#' (dive type 8 of the eight-type "BB8" scheme). For each animal-day it takes the
#' mean position, looks up the civil-twilight and sun-crossing times for that
#' date and position, writes them onto the day's rows, and flags every
#' high-frequency record as day or night.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`, the
#' loadlist/savelist incremental-merge block, the `foreach`/`doMC` cluster, the
#' sourced `daylength.R` helper, beeps, package loading/unloading) has been
#' stripped: this takes a data frame in and returns the same data frame with the
#' new columns appended.
#'
#' @param df Data frame of high-frequency (2-minutely in the original) tag
#'   records, in time order within each animal.
#' @param date Character, name of the date column, one value per day (`Date`,
#'   `POSIXct`, character `"YYYY-MM-DD"`, or days since 1970). Default `"Date"`.
#' @param dateTime Character, name of the record time-stamp column, `POSIXct`.
#'   Default `"DateTimeUTCmin5"` (the pipeline's UTC-5 tag clock).
#' @param lat Character, name of the latitude column, decimal degrees. Default
#'   `"lat"`.
#' @param lon Character, name of the longitude column, decimal degrees. Default
#'   `"lon"`.
#' @param fishID Character, name of the individual-animal identifier column, or
#'   `NULL` (default) when `df` holds a single animal, as in the original
#'   one-file-per-fish pipeline. Supply it if several animals are stacked in one
#'   data frame, otherwise their positions are averaged together within a date.
#' @param tz Character, Olson time zone passed to [suncalc::getSunlightTimes()],
#'   which is what defines "the date" for the lookup. Default
#'   `"America/New_York"`, as in the original.
#' @param displayTz Character, time zone attribute stamped on the four output
#'   time columns. Default `"EST"` (a fixed -5 offset with no summer time),
#'   matching the original. `NULL` keeps `tz`. This changes display only, never
#'   the underlying instants.
#' @param fillDaily One of `"first"` (default) or `"all"`. The original wrote the
#'   five daily values onto the *first row of each day only*, leaving the rest of
#'   that day `NA`, so a 2-minutely record carries ~720 `NA`s per value per day.
#'   `"all"` repeats each value down every row of its day, which is usually what
#'   you want for plotting or joining.
#' @param outCols Character vector of length 6, names of the columns to write, in
#'   order. Default
#'   `c("dawn", "sunrise", "sunset", "dusk", "daylength", "isday")`.
#'
#' @return `df` with six extra columns:
#'   \describe{
#'     \item{`dawn`}{Start of civil twilight (sun at -6 degrees), `POSIXct`.}
#'     \item{`sunrise`}{Sunrise, `POSIXct`.}
#'     \item{`sunset`}{Sunset, `POSIXct`.}
#'     \item{`dusk`}{End of civil twilight (sun at -6 degrees), `POSIXct`.}
#'     \item{`daylength`}{`sunset - sunrise`, numeric, hours.}
#'     \item{`isday`}{Logical, `TRUE` for records between `dawn` and `dusk`
#'       inclusive, `FALSE` otherwise, on every row of a located day.}
#'   }
#'   Days with no position get `NA` throughout. Row order and row count are
#'   unchanged.
#'
#' @section Required input columns:
#' `date`, `dateTime`, `lat`, `lon`; `fishID` only if several animals are stacked.
#'
#' @section Produced columns:
#' `dawn`, `sunrise`, `sunset`, `dusk`, `daylength`, `isday`.
#'
#' @details Requires geolocation to have been added upstream (the
#'   state-space-model track interpolation step of the pipeline), so that every
#'   record carries an interpolated `lat`/`lon`.
#'
#'   Position for the lookup is the mean of the day's non-missing latitudes and
#'   longitudes, as in the original. `NaN` from an all-missing day becomes `NA`
#'   and the day is skipped. The original skipped only days with missing
#'   latitude and passed missing longitudes on to `suncalc`, which returns `NA`
#'   times anyway; this version skips both, for the same result.
#'
#'   `daylength` inherits the auto-chosen units of a `difftime`, which for a
#'   sunset-minus-sunrise difference is hours in every non-polar case. The
#'   original had the same behaviour, via the `daylength()` helper in
#'   `~/Dropbox/Galway/Analysis/R/daylength/daylength.R`.
#'
#'   Non-finite latitudes and longitudes are treated as missing. The original
#'   swept `Inf`/`-Inf` to `NA` across *every* column of the data frame; that
#'   sweep is narrowed here to the columns this function actually reads, so it
#'   cannot quietly alter columns it does not own.
#'
#'   `dawn` and `dusk` are civil twilight, sun at -6 degrees, which is the
#'   elevation Willis et al. (2009) associate with spike dives. They are the
#'   anchors [addSpikeDive()] searches around, so run this first.
#'
#' @references
#' Willis J, Phillips J, Muheim R, Diego-Rasilla FJ, Hobday AJ (2009) Spike dives
#' of juvenile southern bluefin tuna (*Thunnus maccoyii*): a navigational role?
#' *Behavioral Ecology and Sociobiology* 64:57-68.
#'
#' @examples
#' \dontrun{
#' rec <- addSolarTimes(rec)                      # original, first row per day
#' rec <- addSolarTimes(rec, fillDaily = "all")   # every row of every day
#' table(rec$isday)
#' }
#'
#' @seealso `R/diveClassify8spike.R` for the original pipeline version;
#'   [addSpikeDive()] for the dive classification that consumes `dawn` and
#'   `dusk`.
#' @export
addSolarTimes <- function(df,
                          date = "Date",
                          dateTime = "DateTimeUTCmin5",
                          lat = "lat",
                          lon = "lon",
                          fishID = NULL,
                          tz = "America/New_York",
                          displayTz = "EST",
                          fillDaily = c("first", "all"),
                          outCols = c("dawn", "sunrise", "sunset", "dusk",
                                      "daylength", "isday")) {

  fnName <- "addSolarTimes"
  checkCols(df, c(date = date, `date-time` = dateTime,
                  latitude = lat, longitude = lon, fishID = fishID), fnName)
  needPkgs("suncalc", fnName)
  warnOverwrite(df, outCols, fnName)

  fillDaily <- match.arg(fillDaily)
  if (length(outCols) != 6L) stop(fnName, ": `outCols` must be of length 6.")
  if (is.null(displayTz)) displayTz <- tz

  times <- df[[dateTime]]
  if (!inherits(times, "POSIXct")) {
    stop(fnName, ": `", dateTime, "` must be POSIXct, not ", class(times)[1], ".")
  }

  y <- as.numeric(df[[lat]]); y[!is.finite(y)] <- NA_real_
  x <- as.numeric(df[[lon]]); x[!is.finite(x)] <- NA_real_

  dayRows <- groupRows(df, date, fishID)
  if (!length(dayRows)) {
    message(fnName, ": no usable dates; nothing to do.")
    return(df)
  }

  firstRow <- vapply(dayRows, function(r) r[1L], integer(1))
  dayDates <- asDateVec(df[[date]][firstRow], tz, fnName)

  # one position per day: the mean of that day's fixes, as in the original
  mLat <- vapply(dayRows, function(r) mean(y[r], na.rm = TRUE), numeric(1))
  mLon <- vapply(dayRows, function(r) mean(x[r], na.rm = TRUE), numeric(1))
  keep <- which(!is.na(mLat) & !is.na(mLon) & !is.na(dayDates))

  dawnCol     <- .POSIXct(rep(NA_real_, nrow(df)), tz = displayTz)
  sunriseCol  <- dawnCol
  sunsetCol   <- dawnCol
  duskCol     <- dawnCol
  dayLenCol   <- rep(NA_real_, nrow(df))
  isDayCol    <- rep(NA, nrow(df))

  if (length(keep)) {
    # one vectorised lookup for the whole animal, then index into it per day:
    # far cheaper than calling suncalc twice a day
    sun <- suncalc::getSunlightTimes(
      data = data.frame(date = dayDates[keep], lat = mLat[keep], lon = mLon[keep]),
      keep = c("sunrise", "sunset", "dawn", "dusk"),
      tz = tz)

    # suncalc returns the input columns alongside the times; realign rather than
    # trust the row order
    keyIn  <- paste(dayDates[keep], mLat[keep], mLon[keep])
    keyOut <- paste(sun$date, sun$lat, sun$lon)
    if (!identical(keyIn, keyOut)) {
      ord <- match(keyIn, keyOut)
      if (anyNA(ord)) stop(fnName, ": suncalc returned rows that cannot be matched back.")
      sun <- sun[ord, , drop = FALSE]
    }

    dayLen <- as.numeric(sun$sunset - sun$sunrise)   # difftime, units auto: hours

    tn      <- as.numeric(times)
    dawnNum <- as.numeric(sun$dawn)
    duskNum <- as.numeric(sun$dusk)

    for (k in seq_along(keep)) {
      rows <- dayRows[[keep[k]]]
      target <- if (fillDaily == "first") rows[1L] else rows
      dawnCol[target]    <- sun$dawn[k]
      sunriseCol[target] <- sun$sunrise[k]
      sunsetCol[target]  <- sun$sunset[k]
      duskCol[target]    <- sun$dusk[k]
      dayLenCol[target]  <- dayLen[k]
      # inclusive at both ends, matching lubridate's %within%
      isDayCol[rows] <- tn[rows] >= dawnNum[k] & tn[rows] <= duskNum[k]
    }
  }

  df[[outCols[1]]] <- dawnCol
  df[[outCols[2]]] <- sunriseCol
  df[[outCols[3]]] <- sunsetCol
  df[[outCols[4]]] <- duskCol
  df[[outCols[5]]] <- dayLenCol
  df[[outCols[6]]] <- isDayCol
  df
}


#' Split row numbers into animal-days
#'
#' Rows with a missing date, or a missing animal id when `fishID` is supplied,
#' are dropped, matching `aggregate()`'s treatment of `NA` grouping values.
#'
#' @param df Data frame.
#' @param date Character, name of the date column.
#' @param fishID Character, name of the animal id column, or `NULL`.
#'
#' @return Named list of integer row-number vectors, one per animal-day.
#' @keywords internal
groupRows <- function(df, date, fishID = NULL) {
  key <- as.character(df[[date]])
  key[is.na(df[[date]])] <- NA_character_
  if (!is.null(fishID)) {
    fk <- as.character(df[[fishID]])
    key <- paste(fk, key, sep = "\r")
    key[is.na(fk) | is.na(df[[date]])] <- NA_character_
  }
  split(seq_len(nrow(df)), key)
}


#' Coerce a date column to `Date`, whatever it arrived as
#'
#' @param v Vector of dates: `Date`, `POSIXct`, character, or days since 1970.
#' @param tz Character, time zone used when `v` is `POSIXct`.
#' @param fnName Character, name of the calling function.
#'
#' @return A `Date` vector the same length as `v`.
#' @keywords internal
asDateVec <- function(v, tz, fnName = "function") {
  if (inherits(v, "Date")) return(v)
  if (inherits(v, "POSIXct")) return(as.Date(v, tz = tz))
  if (is.numeric(v)) return(as.Date(v, origin = "1970-01-01"))
  out <- try(as.Date(v), silent = TRUE)
  if (inherits(out, "try-error")) {
    stop(fnName, ": cannot coerce the date column to `Date`; supply Date, ",
         "POSIXct, \"YYYY-MM-DD\" character, or days since 1970.")
  }
  out
}
