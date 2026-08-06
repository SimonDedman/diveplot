#' Join isothermal layer depth (mixed layer) statistics onto a tag record
#'
#' Standalone extraction of the core machinery of `R/ILDtableJoinLoop.R`
#' (pipeline step 7). The isothermal layer depth (ILD), i.e. the depth of the
#' mixed layer above the thermocline, is not computed here: it is computed
#' elsewhere from the tags' own temperature-depth profiles (the MATLAB in
#' `R/Lawson thermocline/`) and delivered as a lookup table, one row per animal
#' per time step. This function is the join of that table onto the
#' high-frequency record, plus the dead-sensor blanking that follows it.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, the `RPostgreSQL`
#' connection to `tblfg_diving` on mola.stanford.edu, `readRDS`/`saveRDS`, the
#' loadlist/savelist incremental-merge block, the `foreach`/`doMC` cluster and
#' its `log.txt` sink, `gc()`, beeps, package loading/unloading) has been
#' stripped: this takes a data frame plus the already-fetched lookup table and
#' returns the same data frame with the new columns appended.
#'
#' @param df Data frame of the high-frequency tag record, one row per sample, in
#'   time order within each animal.
#' @param ildTable Data frame, the externally computed ILD lookup table. See the
#'   External data section for its expected shape. **Not** read from disk here:
#'   fetch or load it yourself and pass it in.
#' @param fishID Character, name of the individual-animal identifier column in
#'   `df`. Its values are matched against `ildTable[[ildID]]`, after truncation
#'   by `idChars`. Pass `NULL` if `df` holds a single animal and `ildTable` has
#'   already been subset to it. Default `"fishID"`.
#' @param datetime Character, name of the timestamp column (`POSIXct`), on the
#'   same clock as the table's timestamps. Default `"DateTimeUTCmin5"`.
#' @param date Character, name of the local date column. Used by the dead-sensor
#'   blanking and by the daily fallback join. Pass `NULL` to skip both. Default
#'   `"Date"`.
#' @param depth Character, name of the depth column, metres positive-down. Used
#'   only by the dead-sensor blanking. Pass `NULL` to skip the depth half of it.
#'   Default `"Depth.m."`.
#' @param extTemp Character, name of the external (ambient) temperature column,
#'   degrees C. Used only by the dead-sensor blanking. Pass `NULL` to skip the
#'   temperature half of it. Default `"ExtTemp.C."`.
#' @param ildID Character, name of the animal identifier column in `ildTable`.
#'   Pass `NULL` if the table is already a single animal's. Default `"toppid"`.
#' @param ildDatetime Character, name of the `POSIXct` timestamp column in
#'   `ildTable`. Pass `NULL`, or supply a table where it is all `NA`, for a
#'   daily-only product: the join then falls back to `ildDate`. Default
#'   `"datetime"`.
#' @param ildDate Character, name of the date column in `ildTable`, used for the
#'   daily fallback join. Pass `NULL` to disable the fallback. Default `"date"`.
#' @param idChars Integer or `NULL`. If set, only the first `idChars` characters
#'   of `df[[fishID]]` are used as the join key, reproducing the original's
#'   `substr(i, 1, 7)` extraction of a 7-character TOPP id from the file name.
#'   Set `NULL` to match `fishID` values whole. Default `7L`.
#' @param ildCols Character vector, the value columns to carry across from
#'   `ildTable`. They keep their names, and their types, in `df`. Defaults to
#'   the eleven Blocklab columns.
#' @param deadSensor Logical. `TRUE` (default) blanks the joined columns from
#'   the first fully-missing day of the relevant sensor onwards: once the depth
#'   sensor has died the depth-derived ILD statistics describe nothing, and
#'   likewise for the temperature sensor. See Details.
#' @param deadDepthCols Character vector, the columns blanked when the depth
#'   sensor dies. Intersected with `ildCols`. Defaults to the seven
#'   depth-derived columns.
#' @param deadTempCols Character vector, the columns blanked when the ambient
#'   temperature sensor dies. Intersected with `ildCols`. Defaults to the four
#'   temperature columns.
#' @param broadcast Logical. `FALSE` (default) writes each table value onto the
#'   first record of its hour only, as the original did, leaving every other row
#'   `NA`; the columns are therefore sparse, at the table's own time step.
#'   `TRUE` repeats the value down every record of that hour (or day, for a
#'   daily table). **Do not set `TRUE` if the result feeds
#'   [summariseDayNight()]**: its `ild_dive_cnt_desc_gl_Sum` sums the column
#'   over the day, and repeated values would multiply that sum by the number of
#'   records per time step. Downstream consumers all handle the sparse form:
#'   [addForageDive()] carries it forward with `zoo::na.locf()`, [divePlot()]
#'   with `data.table::nafill()`.
#' @param keepHourFloor Logical, keep the `HourFloor` join key as a column.
#'   Default `FALSE`. See Details.
#' @param ildTz Character or `NULL`. If set, the table's timestamps are
#'   re-labelled with [lubridate::force_tz()] into this zone before matching,
#'   without shifting their clock reading. The escape hatch for a table parsed
#'   in the wrong zone; see the External data section. Default `NULL`, use them
#'   as supplied.
#' @param legacyNoDateFallback Logical. `TRUE` restores the original's
#'   behaviour for an animal whose table rows carry no usable timestamp: no join
#'   at all, every output column `NA`. `FALSE` (default) falls back to a
#'   date-level join for those rows. See the Corrected behaviour section of
#'   Details.
#' @param verbose Logical, report the match rate, the animals absent from
#'   `ildTable`, and the dead-sensor dates found. Default `FALSE`.
#'
#' @return `df` with the `ildCols` appended (eleven columns by default), plus
#'   `HourFloor` if `keepHourFloor = TRUE`. With `broadcast = FALSE` these hold
#'   a value only on the first record of each matched hour and are `NA`
#'   elsewhere, which is the form the rest of the pipeline expects. Animals
#'   absent from `ildTable`, and dates beyond the end of the table, get `NA`
#'   throughout, typed to match the table's own columns. Row order and row count
#'   are unchanged.
#'
#' @section Required input columns:
#' `datetime`; `fishID` unless `NULL`; `date`, `depth`, and `extTemp` unless
#' `deadSensor = FALSE` (`date` is also needed for the daily fallback join).
#'
#' @section Produced columns:
#' `ild_depth_gl`, `ild_dive_cnt_gl`, `ild_dive_cnt_desc_gl`, `min_depth_gl`,
#' `max_depth_gl`, `mean_depth_gl`, `ild_temp_gl`, `min_temp_gl`,
#' `max_temp_gl`, `mean_temp_gl`, `mean_sst_gl`; optionally `HourFloor`.
#'
#' @section External data required:
#' `ildTable`: a data frame of ILD statistics, **one row per animal per time
#' step**, at whatever step the product was computed on (six-hourly in the
#' Blocklab data, i.e. 00:00, 06:00, 12:00, and 18:00 local; daily products are
#' also handled). Required columns:
#' \describe{
#'   \item{`toppid`}{Animal identifier, matched against `df[[fishID]]`
#'     truncated to `idChars`. In the original it was derived as
#'     `substr(eventid, 1, 7)`.}
#'   \item{`datetime`}{`POSIXct` timestamp of the time step, on the same clock
#'     as `df[[datetime]]`. May be `NA` throughout for a daily product, in which
#'     case `date` is used instead.}
#'   \item{`date`}{`Date` (or `"YYYY-MM-DD"` character) of the time step, used
#'     for the daily fallback join.}
#'   \item{`ild_depth_gl`}{Isothermal layer depth, metres positive-down: the
#'     quantity the whole step exists for.}
#'   \item{`ild_dive_cnt_gl`, `ild_dive_cnt_desc_gl`}{Integer counts of dives
#'     through the ILD in that window, all crossings and descending crossings
#'     respectively.}
#'   \item{`min_depth_gl`, `max_depth_gl`, `mean_depth_gl`}{Depth summaries for
#'     the window, metres.}
#'   \item{`ild_temp_gl`}{Temperature at the isothermal layer depth, degrees C.}
#'   \item{`min_temp_gl`, `max_temp_gl`, `mean_temp_gl`}{Ambient temperature
#'     summaries for the window, degrees C.}
#'   \item{`mean_sst_gl`}{Mean sea surface temperature for the window,
#'     degrees C.}
#' }
#' Any extra columns are ignored. In the original the table was the TOPP
#' database's `tblfg_diving`, fetched whole and prepared as:
#' \preformatted{
#' con <- connectTOPP()                      # RPostgreSQL, mola.stanford.edu
#' ild <- dplyr::collect(dplyr::tbl(con, "tblfg_diving"))
#' DBI::dbDisconnect(con)
#' ild$datetime <- as.POSIXct(paste(ild$date, ild$time),
#'                            tz = "America/New_York",
#'                            format = "\%Y-\%m-\%d \%H:\%M:\%S")
#' ild$toppid <- substr(ild$eventid, 1, 7)
#' }
#' Note the trap in that last-but-one step, which is why `ildTz` exists: the tag
#' record is on a fixed UTC-5 clock, whereas `"America/New_York"` observes
#' daylight saving, so a table parsed that way sits an hour out for half the
#' year and those rows silently fail to match. Parse the table with a fixed
#' offset (`tz = "EST"`), or pass `ildTz = "EST"` to relabel it here, and check
#' the match rate with `verbose = TRUE`.
#'
#' @details Upstream: the extraction and interpolation steps that produce
#'   `DateTimeUTCmin5`, `Depth.m.`, and `ExtTemp.C.`. Nothing else is needed,
#'   and geolocation is not: despite the `_gl` suffix these are the tag's own
#'   profile statistics, not a remote-sensed product.
#'
#'   Matching. Both sides are floored to the hour ([lubridate::floor_date()]),
#'   so a table timestamp of 06:00 attaches to the record that opens the 06:00
#'   hour. The join is by first match, so a table carrying duplicate
#'   animal-timestamp rows cannot duplicate rows of `df`; a warning is issued if
#'   any are found. Records in hours the table does not cover, whole animals it
#'   does not contain, and dates past its end are all left `NA`.
#'
#'   Dead sensors. A day on which every depth reading is `NA` is taken as the
#'   day the depth sensor died, and from that date onwards `deadDepthCols` are
#'   blanked for that animal; the same for ambient temperature and
#'   `deadTempCols`. The test is per animal, and the blanking is permanent from
#'   the first such day, so a mid-record gap of one whole day is treated as
#'   death. That is the original's rule, kept: cross-check against
#'   `NaPctDepth24h` from [summariseDayNight()] if a record looks truncated.
#'   `NA` dates never satisfy `>=` and so are never blanked, matching the
#'   original's `which()`-based indexing.
#'
#'   \strong{Corrected behaviour.} The original built its joined object,
#'   `jointmp`, inside `if (all(!is.na(subtracktmp$datetime)))`, with a comment
#'   noting that `date` was being retained "in case ILD calcs only daily in
#'   which case time is NA" — but no branch was ever written for that case. A
#'   single `NA` timestamp among an animal's table rows therefore left `jointmp`
#'   undefined, and the code fell straight through to `jointmp %>%
#'   group_by(Date)`: an error under `foreach(.errorhandling = "pass")` that
#'   silently skipped the fish, or, in the sequential version the file also
#'   offers, a group-by on the *previous* fish's `jointmp`, which then got saved
#'   under this fish's name. This version does what the comment intended: rows
#'   of the table with a usable timestamp join by hour, rows without join by
#'   date, and an animal is only all-`NA` if the table genuinely has nothing for
#'   it. Set `legacyNoDateFallback = TRUE` to suppress the date fallback and
#'   return all-`NA` columns for such animals, which reproduces the original's
#'   intent without reproducing its undefined-object behaviour.
#'
#'   Two smaller departures, neither of which changes a value the pipeline
#'   declares. The original saved its `HourFloor` join key into the output file
#'   with all but the first record of each hour set to `NA`, where step 15
#'   (`R/diveClassify1transit.R`, [addTransitMetrics()]) and
#'   [addForageDive()] later write a complete `HourFloor`; here the key is
#'   dropped unless `keepHourFloor = TRUE`, and is written complete when it is
#'   kept. And an animal missing from the table got columns of logical `NA` in
#'   the original, rather than `NA` of the table's own types; here the types
#'   always match, so rbinding fish together cannot change a column's class.
#'
#' @examples
#' \dontrun{
#' # ildTable fetched once, outside the per-fish loop
#' ild <- readRDS("tblfg_diving.Rds")
#' rec <- addILD(rec, ildTable = ild, ildTz = "EST", verbose = TRUE)
#'
#' # a single fish, whose fishID is already the toppid
#' rec <- addILD(rec, ildTable = ild, fishID = NULL, idChars = NULL)
#'
#' # sparse by design: one value per six hours
#' sum(!is.na(rec$ild_depth_gl)) / nrow(rec)
#' }
#'
#' @seealso `R/ILDtableJoinLoop.R` for the original pipeline version;
#'   [summariseDayNight()], [addForageDive()], and [divePlot()] for the
#'   consumers of these columns.
#' @export
addILD <- function(df,
                   ildTable,
                   fishID = "fishID",
                   datetime = "DateTimeUTCmin5",
                   date = "Date",
                   depth = "Depth.m.",
                   extTemp = "ExtTemp.C.",
                   ildID = "toppid",
                   ildDatetime = "datetime",
                   ildDate = "date",
                   idChars = 7L,
                   ildCols = c("ild_depth_gl", "ild_dive_cnt_gl",
                               "ild_dive_cnt_desc_gl", "min_depth_gl",
                               "max_depth_gl", "mean_depth_gl", "ild_temp_gl",
                               "min_temp_gl", "max_temp_gl", "mean_temp_gl",
                               "mean_sst_gl"),
                   deadSensor = TRUE,
                   deadDepthCols = c("ild_depth_gl", "ild_dive_cnt_gl",
                                     "ild_dive_cnt_desc_gl", "min_depth_gl",
                                     "max_depth_gl", "mean_depth_gl",
                                     "ild_temp_gl"),
                   deadTempCols = c("min_temp_gl", "max_temp_gl",
                                    "mean_temp_gl", "mean_sst_gl"),
                   broadcast = FALSE,
                   keepHourFloor = FALSE,
                   ildTz = NULL,
                   legacyNoDateFallback = FALSE,
                   verbose = FALSE) {

  fnName <- "addILD"
  checkCols(df, c(datetime = datetime), fnName)
  checkCols(df, list(fishID = fishID, date = date, depth = depth,
                     `external temp` = extTemp), fnName)
  needPkgs("lubridate", fnName)

  if (missing(ildTable)) {
    stop(fnName, ": `ildTable` is required. See the External data section of ?addILD.")
  }
  if (!is.data.frame(ildTable)) {
    stop(fnName, ": `ildTable` must be a data.frame (or data.table / tibble), not ",
         class(ildTable)[1], ".")
  }
  wantTbl <- c(ildID, ildDatetime, ildDate, ildCols)
  missTbl <- wantTbl[!wantTbl %in% names(ildTable)]
  # ildDatetime / ildDate may legitimately be absent: one of the two suffices
  hasTblTime <- !is.null(ildDatetime) && ildDatetime %in% names(ildTable)
  hasTblDate <- !is.null(ildDate) && ildDate %in% names(ildTable)
  missTbl <- setdiff(missTbl, c(ildDatetime, ildDate))
  if (length(missTbl)) {
    stop(fnName, ": column(s) not found in `ildTable`: ",
         paste(missTbl, collapse = ", "), ".\n",
         "  Columns present: ", paste(names(ildTable), collapse = ", "))
  }
  if (!hasTblTime && !hasTblDate) {
    stop(fnName, ": `ildTable` needs at least one of `", ildDatetime, "` (timestamp) or `",
         ildDate, "` (date) to join on.")
  }

  outCols <- c(ildCols, if (keepHourFloor) "HourFloor")
  warnOverwrite(df, outCols, fnName)

  original <- df
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  ildTable <- as.data.frame(ildTable, stringsAsFactors = FALSE)
  n <- nrow(df)
  if (!n) return(matchClass(df, original))

  tm <- df[[datetime]]
  if (!inherits(tm, c("POSIXct", "POSIXt"))) {
    stop(fnName, ": column `", datetime, "` must be POSIXct, not ", class(tm)[1], ".")
  }
  hourFloor <- lubridate::floor_date(tm, unit = "hour")

  # join keys, as character so one match() call covers id and time together
  idc <- if (is.null(fishID)) rep("1", n) else as.character(df[[fishID]])
  if (!is.null(fishID) && !is.null(idChars)) idc <- substr(idc, 1L, idChars)
  tblId <- if (is.null(ildID)) rep("1", nrow(ildTable)) else as.character(ildTable[[ildID]])

  tblHour <- if (hasTblTime) {
    tt <- ildTable[[ildDatetime]]
    if (!inherits(tt, c("POSIXct", "POSIXt")) && !all(is.na(tt))) {
      stop(fnName, ": column `", ildDatetime, "` of `ildTable` must be POSIXct, not ",
           class(tt)[1], ".")
    }
    if (inherits(tt, c("POSIXct", "POSIXt"))) {
      if (!is.null(ildTz)) tt <- lubridate::force_tz(tt, tzone = ildTz)
      lubridate::floor_date(tt, unit = "hour")
    } else rep(as.POSIXct(NA), nrow(ildTable))
  } else rep(as.POSIXct(NA), nrow(ildTable))

  keyOf <- function(id, when) paste0(id, "|", as.character(as.numeric(when)))

  # --- hourly join ---------------------------------------------------------
  idx <- rep(NA_integer_, n)          # row of ildTable each row of df takes
  viaDate <- rep(FALSE, n)
  useT <- !is.na(tblHour) & !is.na(tblId)
  if (any(useT)) {
    tk <- keyOf(tblId[useT], tblHour[useT])
    if (anyDuplicated(tk)) {
      warning(fnName, ": `ildTable` has ", sum(duplicated(tk)),
              " duplicate animal-timestamp row(s); the first of each is used.",
              call. = FALSE)
    }
    m <- match(keyOf(idc, hourFloor), tk)
    idx <- which(useT)[m]
    idx[is.na(hourFloor) | is.na(idc)] <- NA_integer_
  }

  # --- daily fallback, for table rows with no usable timestamp -------------
  # the case the original's retained `date` column anticipated but never handled
  useD <- rep(FALSE, nrow(ildTable))
  if (hasTblDate) useD <- is.na(tblHour) & !is.na(tblId) & !is.na(ildTable[[ildDate]])
  if (legacyNoDateFallback && any(useD)) {
    # original: an animal with any NA timestamp never reached the join at all
    idx[!is.na(idc) & idc %in% unique(tblId[useD])] <- NA_integer_
  } else if (any(useD) && !is.null(date)) {
    tkD <- paste0(tblId[useD], "|", as.character(ildTable[[ildDate]][useD]))
    dkD <- paste0(idc, "|", as.character(df[[date]]))
    mD <- match(dkD, tkD)
    fill <- is.na(idx) & !is.na(mD) & !is.na(idc) & !is.na(df[[date]])
    idx[fill] <- which(useD)[mD[fill]]
    viaDate[fill] <- TRUE
  }

  # --- which rows actually receive the value -------------------------------
  # the original NA'd duplicated HourFloor values before joining, so only the
  # first record of each hour carries the value: the columns are meant to be
  # sparse, at the table's own time step
  if (broadcast) {
    keep <- !is.na(idx)
  } else {
    firstHour <- !duplicated(keyOf(idc, hourFloor))
    firstDate <- if (is.null(date)) firstHour else
      !duplicated(paste0(idc, "|", as.character(df[[date]])))
    keep <- !is.na(idx) & ifelse(viaDate, firstDate, firstHour)
  }
  idx[!keep] <- NA_integer_

  if (!any(keep)) {
    warning(fnName, ": no rows of `df` matched `ildTable`. Check that `",
            if (is.null(fishID)) "fishID" else fishID, "` matches `",
            if (is.null(ildID)) "ildID" else ildID,
            "` (see `idChars`) and that the two timestamp ",
            "columns are on the same clock (see `ildTz`).", call. = FALSE)
  } else if (verbose) {
    message(fnName, ": matched ", sum(keep), " of ", n, " rows (",
            round(100 * sum(keep) / n, 2), "%), ", sum(viaDate & keep),
            " of them by date.")
    absent <- setdiff(unique(idc[!is.na(idc)]), unique(tblId))
    if (length(absent)) {
      message(fnName, ": no `ildTable` rows for: ", paste(absent, collapse = ", "), ".")
    }
  }

  for (cc in ildCols) {
    v <- ildTable[[cc]]
    out <- rep(v[NA_integer_], n)     # typed NA, so classes survive an rbind
    ok <- !is.na(idx)
    out[ok] <- v[idx[ok]]
    df[[cc]] <- out
  }
  if (keepHourFloor) df[["HourFloor"]] <- hourFloor

  # --- NA out summary data from the day a sensor died ----------------------
  if (deadSensor && !is.null(date)) {
    dead <- list(depth = list(col = depth, out = intersect(deadDepthCols, ildCols)),
                 temp  = list(col = extTemp, out = intersect(deadTempCols, ildCols)))
    dfDate <- df[[date]]
    for (a in unique(idc)) {
      rows <- if (is.na(a)) which(is.na(idc)) else which(!is.na(idc) & idc == a)
      if (!length(rows)) next
      dts <- dfDate[rows]
      lev <- sort(unique(dts[!is.na(dts)]))
      if (!length(lev)) next
      dayF <- factor(as.character(dts), levels = as.character(lev))
      for (d in dead) {
        if (is.null(d$col) || !length(d$out)) next
        # a day of entirely NA readings: min(NA, na.rm = TRUE) gave Inf in the
        # original, and the first Inf marked the death of the sensor
        hasData <- vapply(split(!is.na(df[[d$col]][rows]), dayF), any, logical(1))
        k <- which(!hasData)
        if (!length(k)) next
        deadFrom <- lev[k[1]]
        hit <- rows[which(dts >= deadFrom)]      # which(): NA dates drop out
        if (length(hit)) df[hit, d$out] <- NA
        if (verbose) {
          message(fnName, ": ", a, " ", d$col, " all-NA from ",
                  as.character(deadFrom), "; blanked ", length(hit), " rows of ",
                  paste(d$out, collapse = ", "), ".")
        }
      }
    }
  }

  matchClass(df, original)
}
