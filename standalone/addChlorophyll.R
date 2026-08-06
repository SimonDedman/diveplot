#' Append satellite chlorophyll-a at each position and date
#'
#' Standalone extraction of the core machinery of `Blocklab-work/ChlAppend.R`
#' (step 11 of the pipeline). For each row, looks up a gridded chlorophyll-a
#' product at the animal's position on that date and returns the concentration
#' in mg m^-3.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the `loadlistcompare` savelist/difflist block, the `AllDailies` update-by-
#' reference dance, `<<-` globals, `install.packages()` on load, beeps, package
#' unloading) has been stripped: this takes a data frame in and returns the same
#' data frame with `ChlA` appended.
#'
#' Unlike the original it does **not** touch the network unless you ask it to.
#' The chlorophyll product is an argument, exactly as the GEBCO grid is an
#' argument to [addBathymetry()]; `fetch = TRUE` is an explicit opt-in to
#' querying ERDDAP.
#'
#' @param df Data frame with latitude, longitude, and date columns. One row per
#'   animal-day in the original, but the high-frequency record works too: see
#'   Granularity under Details.
#' @param lat Character, name of the latitude column, decimal degrees. Default
#'   `"lat"`.
#' @param lon Character, name of the longitude column, decimal degrees, -180 to
#'   180 (the convention of the CoastWatch chlorophyll products). Default
#'   `"lon"`.
#' @param date Character, name of the date column. `Date`, `POSIXct`,
#'   `"YYYY-MM-DD"` character, or days since 1970 all work. Default `"Date"`.
#' @param fishID Character, name of the individual-animal column. Used only for
#'   grouping by `carryForward` and as a default join key when `chl` is a data
#'   frame. Pass `NULL` if you have none. Default `"fishID"`.
#' @param chl The chlorophyll product, pre-loaded. One of:
#'   \describe{
#'     \item{a 3-D numeric array}{longitude x latitude x time, as
#'       `ncdf4::ncvar_get()` returns it. Supply `chlLon`, `chlLat`, `chlTime`.}
#'     \item{a 2-D numeric matrix}{longitude x latitude, a single composite or a
#'       climatology. Supply `chlLon` and `chlLat`; `chlTime` is ignored.}
#'     \item{a `terra::SpatRaster`}{one layer per composite. Times come from
#'       `terra::time()` unless `chlTime` is given.}
#'     \item{a data frame}{of values already extracted, joined on `chlJoinBy`.
#'       This is the useful half of the original's incremental-merge block: an
#'       archived `AllDailies_ChlA.Rds` re-joined by `fishID` and `Date`.}
#'   }
#'   `NULL` (default) means no local product; combine with `fetch = TRUE`.
#' @param chlLon Numeric vector of the grid's longitudes. Ascending or
#'   descending, both handled.
#' @param chlLat Numeric vector of the grid's latitudes. Satellite products
#'   usually run north to south; descending axes are handled.
#' @param chlTime Vector of the grid's composite dates, one per slice of the
#'   third dimension (or per raster layer). Coerced with the same rules as
#'   `date`, so a numeric axis is read as *days* since 1970: NetCDF time is
#'   normally *seconds* since 1970, which you must convert first, as in the
#'   examples. Times landing outside 1900-2200 are rejected rather than used.
#' @param chlValue Character, name of the value column when `chl` is a data
#'   frame. Default `"ChlA"`.
#' @param chlJoinBy Named character vector of join keys when `chl` is a data
#'   frame: names are columns of `df`, values the matching columns of `chl`.
#'   `NULL` (default) uses `fishID` + `date` if both frames have them, otherwise
#'   `lon` + `lat` + `date`.
#' @param joinDigits Integer, decimal places numeric join keys are rounded to
#'   before matching, so two stores of the same coordinate still meet. Default
#'   `4` (about 11 m).
#' @param maxTimeDiff Numeric, maximum number of days between a row's date and
#'   the nearest composite before the value is set to `NA`. Default `8`, the
#'   composite length of both original products. `Inf` disables the check.
#' @param latBounds Numeric length 2, the product's latitude limits. Rows
#'   outside get `NA` and are never sent to ERDDAP. Default
#'   `c(-89.97918, 89.979164)`, the bounds hard-coded in the original.
#' @param lonBounds Numeric length 2, the product's longitude limits. Default
#'   `c(-180, 180)`. `NULL` skips the check.
#' @param carryForward Numeric, maximum gap in days over which the last observed
#'   value is carried forward within an animal, filling the cloud gaps that make
#'   8-day composites patchy. Default `0`, no filling, matching the original
#'   (whose `zoo::na.locf()` interpolation line was commented out).
#' @param fetch Logical. `FALSE` (default) means the function never touches the
#'   network. `TRUE` queries ERDDAP via `rerddapXtracto::rxtracto()` for every
#'   row still `NA` after the local lookup. **This makes network calls**, is slow
#'   (the original recorded 46 minutes for 6,922 points), and needs `rerddap`
#'   and `rerddapXtracto` installed. Failures warn and leave `NA`; they never
#'   abort the run.
#' @param datasets Data frame of ERDDAP datasets to query, in priority order,
#'   with columns `dataset`, `start`, and `end` (`NA` end = open-ended, clipped
#'   to whatever coverage the server advertises). Defaults to the original's
#'   two: SeaWiFS `erdSW2018chla8day` for 1997-09-02 to 2003-01-04, then MODIS
#'   Aqua `erdMH1chla8day` from 2003-01-05 on. Only used when `fetch = TRUE`.
#' @param erddapUrl Character, ERDDAP server. Default
#'   `"https://coastwatch.pfeg.noaa.gov/erddap/"` (the original used `http`).
#' @param parameter Character, the variable to extract. Default `"chlorophyll"`
#'   (Chlorophyll Concentration, OCI Algorithm, mg m^-3).
#' @param xlen,ylen Numeric, the size in degrees of the box averaged around each
#'   point. Default `0`, i.e. nearest cell, as in the original.
#' @param retries Integer, extra attempts per chunk after the first fails.
#'   Default `3`. The original had no retry logic at all; a crash lost the run.
#' @param retryWait Numeric, seconds to wait between attempts. Default `5`.
#' @param chunkSize Integer, points per `rxtracto()` call. Default `500`.
#'   Smaller chunks localise a server failure to 500 points instead of 30,000.
#' @param clearCache Logical, call `rerddap::cache_delete_all()` before
#'   fetching. Default `FALSE`. The original always did, which fixes corrupt
#'   NetCDF reads but deletes the user's whole rerddap cache as a side effect.
#' @param verbose Logical, report progress and show `rxtracto()`'s progress bar.
#'   Default `FALSE`.
#' @param legacyBounds Logical. `TRUE` restores the original's behaviour of
#'   applying `latBounds` only to dates in the last dataset's window. Default
#'   `FALSE`; see "Corrected behaviour".
#' @param legacyNoEndBound Logical. `TRUE` restores the original's behaviour of
#'   sending dates past the last dataset's coverage to the server anyway.
#'   Default `FALSE`; see "Corrected behaviour".
#' @param outCol Character, name of the column to write. Default `"ChlA"`.
#'
#' @return `df` with one extra column, `ChlA` (numeric, mg m^-3). Rows with a
#'   missing or out-of-bounds position, a date outside the product's coverage,
#'   or a cloud-obscured cell get `NA`. `NaN`, which is what both the ERDDAP
#'   extraction and a masked grid cell return for "no data", is converted to
#'   `NA`. Row count and row order are unchanged.
#'
#' @section Required input columns:
#' `lat`, `lon`, `date`.
#'
#' @section Produced columns:
#' `ChlA`.
#'
#' @section External data required:
#' A gridded chlorophyll-a product covering the track in space and time. The
#' original used two NASA OBPG 8-day, ~4 km composites served by NOAA
#' CoastWatch: `erdSW2018chla8day` (SeaWiFS, 1997-09-02 to 2010-12-15) for dates
#' before 2003-01-05, and `erdMH1chla8day` (MODIS Aqua, 2003-01-05 onwards)
#' after. Either can be downloaded once as NetCDF and passed as `chl`, which is
#' far faster than one point query per row and leaves no network dependency in
#' the analysis. Griddap subsets:
#' <https://coastwatch.pfeg.noaa.gov/erddap/griddap/erdMH1chla8day.html>.
#'
#' @details
#' Requires geolocation upstream (the state-space-model track interpolation,
#' `MolaExtractedLoadLoop.R` / `DiveInterpolateLoop.R`), which is what supplies
#' `lat` and `lon`. Nothing downstream in this repository consumes `ChlA`.
#'
#' Helpers are shared across `standalone/`: this uses `nearestIndex()` from
#' `addBathymetry.R` and `asDateVec()` from `addSolarTimes.R`, so source the
#' whole directory rather than this file alone.
#'
#' \strong{Granularity.} The original ran on `AllDailies_DST.Rds`, one row per
#' animal-day, because an 8-day 4 km composite cannot resolve anything finer;
#' the README's note for the neighbouring steps is "do daily then interpolate".
#' This version accepts either granularity. The grid lookup is vectorised over
#' the whole column, so running it on the 2-minutely record costs little; the
#' fetch path reduces the request to unique longitude-latitude-date triples,
#' which for this pipeline is exactly the set of animal-days, then maps the
#' answers back to every row of that day. That is the "daily then interpolate"
#' pattern done in one step, and it is why no separate interpolation argument
#' exists. `carryForward` fills across days with no valid composite, which is a
#' different problem, and is off by default.
#'
#' \strong{Network access.} Deliberately opt-in. A function that silently
#' contacts a remote server is untestable, unreproducible, and fails in ways the
#' caller cannot anticipate, so the default path reads only what you hand it.
#' With `fetch = TRUE` the ERDDAP queries are chunked, retried, and wrapped: an
#' unreachable server, a missing dataset, or a chunk that fails every attempt
#' produces a warning and `NA` values, never an error, so a long run over
#' thousands of points is never lost to one bad response.
#'
#' \strong{Corrected behaviour.}
#' \describe{
#'   \item{`legacyBounds`}{The original tested `lat` against the products'
#'     -89.97918 to 89.979164 limits only when building `datespost`, the
#'     post-2003 subset. Pre-2003 rows skipped the test, so an out-of-range
#'     latitude went to the server and errored the whole run. The bounds are a
#'     property of the grid, not of the date, so they are now applied to every
#'     row. `legacyBounds = TRUE` restores the date-dependent test.}
#'   \item{`legacyNoEndBound`}{`datespost` was `Date >= "2003-01-05"` with no
#'     upper limit, so dates past the dataset's coverage were sent to ERDDAP.
#'     This is the failure annotated at the top of the original ("last 63
#'     datetime out of bounds, erddap stops at 2010-12-15"). Each dataset's
#'     window is now clipped to the coverage the server advertises, so
#'     out-of-coverage rows come back `NA` instead of killing the run.
#'     `legacyNoEndBound = TRUE` restores the unbounded request.}
#' }
#' Two further changes are not numerical, so they carry no `legacy` switch:
#' `rerddap::cache_delete_all(force = TRUE)`, an unconditional wipe of the
#' user's rerddap cache, is now behind `clearCache`; and the brute-force retry
#' loop the README asks for is the `retries` / `retryWait` / `chunkSize`
#' arguments rather than a hard-coded `for (i in 1:1000000000)`.
#'
#' @references
#' NASA Goddard Space Flight Center, Ocean Biology Processing Group. Sea-viewing
#' Wide Field-of-view Sensor (SeaWiFS) and Moderate Resolution Imaging
#' Spectroradiometer (MODIS) Aqua Chlorophyll Data, OCI algorithm.
#'
#' Mendelssohn R (2023) *rerddapXtracto: Extracts Environmental Data from ERD's
#' ERDDAP Web Service*. R package.
#'
#' NOAA CoastWatch xyt matchup tutorial:
#' <https://coastwatch.pfeg.noaa.gov/projects/r/xyt-matchup.html>
#'
#' @examples
#' \dontrun{
#' # 1. Pre-loaded NetCDF array: the recommended route, no network at run time
#' nc  <- ncdf4::nc_open("erdMH1chla8day.nc")
#' arr <- ncdf4::ncvar_get(nc, "chlorophyll")          # lon x lat x time
#' daily <- addChlorophyll(daily,
#'                         chl     = arr,
#'                         chlLon  = ncdf4::ncvar_get(nc, "longitude"),
#'                         chlLat  = ncdf4::ncvar_get(nc, "latitude"),
#'                         chlTime = as.Date(as.POSIXct(
#'                           ncdf4::ncvar_get(nc, "time"),
#'                           origin = "1970-01-01", tz = "UTC")))
#'
#' # 2. Same thing as a raster
#' daily <- addChlorophyll(daily, chl = terra::rast("erdMH1chla8day.nc"))
#'
#' # 3. Re-join an archived extraction: the original's merge block, minus the I/O
#' old <- readRDS("AllDailies_ChlA.Rds")[, c("fishID", "Date", "ChlA")]
#' daily <- addChlorophyll(daily, chl = old)
#'
#' # 4. Fill what the archive missed from ERDDAP. Makes network calls, slow.
#' daily <- addChlorophyll(daily, chl = old, fetch = TRUE, verbose = TRUE)
#' }
#'
#' @seealso `Blocklab-work/ChlAppend.R` for the original pipeline version;
#'   [addBathymetry()] for the same external-lookup pattern against a static
#'   grid; [addTransitMetrics()] for the other consumers of `lat` / `lon`.
#' @export
addChlorophyll <- function(df,
                           lat = "lat",
                           lon = "lon",
                           date = "Date",
                           fishID = "fishID",
                           chl = NULL,
                           chlLon = NULL,
                           chlLat = NULL,
                           chlTime = NULL,
                           chlValue = "ChlA",
                           chlJoinBy = NULL,
                           joinDigits = 4L,
                           maxTimeDiff = 8,
                           latBounds = c(-89.97918, 89.979164),
                           lonBounds = c(-180, 180),
                           carryForward = 0,
                           fetch = FALSE,
                           datasets = data.frame(
                             dataset = c("erdSW2018chla8day", "erdMH1chla8day"),
                             start   = as.Date(c("1997-09-02", "2003-01-05")),
                             end     = as.Date(c("2003-01-04", NA)),
                             stringsAsFactors = FALSE),
                           erddapUrl = "https://coastwatch.pfeg.noaa.gov/erddap/",
                           parameter = "chlorophyll",
                           xlen = 0,
                           ylen = 0,
                           retries = 3L,
                           retryWait = 5,
                           chunkSize = 500L,
                           clearCache = FALSE,
                           verbose = FALSE,
                           legacyBounds = FALSE,
                           legacyNoEndBound = FALSE,
                           outCol = "ChlA") {

  fnName <- "addChlorophyll"
  checkCols(df, c(latitude = lat, longitude = lon, date = date), fnName)
  if (!is.null(fishID) && !fishID %in% names(df)) fishID <- NULL
  if (carryForward > 0 && is.null(fishID)) {
    warning(fnName, ": no animal id column, so carryForward fills across the ",
            "whole frame as if it were one track.", call. = FALSE)
  }
  warnOverwrite(df, outCol, fnName)

  if (is.null(chl) && !fetch) {
    stop(fnName, ": no chlorophyll product supplied. Pass a pre-loaded grid, ",
         "raster, or lookup table as `chl` (see the External data section of ",
         "?addChlorophyll), or set fetch = TRUE to query ERDDAP over the network.")
  }

  # work on a plain data.frame; class is restored on the way out
  original <- df
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  n <- nrow(df)
  out <- rep(NA_real_, n)

  x <- as.numeric(df[[lon]])
  y <- as.numeric(df[[lat]])
  y[!is.na(y) & (y > 90 | y < -90)] <- NA_real_    # impossible values, fixed upstream one day
  d <- asDateVec(df[[date]], tz = "UTC", fnName)
  dn <- as.numeric(d)

  # Bounds are a property of the grid, so they apply to every row. Under
  # legacyBounds only rows in the final dataset's window are tested, as in the
  # original's datespost.
  inb <- rep(TRUE, n)
  if (!is.null(latBounds)) inb <- inb & y >= latBounds[1] & y <= latBounds[2]
  if (!is.null(lonBounds)) inb <- inb & x >= lonBounds[1] & x <= lonBounds[2]
  inb[is.na(inb)] <- FALSE
  if (legacyBounds && !is.null(datasets) && nrow(datasets)) {
    tested <- !is.na(d) & d >= as.Date(datasets$start[nrow(datasets)])
    inb <- inb | !tested
  }

  use <- which(!is.na(x) & !is.na(y) & !is.na(dn) & inb)

  if (!length(use)) {
    message(fnName, ": no rows have a usable position and date; nothing to do.")
    df[[outCol]] <- out
    return(matchClass(df, original))
  }

  # ---- local product ------------------------------------------------------
  if (!is.null(chl)) {

    if (is.array(chl)) {
      if (is.null(chlLon) || is.null(chlLat)) {
        stop(fnName, ": `chlLon` and `chlLat` are required when `chl` is an array.")
      }
      dims <- dim(chl)
      if (dims[1] != length(chlLon) || dims[2] != length(chlLat)) {
        stop(fnName, ": dim(chl) = ", paste(dims, collapse = "x"),
             " does not match length(chlLon) = ", length(chlLon),
             " and length(chlLat) = ", length(chlLat), ".")
      }
      i <- chlNearest(x[use], chlLon)
      j <- chlNearest(y[use], chlLat)

      if (length(dims) == 2L) {
        out[use] <- chl[cbind(i, j)]
      } else if (length(dims) == 3L) {
        if (is.null(chlTime)) {
          stop(fnName, ": `chlTime` is required when `chl` has a time dimension.")
        }
        tv <- chlAxisDays(chlTime, fnName)
        if (length(tv) != dims[3]) {
          stop(fnName, ": length(chlTime) = ", length(tv),
               " does not match the third dimension of `chl` (", dims[3], ").")
        }
        k <- chlNearest(dn[use], tv)
        far <- abs(dn[use] - tv[k]) > maxTimeDiff
        far[is.na(far)] <- TRUE          # an NA composite date is not a match
        v <- chl[cbind(i, j, k)]
        v[far] <- NA_real_
        out[use] <- v
      } else {
        stop(fnName, ": `chl` must have 2 (lon x lat) or 3 (lon x lat x time) ",
             "dimensions, not ", length(dims), ".")
      }

    } else if (inherits(chl, "SpatRaster")) {
      needPkgs("terra", fnName)
      nl <- terra::nlyr(chl)
      if (nl == 1L) {
        k <- rep(1L, length(use))
      } else {
        tv <- if (!is.null(chlTime)) chlTime else terra::time(chl)
        if (is.null(tv) || all(is.na(tv))) {
          stop(fnName, ": `chl` has ", nl, " layers but no layer times. ",
               "Set terra::time(chl), or pass `chlTime`.")
        }
        tv <- chlAxisDays(tv, fnName)
        k <- chlNearest(dn[use], tv)
        far <- abs(dn[use] - tv[k]) > maxTimeDiff
        far[is.na(far)] <- TRUE          # an NA layer date is not a match
        k[far] <- NA_integer_
      }
      xy <- cbind(x[use], y[use])
      for (kk in unique(k[!is.na(k)])) {
        sel <- which(k == kk)
        got <- terra::extract(chl[[kk]], xy[sel, , drop = FALSE])
        out[use[sel]] <- as.numeric(got[[ncol(got)]])
      }

    } else if (is.data.frame(chl)) {
      if (!chlValue %in% names(chl)) {
        stop(fnName, ": `chl` is a data frame with no `", chlValue, "` column. ",
             "Columns present: ", paste(names(chl), collapse = ", "))
      }
      if (is.null(chlJoinBy)) {
        keyCols <- if (!is.null(fishID) && all(c(fishID, date) %in% names(chl))) {
          c(fishID, date)
        } else if (all(c(lon, lat, date) %in% names(chl))) {
          c(lon, lat, date)
        } else {
          stop(fnName, ": cannot work out how to join `chl`. It needs either ",
               "`", paste(c(fishID, date), collapse = "` + `"), "` or `",
               paste(c(lon, lat, date), collapse = "` + `"), "`, or pass ",
               "`chlJoinBy` explicitly.")
        }
        chlJoinBy <- stats::setNames(keyCols, keyCols)
      }
      checkCols(df, stats::setNames(names(chlJoinBy), names(chlJoinBy)), fnName)
      checkCols(chl, stats::setNames(unname(chlJoinBy), unname(chlJoinBy)), fnName)
      lookupKey <- chlKey(chl, unname(chlJoinBy), joinDigits)
      if (anyDuplicated(lookupKey)) {
        warning(fnName, ": `chl` has ", sum(duplicated(lookupKey)),
                " duplicate join keys; the first match wins.", call. = FALSE)
      }
      m <- match(chlKey(df[use, names(chlJoinBy), drop = FALSE],
                        names(chlJoinBy), joinDigits),
                 lookupKey)
      out[use] <- as.numeric(chl[[chlValue]][m])

    } else {
      stop(fnName, ": `chl` must be a numeric array, a terra SpatRaster, or a ",
           "data frame of extracted values, not ", class(chl)[1], ".")
    }

    out[is.nan(out)] <- NA_real_
    if (verbose) {
      message(fnName, ": local product filled ", sum(!is.na(out)), " of ", n, " rows.")
    }
  }

  # ---- optional ERDDAP fallback -------------------------------------------
  if (fetch) {
    todo <- use[is.na(out[use])]
    if (length(todo)) {
      # one query per unique position-day, not per row: for the high-frequency
      # record that collapses to the animal-days the original worked on
      key <- paste(x[todo], y[todo], dn[todo], sep = "\r")
      uq <- !duplicated(key)
      got <- chlFetchErddap(lon = x[todo][uq], lat = y[todo][uq], date = d[todo][uq],
                            datasets = datasets, url = erddapUrl,
                            parameter = parameter, xlen = xlen, ylen = ylen,
                            retries = retries, retryWait = retryWait,
                            chunkSize = chunkSize, clearCache = clearCache,
                            clipToCoverage = !legacyNoEndBound, verbose = verbose,
                            fnName = fnName)
      out[todo] <- got[match(key, key[uq])]
      out[is.nan(out)] <- NA_real_
    }
  }

  if (carryForward > 0) {
    grp <- if (is.null(fishID)) rep("all", n) else as.character(df[[fishID]])
    out <- chlCarryForward(out, dn, grp, carryForward)
  }

  df[[outCol]] <- out
  matchClass(df, original)
}


#' Index of the nearest value in a grid axis, whatever its direction
#'
#' Wraps [nearestIndex()] (from `addBathymetry.R`, which assumes an ascending
#' axis) for the descending latitude axes and single-slice grids that satellite
#' products routinely have.
#'
#' @param x Numeric vector of query values.
#' @param grid Numeric vector of axis values, any order.
#'
#' @return Integer vector of indices into `grid`, same length as `x`.
#' @keywords internal
chlNearest <- function(x, grid) {
  n <- length(grid)
  if (n == 0L) stop("chlNearest: empty grid axis.")
  if (n == 1L) return(rep(1L, length(x)))
  o <- order(grid)
  if (identical(as.integer(o), seq_len(n))) return(nearestIndex(x, grid))
  o[nearestIndex(x, grid[o])]
}


#' Coerce a composite-time axis to days since 1970, catching the seconds trap
#'
#' `ncdf4::ncvar_get(nc, "time")` returns seconds since 1970 for these products,
#' which read as days would put every composite tens of thousands of years out.
#' Rather than guess, reject anything outside 1900-2200.
#'
#' @param v The time axis: `Date`, `POSIXct`, character, or days since 1970.
#' @param fnName Character, calling function, for the error message.
#'
#' @return Numeric vector of days since 1970.
#' @keywords internal
chlAxisDays <- function(v, fnName = "addChlorophyll") {
  out <- as.numeric(asDateVec(v, tz = "UTC", fnName))
  fin <- out[is.finite(out)]
  if (length(fin) && (max(fin) > 84000 || min(fin) < -25567)) {   # 2199-12-31 / 1900-01-01
    stop(fnName, ": the composite times land outside 1900-2200. A numeric ",
         "`chlTime` is read as days since 1970, but NetCDF time is usually ",
         "seconds since 1970. Convert first: ",
         "as.Date(as.POSIXct(tt, origin = \"1970-01-01\", tz = \"UTC\")).")
  }
  out
}


#' Build a matching key from a set of columns
#'
#' Numeric keys are rounded and formatted so that two stores of the same
#' coordinate match despite floating-point noise; dates are normalised to
#' `"YYYY-MM-DD"` so a `Date` matches a `POSIXct` of the same day.
#'
#' @param d Data frame.
#' @param cols Character vector of column names.
#' @param digits Integer, decimal places for numeric columns.
#'
#' @return Character vector, one key per row of `d`.
#' @keywords internal
chlKey <- function(d, cols, digits = 4L) {
  parts <- lapply(cols, function(cc) {
    v <- d[[cc]]
    if (inherits(v, "Date") || inherits(v, "POSIXt")) {
      format(as.Date(v))
    } else if (is.numeric(v)) {
      formatC(round(v, digits), format = "f", digits = digits)
    } else {
      as.character(v)
    }
  })
  do.call(paste, c(parts, list(sep = "\r")))
}


#' Carry the last observed value forward across short gaps, within animal
#'
#' 8-day composites are cloud-patchy, so a day can have a valid position and no
#' chlorophyll. This fills such days from the most recent observed value, but
#' only if that value is no more than `maxGap` days old. Fills never chain: the
#' gap is always measured from a real observation.
#'
#' @param value Numeric vector of values, with `NA` for gaps.
#' @param day Numeric vector of dates as days since 1970.
#' @param grp Character vector of animal ids.
#' @param maxGap Numeric, maximum gap in days.
#'
#' @return `value` with fillable gaps filled, in the original row order.
#' @keywords internal
chlCarryForward <- function(value, day, grp, maxGap) {
  grp[is.na(grp)] <- "\rNA\r"
  o <- order(grp, day)
  v <- value[o]
  dd <- day[o]
  gg <- grp[o]
  pos <- seq_along(v)
  src <- stats::ave(ifelse(is.na(v), 0L, pos), gg, FUN = cummax)
  fillable <- which(is.na(v) & src > 0L)
  if (length(fillable)) {
    s <- src[fillable]
    gap <- dd[fillable] - dd[s]
    ok <- !is.na(gap) & gap <= maxGap
    v[fillable[ok]] <- v[s[ok]]
  }
  value[o] <- v
  value
}


#' Extract chlorophyll from ERDDAP, chunked and retried
#'
#' **Makes network calls.** Only ever reached from [addChlorophyll()] with
#' `fetch = TRUE`. Every failure mode (server down, dataset renamed, a chunk
#' that fails every attempt) warns and returns `NA` for the affected points
#' rather than erroring, so a long extraction is never lost wholesale.
#'
#' @param lon,lat Numeric vectors of positions.
#' @param date `Date` vector, same length.
#' @param datasets Data frame with `dataset`, `start`, `end`.
#' @param url Character, ERDDAP server.
#' @param parameter Character, variable name.
#' @param xlen,ylen Numeric, box size in degrees.
#' @param retries Integer, extra attempts after the first failure.
#' @param retryWait Numeric, seconds between attempts.
#' @param chunkSize Integer, points per request.
#' @param clearCache Logical, wipe the rerddap cache first.
#' @param clipToCoverage Logical, clip each dataset's window to the time range
#'   the server advertises.
#' @param verbose Logical, progress messages and progress bar.
#' @param fnName Character, calling function, for messages.
#'
#' @return Numeric vector of values, same length as `lon`.
#' @keywords internal
chlFetchErddap <- function(lon, lat, date, datasets, url, parameter,
                           xlen = 0, ylen = 0, retries = 3L, retryWait = 5,
                           chunkSize = 500L, clearCache = FALSE,
                           clipToCoverage = TRUE, verbose = FALSE,
                           fnName = "addChlorophyll") {

  needPkgs(c("rerddap", "rerddapXtracto"), fnName)
  out <- rep(NA_real_, length(lon))
  if (clearCache) try(rerddap::cache_delete_all(force = TRUE), silent = TRUE)

  for (r in seq_len(nrow(datasets))) {
    ds <- as.character(datasets$dataset[r])
    st <- as.Date(datasets$start[r])
    en <- as.Date(datasets$end[r])

    info <- tryCatch(rerddap::info(ds, url = url), error = function(e) e)
    if (inherits(info, "error")) {
      warning(fnName, ": could not reach dataset ", ds, " (", conditionMessage(info),
              "); those dates stay NA.", call. = FALSE)
      next
    }

    # the original sent dates past the dataset's coverage and crashed on them
    if (clipToCoverage) {
      srv <- chlErddapMaxDate(info)
      if (!is.na(srv) && (is.na(en) || srv < en)) en <- srv
    }

    want <- which(!is.na(date) & date >= st & (is.na(en) | date <= en) & is.na(out))
    if (!length(want)) next
    if (verbose) {
      message(fnName, ": getting ", length(want), " points from ", ds,
              " (", st, " to ", if (is.na(en)) "open" else format(en), ").")
    }

    chunks <- split(want, ceiling(seq_along(want) / max(1L, chunkSize)))
    for (ch in chunks) {
      res <- NULL
      for (attempt in seq_len(max(1L, retries + 1L))) {
        res <- tryCatch(
          rerddapXtracto::rxtracto(info,
                                   parameter = parameter,
                                   xcoord = lon[ch],
                                   ycoord = lat[ch],
                                   tcoord = date[ch],
                                   xlen = xlen,
                                   ylen = ylen,
                                   progress_bar = verbose),
          error = function(e) e)
        if (!inherits(res, "error")) break
        if (attempt <= retries && retryWait > 0) Sys.sleep(retryWait)
      }
      if (inherits(res, "error") || is.null(res)) {
        warning(fnName, ": ", length(ch), " points failed against ", ds,
                " after ", retries + 1L, " attempts (",
                if (inherits(res, "error")) conditionMessage(res) else "empty response",
                "); they stay NA.", call. = FALSE)
        next
      }
      nm <- paste("mean", parameter)
      v <- if (!is.null(res[[nm]])) res[[nm]] else res[[grep("^mean", names(res))[1]]]
      if (length(v) == length(ch)) {
        out[ch] <- as.numeric(v)
      } else {
        warning(fnName, ": ", ds, " returned ", length(v), " values for ",
                length(ch), " points; that chunk stays NA.", call. = FALSE)
      }
    }
  }
  out
}


#' Last date an ERDDAP dataset covers, from its metadata
#'
#' @param info An `rerddap::info()` object.
#'
#' @return A `Date`, or `NA` if the metadata cannot be parsed.
#' @keywords internal
chlErddapMaxDate <- function(info) {
  tryCatch({
    tt <- info$alldata$time
    v <- tt$value[tt$attribute_name == "actual_range"][1]
    secs <- as.numeric(strsplit(v, ",")[[1]])
    as.Date(as.POSIXct(max(secs, na.rm = TRUE), origin = "1970-01-01", tz = "UTC"))
  }, error = function(e) as.Date(NA), warning = function(w) as.Date(NA))
}
