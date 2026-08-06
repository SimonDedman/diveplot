#' Append movement / transit metrics to a daily track
#'
#' Standalone extraction of the core machinery of `R/diveClassify1transit.R`
#' (dive type 1 of the eight-type "BB8" scheme: transition / transit / travel).
#' Computes per-step movement metrics for each animal: distance travelled, the
#' same distance expressed in body lengths, relative turn angle, absolute
#' compass bearing, and a rolling linearity index.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the loadlist/savelist incremental-merge block, `<<-` globals, beeps, package
#' loading/unloading) has been stripped: this takes a data frame in and returns
#' the same data frame with the new columns appended.
#'
#' @param df Data frame with one row per animal-day, in time order within each
#'   animal.
#' @param fishID Character, name of the individual-animal identifier column.
#'   Metrics are computed within each animal independently. Default `"fishID"`.
#' @param date Character, name of the date column (`Date` or `POSIXct`). Default
#'   `"Date"`.
#' @param lat Character, name of the latitude column, decimal degrees. Default
#'   `"lat"`.
#' @param lon Character, name of the longitude column, decimal degrees. Default
#'   `"lon"`.
#' @param age Character, name of the age column in years, used to back-calculate
#'   body length via a von Bertalanffy growth function. Pass `NULL` to skip
#'   `FishLengthCm` and `StepLengthBL`. Default `"age"`.
#' @param vbgf Named list of von Bertalanffy parameters `Linf` (asymptotic
#'   length, cm), `K` (growth coefficient) and `t0` (age at zero length, years).
#'   Defaults are the Atlantic bluefin tuna values of Restrepo et al. (2010):
#'   `Linf = 314.9`, `K = 0.089`, `t0 = -1.13`.
#' @param roll Integer, window size in days for the rolling linearity index.
#'   Default `5`.
#' @param crsIn Numeric EPSG code of the input coordinates. Default `4326`
#'   (WGS84 lon/lat).
#' @param crsProj Numeric EPSG code of the equal-area projection used for step
#'   lengths and turn angles. Default `6931` (WGS84 / NSIDC EASE-Grid 2.0 North),
#'   whose units are metres. Use a projection appropriate to your study area.
#'
#' @return `df` with six extra columns:
#'   \describe{
#'     \item{`li5day`}{Rolling linearity index, 0 (tortuous) to 1 (linear).}
#'     \item{`StepLengthKm`}{Distance from the previous position, km.}
#'     \item{`StepLengthBL`}{The same distance in body lengths per day.}
#'     \item{`TurnAngleRelDeg`}{Turn angle relative to the previous heading,
#'       -180 to 180 degrees.}
#'     \item{`TurnAngleAzimDeg`}{Absolute bearing of the new heading, clockwise
#'       from north but **signed**, -180 to 180 degrees, because the original
#'       called [amt::direction_abs()] with `full_circle = FALSE`. Due north is
#'       0, east 90, west -90. Add 360 to the negatives for a 0 to 360 compass
#'       bearing.}
#'     \item{`FishLengthCm`}{Body length back-calculated from `age`, cm.}
#'   }
#'   Rows with missing latitude or longitude, and the first row of each animal,
#'   get `NA`. Row order is unchanged.
#'
#' @section Required input columns:
#' `fishID`, `date`, `lat`, `lon`; `age` optionally, for the body-length columns.
#'
#' @section Produced columns:
#' `li5day`, `StepLengthKm`, `StepLengthBL`, `TurnAngleRelDeg`,
#' `TurnAngleAzimDeg`, `FishLengthCm`.
#'
#' @details Requires geolocation and age to have been added upstream (the
#'   state-space-model track interpolation step of the pipeline). Latitudes
#'   outside [-90, 90] are treated as missing. Animals with fewer than two valid
#'   positions are skipped; the linearity index needs more than `roll` positions.
#'
#'   `StepLengthKm` and `TurnAngleRelDeg` come from [amt::steps()] on the track
#'   projected to `crsProj`; `TurnAngleAzimDeg` from [amt::direction_abs()] on
#'   the unprojected lon/lat track.
#'
#'   Downstream, `StepLengthKm` and `TurnAngleRelDeg` are the inputs to the
#'   k-means path clustering in [addPathCluster()].
#'
#' @references
#' Restrepo VR et al. (2010) Updated estimate of the growth curve of Western
#' Atlantic bluefin tuna. *Aquatic Living Resources* 23:335-342.
#'
#' Horton TW et al. (2019) Tracking Atlantic bluefin tuna from foraging grounds
#' off the west coast of Ireland. *ICES Journal of Marine Science*.
#'
#' @examples
#' \dontrun{
#' daily <- addTransitMetrics(daily)
#' hist(daily$StepLengthKm)              # Horton 2019: 93% of days < 125 km
#' mean(daily$StepLengthBL / 24 / 60 / 60, na.rm = TRUE)   # body lengths / second
#' }
#'
#' @seealso `R/diveClassify1transit.R` for the original pipeline version;
#'   [liRolling()] for the linearity index; [addPathCluster()] for the
#'   downstream behavioural clustering.
#' @export
addTransitMetrics <- function(df,
                              fishID = "fishID",
                              date = "Date",
                              lat = "lat",
                              lon = "lon",
                              age = "age",
                              vbgf = list(Linf = 314.9, K = 0.089, t0 = -1.13),
                              roll = 5,
                              crsIn = 4326,
                              crsProj = 6931) {

  fnName <- "addTransitMetrics"
  checkCols(df, c(fishID = fishID, date = date, latitude = lat, longitude = lon), fnName)
  if (!is.null(age)) checkCols(df, c(age = age), fnName)
  needPkgs("amt", fnName)

  outCols <- c("li5day", "StepLengthKm", "StepLengthBL",
               "TurnAngleRelDeg", "TurnAngleAzimDeg", "FishLengthCm")
  warnOverwrite(df, outCols, fnName)

  # work on a plain data.frame: `df[rows, "col"] <- value` does not do what we
  # want on a data.table. Class is restored on the way out.
  original <- df
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  for (cc in outCols) df[[cc]] <- NA_real_

  y <- as.numeric(df[[lat]])
  x <- as.numeric(df[[lon]])
  y[!is.na(y) & (y > 90 | y < -90)] <- NA_real_   # impossible values, fixed upstream one day
  valid <- which(!is.na(x) & !is.na(y))

  if (!length(valid)) {
    message(fnName, ": all rows are missing latitude or longitude; nothing to do.")
    return(matchClass(df, original))
  }

  ids <- df[[fishID]]
  for (id in unique(ids[valid])) {

    rows <- valid[ids[valid] == id]
    if (length(rows) < 2) next   # a track needs at least 2 points

    sub <- data.frame(x = x[rows], y = y[rows], t = df[[date]][rows])

    if (length(rows) > roll) {
      df[rows, "li5day"] <- liRolling(sub, coords = c("x", "y"), roll = roll, crs = crsIn)
    }

    # step lengths and relative turn angles, from the projected track
    trackProj <- amt::transform_coords(
      amt::mk_track(sub, .x = x, .y = y, .t = t, crs = crsIn),
      crs_to = crsProj)
    stps <- amt::steps(trackProj)

    # results start at the second row, so pad the front with NA
    df[rows, "StepLengthKm"]    <- c(NA_real_, stps$sl_ / 1000)   # crsProj units are metres
    df[rows, "TurnAngleRelDeg"] <- c(NA_real_, stps$ta_ * 180 / pi)

    # absolute compass bearing, from the unprojected lon/lat track
    trackGeo <- amt::mk_track(sub, .x = x, .y = y, .t = t, crs = crsIn)
    azim <- as.numeric(amt::as_degree(
      amt::direction_abs(trackGeo, full_circle = FALSE, zero_dir = "N",
                         lonlat = TRUE, clockwise = TRUE)))
    azim <- azim[-length(azim)]                  # drop the trailing NA
    df[rows, "TurnAngleAzimDeg"] <- c(NA_real_, azim)

    # body length from age, then step length in body lengths per day
    if (!is.null(age)) {
      ageI <- as.numeric(df[[age]][rows])
      lengthCm <- vbgf$Linf * (1 - exp(-vbgf$K * (ageI - vbgf$t0)))
      df[rows, "FishLengthCm"] <- lengthCm
      # 1 km/day = 1000 m/day = 100000 cm/day
      df[rows, "StepLengthBL"] <- (df[rows, "StepLengthKm"] * 1e5) / lengthCm
    }
  }

  matchClass(df, original)
}
