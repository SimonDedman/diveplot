#' Append mesoscale eddy membership and within-eddy position
#'
#' Standalone extraction of the core machinery of
#' `R/EddyAppendAVISO3_LongFiles.R`. For each position, finds the AVISO
#' altimetry-derived mesoscale eddy whose effective contour encloses the animal
#' on that date, and records the eddy's identity, the animal's distance from the
#' eddy centre, and the eddy's rotational speed and sea-surface-height anomaly
#' interpolated to the animal's radial position between centre and edge.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `nc_open`/`readRDS`/
#' `saveRDS`, the time-chunked loop over eight netCDF files, the
#' loadlist/savelist incremental-merge block, the `AllDailies` data.table
#' update-by-reference dance, the commented-out minutely interpolation, the
#' exploratory `ggplot` chunks, `gc()`, and beeps) has been stripped: this takes
#' a data frame in, plus the eddy catalogue as an argument, and returns the same
#' data frame with the new columns appended.
#'
#' @param df Data frame of animal positions, one row per position (typically one
#'   row per fish-day).
#' @param lat Character, name of the latitude column, decimal degrees. Default
#'   `"lat"`.
#' @param lon Character, name of the longitude column, decimal degrees,
#'   -180/180. Default `"lon"`.
#' @param date Character, name of the date column. Default `"Date"`. Compared to
#'   the eddy catalogue's own date column with `==`, so the two must be the same
#'   class and resolution (the catalogue is daily, so `Date` not `POSIXct`).
#' @param fishID Character, name of the animal identifier column, or `NULL`.
#'   Default `"fishID"`. Not used in the matching itself, only for progress
#'   messages when `verbose = TRUE` and by `legacySingleMatchSkip`.
#' @param anticyclonic Data frame, or list of data frames, of anticyclonic eddy
#'   observations; see the External data section. `NULL` (default) if you have
#'   none.
#' @param cyclonic As `anticyclonic`, for cyclonic eddies. Their `amplitude` and
#'   `effective_contour_height` are sign-inverted on the way in, so that a
#'   single signed SSH metric is produced: anticyclones positive, cyclones
#'   negative. At least one of `anticyclonic` and `cyclonic` must be supplied.
#' @param eddyLat,eddyLon Character, names of the eddy centre latitude and
#'   longitude columns in the catalogue. Defaults `"latitude"`, `"longitude"`.
#'   In the original these hold AVISO's `latitude_max`/`longitude_max`, the
#'   extremum of the inner contour, not the best-fit-circle centre.
#' @param eddyDate Character, name of the eddy catalogue date column. Default
#'   `"Date"`.
#' @param eddyTrack Character, name of the eddy trajectory identifier column.
#'   Default `"track"`. AVISO's untracked files have no `track` variable; the
#'   original filled it with `NA`, so this column may be all `NA`.
#' @param eddyContour Character, name of the list column holding each eddy's
#'   effective contour. Default `"e_c_lonlat"`.
#' @param eddyContourHeight Character, name of the effective-contour SSH column,
#'   metres. Default `"effective_contour_height"`.
#' @param eddyAmplitude Character, name of the amplitude column, metres, the SSH
#'   difference between the eddy extremum and its effective contour. Default
#'   `"amplitude"`.
#' @param eddySpeedProfile Character, name of the list column holding each
#'   eddy's radial speed profile, m/s, running from the effective contour
#'   *inwards* to the smallest contour. Default `"uavg_profile"`.
#' @param nSamples Integer or `NULL`. Expected number of points in each radial
#'   profile, and so the number of equally spaced points laid along the
#'   centre-to-edge line. `NULL` (default) takes it per eddy from
#'   `length(uavg_profile)`; give a number to assert it instead, and the call
#'   errors if any eddy disagrees. It is 50 for the META3.1exp delayed-time
#'   files and 20 for the META3.2exp near-real-time ones, which the original
#'   hard-coded per input file and would silently recycle if it guessed wrong.
#' @param crsGeographic Numeric EPSG code of the geographic CRS the input
#'   coordinates are in. Default `4326` (WGS84).
#' @param crsProjected Numeric EPSG code of an equal-area projected CRS in
#'   metres, used for all distance work. Default `6931` (NSIDC EASE-Grid 2.0
#'   North), which is only valid in the northern hemisphere: a warning is issued
#'   if any position is south of the equator. Use `6932` for the south, or a
#'   local equal-area CRS.
#' @param wrapLon Logical. `TRUE` (default) wraps eddy centre and contour
#'   longitudes into [-180, 180) before use. The AVISO files ship longitudes in
#'   0:360 with excursions to -47 and 373, and the original spent three lines
#'   per variable fixing this. Set `FALSE` if your catalogue is already clean.
#' @param dropFillContours Logical. `TRUE` (default) drops eddies whose contour
#'   is entirely at latitude 0 or entirely at longitude 180, the netCDF fill
#'   value, roughly 5 percent of rows in the original. As in the original.
#' @param legacySingleMatchSkip Logical, default `FALSE`. See "Corrected
#'   behaviour".
#' @param legacyHullCentroid Logical, default `FALSE`. See "Corrected
#'   behaviour".
#' @param verbose Logical, default `FALSE`. Message per date processed.
#' @param outCols Character vector of length 6, names of the columns to write.
#'   Default `c("eddy_speed", "eddy_track", "eddy_cyclonicAmp",
#'   "EdCentroidDist", "EdCentroidDistProp", "EddySpeedAmp")`.
#'
#' @return `df` with six extra columns. Rows with no enclosing eddy, or with
#'   missing coordinates or date, get `NA` in all six. Row order and row count
#'   are unchanged.
#'
#' @section Required input columns:
#' `lat`, `lon`, `date`.
#'
#' @section Optional input columns:
#' `fishID`.
#'
#' @section Produced columns:
#' \describe{
#'   \item{`eddy_speed`}{Numeric, m/s. The eddy's circum-average rotational
#'     speed at the animal's radial position, read off `uavg_profile`.}
#'   \item{`eddy_track`}{Numeric. AVISO trajectory identification number of the
#'     matched eddy, `NA` for untracked eddies.}
#'   \item{`eddy_cyclonicAmp`}{Numeric, metres. Sea surface height at the
#'     animal's radial position, linearly interpolated from the eddy extremum
#'     (`effective_contour_height + amplitude`) at the centre to
#'     `effective_contour_height` at the edge. Positive for anticyclones,
#'     negative for cyclones. Despite the name inherited from the AVISO2 version
#'     of the script this is no longer `cyclonic_type * amplitude`.}
#'   \item{`EdCentroidDist`}{Numeric, metres (not km, despite the pipeline
#'     README), distance from the animal to the eddy centre.}
#'   \item{`EdCentroidDistProp`}{Numeric, 0 at the centre and 1 at the edge:
#'     `EdCentroidDist` as a proportion of the centre-to-edge distance in the
#'     animal's direction. Not in the original, which is why it is expressed as
#'     a separate column rather than folded into `EdCentroidDist`.}
#'   \item{`EddySpeedAmp`}{Numeric, `eddy_speed * eddy_cyclonicAmp`. Physically
#'     meaningless units, but a single field whose sign gives polarity and whose
#'     magnitude gives "big and fast", used for single-panel plots.}
#' }
#'
#' @section External data required:
#' The AVISO/CMEMS Mesoscale Eddy Trajectory Atlas, passed in as `anticyclonic`
#' and `cyclonic`. Each is either one data frame or a list of data frames, which
#' are row-bound; the atlas ships as six delayed-time files (long, short, and
#' untracked, times cyclonic and anticyclonic) plus two near-real-time files,
#' hence the list. One row per eddy observation, i.e. per eddy per day, with:
#'
#' \describe{
#'   \item{`track`}{Numeric trajectory id, or all `NA` for the untracked files.}
#'   \item{`latitude`, `longitude`}{Numeric, decimal degrees, the eddy centre.
#'     The original used AVISO's `latitude_max`/`longitude_max`.}
#'   \item{`Date`}{The observation date, same class as `df[[date]]`. AVISO
#'     stores it as days since 1950-01-01.}
#'   \item{`effective_contour_height`}{Numeric, metres, SSH on the effective
#'     contour.}
#'   \item{`amplitude`}{Numeric, metres, positive as shipped, SSH difference
#'     between the eddy extremum and the effective contour.}
#'   \item{`uavg_profile`}{List column; each element a numeric vector of speeds
#'     in m/s at equally spaced radii running from the effective contour inwards
#'     to the smallest contour (50 values delayed-time, 20 near-real-time).}
#'   \item{`e_c_lonlat`}{List column; each element a two-column data frame or
#'     matrix of the effective contour vertices, longitude first then latitude,
#'     or with columns named `lon`/`lat`. AVISO stores these as
#'     `effective_contour_longitude`/`effective_contour_latitude`, one column
#'     per eddy, so they need transposing on the way out of `ncdf4::ncvar_get`.}
#' }
#'
#' Extra columns are ignored. Subset the catalogue to your track's bounding box
#' and date range before calling: the original opened 7 GB netCDF files and
#' indexed them down before doing anything else, and the pipeline README's note
#' that this step "needs memory" refers to that subsetting, not to the matching.
#'
#' Sources: <https://www.aviso.altimetry.fr/en/data/products/value-added-products/global-mesoscale-eddy-trajectory-product.html>
#'
#' @details Requires geolocation to have been added upstream (the state-space
#'   model track step, `HIF_SDA_process.R`, and the daily frame assembled by
#'   `MolaExtractedLoadLoop.R`). Nothing else in the pipeline is needed: the
#'   match uses only position and date.
#'
#'   Algorithm, per date present in both `df` and the catalogue: build the convex
#'   hull of each eddy's effective contour, test which hulls contain the animal's
#'   position, and if more than one does, keep the eddy whose centre is nearest.
#'   Then find the contour vertex nearest the animal, lay `nSamples` equally
#'   spaced points along the line from the eddy centre to that vertex, and take
#'   the values at whichever of those points is nearest the animal.
#'   `uavg_profile` runs edge-to-centre and the line runs centre-to-edge, so the
#'   profile is reversed before sampling, as in the original.
#'
#'   Convex hulls, rather than the contour polygons themselves, are used because
#'   that is what the original did; AVISO's effective contours are close to
#'   convex (mean shape error against a best-fit circle is 33 percent), so the
#'   difference is small, but it makes membership marginally more generous.
#'
#'   Performance: the cost is dominated by projecting the contour vertices and
#'   building the hulls, both of which scale with the number of eddy
#'   observations, so subsetting the catalogue is worth far more than any
#'   parallelism. The original looped animal-then-date; this loops over dates
#'   only, since `fishID` plays no part in the matching, which for a
#'   one-row-per-fish-day frame gives identical results with far fewer
#'   subsetting operations.
#'
#' @section Corrected behaviour:
#' Two bugs in the original are fixed by default.
#'
#' 1. The original wrapped its whole radial-profile block in
#'    `if (nrow(fishNearEddies) > 1)`, a workaround for a `vctrs`
#'    `vec_cast.Date.Date()` error thrown by `dplyr::left_join` when the matched
#'    table had a single row. Any animal that overlapped an eddy on exactly one
#'    day therefore silently received no eddy data at all. Those animals are now
#'    processed like any other. `legacySingleMatchSkip = TRUE` restores the skip,
#'    blanking all outputs for any animal with exactly one matched row, and
#'    requires `fishID`.
#'
#' 2. The original used two different eddy centres. It chose between overlapping
#'    eddies, and measured `EdCentroidDist`, using `sf::st_centroid()` of the
#'    convex hull, but then built the centre-to-edge line from the catalogue's
#'    `longitude`/`latitude`. So the reported distance did not belong to the
#'    radial profile it was reported alongside, and for a lopsided contour the
#'    two centres can be tens of kilometres apart. Both now use the catalogue
#'    centre. `legacyHullCentroid = TRUE` restores the hull centroid for the
#'    nearest-eddy choice and for `EdCentroidDist`, leaving the profile sampling
#'    on the catalogue centre, exactly as the original did.
#'
#' Note also that the immediately preceding version of the script,
#' `EddyAppendAVISO3.R`, negated `amplitude` and `effective_contour_height` for
#' *anticyclonic* rather than cyclonic files, and built the contour tibble with
#' latitude in the first column so every hull came out transposed. Both were
#' already fixed in `EddyAppendAVISO3_LongFiles.R`, the version extracted here,
#' so no legacy argument reproduces them.
#'
#' @references
#' Pegliasco, C., Delepoulle, A., Mason, E., Morrow, R., Faugere, Y., and
#' Dibarboure, G. (2022). META3.1exp: a new global mesoscale eddy trajectory
#' atlas derived from altimetry. Earth System Science Data 14, 1087-1107.
#'
#' Gaube, P., Braun, C.D., Lawson, G.L., McGillicuddy, D.J., Della Penna, A.,
#' Skomal, G.B., Fischer, C., and Thorrold, S.R. (2018). Mesoscale eddies
#' influence the movements of mature female white sharks in the Gulf Stream and
#' Sargasso Sea. Scientific Reports 8, 7363.
#'
#' @examples
#' \dontrun{
#' # catalogue assembled from the AVISO netCDFs, one list element per file,
#' # already subset to the track's bounding box and dates
#' daily <- addEddy(daily,
#'                  anticyclonic = anticycloneList,
#'                  cyclonic     = cycloneList)
#'
#' # a single already-combined table of anticyclones, southern hemisphere
#' daily <- addEddy(daily, anticyclonic = ac, crsProjected = 6932)
#' }
#'
#' @seealso `R/EddyAppendAVISO3_LongFiles.R` for the original pipeline version,
#'   and `R/EddyAppend.R` for the superseded AVISO2 buffered-circle version.
#'   `addBathymetry()` for the other external-lookup step.
#' @export
addEddy <- function(df,
                    lat = "lat",
                    lon = "lon",
                    date = "Date",
                    fishID = "fishID",
                    anticyclonic = NULL,
                    cyclonic = NULL,
                    eddyLat = "latitude",
                    eddyLon = "longitude",
                    eddyDate = "Date",
                    eddyTrack = "track",
                    eddyContour = "e_c_lonlat",
                    eddyContourHeight = "effective_contour_height",
                    eddyAmplitude = "amplitude",
                    eddySpeedProfile = "uavg_profile",
                    nSamples = NULL,
                    crsGeographic = 4326,
                    crsProjected = 6931,
                    wrapLon = TRUE,
                    dropFillContours = TRUE,
                    legacySingleMatchSkip = FALSE,
                    legacyHullCentroid = FALSE,
                    verbose = FALSE,
                    outCols = c("eddy_speed", "eddy_track", "eddy_cyclonicAmp",
                                "EdCentroidDist", "EdCentroidDistProp",
                                "EddySpeedAmp")) {

  fnName <- "addEddy"
  checkCols(df, c(latitude = lat, longitude = lon, date = date), fnName)
  needPkgs(c("sf"), fnName)
  warnOverwrite(df, outCols, fnName)

  if (length(outCols) != 6L) stop(fnName, ": `outCols` must be length 6.")
  if (is.null(anticyclonic) && is.null(cyclonic)) {
    stop(fnName, ": at least one of `anticyclonic` and `cyclonic` is required. ",
         "See the External data section of ?addEddy.")
  }
  if (legacySingleMatchSkip && is.null(fishID)) {
    stop(fnName, ": `legacySingleMatchSkip = TRUE` needs `fishID`, ",
         "since the behaviour it restores is per-animal.")
  }
  if (!is.null(fishID)) checkCols(df, c(fishID = fishID), fnName)

  original <- df
  n <- nrow(df)

  y <- as.numeric(df[[lat]])
  x <- as.numeric(df[[lon]])
  y[!is.na(y) & (y > 90 | y < -90)] <- NA_real_
  d <- df[[date]]

  out <- list(eddy_speed         = rep(NA_real_, n),
              eddy_track         = rep(NA_real_, n),
              eddy_cyclonicAmp   = rep(NA_real_, n),
              EdCentroidDist     = rep(NA_real_, n),
              EdCentroidDistProp = rep(NA_real_, n))

  ok <- !is.na(x) & !is.na(y) & !is.na(d)
  if (!any(ok)) {
    # the original's "all new days missing latitude data, nothing to do" branch
    if (verbose) message(fnName, ": no rows with position and date; nothing to do.")
    return(appendEddyCols(original, out, outCols))
  }
  if (crsProjected == 6931 && any(y[ok] < 0)) {
    warning(fnName, ": positions south of the equator with crsProjected = 6931 ",
            "(EASE-Grid 2.0 North). Distances there are unusable; use 6932 or a ",
            "local equal-area CRS.", call. = FALSE)
  }

  eddyCols <- c(track = eddyTrack, latitude = eddyLat, longitude = eddyLon,
                date = eddyDate, contourHeight = eddyContourHeight,
                amplitude = eddyAmplitude, speedProfile = eddySpeedProfile,
                contour = eddyContour)

  ec <- rbindEddyTables(list(anticyclonic = anticyclonic, cyclonic = cyclonic),
                        eddyCols, fnName)
  # AVISO ships amplitude as a positive magnitude for both polarities; cyclones
  # depress SSH, so invert them to give one signed field. Anticyclones stay
  # positive. Sign convention as in Gaube et al. 2018.
  ec$contourHeight[ec$isCyclonic] <- -ec$contourHeight[ec$isCyclonic]
  ec$amplitude[ec$isCyclonic]     <- -ec$amplitude[ec$isCyclonic]

  # date subset first: the cheapest cut, and the one the original added late
  # (2022-03-04, "may halve filesizes & processing times")
  ec <- subsetEddyCat(ec, which(ec$date %in% d[ok]))
  if (!nrowEddyCat(ec)) {
    if (verbose) message(fnName, ": no eddy observations on any date in `df`.")
    return(appendEddyCols(original, out, outCols))
  }

  profLen <- vapply(ec$speedProfile, length, integer(1))
  if (all(profLen < 2L)) {
    stop(fnName, ": `", eddySpeedProfile, "` must be a list column of numeric ",
         "radial speed profiles, one vector per eddy. See ?addEddy.")
  }
  if (!is.null(nSamples) && any(profLen != as.integer(nSamples) & profLen >= 2L)) {
    stop(fnName, ": `nSamples` = ", nSamples, " but the catalogue holds profiles ",
         "of length ", paste(unique(profLen), collapse = "/"),
         ". Leave `nSamples = NULL` to take it per eddy.")
  }

  contours <- lapply(ec$contour, asLonLat)
  if (wrapLon) {
    ec$longitude <- wrap180(ec$longitude)
    contours <- lapply(contours, function(m) {m[, 1] <- wrap180(m[, 1]); m})
  }

  # An eddy is usable if its contour is a real polygon, not the netCDF fill
  # value (all latitude 0 or all longitude 180, roughly 5 percent of rows in the
  # original), and it carries a profile to interpolate.
  usable <- profLen >= 2L & vapply(contours, function(m) nrow(m) >= 3L, logical(1))
  if (dropFillContours) {
    usable <- usable & vapply(contours, function(m) {
      !all(m[, 2] == 0) && !all(m[, 1] == 180)
    }, logical(1))
  }

  # bounding-box cut: an eddy whose whole contour lies outside the track's
  # extents can never contain a position
  lonRange <- range(x[ok])
  latRange <- range(y[ok])
  usable <- usable & vapply(contours, function(m) {
    !(max(m[, 1]) < lonRange[1] || min(m[, 1]) > lonRange[2] ||
      max(m[, 2]) < latRange[1] || min(m[, 2]) > latRange[2])
  }, logical(1))

  if (!any(usable)) {
    if (verbose) message(fnName, ": no usable eddy overlaps the track's extents.")
    return(appendEddyCols(original, out, outCols))
  }
  ec <- subsetEddyCat(ec, which(usable))
  contours <- contours[usable]

  # Project everything once. All distance work is in `crsProjected` metres, as
  # in the original: st_distance on unprojected lon/lat would be great-circle
  # metres, but the hulls would then be built on unprojected coordinates.
  fishXY <- projectXY(x[ok], y[ok], crsGeographic, crsProjected)
  ctrXY  <- projectXY(ec$longitude, ec$latitude, crsGeographic, crsProjected)

  nVert <- vapply(contours, nrow, integer(1))
  vertXY <- projectXY(unlist(lapply(contours, function(m) m[, 1]), use.names = FALSE),
                      unlist(lapply(contours, function(m) m[, 2]), use.names = FALSE),
                      crsGeographic, crsProjected)
  # factor() with explicit levels: split() would otherwise order groups as
  # character, putting eddy 10 before eddy 2
  vertList <- split.data.frame(
    vertXY, factor(rep.int(seq_along(contours), nVert), levels = seq_along(contours)))
  rm(vertXY, contours)

  hulls <- sf::st_sfc(unname(lapply(vertList, function(m) {
    sf::st_convex_hull(sf::st_multipoint(m))
  })), crs = crsProjected)
  # a contour that collapses to a point or a line gives a non-POLYGON hull,
  # which cannot contain anything; the original filtered these out
  isPoly <- as.character(sf::st_geometry_type(hulls)) == "POLYGON"
  if (!any(isPoly)) {
    if (verbose) message(fnName, ": no eddy contour formed a polygon.")
    return(appendEddyCols(original, out, outCols))
  }
  if (any(!isPoly)) {
    ec <- subsetEddyCat(ec, which(isPoly))
    ctrXY <- ctrXY[isPoly, , drop = FALSE]
    vertList <- vertList[isPoly]
    hulls <- hulls[isPoly]
  }

  hullCtrXY <- if (legacyHullCentroid) {
    sf::st_coordinates(sf::st_centroid(hulls))[, 1:2, drop = FALSE]
  } else NULL

  fishPts <- sf::st_geometry(
    sf::st_as_sf(data.frame(.x = fishXY[, 1], .y = fishXY[, 2]),
                 coords = c(".x", ".y"), crs = crsProjected))
  okIdx <- which(ok)
  fishDate <- d[ok]

  # subset, not `intersect()`, which would drop the Date class; and index the
  # loop rather than `for (thisDate in dates)`, which would do the same
  dates <- unique(fishDate[fishDate %in% ec$date])
  for (di in seq_along(dates)) { # date, not animal: fishID plays no part in matching
    thisDate <- dates[di]
    ei <- which(ec$date == thisDate)
    fi <- which(fishDate == thisDate)
    if (!length(ei) || !length(fi)) next

    hits <- sf::st_intersects(fishPts[fi], hulls[ei])

    for (k in seq_along(fi)) {
      cand <- ei[hits[[k]]]
      if (!length(cand)) next
      here <- fishXY[fi[k], ]

      # nearest eddy centre wins. AVISO3 polygons rarely overlap, so this is
      # usually a single candidate, but the original kept the tie-break.
      pickXY <- if (legacyHullCentroid) hullCtrXY[cand, , drop = FALSE] else
        ctrXY[cand, , drop = FALSE]
      dCtr <- euclid(pickXY, here)
      w <- which.min(dCtr)
      e <- cand[w]

      prof <- as.numeric(ec$speedProfile[[e]])
      nS <- length(prof)   # 50 delayed-time, 20 near-real-time; validated above

      centre <- ctrXY[e, ]
      verts <- vertList[[e]]
      edge <- verts[which.min(euclid(verts, here)), ]

      # nSamples equally spaced points from centre to the contour vertex nearest
      # the animal; the original made these with st_segmentize on a two-point
      # LINESTRING, which is the same thing up to floating point
      tt <- seq(0, 1, length.out = nS)
      lineXY <- cbind(centre[1] + tt * (edge[1] - centre[1]),
                      centre[2] + tt * (edge[2] - centre[2]))
      j <- which.min(euclid(lineXY, here))

      i <- okIdx[fi[k]]
      out$eddy_speed[i] <- rev(prof)[j]        # profile runs edge to centre
      out$eddy_track[i] <- as.numeric(ec$track[e])
      out$eddy_cyclonicAmp[i] <- seq(from = ec$contourHeight[e] + ec$amplitude[e],
                                     to   = ec$contourHeight[e],
                                     length.out = nS)[j]
      out$EdCentroidDist[i] <- dCtr[w]
      edgeDist <- euclid(matrix(edge, nrow = 1), centre)
      out$EdCentroidDistProp[i] <- if (edgeDist > 0)
        min(euclid(matrix(centre, nrow = 1), here) / edgeDist, 1) else NA_real_
    }
    if (verbose) message(fnName, ": ", format(thisDate), ", ", length(fi),
                         " position(s), ", length(ei), " eddies.")
  }

  if (legacySingleMatchSkip) {
    # the original's `if (nrow(fishNearEddies) > 1)` vctrs workaround
    perFish <- table(df[[fishID]][!is.na(out$EdCentroidDist)])
    dropRows <- df[[fishID]] %in% names(perFish)[perFish == 1L]
    for (nm in names(out)) out[[nm]][dropRows] <- NA_real_
  }

  appendEddyCols(original, out, outCols)
}


#' Append the eddy output columns to a data frame
#'
#' @param df Data frame to append to.
#' @param out Named list of five numeric vectors.
#' @param outCols Character vector of length 6 of destination column names.
#'
#' @return `df` with the six columns appended. `[[<-` preserves the caller's
#'   class, so no [matchClass()] round trip is needed.
#' @keywords internal
appendEddyCols <- function(df, out, outCols) {
  df[[outCols[1]]] <- out$eddy_speed
  df[[outCols[2]]] <- out$eddy_track
  df[[outCols[3]]] <- out$eddy_cyclonicAmp
  df[[outCols[4]]] <- out$EdCentroidDist
  df[[outCols[5]]] <- out$EdCentroidDistProp
  # combined metric: sign gives polarity, magnitude gives big-and-fast
  df[[outCols[6]]] <- out$eddy_speed * out$eddy_cyclonicAmp
  df
}


#' Row-bind the cyclonic and anticyclonic eddy tables into one flat catalogue
#'
#' @param tables Named list with elements `anticyclonic` and `cyclonic`, each
#'   `NULL`, a data frame, or a list of data frames.
#' @param eddyCols Named character vector mapping internal names (`track`,
#'   `latitude`, `longitude`, `date`, `contourHeight`, `amplitude`,
#'   `speedProfile`, `contour`) to catalogue column names.
#' @param fnName Character, name of the calling function.
#'
#' @return A plain list with one element per internal name plus `isCyclonic`,
#'   all of the same length. Subset it with [subsetEddyCat()] and count it with
#'   [nrowEddyCat()]; it is deliberately not a data frame, so that the two list
#'   columns cost nothing to carry around.
#' @keywords internal
rbindEddyTables <- function(tables, eddyCols, fnName = "addEddy") {
  parts <- list()
  for (polarity in names(tables)) {
    tab <- tables[[polarity]]
    if (is.null(tab)) next
    if (is.data.frame(tab)) tab <- list(tab)
    for (one in tab) {
      if (!is.data.frame(one)) {
        stop(fnName, ": `", polarity, "` must be a data frame or a list of data frames.")
      }
      checkCols(one, eddyCols, paste0(fnName, " (", polarity, " catalogue)"))
      parts[[length(parts) + 1L]] <- list(
        track         = one[[eddyCols[["track"]]]],
        latitude      = as.numeric(one[[eddyCols[["latitude"]]]]),
        longitude     = as.numeric(one[[eddyCols[["longitude"]]]]),
        date          = one[[eddyCols[["date"]]]],
        contourHeight = as.numeric(one[[eddyCols[["contourHeight"]]]]),
        amplitude     = as.numeric(one[[eddyCols[["amplitude"]]]]),
        speedProfile  = as.list(one[[eddyCols[["speedProfile"]]]]),
        contour       = as.list(one[[eddyCols[["contour"]]]]),
        isCyclonic    = rep(polarity == "cyclonic", nrow(one)))
    }
  }
  if (!length(parts)) stop(fnName, ": the eddy catalogue is empty.")
  nms <- names(parts[[1]])
  # c(), not unlist(): unlist() would strip the class off a Date column
  stats::setNames(lapply(nms, function(nm) do.call(c, lapply(parts, `[[`, nm))), nms)
}


#' Subset the flat eddy catalogue by row index
#'
#' @param cat List as returned by [rbindEddyTables()].
#' @param idx Integer vector of row indices to keep.
#'
#' @return `cat`, subset. `[` preserves the class of a Date column and works
#'   equally on the two list columns.
#' @keywords internal
subsetEddyCat <- function(cat, idx) lapply(cat, function(v) v[idx])


#' Number of eddy observations in a flat catalogue
#'
#' @param cat List as returned by [rbindEddyTables()].
#'
#' @return Integer.
#' @keywords internal
nrowEddyCat <- function(cat) length(cat$date)


#' Coerce one eddy contour to a two-column longitude/latitude matrix
#'
#' Accepts a data frame or matrix with columns named `lon`/`lat` (in either
#' order), or any two-column object, in which case the first column is taken as
#' longitude, matching the corrected column order in
#' `EddyAppendAVISO3_LongFiles.R`.
#'
#' @param m Data frame or matrix of contour vertices.
#'
#' @return Numeric matrix, two columns, longitude then latitude.
#' @keywords internal
asLonLat <- function(m) {
  if (is.data.frame(m)) m <- as.matrix(m)
  if (!is.matrix(m)) m <- matrix(as.numeric(m), ncol = 2)
  nms <- tolower(colnames(m))
  out <- if (!is.null(nms) && all(c("lon", "lat") %in% nms)) {
    cbind(as.numeric(m[, which(nms == "lon")[1]]),
          as.numeric(m[, which(nms == "lat")[1]]))
  } else {
    cbind(as.numeric(m[, 1]), as.numeric(m[, 2]))
  }
  colnames(out) <- NULL
  out
}


#' Wrap longitudes into [-180, 180)
#'
#' The AVISO files ship 0:360 with excursions below 0 and above 360; the
#' original fixed this with a chain of three conditional reassignments per
#' variable, which fails outside [-360, 720].
#'
#' @param lon Numeric vector of longitudes in any convention.
#'
#' @return Numeric vector in [-180, 180).
#' @keywords internal
wrap180 <- function(lon) ((lon + 180) %% 360) - 180


#' Project longitude/latitude pairs to a metric CRS
#'
#' @param lon,lat Numeric vectors of the same length.
#' @param from,to Numeric EPSG codes.
#'
#' @return Two-column numeric matrix of projected coordinates.
#' @keywords internal
projectXY <- function(lon, lat, from, to) {
  pts <- sf::st_as_sf(data.frame(.lon = lon, .lat = lat),
                      coords = c(".lon", ".lat"), crs = from)
  sf::st_coordinates(sf::st_transform(pts, to))[, 1:2, drop = FALSE]
}


#' Euclidean distance from every row of a coordinate matrix to one point
#'
#' Valid because everything has already been projected to an equal-area CRS in
#' metres. Replaces the original's per-pair `sf::st_distance()` calls, which
#' dominated its runtime.
#'
#' @param m Two-column numeric matrix.
#' @param p Numeric vector of length 2.
#'
#' @return Numeric vector, `nrow(m)` long.
#' @keywords internal
euclid <- function(m, p) sqrt((m[, 1] - p[1])^2 + (m[, 2] - p[2])^2)
