#' Append mesoscale eddy membership and within-eddy position
#'
#' Standalone extraction of the core machinery of two originals, offered as two
#' methods behind one `method` argument: `R/EddyAppend.R` (`"v2buffer"`, the
#' default) intersects the fish's positional-error polygon with buffered circles
#' of radius `speed_radius` around AVISO v2 eddy centres; `R/EddyAppendAVISO3_
#' LongFiles.R` (`"v3contour"`) tests the fish's point against the convex hull of
#' each AVISO META3 effective contour, and interpolates speed and sea surface
#' height along the centre-to-edge radius. Both return the same columns, so
#' downstream code does not need to know which ran.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `nc_open`/`readRDS`/
#' `saveRDS`, the time-chunked loop over eight netCDF files, the
#' loadlist/savelist incremental-merge block, the `AllDailies` data.table
#' update-by-reference dance, the commented-out minutely interpolation, the
#' commented-out per-chunk buffering of `sf_eddy` in ten slices, the exploratory
#' `ggplot` chunks, `gc()`, and beeps) has been stripped: this takes a data frame
#' in, plus the eddy catalogue as an argument, and returns the same data frame
#' with the new columns appended.
#'
#' @param df Data frame of animal positions, one row per position (typically one
#'   row per fish-day).
#' @param lat Character, name of the latitude column, decimal degrees. Default
#'   `"lat"`.
#' @param lon Character, name of the longitude column, decimal degrees,
#'   -180/180. Default `"lon"`.
#' @param date Character, name of the date column. Default `"Date"`. Compared to
#'   the eddy catalogue's own date column with `==`, so the two must be the same
#'   class and resolution (both catalogues are daily, so `Date` not `POSIXct`).
#' @param fishID Character, name of the animal identifier column, or `NULL`.
#'   Default `"fishID"`. Not used in the matching itself, only for progress
#'   messages when `verbose = TRUE` and by `legacySingleMatchSkip`.
#' @param method Character, one of `"v2buffer"` (default) or `"v3contour"`.
#'   `"v2buffer"` is the AVISO v2 method of `R/EddyAppend.R`: the fish's
#'   positional-error rectangle is intersected with a circle of radius
#'   `speed_radius` around each eddy centre. `"v3contour"` is the AVISO META3
#'   method of `R/EddyAppendAVISO3_LongFiles.R`: the fish's point is tested
#'   against the convex hull of each eddy's effective contour, and the outputs
#'   are read off the eddy's radial profiles. The two need different external
#'   products and give values with different units and meanings; see
#'   \emph{Which method to use} in the details, and always read `eddyMethod`
#'   before comparing values across runs.
#' @param anticyclonic Data frame, or list of data frames, of anticyclonic eddy
#'   observations; see the External data section, which describes what each
#'   method needs. `NULL` (default) if you have none.
#' @param cyclonic As `anticyclonic`, for cyclonic eddies. At least one of
#'   `anticyclonic` and `cyclonic` must be supplied. Under `"v3contour"` their
#'   `amplitude` and `effective_contour_height` are sign-inverted on the way in,
#'   so that a single signed SSH metric is produced: anticyclones positive,
#'   cyclones negative. Under `"v2buffer"` the same job is done by
#'   `eddyCyclonicType` where that column exists, and by which argument the table
#'   arrived on where it does not. The AVISO v2 atlas ships as a single file
#'   carrying `cyclonic_type`, so it can be passed whole on either argument.
#' @param eddyLat,eddyLon Character, names of the eddy centre latitude and
#'   longitude columns in the catalogue. Defaults `"latitude"`, `"longitude"`.
#'   Under `"v3contour"` the original held AVISO's `latitude_max`/
#'   `longitude_max` here, the extremum of the inner contour, not the
#'   best-fit-circle centre.
#' @param eddyDate Character, name of the eddy catalogue date column. Default
#'   `"Date"`.
#' @param eddyTrack Character, name of the eddy trajectory identifier column.
#'   Default `"track"`. AVISO's META3 untracked files have no `track` variable;
#'   the original filled it with `NA`, so under `"v3contour"` this column may be
#'   all `NA`. The v2 trajectory atlas is tracked throughout.
#' @param eddySpeedAverage Character, `"v2buffer"` only. Name of the
#'   circum-average speed column of the contour defining the radius scale L,
#'   cm/s as AVISO v2 ships it. Default `"speed_average"`.
#' @param eddySpeedRadius Character, `"v2buffer"` only. Name of the radius
#'   column: the radius of a circle whose area equals that enclosed by the
#'   contour of maximum circum-average speed, km as AVISO v2 ships it. Default
#'   `"speed_radius"`. This is the buffer distance, so it drives the matching.
#' @param eddyCyclonicType Character or `NULL`, `"v2buffer"` only. Name of
#'   AVISO's flow-orientation column, -1 cyclonic and +1 anticyclonic. Default
#'   `"cyclonic_type"`. Used where present; where absent, or `NULL`, polarity is
#'   taken from whether the table was passed as `cyclonic` or `anticyclonic`.
#' @param radiusScale Numeric, `"v2buffer"` only. Multiplier converting
#'   `eddySpeedRadius` to metres, the unit of `crsProjected`. Default `1000`, for
#'   the kilometres AVISO ships; pass `1` if your radii are already metres. The
#'   original applied this conversion once, when building `NAtlEddy.Rds`, and so
#'   reported `speed_radius` in metres; this function does the same.
#' @param fishErrLat,fishErrLon Numeric, `"v2buffer"` only. Half-height and
#'   half-width, decimal degrees, of the rectangular positional-error polygon
#'   drawn round each position. Defaults `1.9` and `0.77`, the state-space model
#'   error of the original pipeline (`EddyAppend.R` lines 29-30). Set both to `0`
#'   to match on the point alone, as `"v3contour"` does.
#' @param eddyContour Character, `"v3contour"` only. Name of the list column
#'   holding each eddy's effective contour. Default `"e_c_lonlat"`.
#' @param eddyContourHeight Character, `"v3contour"` only. Name of the
#'   effective-contour SSH column, metres. Default
#'   `"effective_contour_height"`.
#' @param eddyAmplitude Character, name of the amplitude column: the height
#'   difference between the SSH extremum within the eddy and the SSH around the
#'   contour defining its perimeter. Default `"amplitude"`. Centimetres under
#'   `"v2buffer"` (as the v2 atlas ships it) and metres under `"v3contour"` (as
#'   META3 ships it); the function does not convert, so the unit of the emitted
#'   `cyclonicAmp` follows the product.
#' @param eddySpeedProfile Character, `"v3contour"` only. Name of the list column
#'   holding each eddy's radial speed profile, m/s, running from the effective
#'   contour *inwards* to the smallest contour. Default `"uavg_profile"`.
#' @param nSamples Integer or `NULL`, `"v3contour"` only. Expected number of
#'   points in each radial profile, and so the number of equally spaced points
#'   laid along the centre-to-edge line. `NULL` (default) takes it per eddy from
#'   `length(uavg_profile)`; give a number to assert it instead, and the call
#'   errors if any eddy disagrees. It is 50 for the META3.1exp delayed-time files
#'   and 20 for the META3.2exp near-real-time ones, which the original hard-coded
#'   per input file and would silently recycle if it guessed wrong.
#' @param crsGeographic Numeric EPSG code of the geographic CRS the input
#'   coordinates are in. Default `4326` (WGS84).
#' @param crsProjected Numeric EPSG code of an equal-area projected CRS in
#'   metres, used for all distance work by both methods. Default `6931` (NSIDC
#'   EASE-Grid 2.0 North), as in both originals, which is only valid in the
#'   northern hemisphere: a warning is issued if any position is south of the
#'   equator. Use `6932` for the south, or a local equal-area CRS.
#' @param wrapLon Logical. `TRUE` (default) wraps eddy centre and, under
#'   `"v3contour"`, contour longitudes into [-180, 180) before use. The AVISO
#'   files ship longitudes in 0:360, v2 cleanly and META3 with excursions to -47
#'   and 373, and both originals spent three lines per variable fixing this. Set
#'   `FALSE` if your catalogue is already clean.
#' @param dropFillContours Logical, `"v3contour"` only. `TRUE` (default) drops
#'   eddies whose contour is entirely at latitude 0 or entirely at longitude 180,
#'   the netCDF fill value, roughly 5 percent of rows in the original. As in the
#'   original.
#' @param legacySingleMatchSkip Logical, default `FALSE`, `"v3contour"` only. See
#'   "Corrected behaviour".
#' @param legacyHullCentroid Logical, default `FALSE`, `"v3contour"` only. See
#'   "Corrected behaviour".
#' @param verbose Logical, default `FALSE`. Message per date processed.
#' @param outCols Character vector of length 8, names of the columns to write.
#'   Default `c("speed_average", "speed_radius", "track", "cyclonicAmp",
#'   "EdCentroidDist", "EdCentroidDistProp", "EddySpeedAmp", "eddyMethod")`.
#'
#' @return `df` with eight extra columns, the same eight whichever method ran.
#'   Rows with no matching eddy, or with missing coordinates or date, get `NA` in
#'   all eight. Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `lat`, `lon`, `date`.
#'
#' @section Optional input columns:
#' `fishID`.
#'
#' @section Produced columns:
#' \describe{
#'   \item{`speed_average`}{Numeric. Under `"v2buffer"`, AVISO's
#'     `speed_average`, cm/s, the circum-average speed of the contour defining
#'     the radius scale L, a single value per eddy. Under `"v3contour"`, the
#'     circum-average speed at the animal's radial position, \strong{m/s}, read
#'     off `uavg_profile`. Was called `eddy_speed` by the previous, v3-only,
#'     version of this function.}
#'   \item{`speed_radius`}{Numeric, metres. Radius of a circle whose area equals
#'     that enclosed by the contour of maximum circum-average speed. `NA`
#'     throughout under `"v3contour"`: META3 gives contours rather than a radius,
#'     and the v3 original never carried an equivalent.}
#'   \item{`track`}{Numeric. AVISO trajectory identification number of the
#'     matched eddy; `NA` for META3 untracked eddies. Was called `eddy_track`.}
#'   \item{`cyclonicAmp`}{Numeric. Under `"v2buffer"`, `cyclonic_type *
#'     amplitude`, centimetres, one value per eddy, so it is the eddy's full
#'     amplitude signed by polarity. Under `"v3contour"`, the sea surface height
#'     at the animal's radial position, \strong{metres}, linearly interpolated
#'     from the eddy extremum (`effective_contour_height + amplitude`) at the
#'     centre to `effective_contour_height` at the edge. Positive for
#'     anticyclones and negative for cyclones either way. Was called
#'     `eddy_cyclonicAmp`.}
#'   \item{`EdCentroidDist`}{Numeric, metres (not km, despite the pipeline
#'     README), distance from the animal to the eddy centre. Under `"v2buffer"`
#'     it is measured from the centroid of the animal's projected error polygon,
#'     as in the original, which for a non-zero error box is a few kilometres
#'     from the projected position itself.}
#'   \item{`EdCentroidDistProp`}{Numeric, `EdCentroidDist` as a proportion of the
#'     eddy's radius in the animal's direction: 0 at the centre, 1 at the edge.
#'     The denominator is `speed_radius` under `"v2buffer"` and the
#'     centre-to-contour-vertex distance under `"v3contour"`. Values can exceed 1
#'     under `"v2buffer"`, where membership is decided by the error polygon, so
#'     the animal's central position may lie outside the eddy circle; under
#'     `"v3contour"` they are capped at 1. In neither original, which is why it
#'     is a separate column rather than folded into `EdCentroidDist`.}
#'   \item{`EddySpeedAmp`}{Numeric, `speed_average * cyclonicAmp`. Physically
#'     meaningless units, but a single field whose sign gives polarity and whose
#'     magnitude gives "big and fast", used for single-panel plots. Its scale
#'     differs by roughly 1e4 between the methods, following its two inputs.}
#'   \item{`eddyMethod`}{Character, `"v2buffer"` or `"v3contour"`, on matched
#'     rows only; `NA` where no eddy was found. Recorded per row because the
#'     other seven columns mean different things under the two methods, and
#'     because a gap-filling run of one method over the output of the other
#'     would otherwise be untraceable.}
#' }
#'
#' @section External data required:
#' The two methods need two different products. Neither is read from disk here:
#' assemble the tables yourself and pass them in. Extra columns are ignored, and
#' subsetting the catalogue to your track's bounding box and date range before
#' calling is worth more than any other optimisation.
#'
#' \strong{`method = "v2buffer"`: the AVISO/CMEMS Mesoscale Eddy Trajectory
#' Atlas v2.0}, `eddy_trajectory_dt_2.0_19930101_20200307.nc` in the original
#' (7.1 GB), one file holding both polarities. One row per eddy observation, i.e.
#' per eddy per day, with:
#'
#' \describe{
#'   \item{`track`}{Numeric trajectory id.}
#'   \item{`latitude`, `longitude`}{Numeric, decimal degrees, the eddy centre.}
#'   \item{`Date`}{The observation date, same class as `df[[date]]`. AVISO stores
#'     it as days since 1950-01-01.}
#'   \item{`speed_average`}{Numeric, cm/s.}
#'   \item{`speed_radius`}{Numeric, km, converted to metres by `radiusScale`.}
#'   \item{`amplitude`}{Numeric, centimetres, positive for both polarities.}
#'   \item{`cyclonic_type`}{Numeric, -1 cyclonic and +1 anticyclonic. Optional:
#'     see `eddyCyclonicType`.}
#' }
#'
#' The original subset this file to the North Atlantic on the way out of the
#' netCDF (longitude < 36 or > 262 in 0:360 space, latitude 8 to 65), which cut
#' it to 14 percent of its rows, then wrapped longitudes to -180/180, multiplied
#' the radii by 1000, and precomputed `sf_eddy.Rds` and `sf_eddy_buffered.Rds`.
#' Those two prepared objects are exactly what this function builds internally,
#' so pass the plain table and let it buffer.
#'
#' \strong{`method = "v3contour"`: the AVISO/CMEMS Mesoscale Eddy Trajectory
#' Atlas META3.1exp (delayed-time) and META3.2exp (near-real-time)}, passed as
#' `anticyclonic` and `cyclonic`. Each is either one data frame or a list of data
#' frames, which are row-bound; META3.1exp ships as six delayed-time files (long,
#' short, and untracked, times cyclonic and anticyclonic) plus META3.2exp's two
#' near-real-time files, hence the list. One row per eddy observation, with:
#'
#' \describe{
#'   \item{`track`}{Numeric trajectory id, or all `NA` for the untracked files.}
#'   \item{`latitude`, `longitude`}{Numeric, decimal degrees, the eddy centre.
#'     The original used AVISO's `latitude_max`/`longitude_max`.}
#'   \item{`Date`}{As above.}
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
#' The pipeline README's note that this step "needs memory" refers to indexing
#' these files down, not to the matching.
#'
#' Sources: <https://www.aviso.altimetry.fr/en/data/products/value-added-products/global-mesoscale-eddy-trajectory-product.html>
#'
#' @details Requires geolocation to have been added upstream (the state-space
#'   model track step, `HIF_SDA_process.R`, and the daily frame assembled by
#'   `MolaExtractedLoadLoop.R`). Nothing else in the pipeline is needed: both
#'   matches use only position and date.
#'
#'   \strong{Which method to use.} `"v2buffer"` is the default because it is the
#'   only variant validated against real data and the only one with a downstream
#'   consumer. `R/EddyAppend.R` is the step of record in `script_order.R`, and
#'   its output, `AllDailies_Eddy.Rds`, is what `diveClassify1transit.R` reads;
#'   the pipeline documentation's eddy column names are its column names.
#'
#'   `"v3contour"` is the better method in principle. It tests membership against
#'   the real effective contour rather than a circle of equal area, and it
#'   returns speed and sea surface height sampled at the animal's own radial
#'   position rather than one value for the whole eddy, so a fish on the rim and
#'   a fish at the core no longer get the same number. It is nonetheless
#'   unvalidated: the v3 scripts were run and did not work. All fourteen chunk
#'   outputs of `EddyAppendAVISO3_LongFiles.R` came out identical (its lines
#'   1032-1043), and merging the v3 result \emph{increased} the missing-data
#'   count from 6239 to 7624 because it was "replacing populated v2 data with
#'   empty v3 data", with only 678 of 8302 v2-less rows gaining a value
#'   (`EddyAppendAVISO3.R` lines 879-897). Whether that is a fault of the method,
#'   of the META3 files as indexed, or of the chunking was never established. Use
#'   `"v3contour"` for new work only alongside a check that its matches are
#'   plausible in number and not constant across chunks.
#'
#'   The methods also differ in what they do about the fish. `"v2buffer"`
#'   propagates the state-space model's positional error: the animal is a
#'   `fishErrLat` by `fishErrLon` rectangle, and an eddy counts if it touches any
#'   of it, which is deliberately generous given that a mean eddy radius of 82 km
#'   is about 1 degree at 45 N while the latitude error alone is 1.9 degrees.
#'   `"v3contour"` discards positional error entirely and matches the point, so
#'   it will find fewer eddies, and the ones it finds are conditional on a
#'   position that is not known to that precision.
#'
#'   \strong{Previous column names.} Before this function took a `method`
#'   argument it implemented v3 alone and emitted `eddy_speed`, `eddy_track`,
#'   `eddy_cyclonicAmp`, `EdCentroidDist`, `EdCentroidDistProp`, and
#'   `EddySpeedAmp`. `eddy_speed` is now `speed_average`, `eddy_track` is now
#'   `track`, and `eddy_cyclonicAmp` is now `cyclonicAmp`; the other three keep
#'   their names, and `speed_radius` and `eddyMethod` are new. The values are
#'   unchanged. To restore the old names, pass
#'   `outCols = c("eddy_speed", "speed_radius", "eddy_track", "eddy_cyclonicAmp",
#'   "EdCentroidDist", "EdCentroidDistProp", "EddySpeedAmp", "eddyMethod")`.
#'
#'   \strong{Algorithm, `"v2buffer"`.} Build a rectangle of half-width
#'   `fishErrLon` and half-height `fishErrLat` round each position in geographic
#'   coordinates, project it, and buffer each eddy centre by its `speed_radius`
#'   in the same projected CRS. Per date, test which buffers the rectangle
#'   intersects, and where more than one does, keep the eddy whose centre is
#'   nearest the rectangle's centroid. All of the matched eddy's attributes are
#'   then taken wholesale: v2 has no radial profile to interpolate.
#'
#'   \strong{Algorithm, `"v3contour"`.} Per date present in both `df` and the
#'   catalogue: build the convex hull of each eddy's effective contour, test
#'   which hulls contain the animal's position, and if more than one does, keep
#'   the eddy whose centre is nearest. Then find the contour vertex nearest the
#'   animal, lay `nSamples` equally spaced points along the line from the eddy
#'   centre to that vertex, and take the values at whichever of those points is
#'   nearest the animal. `uavg_profile` runs edge-to-centre and the line runs
#'   centre-to-edge, so the profile is reversed before sampling, as in the
#'   original. Convex hulls, rather than the contour polygons themselves, are
#'   used because that is what the original did; AVISO's effective contours are
#'   close to convex (mean shape error against a best-fit circle is 33 percent),
#'   so the difference is small, but it makes membership marginally more
#'   generous.
#'
#'   Performance: in both methods the cost is dominated by the per-eddy geometry,
#'   buffering under v2 and projecting vertices and hulling under v3, both of
#'   which scale with the number of eddy observations, so subsetting the
#'   catalogue is worth far more than any parallelism. Both originals looped
#'   animal-then-date; this loops over dates only, since `fishID` plays no part
#'   in either match, which for a one-row-per-fish-day frame gives identical
#'   results with far fewer subsetting operations.
#'
#' @section Corrected behaviour:
#' Two bugs in the v3 original are fixed by default. Both arguments apply only to
#' `method = "v3contour"` and are ignored under `"v2buffer"`.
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
#' The v2 original needs no legacy argument, but two of its details are worth
#' recording. It narrowed the candidate set with `thisEddyRow$track %in%
#' overlapToday$track` rather than by row index, which on a tracked atlas picks
#' out the same eddies but would over-match if `track` were ever `NA` or repeated
#' within a date; this version indexes directly. And it took the eddy centre as
#' `sf::st_centroid()` of the buffered circle, which by symmetry is the projected
#' centre to within floating point, so the centre is used directly here. The
#' animal's own centroid is still that of its projected error polygon, as in the
#' original, since that polygon is not symmetric once projected.
#'
#' Note also that the immediately preceding version of the v3 script,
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
#' # default: AVISO v2 trajectory atlas, one table with cyclonic_type, already
#' # subset to the North Atlantic and to the track's dates
#' daily <- addEddy(daily, anticyclonic = NAtlEddy)
#'
#' # point matching, no positional error, still the v2 product
#' daily <- addEddy(daily, anticyclonic = NAtlEddy,
#'                  fishErrLat = 0, fishErrLon = 0)
#'
#' # META3 contours, one list element per netCDF, southern hemisphere
#' daily <- addEddy(daily,
#'                  method       = "v3contour",
#'                  anticyclonic = anticycloneList,
#'                  cyclonic     = cycloneList,
#'                  crsProjected = 6932)
#' }
#'
#' @seealso `R/EddyAppend.R` for the original AVISO v2 pipeline version and
#'   `R/EddyAppendAVISO3_LongFiles.R` for the AVISO META3 one.
#'   `addBathymetry()` for the other external-lookup step.
#' @export
addEddy <- function(df,
                    lat = "lat",
                    lon = "lon",
                    date = "Date",
                    fishID = "fishID",
                    method = c("v2buffer", "v3contour"),
                    anticyclonic = NULL,
                    cyclonic = NULL,
                    eddyLat = "latitude",
                    eddyLon = "longitude",
                    eddyDate = "Date",
                    eddyTrack = "track",
                    eddySpeedAverage = "speed_average",
                    eddySpeedRadius = "speed_radius",
                    eddyCyclonicType = "cyclonic_type",
                    radiusScale = 1000,
                    fishErrLat = 1.9,
                    fishErrLon = 0.77,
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
                    outCols = c("speed_average", "speed_radius", "track",
                                "cyclonicAmp", "EdCentroidDist",
                                "EdCentroidDistProp", "EddySpeedAmp",
                                "eddyMethod")) {

  fnName <- "addEddy"
  checkCols(df, c(latitude = lat, longitude = lon, date = date), fnName)
  needPkgs(c("sf"), fnName)
  warnOverwrite(df, outCols, fnName)

  method <- match.arg(method)
  if (length(outCols) != 8L) stop(fnName, ": `outCols` must be length 8.")
  if (is.null(anticyclonic) && is.null(cyclonic)) {
    stop(fnName, ": at least one of `anticyclonic` and `cyclonic` is required. ",
         "See the External data section of ?addEddy.")
  }
  if (legacySingleMatchSkip && is.null(fishID)) {
    stop(fnName, ": `legacySingleMatchSkip = TRUE` needs `fishID`, ",
         "since the behaviour it restores is per-animal.")
  }
  if (!is.null(fishID)) checkCols(df, c(fishID = fishID), fnName)
  if (method == "v2buffer" && (legacySingleMatchSkip || legacyHullCentroid)) {
    warning(fnName, ": `legacySingleMatchSkip` and `legacyHullCentroid` apply ",
            "to method = \"v3contour\" only; ignored.", call. = FALSE)
  }
  if (method == "v2buffer" && (fishErrLat < 0 || fishErrLon < 0)) {
    stop(fnName, ": `fishErrLat` and `fishErrLon` are half-extents and cannot ",
         "be negative.")
  }

  original <- df
  n <- nrow(df)

  y <- as.numeric(df[[lat]])
  x <- as.numeric(df[[lon]])
  y[!is.na(y) & (y > 90 | y < -90)] <- NA_real_
  d <- df[[date]]

  ok <- !is.na(x) & !is.na(y) & !is.na(d)
  if (!any(ok)) {
    # both originals' "all new days missing latitude data, nothing to do" branch
    if (verbose) message(fnName, ": no rows with position and date; nothing to do.")
    return(appendEddyCols(original, emptyEddyOut(n), outCols, method))
  }
  if (crsProjected == 6931 && any(y[ok] < 0)) {
    warning(fnName, ": positions south of the equator with crsProjected = 6931 ",
            "(EASE-Grid 2.0 North). Distances there are unusable; use 6932 or a ",
            "local equal-area CRS.", call. = FALSE)
  }

  out <- if (method == "v2buffer") {
    eddyMatchV2(x = x, y = y, d = d, ok = ok, n = n,
                anticyclonic = anticyclonic, cyclonic = cyclonic,
                eddyLat = eddyLat, eddyLon = eddyLon, eddyDate = eddyDate,
                eddyTrack = eddyTrack, eddySpeedAverage = eddySpeedAverage,
                eddySpeedRadius = eddySpeedRadius, eddyAmplitude = eddyAmplitude,
                eddyCyclonicType = eddyCyclonicType, radiusScale = radiusScale,
                fishErrLat = fishErrLat, fishErrLon = fishErrLon,
                crsGeographic = crsGeographic, crsProjected = crsProjected,
                wrapLon = wrapLon, verbose = verbose, fnName = fnName)
  } else {
    eddyMatchV3(x = x, y = y, d = d, ok = ok, n = n,
                fishIDs = if (is.null(fishID)) NULL else df[[fishID]],
                anticyclonic = anticyclonic, cyclonic = cyclonic,
                eddyLat = eddyLat, eddyLon = eddyLon, eddyDate = eddyDate,
                eddyTrack = eddyTrack, eddyContour = eddyContour,
                eddyContourHeight = eddyContourHeight,
                eddyAmplitude = eddyAmplitude,
                eddySpeedProfile = eddySpeedProfile, nSamples = nSamples,
                crsGeographic = crsGeographic, crsProjected = crsProjected,
                wrapLon = wrapLon, dropFillContours = dropFillContours,
                legacySingleMatchSkip = legacySingleMatchSkip,
                legacyHullCentroid = legacyHullCentroid,
                verbose = verbose, fnName = fnName)
  }

  appendEddyCols(original, out, outCols, method)
}


#' Match positions to AVISO v2 eddies by buffered circle and error polygon
#'
#' The machinery of `R/EddyAppend.R`. Arguments as documented for [addEddy()],
#' with the position columns already extracted as vectors.
#'
#' @param x,y Numeric vectors of longitude and latitude, `n` long.
#' @param d Vector of dates, `n` long.
#' @param ok Logical vector, `n` long, `TRUE` where position and date are all
#'   present.
#' @param n Integer, `nrow(df)`.
#' @param anticyclonic,cyclonic,eddyLat,eddyLon,eddyDate,eddyTrack As
#'   [addEddy()].
#' @param eddySpeedAverage,eddySpeedRadius,eddyAmplitude,eddyCyclonicType As
#'   [addEddy()].
#' @param radiusScale,fishErrLat,fishErrLon As [addEddy()].
#' @param crsGeographic,crsProjected,wrapLon,verbose,fnName As [addEddy()].
#'
#' @return Named list of six numeric vectors, each `n` long; see
#'   [emptyEddyOut()].
#' @keywords internal
eddyMatchV2 <- function(x, y, d, ok, n,
                        anticyclonic, cyclonic,
                        eddyLat, eddyLon, eddyDate, eddyTrack,
                        eddySpeedAverage, eddySpeedRadius, eddyAmplitude,
                        eddyCyclonicType, radiusScale,
                        fishErrLat, fishErrLon,
                        crsGeographic, crsProjected, wrapLon, verbose, fnName) {

  out <- emptyEddyOut(n)

  eddyCols <- c(track = eddyTrack, latitude = eddyLat, longitude = eddyLon,
                date = eddyDate, speedAverage = eddySpeedAverage,
                speedRadius = eddySpeedRadius, amplitude = eddyAmplitude)
  ec <- rbindEddyTables(list(anticyclonic = anticyclonic, cyclonic = cyclonic),
                        eddyCols, fnName, cycTypeCol = eddyCyclonicType)

  # single signed metric, as in the original: cyclonic_type is -1 cyclonic and
  # +1 anticyclonic, amplitude is positive for both, so the product carries
  # polarity in its sign. Units follow the product, cm for AVISO v2.
  ec$cyclonicAmp <- ec$cyclonicType * ec$amplitude
  # AVISO ships speed_radius in km; the original converted once, before saving
  # NAtlEddy.Rds, so both the buffering and the reported column are in metres
  ec$speedRadius <- ec$speedRadius * radiusScale

  # date subset first: the cheapest cut, and the one that made this step
  # tractable at all ("reducing CPU & RAM use, vastly speeding up")
  ec <- subsetEddyCat(ec, which(ec$date %in% d[ok]))
  if (!nrowEddyCat(ec)) {
    if (verbose) message(fnName, ": no eddy observations on any date in `df`.")
    return(out)
  }

  if (wrapLon) ec$longitude <- wrap180(ec$longitude)

  usable <- !is.na(ec$longitude) & !is.na(ec$latitude) &
    !is.na(ec$speedRadius) & ec$speedRadius > 0
  if (!any(usable)) {
    if (verbose) message(fnName, ": no eddy has a usable centre and radius.")
    return(out)
  }

  # bounding-box cut: an eddy whose circle cannot reach the track's extents,
  # even allowing for the error polygon, can never match. Degrees per metre is
  # taken at the extreme latitude, so the pad is generous rather than tight.
  lonRange <- range(x[ok])
  latRange <- range(y[ok])
  padLat <- max(ec$speedRadius[usable]) / 111320
  padLon <- padLat / max(cos(max(abs(latRange)) * pi / 180), 0.05)
  usable <- usable &
    ec$longitude >= lonRange[1] - padLon - fishErrLon &
    ec$longitude <= lonRange[2] + padLon + fishErrLon &
    ec$latitude  >= latRange[1] - padLat - fishErrLat &
    ec$latitude  <= latRange[2] + padLat + fishErrLat
  if (!any(usable)) {
    if (verbose) message(fnName, ": no eddy circle reaches the track's extents.")
    return(out)
  }
  ec <- subsetEddyCat(ec, which(usable))

  # Project everything once. All distance work is in `crsProjected` metres, as
  # in the original, which buffered in EPSG:6931 precisely so that a radius in
  # metres would mean what it says.
  fishPoly <- errorPolygons(x[ok], y[ok], fishErrLon, fishErrLat,
                            crsGeographic, crsProjected)
  fishCtrXY <- sf::st_coordinates(sf::st_centroid(fishPoly))[, 1:2, drop = FALSE]
  ctrXY <- projectXY(ec$longitude, ec$latitude, crsGeographic, crsProjected)
  circles <- sf::st_buffer(xyToPoints(ctrXY, crsProjected), dist = ec$speedRadius)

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

    hits <- sf::st_intersects(fishPoly[fi], circles[ei])

    for (k in seq_along(fi)) {
      cand <- ei[hits[[k]]]
      if (!length(cand)) next
      here <- fishCtrXY[fi[k], ]

      # nearest eddy centre wins, not the largest overlap: "now need to join
      # based on closest centroid and NOT on highest overlap"
      dCtr <- euclid(ctrXY[cand, , drop = FALSE], here)
      w <- which.min(dCtr)
      e <- cand[w]

      i <- okIdx[fi[k]]
      out$speed_average[i]   <- ec$speedAverage[e]
      out$speed_radius[i]    <- ec$speedRadius[e]
      out$track[i]           <- as.numeric(ec$track[e])
      out$cyclonicAmp[i]     <- ec$cyclonicAmp[e]
      out$EdCentroidDist[i]  <- dCtr[w]
      # can exceed 1: the match is made by the error polygon, so the animal's
      # central position may sit outside the circle it matched
      out$EdCentroidDistProp[i] <- dCtr[w] / ec$speedRadius[e]
    }
    if (verbose) message(fnName, ": ", format(thisDate), ", ", length(fi),
                         " position(s), ", length(ei), " eddies.")
  }

  out
}


#' Match positions to AVISO META3 eddies by effective-contour hull
#'
#' The machinery of `R/EddyAppendAVISO3_LongFiles.R`. Arguments as documented for
#' [addEddy()], with the position columns already extracted as vectors.
#'
#' @param x,y Numeric vectors of longitude and latitude, `n` long.
#' @param d Vector of dates, `n` long.
#' @param ok Logical vector, `n` long, `TRUE` where position and date are all
#'   present.
#' @param n Integer, `nrow(df)`.
#' @param fishIDs Vector of animal identifiers, `n` long, or `NULL`. Needed only
#'   by `legacySingleMatchSkip`.
#' @param anticyclonic,cyclonic,eddyLat,eddyLon,eddyDate,eddyTrack As
#'   [addEddy()].
#' @param eddyContour,eddyContourHeight,eddyAmplitude,eddySpeedProfile,nSamples
#'   As [addEddy()].
#' @param crsGeographic,crsProjected,wrapLon,dropFillContours As [addEddy()].
#' @param legacySingleMatchSkip,legacyHullCentroid,verbose,fnName As [addEddy()].
#'
#' @return Named list of six numeric vectors, each `n` long; see
#'   [emptyEddyOut()]. `speed_radius` is `NA` throughout: META3 carries contours
#'   rather than an equal-area radius.
#' @keywords internal
eddyMatchV3 <- function(x, y, d, ok, n, fishIDs,
                        anticyclonic, cyclonic,
                        eddyLat, eddyLon, eddyDate, eddyTrack,
                        eddyContour, eddyContourHeight, eddyAmplitude,
                        eddySpeedProfile, nSamples,
                        crsGeographic, crsProjected, wrapLon, dropFillContours,
                        legacySingleMatchSkip, legacyHullCentroid,
                        verbose, fnName) {

  out <- emptyEddyOut(n)

  eddyCols <- c(track = eddyTrack, latitude = eddyLat, longitude = eddyLon,
                date = eddyDate, contourHeight = eddyContourHeight,
                amplitude = eddyAmplitude, speedProfile = eddySpeedProfile,
                contour = eddyContour)

  ec <- rbindEddyTables(list(anticyclonic = anticyclonic, cyclonic = cyclonic),
                        eddyCols, fnName,
                        listCols = c("speedProfile", "contour"))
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
    return(out)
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
    return(out)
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
    return(out)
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

  fishPts <- xyToPoints(fishXY, crsProjected)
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
      out$speed_average[i] <- rev(prof)[j]      # profile runs edge to centre
      out$track[i] <- as.numeric(ec$track[e])
      out$cyclonicAmp[i] <- seq(from = ec$contourHeight[e] + ec$amplitude[e],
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
    perFish <- table(fishIDs[!is.na(out$EdCentroidDist)])
    dropRows <- fishIDs %in% names(perFish)[perFish == 1L]
    for (nm in names(out)) out[[nm]][dropRows] <- NA_real_
  }

  out
}


#' Empty container for the common eddy output schema
#'
#' Both methods fill the same six numeric vectors; `EddySpeedAmp` and
#' `eddyMethod` are derived from them in [appendEddyCols()].
#'
#' @param n Integer, number of rows.
#'
#' @return Named list of six `NA_real_` vectors, each `n` long.
#' @keywords internal
emptyEddyOut <- function(n) {
  list(speed_average      = rep(NA_real_, n),
       speed_radius       = rep(NA_real_, n),
       track              = rep(NA_real_, n),
       cyclonicAmp        = rep(NA_real_, n),
       EdCentroidDist     = rep(NA_real_, n),
       EdCentroidDistProp = rep(NA_real_, n))
}


#' Append the eddy output columns to a data frame
#'
#' @param df Data frame to append to.
#' @param out Named list of six numeric vectors, as [emptyEddyOut()].
#' @param outCols Character vector of length 8 of destination column names.
#' @param method Character, the method that produced `out`.
#'
#' @return `df` with the eight columns appended. `[[<-` preserves the caller's
#'   class, so no [matchClass()] round trip is needed.
#' @keywords internal
appendEddyCols <- function(df, out, outCols, method) {
  df[[outCols[1]]] <- out$speed_average
  df[[outCols[2]]] <- out$speed_radius
  df[[outCols[3]]] <- out$track
  df[[outCols[4]]] <- out$cyclonicAmp
  df[[outCols[5]]] <- out$EdCentroidDist
  df[[outCols[6]]] <- out$EdCentroidDistProp
  # combined metric: sign gives polarity, magnitude gives big-and-fast
  df[[outCols[7]]] <- out$speed_average * out$cyclonicAmp
  # matched rows only, so that a gap-filling run of the other method over this
  # output stays traceable row by row
  df[[outCols[8]]] <- ifelse(is.na(out$EdCentroidDist), NA_character_, method)
  df
}


#' Row-bind the cyclonic and anticyclonic eddy tables into one flat catalogue
#'
#' @param tables Named list with elements `anticyclonic` and `cyclonic`, each
#'   `NULL`, a data frame, or a list of data frames.
#' @param eddyCols Named character vector mapping internal names to catalogue
#'   column names. Which names are wanted depends on the method: `track`,
#'   `latitude`, `longitude`, and `date` for both, plus `speedAverage`,
#'   `speedRadius`, and `amplitude` for v2, or `contourHeight`, `amplitude`,
#'   `speedProfile`, and `contour` for v3.
#' @param fnName Character, name of the calling function.
#' @param listCols Character vector of internal names that are list columns and
#'   so must not be coerced with `as.numeric()`.
#' @param cycTypeCol Character or `NULL`. Name of a flow-orientation column
#'   (-1 cyclonic, +1 anticyclonic) to use where the table has one.
#'
#' @return A plain list with one element per internal name, plus `isCyclonic`
#'   and `cyclonicType`, all of the same length. Subset it with
#'   [subsetEddyCat()] and count it with [nrowEddyCat()]; it is deliberately not
#'   a data frame, so that any list columns cost nothing to carry around.
#' @keywords internal
rbindEddyTables <- function(tables, eddyCols, fnName = "addEddy",
                            listCols = character(0), cycTypeCol = NULL) {
  # `track` and `date` are carried through untouched: as.numeric() would strip
  # the class off a Date and silently truncate a large integer id
  keepAsIs <- c("track", "date")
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
      part <- lapply(names(eddyCols), function(nm) {
        v <- one[[eddyCols[[nm]]]]
        if (nm %in% listCols) as.list(v) else
          if (nm %in% keepAsIs) v else as.numeric(v)
      })
      names(part) <- names(eddyCols)
      part$isCyclonic <- rep(polarity == "cyclonic", nrow(one))
      # AVISO v2 ships polarity as a column; META3 splits it across files, so
      # fall back on which argument the table arrived on
      part$cyclonicType <- if (!is.null(cycTypeCol) && cycTypeCol %in% names(one)) {
        as.numeric(one[[cycTypeCol]])
      } else {
        ifelse(part$isCyclonic, -1, 1)
      }
      parts[[length(parts) + 1L]] <- part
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
#'   equally on any list columns.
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
#' The AVISO files ship 0:360, META3 with excursions below 0 and above 360; both
#' originals fixed this with conditional reassignments that fail outside
#' [-360, 720].
#'
#' @param lon Numeric vector of longitudes in any convention.
#'
#' @return Numeric vector in [-180, 180).
#' @keywords internal
wrap180 <- function(lon) ((lon + 180) %% 360) - 180


#' Rectangular positional-error polygons around a set of positions
#'
#' Reproduces `EddyAppend.R`'s `POLYGON((...))` WKT strings: the rectangle is
#' built in geographic coordinates and then projected, so its projected corners
#' are joined by straight lines and the shape is not a rectangle in the
#' projection. Vertex order (NW, NE, SE, SW, NW) is the original's.
#'
#' @param lon,lat Numeric vectors of the same length.
#' @param dLon,dLat Numeric, half-width and half-height in decimal degrees.
#' @param from,to Numeric EPSG codes.
#'
#' @return An `sfc` of polygons in CRS `to`, or of points where both half-extents
#'   are zero, since a zero-area polygon is not valid geometry. Latitudes are
#'   clamped to [-90, 90], which the original did not do because no Atlantic
#'   bluefin came within `dLat` of a pole.
#' @keywords internal
errorPolygons <- function(lon, lat, dLon, dLat, from, to) {
  if (dLon == 0 && dLat == 0) {
    return(xyToPoints(projectXY(lon, lat, from, to), to))
  }
  north <- pmin(lat + dLat, 90)
  south <- pmax(lat - dLat, -90)
  west <- lon - dLon
  east <- lon + dLon
  polys <- lapply(seq_along(lon), function(i) {
    sf::st_polygon(list(cbind(
      c(west[i], east[i], east[i], west[i], west[i]),
      c(north[i], north[i], south[i], south[i], north[i]))))
  })
  sf::st_transform(sf::st_sfc(polys, crs = from), to)
}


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


#' Build a point geometry column from a coordinate matrix
#'
#' @param m Two-column numeric matrix, already in CRS `crs`.
#' @param crs Numeric EPSG code.
#'
#' @return An `sfc` of points.
#' @keywords internal
xyToPoints <- function(m, crs) {
  sf::st_geometry(sf::st_as_sf(data.frame(.x = m[, 1], .y = m[, 2]),
                               coords = c(".x", ".y"), crs = crs))
}


#' Euclidean distance from every row of a coordinate matrix to one point
#'
#' Valid because everything has already been projected to an equal-area CRS in
#' metres. Replaces both originals' per-pair `sf::st_distance()` calls, which
#' dominated their runtime.
#'
#' @param m Two-column numeric matrix.
#' @param p Numeric vector of length 2.
#'
#' @return Numeric vector, `nrow(m)` long.
#' @keywords internal
euclid <- function(m, p) sqrt((m[, 1] - p[1])^2 + (m[, 2] - p[2])^2)
