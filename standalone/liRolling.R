#' Rolling linearity index along a track
#'
#' Linearity index (LI) is the straight-line distance between the endpoints of a
#' window divided by the path distance actually travelled within it. Values
#' approaching 1 indicate linear (transiting) paths, values approaching 0
#' indicate tortuous (searching / resident) paths.
#'
#' Standalone version of `liRolling.R`, which the original
#' `R/diveClassify1transit.R` `source()`d from a hard-coded Dropbox path. The
#' `library()` calls and magrittr pipe have been removed, and the window
#' mismatch described under `legacyWindow` has been corrected.
#'
#' @param df Data frame of successive positions for a **single** animal, already
#'   in time order. One row per position.
#' @param coords Character vector of length 2, the longitude and latitude column
#'   names, in that order. Default `c("lon", "lat")`.
#' @param roll Integer, window size in rows. Cermeno grouped every 5-6 days, so
#'   with daily positions the default of `5` gives a 5-day window.
#' @param crs Numeric EPSG code for the input coordinates. Default `4326`
#'   (WGS84 lon/lat), which makes [sf::st_distance()] return geodesic metres.
#' @param legacyWindow Logical. `FALSE` (default) sums exactly the `roll - 1`
#'   step distances spanned by the numerator, so numerator and denominator
#'   describe the same window. `TRUE` restores the original behaviour, which
#'   summed `roll` steps against a numerator spanning only `roll - 1` of them, for
#'   reproducing previously published runs. See the Details section.
#'
#' @return Numeric vector of length `nrow(df)`. The first `roll - 1` elements are
#'   `NA` (no complete window yet).
#'
#' @section Required input columns:
#' `coords` (longitude, latitude).
#'
#' @details \strong{Corrected behaviour.} The original summed `roll` step
#'   distances for the denominator while measuring the numerator as the
#'   straight-line distance across `roll` positions, which is only `roll - 1`
#'   steps. The denominator therefore included one step travelled *before* the
#'   window opened, and it also began at the wrong row: with `na.rm = FALSE` the
#'   leading `NA` step meant the first complete window returned `NA`. The
#'   practical consequence is that every linearity index was biased low, by
#'   roughly one step's worth of path length, so tracks looked slightly more
#'   tortuous than they were and the bias was largest where one step dominated the
#'   window. The default now sums the `roll - 1` steps the numerator actually
#'   spans; pass `legacyWindow = TRUE` to restore the original.
#'
#' @references
#' Spencer SR, Cameron GN, Swihart RK (1990) Operationally defining home range:
#' temporal dependence exhibited by hispid cotton rats. *Ecology* 71:1817-1822.
#'
#' Wells RJD et al. (2018) *Frontiers in Marine Science* 5:321.
#'
#' @examples
#' \dontrun{
#' fish <- subset(daily, fishID == "5112003")
#' fish$li5day <- liRolling(fish, coords = c("lon", "lat"), roll = 5)
#'
#' # the original's mismatched window, for reproducing a published run
#' fish$li5dayLegacy <- liRolling(fish, roll = 5, legacyWindow = TRUE)
#' }
#'
#' @seealso [addTransitMetrics()], which calls this per animal and writes the
#'   result to `li5day`.
#' @export
liRolling <- function(df,
                      coords = c("lon", "lat"),
                      roll = 5,
                      crs = 4326,
                      legacyWindow = FALSE) {

  fnName <- "liRolling"
  checkCols(df, coords, fnName)
  needPkgs(c("sf", "RcppRoll"), fnName)

  n <- nrow(df)
  if (n < roll) return(rep(NA_real_, n))

  locs <- sf::st_set_crs(sf::st_as_sf(x = as.data.frame(df), coords = coords), crs)

  # step distances: element i is the distance from position i - 1 to position i
  stepDist <- c(NA_real_, as.numeric(sf::st_distance(locs[-n, ], locs[-1, ], by_element = TRUE)))

  # denominator: path distance travelled within the window
  # roll_sumr is right-aligned: element i is the sum of the preceding n elements
  # ending at i. With n = roll - 1 that is exactly the roll - 1 steps spanned by
  # the numerator; legacy n = roll also picks up the step into the window.
  pathDist <- RcppRoll::roll_sumr(stepDist, n = if (legacyWindow) roll else roll - 1L, na.rm = FALSE)

  # numerator: straight-line distance from the first to the last position of the window
  lead <- locs[seq.int(roll, n), ]
  netDist <- c(rep(NA_real_, roll - 1L),
               as.numeric(sf::st_distance(locs[seq_len(n - roll + 1L), ], lead, by_element = TRUE)))

  as.numeric(netDist / pathDist)
}
