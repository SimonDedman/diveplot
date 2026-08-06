#' Append thermal excess and rates of change to a high-frequency tag record
#'
#' Standalone extraction of the "ExcessTemp VV TV LV calcs" and immediately
#' following "VV out of range" / "Depth spikes 1 row" blocks of
#' `R/DeadSensor.R`. These sit inside the dead-sensor script only because that
#' was the first script to touch the raw record; the calculation itself has
#' nothing to do with sensor death, and its outputs (`VertVelo` in particular)
#' are consumed downstream by [summariseDayNight()], [addForageDive()], and the
#' diel statistics, so it is pulled out here as its own step.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the per-file folder loop, beeps) has been stripped: this takes a data frame
#' in and returns the same data frame with the new columns appended.
#'
#' @param df Data frame of the high-frequency tag record, one row per sample,
#'   in time order within each animal.
#' @param fishID Character, name of the individual-animal identifier column.
#'   Rates are computed within each animal, so no rate straddles the boundary
#'   between two deployments. Pass `NULL` if `df` holds a single animal.
#'   Default `"fishID"`.
#' @param datetime Character, name of the timestamp column (`POSIXct`). Default
#'   `"DateTimeUTCmin5"`.
#' @param depth Character, name of the depth column, metres positive-down.
#'   Default `"Depth.m."`.
#' @param intTemp Character, name of the internal (body) temperature column,
#'   degrees C. Pass `NULL` to skip `ExcessTemp.C.`. Default `"IntTemp.C."`.
#' @param extTemp Character, name of the external (water) temperature column,
#'   degrees C. Pass `NULL` to skip `ExcessTemp.C.` and `TempVelo`. Default
#'   `"ExtTemp.C."`.
#' @param light Character, name of the light-level column. Pass `NULL` to skip
#'   `LtVelo`. Default `"Lt"`.
#' @param vvLimit Numeric, absolute vertical velocity in metres per minute
#'   beyond which a value is treated as a sensor artefact and set to `NA`. The
#'   original used 900, noting real values top out around 850. `NULL` disables
#'   the check.
#' @param despike Logical. `TRUE` (default) applies the original's single-row
#'   depth-spike rule: where vertical velocity exceeds `spikeUp` and the very
#'   next sample is below `spikeDown`, the fish cannot have gone down and back
#'   up that fast, so the depth reading is a spike. That row's depth, and both
#'   rows' vertical velocities, are set to `NA`.
#' @param spikeUp,spikeDown Numeric, the metres-per-minute thresholds for
#'   `despike`. Defaults `300` and `-300`.
#'
#' @return `df` with up to four extra columns:
#'   \describe{
#'     \item{`ExcessTemp.C.`}{Thermal excess, internal minus external
#'       temperature, degrees C.}
#'     \item{`VertVelo`}{Vertical velocity, metres per minute, positive
#'       descending.}
#'     \item{`TempVelo`}{Rate of change of external temperature, degrees C per
#'       minute.}
#'     \item{`LtVelo`}{Rate of change of light level, units per minute.}
#'   }
#'   Rates are aligned to the *end* of each interval, so the value on row `i` is
#'   the rate of change between rows `i - 1` and `i`, and the first row of each
#'   animal is `NA`. `Inf`, `-Inf`, and `NaN` are converted to `NA`. If
#'   `despike = TRUE` the depth column is also modified in place. Row order is
#'   unchanged.
#'
#' @section Required input columns:
#' `datetime`, `depth`; `fishID` unless `NULL`.
#'
#' @section Produced columns:
#' `ExcessTemp.C.`, `VertVelo`, `TempVelo`, `LtVelo`.
#'
#' @details Runs on the raw extracted record, before any daily summary. The only
#'   upstream requirement is that the record is sorted by time within animal.
#'
#'   Not carried over from the original: the multi-row `VVbug` depth-spike
#'   block, which walks forward from a `VertVelo > 600` sample with an
#'   anomalously high ratio to its neighbours until a matching negative
#'   excursion, and blanks the run between. That rule was hand-tuned per fish
#'   (`654` for one deployment, `-720` for another) and is not safely
#'   generalisable; see `R/DeadSensor.R` from the "Depth spikes multirow"
#'   comment if you need it.
#'
#' @examples
#' \dontrun{
#' rec <- addVelocities(rec)
#' hist(abs(rec$VertVelo))     # real bluefin values top out around 850 m/min
#' }
#'
#' @seealso `R/DeadSensor.R` for the original pipeline version;
#'   [flagDeadSensor()] for the sensor-death detection it was embedded in.
#' @export
addVelocities <- function(df,
                          fishID = "fishID",
                          datetime = "DateTimeUTCmin5",
                          depth = "Depth.m.",
                          intTemp = "IntTemp.C.",
                          extTemp = "ExtTemp.C.",
                          light = "Lt",
                          vvLimit = 900,
                          despike = TRUE,
                          spikeUp = 300,
                          spikeDown = -300) {

  fnName <- "addVelocities"
  checkCols(df, c(datetime = datetime, depth = depth), fnName)
  checkCols(df, list(fishID = fishID, `internal temp` = intTemp,
                     `external temp` = extTemp, light = light), fnName)

  outCols <- c(if (!is.null(intTemp) && !is.null(extTemp)) "ExcessTemp.C.",
               "VertVelo",
               if (!is.null(extTemp)) "TempVelo",
               if (!is.null(light)) "LtVelo")
  warnOverwrite(df, outCols, fnName)

  original <- df
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  n <- nrow(df)
  if (!n) return(matchClass(df, original))

  tm <- df[[datetime]]
  if (!inherits(tm, c("POSIXct", "POSIXt"))) {
    stop(fnName, ": column `", datetime, "` must be POSIXct, not ", class(tm)[1], ".")
  }

  # first row of each animal has no preceding sample, so no rate
  grp <- if (is.null(fishID)) rep(1L, n) else df[[fishID]]
  isFirst <- c(TRUE, grp[-1] != grp[-n] | is.na(grp[-1]) != is.na(grp[-n]))

  # minutes elapsed since the previous sample
  dt <- c(NA_real_, as.numeric(difftime(tm[-1], tm[-n], units = "mins")))
  dt[isFirst] <- NA_real_

  rateOf <- function(v) {
    v <- as.numeric(v)
    c(NA_real_, v[-1] - v[-n]) / dt
  }

  if (!is.null(intTemp) && !is.null(extTemp)) {
    df[["ExcessTemp.C."]] <- as.numeric(df[[intTemp]]) - as.numeric(df[[extTemp]])
  }
  df[["VertVelo"]] <- rateOf(df[[depth]])
  if (!is.null(extTemp)) df[["TempVelo"]] <- rateOf(df[[extTemp]])
  if (!is.null(light))   df[["LtVelo"]]   <- rateOf(df[[light]])

  # division by a zero time step, or by NA, yields Inf / NaN
  for (cc in outCols) {
    v <- df[[cc]]
    v[is.infinite(v) | is.nan(v)] <- NA_real_
    df[[cc]] <- v
  }

  if (!is.null(vvLimit)) {
    df[["VertVelo"]][!is.na(df[["VertVelo"]]) & abs(df[["VertVelo"]]) > vvLimit] <- NA_real_
  }

  if (despike) {
    vv <- df[["VertVelo"]]
    nxt <- c(vv[-1], NA_real_)
    sameAnimalNext <- c(!isFirst[-1], FALSE)   # row i and row i + 1 are one animal
    spike <- which(!is.na(vv) & !is.na(nxt) & vv > spikeUp & nxt < spikeDown & sameAnimalNext)
    if (length(spike)) {
      df[spike, depth] <- NA_real_
      df[spike, "VertVelo"] <- NA_real_
      df[spike + 1L, "VertVelo"] <- NA_real_
    }
  }

  matchClass(df, original)
}
