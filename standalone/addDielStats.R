#' Append diel vertical migration criteria flags to a daily summary
#'
#' Standalone extraction of the criteria-collecting half of
#' `R/diveClassify7diel.R` (pipeline step 14; dive type 6 of the eight-type
#' "BB8" scheme: diel vertical migration, the isolume / mesopelagic
#' prey-following pattern of deep days and shallow nights). For each animal-day
#' it evaluates the five expert-opinion criteria that a DVM day must satisfy:
#' three depth criteria and two light criteria.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the loadlist/savelist incremental-merge block, the `AllDailiesOriginal`
#' data.table update-by-reference dance, the manually tagged `divetyperesults*.csv`
#' reads, the `gbm.auto` model fit, `<<-` globals, beeps, package
#' loading/unloading) has been stripped: this takes a data frame in and returns
#' the same data frame with the new columns appended.
#'
#' @param df Data frame with one row per animal-day, as produced upstream by
#'   `R/Daynightstats.R`.
#' @param meanDepthDay Character, name of the mean daytime depth column, metres.
#'   Default `"MeanDepthDay"`.
#' @param meanDepthNight Character, name of the mean night-time depth column,
#'   metres. Default `"MeanDepthNight"`.
#' @param meanLt24h Character, name of the mean 24-hour light-level column (raw
#'   tag light counts). Pass `NULL` if the tag has no light sensor, which leaves
#'   `MeanLtU` `FALSE` throughout. Default `"MeanLt24h"`.
#' @param meanLtDay Character, name of the mean daytime light-level column. Pass
#'   `NULL` to leave `DayMinusNtLtU` `FALSE` throughout. Default `"MeanLtDay"`.
#' @param meanLtNight Character, name of the mean night-time light-level column.
#'   Pass `NULL` to leave `DayMinusNtLtU` `FALSE` throughout. Default
#'   `"MeanLtNight"`.
#' @param naPctLtNight Character, name of the column giving the percentage of
#'   night-time light readings that are `NA`. Used to gate *both* light
#'   criteria. Pass `NULL` to leave both light flags `FALSE` throughout. Default
#'   `"NaPctLtNight"`.
#' @param dayDepthMin Numeric, mean daytime depth in metres at or below which
#'   (i.e. deeper than) a day passes `DayDepthO`. Default `230`, assessed as the
#'   shallowest value still returning classic, albeit shallow, mesopelagic days.
#' @param nightDepthMax Numeric, mean night-time depth in metres at or above
#'   which (i.e. shallower than) a night passes `NightDepthU`. Default `150`.
#' @param naPctLtMax Numeric, maximum permitted percentage of missing night-time
#'   light readings before the light criteria are trusted at all. Default `50`.
#' @param meanLt24hMax Numeric, mean 24-hour light level below which `MeanLtU`
#'   passes. Default `150`.
#' @param dayMinusNightLtMax Numeric, day-minus-night light difference below
#'   which `DayMinusNtLtU` passes. Default `100`, the conservative value chosen
#'   from the original's `DayMinusNightLtSort.png`.
#' @param outCols Character vector of length 5, names of the columns to write.
#'   Default `c("DeeperDay", "DayDepthO", "NightDepthU", "MeanLtU",
#'   "DayMinusNtLtU")`.
#'
#' @return `df` with five extra logical columns:
#'   \describe{
#'     \item{`DeeperDay`}{Mean night depth is shallower than mean day depth.
#'       `NA` if either mean is `NA`.}
#'     \item{`DayDepthO`}{Mean day depth is at or over `dayDepthMin`. `NA` if the
#'       mean is `NA`.}
#'     \item{`NightDepthU`}{Mean night depth is at or under `nightDepthMax`. `NA`
#'       if the mean is `NA`.}
#'     \item{`MeanLtU`}{Enough night-time light readings, and mean 24-hour light
#'       is under `meanLt24hMax`. Never `NA`, see Details.}
#'     \item{`DayMinusNtLtU`}{Enough night-time light readings, and day light
#'       minus night light is under `dayMinusNightLtMax`. Never `NA`, see
#'       Details.}
#'   }
#'   Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `meanDepthDay`, `meanDepthNight`; plus `meanLt24h`, `meanLtDay`,
#' `meanLtNight`, and `naPctLtNight` for the two light criteria, each of which
#' may be `NULL` for light-less tags.
#'
#' @section Produced columns:
#' `DeeperDay`, `DayDepthO`, `NightDepthU`, `MeanLtU`, `DayMinusNtLtU`.
#'
#' @details Requires the day/night summary step (`R/Daynightstats.R`, pipeline
#'   step 8) to have run first: this function consumes its per-day means and
#'   `NA`-percentage columns and does no aggregation of the high-frequency
#'   record itself. An earlier incarnation of this pipeline stage
#'   (`diveClassify6DVM.R`) did collect those day/night statistics from the
#'   2-minutely record, but that work has since moved wholesale into
#'   `Daynightstats.R`; the criteria below are all that remains here.
#'
#'   Two `NA`-handling quirks of the original are preserved deliberately. The
#'   three depth criteria are plain comparisons, so they return `NA` when the
#'   underlying mean is `NA`. The two light criteria are initialised `FALSE` and
#'   set `TRUE` through `which()`, which drops `NA`s, so a missing light reading
#'   yields `FALSE` rather than `NA`. The practical consequence, noted in the
#'   original, is that a PAT pop-up tag with no light meter, or an archival tag
#'   with a broken light stalk (perhaps 14% of mesopelagic days), fails both
#'   light criteria automatically. [addDVM()] compensates with a second,
#'   depth-only rule.
#'
#'   Both light criteria are gated on the *night-time* missing-data percentage,
#'   including `DayMinusNtLtU`, which also involves a daytime mean. That is the
#'   original's behaviour, kept as-is; pass `naPctLtNight = "NaPctLtDay"` if you
#'   want the daytime gate instead.
#'
#'   `DeeperDay` duplicates the combination of `DayDepthO` and `NightDepthU`
#'   whenever both of those pass, since `dayDepthMin` exceeds `nightDepthMax`.
#'   The original flagged this as redundant but retained all three, and so does
#'   this, because the three are used independently downstream as boosted
#'   regression tree explanatory variables.
#'
#' @references
#' Aranda G, Abascal FJ, Varela JL, Medina A (2013) Spawning behaviour and
#' post-spawning migration patterns of Atlantic bluefin tuna
#' (*Thunnus thynnus*) ascertained from satellite archival tags. *PLoS ONE*
#' 8:e76445.
#'
#' Wilson SG, Stewart BS, Polovina JJ, Meekan MG, Stevens JD, Galuardi B (2009)
#' Accuracy and precision of archival tag data. *Fisheries Oceanography*
#' 16:547-560.
#'
#' @examples
#' \dontrun{
#' daily <- addDielStats(daily)
#' daily <- addDVM(daily)
#' table(daily$DeeperDay, daily$DayDepthO, useNA = "ifany")
#'
#' # a PAT pop-up with no light sensor
#' daily <- addDielStats(daily, meanLt24h = NULL, meanLtDay = NULL,
#'                       meanLtNight = NULL, naPctLtNight = NULL)
#' }
#'
#' @seealso `R/diveClassify7diel.R` for the original pipeline version;
#'   [addDVM()] for the classification step that consumes these five flags;
#'   `R/Daynightstats.R` for the upstream day/night summaries.
#' @export
addDielStats <- function(df,
                         meanDepthDay = "MeanDepthDay",
                         meanDepthNight = "MeanDepthNight",
                         meanLt24h = "MeanLt24h",
                         meanLtDay = "MeanLtDay",
                         meanLtNight = "MeanLtNight",
                         naPctLtNight = "NaPctLtNight",
                         dayDepthMin = 230,
                         nightDepthMax = 150,
                         naPctLtMax = 50,
                         meanLt24hMax = 150,
                         dayMinusNightLtMax = 100,
                         outCols = c("DeeperDay", "DayDepthO", "NightDepthU",
                                     "MeanLtU", "DayMinusNtLtU")) {

  fnName <- "addDielStats"
  checkCols(df, c(meanDepthDay = meanDepthDay, meanDepthNight = meanDepthNight),
            fnName)
  checkCols(df, list(meanLt24h = meanLt24h, meanLtDay = meanLtDay,
                     meanLtNight = meanLtNight, naPctLtNight = naPctLtNight),
            fnName)
  if (length(outCols) != 5L) stop(fnName, ": `outCols` must be length 5.")
  warnOverwrite(df, outCols, fnName)

  depthDay <- as.numeric(df[[meanDepthDay]])
  depthNight <- as.numeric(df[[meanDepthNight]])

  # mean nightly depth will be well under mean daily depth
  df[[outCols[1]]] <- depthNight < depthDay
  df[[outCols[2]]] <- depthDay >= dayDepthMin
  df[[outCols[3]]] <- depthNight <= nightDepthMax

  # Light criteria: initialised FALSE and filled via which(), so missing light
  # readings resolve to FALSE, not NA. That is load-bearing downstream.
  meanLtU <- rep(FALSE, nrow(df))
  dayMinusNtLtU <- rep(FALSE, nrow(df))

  if (!is.null(naPctLtNight)) {
    naPct <- as.numeric(df[[naPctLtNight]])

    if (!is.null(meanLt24h)) {
      lt24 <- as.numeric(df[[meanLt24h]])
      meanLtU[which(naPct < naPctLtMax & lt24 < meanLt24hMax)] <- TRUE
    }

    # A low mean light level implies low variance anyway, the sensors being near
    # their floor, so the informative light quantity is the day-night difference.
    if (!is.null(meanLtDay) && !is.null(meanLtNight)) {
      ltDay <- as.numeric(df[[meanLtDay]])
      ltNight <- as.numeric(df[[meanLtNight]])
      dayMinusNtLtU[which(naPct < naPctLtMax &
                            (ltDay - ltNight) < dayMinusNightLtMax)] <- TRUE
    }
  }

  df[[outCols[4]]] <- meanLtU
  df[[outCols[5]]] <- dayMinusNtLtU
  df
}
