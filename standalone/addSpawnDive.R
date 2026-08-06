#' Score and classify animal-days as spawning behaviour
#'
#' Standalone extraction of the criteria-and-score machinery of
#' `R/diveClassify2spawn.R` (pipeline step 16), the spawning classifier for
#' Atlantic bluefin tuna (*Thunnus thynnus*). For each animal-day it evaluates up
#' to twelve expert-opinion criteria: calendar, thermal, body-size, movement, and
#' dive-behaviour, sums the ones that pass into a `SpawnScore`, and returns a
#' logical `SpawnDive` verdict.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the `AllDailies` load, the `write_csv` of the criteria table, the `ksbrute`
#' out-of-distribution tests, the `gbm.auto` boosted regression tree fits and
#' their `Abundance_Preds_All.csv` re-reads, the EA candidate-list join,
#' `install_github`, beeps, package loading) has been stripped: this takes a data
#' frame in and returns the same data frame with the new columns appended. The
#' externally derived predictions that the stripped code merged in are reinstated
#' through the `spawnProb` argument.
#'
#' @param df Data frame with one row per animal-day, as produced upstream by
#'   [summariseDayNight()] and appended to by the intervening pipeline steps.
#' @param month Character, name of the calendar month column (1-12), as added by
#'   `R/StockClassify.R`. If `NULL`, the month is derived from `date` instead.
#'   Set both to `NULL` to drop the calendar criterion. Default `"Month"`.
#' @param date Character, name of the date column, used only to derive the month
#'   when `month` is `NULL`. Default `"Date"`.
#' @param rangeITempNight Character, name of the night-time internal (body)
#'   temperature range column, degrees C. Default `"RangeITempNight"`. `NULL` to
#'   drop the criterion.
#' @param maxSST Character, name of the daily maximum remote-sensed sea surface
#'   temperature column, degrees C. Default `"MaxSST24h"`. `NULL` to drop.
#' @param minITempNight Character, name of the night-time minimum internal
#'   temperature column, degrees C. Default `"MinITempNight"`, but see the
#'   warning in Details about what that column actually holds. `NULL` to drop.
#' @param fishLength Character, name of the curved fork length column,
#'   centimetres, as produced by [addTransitMetrics()]. Default `"FishLengthCm"`.
#'   `NULL` to drop.
#' @param kmeansBinary Character, name of the binary transit/resident k-means
#'   cluster column from [addPathCluster()], `1` transit and `0` resident.
#'   Default `"kmeansBinary"`. `NULL` to drop.
#' @param stepLength Character, name of the daily step-length column, kilometres,
#'   from [addTransitMetrics()]. Default `"StepLengthKm"`. `NULL` to drop.
#' @param li5day Character, name of the five-day rolling linearity index column
#'   from [liRolling()]. Default `"li5day"`. `NULL` to drop.
#' @param maxDepth Character, name of the daily maximum depth column, metres
#'   positive-down. Default `"MaxDepth24h"`. `NULL` to drop.
#' @param surfFreqNight Character, name of the night-time surface-visit
#'   frequency column, a proportion of 0-1. Default `"SurfFreqNight"`. `NULL` to
#'   drop.
#' @param ildDiveCountSum Character, name of the summed daily count of dives
#'   descending through the isothermal layer. Default
#'   `"ild_dive_cnt_desc_gl_Sum"`. `NULL` to drop.
#' @param forageHours Character, name of the count of foraging hours per day
#'   from [addForageDive()], i.e. hours whose `MeanVVHr` reached the foraging
#'   threshold. Default `"ForageHours"`. `NULL` to drop. Note this one comes from
#'   a *downstream* pipeline step, see Details.
#' @param spawnProb Character, name of an optional column of externally derived
#'   0-1 spawning probabilities that override the score-based verdict wherever
#'   they are not `NA`. In the original these were the boosted regression tree's
#'   `PredAbund` predictions, re-read from `Abundance_Preds_All.csv` and renamed
#'   `SpawnProb`. Default `NULL`, i.e. rules only.
#' @param spawnMonths Numeric vector of length 2, the inclusive first and last
#'   calendar months of the spawning window. Default `c(4, 8)`, April to August,
#'   wide enough to catch the late Slope Sea season.
#' @param rangeITempNightMax Numeric, night-time internal temperature range in
#'   degrees C at or below which `RangeITempNightU` passes. Default `3`: a
#'   spawning fish holds a stable body temperature overnight.
#' @param sstMin Numeric, daily maximum SST in degrees C at or above which `SSTO`
#'   passes. Default `20`, deliberately loose; the literature values the original
#'   cites are 21 (Cermeño), 22 (Rooker), and 24 for seven consecutive days
#'   (Block).
#' @param minITempNightMin Numeric, night-time minimum internal temperature in
#'   degrees C at or above which `MinITempNightO` passes. Default `23`, which the
#'   original notes is loose enough to pass most June days, on the argument that
#'   false positives here are cheaper than false negatives.
#' @param fishLengthMin Numeric, length in centimetres at or above which
#'   `FishLengthO` passes. Default `120`, the Slope Sea maturity figure from
#'   Richardson et al. (2016); Mediterranean fish mature from about 103-130 cm.
#'   Do not loosen this: a lax size criterion sweeps in immature fish wholesale.
#' @param residentCluster Numeric, the value of `kmeansBinary` denoting a
#'   resident day. Default `0`, matching [addPathCluster()].
#' @param stepLengthMax Numeric, daily step length in kilometres strictly below
#'   which `StepLengthU` passes. Default `10`.
#' @param li5dayMax Numeric, five-day linearity index strictly below which
#'   `li5dayU` passes. Default `0.3`.
#' @param maxDepthMax Numeric, daily maximum depth in metres at or below which
#'   `DepthU` passes. Default `275`, from Teo et al. (2007), 203 + 76 m; Rooker
#'   gives 200.
#' @param surfFreqNightMin Numeric, night-time surface-visit proportion at or
#'   above which `SurfFreqNightO` passes. Default `0.3`.
#' @param ildDiveCountSumMin Numeric, summed descending isothermal-layer dive
#'   count at or above which `ild_dive_cnt_desc_gl_SumO` passes. Default `12`.
#' @param forageHoursMin Numeric, foraging hours at or above which `ForageHoursO`
#'   passes. Default `12`.
#' @param scoreCols Character vector, which of the twelve criteria columns count
#'   towards `SpawnScore`, named as in `outCols`. Default `NULL`, meaning every
#'   criterion that was actually collected. See Details for why you might want
#'   the ten-criterion variant.
#' @param spawnScorePropMin Numeric, proportion of the *available* criteria at or
#'   above which a day is called a spawning day. Default `2/3`, i.e. 8 of 12 when
#'   every criterion is testable. Used unless `legacyNaAsFail` is `TRUE`.
#' @param spawnScoreMin Numeric, absolute `SpawnScore` at or above which a day is
#'   called a spawning day when `legacyNaAsFail = TRUE`. Default `8`.
#' @param spawnProbThreshold Numeric, `spawnProb` value strictly above which a
#'   day is called a spawning day, where that column supplies one. Default `0.5`.
#' @param legacyNaAsFail Logical. `FALSE` (default) scores each day against the
#'   criteria that were actually testable on it; `TRUE` restores the original's
#'   treatment of a missing input as a failed criterion. See the "Corrected
#'   behaviour" heading in Details.
#' @param verbose Logical. `TRUE` reports which criteria were skipped for want of
#'   an input column. Default `FALSE`.
#' @param outCols Character vector of length 15, names of the columns to write:
#'   the twelve criteria in the order documented below, then `SpawnScore`,
#'   `SpawnCriteriaN`, and `SpawnDive`.
#'
#' @return `df` with up to fifteen extra columns:
#'   \describe{
#'     \item{`MonthAtoA`}{Logical, the date falls in the April-to-August spawning
#'       window.}
#'     \item{`RangeITempNightU`}{Logical, night-time body temperature range is at
#'       or under `rangeITempNightMax`.}
#'     \item{`SSTO`}{Logical, daily maximum SST is at or over `sstMin`.}
#'     \item{`MinITempNightO`}{Logical, night-time minimum body temperature is at
#'       or over `minITempNightMin`.}
#'     \item{`FishLengthO`}{Logical, the fish is at or over `fishLengthMin`, i.e.
#'       plausibly mature.}
#'     \item{`kmeansResident`}{Logical, the day clustered as resident rather than
#'       transit.}
#'     \item{`StepLengthU`}{Logical, daily step length is under `stepLengthMax`.}
#'     \item{`li5dayU`}{Logical, the five-day track linearity is under
#'       `li5dayMax`, i.e. the path is tortuous.}
#'     \item{`DepthU`}{Logical, daily maximum depth is at or under
#'       `maxDepthMax`.}
#'     \item{`SurfFreqNightO`}{Logical, night-time surfacing is at or over
#'       `surfFreqNightMin`.}
#'     \item{`ild_dive_cnt_desc_gl_SumO`}{Logical, descending isothermal-layer
#'       dives are at or over `ildDiveCountSumMin`.}
#'     \item{`ForageHoursO`}{Logical, foraging hours are at or over
#'       `forageHoursMin`.}
#'     \item{`SpawnScore`}{Integer, the number of `scoreCols` criteria that
#'       passed, `NA` counting as a failure exactly as in the original.}
#'     \item{`SpawnCriteriaN`}{Integer, the number of `scoreCols` criteria that
#'       were testable on that day, i.e. not `NA`. The denominator `SpawnScore`
#'       lacks.}
#'     \item{`SpawnDive`}{Logical, the spawning verdict.}
#'   }
#'   A criterion whose input column argument is `NULL` is not written and does
#'   not enter the score. Row order and row count are unchanged.
#'
#' @section Required input columns:
#' None individually: every criterion may be dropped by passing `NULL`, and the
#' function errors only if that leaves nothing to score. A column named by a
#' non-`NULL` argument must exist. With the defaults: `Month` (or `Date`),
#' `RangeITempNight`, `MaxSST24h`, `MinITempNight`, `FishLengthCm`,
#' `kmeansBinary`, `StepLengthKm`, `li5day`, `MaxDepth24h`, `SurfFreqNight`,
#' `ild_dive_cnt_desc_gl_Sum`, and `ForageHours`; plus `spawnProb` if supplied.
#'
#' @section Produced columns:
#' `MonthAtoA`, `RangeITempNightU`, `SSTO`, `MinITempNightO`, `FishLengthO`,
#' `kmeansResident`, `StepLengthU`, `li5dayU`, `DepthU`, `SurfFreqNightO`,
#' `ild_dive_cnt_desc_gl_SumO`, `ForageHoursO`, `SpawnScore`, `SpawnCriteriaN`,
#' `SpawnDive`.
#'
#' @details Every input is consumed, none is computed. The seven `Daily*` columns
#'   that the pipeline README lists against this step (`DailyMaxDepth`,
#'   `DailyMeanDepth`, `DailyRangeDiffIntTemp`, `DailyMinIntTemp`,
#'   `DailyMinExtTemp`, `DailyMeanILD`, `DailyMeanILDtemp`) are all the same
#'   computations that [summariseDayNight()] now performs under the names
#'   `MaxDepth24h`, `MeanDepth24h`, `RangeITemp24h`, `MinITemp24h`,
#'   `MinETemp24h`, `MeanILD24h`, and `MeanILDtemp24h`, so none is recomputed
#'   here; the shipped script already reads them off the daily frame and refers
#'   to the `Daily*` names only in commented-out predecessors of the current
#'   criteria. Likewise the fish-length section the README attributes to this
#'   step duplicates [addTransitMetrics()], which is where `FishLengthCm` now
#'   comes from, so it is consumed rather than recomputed.
#'
#'   Upstream dependencies, in pipeline order: [summariseDayNight()] for the
#'   thermal, depth, SST, surfacing, and isothermal-layer-dive summaries;
#'   [addTransitMetrics()] and [liRolling()] for `FishLengthCm`, `StepLengthKm`,
#'   and `li5day`; [addPathCluster()] for `kmeansBinary`; `R/StockClassify.R` for
#'   `Month`. `ForageHours` comes from [addForageDive()], which the README places
#'   at step 17, one step *after* this one: the shipped script reads it from an
#'   `AllDailies` file assembled after a full pipeline pass, so on a first run
#'   through fresh data pass `forageHours = NULL` and score out of eleven.
#'
#'   A trap worth naming: under [summariseDayNight()]'s default
#'   `legacyMinTemp = TRUE`, the column shipped as `MinITempNight` holds a *mean*
#'   rather than a minimum. `MinITempNightO` therefore tests a nightly mean body
#'   temperature against `minITempNightMin` unless the day/night summary was run
#'   with `legacyMinTemp = FALSE`, in which case the same threshold is being
#'   applied to a genuinely colder statistic and will pass far fewer days.
#'   Whichever you choose, keep it consistent across a dataset.
#'
#'   `scoreCols` exists because the two shipped versions of this script disagree.
#'   `diveClassify2spawnTest.R` scores out of ten, omitting `StepLengthU` and
#'   `li5dayU`; the authoritative `diveClassify2spawn.R` scores out of twelve,
#'   with the note "most, and 2nd most discriminatory. Was why excluded before?".
#'   The default here follows the authoritative twelve. Be aware that the
#'   original's own validation cuts the other way: across the eighteen days of
#'   the documented 1999 Gulf of Mexico spawning window of fish
#'   `5100133_98512_NO99_W11D`, `StepLengthU` passed on 0 days and `li5dayU` on 1,
#'   so including them depresses the score of exactly the days the classifier is
#'   meant to find. Pass
#'   `scoreCols = setdiff(outCols[1:12], c("StepLengthU", "li5dayU"))` for the
#'   ten-criterion variant.
#'
#'   The `SpawnDive` verdict is new. The original stopped at `SpawnScore` and
#'   handed the thresholding to a boosted regression tree trained on
#'   expert-labelled `spawn_location` days, which is not reproducible without the
#'   fitted model, hence `spawnProb`. The default `spawnScorePropMin = 2/3` comes
#'   from the original's own numbers: over that same documented spawning window
#'   the criteria passed 155 times across 18 days, about 8.6 of 12 per day, while
#'   the population median score is 5. Treat it as a starting point and tune it
#'   against labelled days, as the original intended to.
#'
#' @section Corrected behaviour:
#' The original computed the score as
#' `apply(criteria, 1, function(x) length(which(x)))`, which silently counts an
#' `NA` criterion as a failure. `SpawnScore` therefore conflates "tested and
#' failed" with "could not be tested", and the two are not distinguishable
#' afterwards. Because several inputs go missing together in predictable ways (a
#' pop-up tag with no recovered archive has no `ForageHours`; the first days of
#' any track have no `StepLengthKm` and the first five none of `li5day`; a fish
#' of unknown length has no `FishLengthCm`), a fixed threshold on the raw count
#' systematically rejects days with sensor or track gaps regardless of how the
#' testable criteria came out.
#'
#' The default now divides by what was actually testable: `SpawnCriteriaN`
#' records the number of non-`NA` criteria per day and the verdict is
#' `SpawnScore / SpawnCriteriaN >= spawnScorePropMin`, with days having no
#' testable criterion at all returning `NA` rather than `FALSE`. `SpawnScore`
#' itself is untouched, still the plain count of criteria that passed, so any
#' analysis of the score alone reproduces exactly. Set `legacyNaAsFail = TRUE` to
#' restore the absolute test, `SpawnScore >= spawnScoreMin`, and with it the
#' original's missing-data behaviour.
#'
#' @references
#' Block BA, Teo SLH, Walli A, Boustany A, Stokesbury MJW, Farwell CJ, Weng KC,
#' Dewar H, Williams TD (2005) Electronic tagging and population structure of
#' Atlantic bluefin tuna. *Nature* 434:1121-1127.
#'
#' Richardson DE, Marancik KE, Guyon JR, Lutcavage ME, Galuardi B, Lam CH,
#' Walsh HJ, Wildes S, Yates DA, Hare JA (2016) Discovery of a spawning ground
#' reveals diverse migration strategies in Atlantic bluefin tuna
#' (*Thunnus thynnus*). *PNAS* 113:3299-3304.
#'
#' Rooker JR, Alvarado Bremer JR, Block BA, Dewar H, de Metrio G, Corriero A,
#' Kraus RT, Prince ED, Rodriguez-Marin E, Secor DH (2007) Life history and
#' stock structure of Atlantic bluefin tuna (*Thunnus thynnus*). *Reviews in
#' Fisheries Science* 15:265-310.
#'
#' Teo SLH, Boustany A, Dewar H, Stokesbury MJW, Weng KC, Beemer S, Seitz AC,
#' Farwell CJ, Prince ED, Block BA (2007) Annual migrations, diving behavior,
#' and thermal biology of Atlantic bluefin tuna, *Thunnus thynnus*, on their Gulf
#' of Mexico breeding grounds. *Marine Biology* 151:1-18.
#'
#' Aranda G, Abascal FJ, Varela JL, Medina A (2013) Spawning behaviour and
#' post-spawning migration patterns of Atlantic bluefin tuna
#' (*Thunnus thynnus*) ascertained from satellite archival tags. *PLoS ONE*
#' 8:e76445.
#'
#' @examples
#' \dontrun{
#' daily <- addSpawnDive(daily)
#' table(daily$SpawnScore, daily$SpawnDive, useNA = "ifany")
#'
#' # first pass through fresh data, before the forage step has run
#' daily <- addSpawnDive(daily, forageHours = NULL)
#'
#' # reproduce the original exactly: NA counts as a failed criterion,
#' # thresholded on the raw count
#' daily <- addSpawnDive(daily, legacyNaAsFail = TRUE, spawnScoreMin = 8)
#'
#' # the ten-criterion score of diveClassify2spawnTest.R
#' daily <- addSpawnDive(daily,
#'                       scoreCols = c("MonthAtoA", "RangeITempNightU", "SSTO",
#'                                     "MinITempNightO", "FishLengthO",
#'                                     "kmeansResident", "DepthU",
#'                                     "SurfFreqNightO",
#'                                     "ild_dive_cnt_desc_gl_SumO",
#'                                     "ForageHoursO"))
#'
#' # fold in boosted regression tree predictions held in a column
#' daily <- addSpawnDive(daily, spawnProb = "SpawnProb")
#' }
#'
#' @seealso `R/diveClassify2spawn.R` for the original pipeline version and
#'   `R/diveClassify2spawnTest.R` for the exploratory sibling that derived the
#'   thresholds; [addDielStats()] and [addDVM()] for the same
#'   criteria-then-classify pattern applied to diel vertical migration;
#'   [summariseDayNight()], [addTransitMetrics()], [addPathCluster()], and
#'   [addForageDive()] for the inputs.
#' @export
addSpawnDive <- function(df,
                         month = "Month",
                         date = "Date",
                         rangeITempNight = "RangeITempNight",
                         maxSST = "MaxSST24h",
                         minITempNight = "MinITempNight",
                         fishLength = "FishLengthCm",
                         kmeansBinary = "kmeansBinary",
                         stepLength = "StepLengthKm",
                         li5day = "li5day",
                         maxDepth = "MaxDepth24h",
                         surfFreqNight = "SurfFreqNight",
                         ildDiveCountSum = "ild_dive_cnt_desc_gl_Sum",
                         forageHours = "ForageHours",
                         spawnProb = NULL,
                         spawnMonths = c(4, 8),
                         rangeITempNightMax = 3,
                         sstMin = 20,
                         minITempNightMin = 23,
                         fishLengthMin = 120,
                         residentCluster = 0,
                         stepLengthMax = 10,
                         li5dayMax = 0.3,
                         maxDepthMax = 275,
                         surfFreqNightMin = 0.3,
                         ildDiveCountSumMin = 12,
                         forageHoursMin = 12,
                         scoreCols = NULL,
                         spawnScorePropMin = 2 / 3,
                         spawnScoreMin = 8,
                         spawnProbThreshold = 0.5,
                         legacyNaAsFail = FALSE,
                         verbose = FALSE,
                         outCols = c("MonthAtoA", "RangeITempNightU", "SSTO",
                                     "MinITempNightO", "FishLengthO",
                                     "kmeansResident", "StepLengthU", "li5dayU",
                                     "DepthU", "SurfFreqNightO",
                                     "ild_dive_cnt_desc_gl_SumO",
                                     "ForageHoursO", "SpawnScore",
                                     "SpawnCriteriaN", "SpawnDive")) {

  fnName <- "addSpawnDive"
  if (length(outCols) != 15L) stop(fnName, ": `outCols` must be length 15.")
  if (length(spawnMonths) != 2L) stop(fnName, ": `spawnMonths` must be length 2.")

  # The calendar criterion takes a month column if it has one, otherwise derives
  # the month from the date. Only the one that will be used is required.
  monthSource <- if (!is.null(month)) month else date
  checkCols(df, list(month = monthSource, rangeITempNight = rangeITempNight,
                     maxSST = maxSST, minITempNight = minITempNight,
                     fishLength = fishLength, kmeansBinary = kmeansBinary,
                     stepLength = stepLength, li5day = li5day,
                     maxDepth = maxDepth, surfFreqNight = surfFreqNight,
                     ildDiveCountSum = ildDiveCountSum,
                     forageHours = forageHours, spawnProb = spawnProb),
            fnName)

  n <- nrow(df)

  # Each criterion is a plain comparison, so NA in gives NA out. That NA is
  # load-bearing below: it is what separates "failed" from "untestable".
  crit <- list()

  if (!is.null(monthSource)) {
    m <- df[[monthSource]]
    if (is.null(month)) m <- as.integer(format(as.Date(m), "%m"))
    m <- as.numeric(m)
    crit[[outCols[1]]] <- m >= spawnMonths[1] & m <= spawnMonths[2]
  }

  if (!is.null(rangeITempNight))
    crit[[outCols[2]]] <- as.numeric(df[[rangeITempNight]]) <= rangeITempNightMax

  # Deliberately loose against the literature (Cermeño 21, Rooker 22, Block 24
  # sustained): the fish selects any temperature up to the SST ceiling, so the
  # ceiling is the informative quantity, and false positives here are filtered
  # by the other criteria rather than by this one.
  if (!is.null(maxSST))
    crit[[outCols[3]]] <- as.numeric(df[[maxSST]]) >= sstMin

  if (!is.null(minITempNight))
    crit[[outCols[4]]] <- as.numeric(df[[minITempNight]]) >= minITempNightMin

  # Maturity gate. Bluefin under 200 cm CFL were not recorded entering a known
  # ICCAT spawning area, so an over-lax threshold here recruits immature fish in
  # bulk and swamps everything downstream.
  if (!is.null(fishLength))
    crit[[outCols[5]]] <- as.numeric(df[[fishLength]]) >= fishLengthMin

  if (!is.null(kmeansBinary))
    crit[[outCols[6]]] <- as.numeric(df[[kmeansBinary]]) == residentCluster

  # Strict `<` on the two movement criteria, `<=` elsewhere: the original's
  # inconsistency, kept.
  if (!is.null(stepLength))
    crit[[outCols[7]]] <- as.numeric(df[[stepLength]]) < stepLengthMax

  if (!is.null(li5day))
    crit[[outCols[8]]] <- as.numeric(df[[li5day]]) < li5dayMax

  if (!is.null(maxDepth))
    crit[[outCols[9]]] <- as.numeric(df[[maxDepth]]) <= maxDepthMax

  if (!is.null(surfFreqNight))
    crit[[outCols[10]]] <- as.numeric(df[[surfFreqNight]]) >= surfFreqNightMin

  if (!is.null(ildDiveCountSum))
    crit[[outCols[11]]] <- as.numeric(df[[ildDiveCountSum]]) >= ildDiveCountSumMin

  if (!is.null(forageHours))
    crit[[outCols[12]]] <- as.numeric(df[[forageHours]]) >= forageHoursMin

  if (!length(crit))
    stop(fnName, ": every criterion input is NULL, so there is nothing to score.")

  if (verbose) {
    skipped <- setdiff(outCols[1:12], names(crit))
    if (length(skipped))
      message(fnName, ": criteria skipped for want of an input column: ",
              paste(skipped, collapse = ", "), ". Scoring out of ",
              length(crit), ".")
  }

  if (is.null(scoreCols)) {
    scoreCols <- names(crit)
  } else {
    unknown <- setdiff(scoreCols, outCols[1:12])
    if (length(unknown))
      stop(fnName, ": `scoreCols` names criteria that do not exist: ",
           paste(unknown, collapse = ", "), ".")
    scoreCols <- intersect(scoreCols, names(crit))
    if (!length(scoreCols))
      stop(fnName, ": none of `scoreCols` was collected, so there is nothing ",
           "to score.")
  }

  warnOverwrite(df, c(names(crit), outCols[13:15]), fnName)

  # rowSums(na.rm = TRUE) over a logical matrix is the vectorised equivalent of
  # the original's apply(., 1, function(x) length(which(x))): NA counts as FALSE.
  critMat <- matrix(unlist(crit[scoreCols], use.names = FALSE),
                    nrow = n, ncol = length(scoreCols),
                    dimnames = list(NULL, scoreCols))
  spawnScore <- as.integer(rowSums(critMat, na.rm = TRUE))
  criteriaN <- as.integer(rowSums(!is.na(critMat)))

  if (legacyNaAsFail) {
    spawnDive <- spawnScore >= spawnScoreMin
  } else {
    prop <- ifelse(criteriaN > 0L, spawnScore / criteriaN, NA_real_)
    spawnDive <- prop >= spawnScorePropMin
  }

  # Model predictions, which in the original arrived by merge from disk and took
  # precedence over the rules wherever they existed.
  if (!is.null(spawnProb)) {
    p <- as.numeric(df[[spawnProb]])
    hit <- !is.na(p)
    spawnDive[hit] <- p[hit] > spawnProbThreshold
  }

  for (nm in names(crit)) df[[nm]] <- crit[[nm]]
  df[[outCols[13]]] <- spawnScore
  df[[outCols[14]]] <- criteriaN
  df[[outCols[15]]] <- spawnDive
  df
}
