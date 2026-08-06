#' Classify animal-days as diel vertical migration
#'
#' Standalone extraction of the classification half of `R/diveClassify7diel.R`
#' (pipeline step 14; dive type 6 of the eight-type "BB8" scheme). Turns the
#' five criteria flags from [addDielStats()] into a `DielDive` score and a
#' logical `DVM` verdict: deep, U-shaped daytime diving in the deep scattering
#' layer, with shallow nights.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the loadlist/savelist incremental-merge block, the `AllDailiesOriginal`
#' data.table update-by-reference dance, the manually tagged `divetyperesults*.csv`
#' reads, the `gbm.auto` boosted regression tree fit and its
#' `Abundance_Preds_All.csv` re-read, beeps, package loading/unloading) has been
#' stripped: this takes a data frame in and returns the same data frame with the
#' new columns appended. The externally derived scores that the stripped code
#' merged in are reinstated through the `score` argument.
#'
#' @param df Data frame with one row per animal-day, carrying the five criteria
#'   flags produced by [addDielStats()].
#' @param deeperDay,dayDepthO,nightDepthU,meanLtU,dayMinusNtLtU Character, names
#'   of the five logical criteria columns. Defaults `"DeeperDay"`,
#'   `"DayDepthO"`, `"NightDepthU"`, `"MeanLtU"`, `"DayMinusNtLtU"`, matching
#'   [addDielStats()].
#' @param naPctLtDay Character, name of the column giving the percentage of
#'   daytime light readings that are `NA`. A high value, or a wholly absent
#'   light sensor, is what lets the depth-only rule fire. Pass `NULL` for tags
#'   with no light sensor at all, which is treated as 100% missing. Default
#'   `"NaPctLtDay"`.
#' @param score Character, name of an optional column of externally derived
#'   `DielDive` scores that override the rule-based result wherever they are not
#'   `NA`. In the original these were the manual expert tags read from
#'   `divetyperesults0-5.csv` and `divetyperesultsPassDepthFailLight.csv`,
#'   followed by the boosted regression tree's continuous 0-1 predictions, which
#'   overwrote everything they covered. Default `NULL`, i.e. rules only.
#' @param naPctLtDayMin Numeric, minimum percentage of missing daytime light
#'   readings at which the three depth criteria alone suffice. Default `50`,
#'   chosen over the alternative 25 because it converted 137 false negatives to
#'   true positives against 36 true negatives lost, a 3.8:1 ratio.
#' @param dvmThreshold Numeric, `DielDive` score strictly above which a day is
#'   called DVM. Default `0.25`.
#' @param legacyUnclassifiedNA Logical. `FALSE` (default) sets every day that met
#'   no criterion and received no `score` to `DielDive = 0` and hence
#'   `DVM = FALSE`, matching the `rep(FALSE, nrow())` initialisation the original
#'   gave `DVM` before its merges. `TRUE` restores the original behaviour, in
#'   which the rules only ever assign `1` and unclassified days are left `NA` for
#'   the stripped boosted regression tree to score, for reproducing previously
#'   published runs. See Details.
#' @param outCols Character vector of length 2, names of the columns to write.
#'   Default `c("DielDive", "DVM")`.
#'
#' @return `df` with two extra columns: `DielDive` (numeric, `1` where the rules
#'   fire, otherwise whatever `score` supplies, otherwise `0`, or `NA` under
#'   `legacyUnclassifiedNA = TRUE`) and `DVM` (logical,
#'   `DielDive > dvmThreshold`, so `FALSE` on days that met no criterion under
#'   the default). Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `deeperDay`, `dayDepthO`, `nightDepthU`, `meanLtU`, `dayMinusNtLtU`; plus
#' `naPctLtDay` and `score` if supplied.
#'
#' @section Produced columns:
#' `DielDive`, `DVM`.
#'
#' @details Requires [addDielStats()] to have run first, which in turn requires
#'   the day/night summaries of `R/Daynightstats.R` (pipeline step 8).
#'
#'   A day scores `DielDive = 1` if either rule fires:
#'   \enumerate{
#'     \item all five criteria pass, or
#'     \item the three depth criteria pass and daytime light is at least
#'       `naPctLtDayMin` percent missing, or missing entirely.
#'   }
#'   The second rule exists because the two light criteria are structurally
#'   `FALSE` for a tag with no light meter or a broken light stalk (see the
#'   Details of [addDielStats()]), so without it every PAT pop-up would fail.
#'   The original noted this as a hard failure mode: run on a small increment of
#'   new fish-days, no day passed and the model had no training data at all.
#'
#'   \strong{Corrected behaviour.} Both rules assign only `1`. Every `0` in the
#'   original's `DielDive` came either from an expert manually overturning a
#'   rule-based positive or from the boosted regression tree, whose 14-variable
#'   model predicted a continuous 0-1 probability over the days the rules left
#'   `NA`. That model was fitted from files on disk and is not reproducible here,
#'   so in the original's own terms a day that met no criterion came out `NA`
#'   rather than negative. That is wrong once the tree is out of the picture,
#'   because `NA` propagates: `sum(DVM)` returns `NA`, `mean(DVM, na.rm = TRUE)`
#'   silently drops the non-DVM days and reports a DVM rate of 1, and the
#'   original itself initialised `DVM` as `rep(FALSE, nrow())`, showing that a
#'   day failing the rules was meant to read as not-DVM. The default therefore
#'   scores unclassified days `DielDive = 0`, giving `DVM = FALSE`; pass
#'   `legacyUnclassifiedNA = TRUE` to leave them `NA`, which is the right choice
#'   when a `score` column will be supplied later and `NA` genuinely means
#'   "unscored" rather than "not DVM".
#'
#'   `NA`s in the criteria columns are dropped by the `which()`-based assignment
#'   rather than propagating, so a day with a missing mean depth is simply not
#'   selected. This matches the original exactly.
#'
#'   Rule thresholds were validated against the fitted model: given the full
#'   criteria set, the most influential variables were `MeanDepthDay`,
#'   `NaPctLtNight`, `MeanDepthNight`, `MeanLt24h`, and `NaPctLtDay`, and the
#'   partial-dependence plots broke at the same values that were set by hand.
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
#' sum(daily$DVM, na.rm = TRUE)
#'
#' # leave days that met no criterion unscored rather than negative, as the
#' # original did, for reproducing a previously published run
#' daily <- addDVM(daily, legacyUnclassifiedNA = TRUE)
#'
#' # fold in expert tags or model predictions held in a column
#' daily <- addDVM(daily, score = "DielDivePred")
#' }
#'
#' @seealso `R/diveClassify7diel.R` for the original pipeline version;
#'   [addDielStats()] for the five criteria this consumes.
#' @export
addDVM <- function(df,
                   deeperDay = "DeeperDay",
                   dayDepthO = "DayDepthO",
                   nightDepthU = "NightDepthU",
                   meanLtU = "MeanLtU",
                   dayMinusNtLtU = "DayMinusNtLtU",
                   naPctLtDay = "NaPctLtDay",
                   score = NULL,
                   naPctLtDayMin = 50,
                   dvmThreshold = 0.25,
                   legacyUnclassifiedNA = FALSE,
                   outCols = c("DielDive", "DVM")) {

  fnName <- "addDVM"
  checkCols(df, c(deeperDay = deeperDay, dayDepthO = dayDepthO,
                  nightDepthU = nightDepthU, meanLtU = meanLtU,
                  dayMinusNtLtU = dayMinusNtLtU), fnName)
  checkCols(df, list(naPctLtDay = naPctLtDay, score = score), fnName)
  if (length(outCols) != 2L) stop(fnName, ": `outCols` must be length 2.")
  warnOverwrite(df, outCols, fnName)

  deep <- as.logical(df[[deeperDay]])
  dayO <- as.logical(df[[dayDepthO]])
  nightU <- as.logical(df[[nightDepthU]])
  ltU <- as.logical(df[[meanLtU]])
  ltDiffU <- as.logical(df[[dayMinusNtLtU]])
  naDay <- if (is.null(naPctLtDay)) rep(NA_real_, nrow(df)) else
    as.numeric(df[[naPctLtDay]])

  dielDive <- as.numeric(rep(NA, nrow(df)))

  # 5/5 criteria
  dielDive[which(deep & dayO & nightU & ltU & ltDiffU)] <- 1

  # or 3/3 depth criteria plus a light sensor that cannot be trusted or does not
  # exist, without which no PAT pop-up could ever qualify
  dielDive[which(deep & dayO & nightU &
                   (naDay >= naPctLtDayMin | is.na(naDay)))] <- 1

  # Expert tags and model predictions, which in the original arrived by merge
  # from disk and took precedence over the rules wherever they existed.
  if (!is.null(score)) {
    sc <- as.numeric(df[[score]])
    hit <- !is.na(sc)
    dielDive[hit] <- sc[hit]
  }

  # tested before the zeroing below, which would otherwise mask the diagnostic
  noneScored <- all(is.na(dielDive))

  if (!legacyUnclassifiedNA) dielDive[is.na(dielDive)] <- 0

  if (noneScored) {
    message(fnName, ": no animal-days meet the diel dive criteria; ",
            if (legacyUnclassifiedNA) "`DielDive` and `DVM` are entirely NA."
            else "`DielDive` is entirely 0 and `DVM` entirely FALSE.")
  }

  df[[outCols[1]]] <- dielDive
  df[[outCols[2]]] <- dielDive > dvmThreshold
  df
}
