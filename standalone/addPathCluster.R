#' Cluster a track into transit and resident days by k-means
#'
#' Standalone extraction of the core machinery of `R/p7_analysis_suppl_BL.r`
#' (pipeline step 15b), the Blocklab adaptation of Van Moorter et al.'s (2010)
#' supplementary code. For each animal independently, k-means is run on step
#' length and absolute relative turn angle, the resulting clusters are named by
#' comparing their mean step length and mean turn angle, and the names are
#' written back onto the rows they came from.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the `loadlistcompare` savelist/difflist block, the `AllDailies` update-by-
#' reference dance, `<<-` globals, beeps, package loading/unloading, the
#' `clusterinfo.csv` write) has been stripped, along with the separate step 15c
#' `KMeansResultsAppendLoop.R` that joined the clusters back onto the data: this
#' takes a data frame in and returns the same data frame with both columns
#' appended, so no stitching is left to the user.
#'
#' @param df Data frame with one row per animal-day, carrying the movement
#'   metrics of [addTransitMetrics()].
#' @param fishID Character, name of the individual-animal identifier column.
#'   Clustering is done within each animal independently. Default `"fishID"`.
#' @param stepLength Character, name of the step length column. Default
#'   `"StepLengthBL"` (body lengths per day), matching the original. Pass
#'   `stepLength = "StepLengthKm", stepScale = 1` for the kilometre variant used
#'   by the earlier `DataExtractRbindLoop.R` workflow.
#' @param turnAngle Character, name of the relative turn angle column, degrees.
#'   The sign is discarded: only the magnitude of the turn matters here. Default
#'   `"TurnAngleRelDeg"`.
#' @param k Integer, number of clusters. Default `2`, which reproduces the
#'   published Atlantic bluefin tuna result (transit versus resident). `NULL`
#'   chooses `k` per animal by the gap statistic over `kRange`; see Details.
#' @param stepScale Numeric, divisor applied to `stepLength` before clustering.
#'   Default `500`, the original's hand-tuned constant for bringing body lengths
#'   per day into the same numeric range as the turn angle in degrees. k-means
#'   is scale-sensitive and neither variable is standardised, so this argument
#'   materially changes the answer. Use `1` for `StepLengthKm`.
#' @param minRows Integer, an animal with fewer than this many rows, or fewer
#'   than this many rows with both metrics present, is skipped and left `NA`.
#'   Default `5`, below which k-means was found to break.
#' @param nstart Integer, `nstart` for the final k-means fit. Default `1`,
#'   matching the original. k-means with a single random start is not
#'   deterministic; see Details.
#' @param iterMax Integer, `iter.max` for the final k-means fit. Default `100`.
#' @param kRange Integer vector of cluster counts the gap statistic evaluates
#'   when `k = NULL`. Default `1:4`.
#' @param B Integer, reference data sets per `k` in the gap statistic. Default
#'   `50`.
#' @param gapSE Numeric multiplier on the gap standard error in the selection
#'   rule. Default `1`.
#' @param gapNstart Integer, `nstart` for the k-means fits to the gap
#'   statistic's reference data. Default `100`.
#' @param legacyGapWkB Logical, passed to [gapStatistic()] and used only when
#'   `k = NULL`. `FALSE` (default) weights every reference cluster's dispersion
#'   by `n - 1`. `TRUE` restores that function's inconsistent first-replicate
#'   weighting, for reproducing previously published runs. See Details.
#' @param seed Integer or `NULL` (default). If given, `set.seed(seed)` is called
#'   once at the start, which makes the run reproducible but changes the global
#'   RNG state.
#' @param plot Logical. `FALSE` (default) draws nothing. `TRUE` draws, per
#'   animal, the step length against absolute turn angle scatterplot coloured by
#'   cluster, and, when `k = NULL`, the gap statistic against number of clusters
#'   with its standard errors and the chosen `k` marked. These are the
#'   diagnostics that sat commented out in the original.
#' @param clusterInfo Logical. `TRUE` attaches the per-animal cluster summary
#'   table (the original's `clusterinfo.csv`) to the result as
#'   `attr(df, "clusterInfo")`. Default `FALSE`. The returned data frame is
#'   otherwise identical either way.
#' @param verbose Logical, print per-animal progress. Default `FALSE`.
#' @param outCols Character vector of length 2, names of the columns to write.
#'   Default `c("kmeans2cluster", "kmeansBinary")`, the names step 15c appended.
#'
#' @return `df` with two extra columns:
#'   \describe{
#'     \item{`kmeans2cluster`}{Character. `"transit"` (long, straight steps) or
#'       `"resident"` (short, tortuous steps) when `k = 2`; otherwise the cluster
#'       number as a character string. `NA` for rows missing either metric, and
#'       for animals with fewer than `minRows` usable rows.}
#'     \item{`kmeansBinary`}{Integer, `1` for transit and `0` for resident. `NA`
#'       wherever `kmeans2cluster` is `NA` or is not one of those two names.}
#'   }
#'   Row order and row count are unchanged.
#'
#' @section Required input columns:
#' `fishID`, `stepLength`, `turnAngle`.
#'
#' @section Produced columns:
#' `kmeans2cluster`, `kmeansBinary`.
#'
#' @details Requires the movement metrics to have been computed upstream by
#'   [addTransitMetrics()] (`R/diveClassify1transit.R`), which in turn requires
#'   the state-space-model track interpolation and, for `StepLengthBL`, age.
#'
#'   **Cluster naming.** With `k = 2` the two clusters are named by their mean
#'   *unscaled* step length and mean absolute turn angle. If one cluster is both
#'   longer-stepping and straighter it is `"transit"` and the other is
#'   `"resident"`. If the two criteria disagree, the original's tie-break is
#'   kept: whichever ratio is larger, step length or turn angle, decides. If the
#'   two mean step lengths are exactly equal no branch fires and the cluster
#'   numbers are left in place, as in the original. Published Atlantic bluefin
#'   values were roughly 66 km per day at 6 degrees for transit against 39 km per
#'   day at 74 degrees for resident. The naming is a two-cluster construct, so
#'   for any other `k` the cluster numbers are returned as characters and
#'   `kmeansBinary` stays `NA`.
#'
#'   **Choosing k.** The original ran the gap statistic over `k = 1:4` for every
#'   animal and then discarded the answer, hard-coding `kmeans(x, 2)`; the
#'   selection lines were commented out. The default `k = 2` therefore
#'   reproduces the published behaviour at a fraction of the cost, since the gap
#'   statistic is by far the expensive part. `k = NULL` actually applies the
#'   selection rule ([chooseK()]), and may pick a different `k` per animal.
#'
#'   \strong{Corrected behaviour.} `legacyGapWkB` is passed straight to
#'   [gapStatistic()], where the original weighted each reference cluster's
#'   dispersion by `n - 1` on the first bootstrap replicate and by `n` on the
#'   rest, putting the reference dispersion `We` on a different scale from the
#'   observed `Wo` it is subtracted from and biasing the GAP upwards by an amount
#'   that shrinks with cluster size. The practical consequence here is that
#'   [chooseK()] could pick a different, generally smaller, `k` for a borderline
#'   animal. The default now uses `n - 1` throughout; pass `legacyGapWkB = TRUE`
#'   to restore the original. It has no effect at the default `k = 2`, which
#'   never calls the gap statistic at all.
#'
#'   **Reproducibility.** The final k-means uses `nstart = 1` and the original
#'   left `set.seed()` commented out, so repeat runs on the same data can return
#'   different partitions, and hence different transit/resident splits. Pass
#'   `seed`, or raise `nstart`, if that matters. Both change the numbers relative
#'   to the published run.
#'
#'   Rows missing either metric are dropped before clustering and left `NA`,
#'   which for daily data means the first day of each animal at minimum.
#'
#' @references
#' Van Moorter B, Visscher DR, Jerde CL, Frair JL, Merrill EH (2010) Identifying
#' movement states from location data using cluster analysis. *Journal of
#' Wildlife Management* 74:588-594.
#'
#' Tibshirani R, Walther G, Hastie T (2001) Estimating the number of clusters in
#' a data set via the gap statistic. *Journal of the Royal Statistical Society B*
#' 63:411-423.
#'
#' @examples
#' \dontrun{
#' daily <- addTransitMetrics(daily)
#'
#' # published ABFT result: two clusters, named transit / resident
#' daily <- addPathCluster(daily, seed = 1)
#' table(daily$kmeans2cluster)
#' tapply(daily$StepLengthKm, daily$kmeans2cluster, mean, na.rm = TRUE)
#'
#' # let the gap statistic choose k per animal, with the diagnostics
#' daily <- addPathCluster(daily, k = NULL, plot = TRUE)
#'
#' # the same, with the original's gap weighting, for reproducing a published run
#' daily <- addPathCluster(daily, k = NULL, legacyGapWkB = TRUE)
#'
#' # cluster on kilometres rather than body lengths, so no rescaling
#' daily <- addPathCluster(daily, stepLength = "StepLengthKm", stepScale = 1)
#'
#' out <- addPathCluster(daily, clusterInfo = TRUE)
#' attr(out, "clusterInfo")
#' }
#'
#' @seealso `R/p7_analysis_suppl_BL.r` for the original pipeline version, and
#'   `KMeansResultsAppendLoop.R` for the step it also absorbs;
#'   [addTransitMetrics()] for the inputs; [gapStatistic()] and [chooseK()] for
#'   the optimal-k machinery.
#' @export
addPathCluster <- function(df,
                           fishID = "fishID",
                           stepLength = "StepLengthBL",
                           turnAngle = "TurnAngleRelDeg",
                           k = 2L,
                           stepScale = 500,
                           minRows = 5L,
                           nstart = 1L,
                           iterMax = 100L,
                           kRange = 1:4,
                           B = 50L,
                           gapSE = 1,
                           gapNstart = 100L,
                           legacyGapWkB = FALSE,
                           seed = NULL,
                           plot = FALSE,
                           clusterInfo = FALSE,
                           verbose = FALSE,
                           outCols = c("kmeans2cluster", "kmeansBinary")) {

  fnName <- "addPathCluster"
  checkCols(df, c(fishID = fishID, `step length` = stepLength,
                  `turn angle` = turnAngle), fnName)
  warnOverwrite(df, outCols, fnName)
  if (!is.null(k) && k < 1) stop(fnName, ": `k` must be at least 1, or NULL.")
  if (!is.null(seed)) set.seed(seed)

  df[[outCols[1]]] <- NA_character_
  df[[outCols[2]]] <- NA_integer_

  sl <- as.numeric(df[[stepLength]])
  ta <- as.numeric(df[[turnAngle]])
  ids <- df[[fishID]]
  info <- vector("list", 0L)
  fishlist <- unique(ids)

  for (id in fishlist) {

    rowsAll <- which(ids == id)
    if (verbose) message(fnName, ": ", match(id, fishlist), " of ", length(fishlist), "; ", id)
    if (length(rowsAll) < minRows) next   # k-means breaks on very short tracks

    rows <- rowsAll[!is.na(sl[rowsAll]) & !is.na(ta[rowsAll])]
    if (length(rows) < minRows) next

    # k-means is run on the scaled step length and the unsigned turn angle: the
    # direction of turn is not of interest, only its magnitude
    x <- data.frame(step = sl[rows] / stepScale, turn = abs(ta[rows]))

    ki <- k
    res <- NULL
    if (is.null(ki)) {
      res <- gapStatistic(x, kRange = kRange, B = B, nstart = nstart,
                          gapNstart = gapNstart, iterMax = iterMax,
                          legacyGapWkB = legacyGapWkB)
      ki <- chooseK(res, gapSE = gapSE)
      if (verbose) message(fnName, ":   gap statistic chose k = ", ki)
    }

    # k-means errors rather than warns if asked for more centres than there are
    # distinct rows
    if (nrow(unique(x)) < ki) {
      if (verbose) message(fnName, ":   fewer than ", ki, " distinct rows; skipping")
      next
    }

    km <- stats::kmeans(x, centers = ki, iter.max = iterMax, nstart = nstart)
    cl <- km$cluster

    # cluster means are taken on the UNSCALED step length, as in the original
    clSl <- tapply(sl[rows], cl, mean, na.rm = TRUE)
    clTa <- tapply(abs(ta[rows]), cl, mean, na.rm = TRUE)

    lab <- as.character(cl)   # falls through as "1", "2", ... if unnameable
    if (ki == 2L) {
      named <- nameClusters(clSl[["1"]], clTa[["1"]], clSl[["2"]], clTa[["2"]])
      if (!anyNA(named)) lab <- named[cl]
    }

    bin <- rep(NA_integer_, length(lab))
    bin[which(lab == "resident")] <- 0L
    bin[which(lab == "transit")] <- 1L

    df[rows, outCols[1]] <- lab
    df[rows, outCols[2]] <- bin

    if (clusterInfo) {
      info[[length(info) + 1L]] <- data.frame(
        fishID = id,
        k = ki,
        n = length(rows),
        TransitClusterStepLengthMean = mean(sl[rows][lab == "transit"], na.rm = TRUE),
        TransitClusterTurnAngleAbsMean = mean(abs(ta[rows][lab == "transit"]), na.rm = TRUE),
        ResidentClusterStepLengthMean = mean(sl[rows][lab == "resident"], na.rm = TRUE),
        ResidentClusterTurnAngleAbsMean = mean(abs(ta[rows][lab == "resident"]), na.rm = TRUE),
        stringsAsFactors = FALSE)
    }

    if (plot) plotPathCluster(x, lab, res, ki, gapSE, id, stepLength)
  }

  if (clusterInfo) {
    attr(df, "clusterInfo") <- if (length(info)) do.call(rbind, info) else NULL
  }
  df
}


#' Name a two-cluster k-means partition as transit and resident
#'
#' Decision tree lifted verbatim from `R/p7_analysis_suppl_BL.r`. The intended
#' reading is that transit days are long and straight, resident days short and
#' tortuous. Where the two criteria disagree, the larger of the step length ratio
#' and the turn angle ratio decides.
#'
#' @param sl1,ta1 Mean step length and mean absolute turn angle of cluster 1.
#' @param sl2,ta2 The same for cluster 2.
#'
#' @return Character vector of length 2, the names of clusters 1 and 2, or
#'   `c(NA, NA)` if the step length means are exactly equal, in which case the
#'   original left the cluster numbers in place.
#' @keywords internal
nameClusters <- function(sl1, ta1, sl2, ta2) {
  transitFirst <- c("transit", "resident")
  residentFirst <- c("resident", "transit")

  if (all(sl1 > sl2, ta1 < ta2, na.rm = TRUE)) return(transitFirst)
  if (all(sl1 < sl2, ta1 > ta2, na.rm = TRUE)) return(residentFirst)

  # criteria disagree: longer steps but also twistier, or shorter but straighter
  if (isTRUE(sl1 > sl2)) {
    return(if ((sl1 / sl2) - (ta1 / ta2) > 0) transitFirst else residentFirst)
  }
  if (isTRUE(sl1 < sl2)) {
    return(if ((sl2 / sl1) - (ta2 / ta1) > 0) residentFirst else transitFirst)
  }
  c(NA_character_, NA_character_)
}


#' Diagnostic plots for one animal's path clustering
#'
#' The exploratory plots that sat commented out in `R/p7_analysis_suppl_BL.r`,
#' reinstated behind `addPathCluster(plot = TRUE)`.
#'
#' @param x Data frame of the two clustered variables, columns `step` and `turn`.
#' @param lab Character vector of cluster labels, one per row of `x`.
#' @param res Gap statistic table from [gapStatistic()], or `NULL` to skip that
#'   panel.
#' @param ki Integer, the number of clusters used.
#' @param gapSE Numeric, standard error multiplier used in the selection rule.
#' @param id The animal identifier, used in the titles.
#' @param stepLength Character, the step length column name, used as an axis
#'   label.
#'
#' @return Invisibly `NULL`, called for its side effect.
#' @keywords internal
plotPathCluster <- function(x, lab, res, ki, gapSE, id, stepLength) {
  op <- graphics::par(mfrow = if (is.null(res)) c(1, 1) else c(1, 2))
  on.exit(graphics::par(op), add = TRUE)

  if (!is.null(res)) {
    kstar <- chooseK(res, gapSE = gapSE)
    graphics::plot(res$k, res$gap, xlab = "number of clusters k", ylab = "GAP",
                   main = paste0("GAP statistic: ", id), type = "b")
    graphics::segments(res$k, res$gap - res$s, res$k, res$gap + res$s)
    graphics::points(kstar, res$gap[res$k == kstar], pch = 19, cex = 0.9)
  }

  graphics::plot(x$step, x$turn, col = as.integer(factor(lab)), pch = 20,
                 xlab = paste0(stepLength, " (scaled)"),
                 ylab = "absolute turn angle, degrees",
                 main = paste0(ki, " clusters: ", id))
  graphics::legend("topright", legend = sort(unique(lab)), bty = "n", pch = 20,
                   col = seq_along(unique(lab)))
  invisible(NULL)
}
