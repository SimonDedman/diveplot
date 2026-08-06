#' Gap statistic for k-means partitions of a movement data set
#'
#' Standalone version of `index.Gap.modif()` from Van Moorter et al.'s (2010)
#' supplementary `p7_gap.statistic.r`, which the original
#' `R/p7_analysis_suppl_BL.r` `source()`d from a hard-coded Dropbox path. That
#' file is itself a modification of `clusterSim::index.Gap()`: it defaults to
#' k-means, returns a value for a single large cluster, and reports the raw GAP
#' rather than GAP differences.
#'
#' Only the k-means / principal-component / centroid path is kept here, which is
#' all `R/p7_analysis_suppl_BL.r` ever used, so nothing outside base R is
#' needed. The `library(clusterSim)` call, and with it the `rgl` system
#' dependency, has been dropped.
#'
#' @param x Data frame or matrix of the variables to cluster on, no missing
#'   values. In the pipeline: scaled step length and absolute relative turn
#'   angle.
#' @param kRange Integer vector of cluster counts to evaluate. Default `1:4`.
#'   Van Moorter used `1:10`; the Blocklab adaptation cut it to `1:4` to save
#'   compute, on the grounds that more than four movement modes were not
#'   expected.
#' @param B Integer, number of reference (null) data sets drawn per `k`.
#'   Default `50`.
#' @param referenceDistribution Character, how the null data are generated:
#'   `"pc"` (default) draws uniformly within the principal-component box of the
#'   observed data, `"unif"` uniformly within the range of each raw variable.
#' @param nstart Integer, `nstart` for the k-means fit to the *observed* data.
#'   Default `1`, matching the original's `kmeans(x, j, iter.max = 100)`.
#' @param gapNstart Integer, `nstart` for the k-means fits to the *reference*
#'   data. Default `100`, matching the original.
#' @param iterMax Integer, `iter.max` for every k-means call. Default `100`.
#' @param legacyGapWkB Logical. `FALSE` (default) weights every reference
#'   cluster's dispersion by `n - 1`, on every replicate, matching the weight
#'   used for the observed data. `TRUE` restores the original behaviour, which
#'   used `n - 1` on the first replicate and `n` on replicates 2 to `B`, for
#'   reproducing previously published runs. See the Details section.
#'
#' @return A data frame with one row per element of `kRange` and columns:
#'   \describe{
#'     \item{`k`}{Number of clusters.}
#'     \item{`gap`}{The GAP statistic, `We - Wo`.}
#'     \item{`s`}{Its standard error, inflated by `sqrt(1 + 1/B)`.}
#'     \item{`Wo`}{Log within-cluster dispersion of the observed data.}
#'     \item{`We`}{Mean log within-cluster dispersion of the `B` reference sets.}
#'   }
#'
#' @details Singleton clusters are skipped rather than contributing to the
#'   dispersion sums. That guard was added to the Blocklab copy in 2020 and is
#'   load-bearing: when a cluster holds exactly one row, `X[cl == zz, ]` drops to
#'   a vector, `var()` of it returns a scalar, and `diag()` of a scalar builds an
#'   identity matrix of that many rows, which is how the original produced
#'   `Error: cannot allocate vector of size 513.3 Gb`. For the observed data the
#'   skip is also numerically right, since the `n - 1` weight is zero for a
#'   singleton; for the reference data under `legacyGapWkB = TRUE` it drops a
#'   term the original would have counted with weight one, but the variance of a
#'   single point is undefined anyway.
#'
#'   \strong{Corrected behaviour.} The original weighted each reference
#'   cluster's dispersion by `nz - 1` on the first bootstrap replicate and by
#'   `nz` on replicates 2 to `B`, an inconsistency with no statistical reading:
#'   the pooled within-cluster dispersion `W` is a sum of `(nz - 1) * var`
#'   terms, which is the weight the observed data `Wo` uses, so the reference
#'   term `We` was computed on a different scale from the quantity it is
#'   subtracted from. The practical consequence is that `We`, and therefore the
#'   GAP itself, was biased upwards by a factor that shrinks as cluster size
#'   grows, so the bias fell unevenly across `k`, favouring partitions with
#'   larger clusters and hence smaller `k`. The default now uses `nz - 1`
#'   throughout; pass `legacyGapWkB = TRUE` to restore the original. Note that
#'   with `B` at its default of 50 the legacy first replicate contributes only
#'   one term in fifty, so the shift is usually modest, but it is systematic and
#'   it moves [chooseK()]'s answer on borderline animals.
#'
#'   Cost is roughly `B * length(kRange)` k-means fits per animal, each with
#'   `gapNstart` restarts, so this is much the most expensive part of
#'   [addPathCluster()]. It only runs when `k = NULL`.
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
#' x <- data.frame(step = daily$StepLengthBL / 500,
#'                 turn = abs(daily$TurnAngleRelDeg))
#' x <- x[stats::complete.cases(x), ]
#' res <- gapStatistic(x)
#' chooseK(res)
#'
#' # the original's first-replicate weighting, for reproducing a published run
#' chooseK(gapStatistic(x, legacyGapWkB = TRUE))
#' }
#'
#' @seealso `R/p7_analysis_suppl_BL.r` and its sourced `p7_gap.statistic.r` for
#'   the original; [chooseK()] for the selection rule; [addPathCluster()] for the
#'   caller.
#' @export
gapStatistic <- function(x,
                         kRange = 1:4,
                         B = 50L,
                         referenceDistribution = "pc",
                         nstart = 1L,
                         gapNstart = 100L,
                         iterMax = 100L,
                         legacyGapWkB = FALSE) {

  fnName <- "gapStatistic"
  if (!referenceDistribution %in% c("pc", "unif")) {
    stop(fnName, ': `referenceDistribution` must be "pc" or "unif".')
  }
  X <- as.matrix(x)
  if (anyNA(X)) stop(fnName, ": `x` must not contain missing values.")

  res <- data.frame(k = as.integer(kRange), gap = NA_real_, s = NA_real_,
                    Wo = NA_real_, We = NA_real_)

  for (i in seq_along(kRange)) {
    kk <- kRange[i]
    # k = 1 is the null partition: every row in one cluster
    cl <- if (kk <= 1) rep(1L, nrow(X)) else
      stats::kmeans(X, kk, iter.max = iterMax, nstart = nstart)$cluster
    g <- gapIndex(X, cl, B = B, referenceDistribution = referenceDistribution,
                  gapNstart = gapNstart, iterMax = iterMax,
                  legacyGapWkB = legacyGapWkB)
    res[i, c("gap", "s", "Wo", "We")] <- c(g$gap, g$s, g$Wo, g$We)
  }
  res
}


#' GAP and its standard error for one partition
#'
#' Faithful port of the `GAP()` closure inside `index.Gap.modif()`, restricted to
#' `method = "k-means"` and `centrotypes = "centroids"`.
#'
#' @param X Numeric matrix, no missing values.
#' @param cl Integer vector of cluster memberships, length `nrow(X)`.
#' @param B,referenceDistribution,gapNstart,iterMax,legacyGapWkB As in
#'   [gapStatistic()].
#'
#' @return List with `gap`, `s`, `Wo`, and `We`.
#' @keywords internal
gapIndex <- function(X, cl, B = 50L, referenceDistribution = "pc",
                     gapNstart = 100L, iterMax = 100L, legacyGapWkB = FALSE) {

  simgap <- function(xvec) stats::runif(length(xvec), min = min(xvec), max = max(xvec))

  # uniform draw within the principal-component box, rotated back to data space
  pcsim <- function(X) {
    Xmm <- apply(X, 2, mean)
    Xc <- sweep(X, 2, Xmm, "-")
    ss <- svd(Xc)
    Xnew <- apply(Xc %*% ss$v, 2, simgap)
    sweep(Xnew %*% t(ss$v), 2, Xmm, "+")
  }

  classNr <- max(cl)
  nRow <- nrow(X)
  Wk0 <- 0
  WkB <- numeric(B)

  for (bb in seq_len(B)) {
    Xnew <- if (referenceDistribution == "unif") apply(X, 2, simgap) else pcsim(X)

    if (classNr == length(cl)) {
      pp2 <- seq_len(classNr)
    } else if (classNr == 1) {
      pp2 <- rep(1L, length(cl))
    } else {
      pp2 <- stats::kmeans(Xnew, classNr, iter.max = iterMax, nstart = gapNstart)$cluster
    }

    if (classNr == 1) {
      if (bb == 1) Wk0 <- sum(diag(stats::var(X)))
      WkB[bb] <- sum(diag(stats::var(Xnew)))
      next
    }

    for (zz in seq_len(classNr)) {
      if (bb == 1) {
        Xuse <- X[cl == zz, ]
        # NULL nrow means a singleton cluster that has dropped to a vector; see
        # the 513 Gb note in ?gapStatistic
        if (!is.null(nrow(Xuse))) {
          Wk0 <- Wk0 + sum(diag(stats::var(Xuse))) *
            (length(cl[cl == zz]) - 1) / (nRow - classNr)
        }
      }
      Xuse2 <- Xnew[pp2 == zz, ]
      if (!is.null(nrow(Xuse2))) {
        nz <- length(pp2[pp2 == zz])
        # legacy: the original used nz - 1 on the first replicate and nz
        # thereafter; nz - 1 throughout matches the weight Wk0 uses
        weight <- if (bb == 1L || !legacyGapWkB) nz - 1 else nz
        WkB[bb] <- WkB[bb] + sum(diag(stats::var(Xuse2))) * weight / (nRow - classNr)
      }
    }
  }

  list(gap = mean(log(WkB)) - log(Wk0),
       s = sqrt(1 + 1 / B) * sqrt(stats::var(log(WkB))) * sqrt((B - 1) / B),
       Wo = log(Wk0),
       We = mean(log(WkB)))
}


#' Pick the optimal number of clusters from a gap table
#'
#' Tibshirani's rule as implemented in the commented-out diagnostic block of
#' `R/p7_analysis_suppl_BL.r`: take the smallest `k` whose GAP is at least the
#' GAP of `k + 1` less one standard error.
#'
#' @param res Data frame as returned by [gapStatistic()].
#' @param gapSE Numeric multiplier on the standard error. `1` (default) is the
#'   original's `kstar`; `1.96` is its more permissive `kstar2`.
#'
#' @return Integer, the chosen `k`. If no `k` satisfies the rule, the `k` with
#'   the largest GAP is returned instead.
#' @keywords internal
chooseK <- function(res, gapSE = 1) {
  n <- nrow(res)
  if (n < 2) return(res$k[1])
  ok <- which(res$gap[-n] >= (res$gap - gapSE * res$s)[-1])
  if (length(ok)) res$k[min(ok)] else res$k[which.max(res$gap)]
}
