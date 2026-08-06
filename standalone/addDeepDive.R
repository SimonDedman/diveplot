#' Flag days containing a deep dive
#'
#' Standalone extraction of the core machinery of `R/diveClassify9deep.R`
#' (dive type 7 of the eight-type "BB8" scheme). A day is a deep-dive day if the
#' deepest depth reached that day exceeds a threshold.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`)
#' has been stripped: this takes a data frame in and returns the same data frame
#' with the new column appended.
#'
#' @param df Data frame with one row per fish-day, carrying a daily maximum
#'   depth column.
#' @param maxDepth Character, name of the daily maximum depth column, in metres
#'   positive-down. Default `"MaxDepth24h"`; the later pipeline renamed this to
#'   `"DailyMaxDepth"`, so pass that if using post-spawn-script data.
#' @param threshold Numeric, depth in metres at or beyond which a day counts as
#'   a deep-dive day. Default `500`.
#' @param outCol Character, name of the column to write. Default `"DeepDive"`.
#' @param asLogical Logical. `FALSE` (default) writes 0/1 integers, matching the
#'   original pipeline. `TRUE` writes `TRUE`/`FALSE`.
#'
#' @return `df` with one extra column, `outCol`. Row order is unchanged. Days
#'   with `NA` maximum depth are returned as `0` / `FALSE` (not `NA`), matching
#'   the original `which()`-based assignment.
#'
#' @section Required input columns:
#' `maxDepth`.
#'
#' @section Produced columns:
#' `DeepDive`.
#'
#' @details Depends on a daily depth summary having been computed upstream:
#'   either [summariseDayNight()] (`MaxDepth24h`) or the daily-summary step of
#'   the spawn classifier (`DailyMaxDepth`).
#'
#' @examples
#' \dontrun{
#' daily <- data.frame(MaxDepth24h = c(120, 640, NA, 500))
#' addDeepDive(daily)$DeepDive
#' # [1] 0 1 0 1
#' }
#'
#' @seealso `R/diveClassify9deep.R` for the original pipeline version.
#' @export
addDeepDive <- function(df,
                        maxDepth = "MaxDepth24h",
                        threshold = 500,
                        outCol = "DeepDive",
                        asLogical = FALSE) {

  fnName <- "addDeepDive"
  checkCols(df, c(`daily max depth` = maxDepth), fnName)
  warnOverwrite(df, outCol, fnName)

  isDeep <- !is.na(df[[maxDepth]]) & df[[maxDepth]] >= threshold
  df[[outCol]] <- if (asLogical) isDeep else as.integer(isDeep)
  df
}
