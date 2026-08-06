#' Append lunar phase to a daily data frame
#'
#' Standalone extraction of the core machinery of `R/LunarAppend.R`. All the
#' pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`, package
#' loading/unloading, beeps) has been stripped: this takes a data frame in and
#' returns the same data frame with the new column appended.
#'
#' @param df Data frame with one row per fish-day (or any rows carrying a date).
#' @param date Character, name of the date column. Must be `Date` or
#'   `POSIXct`. Default `"Date"`.
#' @param shift Numeric, hours to shift the date by before computing phase. The
#'   Blocklab pipeline works in UTC minus five hours, hence the default of `-5`.
#' @param name Logical or numeric passed to [lunar::lunar.phase()]. `TRUE`
#'   returns the four named phases (New, Waxing, Full, Waning); `FALSE` returns
#'   phase in radians; `8` returns the eight-fold naming. Default `TRUE`.
#' @param outCol Character, name of the column to write. Default
#'   `"LunarPhase"`.
#'
#' @return `df` with one extra column, `outCol`, a factor of lunar phase names
#'   (or numeric radians if `name = FALSE`). Row order is unchanged.
#'
#' @section Required input columns:
#' `date`.
#'
#' @section Produced columns:
#' `LunarPhase`.
#'
#' @details Lunar phase depends only on the date, so this function has no
#'   upstream dependency on any other script in the pipeline beyond having a
#'   date column. It can be run at any point.
#'
#' @examples
#' \dontrun{
#' daily <- data.frame(Date = as.Date("2019-01-01") + 0:29)
#' daily <- addLunarPhase(daily)
#' table(daily$LunarPhase)
#' }
#'
#' @seealso `R/LunarAppend.R` for the original pipeline version.
#' @export
addLunarPhase <- function(df,
                          date = "Date",
                          shift = -5,
                          name = TRUE,
                          outCol = "LunarPhase") {

  fnName <- "addLunarPhase"
  checkCols(df, c(date = date), fnName)
  needPkgs("lunar", fnName)
  warnOverwrite(df, outCol, fnName)

  dates <- df[[date]]
  if (!inherits(dates, c("Date", "POSIXct", "POSIXt"))) {
    stop(fnName, ": column `", date, "` must be Date or POSIXct, not ",
         class(dates)[1], ".")
  }

  df[[outCol]] <- lunar::lunar.phase(x = as.Date(dates), shift = shift, name = name)
  df
}
