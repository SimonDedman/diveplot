# End-to-end smoke test of the standalone diveplot functions.
#
# Builds a synthetic two-fish, fourteen-day, two-minutely tag record and runs
# every function that needs no external data product, reporting the columns each
# one adds. It is a smoke test, not a correctness test: it proves the chain
# composes and runs, not that the numbers are right.
#
# Run from the repository root:
#   Rscript standalone/smoke_test.R
#
# Fourteen days matters: addHIFSDA skips any animal with fewer than minDays = 7
# distinct dates, and discards the first skipFirstDays = 6, so a shorter record
# silently produces all-NA SDA columns.
#
# addTransitMetrics and liRolling need amt and RcppRoll; addTransitMetrics is
# skipped here and its outputs fabricated, so that addPathCluster can still run.

fns <- setdiff(list.files("standalone", pattern = "[.][Rr]$", full.names = TRUE),
               "standalone/smoke_test.R")          # do not source this file
for (f in fns) source(f)

set.seed(42)
nDays <- 14; perDay <- 720   # >= 7 days, else addHIFSDA skips the fish (minDays)                      # 2-minutely
fish <- c("F001", "F002")
rec <- do.call(rbind, lapply(seq_along(fish), function(k) {
  t0 <- as.POSIXct("2019-06-01 00:00:00", tz = "UTC")
  tm <- t0 + seq(0, by = 120, length.out = nDays * perDay)
  hr <- as.numeric(format(tm, "%H")) + as.numeric(format(tm, "%M")) / 60
  depth <- 60 + 55 * sin(2 * pi * hr / 24) + 40 * sin(2 * pi * hr / 1.5) + rnorm(length(tm), 0, 4)
  depth[depth < 0] <- 0
  data.frame(fishID = fish[k],
             DateTimeUTCmin5 = tm,
             Date = as.Date(tm),
             Depth.m. = depth,
             IntTemp.C. = 25 + local({
               f <- rep(0, length(tm))
               r <- c(seq(0, 1.5, length.out = 90), seq(1.5, 0, length.out = 180))
               for (j in 0:(nDays - 2)) f[(j * perDay + 400):(j * perDay + 669)] <- r
               f
             }) + rnorm(length(tm), 0, 0.05),
             ExtTemp.C. = 20 - depth / 40 + rnorm(length(tm), 0, 0.2),
             Lt = pmax(0, 200 * sin(pi * hr / 24) + rnorm(length(tm), 0, 5)),
             lat = 41 + k / 10 + cumsum(rnorm(length(tm), 0, 1e-4)),
             lon = -70 + k / 10 + cumsum(rnorm(length(tm), 0, 1e-4)),
             age = 8 + k,
             ild_depth_gl = 45,
             stringsAsFactors = FALSE)
}))
cat("input:", nrow(rec), "rows,", ncol(rec), "cols\n\n")

step <- function(label, expr) {
  before <- names(rec)
  out <- tryCatch(expr, error = function(e) {cat("  FAIL", label, ":", conditionMessage(e), "\n"); NULL})
  if (is.null(out)) return(rec)   # keep going, do not cascade
  cat(sprintf("%-22s +%2d cols: %s\n", label, ncol(out) - length(before),
              paste(setdiff(names(out), before), collapse = ", ")))
  out
}

# blank out most positions so interpolateTrack has something to do
rec$lat[seq_len(nrow(rec)) %% perDay != 1] <- NA
rec$lon[seq_len(nrow(rec)) %% perDay != 1] <- NA
cat("positions before interpolation:", sum(!is.na(rec$lat)), "of", nrow(rec), "\n")
rec <- step("interpolateTrack", interpolateTrack(rec))
cat("positions after  interpolation:", sum(!is.na(rec$lat)), "of", nrow(rec), "\n")
rec <- step("addVelocities",  addVelocities(rec))
rec <- step("addSolarTimes",  addSolarTimes(rec, fillDaily = "all"))
rec <- step("addSpikeDive",   addSpikeDive(rec))
rec <- step("flagDeadSensor", flagDeadSensor(rec))

# synthetic bathymetry grid over the track
bLon <- seq(-72, -68, by = 0.01); bLat <- seq(40, 43, by = 0.01)
zg <- outer(bLon, bLat, function(a, b) -(200 + 300 * (b - 40)))
rec <- step("addBathymetry",  addBathymetry(rec, z = zg, bathyLon = bLon, bathyLat = bLat))

rec <- step("addUDive",       addUDive(rec))
rec <- step("addForageDive",  addForageDive(rec))
rec <- step("addHIFSDA",      addHIFSDA(rec))
rec <- step("addSDAMetrics",  addSDAMetrics(rec))
cat("   SDA events detected:", length(unique(stats::na.omit(rec$SdaID))), "\n")
rec <- step("addTbMin",       addTbMin(rec))

cat("\n-- collapse to daily --\n")
daily <- tryCatch(summariseDayNight(rec), error = function(e) {cat("  FAIL summariseDayNight:", conditionMessage(e), "\n"); NULL})
if (!is.null(daily)) {
  cat(sprintf("%-22s %d rows x %d cols\n", "summariseDayNight", nrow(daily), ncol(daily)))
  rec2 <- rec; rec <- daily
  rec <- step("addLunarPhase", addLunarPhase(rec))
  rec <- step("addDeepDive",   addDeepDive(rec))
  rec <- step("addDielStats",  addDielStats(rec))
  rec <- step("addDVM",        addDVM(rec))
  # addTransitMetrics needs amt, not installed here; fabricate its outputs
  rec$StepLengthBL <- abs(rnorm(nrow(rec), 4e4, 1e4))
  rec$TurnAngleRelDeg <- runif(nrow(rec), -180, 180)
  rec <- step("addPathCluster", addPathCluster(rec))
  rec <- rec2
}

cat("\n-- plot --\n")
p <- tryCatch(divePlot(rec), error = function(e) {cat("  FAIL divePlot:", conditionMessage(e), "\n"); NULL})
if (!is.null(p)) cat("divePlot returned", class(p)[1], "of length", length(p),
                     "; first element class:", class(p[[1]])[1], "\n")
cat("\ndone\n")
