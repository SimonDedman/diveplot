# standalone/

De-pipelined versions of the scripts in `R/`.

The originals were written to run as one Blocklab pipeline: each is a function
taking a `machine` path, which `setwd()`s into a folder, reads an `.Rds`, does
its work, incrementally merges the result against whatever was there last time,
writes another `.Rds`, unloads every attached package, and beeps. Perhaps a
tenth of each file is the actual science.

These are that tenth. Each takes a data frame containing only the columns it
needs and returns the same data frame with its outputs appended. No paths, no
file I/O, no global state.

## Contract

See `SPEC.md` for the full contract. In brief:

- `fn(df, ...)` returns `df` with new columns. Row count and row order are
  unchanged. Nothing is written to disk.
- Every input column is named by an argument whose default is the Blocklab
  column name, so `addDeepDive(daily, maxDepth = "DailyMaxDepth")` works on data
  that spells it differently.
- Every threshold and window is an argument, defaulting to the original value.
- Where the original had a bug, it is fixed, and the fix is the default. The
  original behaviour stays reachable behind a `legacy*` argument so previously
  published runs can be reproduced exactly. Nothing changes silently: every fix
  is in the roxygen under "Corrected behaviour", in the manifest notes, and in
  the table below.

"Optional" in the docs and in the input matrix means *pass `NULL` to skip that
behaviour*, not "works if the column happens to be missing". If an argument
names a column, that column must exist: `addSDAMetrics(rec, ild = NULL)` skips
`SdaNDivesILD`, whereas simply omitting `ild_depth_gl` from the data frame is an
error. `divePlot()` is the deliberate exception, dropping any layer whose column
is absent.

Two functions break the df-in/df-out rule, deliberately:

- `summariseDayNight()` aggregates the 2-minutely record to one row per
  fish-day, so it returns a **new** daily data frame. It is the hinge of the
  pipeline: everything before it is high-frequency, everything after is daily.
- `divePlot()` returns a named list of plots, one per animal-day.

## Using them

```r
fns <- setdiff(list.files("standalone", pattern = "[.]R$", full.names = TRUE),
               "standalone/smoke_test.R")
for (f in fns) source(f)
```

`standalone/smoke_test.R` runs the whole chain on a synthetic two-fish,
fourteen-day record and reports the columns each function adds. Run it with
`Rscript standalone/smoke_test.R` after any change.

`utils.R` must be sourced first if you source files individually; the loop above
handles it since `utils.R` sorts after the `add*` files but the helpers are only
called at run time.

A minimal run, high-frequency record in, plots out:

```r
# high-frequency record: one row per tag sample, about every two minutes
rec <- interpolateTrack(rec)               # daily SSM positions down onto every row
rec <- flagDeadSensor(rec)                 # per-channel sensor-death flags
rec <- addVelocities(rec)                  # VertVelo, TempVelo, ExcessTemp.C.
rec <- addSolarTimes(rec)                  # dawn, sunrise, sunset, dusk, isday
rec <- addSpikeDive(rec)                   # DawnSpike, DuskSpike, SpikeDives
rec <- addILD(rec, ildTable = ild)         # thermocline / mixed layer depth
rec <- addBathymetry(rec, z = z, bathyLon = bLon, bathyLat = bLat)
rec <- addDO2(rec, do2Table = woa)         # dissolved oxygen, depth-resolved
rec <- addUDive(rec)                       # U-shaped dive segmentation
rec <- addForageDive(rec)                  # oscillation dive types A, B, C
rec <- addHIFSDA(rec)                      # feeding events from visceral warming

daily <- summariseDayNight(rec)            # <- collapses to one row per fish-day

daily <- addLunarPhase(daily)
daily <- addDistToShore(daily, coast = coast)
daily <- addChlorophyll(daily, chl = chl)
daily <- addSSH(daily, adt = adt, sla = sla)
daily <- addEddy(daily, cyclonic = cyc, anticyclonic = anticyc)
daily <- addTransitMetrics(daily)          # step length, turn angle, linearity
daily <- addPathCluster(daily)             # k-means transit / resident
daily <- addDielStats(daily)               # DVM criteria
daily <- addDVM(daily)                     # DVM classification
daily <- addDeepDive(daily)                # 500 m and deeper days
daily <- addStock(daily, areas = areas)    # spawning stock and marine zone
daily <- addSpawnDive(daily)               # spawning classification

plots <- divePlot(rec)
```

Every step that needs an external product takes it as an argument rather than
reading it from disk, so nothing here touches the network or a filesystem path.

Packages needed across the set: `amt`, `sf`, `RcppRoll`, `lunar`, `suncalc`,
`data.table`, `lubridate`, `zoo`, `ggplot2`, `scales`, `patchwork`, `gridExtra`,
and one of `terra` or `raster` for `addDistToShore()`. `addChlorophyll()`'s
optional ERDDAP fetch additionally needs `rerddap` and `rerddapXtracto`. Each
function checks only the packages it actually uses and names the missing one in
the error, so a partial install still gets you a long way.

`divePlot()`'s foraging and U-dive annotation arguments each take a *vector* of
candidate column names and use the first one present. The original per-day
list-column names come first, so an archived `AllDailies_ForageDive.Rds` draws
exactly what it always drew, while a frame straight off `addForageDive()` and
`addUDive()` needs no column mapping.

For the order that is actually *necessary*, as opposed to the order the original
pipeline happened to use, see `docs/dependency_table.md` and the
"Execution order" sheet of `docs/diveplot_script_matrix.xlsx`. Several steps that
ran sequentially have no dependency on each other and can be run concurrently;
`addLunarPhase()` in particular needs nothing but a date column, despite sitting
at step 8 of the original chain.

## What is not here

Two steps of the original pipeline have no standalone version, because neither
is a data-frame transformation. `MolaFoldersExtractLoop.R` walks a directory
tree of raw tag downloads and parses the manufacturers' file formats;
`MolaExtractedLoadLoop.R` queries the TOPP Postgres database for the
state-space-model track and the deployment metadata. Both live in Simon's
Blocklab code dump at
`~/Dropbox/FIU/CodingClub/GitLab_fiu-marine/personal-code-dumps/Simon-Dedman/Blocklab-work/`,
together with `script_order.R`, which is the authoritative record of the run
order and of the units of every column.

Everything downstream of those two is here. `R/Lawson thermocline/` is the
MATLAB that computes isothermal layer depth; it was not touched, and `addILD()`
joins its output in as a lookup table.

## Bugs fixed

Each is corrected by default. Passing the argument as `TRUE` restores the
original behaviour, which you need only to reproduce a previously published run.

| Function | Argument | What the original did |
|---|---|---|
| `liRolling` | `legacyWindow` | Summed `roll` step distances but measured displacement across `roll - 1` steps, so the denominator included a step from outside the window and the linearity index was biased low. |
| `summariseDayNight` | `legacyMinTemp` | Computed the day/night `MinITemp*` and `MinETemp*` columns with `mean()`, not `min()`, so `MinETempDay` equalled `MeanETempDay` exactly. |
| `summariseDayNight` | `legacyEmptyHourRange` | An hour of all-`NA` depths ranged to `-Inf`, which passed the `<= 50 m` test and inflated `Hrs50mLesDepRange`. |
| `flagDeadSensor` | `legacyLightFlatline` | The light-flatline test was a silent no-op: it subset on `DateNight`, a column whose construction was commented out. |
| `flagDeadSensor` | `legacyDeadCodeOrder` | The external-temperature dead-code search preferred the first `3` over an earlier `3.2`, so the order the codes were listed in decided the death date. |
| `addForageDive` | `legacyBottomBuffer` | Written `abs(OceanDepth - ForageDepth > 30)`, putting the comparison *inside* `abs()`, so the seafloor-proximity test was signed rather than absolute and dive type C was materially loosened. |
| `addUDive` | `legacyMidpoint` | The dive midpoint landed half a sample early on odd-length runs. |
| `addDVM` | `legacyUnclassifiedNA` | Days meeting no criterion stayed `NA`, so `DVM` was `NA` rather than `FALSE` for them. |
| `gapStatistic` | `legacyGapWkB` | Weighted reference cluster dispersion by `n - 1` on the first bootstrap replicate but by `n` thereafter. |
| `divePlot` | `legacySpikeGate` | Gated all four dawn/dusk vertical lines on `DawnSpike` being non-`NA`, so a day with no spike classification silently lost its sunset line too, and never NA-checked `DuskSpike` at all. |
| `interpolateTrack` | `legacyRowIndex` | Interpolated against row number rather than elapsed time, which only agreed when sampling was perfectly regular. |
| `addDO2` | `legacyFloorLatLon` | Binned latitude and longitude with `findInterval()`, which floors to the cell at or below the position, biasing every lookup up to a full cell south and west. |
| `addILD` | `legacyNoDateFallback` | Built its join only inside `all(!is.na(datetime))`, so a table with daily-only rows left the join undefined and the fish was skipped or, running sequentially, saved with the previous fish's data. |
| `addChlorophyll` | `legacyBounds`, `legacyNoEndBound` | Applied the ERDDAP latitude-bounds test only to the post-2003 subset, and set no upper date bound, so out-of-coverage requests were sent to the server. |
| `addEddy` | `legacySingleMatchSkip`, `legacyHullCentroid` | Silently dropped fish matching exactly one eddy-day via an `if (nrow(x) > 1)` workaround, and measured `EdCentroidDist` to the convex-hull centroid while building the radial profile from the catalogue centre. |
| `addSpawnDive` | `legacyNaAsFail` | `length(which(x))` counted a missing input as a failed criterion, systematically rejecting days with sensor or track gaps. |

Three were fixed outright, with no legacy path, because the original behaviour
was a crash or an unusable result rather than a defensible alternative:

- `addSpikeDive`: the dawn/dusk search window used `abs((DateTimeUTCmin5 - dawn) / 60) < 60`,
  which assumes `POSIXct` subtraction returns seconds. `difftime` picks its units
  from the smallest absolute difference in the vector, so whenever no record fell
  within a minute of dawn, the units became minutes and the "60 minute" window
  silently widened to the whole day. This version works in explicit seconds.
- `addPathCluster`: a cluster holding exactly one row dropped to a vector,
  `var()` returned a scalar, and `diag(scalar)` tried to build an identity matrix
  of that many rows, which is the `cannot allocate vector of size 513.3 Gb` error
  annotated in the original.
- `addDistToShore`: row selection sorted descending on latitude and took
  everything above `match(NA, lat) - 1`, which errors outright when no latitude
  is missing, and passed rows having a latitude but no longitude to the
  extractor.

## Regenerating the tables

```sh
Rscript build_tables.R
```

reads `standalone/manifest.yml` and writes `docs/diveplot_script_matrix.xlsx`
and `docs/dependency_table.md`. Update the manifest whenever a function's inputs
or outputs change.
