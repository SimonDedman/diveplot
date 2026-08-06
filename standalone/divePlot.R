#' Two-panel daily time-series plot of archival dive data
#'
#' Standalone extraction of the core machinery of `R/diveplot.R` (the pipeline
#' function `TSplots()`, itself the Blocklab script `TSplots.R`). This is the
#' terminal visualisation of the whole pipeline: for each animal-day it draws a
#' stacked pair of panels sharing one depth axis. The upper panel carries depth,
#' internal and external body temperature, smoothed excess temperature,
#' thermocline depth, seafloor depth, dawn and dusk, foraging-hour highlights,
#' and U-dive labels; the lower panel repeats depth, thermocline, and seafloor
#' over a basemap of the study area, and adds light level, the animal's whole
#' track, its position and residence/transit state for the day, the deepest dive
#' of the day, and a red border on days classified as diel vertical migration.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`, the
#' `list.files()` loadlist/savelist incremental-plot comparison, the `AllDailies`
#' join, the `foreach`/`doMC` parallel cluster, the progress bars, the log
#' `sink()`, beeps, and package loading/unloading) has been stripped: this takes
#' a fully processed data frame in and returns plot objects.
#'
#' @section Deviation from the standalone SPEC:
#' **This function does not return `df` with columns appended.** It is a
#' plotting function, so it returns plot objects and adds nothing to the input
#' data. It also does **not** write to disk by default; the original saved a
#' `.png` per animal-day, and that behaviour is available only by setting
#' `savedir` to a directory. Every other clause of the SPEC (column names as
#' arguments, magic numbers as arguments, no `library()`, no `setwd`, namespaced
#' calls, native pipe) still applies.
#'
#' @param df Data frame of high-frequency archival records, one row per depth
#'   reading, in time order. May contain many animals and many days; a plot is
#'   produced for every animal-day present.
#' @param datetime Character, name of the timestamp column (`POSIXct`). Required.
#'   Default `"DateTimeUTCmin5"`.
#' @param depth Character, name of the animal's depth column, metres
#'   positive-down. Required. Default `"Depth.m."`.
#' @param date Character, name of the date column used to split the data into
#'   one plot per day. If the column is absent it is derived from `datetime`.
#'   Default `"Date"`.
#' @param fishID Character, name of the individual-animal identifier column, used
#'   in the panel title and in the `savedir` subfolder name. Optional. Default
#'   `"fishID"`.
#' @param age Character, name of the age column, years, shown in the title.
#'   Optional. Default `"age"`.
#' @param light Character, name of the light-level column, plotted on the lower
#'   panel against a secondary axis. Optional. Default `"Lt"`.
#' @param intTemp Character, name of the internal (body) temperature column,
#'   degrees Celsius. Optional. Default `"IntTemp.C."`.
#' @param extTemp Character, name of the external (ambient) temperature column,
#'   degrees Celsius. Optional. Default `"ExtTemp.C."`.
#' @param excessTemp Character, name of the excess-temperature column (internal
#'   minus ambient), drawn as a loess smooth. Optional. Default
#'   `"ExcessTemp.C."`.
#' @param thermocline Character, name of the mixed-layer / thermocline depth
#'   column, metres positive-down. Optional. Default `"ild_depth_gl"`.
#' @param oceanDepth Character, name of the seafloor depth column, metres
#'   positive-down. Optional. Default `"OceanDepth"`.
#' @param dawn,dusk Character, names of the sunrise and sunset timestamp columns
#'   (`POSIXct`, constant within a day). Optional. Defaults `"dawn"`, `"dusk"`.
#' @param dawnSpike,duskSpike Character, names of the logical dawn / dusk
#'   spike-dive flag columns. A `TRUE` flag promotes that day's dawn or dusk line
#'   from dashed to solid. Optional. Defaults `"DawnSpike"`, `"DuskSpike"`.
#' @param lat,lon Character, names of the latitude and longitude columns, decimal
#'   degrees. Both are needed for the track and position marker on the lower
#'   panel. Optional. Defaults `"lat"`, `"lon"`.
#' @param cluster Character, name of the residence/transit state column, whose
#'   values are matched against the names of `clusterShapes` to choose the point
#'   symbol for the day's position. Optional. Default `"kmeans2cluster"`.
#' @param dvm Character, name of the logical diel-vertical-migration flag column.
#'   `TRUE` draws a red border round the lower panel. Optional. Default `"DVM"`.
#' @param forageHours Character vector of candidate column names for the
#'   foraging hours, the first of which actually present in `df` is used. Two
#'   shapes are accepted: a per-day column of hours-of-day (0-23), which is what
#'   the original daily summaries held, as a list-column of integer vectors or as
#'   a plain numeric column; or the row-level logical flag emitted by
#'   [addForageDive()], from which the qualifying hours are derived. Each hour
#'   becomes a translucent grey full-height rectangle. Optional. Default
#'   `c("WhichForageHours", "Foragehour")`.
#' @param forageHoursA,forageHoursB,forageHoursC Character vectors of candidate
#'   column names for the hours qualifying under foraging criteria A, B, and C,
#'   in either of the two shapes described for `forageHours`. Labelled "A", "B",
#'   and "C" near the surface, offset by 15, 30, and 45 minutes so they do not
#'   overprint. Optional. Defaults `c("WhichForageHoursA", "ForagehourA")` and
#'   the same for B and C.
#' @param uMidtime Character vector of candidate column names for the midpoint of
#'   each U-shaped dive, in **minutes past midnight**. Either a per-day
#'   list-column of one element per dive, as the original daily summaries held,
#'   or the row-level column emitted by [addUDive()], repeated on every row of a
#'   dive, from which one value per dive is taken. Optional. Default
#'   `c("Umidtime", "UdiveMidTimeMins")`.
#' @param uDurMins Character vector of candidate column names for the U-dive
#'   duration, minutes, in either shape. Optional. Default
#'   `c("UdurMins", "UdiveDurMins")`.
#' @param uMeanDepth Character vector of candidate column names for the U-dive
#'   mean depth, metres, in either shape. Optional. Default
#'   `c("Umeandepth", "UdiveMeanDepth")`.
#' @param dates Optional vector of dates to restrict plotting to (anything
#'   `as.Date()` accepts). `NULL` (default) plots every day present. This
#'   replaces the original's "which days have no `.png` yet" folder scan.
#' @param depthMax Numeric, the bottom of the depth axis in metres, and the base
#'   the depth scale is inverted against so that deeper is lower on the plot.
#'   Default `1000`.
#' @param depthBreaks Numeric vector of depth-axis break positions, metres.
#'   Default `c(0, 25, 50, 75, 100, 150, 200, 250, 300, 400, 500, 600, 700, 800,
#'   900, 1000)`, closely spaced near the surface where most of the behaviour is.
#' @param tempMax Numeric, top of the secondary temperature axis, degrees
#'   Celsius. Temperatures are drawn at `depthMax / tempMax` metres per degree
#'   (`1000 / 35 = 28.57143` by default). Default `35`.
#' @param tempBreakStep Numeric, spacing of the temperature axis breaks. Default
#'   `5`.
#' @param lightMax Numeric, top of the secondary light-level axis. Light is drawn
#'   at `depthMax / lightMax` metres per unit (`1000 / 450 = 2.222222` by
#'   default). Default `450`.
#' @param lightBreakStep Numeric, spacing of the light axis breaks. Default `50`.
#' @param deepThreshold Numeric, depth in metres at or beyond which the day's
#'   deepest dive gets a solid rather than dashed vertical line. Default `500`.
#' @param labelDepths Named numeric vector of the depths, in metres, at which the
#'   text annotations of the upper panel are drawn. `forageABC` is where the A/B/C
#'   foraging-criterion letters sit, low down and out of the dive trace;
#'   `uDuration` and `uMeanDepth` are the two stacked U-dive labels, kept near the
#'   surface. Default `c(forageABC = 925, uDuration = 25, uMeanDepth = 50)`.
#' @param loessSpan Numeric, the loess `span` for the excess-temperature smooth.
#'   Small values give a wigglier curve. Default `0.05`.
#' @param basemap Optional background image for the lower panel: either a raster
#'   array as returned by `png::readPNG()`, or a ready-made `grid` grob. `NULL`
#'   (default) draws no basemap, in which case the track and position marker are
#'   still drawn but float on an empty panel. See the External data section.
#' @param latRange Numeric length-2, the latitude range spanned by `basemap`,
#'   mapped onto the `0`-`depthMax` y axis. Default `c(12.6, 65)`.
#' @param lonRange Numeric length-2, the longitude range spanned by `basemap`,
#'   mapped onto the 24 hours of the x axis. Default `c(-125, 65)`.
#' @param clusterShapes Named integer vector mapping values of `cluster` to `pch`
#'   point symbols. Default `c(transit = 1, resident = 20, "NA" = 4)`: open
#'   circle, filled circle, cross. `NA` values of `cluster` are recoded to the
#'   literal string `"NA"` so they get their own symbol. Values not named here
#'   draw no point.
#' @param colours Named character vector of line colours; the names are the
#'   legend labels and must not be changed lightly, as they are the strings the
#'   layers map `colour` to.
#' @param tz Character, the time zone the x axis is labelled in. Default
#'   `"America/New_York"`.
#' @param tzLabel Character, the time-zone abbreviation appended when
#'   constructing the day's start and end limits. Default `"EST"`. See details.
#' @param combine How to join the two panels of a day. `"patchwork"` (default)
#'   returns a single `patchwork` object, which inherits from `ggplot` and so can
#'   be printed and `ggsave`d like any other. `"gridExtra"` reproduces the
#'   original exactly, returning a `gtable` from `gridExtra::arrangeGrob()`.
#'   `"none"` returns the two panels as a two-element list.
#' @param savedir Character, directory to write a `.png` per animal-day into,
#'   under a per-animal subfolder. `NULL` (default) writes nothing.
#' @param saveScale,saveWidth,saveHeight,saveUnits,saveDpi,saveDevice Arguments
#'   passed to [ggplot2::ggsave()] when `savedir` is set. Defaults `1.75`, `10`,
#'   `7.3`, `"in"`, `90`, `"png"`; the original's comment records 90 dpi as the
#'   picture-quality against file-size sweet spot, and 10 x 7.3 inches as the
#'   largest box that prints on both US Letter and A4 with one-inch margins.
#' @param legacySpikeGate Logical. `FALSE` (default) gates each of the four dawn
#'   and dusk lines on its own column: the dashed sunrise and sunset lines on
#'   `dawn` and `dusk` being present and non-`NA`, and the solid overlays on
#'   `dawnSpike` and `duskSpike` respectively being `TRUE`. `TRUE` restores the
#'   original behaviour, in which all four lines are gated on `dawnSpike` being
#'   non-`NA`, so a day with no spike-dive classification gets no sunrise or
#'   sunset line at all even when `dawn` and `dusk` are known, for reproducing
#'   previously published figures. See details.
#' @param verbose Logical. `TRUE` reports which optional layers were skipped for
#'   want of a column. Default `FALSE`.
#'
#' @return **Not a data frame.** A named list with one element per animal-day,
#'   named `"<fishID>_<date>"` (or just `"<date>"` when `fishID` is unavailable),
#'   in date order within animal. Each element is:
#'   \describe{
#'     \item{`combine = "patchwork"`}{a single `patchwork`/`ggplot` object, upper
#'       panel over lower panel.}
#'     \item{`combine = "gridExtra"`}{a `gtable` grob, as the original produced.}
#'     \item{`combine = "none"`}{a two-element list, `$depthTemp` and
#'       `$depthLight`, each a plain `ggplot`.}
#'   }
#'   `df` itself is returned unmodified and unattached; nothing is appended to
#'   it. When `savedir` is set, a `.png` is written per element as a side effect
#'   and the list is still returned.
#'
#' @section Required input columns:
#' `datetime` and `depth` only. Every other column named above is optional: pass
#' `NULL`, or simply hand over a data frame that lacks it, and the layers that
#' depend on it are silently dropped. A data frame of nothing but timestamps and
#' depths yields a valid, if sparse, pair of panels.
#'
#' @section Produced columns:
#' None. This function returns plots, not data.
#'
#' @section External data required:
#' The lower panel's basemap. The original read a pre-cropped PNG outline of the
#' North Atlantic (`natlantic_outline1465x509alpha.png`, 1465 x 509 px with an
#' alpha channel) with `png::readPNG()`. Any image works, but it must be cropped
#' to exactly the `lonRange` by `latRange` box, because the image is stretched to
#' fill the panel and the animal's position is placed by linear interpolation
#' within those ranges, not by any projection. The original's `12.6` degree
#' southern limit is not a round number precisely because it records where the
#' supplied image had been cropped to.
#'
#' @details Upstream dependencies. This is stage 18, the last step, and wants
#'   everything the pipeline produces: geolocation and `age` from the
#'   state-space-model track step, `OceanDepth` from [addBathymetry()],
#'   `ild_depth_gl` from the thermocline step, `dawn`/`dusk` from the day-night
#'   step, `kmeans2cluster` from the transit classifier
#'   ([addTransitMetrics()] then the k-means path clustering), `DawnSpike` /
#'   `DuskSpike` from the spike-dive classifier, the foraging hours from
#'   [addForageDive()], and the U-dive columns from [addUDive()]. None of them is
#'   mandatory here.
#'
#'   Column names and shapes. The seven annotation arguments `forageHours`,
#'   `forageHoursA`/`B`/`C`, `uMidtime`, `uDurMins`, and `uMeanDepth` each take a
#'   vector of candidate column names and use the first one present in `df`. The
#'   original daily-summary names come first, so an archived
#'   `AllDailies_ForageDive.Rds` joined onto the record still draws exactly what
#'   it always did; the row-level columns [addForageDive()] and [addUDive()]
#'   emit come next, so
#'   `addForageDive(x) |> addUDive() |> divePlot()` needs no column mapping. The
#'   two differ in shape as well as name, and both are handled: a per-day
#'   list-column holds the day's answer in its first element, whereas the
#'   row-level columns are reduced here, foraging hours to the distinct
#'   hours-of-day the flag is `TRUE` in and U-dives to one value per dive, the
#'   day holding a dive's midpoint owning it as the original's per-day columns
#'   did. The drawn result is the same either way. See [hourVals()],
#'   [diveIndex()], and [diveVals()].
#'
#'   Depth inversion. Both panels plot `depthMax - depth` on a `0` to `depthMax`
#'   axis, with the axis labels reversed to compensate, so that the panel reads
#'   as depth increasing downwards while the coordinate system remains ordinary
#'   and ascending. Everything else placed on the panel, including the map
#'   latitude, the temperature and light secondary axes, and the annotation
#'   heights, lives in that same inverted metre space. Records deeper than
#'   `depthMax` fall off the bottom of the panel and are dropped by the scale
#'   limits.
#'
#'   Thermocline gap filling. `thermocline` is carried forward over `NA` with
#'   [data.table::nafill()] because the original product supplies one reading per
#'   six hours; the gaps are sampling interval, not missing data. This is done
#'   within each animal, so a value never carries across from one animal to the
#'   next.
#'
#'   Time zone. The day's axis limits are built as
#'   `as.POSIXct(paste0(date, " 00:00:00 ", tzLabel), tz = tz)`, which pins the
#'   day to a fixed standard-time offset while labelling in a named zone that
#'   observes daylight saving. That is deliberate for a column named
#'   `DateTimeUTCmin5`, which is UTC minus five hours all year round, but it will
#'   shift the summer half of your data by an hour if your timestamps genuinely
#'   observe DST. Set `tzLabel` to match `tz` if so.
#'
#'   Track placement quirk, preserved. The whole-track overlay and the day's
#'   position marker are placed on the x axis relative to the first and last
#'   *records of that day*, not to midnight and midnight, so on a day with
#'   partial coverage the map is very slightly squeezed relative to the axis. The
#'   original did this and the difference is imperceptible on a full day, so it
#'   is kept.
#'
#'   \strong{Corrected behaviour: the dawn/dusk gate.} In the original, all four
#'   dawn and dusk `geom_vline` calls are wrapped in
#'   `if (!is.na(first(.$DawnSpike)))`, including the two that draw dusk. That is
#'   wrong on two counts: the sunset lines have nothing to do with `DawnSpike`,
#'   and `DuskSpike` is never checked for `NA`-ness at all. The practical
#'   consequence is that a day whose dawn spike-dive classification is missing,
#'   which is every day of a tag with no light sensor and every day the light
#'   channel was condemned, loses its sunset line as well as its sunrise line
#'   even though `dawn` and `dusk` are perfectly well known, so the reader cannot
#'   tell a short day from an unclassified one. The default now gates each of the
#'   four lines on its own column: the dashed sunrise line on `dawn`, the dashed
#'   sunset line on `dusk`, and each solid overlay on its own spike flag being
#'   `TRUE`. Pass `legacySpikeGate = TRUE` to restore the original for
#'   reproducing a published figure. Independently, and in both modes, the
#'   solid-line test is evaluated with [isTRUE()] rather than the original's bare
#'   `if (first(.$DuskSpike))`, which threw "missing value where TRUE/FALSE
#'   needed" whenever `DuskSpike` was `NA` and `DawnSpike` was not. A hard error
#'   is not a numerical quirk worth preserving, and the outcome is otherwise
#'   identical.
#'
#'   Dead code in the original, dropped. `TSplots()` declared a `labelbehaviour`
#'   argument that is never read in its body. It computed an internal-temperature
#'   velocity column `IntTempVelo` and an `Hours` column, neither of which any
#'   layer uses. It selected `TempVelo`, `LunarPhase`, `SpikeDives`, `DeepDive`,
#'   `Hrs50mLesDepRange`, `ForageHours`, `ForageDepth`, and `ForageHoursDepth`
#'   from the daily summaries and drew none of them; in particular the deepest
#'   dive of the day is recomputed here from `depth`, exactly as the original
#'   did, rather than read from the `DeepDive` flag it had to hand. The file's
#'   header `TODO` list asks for a lunar-phase graphic under each day, which was
#'   never built.
#'
#'   Performance. One `ggplot` object per panel per day, so a five-year track is
#'   several thousand objects and will be large in memory. Build them a fish or a
#'   season at a time, or pass `savedir` and discard the return value. The
#'   original's `foreach`/`doMC` cluster parallelised over *files*, which has no
#'   analogue here; drop the call inside your own loop if you want it back.
#'
#' @examples
#' \dontrun{
#' # everything present
#' basemap <- png::readPNG("natlantic_outline1465x509alpha.png")
#' plots <- divePlot(fishdata, basemap = basemap)
#' plots[[1]]
#'
#' # straight off the classifiers, no column mapping needed
#' plots <- addForageDive(fishdata) |> addUDive() |> divePlot(basemap = basemap)
#'
#' # the minimal case: a depth trace and nothing else
#' divePlot(data.frame(DateTimeUTCmin5 = t, Depth.m. = z))[[1]]
#'
#' # one day, and write it out as the original did
#' divePlot(fishdata, dates = "2003-06-14", basemap = basemap,
#'          savedir = "TSplots/")
#'
#' # different column names
#' divePlot(mydata, datetime = "utc", depth = "depth_m", thermocline = NULL)
#'
#' # the original's shared dawn/dusk gate, for reproducing a published figure
#' plots <- divePlot(fishdata, basemap = basemap, legacySpikeGate = TRUE)
#' }
#'
#' @seealso `R/diveplot.R` for the original pipeline version, and the Blocklab
#'   original `TSplots.R`; [addForageDive()] for the foraging hours and
#'   [addUDive()] for the U-dive columns this annotates with;
#'   [addBathymetry()] for `OceanDepth`, [addTransitMetrics()] for the movement
#'   metrics behind `kmeans2cluster`, [addDeepDive()] and [addLunarPhase()] for
#'   other daily flags.
#' @export
divePlot <- function(df,
                     datetime = "DateTimeUTCmin5",
                     depth = "Depth.m.",
                     date = "Date",
                     fishID = "fishID",
                     age = "age",
                     light = "Lt",
                     intTemp = "IntTemp.C.",
                     extTemp = "ExtTemp.C.",
                     excessTemp = "ExcessTemp.C.",
                     thermocline = "ild_depth_gl",
                     oceanDepth = "OceanDepth",
                     dawn = "dawn",
                     dusk = "dusk",
                     dawnSpike = "DawnSpike",
                     duskSpike = "DuskSpike",
                     lat = "lat",
                     lon = "lon",
                     cluster = "kmeans2cluster",
                     dvm = "DVM",
                     forageHours = c("WhichForageHours", "Foragehour"),
                     forageHoursA = c("WhichForageHoursA", "ForagehourA"),
                     forageHoursB = c("WhichForageHoursB", "ForagehourB"),
                     forageHoursC = c("WhichForageHoursC", "ForagehourC"),
                     uMidtime = c("Umidtime", "UdiveMidTimeMins"),
                     uDurMins = c("UdurMins", "UdiveDurMins"),
                     uMeanDepth = c("Umeandepth", "UdiveMeanDepth"),
                     dates = NULL,
                     depthMax = 1000,
                     depthBreaks = c(0, 25, 50, 75, 100, 150, 200, 250, 300,
                                     400, 500, 600, 700, 800, 900, 1000),
                     tempMax = 35,
                     tempBreakStep = 5,
                     lightMax = 450,
                     lightBreakStep = 50,
                     deepThreshold = 500,
                     labelDepths = c(forageABC = 925, uDuration = 25,
                                     uMeanDepth = 50),
                     loessSpan = 0.05,
                     basemap = NULL,
                     latRange = c(12.6, 65),
                     lonRange = c(-125, 65),
                     clusterShapes = c(transit = 1, resident = 20, "NA" = 4),
                     colours = c("Thermocline Depth"            = "cyan4",
                                 "Ocean Depth"                  = "chocolate4",
                                 "Depth"                        = "blue",
                                 "Internal Temperature"         = "red",
                                 "External Temperature"         = "green",
                                 "Excess Temperature (smoothed)" = "darkorange1",
                                 "Light Level"                  = "magenta"),
                     tz = "America/New_York",
                     tzLabel = "EST",
                     combine = c("patchwork", "gridExtra", "none"),
                     savedir = NULL,
                     saveScale = 1.75,
                     saveWidth = 10,
                     saveHeight = 7.3,
                     saveUnits = "in",
                     saveDpi = 90,
                     saveDevice = "png",
                     legacySpikeGate = FALSE,
                     verbose = FALSE) {

  fnName <- "divePlot"
  checkCols(df, c(datetime = datetime, depth = depth), fnName)
  needPkgs(c("ggplot2", "scales", "grid"), fnName)
  combine <- match.arg(combine)
  if (combine == "patchwork") needPkgs("patchwork", fnName)
  if (combine == "gridExtra" || !is.null(savedir)) needPkgs("gridExtra", fnName)

  d <- as.data.frame(df, stringsAsFactors = FALSE)
  if (!nrow(d)) stop(fnName, ": `df` has no rows.")

  # An optional column is used only if it was asked for AND is actually there;
  # a data frame that never had a thermocline simply loses that layer.
  present <- names(d)
  use <- function(nm) !is.null(nm) && length(nm) == 1L && !is.na(nm) && nm %in% present

  # The foraging and U-dive annotations take a vector of candidate names, the
  # original daily-summary name first, so that a data frame straight out of
  # addForageDive() / addUDive() and an archived AllDailies both work untouched.
  # Falling back to the first candidate when none is present keeps the `verbose`
  # message readable; use() then reports it absent as usual.
  pick <- function(nm) {
    if (is.null(nm)) return(NULL)
    nm <- nm[!is.na(nm)]
    if (!length(nm)) return(NULL)
    hit <- nm[nm %in% present]
    if (length(hit)) hit[1L] else nm[1L]
  }
  forageHours  <- pick(forageHours)
  forageHoursA <- pick(forageHoursA)
  forageHoursB <- pick(forageHoursB)
  forageHoursC <- pick(forageHoursC)
  uMidtime     <- pick(uMidtime)
  uDurMins     <- pick(uDurMins)
  uMeanDepth   <- pick(uMeanDepth)

  requested <- c(date = date, fishID = fishID, age = age, light = light,
                 intTemp = intTemp, extTemp = extTemp, excessTemp = excessTemp,
                 thermocline = thermocline, oceanDepth = oceanDepth,
                 dawn = dawn, dusk = dusk, dawnSpike = dawnSpike,
                 duskSpike = duskSpike, lat = lat, lon = lon,
                 cluster = cluster, dvm = dvm, forageHours = forageHours,
                 forageHoursA = forageHoursA, forageHoursB = forageHoursB,
                 forageHoursC = forageHoursC, uMidtime = uMidtime,
                 uDurMins = uDurMins, uMeanDepth = uMeanDepth)
  if (verbose) {
    absent <- requested[!vapply(requested, use, logical(1))]
    if (length(absent)) {
      message(fnName, ": skipping layers with no column: ",
              paste0(names(absent), " (", absent, ")", collapse = ", "), ".")
    }
  }

  if (!is.numeric(d[[depth]])) stop(fnName, ": `depth` column must be numeric.")
  if (!inherits(d[[datetime]], "POSIXct")) {
    stop(fnName, ": `datetime` column must be POSIXct, not ",
         paste(class(d[[datetime]]), collapse = "/"), ".")
  }

  # Split key. Without a Date column, derive one; the day is the unit of the plot.
  if (!use(date)) {
    d[[".diveplotDate"]] <- as.Date(d[[datetime]], tz = tz)
    date <- ".diveplotDate"
  }
  dateVec <- if (inherits(d[[date]], "Date")) d[[date]] else as.Date(d[[date]])
  if (!is.null(dates)) {
    keep <- dateVec %in% as.Date(dates)
    if (!any(keep)) stop(fnName, ": none of `dates` are present in `df`.")
    d <- d[keep, , drop = FALSE]
    dateVec <- dateVec[keep]
  }
  d[[".diveplotSplitDate"]] <- dateVec

  # Hour of day, for deriving foraging hours from row-level flags; built only if
  # one of those flags is actually in use, since POSIXlt on a multi-million-row
  # record is not free. Taken in the timestamp column's own zone, which is the
  # zone trunc(., "days") uses below to place the annotations, so the two cannot
  # disagree.
  rowLevelForage <- vapply(
    c(forageHours, forageHoursA, forageHoursB, forageHoursC),
    function(nm) use(nm) && is.logical(d[[nm]]), logical(1))
  if (any(rowLevelForage)) d[[".diveplotHour"]] <- as.POSIXlt(d[[datetime]])$hour

  hasFish <- use(fishID)
  fishVec <- if (hasFish) as.character(d[[fishID]]) else rep("", nrow(d))

  # Scale conversions. Depth is inverted against depthMax so the panel reads
  # downwards while the coordinate system stays ascending; temperature and light
  # are stretched onto that same metre axis and undone by their secondary axes.
  tempScalar  <- depthMax / tempMax
  lightScalar <- depthMax / lightMax
  d[[".depthInv"]] <- depthMax - d[[depth]]

  hasThermo <- use(thermocline)
  if (hasThermo) {
    needPkgs("data.table", fnName)
    ti <- depthMax - as.numeric(d[[thermocline]])
    # one reading per six hours, so gaps are sampling interval rather than bad
    # data: carry forward, but never across an animal boundary
    d[[".thermoInv"]] <- unsplit(lapply(split(ti, fishVec),
                                        function(x) data.table::nafill(x, "locf")),
                                 fishVec)
  }
  hasOcean <- use(oceanDepth)
  if (hasOcean) d[[".oceanInv"]] <- depthMax - as.numeric(d[[oceanDepth]])

  depthBreaksInv  <- depthMax - depthBreaks
  depthBreakLabs  <- as.character(depthBreaks)

  # Whole-track overlay: computed over everything passed in, so subsetting with
  # `dates` still draws the full track rather than just the plotted days.
  hasLatLon <- use(lat) && use(lon)
  ylatScalar <- depthMax / (latRange[2] - latRange[1])
  lonSpan    <- lonRange[2] - lonRange[1]
  track <- NULL
  if (hasLatLon) {
    ok <- !is.na(d[[lat]]) & !is.na(d[[lon]])
    if (any(ok)) {
      agg <- stats::aggregate(list(ylat = d[[lat]][ok], xlon = d[[lon]][ok]),
                              by = list(Date = d[[".diveplotSplitDate"]][ok]),
                              FUN = mean, na.rm = TRUE)
      agg <- agg[order(agg$Date), , drop = FALSE]
      track <- data.frame(
        ylatadj = (agg$ylat - latRange[1]) * ylatScalar,
        xlonadj = (agg$xlon - lonRange[1]) / lonSpan)
      track <- track[stats::complete.cases(track), , drop = FALSE]
      if (!nrow(track)) track <- NULL
    }
  }

  mapGrob <- NULL
  if (!is.null(basemap)) {
    mapGrob <- if (inherits(basemap, "grob")) basemap else
      grid::rasterGrob(basemap, width = grid::unit(1, "npc"),
                       height = grid::unit(1, "npc"), interpolate = FALSE)
  }

  hasCluster <- use(cluster)
  if (hasCluster) {
    cl <- as.character(d[[cluster]])
    cl[is.na(cl)] <- "NA"        # explicit category so unclassified days get a symbol
    d[[".clusterChr"]] <- cl
  }

  keys     <- if (hasFish) paste(fishVec, d[[".diveplotSplitDate"]]) else
    as.character(d[[".diveplotSplitDate"]])
  keyOrder <- unique(keys[order(fishVec, d[[".diveplotSplitDate"]])])
  parts    <- split(seq_len(nrow(d)), factor(keys, levels = keyOrder))

  out <- lapply(parts, function(rows) {

    dd      <- d[rows, , drop = FALSE]
    dayDate <- dd[[".diveplotSplitDate"]][1]
    fish    <- if (hasFish) dd[[fishID]][1] else NULL

    # Deepest record of the day. which.min on the *inverted* depth is the max raw
    # depth; it takes the first such record, and returns nothing for an all-NA
    # day, exactly as the original's slice(which.min(Depth.m.)) did.
    di <- which.min(dd[[".depthInv"]])
    deepestInv  <- if (length(di)) dd[[".depthInv"]][di] else NA_real_
    # NA_integer_ index keeps the column's own class and tzone attribute
    deepestTime <- if (length(di)) dd[[datetime]][di] else dd[[datetime]][NA_integer_]
    deepestRaw  <- depthMax - deepestInv

    xLim <- c(
      as.POSIXct(paste0(as.character(dayDate), " 00:00:00 ", tzLabel), tz = tz),
      as.POSIXct(paste0(as.character(dayDate), " 23:59:59 ", tzLabel), tz = tz))
    dayStart <- as.POSIXct(trunc(dd[[datetime]][1], units = "days"))
    xMin     <- min(dd[[datetime]], na.rm = TRUE)
    xSecs    <- as.numeric(difftime(max(dd[[datetime]], na.rm = TRUE), xMin,
                                    units = "secs"))

    dawnVal <- if (use(dawn)) firstOf(dd[[dawn]]) else NULL
    duskVal <- if (use(dusk)) firstOf(dd[[dusk]]) else NULL
    dawnSp  <- if (use(dawnSpike)) firstOf(dd[[dawnSpike]]) else NA
    duskSp  <- if (use(duskSpike)) firstOf(dd[[duskSpike]]) else NA
    # legacy: every dawn AND dusk line hangs off dawnSpike being non-NA. By
    # default there is no such shared gate: each line answers to its own column
    gate    <- if (legacySpikeGate) !is.na(dawnSp) else TRUE

    baseTheme <- function(legendY) {
      ggplot2::`%+replace%`(
        ggplot2::theme_minimal(),
        ggplot2::theme(
          axis.title.y.right = ggplot2::element_text(angle = 90),
          plot.title   = ggplot2::element_text(hjust = 0.5, size = 13),
          axis.text.x  = ggplot2::element_text(size = ggplot2::rel(1.2)),
          axis.text.y  = ggplot2::element_text(size = ggplot2::rel(1.2)),
          axis.title.x = ggplot2::element_text(size = ggplot2::rel(1.2)),
          axis.title.y = ggplot2::element_text(size = ggplot2::rel(1.2), angle = 90),
          legend.direction = "horizontal",
          legend.spacing.x = grid::unit(0.1, "cm"),   # 0 is the minimum
          legend.text      = ggplot2::element_text(size = ggplot2::rel(1.2)),
          panel.grid.major = ggplot2::element_line(linewidth = ggplot2::rel(0.5)))) +
        legendInside(c(0.5, legendY))
    }

    yScale <- function(secTransform, secName, secBreaks) {
      ggplot2::scale_y_continuous(
        limits = c(0, depthMax),
        expand = ggplot2::expansion(mult = 0, add = 0),  # keep tight to the margins
        breaks = depthBreaksInv,
        minor_breaks = NULL,
        labels = depthBreakLabs,
        sec.axis = ggplot2::sec_axis(secTransform, name = secName,
                                     breaks = secBreaks))
    }

    xScale <- function(secBreaks, secLabels) {
      sec <- if (length(secBreaks)) {
        ggplot2::sec_axis(~ ., name = NULL, breaks = secBreaks, labels = secLabels)
      } else ggplot2::waiver()
      ggplot2::scale_x_datetime(
        labels = scales::label_date(format = "%H", tz = tz),
        # limits, labels tz, and tzLabel must all agree or the day slides
        limits = xLim,
        date_breaks = "1 hour",
        minor_breaks = NULL,
        position = "top",
        # add a little so the 00:00 gridline survives at the right-hand end
        expand = ggplot2::expansion(mult = 0, add = 180),
        sec.axis = sec)
    }

    spikeLines <- function() {
      lyr <- list()
      # dashed sunrise line: needs a dawn time, nothing else
      if (gate && !is.null(dawnVal) && !is.na(dawnVal)) {
        lyr <- c(lyr, list(ggplot2::geom_vline(
          xintercept = dawnVal, linetype = "dashed",
          colour = "darkgoldenrod1", linewidth = ggplot2::rel(0.6))))
        # solid overlay: only where this day's own dawn spike flag is TRUE, so
        # an NA flag leaves the dashed line standing
        if (isTRUE(dawnSp)) lyr <- c(lyr, list(ggplot2::geom_vline(
          xintercept = dawnVal, linetype = "solid",
          colour = "darkgoldenrod1", linewidth = ggplot2::rel(0.6))))
      }
      # dashed sunset line: needs a dusk time, and under the legacy gate also a
      # non-NA DawnSpike, which is the bug legacySpikeGate reproduces
      if (gate && !is.null(duskVal) && !is.na(duskVal)) {
        lyr <- c(lyr, list(ggplot2::geom_vline(
          xintercept = duskVal, linetype = "dashed",
          colour = "darkgoldenrod1", linewidth = ggplot2::rel(0.6))))
        # solid overlay: isTRUE() so an NA DuskSpike, which the original never
        # tested and errored on, simply leaves the dashed line standing
        if (isTRUE(duskSp)) lyr <- c(lyr, list(ggplot2::geom_vline(
          xintercept = duskVal, linetype = "solid",
          colour = "darkgoldenrod1", linewidth = ggplot2::rel(0.6))))
      }
      lyr
    }

    # shared depth-context lines, drawn thermocline then seafloor then animal so
    # the animal's own trace sits on top
    contextLines <- function() {
      lyr <- list()
      if (hasThermo) lyr <- c(lyr, list(ggplot2::geom_line(
        ggplot2::aes(x = .data[[datetime]], y = .data[[".thermoInv"]],
                     colour = "Thermocline Depth"),
        linetype = "dashed", linewidth = ggplot2::rel(0.5))))
      if (hasOcean) lyr <- c(lyr, list(ggplot2::geom_line(
        ggplot2::aes(x = .data[[datetime]], y = .data[[".oceanInv"]],
                     colour = "Ocean Depth"),
        linetype = "dashed", linewidth = ggplot2::rel(0.5))))
      c(lyr, list(ggplot2::geom_line(
        ggplot2::aes(x = .data[[datetime]], y = .data[[".depthInv"]],
                     colour = "Depth"),
        linewidth = ggplot2::rel(0.5))))
    }

    ## Upper panel: depth and temperature ------------------------------------
    p1 <- ggplot2::ggplot(data = dd) + contextLines()

    if (use(intTemp)) p1 <- p1 + ggplot2::geom_line(
      ggplot2::aes(x = .data[[datetime]], y = .data[[intTemp]] * tempScalar,
                   colour = "Internal Temperature"),
      linewidth = ggplot2::rel(0.5))
    if (use(extTemp)) p1 <- p1 + ggplot2::geom_line(
      ggplot2::aes(x = .data[[datetime]], y = .data[[extTemp]] * tempScalar,
                   colour = "External Temperature"),
      linewidth = ggplot2::rel(0.5))
    if (use(excessTemp)) p1 <- p1 + ggplot2::geom_smooth(
      ggplot2::aes(x = .data[[datetime]], y = .data[[excessTemp]] * tempScalar,
                   colour = "Excess Temperature (smoothed)"),
      linewidth = ggplot2::rel(0.5), method = "loess", formula = y ~ x,
      se = FALSE, span = loessSpan)

    p1 <- p1 + spikeLines()

    # foraging hours: one translucent full-height rectangle per qualifying hour
    fh <- hourVals(dd, forageHours, use, dd[[".diveplotHour"]])
    if (length(fh)) p1 <- p1 + ggplot2::annotate(
      "rect", alpha = 0.2, fill = "grey", ymin = depthMax, ymax = 0,
      xmin = dayStart + (fh * 3600),
      xmax = dayStart + (fh * 3600) + 3600)

    # A/B/C criterion labels, offset 15/30/45 min so they do not overprint
    for (spec in list(list(forageHoursA, "A", 900),
                      list(forageHoursB, "B", 1800),
                      list(forageHoursC, "C", 2700))) {
      hv <- hourVals(dd, spec[[1]], use, dd[[".diveplotHour"]])
      if (length(hv)) p1 <- p1 + ggplot2::annotate(
        "text", label = spec[[2]], alpha = 0.7, colour = "black",
        y = depthMax - labelDepths[["forageABC"]],  # low down, out of the trace
        x = dayStart + (hv * 3600) + spec[[3]])
    }

    # U-dive duration and mean depth, stacked at the 25 m and 50 m lines. One
    # value per dive, however the columns are shaped; diveIndex() is NULL for
    # the original list-columns, which already hold one element per dive.
    if (use(uMidtime)) {
      uIdx <- diveIndex(dd[[uMidtime]], dd[[datetime]], dayStart)
      um <- diveVals(dd[[uMidtime]], uIdx)
      um <- suppressWarnings(as.numeric(um))
      if (use(uDurMins)) {
        ud <- diveVals(dd[[uDurMins]], uIdx)
        k  <- which(!is.na(um) & !is.na(ud))
        if (length(k)) p1 <- p1 + ggplot2::annotate(
          "text", label = paste0("U:", ud[k], "mins"), alpha = 0.7,
          colour = "black", y = depthMax - labelDepths[["uDuration"]],
          x = dayStart + (um[k] * 60))              # Umidtime is minutes past midnight
      }
      if (use(uMeanDepth)) {
        uz <- diveVals(dd[[uMeanDepth]], uIdx)
        k  <- which(!is.na(um) & !is.na(uz))
        if (length(k)) p1 <- p1 + ggplot2::annotate(
          "text", label = paste0(uz[k], "m"), alpha = 0.7,
          colour = "black", y = depthMax - labelDepths[["uMeanDepth"]],
          x = dayStart + (um[k] * 60))
      }
    }

    p1SecBreaks <- c(dawnVal, duskVal)
    p1SecBreaks <- p1SecBreaks[!is.na(p1SecBreaks)]
    titleBits <- c(fish, as.character(dayDate),
                   if (use(age)) paste0("Age: ", round(mean(dd[[age]]), digits = 2)))

    p1 <- p1 +
      xScale(p1SecBreaks, NULL) +
      yScale(~ . / tempScalar, "Temperature (°C)",
             seq(from = 0, to = tempMax, by = tempBreakStep)) +
      ggplot2::labs(y = "Depth (m)", x = NULL,
                    title = paste(titleBits, collapse = "      ")) +
      baseTheme(0.01) +
      ggplot2::scale_colour_manual(
        name = NULL, values = colours,
        guide = ggplot2::guide_legend(override.aes = list(fill = NA), nrow = 1))

    ## Lower panel: depth, light, and the map --------------------------------
    p2 <- ggplot2::ggplot(data = dd)

    if (!is.null(mapGrob)) p2 <- p2 +
      ggplot2::annotation_custom(mapGrob, -Inf, Inf, -Inf, Inf)

    if (!is.null(track)) p2 <- p2 + ggplot2::annotate(
      "path", y = track$ylatadj,
      # x placed relative to this day's first and last record, not to midnight
      x = xMin + (track$xlonadj * xSecs),
      colour = "grey", linewidth = ggplot2::rel(0.4))

    p2 <- p2 + contextLines()

    if (use(light)) p2 <- p2 + ggplot2::geom_line(
      ggplot2::aes(x = .data[[datetime]], y = .data[[light]] * lightScalar,
                   colour = "Light Level"),
      linewidth = ggplot2::rel(0.5))

    p2 <- p2 + spikeLines()

    if (!is.na(deepestInv) && !is.na(deepestTime)) p2 <- p2 + ggplot2::geom_vline(
      xintercept = deepestTime, colour = "darkblue",
      linewidth = ggplot2::rel(0.6),
      linetype = if (deepestRaw >= deepThreshold) "solid" else "dashed")

    if (hasCluster && hasLatLon) {
      cl   <- dd[[".clusterChr"]][1]
      hit  <- match(cl, names(clusterShapes))       # unmapped state draws no point
      pch  <- if (is.na(hit)) NULL else unname(clusterShapes[hit])
      mlon <- mean(dd[[lon]], na.rm = TRUE)
      mlat <- mean(dd[[lat]], na.rm = TRUE)
      if (!is.null(pch) && !is.na(mlon) && !is.na(mlat)) p2 <- p2 + ggplot2::annotate(
        "point",
        x = xMin + ((mlon - lonRange[1]) / lonSpan * xSecs),
        y = (mlat - latRange[1]) * ylatScalar,
        pch = pch)
    }

    # breaks and labels must be built in lockstep, then filtered together, or a
    # missing dawn silently shifts every label one position along
    p2SecBreaks <- c(dawnVal, deepestTime, duskVal)
    p2SecLabels <- c(if (!is.null(dawnVal)) "Dawn",
                     paste0("Deepest: ", deepestRaw, "m"),
                     if (!is.null(duskVal)) "Dusk")
    keepSec     <- !is.na(p2SecBreaks)
    p2SecBreaks <- p2SecBreaks[keepSec]
    p2SecLabels <- p2SecLabels[keepSec]

    p2 <- p2 +
      xScale(p2SecBreaks, p2SecLabels) +
      yScale(~ . / lightScalar, "Light Level",
             seq(from = 0, to = lightMax, by = lightBreakStep)) +
      ggplot2::labs(y = "Depth (m)", x = "Time (hours)") +
      baseTheme(0.03)

    if (use(dvm) && isTRUE(firstOf(dd[[dvm]]))) p2 <- p2 + ggplot2::theme(
      panel.border = ggplot2::element_rect(colour = "red", fill = NA, linewidth = 1))

    p2 <- p2 + ggplot2::scale_colour_manual(
      name = NULL, values = colours,
      guide = ggplot2::guide_legend(override.aes = list(fill = NA)))

    list(depthTemp = p1, depthLight = p2, fish = fish, date = dayDate)
  })

  joined <- lapply(out, function(x) switch(
    combine,
    patchwork = patchwork::wrap_plots(x$depthTemp, x$depthLight, ncol = 1),
    gridExtra = gridExtra::arrangeGrob(x$depthTemp, x$depthLight),
    none      = list(depthTemp = x$depthTemp, depthLight = x$depthLight)))
  names(joined) <- names(out)

  if (!is.null(savedir)) {
    for (k in seq_along(out)) {
      fish <- out[[k]]$fish
      stem <- if (is.null(fish) || !nzchar(fish)) "divePlot" else as.character(fish)
      dir  <- if (is.null(fish) || !nzchar(fish)) savedir else file.path(savedir, stem)
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      obj <- if (combine == "none")
        gridExtra::arrangeGrob(out[[k]]$depthTemp, out[[k]]$depthLight) else joined[[k]]
      ggplot2::ggsave(
        filename = file.path(dir, paste0(stem, "_", out[[k]]$date, ".", saveDevice)),
        plot = obj, device = saveDevice, scale = saveScale,
        width = saveWidth, height = saveHeight, units = saveUnits,
        dpi = saveDpi, limitsize = TRUE)
    }
  }

  joined
}


#' First element of a column, list-column aware
#'
#' The daily-summary columns joined onto the archival records
#' (`WhichForageHours`, `Umidtime`, and friends) are list-columns holding one
#' vector per day, so `dplyr::first()` on them returns that whole vector, and the
#' original's `annotate()` calls relied on it doing so. This reproduces that:
#' a list-column gives its first vector, an ordinary column its first value.
#' Columns that are constant within a day, such as `dawn` or `DVM`, go through
#' here too; the per-event annotation columns use [hourVals()] and [diveVals()].
#'
#' @param x A column.
#'
#' @return The first element, unlisted one level for list-columns.
#' @keywords internal
firstOf <- function(x) {
  if (is.null(x) || !length(x)) return(NULL)
  if (is.list(x)) x[[1]] else x[1]
}


#' Foraging-hour vector for a day, cleaned of missing values
#'
#' Handles both shapes the foraging classifier has been written in. The original
#' `WhichForageHours*` columns are per-day list-columns of hours-of-day, so the
#' day's first element is the whole answer. [addForageDive()] instead flags every
#' row of a qualifying hour, so the hours are the distinct hours-of-day the flag
#' is `TRUE` in. `which()` drops `NA` hours, matching the original's
#' `dplyr::filter(Foragehour)`, which dropped them too.
#'
#' @param dd Data frame for one animal-day.
#' @param nm Column name, or `NULL`.
#' @param use Predicate testing whether `nm` is usable.
#' @param hours Integer vector of hour-of-day, one per row of `dd`, used only
#'   when `nm` names a row-level logical flag.
#'
#' @return Numeric vector of hours-of-day, possibly length zero. `NA`s are
#'   dropped, which the original left in place and let `ggplot2` discard with a
#'   "removed rows containing missing values" warning; the drawn result is the
#'   same.
#' @keywords internal
hourVals <- function(dd, nm, use, hours = NULL) {
  if (!use(nm)) return(numeric(0))
  x <- dd[[nm]]
  if (is.logical(x) && !is.null(hours)) return(sort(unique(hours[which(x)])))
  v <- suppressWarnings(as.numeric(firstOf(x)))
  v[!is.na(v)]
}


#' Rows that start a new U-dive within a day
#'
#' The original's `Umidtime` / `UdurMins` / `Umeandepth` were per-day
#' list-columns with one element per dive, which need no reduction. [addUDive()]
#' writes the same three values onto every row of a dive instead, so a day has to
#' be reduced to one row per dive before labelling, or the plot gets one label
#' per two-minute sample. A dive's rows are contiguous and carry a midpoint time
#' shared by no other dive, so a change in value is a change of dive.
#'
#' A dive that spans midnight has rows on both dates, and both would therefore be
#' labelled, whereas the original assigned each dive to the single date holding
#' its midpoint sample. The date that owns the dive is the one whose rows the
#' midpoint minute falls within, so dives failing that test are dropped. Testing
#' against the dive's own span rather than for an exact sample match keeps
#' hand-supplied midpoints, which need not land on a sample, from being discarded.
#'
#' @param x The `uMidtime` column for one animal-day.
#' @param times The `datetime` column for the same day, or `NULL` to skip the
#'   midnight test.
#' @param dayStart Midnight at the start of the day, as the annotations are
#'   positioned from.
#'
#' @return Integer vector of row positions, or `NULL` for a list-column, which is
#'   already one element per dive.
#' @keywords internal
diveIndex <- function(x, times = NULL, dayStart = NULL) {
  if (is.null(x) || is.list(x)) return(NULL)
  n <- length(x)
  if (!n) return(integer(0))
  start <- !is.na(x)
  if (n > 1L) start[-1L] <- start[-1L] & (is.na(x[-n]) | x[-n] != x[-1L])
  idx <- which(start)
  if (!length(idx) || is.null(times) || is.null(dayStart)) return(idx)
  mins <- as.numeric(difftime(times, dayStart, units = "mins"))
  own <- vapply(idx, function(i) {
    m <- suppressWarnings(range(mins[which(x == x[i])], na.rm = TRUE))
    isTRUE(x[i] >= m[1] && x[i] <= m[2])
  }, logical(1))
  idx[own]
}


#' One value per U-dive for a day
#'
#' @param x A U-dive column for one animal-day.
#' @param idx Row positions from [diveIndex()], or `NULL` for a list-column.
#'
#' @return The day's values, one per dive.
#' @keywords internal
diveVals <- function(x, idx) {
  if (is.null(x) || !length(x)) return(NULL)
  if (is.list(x) || is.null(idx)) return(firstOf(x))
  x[idx]
}


#' Place a legend inside the panel, across ggplot2 versions
#'
#' `legend.position = c(x, y)` was deprecated in ggplot2 3.5.0 in favour of
#' `legend.position = "inside"` plus `legend.position.inside`. The original was
#' written against the old spelling.
#'
#' @param pos Numeric length-2, position in npc units within the panel.
#'
#' @return A `ggplot2::theme()` object.
#' @keywords internal
legendInside <- function(pos) {
  if (utils::packageVersion("ggplot2") >= "3.5.0") {
    ggplot2::theme(legend.position = "inside", legend.position.inside = pos)
  } else {
    ggplot2::theme(legend.position = pos)
  }
}
