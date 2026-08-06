#' Assign spawning stock, marine area, marine zone, and spawning status
#'
#' Standalone extraction of the core machinery of `R/StockClassify.R` (step 20)
#' and `R/StockClassifySS.R` (step 21). Overlays each animal-day position with a
#' set of named marine-area polygons, labels the day with the area it fell in,
#' labels the animal with the spawning stock those areas imply, cuts the rest of
#' the ocean into broad longitudinal foraging and mixing zones, and flags known
#' spawners and their spawning days.
#'
#' All the pipeline scaffolding (machine paths, `setwd`, `readRDS`/`saveRDS`,
#' the `con` Postgres connection, exploratory `ggplot` chunks, per-fish case
#' notes, and an unrelated one-off `MeanDepth24h` patch) has been stripped: this
#' takes a data frame in and returns the same data frame with the new columns
#' appended. Everything the original pulled from the database is now an
#' argument.
#'
#' @param df Data frame, one row per animal-day (the original's usage) or one
#'   row per high-frequency record. Row order and row count are unchanged.
#' @param fishID Character, name of the deployment identifier column. The
#'   animal identifier used for every per-animal rule and for every join to the
#'   external tables is the first `idChars` characters of this (the TOPP id),
#'   unless `animalID` is given. `TagLocation` and `seriesname` are also decoded
#'   from this string. Default `"fishID"`.
#' @param date Character, name of the date column (`Date`, `POSIXct`, or
#'   anything [as.Date()] accepts). Default `"Date"`.
#' @param lat Character, name of the latitude column, decimal degrees. Default
#'   `"lat"`.
#' @param lon Character, name of the longitude column, decimal degrees, same
#'   convention as `areas`. Default `"lon"`.
#' @param age Character, name of the fractional-age column in years, floored to
#'   give `AgeYears`. Pass `NULL` to skip `AgeYears`. Default `"age"`.
#' @param animalID Character, name of an existing animal identifier column to
#'   use instead of decoding `fishID`. When `NULL` (default) the identifier is
#'   `substr(fishID, 1, idChars)` and is called `toppid` in the external tables.
#' @param idChars Integer, number of leading characters of `fishID` that make up
#'   the animal identifier. Default `7` (the 7-digit TOPP id).
#' @param areas Marine-area polygons: either an `sf` object with one row (or
#'   many) per area and a character column named by `areaName`, or a named list
#'   of `sf` objects, one per area. See `@section External data required:`.
#'   Pass `NULL` to skip everything spatial (`MarineArea`, `MarineZone`, and the
#'   area-derived part of `Stock`). Default `NULL`.
#' @param areaName Character, the column of `areas` holding the area name, used
#'   only when `areas` is a single `sf` object. Default `"area"`.
#' @param marineAreas Character vector of area names that populate
#'   `MarineArea`, in increasing order of precedence: a position inside two of
#'   them takes the last. Default `c("GOM", "Med", "SS")`.
#' @param stockAreas Character vector of area names that confer a stock on any
#'   animal ever present in them, in increasing order of precedence: an animal
#'   seen in two takes the last. Default `c("GOM", "Med")`, i.e. an animal that
#'   entered both the Gulf of Mexico and the Mediterranean is called Med.
#' @param zoneAreas Character vector of area names that override `MarineZone`
#'   with their own name, in increasing order of precedence. Default
#'   `c("GOM", "Med", "GSL")`; the Gulf of St Lawrence is a zone only, and is
#'   deliberately absent from `marineAreas`.
#' @param forageLat Numeric, latitude at or above which a position outside the
#'   spawning grounds is in a northern foraging zone rather than a mixing zone.
#'   Default `39.3` (39 degrees 18 minutes N).
#' @param lonWest Numeric length 2, inclusive longitude bounds of the western
#'   zones. Default `c(-100, -45)`.
#' @param lonEast Numeric length 2, inclusive longitude bounds of the eastern
#'   zones. Default `c(-45, 40)`.
#' @param zoneLabels Character length 4, the labels for the western foraging,
#'   eastern foraging, western mixing, and eastern mixing zones, in that order.
#'   Default `c("ForageW", "ForageE", "MixingW", "MixingE")`.
#' @param deployPoints Optional data frame of tagging, recovery, and pop-up
#'   positions, long format, one row per position, columns `toppid` (or
#'   `animalID`), `lon`, and `lat`. An animal with no area-derived stock but
#'   with any of these positions inside a `stockAreas` polygon takes that stock.
#'   Default `NULL`.
#' @param deployAreas Polygons to test `deployPoints` against, same forms as
#'   `areas`. `NULL` (default) reuses `areas`. The original deliberately used a
#'   different Mediterranean polygon here; see `@details`.
#' @param deployMeta Optional data frame of deployment metadata, columns
#'   `toppid` (or `animalID`) and `seriesname`. Where present it takes
#'   precedence over the `seriesname` decoded from `fishID`. Default `NULL`.
#' @param tagLocations Named character vector mapping the two-letter tagging
#'   location code embedded in `fishID` to a location name. Defaults to the
#'   fifteen Blocklab ABFT tagging locations. See `@details` for the one
#'   irreducible ambiguity.
#' @param yearPivot Integer, two-digit years at or above this become 19xx,
#'   below it 20xx, when rebuilding `seriesname` from `fishID`. Default `50`.
#' @param spawnRecords Optional data frame of curated spawning records, one row
#'   per animal per spawning period, columns `toppid` (or `animalID`),
#'   `spawn_location`, and either `spawn_from` and `spawn_to` (`Date`) or
#'   `spawn_dates` (character, parsed with `periodSep`, `dateSep`, and
#'   `dateFormat`). Every animal listed is a spawner. Default `NULL`.
#' @param periodSep Character regular expression separating multiple spawning
#'   periods within one `spawn_dates` string. Default `"\\s*,\\s*"`.
#' @param dateSep Character regular expression separating the start and end of
#'   one period. Default `"\\s*(-|to)\\s*"`; see `@details`.
#' @param dateFormat Character, [strptime()] format of the dates inside
#'   `spawn_dates`. Default `"%m/%d/%Y"`.
#' @param manualStock Optional named character vector of stock overrides,
#'   names are animal identifiers, values are stock labels or `NA` to clear.
#'   Applied after all automatic rules and before the Slope Sea step. This is
#'   where the original's hard-coded expert reclassifications belong; they are
#'   reproduced in the examples. Default `NULL`.
#' @param slopeSea Logical. `TRUE` (default) additionally applies step 21:
#'   animals that spawned in the Slope Sea are relabelled `slopeSeaLabel`,
#'   remaining `NA`s become `unknownStock`, and `Stock` is returned as a factor
#'   with levels `stockLevels`. `FALSE` stops at the end of step 20, leaving
#'   `Stock` a character vector with `NA` for unclassified animals.
#' @param slopeSeaLabel Character, the stock label given to animals whose
#'   `spawn_location` is this value. Default `"SS"`.
#' @param unknownStock Character, label for animals with no stock. Default
#'   `"UNK"`.
#' @param stockLevels Character vector, factor levels for `Stock` when
#'   `slopeSea = TRUE`. Default `c("GOM", "SS", "Med", "UNK")`, the original's
#'   deliberate west-to-east ordering.
#' @param crs Numeric or character CRS of `lat`/`lon` and of any polygon lacking
#'   one. Default `4326` (WGS84). Polygons in another CRS are transformed.
#' @param legacyMarineAreaThisYear Logical. See "Corrected behaviour" in
#'   `@details`. Default `FALSE` (fixed).
#' @param legacySpawnerNA Logical. See "Corrected behaviour" in `@details`.
#'   Default `FALSE` (fixed).
#'
#' @return `df` with up to eleven extra columns:
#'   \describe{
#'     \item{`AgeYears`}{Integer-valued numeric, `floor(age)`.}
#'     \item{`Month`, `Year`}{Integer, calendar month and year of `date`.}
#'     \item{`MarineArea`}{Character, which of `marineAreas` that day's position
#'       fell in, else `NA`.}
#'     \item{`MarineAreaThisYear`}{Logical, `TRUE` if the animal was in a
#'       stock-defining area at some point that calendar year, else `NA`. Never
#'       `FALSE`, as in the original.}
#'     \item{`MarineZone`}{Character, one of `zoneLabels`, or an area name from
#'       `zoneAreas`, else `NA`.}
#'     \item{`Stock`}{Character, or a factor when `slopeSea = TRUE`. Constant
#'       within an animal.}
#'     \item{`TagLocation`}{Character, where the animal was tagged, spaces
#'       replaced by underscores. Constant within an animal.}
#'     \item{`seriesname`}{Character, tagging location and four-digit year, e.g.
#'       `"North Carolina 2002"`. Constant within an animal.}
#'     \item{`spawn_location`}{Character, where that animal spawned on that
#'       date.}
#'     \item{`spawner`}{Logical, whether that animal is a known spawner.
#'       Constant within an animal.}
#'   }
#'   Columns whose inputs were not supplied are not created.
#'
#' @section Required input columns:
#' `date`; `fishID` unless `animalID` is given; `lat` and `lon` when `areas` is
#' given; `age` unless `NULL`.
#'
#' @section Produced columns:
#' `AgeYears`, `Month`, `Year`, `MarineArea`, `MarineAreaThisYear`,
#' `MarineZone`, `Stock`, `TagLocation`, `seriesname`, `spawn_location`,
#' `spawner`.
#'
#' @section External data required:
#' \strong{`areas`} — polygons of the named marine areas, in any CRS. The
#' original read four separate GeoPackages, all IHO sea areas clipped to the
#' region of interest:
#' \itemize{
#'   \item `GOM` — Gulf of Mexico, `GOM/GOMMap/GOM.GPKG`.
#'   \item `Med` — Mediterranean, `Med/MedMap/med_past_tarifa.GPKG`, the IHO
#'     Mediterranean with its western qualifying line moved east to 5.61 W so
#'     that a fish must pass Tarifa to count.
#'   \item `SS` — Slope Sea, `SlopeSea/SlopeSeaMap/slopesea.GPKG`.
#'   \item `GSL` — Gulf of St Lawrence, `Maps/GulfOfStLawrence/GulfOfStLawrence.gpkg`.
#' }
#' IHO Sea Areas are at <https://www.marineregions.org/downloads.php>. Any
#' comparable polygon set works; the area names are yours to choose, and the
#' `marineAreas` / `stockAreas` / `zoneAreas` arguments say what each is for.
#'
#' \strong{`deployPoints`, `deployMeta`} — the original queried the TOPP
#' Postgres database for these. `deployPoints` is the union of the recovery and
#' pop-up positions in `tblfgarchivalrecovery` (`rlatdd`, `rlondd`),
#' `tblfgsatrecovery` (`rlatdd`, `rlondd`, `actpoplat`, `actpoplon`), and
#' `tblabft_deploy_rec_all` (the same four), stacked long and renamed to
#' `lon`/`lat`. `deployMeta` is `toppid` and `seriesname` from
#' `tblabft_deploy_rec_all`. Both are optional: `seriesname` and `TagLocation`
#' are otherwise decoded from `fishID`, and without `deployPoints` an animal is
#' assigned a stock only from its own track.
#'
#' \strong{`spawnRecords`} — expert spawning determinations. The original used
#' `tblfgprocessingstatus` (`fgdkey`, `spawn_location`, `spawn_dates`,
#' `spawn_behavior`) filtered to `spawn_behavior == 1`, plus a Slope Sea
#' spreadsheet filtered to a non-zero `Spawning Behavior Rating`
#' (`2020.08.25_slope_fish_archdata_2020 Classic Spawning Behavior Exhibited.csv`,
#' expert determinations by B. Block; an earlier revision dated 2020-05-01 also
#' circulated, so check which one you have). That spreadsheet is not in this
#' repository and cannot be regenerated from it. Those filters,
#' and any reshaping of one-row-per-animal-with-three-period-columns into one
#' row per period, are the caller's job; see the examples.
#'
#' @details Runs on the daily frame after the day and night summaries, the
#'   track, and age exist. Nothing here depends on depth, so it can equally be
#'   run on high-frequency records, at the cost of one point-in-polygon test per
#'   record.
#'
#'   \strong{Order of the rules.} Exactly the original's, because most of them
#'   overwrite their predecessors: `MarineArea` from the polygons, `Stock` from
#'   presence in `stockAreas`, `MarineAreaThisYear`, the four longitudinal zones
#'   then the `zoneAreas` overrides, `Stock` again from `deployPoints` for
#'   animals still unclassified, `TagLocation` and `seriesname`, spawning,
#'   `manualStock`, and finally the Slope Sea relabelling and `UNK` fill.
#'
#'   \strong{Zone boundaries.} The two longitude windows share the -45 edge and
#'   both are inclusive, and the mixing zones are assigned only where no
#'   foraging zone was, so exactly on -45 a northern position is `ForageE` while
#'   a southern one is `MixingW`. Preserved as-is. A position with a missing
#'   latitude but a valid longitude is never in a foraging zone and therefore
#'   always lands in a mixing zone; also preserved.
#'
#'   \strong{Two Mediterranean polygons.} The original tested tracks against
#'   `med_past_tarifa.GPKG` but tested recovery and pop-up positions against the
#'   unmodified `med.GPKG`, so a tag that popped up west of Tarifa could still
#'   confer the Med stock. `deployAreas` reproduces that if you want it, and
#'   defaults to reusing `areas` if you do not.
#'
#'   \strong{`TagLocation` and `seriesname` from `fishID`.} `fishID` is
#'   `toppid_ptt_seriesname_tagcodes`, e.g. `5102410_A0014_NO02_L0UD`, where the
#'   third field is a two-letter tagging location code plus a two-digit year.
#'   The database `seriesname` is that location spelled out plus a four-digit
#'   year (`"North Carolina 2002"`), and the database `TagLocation` was
#'   `seriesname` with the year stripped and spaces replaced by underscores.
#'   Both are therefore reconstructible from `fishID` alone, which is what this
#'   does when `deployMeta` is absent. One collision is irreducible: Canada and
#'   Cartagena share the code `CA`, and the default `tagLocations` resolves it
#'   to Canada. Supply `deployMeta`, or override that one element, if the
#'   distinction matters. Codes not in `tagLocations` (the original's `XX`, for
#'   tags absent from the deployment table) give `NA`.
#'
#'   \strong{Spawning.} Every animal in `spawnRecords` gets `spawner = TRUE` for
#'   all of its rows. `spawn_location` is written only on the dates of that
#'   animal's spawning periods; a record with no usable dates instead writes its
#'   location to every row of that animal, which is how the original handled
#'   determinations of location `"unknown"`. Records are applied in the order
#'   given, so a later dated record overwrites an earlier undated one.
#'
#'   \strong{Slope Sea.} Step 21 was a separate script only because it was
#'   written a year later; its entire content is six lines that overwrite the
#'   `Stock` column this function has just built, using the `spawn_location`
#'   this function has just built. It is therefore an argument, `slopeSea`, and
#'   not a second function. Note that presence in the Slope Sea does not confer
#'   the stock: only spawning there does, which is why `SS` is in `marineAreas`
#'   but not in `stockAreas`. With `areas = NULL` an existing `Stock` column is
#'   carried forward rather than rebuilt, and with `spawnRecords = NULL` an
#'   existing `spawn_location` column is read rather than rebuilt, so
#'   `addStock(df, areas = NULL, age = NULL, slopeSea = TRUE)` reproduces step
#'   21 alone on an already classified frame.
#'
#'   \strong{Corrected behaviour.}
#'
#'   \emph{`legacyMarineAreaThisYear`.} `MarineAreaThisYear` is documented as
#'   "was in the marine area this year", but the original built it by taking the
#'   distinct animal-year pairs of every row where `Stock` was `"GOM"` or
#'   `"Med"`. `Stock` is constant within an animal, so that is every year of
#'   every stocked animal and the column simply restated `!is.na(Stock)`. The
#'   default here takes the distinct animal-year pairs of rows where
#'   \emph{`MarineArea`} is a stock area, which is what the name and the
#'   original's own comment describe. `TRUE` restores the old column.
#'
#'   \emph{`legacySpawnerNA`.} `spawner` is documented as `TRUE`/`FALSE` but the
#'   original only ever wrote `TRUE`, leaving every non-spawner `NA` and making
#'   `spawner == FALSE` empty and `!spawner` useless. The default fills `FALSE`
#'   for animals not in `spawnRecords`. `TRUE` restores the `NA`s. This only
#'   applies when `spawnRecords` is supplied; `spawnRecords = NULL` cannot
#'   distinguish a non-spawner from an unknown.
#'
#'   \emph{Row duplication.} The original attached `MarineArea` with a
#'   `left_join` on animal and date against the row-bound GOM, Med, and SS
#'   subsets, which silently duplicates a row whose position is in two areas.
#'   The three shipped polygons are disjoint so it never fired, but this
#'   function assigns per row by the `marineAreas` precedence instead, and
#'   cannot change the row count. There is no legacy argument: returning the
#'   input rows unchanged is the whole contract.
#'
#'   \emph{Identifier types.} The original coerced the animal identifier to
#'   integer before the recovery join and noted in its own comments that this
#'   "fails, omits certain toppids". Identifiers are compared as character
#'   throughout here.
#'
#'   \emph{Date parsing.} The original split spawning periods on a literal
#'   `" - "` and flagged in a `TODO` that records written `"DATE to DATE"`, and
#'   the Slope Sea spreadsheet's unspaced `"DATE-DATE"`, were therefore not
#'   parsed. The default `dateSep` regular expression accepts all three. Pass
#'   `dateSep = " - "` for the literal original behaviour.
#'
#'   \strong{Not extracted.} The original's per-fish expert reclassifications
#'   (five animals added to or removed from GOM and Med, two promoted to SS)
#'   are data, not machinery, and move to `manualStock`; the values are in the
#'   examples. The original also wrote a `processingSpawners.csv` audit file,
#'   patched `MeanDepth24h` for one fish with a dead depth sensor (that belongs
#'   in [flagDeadSensor()]), and derived `DataType` from the last character of
#'   `fishID`, which is a tag-provenance label rather than a stock label and is
#'   left out.
#'
#' @examples
#' \dontrun{
#' d <- "/path/to/Blocklab Monterey/Data/"
#' areas <- list(
#'   GOM = sf::read_sf(paste0(d, "GOM/GOMMap/GOM.GPKG")),
#'   Med = sf::read_sf(paste0(d, "Med/MedMap/med_past_tarifa.GPKG")),
#'   SS  = sf::read_sf(paste0(d, "SlopeSea/SlopeSeaMap/slopesea.GPKG")),
#'   GSL = sf::read_sf(paste0(d, "Maps/GulfOfStLawrence/GulfOfStLawrence.gpkg")))
#'
#' # recovery and pop-up positions, stacked long (formerly three database tables)
#' deployPoints <- rbind(
#'   data.frame(toppid = rec$toppid,    lon = rec$rlondd,    lat = rec$rlatdd),
#'   data.frame(toppid = deploy$toppid, lon = deploy$rlondd, lat = deploy$rlatdd),
#'   data.frame(toppid = deploy$toppid, lon = deploy$actpoplon, lat = deploy$actpoplat))
#' deployPoints <- deployPoints[stats::complete.cases(deployPoints), ]
#'
#' # curated spawning determinations (formerly tblfgprocessingstatus)
#' spawnRecords <- data.frame(
#'   toppid         = substr(proc$fgdkey, 1, 7),
#'   spawn_location = ifelse(proc$spawn_location == "unknown", NA,
#'                           proc$spawn_location),
#'   spawn_dates    = proc$spawn_dates,
#'   stringsAsFactors = FALSE)[proc$spawn_behavior == 1, ]
#'
#' daily <- addStock(daily,
#'                   areas        = areas,
#'                   deployPoints = deployPoints,
#'                   spawnRecords = spawnRecords,
#'                   manualStock  = c("5108023" = "GOM",   # 7 points in the GOM
#'                                    "5110073" = "GOM",   # premature release
#'                                    "5111050" = "GOM",   # recaptured in Cuba
#'                                    "5104497" = NA,      # reclassified by BB & CR
#'                                    "5111023" = NA,      # reclassified by BB & CR
#'                                    "5103539" = NA,      # popped in the SOG IHO area
#'                                    "5100127" = "SS",    # in the SS, no spawn record
#'                                    "5103489" = "SS"))   # dubious spawner
#' table(daily$Stock, daily$MarineZone, useNA = "ifany")
#'
#' # step 21 alone, on a frame that already has spawn_location
#' daily <- addStock(daily, areas = NULL, age = NULL, slopeSea = TRUE)
#' }
#'
#' @seealso `R/StockClassify.R` and `R/StockClassifySS.R` for the original
#'   pipeline versions, and `R/StockMapQuery.R` for the polygon preparation;
#'   [flagDeadSensor()] for the sensor patch removed from the end of the
#'   original.
#' @export
addStock <- function(df,
                     fishID = "fishID",
                     date = "Date",
                     lat = "lat",
                     lon = "lon",
                     age = "age",
                     animalID = NULL,
                     idChars = 7L,
                     areas = NULL,
                     areaName = "area",
                     marineAreas = c("GOM", "Med", "SS"),
                     stockAreas = c("GOM", "Med"),
                     zoneAreas = c("GOM", "Med", "GSL"),
                     forageLat = 39.3,
                     lonWest = c(-100, -45),
                     lonEast = c(-45, 40),
                     zoneLabels = c("ForageW", "ForageE", "MixingW", "MixingE"),
                     deployPoints = NULL,
                     deployAreas = NULL,
                     deployMeta = NULL,
                     tagLocations = c(CA = "Canada", CO = "Corsica",
                                      EN = "England", FR = "France",
                                      GU = "Gulf", HA = "Hatteras",
                                      IR = "Ireland", IS = "Israel",
                                      MO = "Morocco", "NA" = "Nantucket",
                                      NE = "New_England", NO = "North_Carolina",
                                      SP = "Spain", WW = "WWF_Mediterranean"),
                     yearPivot = 50L,
                     spawnRecords = NULL,
                     periodSep = "\\s*,\\s*",
                     dateSep = "\\s*(-|to)\\s*",
                     dateFormat = "%m/%d/%Y",
                     manualStock = NULL,
                     slopeSea = TRUE,
                     slopeSeaLabel = "SS",
                     unknownStock = "UNK",
                     stockLevels = c("GOM", "SS", "Med", "UNK"),
                     crs = 4326,
                     legacyMarineAreaThisYear = FALSE,
                     legacySpawnerNA = FALSE) {

  fnName <- "addStock"
  checkCols(df, list(date = date,
                     fishID = if (is.null(animalID)) fishID else NULL,
                     animalID = animalID,
                     age = age,
                     latitude = if (is.null(areas)) NULL else lat,
                     longitude = if (is.null(areas)) NULL else lon), fnName)
  if (!is.null(areas) || !is.null(deployPoints)) needPkgs("sf", fnName)

  outCols <- c(if (!is.null(age)) "AgeYears", "Month", "Year",
               if (!is.null(areas)) c("MarineArea", "MarineAreaThisYear", "MarineZone"),
               "Stock",
               if (!is.null(fishID) && fishID %in% names(df)) c("TagLocation", "seriesname"),
               if (!is.null(spawnRecords)) c("spawn_location", "spawner"))
  warnOverwrite(df, outCols, fnName)

  # work on a plain data.frame: `x[rows] <- value` on a data.table column is a
  # different animal. Class is restored on the way out.
  original <- df
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  n <- nrow(df)

  # the animal identifier, and the name it goes by in the external tables
  idName <- if (is.null(animalID)) "toppid" else animalID
  ids <- if (is.null(animalID)) {
    substr(as.character(df[[fishID]]), 1L, idChars)
  } else {
    as.character(df[[animalID]])
  }

  dates <- df[[date]]
  if (!inherits(dates, "Date")) dates <- as.Date(dates)

  if (!is.null(age)) df[["AgeYears"]] <- floor(as.numeric(df[[age]]))
  df[["Month"]] <- as.integer(format(dates, "%m"))
  df[["Year"]]  <- as.integer(format(dates, "%Y"))


  # Marine area by spatial overlap ####
  areaList <- asAreaList(areas, areaName, fnName)
  memb <- list()   # one logical vector per area: is this row's position inside it?

  x <- if (is.null(areas)) rep(NA_real_, n) else as.numeric(df[[lon]])
  y <- if (is.null(areas)) rep(NA_real_, n) else as.numeric(df[[lat]])
  y[!is.na(y) & (y > 90 | y < -90)] <- NA_real_   # impossible values, fixed upstream one day

  if (!is.null(areaList)) {
    ok <- which(!is.na(x) & !is.na(y))
    pts <- sf::st_as_sf(data.frame(lon = x[ok], lat = y[ok]),
                        coords = c("lon", "lat"), crs = crs)
    for (nm in unique(c(marineAreas, stockAreas, zoneAreas))) {
      if (is.null(areaList[[nm]])) {
        warning(fnName, ": no polygon named '", nm, "' in `areas`; skipped.", call. = FALSE)
        next
      }
      hit <- rep(FALSE, n)
      hit[ok] <- inPolygon(pts, areaList[[nm]])
      memb[[nm]] <- hit
    }
  }

  marineArea <- rep(NA_character_, n)
  for (nm in marineAreas) if (!is.null(memb[[nm]])) marineArea[memb[[nm]]] <- nm

  # presence in an area, taken from MarineArea where that column defines it, so
  # that the marineAreas precedence carries through to the stock and the zone
  presentIn <- function(nm) {
    if (is.null(memb[[nm]])) return(NULL)
    if (nm %in% marineAreas) !is.na(marineArea) & marineArea == nm else memb[[nm]]
  }


  # Stock: ever present in a stock-defining area ####
  # with no polygons there is nothing to derive it from, so an existing column is
  # carried forward: that is step 21 running on an already classified frame
  stock <- if (is.null(areaList) && "Stock" %in% names(df)) {
    as.character(df[["Stock"]])
  } else {
    rep(NA_character_, n)
  }
  for (nm in stockAreas) {
    hit <- presentIn(nm)
    if (is.null(hit)) next
    fish <- unique(ids[hit])
    stock[!is.na(ids) & ids %in% fish[!is.na(fish)]] <- nm   # later areas win
  }


  # Was the animal in a stock-defining area this calendar year? ####
  marineAreaThisYear <- rep(NA, n)
  if (!is.null(areaList)) {
    if (legacyMarineAreaThisYear) {
      # the original keyed on Stock, which is constant within an animal, so this
      # is simply "the animal has a stock"; see Corrected behaviour
      marineAreaThisYear[!is.na(stock)] <- TRUE
    } else {
      key <- paste(ids, df[["Year"]])
      inThisYear <- !is.na(marineArea) & marineArea %in% stockAreas
      marineAreaThisYear[key %in% unique(key[inThisYear])] <- TRUE
    }
  }


  # Marine zone: six regions, Emil 2020-06-04, plus the GSL ####
  marineZone <- rep(NA_character_, n)
  # which() throughout: a comparison against a missing coordinate never assigns
  marineZone[which(y >= forageLat & x >= lonWest[1] & x <= lonWest[2])] <- zoneLabels[1]
  marineZone[which(y >= forageLat & x >= lonEast[1] & x <= lonEast[2])] <- zoneLabels[2]
  marineZone[which(is.na(marineZone) & x >= lonWest[1] & x <= lonWest[2])] <- zoneLabels[3]
  marineZone[which(is.na(marineZone) & x >= lonEast[1] & x <= lonEast[2])] <- zoneLabels[4]
  for (nm in zoneAreas) {
    hit <- presentIn(nm)
    if (!is.null(hit)) marineZone[hit] <- nm
  }


  # Stock by recovery or pop-up position, for animals still unclassified ####
  if (!is.null(deployPoints) && length(stockAreas)) {
    dp <- as.data.frame(deployPoints, stringsAsFactors = FALSE)
    checkCols(dp, c(animal = idName, longitude = "lon", latitude = "lat"),
              paste0(fnName, " (`deployPoints`)"))
    dpAreas <- if (is.null(deployAreas)) areaList else asAreaList(deployAreas, areaName, fnName)
    dpOK <- which(!is.na(dp[["lon"]]) & !is.na(dp[["lat"]]) & !is.na(dp[[idName]]))
    if (length(dpOK) && !is.null(dpAreas)) {
      dpIds <- as.character(dp[[idName]])[dpOK]
      dpPts <- sf::st_as_sf(data.frame(lon = as.numeric(dp[["lon"]])[dpOK],
                                       lat = as.numeric(dp[["lat"]])[dpOK]),
                            coords = c("lon", "lat"), crs = crs)
      # the set of already-classified animals is fixed before the loop, as in the
      # original, so a recovery in a later stock area still overrides an earlier one
      classified <- unique(ids[!is.na(stock)])
      for (nm in stockAreas) {
        if (is.null(dpAreas[[nm]])) next
        newIds <- setdiff(unique(dpIds[inPolygon(dpPts, dpAreas[[nm]])]), classified)
        stock[!is.na(ids) & ids %in% newIds] <- nm
      }
    }
  }


  # Tagging location and series name ####
  if (!is.null(fishID) && fishID %in% names(df)) {
    series <- rep(NA_character_, n)
    if (!is.null(deployMeta)) {
      dm <- as.data.frame(deployMeta, stringsAsFactors = FALSE)
      checkCols(dm, c(animal = idName, seriesname = "seriesname"),
                paste0(fnName, " (`deployMeta`)"))
      dm <- dm[!duplicated(as.character(dm[[idName]])), ]   # double-tagged fish repeat
      series <- as.character(dm[["seriesname"]])[match(ids, as.character(dm[[idName]]))]
    }
    # fill whatever the metadata did not cover from the fishID string itself
    gap <- is.na(series)
    if (any(gap)) series[gap] <- seriesFromFishID(as.character(df[[fishID]])[gap],
                                                  tagLocations, yearPivot)
    df[["TagLocation"]] <- gsub(" ", "_", substr(series, 1L, nchar(series) - 5L))
    df[["seriesname"]]  <- series
  }


  # Spawning ####
  spawnLoc <- rep(NA_character_, n)
  spawner  <- rep(NA, n)
  if (!is.null(spawnRecords)) {
    sr <- as.data.frame(spawnRecords, stringsAsFactors = FALSE)
    checkCols(sr, c(animal = idName), paste0(fnName, " (`spawnRecords`)"))
    srIds <- as.character(sr[[idName]])
    spawner[!is.na(ids) & ids %in% unique(srIds[!is.na(srIds)])] <- TRUE
    if (!legacySpawnerNA) spawner[is.na(spawner)] <- FALSE

    periods <- expandSpawnPeriods(sr, idName, periodSep, dateSep, dateFormat)
    # undated determinations apply to every row of that animal, dated ones only
    # to the days they name, and dated ones are applied second so they win
    for (i in seq_len(nrow(periods$undated))) {
      spawnLoc[!is.na(ids) & ids == periods$undated$id[i]] <- periods$undated$loc[i]
    }
    if (nrow(periods$dated)) {
      m <- match(paste(ids, dates), paste(periods$dated$id, periods$dated$Date))
      m[is.na(ids) | is.na(dates)] <- NA_integer_
      spawnLoc[!is.na(m)] <- periods$dated$loc[m[!is.na(m)]]
    }
    df[["spawn_location"]] <- spawnLoc
    df[["spawner"]] <- spawner
  } else if ("spawn_location" %in% names(df)) {
    # step 21 on an already classified frame
    spawnLoc <- as.character(df[["spawn_location"]])
  }


  # Expert overrides ####
  if (!is.null(manualStock)) {
    who <- names(manualStock)
    if (is.null(who)) stop(fnName, ": `manualStock` must be a named vector, ",
                           "names being animal identifiers.")
    for (i in seq_along(manualStock)) {
      stock[!is.na(ids) & ids == who[i]] <- as.character(manualStock[[i]])
    }
  }


  # Slope Sea, and the unknown fill: R/StockClassifySS.R ####
  if (slopeSea) {
    ssFish <- unique(ids[!is.na(spawnLoc) & spawnLoc == slopeSeaLabel])
    stock[!is.na(ids) & ids %in% ssFish[!is.na(ssFish)]] <- slopeSeaLabel
    stock[is.na(stock)] <- unknownStock
    lost <- setdiff(unique(stock), stockLevels)
    if (length(lost)) {
      warning(fnName, ": stock label(s) not in `stockLevels`, set to NA: ",
              paste(lost, collapse = ", "), ".", call. = FALSE)
    }
    stock <- factor(stock, levels = stockLevels)
  }
  df[["Stock"]] <- stock

  if (!is.null(areaList)) {
    df[["MarineArea"]] <- marineArea
    df[["MarineAreaThisYear"]] <- marineAreaThisYear
    df[["MarineZone"]] <- marineZone
  }

  matchClass(df, original)
}


#' Coerce a polygon argument to a named list of `sf` objects
#'
#' @param areas An `sf` object with an area-name column, a named list of `sf`
#'   objects, or `NULL`.
#' @param areaName Character, the name column, used only for the `sf` case.
#' @param fnName Character, name of the calling function.
#'
#' @return A named list of `sf` objects, or `NULL`.
#' @keywords internal
asAreaList <- function(areas, areaName = "area", fnName = "function") {
  if (is.null(areas)) return(NULL)
  if (inherits(areas, "sf")) {
    if (!areaName %in% names(areas)) {
      stop(fnName, ": `areas` is a single sf object but has no column '", areaName,
           "' naming each area. Columns present: ",
           paste(names(areas), collapse = ", "))
    }
    return(split(areas, as.character(areas[[areaName]])))
  }
  if (is.list(areas)) {
    if (is.null(names(areas)) || any(!nzchar(names(areas)))) {
      stop(fnName, ": `areas` given as a list must be named, one name per area.")
    }
    return(areas)
  }
  stop(fnName, ": `areas` must be an sf object or a named list of sf objects.")
}


#' Which points fall inside a polygon set
#'
#' The vectorised equivalent of the original's `points[polygon, ]` sf subset.
#'
#' @param pts `sf` point geometry.
#' @param poly `sf` object, one or more polygons.
#'
#' @return Logical vector, one element per point.
#' @keywords internal
inPolygon <- function(pts, poly) {
  if (!is.na(sf::st_crs(poly)) && sf::st_crs(poly) != sf::st_crs(pts)) {
    poly <- sf::st_transform(poly, sf::st_crs(pts))
  }
  lengths(sf::st_intersects(pts, sf::st_geometry(poly))) > 0
}


#' Expand spawning records into one row per animal per spawning day
#'
#' @param sr Data frame of spawning records.
#' @param idName Character, name of the animal identifier column in `sr`.
#' @param periodSep,dateSep Character regular expressions splitting a
#'   `spawn_dates` string into periods, and a period into start and end.
#' @param dateFormat Character, [strptime()] format of the dates.
#'
#' @return A list of two data frames: `dated`, with columns `id`, `loc`, and
#'   `Date`, one row per spawning day, and `undated`, with columns `id` and
#'   `loc`, for records that named no usable date.
#' @keywords internal
expandSpawnPeriods <- function(sr, idName, periodSep = "\\s*,\\s*",
                               dateSep = "\\s*(-|to)\\s*",
                               dateFormat = "%m/%d/%Y") {

  ids <- as.character(sr[[idName]])
  loc <- if ("spawn_location" %in% names(sr)) as.character(sr[["spawn_location"]]) else
    rep(NA_character_, nrow(sr))
  from <- if ("spawn_from" %in% names(sr)) as.Date(sr[["spawn_from"]]) else
    rep(as.Date(NA), nrow(sr))
  to <- if ("spawn_to" %in% names(sr)) as.Date(sr[["spawn_to"]]) else
    rep(as.Date(NA), nrow(sr))
  txt <- if ("spawn_dates" %in% names(sr)) as.character(sr[["spawn_dates"]]) else
    rep(NA_character_, nrow(sr))

  dated <- list()
  undatedId <- character(0)
  undatedLoc <- character(0)

  for (i in seq_len(nrow(sr))) {

    spans <- list()
    if (!is.na(from[i])) {
      spans[[1]] <- range(c(from[i], if (is.na(to[i])) from[i] else to[i]))
    } else if (!is.na(txt[i]) && nzchar(trimws(txt[i]))) {
      for (period in strsplit(txt[i], periodSep)[[1]]) {
        parts <- trimws(strsplit(period, dateSep)[[1]])
        d <- as.Date(parts[nzchar(parts)], format = dateFormat)
        d <- d[!is.na(d)]
        if (!length(d)) next
        # a lone date is a single spawning day
        spans[[length(spans) + 1L]] <- c(min(d), max(d))
      }
    }

    if (!length(spans)) {
      undatedId <- c(undatedId, ids[i])
      undatedLoc <- c(undatedLoc, loc[i])
      next
    }
    for (span in spans) {
      dated[[length(dated) + 1L]] <-
        data.frame(id = ids[i], loc = loc[i],
                   Date = seq(span[1], span[2], by = "1 day"),
                   stringsAsFactors = FALSE)
    }
  }

  list(dated = if (length(dated)) unique(do.call(rbind, dated)) else
         data.frame(id = character(0), loc = character(0),
                    Date = as.Date(character(0)), stringsAsFactors = FALSE),
       undated = data.frame(id = undatedId, loc = undatedLoc,
                            stringsAsFactors = FALSE))
}


#' Rebuild the deployment series name from a fishID string
#'
#' `fishID` is `toppid_ptt_seriesname_tagcodes`, e.g. `5102410_A0014_NO02_L0UD`,
#' whose third field is a two-letter tagging location code plus a two-digit
#' year. The database `seriesname` it was built from is the location spelled
#' out plus the four-digit year, e.g. `"North Carolina 2002"`.
#'
#' @param fishID Character vector of deployment identifiers.
#' @param tagLocations Named character vector, two-letter code to location name,
#'   underscores standing in for spaces.
#' @param yearPivot Integer, two-digit years at or above this are 19xx.
#'
#' @return Character vector of series names, `NA` where the code is unknown or
#'   the identifier does not parse.
#' @keywords internal
seriesFromFishID <- function(fishID, tagLocations, yearPivot = 50L) {
  field <- vapply(strsplit(fishID, "_", fixed = TRUE),
                  function(z) if (length(z) >= 3L) z[3] else NA_character_,
                  character(1))
  loc <- unname(tagLocations[match(substr(field, 1L, 2L), names(tagLocations))])
  yy <- suppressWarnings(as.integer(substr(field, 3L, 4L)))
  yyyy <- ifelse(yy >= yearPivot, 1900L + yy, 2000L + yy)
  ifelse(is.na(loc) | is.na(yyyy), NA_character_,
         paste(gsub("_", " ", loc), yyyy))
}
