# diveplot

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24731722.svg)](https://doi.org/10.5281/zenodo.24731722)
ggPlot dive and other (temperature, light, location, etc.) data from electronic tags on marine species

Plot depth, internal and external temperature, light level, bathymetric depth at location, thermocline, animal position on map, animal residence/transit state, sunrise, sunset; and label various types of dive behaviour, adding depths for deep dives, depths and durations for U shaped dives, highlighting days of diel vertical migration (follows light to the mesopelagic). Provides one png image per ID (e.g. per tagged fish) per day.

![5199104_98504_NO99_W13D_1999-02-15](https://user-images.githubusercontent.com/4599748/232644091-2c004724-046a-45e0-854f-971a186bbf2f.png)

## Horizontal Elements

### Plotted on top panel

Internal temperature: from tag data.

External temperature: from tag data.

Excess temperature (internal minus external, smoothed).

### Plotted on bottom panel

Light level: from tag data

Location: provided or derived from tag data. Demarked as Transiting (open circle) or residing (closed circle) movement state: calculated from positional data. Plotted on full track of all animal's positions, on map background.

### Plotted on both panels

Depth: from tag data.

Ocean depth: from geoposition lookup against GEBCO bathymetry.

Thermocline depth: calculated from depth and temperature gradients from tag data.

## Vertical elements

### Plotted on top panel

Forage A dive behaviour: ~100m max, steep thermocline. Labelled per hour.

Forage B dive behaviour: ~300m max, thermocline to dive bottom. Labelled per hour.

Forage C dive behaviour: Bathymetrically limited. Labelled per hour.

General forage dive behaviour: energetic exploration of depths, derived from vertical velocity, from depth and time. Grey highlight for that hour; pertains to forage types A & B & General.

U-shaped dive behaviour: discrete dive lasting at least X minutes and past Ym depth. Depth and duration labelled at midpoint of dive.

Spike dive behaviour: animal dives before dawn and after dusk to crossreference apogee light angle against magnetic field to geolocate. Changes dawn and dusk lines from hatched to solid if present.

### Plotted on bottom panel

Dawn & dusk: lookup based on position and datetime. Bottom panel. Hatched by default, drawn solid when a spike dive was detected at that dawn or dusk.

Deep dive behaviour: any dive past 500m depth. Labelled at bottom of plot, at time of depth nadir. Solid if over 500m else hatched.

## Whole panel elements

Diel Vertical Migration day: animal follows the light level deep during the day, presumably to hunt in the mesopelagic. Whole image frame bordered with a red line.

# More example images

Forage B dive behaviour
![5199104_98504_NO99_W13D_1999-02-16](https://user-images.githubusercontent.com/4599748/232647067-d73ddf7d-babf-49cc-9b5e-dc52df0cb44e.png)
Forage C dive behaviour & resident movement state
![5120077_20P1125_NO20_P02D_2021-02-10](https://user-images.githubusercontent.com/4599748/232647508-cd893a69-92e9-46d1-9cc3-53d4981fc531.png)
DVM day

---

Everything below documents the machinery that produces the columns plotted
above. It began as a processing pipeline for Atlantic bluefin tuna (*Thunnus
thynnus*) archival and pop-up satellite tags, run at Stanford's Block Lab, and
most of this repository is that pipeline taken apart into functions you can use
on any species' tag data.

## The data

An implanted archival tag or an externally attached pop-up satellite tag logs
four channels, typically every two minutes for up to several years:

| Column | Channel | Units |
|---|---|---|
| `DateTimeUTCmin5` | timestamp | UTC minus five hours |
| `Depth.m.` | pressure, converted to depth | metres, positive down |
| `IntTemp.C.` | internal (visceral) body temperature | degrees C |
| `ExtTemp.C.` | external (ambient water) temperature | degrees C |
| `Lt` | light level | sensor units |

Position is not logged. It is estimated afterwards by a state-space model from
light-based geolocation and sea surface temperature, giving roughly one position
per day with error of order 1.1 degrees latitude and 1.4 degrees longitude.
Those daily positions are interpolated down onto the two-minutely record, and
everything spatial — bathymetry, chlorophyll, eddies, dissolved oxygen, distance
to shore — is then looked up at them.

Animals are identified by a `fishID` that encodes the deployment:

```
5102410_A0014_NO02_L0UD
  |       |     |    |
  |       |     |    +-- tag manufacturer  L Lotek, W Wildlife Computers, N NMT, P PAT
  |       |     |        tag type          1 archival, 2 pop-up satellite, 3 pop-up archival (recovered), 0 NA
  |       |     |        breeding stock    1 Gulf of Mexico, 2 neutral, 3 Mediterranean,
  |       |     |                          4 Bahamas / West Atlantic, 5 Slope Sea, U unknown
  |       |     |        clock adjustment  C clock-adjusted, D depth-and-clock-adjusted, P pop-up
  |       |     +------- tagging location, two letters, plus two-digit year
  |       +------------- PTT number
  +--------------------- TOPP id
```

Tagging locations, two letters each: Canada, Cartagena, Corsica, England,
France, Gulf, Hatteras, Ireland, Israel, Morocco, Nantucket, New England, North
Carolina, Spain, and WWF Mediterranean. Canada and Cartagena collide, which is a
known wart.

## The eight dive types

The classification scheme the `diveClassify*` scripts implement, referred to
throughout the code as BB8. How each is drawn is described under "Vertical
elements" above; this is what each one means and which function decides it.

1. **Transition / transit / travel.** Flat, low depth range, covering ground.
2. **Glide.**
3. **Oscillation A.** Bounce diving to around 100 m against a very steep
   thermocline.
4. **Oscillation B.** To around 300 m, from the thermocline down to the bottom
   of the dive profile.
5. **Oscillation C.** To the seafloor, feeding on demersal prey such as cod.
6. **Diel vertical migration.** Following the light down to the mesopelagic by
   day, shallow by night.
7. **Deep dive.** Any dive to 500 m or beyond.
8. **Spike dive.** A rapid, deep excursion at dawn or dusk.

Types 3, 4, and 5 are classified by `addForageDive()`, type 6 by `addDielStats()`
and `addDVM()`, type 7 by `addDeepDive()`, type 8 by `addSpikeDive()`, and type 1
is characterised by `addTransitMetrics()` and `addPathCluster()`. Type 2 was
never implemented.

---

## Repository layout

```
R/            the original pipeline scripts, as they ran at the Block Lab
standalone/   those scripts taken apart into reusable functions   <- start here
docs/         generated input matrix, dependency table, processing order
data/         AllDailies_ForageDive.Rds, a worked example dataset
build_tables.R regenerates docs/ from standalone/manifest.yml
```

### `standalone/` — the usable version

Each function takes a data frame containing only the columns it needs and
returns the same data frame with its outputs appended. No file paths, no
`readRDS`/`saveRDS`, no `setwd`, no global state. Every input column is an
argument defaulting to the Block Lab name, so data with different column names
needs no code changes, and every threshold is an argument defaulting to the
original value.

```r
for (f in list.files("standalone", pattern = "[.]R$", full.names = TRUE)) source(f)

rec   <- addVelocities(rec) |> addSolarTimes() |> addSpikeDive()
daily <- summariseDayNight(rec)
daily <- addDielStats(daily) |> addDVM() |> addDeepDive()
plots <- divePlot(rec)
```

See `standalone/README.md` for the full function list, the packages needed, the
bugs found in the originals, and what parts of the pipeline are not included.
See `standalone/SPEC.md` for the contract every function obeys.

### `docs/` — what needs what

`diveplot_script_matrix.xlsx` has five sheets: an **input matrix** of functions
against the columns they consume (`TRUE` where required, `optional` otherwise),
an **output matrix** of what each produces, a **dependency table**, the
**execution order**, and a legend. `dependency_table.md` is the same content in
markdown. Both are generated, so edit `standalone/manifest.yml` and re-run
`Rscript build_tables.R` rather than editing them by hand.

The execution order is worth reading before assuming the original sequence was
necessary. It was not: the pipeline ran as a chain of `.Rds` files because that
is how it was built up over time, and several steps that ran one after another
have no dependency on each other at all. The tables give two orderings, one
counting required inputs only (the minimum you must respect) and one counting
optional inputs too (the order for a fully populated result).

---

## The original pipeline

`R/` holds the scripts as they ran. Each is a function taking a `machine` path,
which `setwd()`s into a numbered folder, reads an `.Rds`, does its work,
incrementally merges the result against the previous run, writes the next `.Rds`,
detaches every attached package, and beeps. Roughly a tenth of each file is the
science; the rest is that plumbing. The full run order, with the folder each
stage wrote to, was:

| # | Script | Folder | Adds |
|---|---|---|---|
| 0 | `connectTOPP` | | database connection |
| 1 | `MolaFoldersExtractLoop` | `1_extracted` | `DateTimeUTCmin5`, `Depth.m.`, `Lt`, `IntTemp.C.`, `ExtTemp.C.` |
| 1.5 | `DeadSensor` | `2_cleaned` | `Date`, `ExcessTemp.C.`, `VertVelo` (m/min), `TempVelo` (degC/min), `Index` |
| 2 | `MolaExtractedLoadLoop` | `3_processed_track` | `lat`, `lon`, `age`, `FishLengthCm` |
| 5 | `DiveInterpolateLoop` | `4_latlonage_interpol` | interpolates `lat`, `lon`, `age` onto every row |
| 13 | `diveClassify8spike` | `5_dawnSpike` | `dawn`, `sunrise`, `sunset`, `dusk`, `daylength`, `isday`, `SpikeDives`, `DawnSpike`, `DuskSpike` |
| 7 | `ILDtableJoinLoop` | `6_GL_ILD_append` | `HourFloor`, `ild_depth_gl`, `ild_temp_gl`, `mean_sst_gl`, and the `*_gl` summary statistics |
| 10 | `DO2Append` | `7_DO2_append` | `DO2`, dissolved oxygen |
| 7.5 | `Daynightstats` | `8_Daynightstats` | **collapses to one row per fish-day**, then ~70 daily and day/night summary columns |
| 8 | `NAtlanticBathy` | | `OceanDepth` (m), `Shelf` (TRUE at 130 m or shallower) |
| 12.5 | `LunarAppend` | | `LunarPhase` (New, Waxing, Full, Waning) |
| 9 | `DistToShoreAppend` | | `DistanceToShoreKm` |
| 11 | `ChlAppend` | `8_Chl_append` | `ChlA` (mg m^-3, OCI algorithm) |
| 12 | `EddyAppend` | `9_eddy_append` | `speed_average` (cm/s), `speed_radius` (km), `track`, `cyclonicAmp`, `EdCentroidDist` (km) |
| 15 | `diveClassify1transit` | `12_TransitDive_append` | `li5day`, `StepLengthKm`, `StepLengthBL`, `TurnAngleRelDeg`, `TurnAngleAzimDeg`, `FishLengthCm` |
| 15b | `p7_analysis_suppl_BL` | `13_KMeansXY_append` | `kmeans2cluster`, `kmeansBinary` |
| 16 | `diveClassify7diel` | | `DeeperDay`, `DayDepthO`, `NightDepthU`, `MeanLtU`, `DayMinusNtLtU`, `DielDive`, `DVM` |
| 17 | `diveClassify9deep` | | `DeepDive` |
| 18 | `diveClassify345forage` | | `ForageHours`, `ForageDepth`, `WhichForageHours` A/B/C, `Umidtime`, `UdurMins`, `Umeandepth` |
| 19 | `HIF_SDA_process` | `12_HIFSDA` | specific dynamic action feeding events, `Sda*` per event and per day |
| 20 | `StockClassify` | | `Stock`, `AgeYears`, `MarineZone`, `TagLocation`, `spawn_location`, `spawner` |
| 21 | `StockClassifySS` | | `Stock`, re-assigned with the Slope Sea as a fourth stock |
| 22 | `SSHappend` | | `ssh_sla`, `ssh_adt` (metres) |
| 16c | `diveClassify2spawn` | `SpawningNow` | spawning criteria, `SpawnScore`, `SpawnDive` |
| | `TSplots`, `diveplot` | `X_PlotsMisc` | the figures |

The numbering is the pipeline's own and is not the run order; it accumulated as
steps were inserted, and `diveClassify2spawn` in particular is numbered 16 but
reads the output of step 21. The folder names, and the order of the rows above,
are the real sequence.

`ILD` is isothermal layer depth, the mixed layer above the thermocline. It is
computed by the MATLAB in `R/Lawson thermocline/`, which is included unchanged
for reference, and joined in as a lookup table.

`HIF` and `SDA` are the heat increment of feeding and specific dynamic action:
after a tuna eats, its visceral temperature rises above the resting baseline, so
a temperature excursion is a detectable feeding event. Step 19 detects those
events and summarises each one; the six `total_hif_area`-style columns that
`script_order.R` lists against it are not computed there at all, but come from a
separate Bayesian HIF and calorie product joined in from a CSV.

Not every original script is in this repository. The external-data append steps
and the extraction and track scripts live in Simon's Block Lab code dump
alongside `script_order.R`, which is the authoritative record of the run order
and of the units of every column. `standalone/README.md` lists exactly which
steps are and are not covered here.

## Data the pipeline consumes but does not produce

Several steps join in something computed elsewhere. Public products are
straightforward to re-obtain; the rest are collaborators' derived outputs, and
without them those columns cannot be regenerated from anything in this
repository.

**Public products**, each passed to its function as an argument: GEBCO
bathymetry, World Ocean Atlas monthly dissolved oxygen and temperature,
satellite chlorophyll-a from ERDDAP, the CMEMS DUACS sea-level product, and the
AVISO mesoscale eddy trajectory atlas.

**Derived products from collaborators or other models:**

| Product | Feeds | What it is |
|---|---|---|
| `HIF_all_joined.csv` | the six `total_hif_area`-style HIF columns | A JAGS Bayesian HIF-to-kcal model (`HIFdiffmodel.txt`) from B. Whitlock's `hif-pbft2` repository, built for Pacific bluefin. Not in this repo or the code dump. |
| ILD table (`tblfg_diving`) | `addILD()` | Isothermal layer depth, from the MATLAB in `R/Lawson thermocline/`. |
| SSM track (`abft_ssm_*.csv`) | `lat`, `lon` | Fitted state-space-model positions. Nothing here fits the SSM. |
| Block spawner ratings | `addStock()`'s `spawner`, `spawn_location` | Expert determinations by B. Block, as dated CSVs; at least two revisions circulated (2020-05-01 and 2020-08-25), so check which you have. |
| Slope Sea spawn candidates | `diveClassify2spawn` only | Carries an expert `Barb.evaluation` column. |
| Castleton spawner list | analysis scripts only | M. Castleton's independent spawner list. |
| `new SS ids.csv` | `SlopeSeaPlots.R` only | A Slope Sea `toppid` list with **no provenance comment**; author unknown. |
| TOPP Postgres tables | deployment metadata | `tblabft_deploy_rec_all` and friends. Optional arguments now. |

The standalone functions take every one of these as an argument, so nothing
reaches for a database or a hard-coded path.

## Provenance and references

The pipeline was written by Simon Dedman at the Block Lab, Stanford University.
Individual methods carry their own citations in the roxygen of the corresponding
`standalone/` function. The main ones:

- von Bertalanffy growth parameters for Atlantic bluefin: Restrepo VR et al.
  (2010) *Aquatic Living Resources* 23:335-342.
- Transit and residency thresholds: Horton TW et al. (2019) *ICES Journal of
  Marine Science*.
- Linearity index: Spencer SR, Cameron GN, Swihart RK (1990) *Ecology*
  71:1817-1822; Wells RJD et al. (2018) *Frontiers in Marine Science* 5:321.
- Path clustering: van Moorter B et al. (2010), supplementary code included as
  `R/p7_analysis_suppl_BL.r`.
- Bathymetry: GEBCO. Eddies: AVISO altimetry mesoscale eddy trajectory product.

## Licence

GPL-3. See `LICENSE`.
