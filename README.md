
# Multi-hazard mapping for six COP32 priority sites, Addis Ababa

R code, data, tables and maps for the SSGI / AAFDRMC concept note, plus flood, which the note excludes and which was added on request. Everything is in UTM zone 37N (EPSG:32637). Each site has a 1 km buffer and its own ID. Hazards are mapped one by one and never added into a single score.

## Run it
1. Install R 4.3 or newer. Open `addis_cop32_hazard.Rproj` in RStudio.
2. Run `source("run_all.R")`. Missing packages install themselves. The processed data are included, so nothing is downloaded and the run takes about 7 minutes. The flood model itself is skipped while `data/processed/flood_model.tif` exists. Deleting that file re-runs it: about 35 minutes on 2 cores, about 1 GB of memory, and a C++ compiler (Rtools on Windows, Xcode tools on macOS).
3. To refresh a dataset, delete its file in `data/processed/` and run again. The building file streams 1.6 GB.
4. To use official site boundaries, edit the polygons in `R/00_setup.R` and delete `data/processed/sites.gpkg` and `buildings.gpkg`.

5. To read the whole method, data and results in one document, knit `Addis_COP32_Hazards.Rmd`. Set `RUN <- TRUE` at the top of it to re-run the pipeline from inside the document.
6. `Addis_COP32_Hazard_Report.docx` is the editable report and `Addis_COP32_Hazard_Atlas.pdf` holds all maps. After a re-run, rebuild the report with `python3 report/make_docx.py` (needs python-docx and Pillow; run it twice if it says figure numbers changed) and the atlas with `python3 report/make_atlas.py` (needs pymupdf). Tables and map images update; sentences and contents page numbers do not, so check them by hand.

## Where each concept-note output is
| Concept note asks for | Map | Table | Script |
|---|---|---|---|
| Study area, site context x6 | 01, 21 | site_register | 02, 08 |
| Crash points and severity | 02 | crash_data_quality | 03 |
| Crash hotspots (areas, segments, junctions) | 03, 04, 06 | crash_spatial_statistics, top25_junction_hotspots | 03 |
| Crash hazard map (road network) | **05**, 08 | site_traffic | 03 |
| Congestion / access, separate from crashes | 09 | site_access | 04 |
| Inter-site routes, emergency access | 10, 11 | intersite_routes | 04 |
| Fire screening, exposed assets, resources | 12, 13 | site_fire, fire_screening_by_subcity, fire_weight_sensitivity | 05 |
| Surface heat, thermal comfort, shade gap | 14, 15, 16 | site_heat | 06 |
| NO2, PM2.5, monitor layout | 17, 18, 19 | site_air, air_monitor_november, proposed_air_monitors | 07 |
| Crowd and pedestrian exposure | 20 | | 08 |
| 5 x 5 matrices, multi-hazard summary | 22, 23 | risk_matrix_scores, risk_matrix_rules | 10 |
| One-page fact sheets x6 | 24 | | 10 |
| **Flood (added on request)**: hazard, depth, six sites | **25**, 26, 27 | site_flood, flood_city_exposure, flood_by_subcity | 09 |
| Flood: rain and season, checks | 28 | flood_design_rain, flood_rain_season, flood_model_runs, flood_check, flood_reported_places | 09 |
| **Data and methodology of every analysis** | **30** (overall), 31 traffic, 32 access, 33 fire, 34 heat, 35 air, 29 flood | report sections 2 to 10 | 11 |
| **City, sub-city and woreda boundaries** (weights 3 / 2 / 1, 11 sub-cities, 116 woredas) | **38** | admin_sources | 12 |
| **Urban storm water runoff** (share of the storm that runs off, volumes) | **41**, 42 | runoff_city, runoff_by_zone, site_runoff | 14 |
| **Flood vulnerability hotspots** (index and Getis-Ord Gi\*) | **39**, 40 | flood_vulnerability_woredas, flood_vulnerability_top_cells, site_flood_vulnerability, flood_vulnerability_check | 14 |
| **Hotels for COP32 guests, woreda boundaries** | **36**, 37 | hotels_clean, hotels_by_subcity, hotels_by_site, hotels_data_checks | 13 |
| **The whole process, step by step with explanation** | `Addis_COP32_Hazards.Rmd` | all | all |
| **Interactive map of all results** (`Addis_COP32_Interactive_Map.html`) | all layers | all site tables | 15, `web/template.html` |

## Your own data in this build
Your files drive the geometry; nothing is guessed on top of them.

| Your file | Used for | Effect |
|---|---|---|
| `6_LocationsP.shp` / `6_LOCATIONS.json` | the six COP32 outlines and the 1 km buffer cut from each | site areas 19.5, 5.8, 193, 71, 647 and 228 ha; AI University is drawn as ICT Park; every site table follows your outlines |
| `Addis_Ababa.shp` / `Addis_Ababa_cityP.json` | the city boundary | 433 km² |
| `AA_subcities.shp` / `AA_subcitiesP.json` | 11 sub-cities | one more than the open fallback, because Lemi Kura is separate in your file |
| `AA_Woreda_Boundary.shp` / `AA_Woreda_BoundaryP.json` | 116 woredas, codes W1-Wn | every woreda table, and the woreda lookup for each hotel |

The ArcGIS metadata says `Addis_Ababa` is in WGS 1984 UTM 37N and `AA_subcities` in **Adindan**
UTM 37N; the reader uses that, and `SHIFT_E` / `SHIFT_N` in `R/12_admin_boundaries.R` are there if a
level ever needs a datum nudge. Buffers are 1 km measured out from each site outline — set
`COP32_BUFFER_FROM="centroid"` for a 1 km circle around each centre instead.

The sidebar header carries the **AAFDRMC crest and the COP32 Ethiopia logo**, the commission's
name and a link to **www.addisfire.gov.et**; both logos are embedded in the HTML as data URIs, so the
file still works offline. Replace `web/logo_aafdrmc.png` or `web/logo_cop32.png` and re-run
`R/15_interactive_map.R` to change them. The Word report carries the same two logos on its cover.

## Interactive map
Download `Addis_COP32_Interactive_Map.html` and open it in any modern browser while online, or run `python3 web/serve.py` and open `http://localhost:8080`. File previewers that block internet access show only the offline maps.

- **Online base maps (12):** Google Satellite, Hybrid, Streets and Terrain; OpenStreetMap; OpenTopoMap; Esri Satellite, Hybrid, Topographic, Streets, Light grey and Dark grey. The page starts on Google Satellite when it can be reached.
- **Offline base maps (6):** Light, Dark, Streets, Satellite, Satellite + roads, Terrain. Built into the file from OpenStreetMap, a Sentinel-2 image of 29 October 2026 (10 m) and the Copernicus DEM.
- **Before publishing:** the Google layers use Google's public tile address without a key. Google's terms allow its tiles only through its official APIs, and the address can be blocked at any time. For a public or official website, get a Google Maps Platform key and use the Map Tiles API, or remove the Google layers (`ON` list in `web/template.html`). OpenStreetMap, OpenTopoMap and Esri also have usage terms for busy sites.

- **Administrative boundaries:** city, sub-city and woreda from your own layers, each with its own on/off switch, drawn with line weights **3, 2 and 1** in dark navy, blue and cyan (thin white casing on the first two only, so the woreda level stays legible). `R/12_admin_boundaries.R` reads the GeoJSON exports in `data/raw/boundary/`, then your shapefiles anywhere under the COP 32 folder, and only then open data.
- **Storm water and vulnerability:** runoff share and runoff depth for the 25-year storm, the flood vulnerability index, and the vulnerability hotspot hexagons that pass the Getis-Ord test. The site cards add runoff volume, deepest water and the vulnerability index for each buffer.
- **Finding things:** a search box finds any hotel or site by name and jumps to it, and **Reset view** and **Clear layers** buttons undo a mess quickly.
- **Hotels and boundaries:** 194 hotels for guests (purple, larger dot = more stars), each opening its name, star level, phone, email, website, sub-city, woreda, nearest site and straight-line distance. Filter by star level and sub-city. The 116 woreda boundaries can be switched on and off, and the woreda of any clicked point is named in the panel. The 1 km buffer and the site footprint each have their own on/off switch under **Sites**.

Re-run `R/13_hotels_woreda.R` after a change to the hotel list, and `R/15_interactive_map.R` after any change to the results. Shaded layers are resampled to the web map projection, so class edges can shift by about one cell.

## Methods in brief
The report gives a data table, a step-by-step method table with settings, and a short reliability note for each analysis.
- **Crash hotspots.** Kernel density (350 m) shows the pattern. Getis-Ord Gi* on 300 m hexagons, corrected for false discoveries, tests which clusters are statistically real.
- **Crash hazard map.** Each 200 m road cell gets an Empirical Bayes estimate: its own crash count blended with what a negative-binomial model expects for that road type, length, junction count and distance from the centre. This stops one odd point from dominating. Classes are fixed: under 1, 1-3, 3-8, 8-20 and over 20 crashes a year.
- **Access.** About 90,000 sampled trips are routed over OpenStreetMap roads. Pressure is modelled trips divided by assumed lanes. Independent approaches come from a minimum-cut test.
- **Fire.** Ignition/spread uses building cover, number of small structures, residents, and fuel/market/industry. Response difficulty uses distance to a main road and travel time. Weights are equal.
- **Heat.** Landsat surface temperature (18 November-season scenes, 2022-26) and UTCI (ERA5, November 2021-25) are reported separately.
- **Air.** Sentinel-5P NO2, satellite-derived PM2.5, and one reference monitor for ground truth.
- **Urban storm water runoff.** SCS curve number per 30 m cell from land cover, soil group and the built-over share of the cell, after the same drain abstraction as the flood model (8.6 / 1.8 mm/h, halved). Reported as the share of the storm that runs off, the runoff depth, and the volume for the city, every sub-city, every woreda and every site buffer.
- **Flood vulnerability hotspots.** Index = modelled 25-year depth (capped at 1.5 m) x residents and built share, at 100 m. Getis-Ord Gi* on the index over 300 m hexagons, false discovery rate controlled. A single-hazard product, never added to the risk scores.
- **Flood.** 5, 25 and 100-year storms (Gumbel fit to daily maxima 1980-2018) are run through a 2D flow model of the 1,458 km2 Akaki catchment (`R/flood2d.cpp`, 30 m grid). Runoff uses SCS curve numbers less half-blocked drain capacity. The set-up follows Carr et al. 2024. Full data and methodology: report section 8.

## Limits that affect decisions
1. **Site positions.** Medemer University of AI is **provisional**: no source publishes its campus location. Chaka's extent is digitised from imagery. Official boundaries are needed for all six.
2. **AAICC name.** One listing separates the "AICC" in Lemi Kura from an "AAICEC" exhibition centre. This work maps the Lemi Kura site beside CMC roundabout.
3. **Fire incidents.** No georeferenced fire record is openly available. Maps 12-13 are screening, not a record of fires. AAFDRMC incident logs should replace them. Hydrants are not in any open dataset either.
4. **Fire stations.** OpenStreetMap has 7. A 2025 study lists 10, including Bole and Lemi Kura. Modelled times for AAICC, the AI University, the stadium and Chaka are therefore upper limits.
5. **Crash data.** One Ethiopian year (2015 E.C., 11 Sept 2022 - 10 Sept 2023). 3,250 records share a coordinate with 20 or more others, so some junction peaks may be landmark geocoding, including ranks 1 and 2. Kirkos codes 79% of crashes "Slight" against 4% elsewhere, so severity work uses fatal + serious only. Lideta's times are on a 12-hour clock and are left out of the hourly chart.
6. **Data sufficiency (traffic).** Good enough for hotspots and ranking. Not enough for crash rates (no traffic counts), trends (one year) or causes. Roads near Chaka and the AI University may be newer than the crash year.
7. **Travel times are modelled**, anchored on one field study (Megenagna-CMC: 22.6 km/h midday, 10.6 km/h peak). They are not measured response times and exclude event closures.
8. **Weather and satellite air data are city-scale.** They cannot rank streets or venues. The satellite PM2.5 map is an annual mean and reads higher (25) than the monitor's November mean (17) at the same place.
9. **Risk scores are provisional.** Every rule is in `tables/risk_matrix_rules.csv`. In 500 random re-weightings, a median of 86% of the highest fire class stayed there; in the worst 5% of cases, 56% or less stayed.
10. No delegate numbers are assigned to sites.
11. **Flood map is a guide to where to inspect, not proof of safety.** It shows flooding within 300 m of 9 of 18 reported places (50%) against 38% of random main-road points, which could be chance (p = 0.42). It has no street drains, surveyed channels, walls or bridge decks. Rain outside the city was cut to 70% after a first run gave river peaks above published ones, so those peaks are not an independent test (see `rp25_uniform` in `flood_model_runs.csv`).
12. **The hotel file has lost its Amharic.** The file was saved in a non-Ethiopic character set, so every Amharic character is now "?". Hotel names are in Latin script and are unaffected, but the owner, place name and sub-city columns cannot be read. Sub-city and woreda are therefore taken from the woreda boundary file, and 39 hotels whose star level was written in Amharic are marked "not readable". The woreda number given in the file agrees with the boundary file for 140 of the 186 hotels that give one. A copy saved as CSV UTF-8 would restore all of this.
13. **The runoff and vulnerability layers are screening tools.** Runoff rests on one drain assumption (half of the drains blocked) and on a curve number that would change with a surveyed drain inventory. The vulnerability index weights people and buildings equally and caps depth, so it ranks places for inspection; it is not a probability and not an insured loss. The hotspot test uses the normal approximation to Gi*; in 400 checked hexagons the permutation test agreed with the decision in 95% of cases.
14. **Hotel distances are straight-line** from the site centre, not driving distances, and the list carries no room or bed counts, so it cannot show how many guests a hotel can take. 12 entries look like duplicates (same name within 150 m) and are flagged, not merged. One hotel (Ediyo Hotel) has no coordinates.
15. **Flood is a June-September hazard.** Its risk score does not describe the COP32 dates in November.

## What to request next
AAFDRMC flood-prone location list with coordinates; drain and culvert records; fire logs with locations, all station and hydrant positions; police crash files for two or more further years; traffic counts or probe speeds; official site boundaries and gates; on-site heat and PM2.5 readings in November; **the hotel list again as CSV UTF-8 with rooms, beds, hall capacity and confirmed star grades**.

## Data sources
| Data | Source and date | Licence | File in `data/processed` |
|---|---|---|---|
| Crashes | Supplied by user; 22,741 records | Owner's terms | crashes_clean.gpkg |
| Hotels for guests | Supplied by user; 195 rows, 194 with coordinates | Owner's terms | hotels.gpkg |
| City, sub-city and woreda boundaries | Your own `Addis_Ababa`, `AA_subcities` and `AA_Woreda_Boundary` layers (ArcGIS export, WGS84); otherwise OpenStreetMap and HDX | your own / ODbL / public domain | admin.gpkg |
| Woreda boundaries, 116 units, fallback | Addis Ababa City Administration, published through HDX (data.humdata.org/dataset/ethiopia-addis-ababa-subcities-and-woredas), from the Ministry of Agriculture geoserver | Public domain (CC0) | woredas.gpkg |
| Roads, facilities, boundaries, water, light rail | OpenStreetMap, Dec 2026 | ODbL | roads, facilities, boundaries, water .gpkg |
| Buildings | Google Open Buildings v3 (confidence 0.664 or more) | CC BY 4.0 / ODbL | buildings.gpkg (site buffers), buildings_100m.tif (city) |
| Population | WorldPop 2025, 100 m | CC BY 4.0 | pop2025_100m.tif |
| Surface temperature | Landsat 8/9 C2 L2, USGS, via Planetary Computer | Public domain | lst_nov_median.tif, landsat_scenes.csv |
| Land cover; NDVI | ESA WorldCover 2021; Sentinel-2, 29 Oct 2026 | CC BY 4.0; Copernicus | worldcover10.tif, ndvi20.tif |
| Elevation | Copernicus DEM GLO-30 | Copernicus | dem30.tif |
| Weather | ERA5 via Open-Meteo, Nov 2021-25 | CC BY 4.0 | era5_nov.csv |
| NO2 | Sentinel-5P OFFL, Nov 2022-25 | Copernicus | no2_nov.tif |
| PM2.5 surface | ACAG V6.GL.02.02, 2022 | CC BY 4.0 | pm25_2022.tif |
| PM2.5 monitor | OpenAQ 9714 (US diplomatic post) | See OpenAQ | openaq_9714_pm25.csv |
| Ground height (flood) | FABDEM V1-2, University of Bristol, 30 m | **CC BY-NC-SA 4.0, non-commercial**; also applies to the flood layers made from it | fabdem30.tif, flood_*.tif |
| Soil texture | ISRIC SoilGrids 2.0 | CC BY 4.0 | soil_texture250.tif |
| Land cover, whole catchment | ESA WorldCover 2021 | CC BY 4.0 | worldcover30_catchment.tif |
| Yearly highest daily rain | Agza 2026, Hydrology 14(1), Table 2 | CC BY 4.0 | in `R/09_flood.R` |
| Daily rain gauge | NOAA GHCN-Daily, Addis Ababa Bole | Public domain | rain_gauge_bole.csv |
| Fire hot spots | VIIRS, NASA FIRMS, 2022-25 | Open | viirs_fires.csv |

## Repository and GitHub
The folder is a git repository with a first commit and `.gitignore` that keeps the heavy build outputs out of version control:

```
git remote add origin https://github.com/<your-account>/addis-cop32-hazard.git
git branch -M main
git push -u origin main
```

Two commits are usually enough: the first for the code, R Markdown, tables and documentation (what is committed now), and a second if you decide to publish the maps, the HTML map, the Word report and the atlas. To include them, delete the `*.pdf`, `*.docx`, `*.html` and `maps/*.png` lines from `.gitignore` and commit again; each file is under GitHub's 100 MB limit, but the 191 MB `.zip` is not, so keep it out. `NOTICE.md` lists the attribution that must travel with any published map, and the non-commercial restriction that FABDEM puts on every flood and runoff layer. `LICENSE` is MIT for the code only.

Published figures used: Sileshi (2019), Addis Ababa University, etd.aau.edu.et/items/b4ce9855-f5c0-4984-b5f9-e475782e1cb5 (speeds); Scientific Reports 15, s41598-025-96776-z (fire stations); Addis Fortune, Oct 2024 (Merkato Shema Tera fire).

