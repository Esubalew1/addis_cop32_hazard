# =============================================================================
# 11_method_diagrams.R  -  one data -> method -> result diagram per analysis, plus the overall method
# The settings quoted here are those in scripts 03 to 10. Change both together.
# =============================================================================
source("R/00_setup.R")
COL <- c(data = "#E8EEF5", method = "#CFE3D4", result = "#FBE6CF", base = "#E9E3F1")
bx <- function(x, y, w, h, l, f, s = 3.5, hj = 0) list(annotate("rect", xmin = x, xmax = x + w, ymin = y - h / 2, ymax = y + h / 2, fill = f, colour = "grey55", linewidth = .4),
  annotate("text", x = if (hj == 0) x + .12 else x + w / 2, y = y, label = l, hjust = hj, size = s, lineheight = 1))
ar <- function(x0, x1, y0, y1 = y0) annotate("segment", x = x0, xend = x1, y = y0, yend = y1, arrow = grid::arrow(length = grid::unit(.18, "cm"), type = "closed"), colour = "grey35")
finish <- function(P, t, file, h) save_map(P + theme_void() + labs(title = t) + theme(plot.title = element_text(face = "bold", size = 16, margin = margin(0, 0, 8, 0)), plot.margin = margin(12, 12, 12, 12), plot.background = element_rect(fill = "white", colour = NA)), file, 9.5, h)
heads <- function(y, x, l) annotate("text", x = x, y = y, label = l, hjust = 0, fontface = "bold", size = 5)
flow <- function(t, file, d, m, r) { n <- length(m); stopifnot(length(d) == n, length(r) == n); P <- ggplot() + coord_cartesian(xlim = c(0, 13), ylim = c(.4, n + .9), expand = FALSE) + heads(n + .68, c(0, 4.2, 9.7), c("Data", "Method", "Result"))
  for (k in 1:n) { y <- n + 1 - k; P <- P + bx(0, y, 3.8, .72, d[k], COL["data"]) + bx(4.2, y, 5.1, .72, paste0(k, "  ", m[k]), COL["method"]) + bx(9.7, y, 3.3, .72, r[k], COL["result"]) + ar(3.8, 4.2, y) + ar(9.3, 9.7, y) }
  finish(P, t, file, .9 + .74 * n) }

flow("How the traffic accident maps were made", "31_traffic_method.png",
 c("Police crash file, 22,741 records", "Clean crash points", "Crash points and main roads\n(OpenStreetMap)", "Crash counts, road type and length,\njunctions, distance from centre", "Crash points and road junctions", "Six sites with 1 km buffers"),
 c("Clean and check\nEthiopian calendar, coordinates, types, severity", "Density surface\nGaussian kernel, 350 m, on 50 m cells", "Hotspot test\nGetis-Ord Gi* on 300 m hexagons, corrected", "Road hazard model\nNegative binomial with Empirical Bayes, 200 m cells", "Junction ranking\nCrashes within 75 m; doubtful points flagged", "Site summary\nCounts and hazard inside each buffer"),
 c("Traffic accident map (02)\ncrash_data_quality.csv", "Density maps (03)", "Hotspot maps (04)\ncrash_spatial_statistics.csv", "Traffic hazard map (05)", "Top 25 junctions (06)", "Six-site map (08)\nsite_traffic.csv"))
flow("How the access maps were made", "32_access_method.png",
 c("Roads and one-way streets\n(OpenStreetMap); field-measured speeds", "Residents (WorldPop)\nRoof area (Google Open Buildings)", "Modelled trips and assumed lanes", "Main roads around each site", "Six sites and Bole Airport", "Mapped fire stations and hospitals\n(OpenStreetMap)"),
 c("Road network\nTravel time from road class, daytime and peak", "Sample trips\n300 origins to 300 destinations, fastest route", "Traffic pressure\nTrips divided by lanes, ranked by road length", "Independent approaches\nMinimum cut from the site to 3 km out", "Routes between sites\nFastest route and one alternative", "Emergency travel time\nFastest time on a 100 m grid"),
 c("Network used in steps 2 to 6", "Trips on every road", "Bottleneck map (09)", "site_access.csv", "Route map (10)\nintersite_routes.csv", "Emergency access map (11)"))
flow("How the fire maps were made", "33_fire_method.png",
 c("Buildings (Google Open Buildings)", "Roof cover, building count, residents,\nfuel, markets, industry", "Main roads; modelled fire engine\ntime at peak (from Access)", "Two indexes", "500 random sets of weights", "Building outlines, schools, clinics, fuel"),
 c("Built-up grid\n100 m cells with 2 or more buildings", "Ignition and spread index\nFour indicators scaled 0 to 1, equal weights", "Response difficulty index\nTwo indicators scaled 0 to 1, equal weights", "Rank the built-up city into fifths\nThe two indexes stay separate", "Sensitivity test\nHow stable is the highest fifth?", "Site summary\nExposed buildings and assets in each buffer"),
 c("Area assessed", "Left side of map 12", "Right side of map 12", "Fire screening map (12)\nfire_screening_by_subcity.csv", "fire_weight_sensitivity.csv", "Six-site map (13)\nsite_fire.csv"))
flow("How the heat maps were made", "34_heat_method.png",
 c("18 Landsat scenes, 2022 to 2026,\nlate October to early December", "Median surface temperature", "Tree cover (WorldCover)\nGreenness (Sentinel-2)", "Hourly weather, November 2021 to 2025\n(ERA5); ground height", "Felt temperature by hour", "Six sites with 1 km buffers"),
 c("Surface temperature\nClouds and shadows removed, then the median", "Difference from the city median", "Shade gap\nBuilt-up, few trees, and hotter than the median", "Felt temperature (UTCI)\nSun and shade, adjusted for site height", "Heat stress hours\nOver 26 \u00b0C moderate, over 32 \u00b0C strong, 10:00-16:00", "Site summary"),
 c("Surface temperature layer", "Surface heat map (14, left)", "Shade gap map (14, right)", "Hourly comfort chart (15)", "Share of hours in heat stress", "Six-site map (16)\nsite_heat.csv"))
flow("How the air quality maps were made", "35_air_method.png",
 c("Sentinel-5P NO2, November 2022 to 2025", "Satellite-derived PM2.5, 2022", "US diplomatic post monitor (OpenAQ)", "Modelled traffic (from Access)", "Near-road indicator\nDaytime November wind (ERA5)"),
 c("NO2 mean\nGood-quality readings only, averaged", "PM2.5 context\n1 km annual map, city window", "Measured November PM2.5\nDaily means against the WHO guideline of 15", "Near-road indicator\nTraffic load spread up to 300 m from the road", "Monitor layout\nOne roadside and one upwind background position"),
 c("NO2 map (17, left)", "PM2.5 map (17, right)", "Monitor chart (18)\nair_monitor_november.csv", "Six-site map (19)", "Proposed positions (19)\nproposed_air_monitors.csv"))
flow("How the flood maps were made", "29_flood_method.png",
 c("Yearly highest daily rain, 1980 to 2018\n(Observatory gauge)", "Land cover (WorldCover)\nSoil texture (SoilGrids)", "Ground height (FABDEM)\nRivers (OpenStreetMap)", "Results of steps 1 to 3", "Buildings, residents, main roads", "News reports of 18 flooded places"),
 c("Design storm\nGumbel fit for 5, 25, 100 years; 6-hour storm", "Runoff\nSCS curve number, less half-blocked drains", "Terrain\nCatchment traced, culverts opened, channels cut", "2D flow over the Akaki catchment\nShallow water equations, 1,458 km\u00b2, 30 m grid", "Exposure\nWhat stands in 0.2 m or more of water", "Check\nReported places against random road points"),
 c("Rain and season chart (28)\nflood_design_rain.csv", "Net rain per surface type", "Bed level for the model", "Hazard and depth maps (25, 26)\nflood_model_runs.csv", "Six-site map (27)\nsite_flood.csv", "flood_check.csv"))

# ---- Overall method ------------------------------------------------------------------------
nm <- c("Traffic accidents", "Access", "Fire", "Heat", "Air quality", "Flood")
dt <- c("Police crash file, road map", "Road map, residents, buildings,\nfield-measured speeds", "Buildings, residents, fuel, markets,\nroads", "Landsat, land cover, hourly weather", "Sentinel-5P, PM2.5 map,\none reference monitor", "Rain records, ground height,\nland cover, soil")
mt <- c("Density, Gi* hotspot test,\nEmpirical Bayes hazard model", "Modelled trips on the road network,\nminimum cut, fastest routes", "Two screening indexes on a\n100 m grid", "Surface temperature, shade gap,\nfelt temperature (UTCI)", "Averages, WHO comparison,\nnear-road indicator", "Design storms in a 2D flow model")
rt <- c("Maps 02 to 08", "Maps 09 to 11", "Maps 12 and 13", "Maps 14 to 16", "Maps 17 to 19", "Maps 25 to 28")
P <- ggplot() + coord_cartesian(xlim = c(0, 13), ylim = c(-1.7, 8.4), expand = FALSE) + bx(0, 7.85, 13, .8, "Common base: six sites, each with a 1 km buffer, one metric map projection (UTM 37N), one area for all layers", COL["base"], 4, .5) + heads(6.95, c(0, 2.3, 6.2, 10.7), c("Analysis", "Data", "Method", "Result"))
for (k in 1:6) { y <- 7 - k + .2; P <- P + bx(0, y, 1.95, .8, nm[k], "white", 3.6) + bx(2.3, y, 3.55, .8, dt[k], COL["data"]) + bx(6.2, y, 4.15, .8, mt[k], COL["method"]) + bx(10.7, y, 2.3, .8, rt[k], COL["result"]) + ar(1.95, 2.3, y) + ar(5.85, 6.2, y) + ar(10.35, 10.7, y) }
P <- P + ar(6.5, 6.5, .8, .42) + bx(0, 0, 13, .8, "Risk matrix: each hazard scored 1 to 5 for likelihood and for consequence at each site. Hazards are never added together", COL["base"], 4, .5) + ar(6.5, 6.5, -.4, -.72) + bx(0, -1.15, 13, .8, "Six site fact sheets and first actions, for validation by AAFDRMC", COL["base"], 4, .5)
finish(P, "How the whole assessment was made", "30_overall_method.png", 7.6)
