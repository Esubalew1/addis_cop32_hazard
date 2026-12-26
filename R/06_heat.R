# =============================================================================
# 06_heat.R  -  land-surface temperature (LST), thermal comfort (UTCI), shade gap
# LST is the temperature of roofs and ground from Landsat. It is NOT air temperature.
# UTCI is what a person feels, from ERA5 weather. The two are reported separately.
# =============================================================================
source("R/00_setup.R")
rd <- function(f, ...) st_read(file.path(PRO, f), quiet = TRUE, ...) |> st_transform(CRS_M)
city <- rd("boundaries.gpkg") |> filter(admin_level == "4", name == "Addis Ababa"); bb <- city_box()
major <- rd("roads.gpkg") |> filter(grepl("motorway|trunk|primary|secondary|tertiary", highway))
lst <- rast(file.path(PRO, "lst_nov_median.tif")); n <- rast(file.path(PRO, "lst_nov_count.tif")); sc <- read.csv(file.path(PRO, "landsat_scenes.csv"))
wc <- rast(file.path(PRO, "worldcover10.tif")); ndvi <- rast(file.path(PRO, "ndvi20.tif")); dem <- rast(file.path(PRO, "dem30.tif"))
med <- global(mask(lst, vect(city)), median, na.rm = TRUE)[1, 1]; anom <- lst - med; names(anom) <- "lst_minus_city_median"
writeRaster(anom, file.path(PRO, "lst_anomaly.tif"), overwrite = TRUE)
# Tree cover, 10 m, as a share of each 100 m cell; shade gap = built, hot, few trees
tm <- rast(ext(bb[1], bb[3], bb[2], bb[4]), res = 100, crs = "EPSG:32637")
sh <- function(v) project((wc == v) * 1, tm, "average"); tree <- sh(10); built <- sh(50)
an1 <- project(anom, tm, "average"); nd1 <- project(ndvi, tm, "average"); pop <- rast(file.path(PRO, "pop2025_100m.tif")); pop <- project(pop / cellSize(pop, unit = "ha"), tm, "bilinear")
gap <- ifel(built < .2, 0, ifel(tree < .10 & nd1 < .3 & an1 > 0, 3, ifel(tree < .10 & nd1 < .3, 2, 1)))      # 3 = few trees AND hotter than the city median
G <- c(tree, built, nd1, an1, gap); names(G) <- c("tree_share","built_share","ndvi","lst_anomaly","shade_gap_class"); writeRaster(G, file.path(PRO, "shade_gap_100m.tif"), overwrite = TRUE)

acol <- c("Over 3 cooler"="#2166AC","1 to 3 cooler"="#92C5DE","Within 1"="#F7F7F7","1 to 3 hotter"="#F4A582","Over 3 hotter"="#B2182B"); abr <- c(-99, -3, -1, 1, 3, 99)
da <- rdf(mask(anom, vect(city)), 5e5); da$c <- cut(da$v, abr, labels = names(acol))
frame <- list(geom_sf(data = major, colour = alpha("grey20", .35), linewidth = .2), geom_sf(data = city, fill = NA, colour = "grey30", linewidth = .5))
p1 <- ggplot() + geom_raster(data = da, aes(x, y, fill = c)) + scale_fill_manual(values = acol, name = "Surface temp. against\ncity median, deg C", drop = FALSE) + frame + site_layer(2.8) + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.85, .17)) +
  labs(title = "Surface heat, November mornings", subtitle = sprintf("Median of %d Landsat scenes, 2022-26, about 10:40 local time. City median %.1f deg C", nrow(sc), med))
gcol <- c("Has trees or greenery"="#A6DBA0","Few trees, not hotter"="#FEE08B","Few trees and hotter"="#D73027"); dg <- rdf(mask(gap, vect(city)), 1e6) |> filter(v > 0); dg$c <- factor(names(gcol)[dg$v], names(gcol))
p2 <- ggplot() + geom_sf(data = city, fill = "white", colour = NA) + geom_raster(data = dg, aes(x, y, fill = c)) + scale_fill_manual(values = gcol, name = "Built-up cells (100 m)") + frame + site_layer(2.8) + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.84, .15)) +
  labs(title = "Shade and green gap", subtitle = "Few trees: under 10% tree cover and NDVI under 0.3. White: mostly unbuilt")
CP <- "Landsat 8/9 Collection 2 Level 2 (USGS), ESA WorldCover 2021, Sentinel-2 NDVI 29 Oct 2026, OpenStreetMap."
save_map((p1 | p2) + plot_annotation(title = "Heat map: surface temperature and shade", subtitle = "Surface temperature is not air temperature. Dry bare fields can be hotter than dense blocks after the rains", caption = CP, theme = theme_map(13)), "14_heat_surface_and_shade.png", 15, 8.6)

# ---- UTCI at each site, sun and shade -------------------------------------------
# ERA5 cell sits at 2327 m; air temperature moved to site elevation at -6.5 C per km.
# Radiant load on a person: SolarCal method (ASHRAE 55 App. C), ground albedo 0.25.
e <- read.csv(file.path(PRO, "era5_nov.csv")); tt <- as.POSIXct(e$time, format = "%Y-%m-%dT%H:%M", tz = "Africa/Nairobi"); e$hour <- as.integer(format(tt, "%H"))
u <- as.POSIXlt(tt - 1800, tz = "UTC"); J <- u$yday + 1; hr <- u$hour + u$min / 60; dec <- 23.45 * sin(2 * pi * (284 + J) / 365) * pi / 180; B <- 2 * pi * (J - 81) / 364
eot <- (9.87 * sin(2 * B) - 7.53 * cos(B) - 1.5 * sin(B)) / 60; ha <- (hr + 38.78 / 15 + eot - 12) * 15 * pi / 180; la <- 9 * pi / 180
alt <- pmax(0, asin(sin(la) * sin(dec) + cos(la) * cos(dec) * cos(ha)) * 180 / pi)                          # ERA5 radiation is the mean of the past hour, so mid-hour sun
fp <- approx(c(0, 15, 30, 45, 60, 75, 90), c(.25, .25, .24, .21, .17, .12, .08), alt)$y                     # projected area of a standing person, mean of all bearings
mrt <- function(ta, svf, sun) { erf <- (.5 * .725 * svf * (e$diffuse_radiation + .25 * e$shortwave_radiation) + .725 * fp * sun * e$direct_normal_irradiance) * .7 / .95; ta + erf / (6.012 * .725) }
# comf::calcUTCI() refuses radiant temperatures over 40 C, although the UTCI polynomial is valid to air + 70 C,
# so the polynomial is called directly. Check: 25 C air, 27 C radiant, 1 m/s, 50% humidity must give 25.2.
stopifnot(abs(comf:::utciApprox(25, 27, 1, 50) - 25.2) < .1)
zs <- extract(dem, vect(st_transform(site_pts, 4326)))[, 2]; ut <- NULL
for (i in 1:6) { ta <- e$temperature_2m - 6.5 * (zs[i] - e$grid_elev) / 1000; va <- pmax(.5, e$wind_speed_10m)
  for (k in c("Full sun","Shade")) { tr <- if (k == "Full sun") mrt(ta, 1, 1) else mrt(ta, .4, 0)
    ut <- rbind(ut, data.frame(code = sites$code[i], cond = k, hour = e$hour, time = e$time, ta = ta, rh = e$relative_humidity_2m, wind = va, mrt = tr, utci = comf:::utciApprox(ta, tr, va, e$relative_humidity_2m))) } }
write.csv(ut |> mutate(across(where(is.numeric), \(x) round(x, 1))), file.path(PRO, "utci_november_hourly.csv"), row.names = FALSE)
q <- ut |> group_by(code, cond, hour) |> summarise(med = median(utci), lo = quantile(utci, .05), hi = quantile(utci, .95)) |> mutate(code = factor(site_label[code], site_label))
band <- data.frame(lo = c(0, 9, 26, 32), hi = c(9, 26, 32, 38), lab = c("Slight cold stress","No thermal stress","Moderate heat stress","Strong heat stress"), f = c("#D1E5F0","#E8F5E9","#FDDBC7","#F4A582"))
p3 <- ggplot(q) + lapply(1:4, \(k) annotate("rect", xmin = -.5, xmax = 23.5, ymin = band$lo[k], ymax = band$hi[k], fill = band$f[k], alpha = .7)) + geom_ribbon(aes(hour, ymin = lo, ymax = hi, fill = cond), alpha = .3) + geom_line(aes(hour, med, colour = cond), linewidth = 1) +
  geom_text(data = band, aes(x = 0, y = pmin(hi, 36) - 1.3, label = lab), hjust = 0, size = 2.7, colour = "grey30") + facet_wrap(~code) + coord_cartesian(ylim = c(0, 36), expand = FALSE) + scale_colour_manual(values = c("Full sun" = "#D94801", Shade = "#2171B5"), name = NULL) + scale_fill_manual(values = c("Full sun" = "#D94801", Shade = "#2171B5"), name = NULL) +
  scale_x_continuous(breaks = seq(0, 21, 3), labels = sprintf("%02d", seq(0, 21, 3))) + theme_chart() + theme(legend.position = "top") + labs(x = "Local hour", y = "UTCI, deg C", title = "How November feels at each site (UTCI)", subtitle = "Line: median hour. Band: 5th to 95th percentile. Every November 2021-2025",
  caption = "ERA5 weather via Open-Meteo, adjusted for site elevation; radiant temperature modelled (SolarCal). One 25 km weather cell serves all six sites, so differences\nbetween sites reflect elevation only. Crowding, walls and pavement can add heat. Confirm with on-site measurements. Site outlines from your own 6_LOCATIONS file (AI University = ICT Park).")
save_map(p3, "15_thermal_comfort_utci.png", 11, 7.5)

# ---- Six-site close-ups and table -------------------------------------------------
pl <- list(); tab <- NULL; r30 <- crop(anom, ext(buffer(vect(buffers), 200)))
for (i in 1:6) { bf <- buffers[i, ]; v <- extract(anom, vect(bf))[, 2]; g <- extract(G, vect(bf))[, -1]; us <- ut |> filter(code == sites$code[i], hour >= 10, hour <= 16)
  tab <- rbind(tab, data.frame(code = sites$code[i], elevation_m = round(zs[i]), lst_median_c = round(median(v, na.rm = TRUE) + med, 1), lst_minus_city_c = round(median(v, na.rm = TRUE), 1), pct_over_3c_hotter = round(100 * mean(v > 3, na.rm = TRUE)),
    tree_pct = round(100 * mean(g$tree_share, na.rm = TRUE), 1), ndvi = round(mean(g$ndvi, na.rm = TRUE), 2), few_trees_and_hot_pct_of_built = round(100 * sum(g$shade_gap_class == 3, na.rm = TRUE) / max(1, sum(g$shade_gap_class > 0, na.rm = TRUE))),
    utci_sun_median_10_16h = round(median(us$utci[us$cond == "Full sun"]), 1), utci_sun_p95 = round(quantile(us$utci[us$cond == "Full sun"], .95), 1), utci_shade_median = round(median(us$utci[us$cond == "Shade"]), 1),
    pct_10_16h_moderate_heat_sun = round(100 * mean(us$utci[us$cond == "Full sun"] > 26)), pct_10_16h_strong_heat_sun = round(100 * mean(us$utci[us$cond == "Full sun"] > 32)), utci_dawn_median = round(median(ut$utci[ut$code == sites$code[i] & ut$cond == "Shade" & ut$hour == 6]), 1)))
  d <- rdf(mask(crop(anom, vect(bf)), vect(bf)), 1e6); d$c <- cut(d$v, abr, labels = names(acol))
  pl[[i]] <- ggplot() + geom_raster(data = d, aes(x, y, fill = c), show.legend = TRUE) + geom_sf(data = suppressWarnings(st_intersection(major, bf)), colour = "grey25", linewidth = .5) + geom_sf(data = bf, fill = NA, linewidth = .5) + geom_sf(data = sites[i, ], fill = NA, colour = "black", linewidth = 1) +
    scale_fill_manual(values = acol, limits = names(acol), drop = FALSE, name = "Surface temp. against\ncity median, deg C") + coord_sf(crs = CRS_M, datum = NA) + theme_map(10) + labs(title = site_label[sites$code[i]], subtitle = sprintf("Surface %.0f deg C, tree cover %.0f%%", tab$lst_median_c[i], tab$tree_pct[i])) }
write.csv(tab, file.path(TAB, "site_heat.csv"), row.names = FALSE); print(t(tab))
save_map(wrap_plots(pl, ncol = 3, guides = "collect") + plot_annotation(title = "Surface heat inside each 1 km site buffer", subtitle = "Landsat November median, 30 m grid (sensor resolution 100 m). Thick outline: site", caption = paste(CP, "Site outlines from your own 6_LOCATIONS file (AI University = ICT Park)."), theme = theme_map(13)), "16_heat_six_sites.png", 14, 10)
