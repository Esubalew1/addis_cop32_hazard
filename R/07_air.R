# =============================================================================
# 07_air.R  -  air quality: NO2 and PM2.5 context, near-road indicator, monitor layout
# Satellite products are CITY-SCALE context. They cannot rank streets or sites.
# =============================================================================
source("R/00_setup.R")
rd <- function(f, ...) st_read(file.path(PRO, f), quiet = TRUE, ...) |> st_transform(CRS_M)
city <- rd("boundaries.gpkg") |> filter(admin_level == "4", name == "Addis Ababa"); bb <- city_box()
bt <- rd("access_bottlenecks.gpkg"); no2 <- rast(file.path(PRO, "no2_nov.tif")); pm <- rast(file.path(PRO, "pm25_2022.tif"))
mon <- st_transform(st_sfc(st_point(c(38.761642, 9.058498)), crs = 4326), CRS_M)
tm <- rast(ext(bb[1], bb[3], bb[2], bb[4]), res = 200, crs = "EPSG:32637")
frame <- list(geom_sf(data = bt, colour = alpha("grey20", .35), linewidth = .2), geom_sf(data = city, fill = NA, colour = "grey20", linewidth = .6))
mp <- function(r, t, st, nm, op) ggplot() + geom_raster(data = rdf(project(r, tm, "near"), 1e6), aes(x, y, fill = v)) + scale_fill_viridis_c(option = op, direction = -1, name = nm) + frame + geom_sf(data = mon, shape = 23, size = 3.4, fill = "#00E5FF") + site_layer(2.8) + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.88, .17)) + labs(title = t, subtitle = st)
mv <- extract(pm, st_coordinates(st_transform(mon, 4326)))[1, 1]
save_map((mp(no2[[1]], "NO2 column, November 2022-25", sprintf("Sentinel-5P, up to %d overpasses averaged. Pixel about 5.5 km", as.integer(minmax(no2[[2]])[2])), "Micromol\nper m2", "magma") |
  mp(pm, "PM2.5 at the surface, annual 2022", "Satellite-derived estimate, 1 km grid. Diamond: reference monitor", "Microgram\nper m3", "rocket")) + plot_annotation(title = "Air quality map: city-scale context", subtitle = "Shows the broad pattern across the city. Too coarse to compare streets or venues", theme = theme_map(13),
  caption = "TROPOMI OFFL L2 NO2 (Copernicus, quality value over 0.75); ACAG V6.GL.02.02 PM2.5 (Washington University). WHO annual guideline: 5 micrograms per m3."), "17_air_no2_pm25.png", 15, 8.6)

# ---- Reference monitor: the only ground truth available ---------------------------
o <- read.csv(file.path(PRO, "openaq_9714_pm25.csv")) |> filter(value >= 0, value < 500, substr(datetime, 6, 7) == "11") |> mutate(day = substr(datetime, 1, 10), year = substr(day, 1, 4), hour = as.integer(substr(datetime, 12, 13)))
dy <- o |> group_by(year, day) |> summarise(n = n(), pm = mean(value)) |> filter(n >= 18) |> ungroup()
yr <- dy |> group_by(year) |> summarise(days = n(), mean = round(mean(pm), 1), days_over_15 = sum(pm > 15), max_day = round(max(pm), 1)); print(yr)
write.csv(yr, file.path(TAB, "air_monitor_november.csv"), row.names = FALSE); over <- mean(dy$pm > 15)
hh <- o |> group_by(hour) |> summarise(m = median(value), lo = quantile(value, .1), hi = quantile(value, .9))
a <- ggplot(hh, aes(hour, m)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#9E9AC8", alpha = .4) + geom_line(colour = "#54278F", linewidth = 1.1) + scale_x_continuous(breaks = seq(0, 21, 3), labels = sprintf("%02d:00", seq(0, 21, 3))) + theme_chart() + labs(x = NULL, y = "PM2.5", title = "Hour of day", subtitle = "Median, with the 10th to 90th percentile")
b <- ggplot(dy, aes(as.integer(substr(day, 9, 10)), pm, fill = pm > 15)) + annotate("rect", xmin = 7.5, xmax = 19.5, ymin = 0, ymax = Inf, fill = "#FEE8C8") + geom_col() + geom_hline(yintercept = 15, linetype = "22") + facet_wrap(~year, ncol = 1) + scale_fill_manual(values = c("grey65","#CB181D"), guide = "none") + scale_x_continuous(breaks = c(1, 8, 15, 19, 25, 30)) + theme_chart() +
  labs(x = "Day of November", y = "Daily mean PM2.5", title = "Daily mean against the WHO 24-hour guideline (15)", subtitle = sprintf("%.0f%% of days exceed it. Shaded: 8-19 November, the COP32 dates", 100 * over))
save_map((a / b + plot_layout(heights = c(1, 2.6))) + plot_annotation(title = "Measured PM2.5 in November (micrograms per m3)", caption = sprintf("US diplomatic post reference monitor (OpenAQ location 9714), one site in the north of the city. November data for %s only.\nThe satellite map gives %.0f here as a 2022 annual mean; the November monitor mean is %.0f.", paste(yr$year, collapse = ", "), mv, mean(dy$pm)), theme = theme_chart(13)), "18_air_pm25_monitor.png", 10, 10.5)

# ---- Near-road traffic indicator (100 m) -------------------------------------------
t1 <- rast(ext(bb[1], bb[3], bb[2], bb[4]), res = 50, crs = "EPSG:32637"); l <- rasterize(vect(bt), t1, field = "load", fun = "max", background = 0, touches = TRUE)
w <- focalMat(t1, c(100, 300), "Gauss"); em <- focal(l, w, "sum", na.rm = TRUE); em <- em / quantile(values(mask(em, vect(city))), .99, na.rm = TRUE); em <- clamp(em, 0, 1); names(em) <- "near_road_indicator"; writeRaster(em, file.path(PRO, "near_road_indicator.tif"), overwrite = TRUE)
# ---- Proposed monitor layout: per site, one roadside and one background position ----
e5 <- read.csv(file.path(PRO, "era5_nov.csv")); hr <- as.integer(substr(e5$time, 12, 13)); wd <- e5$wind_direction_10m[hr %in% 7:18] * pi / 180; from <- (atan2(mean(sin(wd)), mean(cos(wd))) * 180 / pi) %% 360
pop <- rast(file.path(PRO, "pop2025_100m.tif")); lay <- NULL; tab <- NULL
for (i in 1:6) { bf <- buffers[i, ]; zone <- st_buffer(sites[i, ], 400); v <- mask(crop(em, vect(bf)), vect(bf)); d <- as.data.frame(v, xy = TRUE, na.rm = TRUE); p <- st_as_sf(d, coords = 1:2, crs = CRS_M, remove = FALSE)
  r <- p[lengths(st_intersects(p, zone)) > 0, ]; road <- r[which.max(r$near_road_indicator), ]; far <- p[as.numeric(st_distance(p, road)) > 500, ]
  xy <- st_coordinates(far); up <- (xy[, 1] - st_coordinates(site_pts)[i, 1]) * sin(from * pi / 180) + (xy[, 2] - st_coordinates(site_pts)[i, 2]) * cos(from * pi / 180)
  s <- scale(-far$near_road_indicator)[, 1] + .7 * scale(up)[, 1]; back <- far[which.max(ifelse(as.numeric(st_distance(far, st_boundary(bf))) > 150, s, -99)), ]
  lay <- rbind(lay, rbind(road, back) |> mutate(code = sites$code[i], role = c("Roadside / arrival","Upwind background")))
  tab <- rbind(tab, data.frame(code = sites$code[i], no2_nov = round(extract(no2[[1]], st_coordinates(st_transform(site_pts[i, ], 4326)))[1, 1], 1), pm25_sat_2022 = round(extract(pm, st_coordinates(st_transform(site_pts[i, ], 4326)))[1, 1], 1), near_road_mean = round(mean(d$near_road_indicator), 2), near_road_high_pct = round(100 * mean(d$near_road_indicator > .5)))) }
tab$no2_ratio_to_city_mean <- round(tab$no2_nov / global(mask(project(no2[[1]], tm, "bilinear"), vect(city)), "mean", na.rm = TRUE)[1, 1], 2)
write.csv(tab, file.path(TAB, "site_air.csv"), row.names = FALSE); print(tab)
ll <- st_coordinates(st_transform(st_set_geometry(lay, st_geometry(lay)), 4326)); lay$id <- paste0("M", 1:12); lay$lon <- round(ll[, 1], 5); lay$lat <- round(ll[, 2], 5)
write.csv(st_drop_geometry(lay) |> select(id, code, role, lon, lat), file.path(TAB, "proposed_air_monitors.csv"), row.names = FALSE); st_write(lay, file.path(PRO, "proposed_air_monitors.gpkg"), quiet = TRUE, delete_dsn = TRUE)
pl <- lapply(1:6, \(i) { bf <- buffers[i, ]; d <- rdf(mask(crop(em, vect(bf)), vect(bf)), 1e6); m <- lay[lay$code == sites$code[i], ]; mx <- st_drop_geometry(m)
  ggplot() + geom_raster(data = d, aes(x, y, fill = v)) + scale_fill_gradientn(colours = c("#F7FCF5","#FEE391","#FE9929","#993404"), limits = c(0, 1), breaks = c(0, .5, 1), labels = c("Low","Middle","High"), name = "Near-road traffic\nindicator") + geom_sf(data = suppressWarnings(st_intersection(bt, bf)), colour = "grey35", linewidth = .4) +
    geom_sf(data = bf, fill = NA, linewidth = .5) + geom_sf(data = sites[i, ], fill = NA, colour = "black", linewidth = 1) + geom_point(data = mx, aes(x, y, shape = role), size = 4, fill = "#08519C", colour = "white", stroke = .8) + geom_label(data = mx, aes(x, y + 170, label = id), size = 3, fontface = "bold", fill = alpha("white", .85)) + scale_shape_manual(values = c(24, 21), name = "Proposed monitor") +
    coord_sf(crs = CRS_M, datum = NA) + theme_map(10) + labs(title = site_label[sites$code[i]]) })
save_map(wrap_plots(pl, ncol = 3, guides = "collect") + plot_annotation(title = "Air: near-road traffic indicator and proposed monitor layout", subtitle = sprintf("Indicator of traffic closeness, not a pollution measurement. Daytime November wind blows mainly from %.0f degrees (east is 90)", from), theme = theme_map(13),
  caption = "From the modelled traffic load in map 09. Positions are a first proposal: check power, security, permission and air-inlet height on site. Site outlines from your own 6_LOCATIONS file (AI University = ICT Park)."), "19_air_monitor_layout.png", 14, 10)
