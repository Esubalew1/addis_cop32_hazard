# =============================================================================
# 03_traffic_crash.R  -  crash QC, density, Gi* hotspots, network screening
# Implements section 4.3 (road traffic safety hazard) of the concept note.
# =============================================================================
source("R/00_setup.R")
raw   <- read.csv(file.path(RAW, "cleaned_addis_traffic_data.csv"), check.names = FALSE)
roads <- st_read(file.path(PRO, "roads.gpkg"), quiet = TRUE)
bnd   <- st_read(file.path(PRO, "boundaries.gpkg"), quiet = TRUE)
major <- roads |> filter(grepl("motorway|trunk|primary|secondary|tertiary", highway))
city  <- bnd |> filter(admin_level == "4", name == "Addis Ababa")
CRED  <- "Crashes: police records, Ethiopian year 2015 (11 Sep 2022 - 10 Sep 2023), n = 22,741. Roads: OpenStreetMap contributors (ODbL)."

# ---- 1. Clean and quality-check ----------------------------------------------
# The file says Year = 2015 and has a month called 'pagume' (13th Ethiopian month)
# with codes September=1 ... August=12, so the dates are ETHIOPIAN calendar.
eth <- c("September","October","November","December","January","February","March",
         "April","May","June","July","August","pagume")
eth_name <- c("Meskerem","Tikimt","Hidar","Tahsas","Tir","Yekatit","Megabit",
              "Miyazya","Ginbot","Sene","Hamle","Nehase","Pagume")
names(raw)[7] <- "extra"
crash <- raw |> mutate(
    month_no = match(trimws(Month), eth), month_eth = factor(eth_name[month_no], eth_name),
    hour = suppressWarnings(as.integer(sub(":.*", "", trimws(Time)))),
    hour = ifelse(grepl("1900", Time), NA, hour),
    type = trimws(Typesofaccidents),
    type = case_when(grepl("Pedestrian|pedistrian", type) ~ "Vehicle-pedestrian", grepl("to Vehicle", type) ~ "Vehicle-vehicle",
                     grepl("Inanimate", type) ~ "Fixed object", grepl("Passenger", type) ~ "Passenger", TRUE ~ "Other"),
    severity = factor(Severity, c("Property","Slight","Serious","Fatal")),
    ksi = Severity %in% c("Fatal","Serious"),
    time_ok = Subcity != "Lideta" & !is.na(hour)) |>   # Lideta uses a 12-hour clock with no AM/PM
  st_as_sf(coords = c("X","Y"), crs = 4326) |> st_transform(CRS_M)
crash$d_road <- as.numeric(st_distance(crash, major[st_nearest_feature(crash, major), ], by_element = TRUE))
xy <- st_coordinates(crash); crash$stack <- as.integer(ave(rep(1, nrow(xy)), xy[,1], xy[,2], FUN = sum))
st_write(crash |> select(NO, month_eth, Day, hour, time_ok, Subcity, type, severity, ksi, d_road, stack),
         file.path(PRO, "crashes_clean.gpkg"), quiet = TRUE, delete_dsn = TRUE)
qc <- data.frame(
  check = c("Records","Missing coordinates","Outside Addis Ababa boundary","Exact duplicate rows",
            "Median distance to nearest major road centre-line (m)","Records sharing identical coordinates with 20+ others",
            "Full date missing","Woreda recorded as 0","Lideta records with unusable clock time","Kirkos: share coded 'Slight' (%)",
            "Rest of city: share coded 'Slight' (%)"),
  value = c(nrow(raw), sum(is.na(raw$X)), sum(lengths(st_intersects(crash, city)) == 0), sum(duplicated(raw[names(raw) != "NO"])),
            round(median(crash$d_road), 1), sum(crash$stack > 20), sum(raw$Date == "<Null>"), sum(raw$Woreda == 0),
            sum(raw$Subcity == "Lideta"), round(100 * mean(raw$Severity[raw$Subcity == "Kirkos"] == "Slight"), 1),
            round(100 * mean(raw$Severity[raw$Subcity != "Kirkos"] == "Slight"), 1)),
  consequence = c("","","","Kept: may be separate crashes","Points were snapped to roads; treat as road-level, not GPS, accuracy",
            "Landmark geocoding; creates artificial peaks at single points","Month name used instead","Woreda not used in the analysis",
            "Excluded from hour-of-day results","Kirkos codes severity differently: severity weighting uses fatal + serious only",""))
write.csv(qc, file.path(TAB, "crash_data_quality.csv"), row.names = FALSE); print(qc[, 1:2])

# ---- 2. Map: crash points by severity ----------------------------------------
bb <- st_bbox(st_buffer(city, 300))
base <- list(geom_sf(data = city, fill = "white", colour = "grey40", linewidth = .5),
             geom_sf(data = major, colour = "grey78", linewidth = .22))
sev_col <- c(Property = "#9ecae1", Slight = "#fdd049", Serious = "#f16913", Fatal = "#67000d")
p1 <- ggplot() + base +
  geom_sf(data = arrange(crash, severity), aes(colour = severity, size = severity), alpha = .75, stroke = 0, shape = 16) +
  scale_colour_manual(values = sev_col, name = "Severity",
                      labels = \(x) paste0(x, " (", comma(as.integer(table(crash$severity)[x])), ")")) +
  scale_size_manual(values = c(.45, .55, 1.1, 2.1), guide = "none") +
  guides(colour = guide_legend(override.aes = list(size = 3.5, alpha = 1))) +
  site_layer() + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.86, .2)) +
  labs(title = "Traffic accident map: 22,741 crashes by severity",
       subtitle = "Black circles: 1 km buffers around the six COP32 sites",
       caption = paste0(CRED, "\nKirkos records 79% of crashes as 'Slight' against 4% elsewhere: a coding difference, not a real one."))
save_map(p1, "02_crash_points_severity.png")

# ---- 3. Kernel density (all crashes, and fatal + serious only) ---------------
kde_r <- function(pts, bw = 350, res = 50) {       # Gaussian kernel -> crashes per km2
  g <- rast(ext(vect(city)) + 1000, res = res, crs = paste0("EPSG:", CRS_M))
  n <- rasterize(st_coordinates(pts), g, fun = "length", background = 0)
  k <- focalMat(g, bw, "Gauss"); mask(focal(n, k, "sum", na.rm = TRUE) / (res^2 / 1e6), vect(city))
}
k_all <- kde_r(crash); k_ksi <- kde_r(filter(crash, ksi))
writeRaster(c(setNames(k_all, "all_per_km2"), setNames(k_ksi, "ksi_per_km2")),
            file.path(PRO, "crash_kde.tif"), overwrite = TRUE)
kmap <- function(r, ttl, leg) { d <- rdf(r); d <- d[d$v > .02 * max(d$v), ]
  ggplot() + geom_sf(data = city, fill = "white", colour = "grey40", linewidth = .5) +
    geom_raster(data = d, aes(x, y, fill = v)) +
    geom_sf(data = major, colour = alpha("grey30", .45), linewidth = .15) +
    scale_fill_viridis_c(option = "inferno", direction = -1, trans = "sqrt", name = leg, labels = comma) +
    site_layer(2.7) + map_furniture(bb) + view(bb) + theme_map(10) + theme(legend.position = c(.88, .2)) + labs(title = ttl) }
p2 <- kmap(k_all, "All crashes", "Crashes\nper km²") | kmap(k_ksi, "Fatal + serious only", "Fatal+serious\nper km²")
p2 <- p2 + plot_annotation(title = "Crash density surface", subtitle = "Gaussian kernel, 350 m bandwidth, one Ethiopian year",
       caption = CRED, theme = theme_map(12))
save_map(p2, "03_crash_density_kde.png", 15, 8.6)

# ---- 4. Getis-Ord Gi* on a 300 m hexagon grid --------------------------------
# Only cells that contain a major road are tested, so empty farmland cannot
# inflate significance. p-values are corrected for multiple testing (FDR).
hex <- st_sf(geometry = st_make_grid(city, 300, square = FALSE)) |> mutate(hid = row_number())
hex <- hex[lengths(st_intersects(hex, major)) > 0 & lengths(st_intersects(hex, city)) > 0, ]
hit <- st_intersects(hex, crash)
hex$n <- lengths(hit); hex$ksi <- vapply(hit, \(i) sum(crash$ksi[i]), 0)
cc  <- suppressWarnings(st_centroid(st_geometry(hex)))
nb  <- spdep::include.self(spdep::dnearneigh(st_coordinates(cc), 0, 750))
lw  <- spdep::nb2listw(nb, style = "B", zero.policy = TRUE)
gi  <- function(x) { z <- as.numeric(spdep::localG(x, lw, zero.policy = TRUE)); p <- p.adjust(2 * pnorm(-abs(z)), "fdr")
  cut(ifelse(p < .01, 3, ifelse(p < .05, 2, ifelse(p < .10, 1, 0))) * sign(z), c(-4, -2.5, -1.5, -.5, .5, 1.5, 2.5, 4),
      labels = c("Cold spot 99%","Cold spot 95%","Cold spot 90%","Not significant","Hot spot 90%","Hot spot 95%","Hot spot 99%")) }
hex$gi_all <- gi(hex$n); hex$gi_ksi <- gi(hex$ksi)
nbm <- spdep::nb2listw(spdep::dnearneigh(st_coordinates(cc), 0, 750), style = "W", zero.policy = TRUE)
mor <- lapply(list(all = hex$n, ksi = hex$ksi), \(x) spdep::moran.mc(x, nbm, 999, zero.policy = TRUE))
write.csv(data.frame(variable = c("All crashes","Fatal + serious"), morans_I = round(sapply(mor, \(m) m$statistic), 3),
                     p_value = sapply(mor, \(m) m$p.value), cells = nrow(hex),
                     hot99 = c(sum(hex$gi_all == "Hot spot 99%"), sum(hex$gi_ksi == "Hot spot 99%")),
                     share_of_crashes_in_hot99 = c(round(sum(hex$n[hex$gi_all == "Hot spot 99%"]) / sum(hex$n), 3),
                                                   round(sum(hex$ksi[hex$gi_ksi == "Hot spot 99%"]) / sum(hex$ksi), 3))),
          file.path(TAB, "crash_spatial_statistics.csv"), row.names = FALSE)
st_write(hex, file.path(PRO, "crash_hotspots_gi.gpkg"), quiet = TRUE, delete_dsn = TRUE)
gi_col <- c("Cold spot 99%"="#2166AC","Cold spot 95%"="#67A9CF","Cold spot 90%"="#D1E5F0","Not significant"="grey90",
            "Hot spot 90%"="#FDDBC7","Hot spot 95%"="#EF8A62","Hot spot 99%"="#B2182B")
gmap <- function(v, ttl) ggplot() + geom_sf(data = city, fill = "white", colour = "grey40", linewidth = .5) +
  geom_sf(data = hex, aes(fill = .data[[v]]), colour = NA) + geom_sf(data = major, colour = alpha("grey35", .35), linewidth = .12) +
  scale_fill_manual(values = gi_col, name = "Gi* class", drop = TRUE) + site_layer(2.7) + map_furniture(bb) + view(bb) +
  theme_map(10) + theme(legend.position = c(.87, .2)) + labs(title = ttl)
p3 <- (gmap("gi_all", "All crashes") | gmap("gi_ksi", "Fatal + serious only")) +
  plot_annotation(title = "Statistically significant crash hotspots (Getis-Ord Gi*)",
    subtitle = "300 m hexagons on the major-road network, 750 m neighbourhood, false-discovery-rate corrected", caption = CRED, theme = theme_map(12))
save_map(p3, "04_crash_hotspots_gi_star.png", 15, 8.6)

# ---- 5. Network screening: Empirical Bayes hazard class on roads -------------
# Raw counts over-react to chance. Following Highway Safety Manual practice, a
# negative-binomial model gives the crashes EXPECTED for the road type, length and
# junctions in each 200 m cell; Empirical Bayes then blends expected and observed.
grid <- st_sf(geometry = st_make_grid(st_buffer(city, 200), 200)) |> mutate(cell = row_number())
grid <- grid[lengths(st_intersects(grid, major)) > 0 & lengths(st_intersects(grid, city)) > 0, ]
pcs  <- suppressWarnings(st_intersection(major |> select(osm_id, name, highway), grid)) |> st_collection_extract("LINESTRING")
pcs$len <- as.numeric(st_length(pcs))
pcs$cls <- case_when(grepl("trunk|motorway", pcs$highway) ~ "trunk", grepl("primary", pcs$highway) ~ "primary",
                     grepl("secondary", pcs$highway) ~ "secondary", TRUE ~ "tertiary")
L <- pcs |> st_drop_geometry() |> group_by(cell, cls) |> summarise(len = sum(len)) |> pivot_wider(names_from = cls, values_from = len, values_fill = 0)
# junction nodes: a vertex where 3+ road arms of any class meet a major road
vx <- as.data.frame(st_coordinates(major)); vx$first <- !duplicated(vx$L1); vx$last <- !duplicated(vx$L1, fromLast = TRUE)
vx$arm <- ifelse(vx$first | vx$last, 1, 2)
jn <- vx |> group_by(X, Y) |> summarise(arms = sum(arm), .groups = "drop") |> filter(arms >= 3)
jn$cl <- dbscan::dbscan(jn[, 1:2], eps = 45, minPts = 1)$cluster           # merge dual-carriageway nodes
junc <- jn |> group_by(cl) |> summarise(x = mean(X), y = mean(Y)) |> st_as_sf(coords = c("x","y"), crs = CRS_M)
S <- grid |> left_join(L, by = "cell") |> mutate(across(c(trunk, primary, secondary, tertiary), \(z) replace_na(z, 0)))
S$junctions <- lengths(st_intersects(S, junc))
ix <- st_intersects(S, crash); S$obs <- lengths(ix); S$ksi <- vapply(ix, \(i) sum(crash$ksi[i]), 0)
S$total <- S$trunk + S$primary + S$secondary + S$tertiary; S <- S[S$total > 20, ]
ctr <- suppressWarnings(st_coordinates(st_centroid(st_geometry(S)))); S$dist_c <- sqrt((ctr[,1] - 472900)^2 + (ctr[,2] - 997000)^2) / 1000
m <- MASS::glm.nb(obs ~ log(total) + I(trunk/total) + I(primary/total) + I(secondary/total) + junctions + dist_c, data = st_drop_geometry(S))
capture.output(summary(m), file = file.path(TAB, "crash_nb_model.txt"))
S$expected <- fitted(m); w <- 1 / (1 + S$expected / m$theta)
S$eb <- w * S$expected + (1 - w) * S$obs                                  # EB crashes per year per cell
S$excess <- S$eb - S$expected                                             # potential for safety improvement
S$haz <- cut(S$eb, c(-Inf, 1, 3, 8, 20, Inf), labels = FALSE)             # fixed, readable thresholds
S$class <- as_class(S$haz)
st_write(S |> select(cell, obs, ksi, expected, eb, excess, haz, class, junctions, total), file.path(PRO, "crash_network_screening.gpkg"), quiet = TRUE, delete_dsn = TRUE)
rd <- pcs |> left_join(st_drop_geometry(S) |> select(cell, eb, class, haz), by = "cell") |> filter(!is.na(class))
st_write(rd |> select(osm_id, name, highway, cell, eb, haz, class), file.path(PRO, "crash_hazard_roads.gpkg"), quiet = TRUE, delete_dsn = TRUE)
p4 <- ggplot() + geom_sf(data = city, fill = "white", colour = "grey40", linewidth = .5) +
  geom_sf(data = arrange(rd, eb), aes(colour = class, linewidth = class), lineend = "round") +
  scale_colour_manual(values = haz_cols |> replace(3, "#FEE08B"), name = "Expected crashes per\nyear per 200 m cell",
                      labels = c("Very low (<1)","Low (1-3)","Moderate (3-8)","High (8-20)","Very high (20+)")) +
  scale_linewidth_manual(values = c(.35, .55, .9, 1.4, 2), guide = "none") +
  guides(colour = guide_legend(override.aes = list(linewidth = 2.2))) +
  site_layer() + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.85, .2)) +
  labs(title = "Road crash hazard map", subtitle = "Empirical Bayes estimate: observed crashes blended with what is normal for that road type, length and junction count",
       caption = paste0(CRED, "\nTraffic volume is not available, so this shows where crashes concentrate, not risk per vehicle. Association only, not cause."))
save_map(p4, "05_crash_hazard_map_roads.png")

# ---- 6. Ranked hotspot tables ------------------------------------------------
lab <- function(pt) { near <- major[!is.na(major$name) & grepl("[A-Za-z]", major$name), ]
  vapply(seq_len(nrow(pt)), \(i) { d <- as.numeric(st_distance(pt[i, ], near)); o <- order(d); nm <- unique(near$name[o][d[o] < 250]); 
    nm <- unique(trimws(sub("[- ]*[^ -~].*$", "", nm))); paste(head(nm[nm != ""], 2), collapse = " / ") }, "") }
bufj <- st_buffer(junc, 75); ij <- st_intersects(bufj, crash)
junc$crashes <- lengths(ij); junc$ksi <- vapply(ij, \(i) sum(crash$ksi[i]), 0); junc$fatal <- vapply(ij, \(i) sum(crash$severity[i] == "Fatal"), 0)
junc$pedestrian <- vapply(ij, \(i) sum(crash$type[i] == "Vehicle-pedestrian"), 0)
junc$largest_stack <- vapply(ij, \(i) if (length(i)) max(crash$stack[i]) else 0L, 0L)
j <- junc |> arrange(desc(crashes)); o <- st_coordinates(j); keep <- rep(TRUE, nrow(j))
for (i in seq_len(min(200, nrow(j)))) if (keep[i]) keep[which(sqrt((o[,1]-o[i,1])^2 + (o[,2]-o[i,2])^2) < 150 & seq_len(nrow(j)) > i)] <- FALSE
top <- j[keep, ][1:25, ]; top$rank <- 1:25; top$roads <- lab(top)
top$subcity <- crash$Subcity[st_nearest_feature(top, crash)]
ll <- st_coordinates(st_transform(top, 4326)); top$lon <- round(ll[,1], 5); top$lat <- round(ll[,2], 5)
top$note <- ifelse(top$largest_stack > .5 * top$crashes, "Over half at one identical point: verify geocoding", "")
write.csv(st_drop_geometry(top) |> select(rank, subcity, roads, crashes, ksi, fatal, pedestrian, largest_stack, note, lon, lat), file.path(TAB, "top25_junction_hotspots.csv"), row.names = FALSE)
st_write(top, file.path(PRO, "top25_junctions.gpkg"), quiet = TRUE, delete_dsn = TRUE)
tp <- cbind(st_drop_geometry(top), st_coordinates(top))
p5 <- ggplot() + base + geom_point(data = tp, aes(X, Y, size = crashes, fill = note != ""), shape = 21, alpha = .9) +
  geom_text_repel(data = tp, aes(X, Y, label = rank), size = 3.4, fontface = "bold", seed = 2, box.padding = .35, max.overlaps = 50) +
  scale_size_area(max_size = 9, name = "Crashes within 75 m") +
  scale_fill_manual(values = c("FALSE" = "#D7191C", "TRUE" = "grey70"), name = NULL, labels = c("Spread of locations","Mostly one repeated point:\nverify geocoding")) +
  guides(fill = guide_legend(override.aes = list(size = 5))) +
  geom_sf(data = buffers, fill = NA, colour = "black", linewidth = .5) + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.85, .22)) +
  labs(title = "Top 25 junction hotspots", subtitle = "Numbers match tables/top25_junction_hotspots.csv. Black circles: 1 km site buffers", caption = CRED)
save_map(p5, "06_top25_junction_hotspots.png")

# ---- 7. When crashes happen ---------------------------------------------------
days <- c("Monday","Tuesday","Wednesday","Thursday","Friday","Saturday","Sunday")
td <- crash |> st_drop_geometry() |> filter(time_ok) |> count(Day = factor(trimws(Day), rev(days)), hour)
a <- ggplot(td, aes(hour, Day, fill = n)) + geom_tile(colour = "white") + scale_fill_viridis_c(option = "inferno", direction = -1, name = "Crashes") +
  scale_x_continuous(breaks = seq(0, 23, 3), labels = sprintf("%02d:00", seq(0, 23, 3)), expand = c(0, 0)) + theme_chart() + labs(x = NULL, y = NULL, title = "Hour and day (Lideta excluded: 12-hour clock)")
md <- crash |> st_drop_geometry() |> filter(month_eth != "Pagume") |> count(month_eth)
greg <- c("11 Sep","11 Oct","10 Nov","10 Dec","9 Jan","8 Feb","10 Mar","9 Apr","9 May","8 Jun","8 Jul","7 Aug")
md$lab <- factor(paste0(md$month_eth, "\nfrom ", greg), paste0(md$month_eth, "\nfrom ", greg))
b <- ggplot(md, aes(lab, n, fill = month_eth %in% c("Tikimt","Hidar"))) + geom_col() + geom_text(aes(label = comma(n)), vjust = -.4, size = 3) +
  scale_fill_manual(values = c("grey70","#D95F02"), guide = "none") + scale_y_continuous(expand = expansion(c(0, .1)), labels = comma) +
  theme_chart() + labs(x = NULL, y = "Crashes", title = "Month (orange: the two Ethiopian months that COP32, 8-19 November, falls in)")
hs <- crash |> st_drop_geometry() |> filter(time_ok) |> mutate(per = cut(hour, c(-1, 5, 9, 15, 19, 23), labels = c("Night\n00-05","Morning\n06-09","Midday\n10-15","Evening\n16-19","Late\n20-23"))) |>
  group_by(per) |> summarise(share = mean(ksi), n = n())
c3 <- ggplot(hs, aes(per, share)) + geom_col(fill = "#B2182B") + geom_text(aes(label = percent(share, .1)), vjust = -.4, size = 3.2) +
  scale_y_continuous(labels = percent, expand = expansion(c(0, .12))) + theme_chart() + labs(x = NULL, y = NULL, title = "Share fatal or serious, by time of day")
ty <- crash |> st_drop_geometry() |> group_by(type) |> summarise(n = n(), ksi = sum(ksi)) |> mutate(type = reorder(type, n))
d4 <- ggplot(ty |> pivot_longer(c(n, ksi)) |> group_by(name) |> mutate(sh = value / sum(value)), aes(sh, type, fill = name)) + geom_col(position = "dodge") +
  scale_fill_manual(values = c(ksi = "#B2182B", n = "grey65"), labels = c("Fatal + serious","All crashes"), name = NULL) + scale_x_continuous(labels = percent) +
  theme_chart() + theme(legend.position = "top") + labs(x = "Share of total", y = NULL, title = "Crash type")
save_map((a / b / (c3 | d4)) + plot_annotation(title = "When and how crashes happen", caption = CRED, theme = theme_chart(13)), "07_crash_time_and_type.png", 11, 12.5)

# ---- 8. Six site close-ups + site summary table ------------------------------
site_tab <- NULL; pl <- list()
for (i in 1:6) {
  bf <- buffers[i, ]; ci <- crash[bf, ]; ri <- suppressWarnings(st_intersection(rd, bf)); allr <- suppressWarnings(st_intersection(roads, bf))
  km <- sum(as.numeric(st_length(suppressWarnings(st_intersection(major, bf))))) / 1000
  site_tab <- rbind(site_tab, data.frame(code = sites$code[i], crashes = nrow(ci), fatal = sum(ci$severity == "Fatal"), serious = sum(ci$severity == "Serious"),
    pedestrian = sum(ci$type == "Vehicle-pedestrian"), major_road_km = round(km, 1), crashes_per_km = round(nrow(ci) / km, 1), ksi_per_km = round(sum(ci$ksi) / km, 2),
    very_high_road_pct = round(100 * sum(as.numeric(st_length(ri[ri$haz == 5, ]))) / sum(as.numeric(st_length(ri))), 1)))
  pl[[i]] <- ggplot() + geom_sf(data = bf, fill = "white", colour = "black", linewidth = .5) + geom_sf(data = allr, colour = "grey85", linewidth = .25) +
    geom_sf(data = ri, aes(colour = class), linewidth = 1.5, lineend = "round", show.legend = c(colour = TRUE, shape = FALSE)) + geom_sf(data = sites[i, ], fill = alpha("#6A3D9A", .25), colour = "#6A3D9A", linewidth = .6) +
    geom_sf(data = ci[ci$ksi, ], aes(shape = severity), size = 1.9, fill = "black", show.legend = c(shape = TRUE, colour = FALSE)) + scale_shape_manual(values = c(Serious = 1, Fatal = 17), name = "Crash", drop = TRUE, limits = c("Serious","Fatal")) +
    scale_colour_manual(values = haz_cols |> replace(3, "#FEE08B"), name = "Crash hazard", drop = FALSE, limits = names(haz_cols)) + coord_sf(crs = CRS_M, datum = NA) + theme_map(10) +
    labs(title = site_label[sites$code[i]], subtitle = sprintf("%s crashes, %d fatal, %d serious", comma(nrow(ci)), sum(ci$severity == "Fatal"), sum(ci$severity == "Serious")))
}
write.csv(site_tab, file.path(TAB, "site_traffic.csv"), row.names = FALSE); print(site_tab)
pl[1:5] <- lapply(pl[1:5], \(p) p + theme(legend.position = "none"))
save_map(wrap_plots(pl, ncol = 3, guides = "collect") + plot_annotation(title = "Crash hazard inside each 1 km site buffer", subtitle = "Purple: site footprint",
  caption = paste0(CRED, "\nSite outlines from your own 6_LOCATIONS file (AI University = ICT Park). Many roads near Chaka and the AI University may have been built after this crash year."), theme = theme_map(13)), "08_crash_hazard_six_sites.png", 14, 10)
