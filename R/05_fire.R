# =============================================================================
# 05_fire.R  -  fire-risk SCREENING (no georeferenced incident data are open)
# Two components are kept apart: how readily a fire could start and spread,
# and how hard it is to reach. Weights are equal and must be validated by AAFDRMC.
# =============================================================================
source("R/00_setup.R")
rd <- function(f, ...) st_read(file.path(PRO, f), quiet = TRUE, ...) |> st_transform(CRS_M)
bnd <- rd("boundaries.gpkg"); city <- bnd |> filter(admin_level == "4", name == "Addis Ababa"); bb <- city_box()
roads <- rd("roads.gpkg"); major <- roads |> filter(grepl("motorway|trunk|primary|secondary|tertiary", highway))
fac <- rd("facilities.gpkg", layer = "points"); fpo <- rd("facilities.gpkg", layer = "polygons")
b <- rast(file.path(PRO, "buildings_100m.tif")); tm <- b[[1]]
pop <- rast(file.path(PRO, "pop2025_100m.tif")); pop <- project(pop / cellSize(pop, unit = "ha"), tm, "bilinear")   # people per hectare
smooth <- function(r) focal(r, 3, "mean", na.rm = TRUE)
kern <- function(p, h) { r <- rasterize(vect(p), tm, fun = "count", background = 0); f <- focalMat(tm, h, "Gauss"); focal(r, f, "sum", na.rm = TRUE) }
A <- st_transform(st_buffer(city, 0), CRS_M)
# 0-1 scaling between fixed quantiles of the BUILT part of the city
built <- mask(smooth(b[[1]]), vect(A)) >= 2
sc <- function(r) { q <- quantile(values(mask(r, built, maskvalues = c(0, NA))), c(.05, .95), na.rm = TRUE); clamp((r - q[1]) / diff(q), 0, 1) }

# ---- Ignition and spread ------------------------------------------------------
ind <- list()
ind$building_cover   <- sc(smooth(b[[2]]))                                        # fire can jump between close roofs
ind$small_structures <- sc(smooth(b[[1]]))                                        # many small units per hectare
ind$people           <- sc(smooth(pop))                                           # exposure and ignition sources
fuel <- fac |> filter(amenity == "fuel"); mk <- fac |> filter(amenity == "marketplace" | shop %in% "gas")
indus <- fpo |> filter(landuse %in% c("industrial","retail") | amenity %in% "marketplace")
haz_r <- rasterize(vect(indus), tm, background = 0, touches = TRUE)
ind$fuel_market_industry <- clamp(sc(kern(rbind(fuel["osm_id"], mk["osm_id"]), 200)) * .7 + (smooth(haz_r) > 0) * .6, 0, 1)
S <- rast(ind); spread <- mean(S)
# ---- Difficulty of response ----------------------------------------------------
wide <- major; dw <- distance(tm, vect(st_union(wide)))                            # hose/engine reach from an engine-width road
tt <- rast(file.path(PRO, "emergency_access_minutes.tif")); tt <- resample(tt, tm, "bilinear")
Rz <- c(clamp((dw - 50) / 950, 0, 1), clamp((tt[["fire_peak_min"]] - 5) / 75, 0, 1)); names(Rz) <- c("far_from_wide_road","peak_travel_time"); resp <- mean(Rz)
risk <- (spread + resp) / 2
out <- mask(mask(c(S, spread, Rz, resp, risk), vect(A)), built, maskvalues = c(0, NA)); names(out) <- c(names(S), "spread_index", names(Rz), "response_index", "combined_check")
writeRaster(out, file.path(PRO, "fire_screening_100m.tif"), overwrite = TRUE)
brk <- function(r) quantile(values(r), c(0, .2, .4, .6, .8, 1), na.rm = TRUE); lev <- c("Lowest fifth","Low","Middle","High","Highest fifth")
clsr <- function(r) { q <- brk(r); q[1] <- -1; q[6] <- 9; classify(r, cbind(q[-6], q[-1], 1:5)) }
C1 <- clsr(out$spread_index); C2 <- clsr(out$response_index)
# ---- Sensitivity: random weights on the spread indicators ----------------------
set.seed(1); M <- values(out[[1:4]]); M <- M[complete.cases(M), ]; base5 <- rowMeans(M) >= quantile(rowMeans(M), .8)
sens <- replicate(500, { w <- rexp(4); s <- M %*% (w / sum(w)); mean((s >= quantile(s, .8))[base5]) })
# ---- Loose check against published counts (all accident types, not only fire) ---
sub <- bnd |> filter(admin_level == "6", !name %in% c("Walmara","Sululta")); sm <- data.frame(subcity = sub$name, spread = round(extract(out$spread_index, vect(sub), mean, na.rm = TRUE)[, 2], 3), top_fifth_pct = round(100 * extract(C1 == 5, vect(sub), mean, na.rm = TRUE)[, 2])) |> arrange(desc(spread))
write.csv(sm, file.path(TAB, "fire_screening_by_subcity.csv"), row.names = FALSE); print(sm)
write.csv(data.frame(measure = c("Random weight sets","Median share of the highest fifth that stays in the highest fifth","Lowest 5% of weight sets"), value = c(500, round(median(sens), 2), round(quantile(sens, .05), 2))), file.path(TAB, "fire_weight_sensitivity.csv"), row.names = FALSE); print(quantile(sens, c(.05, .5)))

fcol <- setNames(c("#FFFFB2","#FECC5C","#FD8D3C","#F03B20","#A50F15"), lev); pcol <- setNames(c("#F2F0F7","#CBC9E2","#9E9AC8","#756BB1","#54278F"), lev)
fs <- fac |> filter(amenity == "fire_station", !grepl("Council Office", name))
vf <- read.csv(file.path(PRO, "viirs_fires.csv")) |> filter(confidence != "l") |> st_as_sf(coords = c("longitude","latitude"), crs = 4326) |> st_transform(CRS_M); vf <- vf[city, ]
pm <- function(r, col, t, st, extra = NULL) { d <- rdf(r, 1e6); d$c <- factor(lev[round(d$v)], lev); ggplot() + geom_sf(data = city, fill = "white", colour = NA) + geom_raster(data = d, aes(x, y, fill = c)) + geom_sf(data = major, colour = alpha("grey30", .35), linewidth = .2) + geom_sf(data = city, fill = NA, colour = "grey30", linewidth = .5) +
  scale_fill_manual(values = col, name = "Rank in built-up city", drop = FALSE) + extra + site_layer(2.8) + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.85, .17)) + labs(title = t, subtitle = st) }
save_map((pm(C1, fcol, "Ignition and spread", "Building cover, small structures, people, fuel / markets / industry.  +  satellite hot spots 2022-25",
     list(geom_sf(data = vf, shape = 3, size = 1.3, stroke = .5, colour = "#08306B"))) |
  pm(C2, pcol, "Difficulty of response", "Distance to a wide road, peak travel time from a mapped station", list(geom_sf(data = fs, shape = 24, fill = "red", colour = "white", size = 2.6)))) +
  plot_annotation(title = "Fire-risk screening map", subtitle = "Where to look first, not where fires have happened: no georeferenced fire records are openly available", theme = theme_map(13),
  caption = "Google Open Buildings v3, WorldPop 2025, OpenStreetMap (ODbL). Equal weights, to be validated by AAFDRMC. White: few or no buildings.\nRight-hand map: Bole and Lemi Kura fire stations are not in OpenStreetMap, so difficulty in the east is overstated."), "12_fire_risk_screening.png", 15, 8.6)

# ---- Six-site fire maps: exposed assets and resources --------------------------
bl <- st_read(file.path(PRO, "buildings.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
ex <- extract(c(out$spread_index, C1, C2, out$combined_check), vect(st_centroid(bl) |> suppressWarnings())); bl$cl <- factor(lev[round(ex[, 3])], lev)
key <- c(School = "school", Hospital = "hospital", Clinic = "clinic", Fuel = "fuel", Market = "marketplace", "Fire station" = "fire_station")
ks <- fac |> filter(amenity %in% key, !(amenity == "fire_station" & (grepl("Council Office|Head Quarters", name)))) |> mutate(kind = factor(names(key)[match(amenity, key)], names(key)))
nsite <- function(x) if (nrow(x) < 2) nrow(x) else length(unique(cutree(hclust(dist(st_coordinates(x)), "single"), h = 150)))   # one campus = one facility
lane <- roads |> filter(!grepl("motorway|trunk|primary|secondary|tertiary", highway)); pl <- list(); tab <- NULL
for (i in 1:6) { bf <- buffers[i, ]; bi <- bl[bf, ]; ki <- ks[bf, ]; ri <- suppressWarnings(st_intersection(major, bf)); li <- suppressWarnings(st_intersection(lane, bf))
  dm <- as.numeric(st_distance(st_centroid(bi) |> suppressWarnings(), st_union(ri))); e <- extract(c(out$spread_index, C1, C2, b[[1]], pop), vect(bf))[, -1]
  tab <- rbind(tab, data.frame(code = sites$code[i], buildings = nrow(bi), median_building_m2 = round(median(bi$area_m2)), footprint_pct = round(100 * sum(bi$area_m2) / as.numeric(st_area(bf)), 1),
    buildings_over_100m_from_major_road_pct = round(100 * mean(dm > 100)), residents_worldpop = round(sum(e[, 5], na.rm = TRUE), -2), spread_index = round(mean(e[, 1], na.rm = TRUE), 2), highest_fifth_pct_of_built = round(100 * mean(e[, 2] == 5, na.rm = TRUE)),
    schools = sum(ki$amenity == "school"), hospitals_clinics = nsite(ki[ki$amenity %in% c("hospital","clinic"), ]), fuel_stations = sum(ki$amenity == "fuel"), markets = sum(ki$amenity == "marketplace"), fire_stations = sum(ki$amenity == "fire_station")))
  kp <- if (nrow(ki)) cbind(st_drop_geometry(ki)["kind"], st_coordinates(ki)[, 1:2, drop = FALSE]) else data.frame(kind = ks$kind[0], X = numeric(), Y = numeric())
  pl[[i]] <- ggplot() + geom_sf(data = bf, fill = "white", colour = "black", linewidth = .5) + geom_sf(data = li, colour = "grey80", linewidth = .2) + geom_sf(data = bi, aes(fill = cl), colour = NA, show.legend = c(fill = TRUE, shape = FALSE)) + geom_sf(data = ri, colour = "grey25", linewidth = .8) +
    geom_sf(data = sites[i, ], fill = NA, colour = "#08519C", linewidth = .9) + geom_point(data = kp, aes(X, Y, shape = kind), size = 2.1, stroke = .9, colour = "black", show.legend = c(shape = TRUE, fill = FALSE)) +
    scale_shape_manual(values = c(School = 1, Hospital = 3, Clinic = 4, Fuel = 17, Market = 15, "Fire station" = 8), limits = names(key), drop = FALSE, name = "Mapped assets") + scale_fill_manual(values = fcol, limits = lev, drop = FALSE, na.value = "grey85", name = "Ignition and spread") +
    coord_sf(crs = CRS_M, datum = NA) + theme_map(10) + labs(title = site_label[sites$code[i]], subtitle = sprintf("%s buildings, %.0f%% roof cover,\n%.0f%% over 100 m from a wide road", comma(nrow(bi)), tab$footprint_pct[i], tab$buildings_over_100m_from_major_road_pct[i])) }
write.csv(tab, file.path(TAB, "site_fire.csv"), row.names = FALSE); print(tab)
pl[1:5] <- lapply(pl[1:5], \(p) p + theme(legend.position = "none"))      # Merkato has every class, so it supplies the legend
save_map(wrap_plots(pl, ncol = 3, guides = "collect") + plot_annotation(title = "Fire: exposed buildings, assets and access inside each 1 km buffer", subtitle = "Blue outline: site. Dark lines: main roads wide enough for engines. Hydrants are not in any open dataset", theme = theme_map(13),
  caption = "Google Open Buildings v3, OpenStreetMap (ODbL), WorldPop 2025. Assets are only those mapped in OpenStreetMap. Site outlines from your own 6_LOCATIONS file (AI University = ICT Park); building footprints predate the new campus."), "13_fire_assets_six_sites.png", 14, 10)
