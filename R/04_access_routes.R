# =============================================================================
# 04_access_routes.R  -  congestion / access product (separate from crash hotspots)
#   A. modelled traffic pressure = where many trips must share little capacity
#   B. independent approach roads per site (minimum cut)
#   C. inter-site routes, alternatives and times   D. emergency access times
# All times are MODELLED from road class speeds. None is a measured time.
# =============================================================================
source("R/00_setup.R"); library(igraph, warn.conflicts = FALSE); set.seed(32)
filter <- dplyr::filter; select <- dplyr::select
roads <- st_read(file.path(PRO, "roads.gpkg"), quiet = TRUE); roads <- st_transform(roads, CRS_M)
bnd <- st_read(file.path(PRO, "boundaries.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
city <- bnd |> filter(admin_level == "4", name == "Addis Ababa")
fac <- st_read(file.path(PRO, "facilities.gpkg"), "points", quiet = TRUE) |> st_transform(CRS_M)
bb <- city_box()

# ---- Assumed speeds, km/h, and capacity (lanes per direction). EDIT with probe data.
# Anchored on field-measured averages for Megenagna-CMC: 22.6 km/h midday, 10.6 at peak (Sileshi 2019, AAU).
cls <- sub("_link", "", roads$highway)
v_day  <- c(motorway = 60, trunk = 35, primary = 23, secondary = 21, tertiary = 19, unclassified = 14, residential = 12, living_street = 8, service = 8)
v_peak <- c(motorway = 50, trunk = 18, primary = 11, secondary = 11, tertiary = 11, unclassified = 10, residential = 9,  living_street = 7, service = 7)
cap    <- c(motorway = 3, trunk = 3, primary = 2, secondary = 2, tertiary = 1, unclassified = .6, residential = .4, living_street = .3, service = .2)
major_cls <- names(v_day)[1:5]

# ---- Directed graph: shared OpenStreetMap vertices are the junctions ----------
xy <- st_coordinates(roads); w <- xy[, ncol(xy)]; key <- paste(round(xy[, 1], 1), round(xy[, 2], 1))
vid <- match(key, unique(key)); V <- xy[!duplicated(key), 1:2]
i <- which(w[-1] == w[-length(w)]); a <- vid[i]; b <- vid[i + 1]; way <- w[i]
len <- sqrt((xy[i, 1] - xy[i + 1, 1])^2 + (xy[i, 2] - xy[i + 1, 2])^2); ow <- roads$oneway[way]
fwd <- is.na(ow) | ow != "-1"; bwd <- is.na(ow) | ow != "yes"
ed <- data.frame(from = c(a[fwd], b[bwd]), to = c(b[fwd], a[bwd]), len = c(len[fwd], len[bwd]), way = c(way[fwd], way[bwd])) |> filter(from != to)
ed$cls <- cls[ed$way]; ed$t_day <- ed$len / (v_day[ed$cls] / 3.6); ed$t_peak <- ed$len / (v_peak[ed$cls] / 3.6)
g <- graph_from_data_frame(ed[, 1:2], TRUE, data.frame(name = seq_len(nrow(V)))); big <- components(g, "strong"); ok <- big$membership == which.max(big$csize)
okv <- which(ok); snap <- function(p) okv[dbscan::kNN(V[okv, ], 1, query = as.matrix(p)[, 1:2, drop = FALSE])$id[, 1]]
message(nrow(V), " nodes, ", nrow(ed), " links, ", round(100 * mean(ok)), "% in the connected network")

rm(xy, w, key, vid, a, b, way, len, ow, fwd, bwd); invisible(gc())

# ---- A. Modelled traffic pressure --------------------------------------------
# 300 origins ~ population, 300 destinations ~ building footprint, trips decay with time.
grid_xy <- function(r, n) { r <- if (is.lonlat(r)) project(r, rast(ext(vect(st_as_sfc(bb))), res = 100, crs = "EPSG:32637"), "average") else r
  r <- mask(r, vect(city)); d <- as.data.frame(r[[1]], xy = TRUE, na.rm = TRUE); d <- d[d[, 3] > 0, ]; as.matrix(d[sample(nrow(d), n, TRUE, d[, 3]), 1:2]) }
O <- snap(grid_xy(rast(file.path(PRO, "pop2025_100m.tif")), 300)); D <- unique(snap(grid_xy(rast(file.path(PRO, "buildings_100m.tif"))[[2]], 300)))
LF <- file.path(PRO, "modelled_load.rds")              # slow step (about 5 min): delete the file to recompute
if (file.exists(LF) && length(readRDS(LF)) == nrow(ed)) load <- readRDS(LF) else {
load <- numeric(nrow(ed))
for (o in O) { tt <- distances(g, o, D, weights = ed$t_day, mode = "out")[1, ] / 60
  p <- shortest_paths(g, o, D, weights = ed$t_day, mode = "out", output = "epath")$epath
  for (k in seq_along(D)) if (is.finite(tt[k])) { e <- as.integer(p[[k]]); load[e] <- load[e] + exp(-tt[k] / 25) } }
saveRDS(load, LF) }
ed$load <- 100 * load / max(load); ed$pressure <- ed$load / cap[ed$cls]
wp <- ed |> group_by(way) |> summarise(load = weighted.mean(load, len), pressure = weighted.mean(pressure, len))
roads$load <- 0; roads$load[wp$way] <- wp$load; roads$pressure <- 0; roads$pressure[wp$way] <- wp$pressure
roads$cls <- cls; mj <- roads |> filter(cls %in% major_cls)
L <- as.numeric(st_length(mj)); o <- order(-mj$pressure); cum <- cumsum(L[o]) / sum(L); mj$rk[o] <- cum
mj$band <- cut(mj$rk, c(0, .05, .10, .25, .5, 1), labels = c("Top 5%","Top 5-10%","Top 10-25%","Top 25-50%","Lower half"))
st_write(mj |> select(osm_id, name, highway, load, pressure, band), file.path(PRO, "access_bottlenecks.gpkg"), quiet = TRUE, delete_dsn = TRUE)
CR <- "Modelled from OpenStreetMap roads (ODbL), WorldPop 2025 and Google Open Buildings, with assumed class speeds."
bcol <- c("Top 5%"="#7A0177","Top 5-10%"="#C51B8A","Top 10-25%"="#F768A1","Top 25-50%"="#FBB4B9","Lower half"="grey80")
p1 <- ggplot() + geom_sf(data = city, fill = "white", colour = "grey40", linewidth = .5) + geom_sf(data = mj |> arrange(desc(rk)), aes(colour = band, linewidth = band)) +
  scale_colour_manual(values = bcol, name = "Pressure rank\n(share of road length)") + scale_linewidth_manual(values = c(1.9, 1.5, 1, .6, .35), name = "Pressure rank\n(share of road length)") +
  site_layer() + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.86, .2)) +
  labs(title = "Access bottleneck map: modelled traffic pressure", subtitle = "Trips that must use a road, divided by its lanes. Not a crash map and not measured congestion",
       caption = paste0(CR, "\nAbout 90,000 sampled origin-destination pairs. Validate with probe speeds or counts before operational use."))
save_map(p1, "09_access_bottlenecks.png")

# ---- B. Independent approach roads: directed minimum cut on major roads -------
em <- ed |> filter(cls %in% major_cls); gm <- graph_from_data_frame(rbind(em[, 1:2]), TRUE, data.frame(name = seq_len(nrow(V))))
cg <- components(gm, "strong"); core <- cg$membership == which.max(cg$csize); Vs <- st_as_sf(data.frame(V), coords = 1:2, crs = CRS_M)
mincut <- function(s) { din <- as.numeric(st_distance(Vs, sites[s, ])); near <- which(core & din < max(250, min(din[core]) + 50)); far <- which(core & din > 3000); n <- nrow(V)
  gx <- add_edges(add_vertices(gm, 2), rbind(c(rep(n + 1, length(near)), far), c(near, rep(n + 2, length(far)))), capacity = 1e6)
  cp <- E(gx)$capacity; cp[is.na(cp)] <- 1; out <- max_flow(gx, n + 1, n + 2, cp)$value
  gy <- add_edges(add_vertices(gm, 2), rbind(c(near, rep(n + 2, length(far))), c(rep(n + 1, length(near)), far)), capacity = 1e6)
  cp <- E(gy)$capacity; cp[is.na(cp)] <- 1; min(out, max_flow(gy, n + 2, n + 1, cp)$value) }
E(gm)$capacity <- 1; indep <- vapply(1:6, mincut, 0)

# ---- C. Inter-site routes and one alternative each (plus Bole airport) --------
air <- st_transform(st_sfc(st_point(c(38.7965, 8.9835)), crs = 4326), CRS_M)
P <- rbind(st_coordinates(site_pts), st_coordinates(air)); lab7 <- unname(c(site_label[sites$code], "Bole Airport")); PV <- snap(P)
Td <- distances(g, PV, PV, weights = ed$t_day, mode = "out") / 60; Tp <- distances(g, PV, PV, weights = ed$t_peak, mode = "out") / 60
rt <- list(); tab <- NULL; pr <- combn(7, 2)
for (q in seq_len(ncol(pr))) { s <- pr[1, q]; d <- pr[2, q]
  e1 <- as.integer(shortest_paths(g, PV[s], PV[d], weights = ed$t_day, output = "epath")$epath[[1]]); w2 <- ed$t_day; w2[e1] <- w2[e1] * 4
  e2 <- as.integer(shortest_paths(g, PV[s], PV[d], weights = w2, output = "epath")$epath[[1]])
  mk <- function(e, k) st_sf(from = lab7[s], to = lab7[d], kind = k, geometry = st_sfc(st_linestring(V[c(ed$from[e[1]], ed$to[e]), ]), crs = CRS_M))
  rt <- c(rt, list(mk(e1, "Fastest"), mk(e2, "Alternative")))
  tab <- rbind(tab, data.frame(from = lab7[s], to = lab7[d], km = round(sum(ed$len[e1]) / 1000, 1), min_daytime = round(sum(ed$t_day[e1]) / 60), min_peak = round(Tp[s, d]),
    alt_km = round(sum(ed$len[e2]) / 1000, 1), alt_min_daytime = round(sum(ed$t_day[e2]) / 60), shared_with_alt_pct = round(100 * sum(ed$len[e2][e2 %in% e1]) / sum(ed$len[e2])),
    pct_length_top10_pressure = round(100 * sum(ed$len[e1][ed$way[e1] %in% match(mj$osm_id[mj$rk <= .1], roads$osm_id)]) / sum(ed$len[e1])))) }
rt <- do.call(rbind, rt); st_write(rt, file.path(PRO, "intersite_routes.gpkg"), quiet = TRUE, delete_dsn = TRUE); write.csv(tab, file.path(TAB, "intersite_routes.csv"), row.names = FALSE); print(tab)
site_layer2 <- c(site_layer(), list(geom_sf(data = air, shape = 23, size = 3.6, fill = "#2166AC"), annotate("label", x = P[7, 1], y = P[7, 2] - 700, label = "Bole Airport", size = 3, fontface = "bold")))
p2a <- ggplot() + geom_sf(data = city, fill = "white", colour = "grey40", linewidth = .5) + geom_sf(data = mj, colour = "grey82", linewidth = .3) +
  geom_sf(data = rt |> arrange(kind), aes(colour = kind, linewidth = kind), alpha = .8) + scale_colour_manual(values = c(Fastest = "#08519C", Alternative = "#FD8D3C"), name = NULL) +
  scale_linewidth_manual(values = c(Fastest = 1.4, Alternative = .8), name = NULL) + site_layer2 + coord_sf(crs = CRS_M, datum = NA, xlim = bb[c(1, 3)] + c(6500, -3500), ylim = bb[c(2, 4)] + c(12500, -5500), expand = FALSE) +
  theme_map() + theme(legend.position = c(.12, .1)) + labs(title = "Routes between the six sites and the airport")
mt <- expand.grid(i = 1:7, j = 1:7) |> filter(i != j) |> mutate(day = Td[cbind(i, j)], peak = Tp[cbind(i, j)])
p2b <- ggplot(mt, aes(factor(j), factor(i, 7:1), fill = peak)) + geom_tile(colour = "white", linewidth = 1) + geom_text(aes(label = sprintf("%.0f / %.0f", day, peak), colour = peak > 45), size = 3.6, fontface = "bold", show.legend = FALSE) +
  scale_colour_manual(values = c("black","white")) + scale_x_discrete(labels = gsub(" ", "\n", lab7), position = "top") + scale_y_discrete(labels = rev(lab7)) + scale_fill_gradient(low = "#FFF7BC", high = "#993404", guide = "none") +
  theme_chart() + theme(panel.grid = element_blank()) + labs(x = NULL, y = NULL, title = "Modelled minutes: daytime / peak (row = from)")
save_map(p2a / p2b + plot_layout(heights = c(1.5, 1)) + plot_annotation(caption = paste0(CR, "\nSpeeds anchored on one field study (22.6 km/h midday, 10.6 km/h peak on Megenagna-CMC). Event closures and VIP movements are not included."), theme = theme_map()), "10_intersite_routes.png", 10, 13)

# ---- D. Emergency access ------------------------------------------------------
fs <- fac |> filter(amenity == "fire_station", !grepl("Council Office", name)); fs <- fs[!duplicated(cutree(hclust(dist(st_coordinates(fs)), "single"), h = 400)), ]
hp <- fac |> filter(amenity == "hospital"); hp <- hp[lengths(st_intersects(hp, city)) > 0, ]
near_t <- function(p, w, mode = "out") { v <- unique(snap(st_coordinates(p))); n <- nrow(V)      # one virtual source joined to all facilities
  gx <- add_edges(add_vertices(g, 1), if (mode == "out") rbind(n + 1, v) else rbind(v, n + 1)); distances(gx, n + 1, okv, weights = c(w, rep(1e-6, length(v))), mode = mode)[1, ] / 60 }
tf <- near_t(fs, ed$t_day); tfp <- near_t(fs, ed$t_peak); th <- near_t(hp, ed$t_day, "in")
tm <- rast(ext(bb[1], bb[3], bb[2], bb[4]), res = 100, crs = "EPSG:32637")
ras <- function(z) { r <- rasterize(V[okv, ], tm, z, fun = min); for (k in 1:4) r <- focal(r, 3, "mean", na.policy = "only", na.rm = TRUE); r }
R <- c(ras(tf), ras(tfp), ras(th)); names(R) <- c("fire_day_min","fire_peak_min","hospital_day_min"); writeRaster(R, file.path(PRO, "emergency_access_minutes.tif"), overwrite = TRUE)
tcol <- c("0-5"="#1A9850","5-10"="#A6D96A","10-15"="#FEE08B","15-25"="#F46D43","25+"="#A50026")
east <- bnd |> filter(admin_level == "6", name %in% c("Bole", "Yeka")) |> st_union() |> st_intersection(city)
pf <- function(k, pts, t) { d <- rdf(mask(R[[k]], vect(city)), 1e6); d$c <- cut(d$v, c(-1, 5, 10, 15, 25, 1e4), labels = names(tcol))
  ggplot() + geom_sf(data = city, fill = "white", colour = NA) + geom_raster(data = d, aes(x, y, fill = c)) + geom_sf(data = mj, colour = alpha("grey20", .35), linewidth = .2) + geom_sf(data = city, fill = NA, colour = "grey30", linewidth = .5) +
    (if (k == 1) list(geom_sf(data = east, fill = alpha("white", .62), colour = "black", linewidth = .5, linetype = "22"),
       annotate("label", x = 481500, y = 1006700, label = "Dashed area: Bole and Lemi Kura stations\nare not mapped. Times are upper limits", size = 3, fontface = "bold"))) +
    scale_fill_manual(values = tcol, name = "Minutes", drop = FALSE) + geom_sf(data = pts, shape = 24, fill = if (k == 3) "#2166AC" else "red", colour = "white", size = 2.6) + site_layer(2.8) + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.86, .17)) + labs(title = t) }
save_map((pf(1, fs, "From the nearest mapped fire station, daytime") | pf(3, hp, "To the nearest mapped hospital, daytime")) + plot_annotation(title = "Emergency access: modelled travel time",
  subtitle = "Travel time only. Excludes call handling, turnout and set-up. This is not measured response time", caption = paste0(CR, "\nOnly ", nrow(fs), " fire stations are mapped in OpenStreetMap. A 2025 study lists ten, including Bole and Lemi Kura (Sci. Rep. 15, s41598-025-96776-z), so times in the east are overstated."), theme = theme_map(13)), "11_emergency_access.png", 15, 8.6)

acc <- data.frame(code = sites$code, independent_major_approaches = indep, fire_min_day = round(tf[match(PV[1:6], okv)], 1), fire_min_peak = round(tfp[match(PV[1:6], okv)], 1), hospital_min_day = round(th[match(PV[1:6], okv)], 1),
  airport_min_day = round(Td[7, 1:6]), airport_min_peak = round(Tp[7, 1:6]))
acc$major_km_top10_pressure <- vapply(1:6, \(i) round(sum(as.numeric(st_length(suppressWarnings(st_intersection(mj[mj$rk <= .1, ], buffers[i, ]))))) / 1000, 1), 0)
acc$pct_major_top10_pressure <- vapply(1:6, \(i) round(100 * acc$major_km_top10_pressure[i] / (sum(as.numeric(st_length(suppressWarnings(st_intersection(mj, buffers[i, ]))))) / 1000), 1), 0)
write.csv(acc, file.path(TAB, "site_access.csv"), row.names = FALSE); print(acc)
