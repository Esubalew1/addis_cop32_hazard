# =============================================================================
# 15_interactive_map.R  -  one self-contained web map of all results
# Reads the outputs of scripts 03-14 and writes Addis_COP32_Interactive_Map.html.
# All results, Leaflet 1.9.4 (BSD-2) and the page itself are inside that one file.
# Six base maps are built in and need no internet; the online ones are extras. Page design: web/template.html
# =============================================================================
source("R/00_setup.R"); for (p in c("jsonlite", "png")) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
rd <- function(f, ...) st_read(file.path(PRO, f), quiet = TRUE, ...) |> st_transform(CRS_M)
TB <- function(f) read.csv(file.path(TAB, f), encoding = "UTF-8")
bnd <- rd("boundaries.gpkg"); city <- bnd |> filter(admin_level == "4", name == "Addis Ababa")

# ---- Vectors: lines and polygons as delta-coded integers (1e-5 degree, about 1 m) ----
num <- function(m) { v <- round(m[, 2:1, drop = FALSE] * 1e5); as.integer(t(rbind(v[1, ], diff(v)))) }
geo <- function(x, tol = 3) { g <- st_geometry(st_transform(if (tol > 0) st_simplify(x, dTolerance = tol) else x, 4326))
  lapply(g, \(k) { m <- st_coordinates(k); if (!nrow(m)) return(list()); L <- m[, -(1:2), drop = FALSE]; id <- do.call(paste, as.data.frame(L)); lapply(split(seq_along(id), factor(id, unique(id))), \(i) num(m[i, , drop = FALSE])) |> unname() }) }
pts <- function(x) { p <- st_coordinates(st_transform(x, 4326)); list(lat = round(p[, 2], 5), lon = round(p[, 1], 5)) }
blank <- function(x) ifelse(is.na(x), "", x)
D <- list(city = geo(city, 10)[[1]])
al <- function(l) st_read(file.path(PRO, "admin.gpkg"), layer = l, quiet = TRUE) |> st_transform(CRS_M)
ci <- al("city"); sc <- al("subcity"); wo <- al("woreda")
D$admin <- list(city = geo(ci, 2), sub = geo(sc, 6), woreda = geo(wo, 8), subname = sc$sub_city, woname = wo$name)
wat <- rd("water.gpkg"); D$river <- geo(wat |> filter(!is.na(waterway)), 8); D$lrt <- geo(wat |> filter(railway == "light_rail"), 5)

hz <- rd("crash_hazard_roads.gpkg"); D$hazard <- list(g = geo(hz), name = blank(hz$name), eb = round(hz$eb, 1), k = hz$haz)
bt <- rd("access_bottlenecks.gpkg"); D$press <- list(g = geo(bt), name = blank(bt$name), k = as.integer(factor(bt$band, c("Lower half", "Top 25-50%", "Top 10-25%", "Top 5-10%", "Top 5%"))))
hx <- rd("crash_hotspots_gi.gpkg"); gl <- c("Cold spot 99%", "Cold spot 95%", "Cold spot 90%", "Not significant", "Hot spot 90%", "Hot spot 95%", "Hot spot 99%")
D$hex <- list(g = geo(hx, 0), n = hx$n, ksi = hx$ksi, a = match(hx$gi_all, gl), s = match(hx$gi_ksi, gl)); stopifnot(!anyNA(D$hex$a), !anyNA(D$hex$s))

# crashes: one entry per place; each crash is one number = severity + 4 x type + 20 x time of day
cr <- rd("crashes_clean.gpkg"); p <- pts(cr); sv <- match(cr$severity, c("Property", "Slight", "Serious", "Fatal")) - 1L
ty <- match(cr$type, c("Vehicle-vehicle", "Vehicle-pedestrian", "Fixed object", "Passenger", "Other")) - 1L
tm <- ifelse(cr$time_ok, findInterval(cr$hour, c(6, 10, 16, 20)) + 1L, 0L); stopifnot(!anyNA(c(sv, ty, tm)))
key <- paste(p$lat, p$lon); u <- !duplicated(key); D$crash <- list(lat = p$lat[u], lon = p$lon[u], c = lapply(unname(split(sv + 4L * ty + 20L * tm, factor(key, key[u]))), I))   # I() keeps single crashes as lists
stopifnot(sum(lengths(D$crash$c)) == 22741)

j <- TB("top25_junction_hotspots.csv"); D$junc <- j |> transmute(rank, lat, lon, roads = gsub("getasew ", "", blank(roads)), crashes, ksi, fatal, pedestrian, note = blank(note))
rt <- rd("intersite_routes.gpkg"); ri <- TB("intersite_routes.csv"); m <- match(paste(rt$from, rt$to), paste(ri$from, ri$to)); alt <- rt$kind != "Fastest"
D$route <- list(g = geo(rt, 4), from = rt$from, to = rt$to, alt = as.integer(alt), km = ifelse(alt, ri$alt_km[m], ri$km[m]), day = ifelse(alt, ri$alt_min_daytime[m], ri$min_daytime[m]), peak = ifelse(alt, NA, ri$min_peak[m]))
D$monitor <- TB("proposed_air_monitors.csv"); D$flood <- TB("flood_reported_places.csv") |> transmute(place, date, lat, lon, source, hit = as.integer(flooded_within_300m))
fac <- rd("facilities.gpkg", layer = "points"); fac <- fac[city, ]
fs <- fac |> filter(amenity == "fire_station", !grepl("Council Office", name)); fs <- fs[!duplicated(cutree(hclust(dist(st_coordinates(fs)), "single"), h = 400)), ]
f2 <- bind_rows(fs, fac |> filter(amenity %in% c("hospital", "clinic", "school", "fuel", "marketplace", "police", "university"))); D$fac <- c(pts(f2), list(k = f2$amenity, name = blank(f2$name)))

# ---- Sites, scores and actions -------------------------------------------------------------
sr <- TB("site_register.csv"); rs <- TB("risk_matrix_scores.csv"); src <- readLines("R/10_risk_summary.R", encoding = "UTF-8")
act <- function(k) { l <- grep(paste0("^  ", k, " = c\\("), src, value = TRUE); stopifnot(length(l) == 1); gsub('"', "", regmatches(l, gregexpr('"[^"]*"', l))[[1]]) |> gsub(pattern = "on this sheet", replacement = "for this site") }
# ---- Hotels for COP32 guests and woreda boundaries (script 12) ------------------------------
wd <- rd("woredas.gpkg"); D$woreda <- list(g = geo(wd, 20), sub = wd$sub_city, w = wd$woreda, n = as.integer(wd$hotels), a = wd$area_km2)
ho <- rd("hotels.gpkg"); hp <- pts(ho)
D$hotel <- list(lat = hp$lat, lon = hp$lon, no = ho$no, name = ho$name, star = ifelse(is.na(ho$star), 0L, as.integer(ho$star)),
  phone = blank(ho$phone), email = blank(ho$email), web = blank(ho$website),
  weburl = ifelse(!is.na(ho$website) & grepl("^https://", ho$website), ho$website, ""),
  sub = blank(ho$sub_city), wd = blank(ho$woreda), site = blank(ho$nearest_site), km = ho$nearest_km,
  in1 = blank(ho$in_1km), note = blank(ho$note))
stopifnot(nrow(ho) == 194, all(nzchar(D$hotel$name)))

rur <- read.csv(file.path(TAB, "site_runoff.csv")); vul <- read.csv(file.path(TAB, "site_flood_vulnerability.csv"))
D$sites <- lapply(1:6, \(i) { k <- sites$code[i]; r <- rs[rs$code == k, ]; ru <- rur[rur$code == k, ]; vu <- vul[vul$code == k, ]; list(code = k, name = sr$name[i], short = unname(site_label[k]), conf = sr$confidence[i], lat = sr$lat[i], lon = sr$lon[i],
  g = geo(sites[i, ], 0)[[1]], b = geo(buffers[i, ], 0)[[1]], risk = r |> transmute(h = hazard, L, C, s = score, basis = basis), act = act(k),
  run = list(share = ru$share_of_storm_that_runs_off, mm = ru$mean_runoff_mm, m3 = ru$runoff_million_m3, deep = ru$deepest_water_m, fl = ru$share_flooded_25y_pct),
  vul = list(mean = vu$mean_index_in_buffer, max = vu$max_index_in_buffer, hot = vu$hotspot_hexes_in_buffer)) })

# ---- Rasters: classes painted into small images in web map projection ------------------------
paint <- function(r, brk, cols, labs, res = NULL, rules = NULL) { v <- vect(city)
  k <- if (is.null(rules)) classify(r, cbind(head(brk, -1), brk[-1], seq_along(cols)), right = FALSE, others = NA) else r
  g <- project(k, "EPSG:3857", method = "near", res = if (is.null(res)) mean(terra::res(r)) * 1.0125 else res); g <- mask(g, project(v, "EPSG:3857")); g <- trim(g)
  a <- as.matrix(g, wide = TRUE); q <- col2rgb(cols) / 255; o <- array(0, c(dim(a), 4)); ok <- !is.na(a); for (b in 1:3) { z <- matrix(0, nrow(a), ncol(a)); z[ok] <- q[b, a[ok]]; o[, , b] <- z }; o[, , 4] <- ok * 1
  f <- tempfile(fileext = ".png"); png::writePNG(o, f); e <- as.vector(ext(g)); c2 <- st_coordinates(st_transform(st_sfc(st_point(e[c(1, 3)]), st_point(e[c(2, 4)]), crs = 3857), 4326))
  out <- list(png = paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(f, "raw", file.size(f)))), b = list(c2[1, 2:1], c2[2, 2:1]), cols = unname(cols), labs = labs); out$png <- gsub("\n", "", out$png); message(round(nchar(out$png) / 1e3), " kB"); invisible(gc()); out }
R <- list(); P <- function(f, l = 1) rast(file.path(PRO, f))[[l]]
kd <- P("crash_kde.tif"); R$kde <- paint(kd, c(10, 25, 50, 100, 200, 1e5), c("#FED976", "#FEB24C", "#FD8D3C", "#E31A1C", "#800026"), c("10-25", "25-50", "50-100", "100-200", "Over 200"))
tc <- c("#1A9850", "#A6D96A", "#FEE08B", "#F46D43", "#A50026"); tl <- c("Under 5 min", "5-10 min", "10-15 min", "15-25 min", "Over 25 min")
for (k in c("fire_day_min", "fire_peak_min", "hospital_day_min")) R[[k]] <- paint(P("emergency_access_minutes.tif", k), c(-1, 5, 10, 15, 25, 1e4), tc, tl)
fif <- function(r) { q <- quantile(values(r), c(0, .2, .4, .6, .8, 1), na.rm = TRUE); q[c(1, 6)] <- c(-1, 9); q }; fl <- c("Lowest fifth", "Low", "Middle", "High", "Highest fifth")
s <- P("fire_screening_100m.tif", "spread_index"); R$spread <- paint(s, fif(s), c("#FFFFB2", "#FECC5C", "#FD8D3C", "#F03B20", "#A50F15"), fl)
s <- P("fire_screening_100m.tif", "response_index"); R$response <- paint(s, fif(s), c("#F2F0F7", "#CBC9E2", "#9E9AC8", "#756BB1", "#54278F"), fl)
R$lst <- paint(P("lst_anomaly.tif"), c(-99, -3, -1, 1, 3, 99), c("#2166AC", "#92C5DE", "#F7F7F7", "#F4A582", "#B2182B"), c("Over 3 °C cooler", "1-3 °C cooler", "Within 1 °C", "1-3 °C hotter", "Over 3 °C hotter"))
R$shade <- paint(P("shade_gap_100m.tif", "shade_gap_class"), c(.5, 1.5, 2.5, 3.5), c("#A6DBA0", "#FEE08B", "#D73027"), c("Built-up, has trees or greenery", "Few trees, not hotter than city", "Few trees and hotter than city"))
R$no2 <- paint(P("no2_nov.tif"), c(0, 10, 15, 20, 30, 1e3), c("#FEEBE2", "#FBB4B9", "#F768A1", "#C51B8A", "#7A0177"), c("Under 10", "10-15", "15-20", "20-30", "Over 30"), res = 250)
R$pm25 <- paint(P("pm25_2022.tif"), c(0, 22, 25, 28, 31, 1e3), c("#FFFFD4", "#FED98E", "#FE9929", "#D95F0E", "#993404"), c("Under 22", "22-25", "25-28", "28-31", "Over 31"), res = 250)
R$near <- paint(P("near_road_indicator.tif"), c(.05, .2, .5, 1.01), c("#FEE391", "#FE9929", "#993404"), c("Low", "Middle", "High"))
R$floodclass <- paint(P("flood_hazard_class.tif"), c(1.5, 2.5, 3.5, 4.5, 5.5), c("#C7E3C0", "#6BAED6", "#2171B5", "#08306B"), c("Low ground by a stream", "100-year storm", "25-year storm", "5-year storm"))
for (k in c("rp5", "rp25", "rp100", "rp5_blocked")) R[[k]] <- paint(P("flood_depth_30m.tif", k), c(.2, .5, 1, 2, 99), c("#BDD7E7", "#6BAED6", "#2171B5", "#08306B"), c("0.2-0.5 m", "0.5-1 m", "1-2 m", "Over 2 m"))
tt <- P("shade_gap_100m.tif"); pop <- P("pop2025_100m.tif"); pop <- project(pop / cellSize(pop, unit = "ha"), tt, "bilinear")
R$pop <- paint(pop, c(1, 25, 75, 150, 300, 1e5), c("#EFF3FF", "#C6DBEF", "#6BAED6", "#2171B5", "#08306B"), c("Under 25", "25-75", "75-150", "150-300", "Over 300"))
R$runcoef <- paint(P("runoff_coefficient.tif"), c(-.01, .2, .35, .5, .65, 1.01),
  c("#F7FBFF", "#C6DBEF", "#6BAED6", "#2171B5", "#08306B"), c("Under 0.20", "0.20-0.35", "0.35-0.50", "0.50-0.65", "Over 0.65"))
R$runoff25 <- paint(P("runoff_depth_mm.tif", "rp25"), c(-1, 10, 20, 30, 40, 1e3),
  c("#F7FBFF", "#C6DBEF", "#6BAED6", "#2171B5", "#08306B"), c("Under 10 mm", "10-20 mm", "20-30 mm", "30-40 mm", "Over 40 mm"))
R$vuln <- paint(P("flood_vulnerability.tif"), c(-1, .01, 1, 3, 7, 1e4),
  c("#EFEFEF", "#FCC5C0", "#FA9FB5", "#DD3497", "#7A0177"), c("No modelled flooding", "Under 1", "1-3", "3-7", "Over 7"))
vg <- st_read(file.path(PRO, "flood_vulnerability_gi.gpkg"), quiet = TRUE) |> st_transform(CRS_M) |> filter(grepl("^Hot", cls))
cl8 <- c("Hot spot, 90%", "Hot spot, 95%", "Hot spot, 99%")
D$vgi <- list(g = geo(vg, 3), k = match(vg$cls, cl8), gi = round(vg$gi, 2), q = signif(vg$q, 2), v = round(vg$v, 1), n = as.integer(vg$n))
stopifnot(!anyNA(D$vgi$k))
k <- rasterize(vect(cr |> filter(type == "Vehicle-pedestrian", ksi)), tt, fun = "count", background = 0); f <- focalMat(tt, 350, "Gauss"); f <- f / sum(f); k <- focal(k, f, "sum", na.rm = TRUE) * 100
R$ped <- paint(k, c(1, 5, 10, 20, 30, 1e3), c("#FEE5D9", "#FCAE91", "#FB6A4A", "#DE2D26", "#7F0000"), c("1-5", "5-10", "10-20", "20-30", "Over 30")); D$r <- R

# ---- Built-in base maps (no internet needed when the page is used) ---------------------------
# Roads, parks, rivers: OpenStreetMap. Water: WorldCover. Satellite: Sentinel-2, 29 Oct 2026. Relief: Copernicus DEM.
cl <- c(motorway = 1, trunk = 1, primary = 2, secondary = 3, tertiary = 4, residential = 5, unclassified = 5, living_street = 5, service = 6)
rd_ <- rd("roads.gpkg"); rd_$k <- unname(cl[sub("_link", "", rd_$highway)]); stopifnot(!anyNA(rd_$k)); rd_ <- rd_[order(-rd_$k), ]
D$road <- list(g = lapply(geo(rd_), \(z) z[[1]]), k = rd_$k)
nm <- rd_ |> filter(!is.na(name), !grepl("_link", highway), k < 6) |> group_by(name) |> summarise(k = min(k)); gm <- st_geometry(nm)
nm <- lapply(seq_along(gm), \(i) { x <- gm[i]; if (inherits(x[[1]], "MULTILINESTRING")) x <- st_cast(st_line_merge(x), "LINESTRING"); L <- as.numeric(st_length(x)); o <- which(L > 150); if (!length(o)) return(NULL); st_sf(name = nm$name[i], k = nm$k[i], L = L[o], geometry = x[o]) }) |> bind_rows() |> arrange(k, desc(L))
D$rname <- list(g = lapply(geo(nm, 6), \(z) z[[1]]), k = nm$k, n = nm$name)
D$park <- geo(rd("facilities.gpkg", layer = "polygons") |> filter(leisure %in% c("park", "garden", "pitch", "stadium")), 4) |> unlist(recursive = FALSE)
w <- as.polygons(ifel(P("worldcover10.tif") == 80, 1, NA)) |> disagg(); w <- st_as_sf(w[expanse(w) > 5000, ]); D$water <- geo(w, 8) |> unlist(recursive = FALSE)
dem3 <- project(P("dem30.tif"), "EPSG:3857", res = 20, method = "bilinear"); dem3 <- focal(dem3, 3, "mean", na.rm = TRUE)
ct <- st_as_sf(as.contour(aggregate(focal(P("dem30.tif"), 5, "mean", na.rm = TRUE), 2), levels = seq(2000, 3400, 50))) |> st_set_crs(CRS_M) |> st_cast("MULTILINESTRING") |> st_cast("LINESTRING"); ct <- ct[as.numeric(st_length(ct)) > 600, ]; D$contour <- list(g = lapply(geo(ct, 12), \(z) z[[1]]), h = ct$level)

box3 <- ext(project(as.polygons(ext(AOI_LL[c("xmin", "xmax", "ymin", "ymax")]), crs = "EPSG:4326"), "EPSG:3857"))
ll3 <- function(e) { e <- as.vector(e); x <- st_coordinates(st_transform(st_sfc(st_point(e[c(1, 3)]), st_point(e[c(2, 4)]), crs = 3857), 4326)); list(x[1, 2:1], x[2, 2:1]) }
jpg <- function(tif, name, q) { r <- rast(tif); e <- as.vector(ext(r)); nx <- ncol(r) %/% 2; ny <- nrow(r) %/% 2; k <- 0; out <- list()        # four parts, so phones can show them
  for (i in 0:1) for (j in 0:1) { k <- k + 1; W <- if (i) ncol(r) - nx else nx; H <- if (j) nrow(r) - ny else ny; f <- file.path(PRO, sprintf("basemap_%s_%d.jpg", name, k))
    gdal_utils("translate", tif, f, options = c("-of", "JPEG", "-co", paste0("QUALITY=", q), "-srcwin", i * nx, j * ny, W, H)); unlink(paste0(f, ".aux.xml"))
    out[[k]] <- ll3(ext(e[1] + i * nx * xres(r), e[1] + (i * nx + W) * xres(r), e[4] - (j * ny + H) * yres(r), e[4] - j * ny * yres(r))) }
  saveRDS(out, file.path(PRO, sprintf("basemap_%s.rds", name))) }
if (!file.exists(file.path(PRO, "basemap_satellite.rds"))) {
  src2 <- sprintf("/vsicurl/https://sentinel-cogs.s3.us-west-2.amazonaws.com/sentinel-s2-l2a-cogs/37/P/%s/2026/10/S2C_37P%s_20261029_0_L2A/TCI.tif", c("DL", "DK"), c("DL", "DK")); f <- tempfile(fileext = ".tif"); g <- tempfile(fileext = ".tif")
  gdal_utils("warp", src2, f, options = c("-t_srs", "EPSG:3857", "-te", as.vector(box3)[c(1, 3, 2, 4)], "-tr", 10, 10, "-r", "bilinear", "-srcnodata", "0", "-wm", 64, "-co", "COMPRESS=DEFLATE"))
  gdal_utils("translate", f, g, options = c("-scale", 8, 215, 0, 255, "-exponent", .78, "-a_nodata", "none", "-co", "COMPRESS=DEFLATE")); jpg(g, "satellite", 80) }
if (!file.exists(file.path(PRO, "basemap_relief.rds"))) {
  z <- crop(dem3, box3); sh <- shade(terrain(z * 1.6, "slope", unit = "radians"), terrain(z, "aspect", unit = "radians"), 42, 315); sh <- clamp(sh, 0, 1); sh[is.na(sh)] <- .67
  pal <- colorRamp(c("#C9DDB5", "#EDE9C4", "#E6CFA0", "#CBA980", "#B49A86", "#EFEDEA")); q <- pal(clamp((values(z)[, 1] - 2000) / 1200, 0, 1) |> (\(v) { v[is.na(v)] <- 0; v })()); m <- pmin(1.12, .45 + .82 * values(sh)[, 1])
  o <- rast(z, nlyrs = 3); values(o) <- pmin(255, round(q * m)); f <- tempfile(fileext = ".tif"); writeRaster(o, f, datatype = "INT1U"); jpg(f, "relief", 84) }
D$img <- lapply(c(sat = "satellite", relief = "relief"), \(n) list(b = readRDS(file.path(PRO, sprintf("basemap_%s.rds", n))), src = vapply(1:4, \(k) { f <- file.path(PRO, sprintf("basemap_%s_%d.jpg", n, k)); paste0("data:image/jpeg;base64,", gsub("\n", "", jsonlite::base64_enc(readBin(f, "raw", file.size(f))))) }, "")))
for (k in c("road", "rname", "park", "water", "contour", "img")) message(k, " ", round(object.size(jsonlite::toJSON(D[[k]])) / 1e3), " kB")

# ---- Assemble ----------------------------------------------------------------------------------
js <- gsub("</", "<\\/", as.character(jsonlite::toJSON(D, auto_unbox = TRUE, digits = 6, na = "null")), fixed = TRUE)
rf <- function(f) paste(readLines(file.path("web", f), encoding = "UTF-8", warn = FALSE), collapse = "\n")
h <- rf("template.html"); put <- function(h, tag, x) { s <- strsplit(h, tag, fixed = TRUE)[[1]]; stopifnot(length(s) == 2); paste0(s[1], x, s[2]) }
# logos: embedded so the file stays a single, self-contained document
b64 <- function(f) paste0("data:image/png;base64,", gsub("\n", "", jsonlite::base64_enc(readBin(f, "raw", file.size(f)))))
if (file.exists("web/logo_aafdrmc.png")) {
  h <- paste(strsplit(h, "/*LOGO_AAFDRMC*/", fixed = TRUE)[[1]], collapse = b64("web/logo_aafdrmc.png"))
  h <- paste(strsplit(h, "/*LOGO_COP32*/",   fixed = TRUE)[[1]], collapse = b64("web/logo_cop32.png"))
  message("logos embedded (AAFDRMC and COP32)")
}
h <- put(h, "/*LEAFLET_CSS*/", rf("leaflet-1.9.4.css")); h <- put(h, "/*LEAFLET_JS*/", gsub("//# sourceMappingURL=.*$", "", rf("leaflet-1.9.4.js"))); h <- put(h, "/*DATA*/", js)
con <- file("Addis_COP32_Interactive_Map.html", "wb"); writeBin(charToRaw(enc2utf8(h)), con); close(con); message("Interactive map: ", round(file.size("Addis_COP32_Interactive_Map.html") / 1e6, 1), " MB")
