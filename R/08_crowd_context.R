# =============================================================================
# 08_crowd_context.R  -  crowd / pedestrian exposure map and six site context maps
# =============================================================================
source("R/00_setup.R")
rd <- function(f, ...) st_read(file.path(PRO, f), quiet = TRUE, ...) |> st_transform(CRS_M)
city <- rd("boundaries.gpkg") |> filter(admin_level == "4", name == "Addis Ababa"); bb <- city_box()
roads <- rd("roads.gpkg"); major <- roads |> filter(grepl("motorway|trunk|primary|secondary|tertiary", highway)); wat <- rd("water.gpkg"); lrt <- wat |> filter(railway == "light_rail")
fac <- rd("facilities.gpkg", layer = "points"); fpo <- rd("facilities.gpkg", layer = "polygons"); cr <- rd("crashes_clean.gpkg")
# ---- Crowd: where people live and gather, and where pedestrians are hurt ----------
tm <- rast(ext(bb[1], bb[3], bb[2], bb[4]), res = 100, crs = "EPSG:32637"); pop <- rast(file.path(PRO, "pop2025_100m.tif")); pop <- project(pop / cellSize(pop, unit = "ha"), tm, "bilinear")
dp <- rdf(mask(pop, vect(city)), 1e6); dp$c <- cut(dp$v, c(-1, 25, 75, 150, 300, 1e5), labels = pn <- c("Under 25","25-75","75-150","150-300","Over 300"))
gk <- c("Market" = "marketplace", "Stadium" = "stadium", "University / college" = "university"); gp <- bind_rows(fac |> filter(amenity == "marketplace") |> mutate(k = "Market"), fac |> filter(leisure == "stadium") |> mutate(k = "Stadium"), fac |> filter(amenity == "university") |> mutate(k = "University"))
gp <- gp[city, ]
frame <- list(geom_sf(data = major, colour = alpha("grey20", .35), linewidth = .2), geom_sf(data = city, fill = NA, colour = "grey30", linewidth = .5))
p1 <- ggplot() + geom_raster(data = dp, aes(x, y, fill = c)) + scale_fill_manual(values = setNames(c("#F7FBFF","#C6DBEF","#6BAED6","#2171B5","#08306B"), pn), name = "Residents per ha") + frame + geom_sf(data = lrt, colour = "#6A3D9A", linewidth = .7) +
  geom_sf(data = gp, aes(shape = k), size = 2, colour = "#D94801", stroke = 1) + scale_shape_manual(values = c(Market = 15, Stadium = 17, University = 4), name = "Gathering places") + site_layer(2.8) + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.86, .24)) + labs(title = "Where people live and gather", subtitle = "Purple line: light rail. WorldPop 2025 modelled residents, not event crowds")
pk <- cr |> filter(type == "Vehicle-pedestrian", ksi); k <- rasterize(vect(pk), tm, fun = "count", background = 0); f <- focalMat(tm, 350, "Gauss"); f <- f / sum(f); k <- focal(k, f, "sum", na.rm = TRUE) * 100   # per km2
dk <- rdf(mask(k, vect(city)), 1e6) |> filter(v > 1); dk$c <- cut(dk$v, c(0, 5, 10, 20, 30, 1e3), labels = kn <- c("1-5","5-10","10-20","20-30","Over 30"))
p2 <- ggplot() + geom_sf(data = city, fill = "white", colour = NA) + geom_raster(data = dk, aes(x, y, fill = c)) + scale_fill_manual(values = setNames(c("#FEE5D9","#FCAE91","#FB6A4A","#DE2D26","#7F0000"), kn), name = "Per km2 per year", drop = FALSE) + frame + site_layer(2.8) + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.86, .17)) +
  labs(title = "Where pedestrians are killed or seriously hurt", subtitle = sprintf("%s pedestrian records: %.0f%% of all fatal and serious crashes", comma(nrow(pk)), 100 * nrow(pk) / sum(cr$ksi)))
save_map((p1 | p2) + plot_annotation(title = "Crowd and pedestrian exposure", subtitle = "Priority 2 layer. No forecast of delegate numbers per site is made", theme = theme_map(13), caption = "WorldPop 2025, OpenStreetMap (ODbL), police crash records for Ethiopian year 2015 (Sept 2022 - Sept 2023)."), "20_crowd_pedestrian_exposure.png", 15, 8.6)

# ---- Six context maps ----------------------------------------------------------------
bl <- st_read(file.path(PRO, "buildings.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
key <- c(School = "school", "Hospital / clinic" = "hospital", "Hospital / clinic" = "clinic", Fuel = "fuel", Market = "marketplace", Police = "police", "Fire station" = "fire_station"); un <- unique(names(key))
fac$kind <- factor(names(key)[match(fac$amenity, key)], un); fk <- fac |> filter(!is.na(kind))
context_map <- function(i, base = 11, title = TRUE) { bf <- buffers[i, ]; fr <- st_buffer(bf, 250); cut_ <- function(x) suppressWarnings(st_intersection(x, st_as_sfc(st_bbox(fr)))); b <- st_bbox(fr); names(b) <- c("xmin","ymin","xmax","ymax")
  m <- cut_(major); nm <- m |> filter(!is.na(name), !grepl("[^ -~]", name)) |> group_by(name) |> summarise() |> mutate(L = as.numeric(st_length(geom))) |> arrange(desc(L)) |> head(7); np <- suppressWarnings(st_point_on_surface(nm)); np <- if (nrow(nm)) data.frame(name = nm$name, X = st_coordinates(np)[, 1], Y = st_coordinates(np)[, 2]) else data.frame(name = character(), X = numeric(), Y = numeric()); kk <- fk[bf, ]; kp <- data.frame(kind = kk$kind, X = st_coordinates(kk)[, 1], Y = st_coordinates(kk)[, 2])
  ggplot() + geom_sf(data = cut_(fpo |> filter(leisure %in% c("park","garden","pitch"))), fill = "#C7E9C0", colour = NA) + geom_sf(data = cut_(wat |> filter(!is.na(waterway))), colour = "#6BAED6", linewidth = .5) + geom_sf(data = cut_(roads), colour = "grey78", linewidth = .25) + geom_sf(data = bl[bf, ], fill = "#C9BFB2", colour = NA) +
    geom_sf(data = m, colour = "#4D4D4D", linewidth = .9) + geom_sf(data = cut_(lrt), colour = "#6A3D9A", linewidth = 1) + geom_sf(data = bf, fill = NA, colour = "#D95F02", linewidth = .9) + geom_sf(data = sites[i, ], fill = alpha("#D95F02", .3), colour = "#D95F02", linewidth = 1) +
    geom_point(data = kp, aes(X, Y, shape = kind, colour = kind), size = 2.4, stroke = 1, show.legend = TRUE) + scale_shape_manual(values = setNames(c(1, 3, 17, 15, 18, 8), un), limits = un, drop = FALSE, name = "Mapped facilities") + scale_colour_manual(values = setNames(c("#08519C","#CB181D","black","#B15928","#1B7837","red"), un), limits = un, drop = FALSE, name = "Mapped facilities") +
    geom_text_repel(data = np, aes(X, Y, label = name), size = base / 4.1, fontface = "italic", bg.color = "white", bg.r = .18, seed = 1, max.overlaps = 30, min.segment.length = .3) + map_furniture(b, 1) + view(b) + theme_map(base) +
    labs(title = if (title) sprintf("Site context %d: %s", i, SITES_WKT$name[i]), subtitle = if (title) "Orange: site and 1 km buffer. Purple: light rail. Brown: buildings", caption = if (title) paste0("Site position. ", SITES_WKT$confidence[i], ".\nOpenStreetMap contributors (ODbL), Google Open Buildings v3 (about 2023 imagery). UTM 37N.")) }
if (!exists("CONTEXT_ONLY")) for (i in 1:6) save_map(context_map(i), sprintf("21_context_%d_%s.png", i, sites$code[i]), 10.5, 9.5)
