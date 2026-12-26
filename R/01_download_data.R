# =============================================================================
# 01_download_data.R  -  fetch every OPEN dataset for the Addis Ababa window
# No account or API key is needed. Files already present are skipped, so the
# script can be re-run safely. Delete a file in data/processed to refresh it.
# =============================================================================
source("R/00_setup.R")
options(timeout = 600)
setGDALconfig("GDAL_DISABLE_READDIR_ON_OPEN", "EMPTY_DIR")   # fast cloud-file reads
setGDALconfig("GDAL_CACHEMAX", "128"); setGDALconfig("CPL_VSIL_CURL_CACHE_SIZE", "33554432")
setGDALconfig("GDAL_HTTP_MAX_RETRY", "4"); setGDALconfig("GDAL_HTTP_RETRY_DELAY", "3")
aoi_ll  <- ext(AOI_LL[c("xmin","xmax","ymin","ymax")])
aoi_utm <- ext(project(as.polygons(aoi_ll, crs = "EPSG:4326"), paste0("EPSG:", CRS_M)))
have <- function(f) file.exists(file.path(PRO, f))
wr   <- function(r, f, dt = "FLT4S") writeRaster(r, file.path(PRO, f), overwrite = TRUE,
                                                 datatype = dt, gdal = "COMPRESS=DEFLATE")
get_json <- function(url, body = NULL) {
  h <- curl::new_handle(useragent = "addis-hazard-R/1.0", timeout = 120)
  if (!is.null(body)) { curl::handle_setheaders(h, "Content-Type" = "application/json")
                        curl::handle_setopt(h, postfields = body) }
  for (i in 1:5) { r <- try(curl::curl_fetch_memory(url, h), silent = TRUE)
    if (!inherits(r, "try-error") && r$status_code == 200)
      return(jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE))
    Sys.sleep(5 * i) }
  stop("Download failed: ", url)
}

# ---- 1. OpenStreetMap via the Overpass API (ODbL licence) --------------------
osm_get <- function(query, file) {
  f <- file.path(RAW, file); if (file.exists(f)) return(f)
  bb <- paste(AOI_LL[c("ymin","xmin","ymax","xmax")], collapse = ",")
  q  <- paste0("[out:xml][timeout:300][bbox:", bb, "];", query)
  for (i in 1:8) {
    h <- curl::new_handle(useragent = "addis-hazard-R/1.0", timeout = 200,
                          postfields = paste0("data=", curl::curl_escape(q)))
    srv <- c("https://overpass-api.de", "https://overpass.private.coffee")[(i - 1) %% 2 + 1]
    r <- try(curl::curl_fetch_disk(paste0(srv, "/api/interpreter"), f, h), silent = TRUE)
    if (!inherits(r, "try-error") && r$status_code == 200 &&
        any(grepl("<osm ", readLines(f, 3, warn = FALSE)))) { message("OK  ", file); return(f) }
    unlink(f); message("Overpass busy, retry ", i); Sys.sleep(5 * i)
  }
  stop("Overpass did not answer for ", file)
}
osm_lyr <- function(f, layer) st_read(f, layer = layer, quiet = TRUE) |> st_transform(CRS_M)
tag <- function(x, key) {                       # read one key from other_tags
  m <- regmatches(x, regexec(paste0('"', key, '"=>"([^"]*)"'), x)); vapply(m, \(z) if (length(z) > 1) z[2] else NA_character_, "") }

if (!have("roads.gpkg")) {
  f <- osm_get('way["highway"~"^(motorway|trunk|primary|secondary|tertiary|unclassified|residential|living_street|service|motorway_link|trunk_link|primary_link|secondary_link|tertiary_link)$"];(._;>;);out body;', "osm_roads.osm")
  r <- osm_lyr(f, "lines"); ot <- r$other_tags
  roads <- r |> transmute(osm_id, name = coalesce(tag(ot, "name:en"), name), highway,
                          oneway = tag(ot, "oneway"), lanes = as.numeric(tag(ot, "lanes")),
                          maxspeed = as.numeric(tag(ot, "maxspeed"))) |> st_set_geometry("geom")
  st_write(roads, file.path(PRO, "roads.gpkg"), quiet = TRUE, delete_dsn = TRUE)
}
if (!have("boundaries.gpkg")) {
  f <- osm_get('rel["boundary"="administrative"]["admin_level"~"^(4|6)$"];(._;>;);out body;', "osm_admin.osm")
  b <- osm_lyr(f, "multipolygons")
  b <- b |> transmute(osm_id, name = coalesce(tag(other_tags, "name:en"), name), admin_level) |> st_make_valid()
  st_write(b, file.path(PRO, "boundaries.gpkg"), quiet = TRUE, delete_dsn = TRUE)
}
if (!have("facilities.gpkg")) {
  f <- osm_get('(nwr["amenity"~"^(fire_station|fuel|hospital|clinic|school|university|college|marketplace|police|kindergarten)$"];nwr["emergency"="fire_hydrant"];nwr["landuse"~"^(industrial|retail)$"];nwr["power"="substation"];nwr["shop"="gas"];nwr["leisure"~"^(park|pitch|stadium|sports_centre|garden)$"];nwr["place"="square"];);(._;>;);out body;', "osm_facilities.osm")
  keys <- c("amenity","emergency","landuse","power","shop","leisure","place")
  one <- function(l) { x <- osm_lyr(f, l)
    for (k in keys) if (is.null(x[[k]])) x[[k]] <- tag(x$other_tags, k)
    if (is.null(x$osm_way_id)) x$osm_way_id <- NA_character_
    x <- st_make_valid(x)
    x |> mutate(area_m2 = as.numeric(st_area(x)), name = coalesce(tag(other_tags, "name:en"), name)) |>
      select(osm_id, osm_way_id, name, all_of(keys), area_m2) |> st_set_geometry("geom") }
  poly <- one("multipolygons"); pts <- one("points")
  pts  <- pts |> filter(if_any(all_of(keys), \(z) !is.na(z)))
  st_write(poly |> filter(if_any(all_of(keys), \(z) !is.na(z))), file.path(PRO, "facilities.gpkg"), "polygons", quiet = TRUE, delete_dsn = TRUE)
  st_write(bind_rows(pts, suppressWarnings(st_centroid(poly))) |> filter(if_any(all_of(keys), \(z) !is.na(z))),
           file.path(PRO, "facilities.gpkg"), "points", quiet = TRUE)
}
# ---- 1b. Google Open Buildings v3 (CC BY 4.0 / ODbL), whole city --------------
# Microsoft footprints were tried first and dropped: their release has a 1 km wide empty
# frame across Addis Ababa. One 1.6 GB file is streamed and only the city rows are kept.
if (!have("buildings.gpkg")) {
  con <- gzcon(curl::curl("https://storage.googleapis.com/open-buildings-data/v3/polygons_s2_level_4_gzip/165_buildings.csv.gz"))
  open(con, "rb"); invisible(readLines(con, 1))
  g <- rast(aoi_utm, res = 100, crs = paste0("EPSG:", CRS_M)); n_b <- init(g, 0); a_b <- init(g, 0); keep <- list()
  hull <- st_union(buffers)
  while (length(l <- readLines(con, 200000))) {
    l <- l[grepl("^(8\\.[89]|9\\.[01])[0-9]*,38\\.[6-9]", l)]; if (!length(l)) next
    d <- read.csv(text = l, header = FALSE, col.names = c("lat","lon","area_m2","conf","wkt","code"))
    d <- d[d$conf >= 0.664 & d$lon > AOI_LL["xmin"] & d$lon < AOI_LL["xmax"] & d$lat > AOI_LL["ymin"] & d$lat < AOI_LL["ymax"], ]   # 0.664 = published 80% precision
    if (!nrow(d)) next
    p <- st_as_sf(d[, c("lon","lat")], coords = 1:2, crs = 4326) |> st_transform(CRS_M); xy <- st_coordinates(p)
    n_b <- n_b + rasterize(xy, g, fun = "length", background = 0)
    a_b <- a_b + rasterize(xy, g, values = d$area_m2, fun = "sum", background = 0)
    hit <- lengths(st_intersects(p, hull)) > 0
    if (any(hit)) keep[[length(keep) + 1]] <- st_sf(area_m2 = d$area_m2[hit], geom = st_transform(st_as_sfc(d$wkt[hit], crs = 4326), CRS_M))
  }
  close(con)
  bs <- c(setNames(n_b, "n_buildings"), setNames(min(a_b / 1e4, 1), "footprint_frac"))
  wr(bs, "buildings_100m.tif")
  st_write(bind_rows(keep), file.path(PRO, "buildings.gpkg"), quiet = TRUE, delete_dsn = TRUE)
}
if (!have("water.gpkg")) {
  f <- osm_get('(way["waterway"~"^(river|stream|canal)$"];way["railway"~"^(light_rail|rail)$"];);(._;>;);out body;', "osm_water_rail.osm")
  w <- osm_lyr(f, "lines") |> transmute(name, waterway, railway = coalesce(if ("railway" %in% names(pick(everything()))) railway else NA_character_, tag(other_tags, "railway"))) |> st_set_geometry("geom")
  st_write(w, file.path(PRO, "water.gpkg"), quiet = TRUE, delete_dsn = TRUE)
}
if (!have("sites.gpkg")) {                          # freeze the site register
  st_write(sites, file.path(PRO, "sites.gpkg"), "sites", quiet = TRUE)
  st_write(buffers, file.path(PRO, "sites.gpkg"), "buffers_1km", quiet = TRUE)
}

# ---- 2. Terrain, land cover, population --------------------------------------
if (!have("dem30.tif")) {
  t <- function(n, e) sprintf("/vsicurl/https://copernicus-dem-30m.s3.amazonaws.com/Copernicus_DSM_COG_10_N%02d_00_E%03d_00_DEM/Copernicus_DSM_COG_10_N%02d_00_E%03d_00_DEM.tif", n, e, n, e)
  d <- merge(crop(rast(t(8, 38)), aoi_ll), crop(rast(t(9, 38)), aoi_ll)); names(d) <- "elev_m"
  wr(project(d, paste0("EPSG:", CRS_M), method = "bilinear", res = 30), "dem30.tif")
}
if (!have("worldcover10.tif")) {                    # ESA WorldCover 2021 v200, 10 m
  t <- "/vsicurl/https://esa-worldcover.s3.eu-central-1.amazonaws.com/v200/2021/map/ESA_WorldCover_10m_2021_v200_%s_Map.tif"
  w <- lapply(c("N06E036","N09E036"), \(k) crop(rast(sprintf(t, k)), aoi_ll))
  w <- merge(w[[1]], w[[2]]); wr(project(w, paste0("EPSG:", CRS_M), method = "near", res = 10), "worldcover10.tif", "INT1U")
}
if (!have("pop2025_100m.tif")) {                    # WorldPop R2025A constrained
  f <- file.path(tempdir(), "pop.tif")               # server has no range reads: fetch whole file (~160 MB)
  curl::curl_download("https://data.worldpop.org/GIS/Population/Global_2015_2030/R2025A/2025/ETH/v1/100m/constrained/eth_pop_2025_CN_100m_R2025A_v1.tif", f)
  p <- crop(rast(f), aoi_ll)
  names(p) <- "pop"; wr(p, "pop2025_100m.tif")
}

# ---- 3. Landsat 8/9 surface temperature, 25 Oct - 5 Dec, 2022-2026 -----------
if (!have("lst_nov_median.tif")) {
  PC <- "https://planetarycomputer.microsoft.com/api/stac/v1/search"
  key <- get_json("https://planetarycomputer.microsoft.com/api/sas/v1/token/landsat-c2-l2")$token
  feats <- list()
  for (y in 2022:2026) {
    b <- sprintf('{"collections":["landsat-c2-l2"],"bbox":[38.75,8.95,38.80,9.0],"datetime":"%d-10-25T00:00:00Z/%d-12-05T00:00:00Z","query":{"eo:cloud_cover":{"lt":25},"platform":{"in":["landsat-8","landsat-9"]}},"limit":50}', y, y)
    feats <- c(feats, get_json(PC, b)$features)
  }
  tmpl <- rast(aoi_utm, res = 30, crs = paste0("EPSG:", CRS_M))
  out <- list(); meta <- NULL
  for (f in feats) {
    rd <- function(a) crop(rast(paste0("/vsicurl/", f$assets[[a]]$href, "?", key)), aoi_utm, snap = "out")
    st <- rd("lwir11"); qa <- rd("qa_pixel")
    bad <- (qa %% 32) > 0                                   # bits 0-4: fill, dilated cloud, cirrus, cloud, shadow
    st[st == 0] <- NA
    lst <- mask(st * 0.00341802 + 149 - 273.15, bad, maskvalues = 1)
    lst <- resample(lst, tmpl, "bilinear"); names(lst) <- f$id
    out[[f$id]] <- file.path(tempdir(), paste0(f$id, ".tif")); writeRaster(lst, out[[f$id]], overwrite = TRUE)
    message(f$id); gc()
    meta <- rbind(meta, data.frame(scene = f$id, utc = f$properties$datetime,
                                   cloud = f$properties[["eo:cloud_cover"]],
                                   valid_pct = round(100 * global(!is.na(lst), "mean")[1, 1], 1),
                                   mean_lst = round(global(lst, "mean", na.rm = TRUE)[1, 1], 1)))
  }
  s <- rast(unlist(out)); med <- median(s, na.rm = TRUE); names(med) <- "lst_c"
  wr(med, "lst_nov_median.tif"); wr(sum(!is.na(s)), "lst_nov_count.tif", "INT1U")
  write.csv(meta, file.path(PRO, "landsat_scenes.csv"), row.names = FALSE)
}

# ---- 4. Sentinel-2 L2A, latest cloud-free November-season scene --------------
if (!have("ndvi20.tif")) {
  s2 <- function(tile, d, band) sprintf("/vsicurl/https://sentinel-cogs.s3.us-west-2.amazonaws.com/sentinel-s2-l2a-cogs/37/P/%s/%s/%d/S2%s_37P%s_%s_0_L2A/%s.tif",
                                        tile, substr(d, 2, 5), as.integer(substr(d, 6, 7)), substr(d, 1, 1), tile, substr(d, 2, 9), band)
  day <- "C20261029"                                 # satellite letter + date (29 Oct 2026, <0.2% cloud)
  t20 <- rast(aoi_utm, res = 20)                      # averaged to 20 m on disk: runs in 2 GB of memory
  get <- function(tl, b) { f <- tempfile(fileext = ".tif")
    x <- gdal_utils("warp", s2(tl, day, b), f, quiet = TRUE, options = c("-t_srs", "EPSG:32637", "-te", as.vector(ext(t20))[c(1, 3, 2, 4)],
      "-tr", 20, 20, "-r", "average", "-srcnodata", 0, "-dstnodata", 0, "-wm", 64, "-co", "COMPRESS=DEFLATE")); f }
  mos <- function(b) { r <- rast(c(get("DL", b), get("DK", b))); r[r <= 0] <- NA; mean(r, na.rm = TRUE) }
  red <- mos("B04"); nir <- mos("B08"); ndvi <- (nir - red) / (nir + red); names(ndvi) <- "ndvi"
  wr(ndvi, "ndvi20.tif")
}

# ---- 5. Sentinel-5P TROPOMI tropospheric NO2, every November 2022-2025 -------
if (!have("no2_nov.tif")) {
  B <- "https://meeo-s5p.s3.amazonaws.com/"
  lst <- function(day) { u <- paste0(B, "?list-type=2&max-keys=1000&prefix=COGT/OFFL/L2__NO2___/", format(day, "%Y/%m/%d"), "/")
    x <- rawToChar(curl::curl_fetch_memory(u)$content); k <- regmatches(x, gregexpr("<Key>[^<]*", x))[[1]]
    k <- sub("<Key>", "", k); k <- k[grepl("tropospheric_column_4326.tif$", k)]
    hh <- as.integer(sub(".*____[0-9]{8}T([0-9]{4}).*", "\\1", k)); k[hh >= 850 & hh <= 1130] }
  tm <- rast(aoi_ll + .1, res = 0.02, crs = "EPSG:4326"); sm <- init(tm, 0); n <- init(tm, 0)
  days <- unlist(lapply(2022:2025, \(y) as.character(seq(as.Date(paste0(y, "-11-01")), as.Date(paste0(y, "-11-30")), 1))))
  used <- 0
  for (d in days) for (k in lst(as.Date(d))) {
    v <- try({ a <- crop(rast(paste0("/vsicurl/", B, k)), tm, snap = "out")
               q <- crop(rast(paste0("/vsicurl/", B, sub("nitrogendioxide_tropospheric_column", "qa_value", k))), tm, snap = "out")
               a[a > 1e30 | a < -1e-3] <- NA; if (minmax(q)[2] > 1.01) q <- q / 100
               resample(mask(a, resample(q, a, "near") > 0.75, maskvalues = c(0, NA)), tm, "bilinear") * 1e6 }, silent = TRUE)
    if (inherits(v, "try-error") || is.na(global(v, "mean", na.rm = TRUE)[1, 1])) next
    ok <- !is.na(v); sm <- sm + ifel(ok, v, 0); n <- n + ok; used <- used + 1
  }
  no2 <- sm / ifel(n == 0, NA, n); names(no2) <- "no2_umol_m2"
  wr(c(no2, setNames(n, "n_overpass")), "no2_nov.tif"); message("TROPOMI overpasses used: ", used)
}

# ---- 6. Surface PM2.5: satellite-derived 1 km map + reference monitor --------
if (!have("pm25_2022.tif")) {                        # ACAG V6.GL.02.02 (AOD + model + monitors)
  u <- "/vsicurl/https://s3.us-west-2.amazonaws.com/v6.pm25.global/V6.02.02/GL/Annual/V6GL02.02.CNNPM25.Global.202201-202212.nc"
  stopifnot(xmin(rast(u)) < -179)                    # guards against a silent loss of georeferencing
  wr(setNames(crop(rast(u), aoi_ll + .05), "pm25"), "pm25_2022.tif")
}
if (!have("openaq_9714_pm25.csv")) {                 # US Embassy reference monitor via OpenAQ
  B <- "https://openaq-data-archive.s3.amazonaws.com/"; all <- list()
  for (y in 2021:2026) for (m in c("10","11","12")) {
    x <- rawToChar(curl::curl_fetch_memory(sprintf("%s?list-type=2&prefix=records/csv.gz/locationid=9714/year=%d/month=%s/", B, y, m))$content)
    for (k in sub("<Key>", "", regmatches(x, gregexpr("<Key>[^<]*", x))[[1]]))
      for (i in 1:6) { z <- curl::curl_fetch_memory(paste0(B, k))      # S3 answers 503 when hurried: wait and retry
        if (z$status_code == 200) { all[[k]] <- read.csv(text = rawToChar(memDecompress(z$content, "gzip"))); break }; Sys.sleep(2 * i) }
  }
  all <- bind_rows(all); stopifnot(nrow(all) > 1000)
  write.csv(all, file.path(PRO, "openaq_9714_pm25.csv"), row.names = FALSE)
}

# ---- 7. ERA5 hourly weather, every November 2021-2025 (Open-Meteo archive) ---
if (!have("era5_nov.csv")) {
  v <- c("temperature_2m","relative_humidity_2m","wind_speed_10m","shortwave_radiation",
         "direct_normal_irradiance","diffuse_radiation","wind_direction_10m")
  era <- lapply(2021:2025, \(y) { j <- jsonlite::fromJSON(rawToChar(curl::curl_fetch_memory(paste0(
    "https://archive-api.open-meteo.com/v1/archive?latitude=9.0&longitude=38.78&start_date=", y, "-11-01&end_date=", y,
    "-11-30&hourly=", paste(v, collapse = ","), "&wind_speed_unit=ms&timezone=Africa/Nairobi"))$content))
    d <- as.data.frame(j$hourly); d$grid_elev <- j$elevation; d })
  write.csv(bind_rows(era), file.path(PRO, "era5_nov.csv"), row.names = FALSE)
}

# ---- 8. VIIRS thermal detections 2022-2025 (NASA FIRMS) ----------------------
if (!have("viirs_fires.csv")) {
  f <- lapply(2022:2025, \(y) { d <- read.csv(sprintf("https://firms.modaps.eosdis.nasa.gov/data/country/viirs-snpp/%d/viirs-snpp_%d_Ethiopia.csv", y, y))
    d |> filter(longitude > AOI_LL["xmin"], longitude < AOI_LL["xmax"], latitude > AOI_LL["ymin"], latitude < AOI_LL["ymax"]) |>
      mutate(across(everything(), as.character)) })
  write.csv(bind_rows(f), file.path(PRO, "viirs_fires.csv"), row.names = FALSE)
}
message("All open data ready in ", PRO)

# ---- 6. Flood inputs: whole Akaki catchment (larger than the city window) --------------
CATCH_LL <- ext(38.55, 39.12, 8.78, 9.27)
if (!have("fabdem30.tif")) {                       # FABDEM V1-2: Copernicus DEM with buildings and trees removed (CC BY-NC-SA 4.0)
  z <- "/vsizip/{/vsicurl/https://data.bris.ac.uk/datasets/s5hqmjcdj8yo2ibzi9b4ew3sn/N00E030-N10E040_FABDEM_V1-2.zip}/"
  d <- lapply(c("N08E038","N09E038","N08E039","N09E039"), \(t) crop(rast(paste0(z, t, "_FABDEM_V1-2.tif")), CATCH_LL))
  d <- do.call(merge, d); d[d < -100] <- NA; names(d) <- "ground_m"
  wr(project(d, paste0("EPSG:", CRS_M), method = "bilinear", res = 30), "fabdem30.tif")
}
if (!have("worldcover30_catchment.tif")) {         # share-preserving 30 m sample of the 10 m map
  t <- "/vsicurl/https://esa-worldcover.s3.eu-central-1.amazonaws.com/v200/2021/map/ESA_WorldCover_10m_2021_v200_%s_Map.tif"
  g <- rast(file.path(PRO, "fabdem30.tif"))
  w <- lapply(c("N06E036","N09E036","N06E039","N09E039"), \(k) { r <- crop(rast(sprintf(t, k)), CATCH_LL); aggregate(r, 3, "modal") })
  wr(project(do.call(merge, w), g, method = "near"), "worldcover30_catchment.tif", "INT1U")
}
if (!have("soil_texture250.tif")) {                # ISRIC SoilGrids 2.0, topsoil clay and sand, g/kg (CC BY 4.0)
  g <- aggregate(rast(file.path(PRO, "fabdem30.tif")), 8)
  s <- lapply(c("clay","sand"), \(v) { r <- rast(sprintf("/vsicurl/https://files.isric.org/soilgrids/latest/data/%s/%s_0-5cm_mean.vrt", v, v))
    b <- ext(project(as.polygons(CATCH_LL, crs = "EPSG:4326"), crs(r))); project(crop(r, extend(b, 1000)), g) })
  s <- do.call(c, s); names(s) <- c("clay","sand"); wr(s, "soil_texture250.tif")
}
if (!have("rain_gauge_bole.csv")) {                # NOAA GHCN-Daily, Addis Ababa Bole, station ET000063450 (public domain)
  f <- file.path(tempdir(), "g.csv.gz"); curl::curl_download("https://www.ncei.noaa.gov/pub/data/ghcn/daily/by_station/ET000063450.csv.gz", f)
  g <- read.csv(gzfile(f), header = FALSE, colClasses = "character")
  g <- g[g$V3 == "PRCP" & g$V6 == "", ]             # drop values that failed NOAA quality checks
  write.csv(data.frame(date = as.Date(g$V2, "%Y%m%d"), rain_mm = as.numeric(g$V4) / 10), file.path(PRO, "rain_gauge_bole.csv"), row.names = FALSE)
}
