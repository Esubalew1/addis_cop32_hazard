# =============================================================================
# 12_admin_boundaries.R  -  city, sub-city and woreda boundaries in one place
# SOURCE  1. Your own shapefiles, searched for under the COP 32 folder:
#            Addis_Ababa.shp  (or Addis_Ababa_city.shp)   city
#            AA_subcities.shp (or Subcity.shp)            sub-cities, 11 in the Sep 2022 file
#            AA_Woreda_Boundary.shp (or Woreda.shp)       woredas, fields Subcity / Subcity_1 / Woreda
#            These three were made in ArcGIS Desktop 10.8. The metadata sidecar files say:
#              Addis_Ababa.shp         WGS 1984 UTM zone 37N  (EPSG 32637)
#              AA_subcities.shp        Adindan  UTM zone 37N  (EPSG 20137, older datum)
#              AA_Woreda_Boundary.shp  same Sep 2022 campaign, assumed Adindan UTM 37N
#            When a .prj file is missing the code reads the coordinates and decides, so the
#            files still line up with the maps. If a level looks shifted against the satellite
#            imagery, the datum difference is the reason: set SHIFT_E / SHIFT_N below.
#         2. Otherwise the open sources already downloaded by scripts 01 and 11:
#            OpenStreetMap city and sub-city boundaries (ODbL) and the Addis Ababa
#            City Administration woreda file (public domain, via HDX).
# OUTPUT  data/processed/admin.gpkg with layers city, subcity, woreda, and tables/admin_sources.csv
# Line weights everywhere: city 3, sub-city 2, woreda 1 (set in R/00_setup.R as LWD_ADMIN).
# Point the script at your folder either by editing BND_ROOT, or with
#   Sys.setenv(COP32_ROOT = "C:/Users/HP/Desktop/COP 32"); source("R/12_admin_boundaries.R")
# =============================================================================
source("R/00_setup.R")

BND_ROOT <- Sys.getenv("COP32_ROOT", unset = "C:/Users/HP/Desktop/COP 32")
SHIFT_E  <- 0                       # metres, only if your files sit visibly east/west of the imagery
SHIFT_N  <- 0
PATTERNS <- list(city    = c("^Addis_Ababa\\.shp$", "^Addis_Ababa_city\\.shp$", "^AA_City_Boundary"),
                 subcity = c("^AA_subcities\\.shp$", "^Subcity\\.shp$", "^AA_City_Sub_City_Boundary"),
                 woreda  = c("^AA_Woreda_Boundary\\.shp$", "^Woreda\\.shp$", "^Wereda.*\\.shp$"))
DATUM   <- c(city = "WGS84", subcity = "Adindan", woreda = "Adindan")   # from the sidecar files
said <- function(...) message(format(Sys.time(), "[%H:%M:%S] "), ...)

# the files are in several folders under COP 32, so search the tree once per level
find_shp <- function(pats) {
  for (p in pats) {
    hit <- list.files(BND_ROOT, pattern = p, recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    hit <- hit[!grepl("/\\.", hit)]
    if (length(hit)) return(hit[1])
  }
  NA_character_
}

# ---- 1. Read a shapefile and guess which columns hold the names ---------------------------
# The three files are not expected to use the same column names, so the code looks for the
# usual spellings and, if there is none, takes the column with the longest text.
pick <- function(d, cand) {
  hit <- intersect(tolower(cand), tolower(names(d)))
  if (length(hit)) return(names(d)[match(hit[1], tolower(names(d)))])
  ch <- names(d)[sapply(st_drop_geometry(d), function(v) is.character(v) | is.factor(v))]
  if (!length(ch)) return(NA_character_)
  ch[which.max(sapply(st_drop_geometry(d)[ch], function(v) mean(nchar(as.character(v)), na.rm = TRUE)))]
}
read_bnd <- function(f, what) {
  d <- st_read(f, quiet = TRUE)
  if (is.na(st_crs(d))) {                          # no .prj: decide from the numbers
    d <- st_set_crs(d, guess_crs(d, DATUM[[what]]))
    said(what, ": no projection file, read as ", st_crs(d)$input)
  }
  d <- d[!st_is_empty(d), ]
  d <- st_make_valid(st_transform(d, 4326))
  said(what, ": ", nrow(d), " polygons from ", basename(f), " (fields: ", paste(names(d)[1:min(6, ncol(d) - 1)], collapse = ", "), ")")
  d
}

# ---- 0. Your own layers as GeoJSON, the export from the ArcGIS project -------------------
GJ <- c(city = "data/raw/boundary/city.geojson", subcity = "data/raw/boundary/subcity.geojson",
        woreda = "data/raw/boundary/woreda.geojson")
have_gj <- all(file.exists(GJ))
tidy_sc <- function(x) {
  x <- gsub("\\s*sub-?\\s*city\\s*$", "", trimws(as.character(x)), ignore.case = TRUE)
  x <- gsub("NifasSilk[ -]*Lafto|Nifas[ -]*Silk[ -]*Lafto", "Nefas Silk Lafto", x, ignore.case = TRUE)
  x <- gsub("^Gul+ele$", "Gulele", x, ignore.case = TRUE)
  x <- gsub("Kolfe[ -]*Keran(i)?yo", "Kolfe Keranio", x, ignore.case = TRUE)
  trimws(x)
}

FILES <- vapply(PATTERNS, find_shp, character(1))
said("searching ", BND_ROOT, ": ", sum(!is.na(FILES)), " of 3 boundary files found")
said("  ", paste(names(FILES), ifelse(is.na(FILES), "not found", basename(FILES)), sep = " = ", collapse = "; "))
use_local <- all(!is.na(FILES))

if (have_gj) {
  # fields in your export: city has Layer, sub-cities have Layer, woredas have Subcity, Woreda, Subcity_1
  said("using your own GeoJSON layers: ", paste(basename(GJ), collapse = ", "))
  ci <- st_read(GJ[["city"]],    quiet = TRUE) |> st_make_valid()
  sc <- st_read(GJ[["subcity"]], quiet = TRUE) |> st_make_valid()
  wd <- st_read(GJ[["woreda"]],  quiet = TRUE) |> st_make_valid()
  city <- ci |> transmute(name = "Addis Ababa")
  sub  <- sc |> transmute(sub_city = tidy_sc(Layer), name = sub_city)
  wor  <- wd |> transmute(woreda = trimws(as.character(Woreda)),
                          sub_city = tidy_sc(if ("Subcity_1" %in% names(wd)) Subcity_1 else Subcity))
  src <- "your own boundary layers (Addis_Ababa_city, AA_subcities, AA_Woreda_Boundary)"
} else if (use_local) {
  ci <- read_bnd(FILES["city"], "city")
  sc <- read_bnd(FILES["subcity"], "sub-city")
  wd <- read_bnd(FILES["woreda"], "woreda")
  if (SHIFT_E || SHIFT_N) {                       # optional manual datum correction, metres
    for (o in c("ci", "sc", "wd")) {
      g <- st_geometry(get(o)) + c(SHIFT_E, SHIFT_N)
      assign(o, st_set_geometry(get(o), g))
    }
    said("applied a manual shift of ", SHIFT_E, " m east and ", SHIFT_N, " m north")
  }
  cn  <- pick(ci, c("city_name", "name", "adm3_en", "region", "zone"))
  sn  <- pick(sc, c("subcity", "sub_city", "name", "subcity_name", "sc_name", "adm4_en"))
  wn  <- pick(wd, c("woreda", "woreda_name", "woreda_no", "name", "wname", "text"))
  wsn <- pick(wd, c("subcity", "subcity_1", "sub_city", "zone", "sc_name"))
  said("name columns: sub-city file '", sn, "', woreda file '", wn, "' and '", wsn, "'")
  city <- ci |> transmute(name = if (!is.na(cn)) as.character(.data[[cn]]) else "Addis Ababa")
  sub  <- sc |> transmute(sub_city = if (!is.na(sn)) as.character(.data[[sn]]) else paste("Sub-city", row_number()),
                          name = sub_city)
  wor  <- wd |> transmute(woreda = if (!is.na(wn)) as.character(.data[[wn]]) else as.character(row_number()),
                          sub_city = if (!is.na(wsn)) as.character(.data[[wsn]]) else NA_character_)
  src <- paste0("your own shapefiles (", basename(FILES["city"]), ", ", basename(FILES["subcity"]),
                ", ", basename(FILES["woreda"]), ")")
} else {
  # ---- fallback: open sources ------------------------------------------------------------
  bnd <- st_read(file.path(PRO, "boundaries.gpkg"), quiet = TRUE) |> st_transform(4326)
  city <- bnd |> filter(admin_level == "4", name == "Addis Ababa") |> transmute(name)
  sub  <- bnd |> filter(admin_level == "6", !name %in% c("Walmara", "Sululta")) |>
    transmute(sub_city = name, name = name)
  WORE_SHP <- file.path(RAW, "aa_woreda", "aa_worda_boundary.shp")
  if (!file.exists(WORE_SHP)) {                                  # public domain, CC0, via HDX
    z <- file.path(RAW, "aa_woreda.zip"); dir.create(file.path(RAW, "aa_woreda"), showWarnings = FALSE)
    download.file(paste0("https://data.humdata.org/dataset/8d82f1ca-5a1d-4e73-9fea-8e53c190869d/",
                         "resource/e9493880-d43c-4ce4-bc42-57b58c3b4e1e/download/aa_worda_boundary.zip"),
                  z, mode = "wb", quiet = TRUE)
    unzip(z, exdir = file.path(RAW, "aa_woreda")); unlink(z) }
  wor <- st_read(WORE_SHP, quiet = TRUE) |> st_transform(4326) |>
    transmute(woreda = sprintf("%02d", as.integer(Woreda)), sub_city = Sub_City)
  src <- "OpenStreetMap and Addis Ababa City Administration (via HDX)"
}

# ---- 2. Clean, order and check ----------------------------------------------------------
add_area <- function(d, lv) { d$area_km2 <- round(as.numeric(st_area(d)) / 1e6, 1); d$level <- lv; d }
city <- add_area(city, "city"); sub <- add_area(sub, "sub-city")
wor  <- add_area(wor, "woreda")
wor$woreda <- trimws(as.character(wor$woreda)); wor$sub_city <- trimws(as.character(wor$sub_city))
wor$name <- ifelse(is.na(wor$sub_city) | wor$sub_city == "", paste("Woreda", wor$woreda),
                   paste0(wor$sub_city, ", woreda ", wor$woreda))
# a woreda that falls outside the city polygon is kept, but reported
city_u <- st_union(st_geometry(city))
inside <- lengths(st_intersects(st_point_on_surface(st_geometry(wor)), city_u)) > 0
said(nrow(city), " city polygon(s), ", nrow(sub), " sub-cities, ", nrow(wor), " woredas; ",
     sum(inside), " woredas have their centre inside the city boundary")
said("woreda names: ", paste(head(sort(unique(wor$name)), 6), collapse = "; "), " ...")

city <- st_make_valid(city); sub <- st_make_valid(sub); wor <- st_make_valid(wor)   # written files stay valid
st_write(city, file.path(PRO, "admin.gpkg"), layer = "city", delete_dsn = TRUE, quiet = TRUE)
st_write(sub,  file.path(PRO, "admin.gpkg"), layer = "subcity", append = TRUE, quiet = TRUE)
st_write(wor,  file.path(PRO, "admin.gpkg"), layer = "woreda", append = TRUE, quiet = TRUE)

write.csv(data.frame(level = c("city", "sub-city", "woreda"),
                     units = c(nrow(city), nrow(sub), nrow(wor)),
                     area_km2 = c(round(sum(city$area_km2), 1), round(sum(sub$area_km2), 1), round(sum(wor$area_km2), 1)),
                     source = src,
                     folder = if (use_local) BND_ROOT else "open data, already downloaded",
                     line_width_on_map = unname(LWD_ADMIN)),
          file.path(TAB, "admin_sources.csv"), row.names = FALSE)

# ---- 3. One reference map of the three levels -------------------------------------------
bb <- st_bbox(st_transform(st_as_sfc(st_bbox(st_geometry(city))), CRS_M)); names(bb) <- c("xmin", "ymin", "xmax", "ymax")
ci_m <- st_transform(city, CRS_M); sc_m <- st_transform(sub, CRS_M); wd_m <- st_transform(wor, CRS_M)
roads <- st_read(file.path(PRO, "roads.gpkg"), quiet = TRUE) |> st_transform(CRS_M) |>
  filter(grepl("motorway|trunk|primary|secondary", highway))
p <- ggplot() +
  geom_sf(data = ci_m, fill = "grey97", colour = NA) +
  geom_sf(data = roads, colour = alpha("grey30", .3), linewidth = .2) +
  geom_sf(data = wd_m, fill = NA, colour = "#00ACC1", linewidth = lwd_mm("woreda")) +
  geom_sf(data = sc_m, fill = NA, colour = "#1565C0", linewidth = lwd_mm("subcity")) +
  geom_sf(data = ci_m, fill = NA, colour = "#0A2A6B", linewidth = lwd_mm("city")) +
  site_layer(2.6) + map_furniture(bb) + view(bb) + theme_map(11) +
  labs(title = "Administrative boundaries used in this work",
       subtitle = sprintf("%d city polygon, %d sub-cities, %d woredas.\nLine weight 3 for the city, 2 for sub-cities, 1 for woredas, as on the web map",
                          nrow(city), nrow(sub), nrow(wor)),
       caption = "Colours: city dark blue, sub-city blue, woreda cyan, on every map in this project and on the interactive map.")
save_map(p, "38_admin_boundaries.png", 11, 11)
said("done: data/processed/admin.gpkg, tables/admin_sources.csv, maps/38_admin_boundaries.png")
