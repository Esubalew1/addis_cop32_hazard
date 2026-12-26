# =============================================================================
# 12_admin_boundaries.R  -  city, sub-city and woreda boundaries in one place
# SOURCE  1. The three shapefiles on your computer, if they are found:
#            Addis_Ababa_city.shp, Subcity.shp, Woreda.shp
#         2. Otherwise the open sources already downloaded by script 01 and 11:
#            OpenStreetMap city and sub-city boundaries (ODbL) and the Addis Ababa
#            City Administration woreda file (public domain, via HDX).
# OUTPUT  data/processed/admin.gpkg with layers city, subcity, woreda, and tables/admin_sources.csv
# Set the folder in one of two ways:
#   - edit BND_DIR below, or
#   - run this on your computer with the folder, e.g.
#       Sys.setenv(COP32_BOUNDARY_DIR = "C:/Users/HP/Desktop/COP 32/Boundary"); source("R/12_admin_boundaries.R")
# =============================================================================
source("R/00_setup.R")

BND_DIR <- Sys.getenv("COP32_BOUNDARY_DIR", unset = "C:/Users/HP/Desktop/COP 32/Boundary")
FILES   <- c(city = "Addis_Ababa_city.shp", subcity = "Subcity.shp", woreda = "Woreda.shp")
said <- function(...) message(format(Sys.time(), "[%H:%M:%S] "), ...)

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
  d <- d[!st_is_empty(d), ]
  d <- st_make_valid(st_transform(d, 4326))
  said(what, ": ", nrow(d), " polygons from ", basename(f), " (fields: ", paste(names(d)[1:min(6, ncol(d) - 1)], collapse = ", "), ")")
  d
}

have <- file.exists(file.path(BND_DIR, FILES))
said("looking for the boundary files in ", BND_DIR, ": ", sum(have), " of 3 found")
use_local <- all(have)

if (use_local) {
  ci <- read_bnd(file.path(BND_DIR, FILES["city"]), "city")
  sc <- read_bnd(file.path(BND_DIR, FILES["subcity"]), "sub-city")
  wd <- read_bnd(file.path(BND_DIR, FILES["woreda"]), "woreda")
  cn <- pick(ci, c("city_name", "name", "adm3_en", "region", "zone"))
  sn <- pick(sc, c("subcity", "sub_city", "name", "subcity_name", "sc_name", "adm4_en"))
  wn <- pick(wd, c("woreda", "woreda_name", "woreda_no", "name", "wname"))
  wsn <- pick(wd, c("subcity", "sub_city", "zone", "sc_name"))
  city <- ci |> transmute(name = if (!is.na(cn)) as.character(.data[[cn]]) else "Addis Ababa")
  sub  <- sc |> transmute(sub_city = if (!is.na(sn)) as.character(.data[[sn]]) else paste("Sub-city", row_number()),
                          name = sub_city)
  wor  <- wd |> transmute(woreda = if (!is.na(wn)) as.character(.data[[wn]]) else as.character(row_number()),
                          sub_city = if (!is.na(wsn)) as.character(.data[[wsn]]) else NA_character_)
  src <- "your three shapefiles"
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

st_write(city, file.path(PRO, "admin.gpkg"), layer = "city", delete_dsn = TRUE, quiet = TRUE)
st_write(sub,  file.path(PRO, "admin.gpkg"), layer = "subcity", append = TRUE, quiet = TRUE)
st_write(wor,  file.path(PRO, "admin.gpkg"), layer = "woreda", append = TRUE, quiet = TRUE)

write.csv(data.frame(level = c("city", "sub-city", "woreda"),
                     units = c(nrow(city), nrow(sub), nrow(wor)),
                     area_km2 = c(round(sum(city$area_km2), 1), round(sum(sub$area_km2), 1), round(sum(wor$area_km2), 1)),
                     source = src,
                     folder = if (use_local) BND_DIR else "open data, already downloaded",
                     line_width_on_map = c(5, 3, 1.5)),
          file.path(TAB, "admin_sources.csv"), row.names = FALSE)

# ---- 3. One reference map of the three levels -------------------------------------------
bb <- st_bbox(st_transform(st_as_sfc(st_bbox(st_geometry(city))), CRS_M)); names(bb) <- c("xmin", "ymin", "xmax", "ymax")
ci_m <- st_transform(city, CRS_M); sc_m <- st_transform(sub, CRS_M); wd_m <- st_transform(wor, CRS_M)
roads <- st_read(file.path(PRO, "roads.gpkg"), quiet = TRUE) |> st_transform(CRS_M) |>
  filter(grepl("motorway|trunk|primary|secondary", highway))
p <- ggplot() +
  geom_sf(data = ci_m, fill = "grey97", colour = NA) +
  geom_sf(data = roads, colour = alpha("grey30", .3), linewidth = .2) +
  geom_sf(data = wd_m, fill = NA, colour = "#00ACC1", linewidth = 1.5 / 2.8) +
  geom_sf(data = sc_m, fill = NA, colour = "#1565C0", linewidth = 3 / 2.8) +
  geom_sf(data = ci_m, fill = NA, colour = "#0A2A6B", linewidth = 5 / 2.8) +
  site_layer(2.6) + map_furniture(bb) + view(bb) + theme_map(11) +
  labs(title = "Administrative boundaries used in this work",
       subtitle = sprintf("%s. %d city polygon, %d sub-cities, %d woredas. Line weight 5 for the city, 3 for sub-cities, 1.5 for woredas, as on the web map",
                          src, nrow(city), nrow(sub), nrow(wor)),
       caption = "Colours: city dark blue, sub-city blue, woreda cyan, on every map in this project and on the interactive map.")
save_map(p, "38_admin_boundaries.png", 11, 11)
said("done: data/processed/admin.gpkg, tables/admin_sources.csv, maps/38_admin_boundaries.png")
