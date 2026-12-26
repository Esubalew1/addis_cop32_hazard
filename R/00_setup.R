# =============================================================================
# 00_setup.R  -  packages, paths, CRS, the six sites, map theme
# Every other script starts with source("R/00_setup.R").
# Run from the project folder (open addis_cop32_hazard.Rproj in RStudio).
# =============================================================================
pkgs <- c("sf","terra","dplyr","tidyr","ggplot2","patchwork","ggrepel","scales",
          "spdep","igraph","MASS","dbscan","jsonlite","curl","comf")
miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss)
suppressPackageStartupMessages({
  library(sf); library(terra); library(dplyr); library(tidyr)
  library(ggplot2); library(patchwork); library(ggrepel); library(scales)
})
select <- dplyr::select; filter <- dplyr::filter; extract <- terra::extract   # avoid MASS masking
sf_use_s2(FALSE); options(dplyr.summarise.inform = FALSE, scipen = 999)
terraOptions(progress = 0, memfrac = 0.4)

RAW <- "data/raw"; PRO <- "data/processed"; MAPS <- "maps"; TAB <- "tables"
for (d in c(RAW, PRO, MAPS, TAB)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

CRS_M  <- 32637                                            # WGS84 / UTM 37N, metres
AOI_LL <- c(xmin = 38.64, ymin = 8.82, xmax = 38.94, ymax = 9.12)

# ---- The six priority sites (Table 1 of the concept note) --------------------
# EDIT HERE when AAFDRMC / site owners supply the official boundaries.
# You can replace any WKT, or read a GeoPackage/DXF with st_read().
SITES_WKT <- data.frame(
  id = 1:6,
  code = c("AAICC","ADWA","AIU","STADIUM","CHAKA","MERKATO"),
  name = c("Addis Africa Int'l Convention Center","Adwa Memorial Museum",
           "Medemer University of AI (ICT Park)","Aday Ababa Sports Complex",
           "Chaka / New Palace Project","Merkato Area"),
  confidence = c("High: beside CMC roundabout, digitised from Sentinel-2 (Oct 2026)",
                 "High: OpenStreetMap relation 20780702",
                 "Your 6_LOCATIONS outline (ICT Park, Bole); the campus itself is not yet published",
                 "High: OpenStreetMap / Wikidata Q39059757",
                 "Medium: extent digitised from Sentinel-2 (Oct 2026)",
                 "High: OpenStreetMap relation 21143260 (market area)"),
  wkt = c(
   "POLYGON((38.8486 9.0251,38.8505 9.0259,38.8524 9.0266,38.8527 9.0243,38.8524 9.0218,38.8517 9.0215,38.8486 9.0216,38.8486 9.0251))",
   "POLYGON((38.75186 9.03395,38.75305 9.03395,38.75305 9.03527,38.75186 9.03527,38.75186 9.03395))",
   "POLYGON((38.8332 8.9518,38.8347 8.9547,38.8372 8.9534,38.8371 8.9518,38.8358 8.9508,38.8332 8.9518))",
   "POLYGON((38.7893 9.0008,38.7923 9.0008,38.7923 9.0042,38.7893 9.0042,38.7893 9.0008))",
   "POLYGON((38.7925 9.0432,38.8010 9.0483,38.8061 9.0479,38.8163 9.0441,38.8171 9.0398,38.8154 9.0347,38.8095 9.0309,38.8010 9.0305,38.7942 9.0322,38.7904 9.0373,38.7917 9.0415,38.7925 9.0432))",
   "POLYGON((38.73428 9.02415,38.74306 9.02415,38.74306 9.03440,38.73428 9.03440,38.73428 9.02415))"))
sites_ll <- st_as_sf(SITES_WKT, wkt = "wkt", crs = 4326) |> st_set_geometry("geometry")
if (file.exists(file.path(PRO, "sites.gpkg")))             # refined by 01_download
  sites_ll <- st_read(file.path(PRO, "sites.gpkg"), quiet = TRUE) |> st_transform(4326)
sites    <- st_transform(sites_ll, CRS_M)
code_levels <- SITES_WKT$code
site_label  <- setNames(c("AAICC","Adwa Museum","AI Univ. / ICT Park","Aday Ababa Stadium",
                          "Chaka / Palace","Merkato"), code_levels)

# ---- The six sites as YOUR OWN shapefile draws them, when it is on the disk ------------------
# 6_LocationsP.shp (the six priority locations). When it is found, its geometry replaces the
# built-in polygons above and the 1 km buffers are cut around the official outlines.
# The file carries no projection record, so the code decides from the coordinates: values over
# 180 mean a projected system in metres, and UTM zone 37N is the only one used for Addis Ababa.
LOC_CANDIDATES <- c(Sys.getenv("COP32_LOCATIONS_SHP", unset = NA),
  "data/raw/boundary/locations.geojson",                 # 6_LOCATIONS from your ArcGIS project
  "C:/Users/HP/Desktop/COP 32/Data/Cop__32_Edited/6_LocationsP.shp",
  "C:/Users/HP/Desktop/COP 32/Data/Modified AOI/Modified AOI/Cop__32_Edited/6_LocationsP.shp",
  "C:/Users/HP/Desktop/COP 32/Boundary/6_LocationsP.shp",
  "data/raw/boundary/6_LocationsP.shp")
loc_shp <- local({ p <- LOC_CANDIDATES[!is.na(LOC_CANDIDATES) & nzchar(LOC_CANDIDATES)]
                   hit <- p[file.exists(p)]; if (length(hit)) hit[1] else NA_character_ })
guess_crs <- function(d, datum = c("WGS84", "Adindan")) {
  datum <- match.arg(datum)
  if (!is.na(st_crs(d))) return(st_crs(d))
  xy <- sf::st_coordinates(sf::st_geometry(d))
  if (max(abs(xy[, 1:2])) < 180) return(st_crs(4326))            # looks like lon/lat degrees
  if (datum == "Adindan") st_crs(20137) else st_crs(32637)       # else metres, UTM 37N
}
if (!is.na(loc_shp)) {
  lp <- st_read(loc_shp, quiet = TRUE, stringsAsFactors = FALSE)
  lp <- lp[!st_is_empty(lp), ]
  lp <- st_transform(lp, guess_crs(lp)) |> st_transform(CRS_M)
  # match by name when the file carries one (your field is Name), otherwise by nearest centre
  nm  <- names(lp)[tolower(names(lp)) %in% c("name", "site", "location", "loc_name", "layer")]
  key <- if (length(nm)) tolower(trimws(as.character(lp[[nm[1]]]))) else rep(NA_character_, nrow(lp))
  pat <- c(AAICC = "aaicc|convention", ADWA = "adwa", AIU = "ict|ai |artificial|university",
           STADIUM = "stadium|adey|aday", CHAKA = "chaka|palace", MERKATO = "merkato|mercat")
  hit0 <- vapply(key, function(k) { if (is.na(k)) NA_integer_
    w <- which(vapply(pat, function(p) grepl(p, k), logical(1)))
    if (length(w)) match(code_levels[w[1]], code_levels) else NA_integer_ }, integer(1))
  dd  <- as.matrix(st_distance(suppressWarnings(st_centroid(st_geometry(lp))), st_geometry(sites)))
  hit <- ifelse(is.na(hit0), apply(dd, 1, which.min), hit0)   # name first, distance as the fallback
  off <- dd[cbind(seq_len(nrow(lp)), hit)]
  keep <- !duplicated(hit)
  if (sum(keep) == length(code_levels)) {              # one point per site: use them
    ord <- order(hit[keep]); lp <- lp[keep, ][ord, ]
    off_m <- round(off[keep][ord])
    sites <- st_set_geometry(sites, st_geometry(lp)) |> st_transform(CRS_M)
    ll  <- st_coordinates(suppressWarnings(st_centroid(st_transform(sites, 4326))))
    sites$src_lon <- round(ll[, 1], 6); sites$src_lat <- round(ll[, 2], 6)
    # names and notes follow your file, so no map or table still calls a site "provisional"
    nm2 <- c(AAICC = "Addis Africa Int'l Convention Center", ADWA = "Adwa Memorial Museum",
             AIU = "Medemer University of AI (ICT Park)", STADIUM = "Aday Ababa Sports Complex",
             CHAKA = "Chaka / New Palace Project", MERKATO = "Merkato Area")
    cf2 <- c(AAICC = "Outline from your 6_LOCATIONS file", ADWA = "Outline from your 6_LOCATIONS file",
             AIU = "Outline from your 6_LOCATIONS file (ICT Park, Bole); the campus itself is not yet published",
             STADIUM = "Outline from your 6_LOCATIONS file", CHAKA = "Outline from your 6_LOCATIONS file (whole project area)",
             MERKATO = "Outline from your 6_LOCATIONS file")
    if ("name" %in% names(sites))       sites$name       <- unname(nm2[sites$code])
    if ("confidence" %in% names(sites)) sites$confidence <- unname(cf2[sites$code])
    st_write(st_transform(sites, 4326), file.path(PRO, "sites_official.gpkg"), delete_dsn = TRUE, quiet = TRUE)
    st_write(st_transform(sites, 4326), file.path(PRO, "sites.gpkg"), delete_dsn = TRUE, quiet = TRUE)
    message("sites: outlines taken from ", basename(loc_shp), " (", paste(code_levels, collapse = "/"),
            "); centres moved ", paste(sprintf("%s %.0f m", code_levels, off_m), collapse = ", "))
  } else {
    message("sites: ", basename(loc_shp), " gave ", sum(keep), " distinct locations for ",
            length(code_levels), " sites, so the built-in outlines are kept. ",
            "Check that the file is the six-location file, then run R/12_admin_boundaries.R.")
  }
}
# 1 km buffer (section 2.3). "polygon" measures 1 km out from the site boundary, which is the
# usual meaning; set COP32_BUFFER_FROM="centroid" for a 1 km circle around each centre instead.
BUFFER_FROM <- tolower(Sys.getenv("COP32_BUFFER_FROM", unset = "polygon"))
buffers <- if (BUFFER_FROM == "centroid") st_buffer(suppressWarnings(st_centroid(st_geometry(sites))), 1000) else st_buffer(sites, 1000)
site_pts <- st_centroid(sites) |> suppressWarnings()

# ---- Line weights of the three boundary levels, in one place -----------------
# 3 for the city, 2 for sub-cities, 1 for woredas: the same ratio on paper and on the web map.
LWD_ADMIN <- c(city = 3, subcity = 2, woreda = 1)
lwd_mm    <- function(level) unname(LWD_ADMIN[level]) / 3.5   # ggplot linewidth is in mm

# ---- Map helpers -------------------------------------------------------------
theme_map <- function(base = 11) theme_void(base_size = base) +
  theme(plot.title = element_text(face = "bold", size = base + 4, hjust = 0),
        plot.subtitle = element_text(size = base, colour = "grey30", hjust = 0,
                                     margin = margin(2, 0, 6, 0), lineheight = 1.05),
        plot.caption = element_text(size = base - 3, colour = "grey40", hjust = 0,
                                    margin = margin(6, 0, 0, 0), lineheight = 1.1),
        plot.background = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "#F4F3EF", colour = NA),
        legend.title = element_text(size = base - 1, face = "bold"),
        legend.text = element_text(size = base - 2),
        strip.text = element_text(face = "bold", size = base, margin = margin(3, 0, 3, 0)),
        legend.background = element_rect(fill = alpha("white", .85), colour = NA),
        legend.margin = margin(5, 6, 5, 6), plot.margin = margin(10, 10, 8, 10))
theme_chart <- function(base = 11) theme_minimal(base_size = base) +
  theme(plot.title = element_text(face = "bold"), plot.title.position = "plot",
        plot.subtitle = element_text(colour = "grey30"),
        plot.caption = element_text(size = base - 3, colour = "grey40", hjust = 0),
        plot.caption.position = "plot", panel.grid.minor = element_blank(),
        plot.background = element_rect(fill = "white", colour = NA))

save_map <- function(p, file, w = 9.5, h = 9.5)
  ggsave(file.path(MAPS, file), p, width = w, height = h, dpi = 200,
         device = function(filename, ...) grDevices::png(filename, type = "cairo", ...,
                                                         units = "in", res = 200))

# scale bar + north arrow drawn from plain ggplot layers (no extra packages)
map_furniture <- function(bb, km = 5) {
  dx <- bb["xmax"] - bb["xmin"]; dy <- bb["ymax"] - bb["ymin"]
  x0 <- bb["xmin"] + .04 * dx; y0 <- bb["ymin"] + .035 * dy; L <- km * 1000
  xn <- bb["xmax"] - .05 * dx; yn <- bb["ymax"] - .11 * dy
  list(annotate("rect", xmin = x0, xmax = x0 + L/2, ymin = y0, ymax = y0 + .007*dy, fill = "black"),
       annotate("rect", xmin = x0 + L/2, xmax = x0 + L, ymin = y0, ymax = y0 + .007*dy,
                fill = "white", colour = "black", linewidth = .3),
       annotate("text", x = x0 + L, y = y0 + .02*dy, label = paste(km, "km"), size = 3),
       annotate("text", x = x0, y = y0 + .02*dy, label = "0", size = 3),
       annotate("segment", x = xn, xend = xn, y = yn, yend = yn + .055*dy, linewidth = .8,
                arrow = grid::arrow(length = grid::unit(.22, "cm"), type = "closed")),
       annotate("text", x = xn, y = yn + .075*dy, label = "N", fontface = "bold", size = 4))
}
city_box <- function() st_bbox(st_transform(st_as_sfc(st_bbox(AOI_LL, crs = st_crs(4326))), CRS_M))
view <- function(bb) coord_sf(crs = CRS_M, datum = NA, expand = FALSE,
                              xlim = bb[c("xmin","xmax")], ylim = bb[c("ymin","ymax")])
site_layer <- function(size = 3.2, col = "black") {
  p <- cbind(st_drop_geometry(site_pts), st_coordinates(site_pts)); p$lab <- site_label[p$code]
  list(geom_sf(data = buffers, fill = NA, colour = col, linewidth = .55, inherit.aes = FALSE),
       geom_label_repel(data = p, aes(X, Y, label = lab), size = size, fontface = "bold",
                        fill = alpha("white", .88), label.size = .2, box.padding = .8,
                        min.segment.length = 0, seed = 4, inherit.aes = FALSE))
}
# raster -> data.frame for geom_raster, optionally thinned to keep plots light
rdf <- function(r, max_cells = 4e5) {
  f <- ceiling(sqrt(ncell(r) / max_cells)); if (f > 1) r <- aggregate(r, f, "mean", na.rm = TRUE)
  d <- as.data.frame(r[[1]], xy = TRUE, na.rm = TRUE); names(d)[3] <- "v"
  d$x <- round(d$x, 6); d$y <- round(d$y, 6); d
}
haz_cols <- c("Very low"="#2C7BB6","Low"="#ABD9E9","Moderate"="#FFFFBF","High"="#FDAE61","Very high"="#D7191C")
as_class <- function(x) factor(names(haz_cols)[x], levels = names(haz_cols))
