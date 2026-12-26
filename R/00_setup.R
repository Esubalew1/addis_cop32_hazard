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
           "Medemer University of AI","Aday Ababa Sports Complex",
           "Chaka / New Palace Project","Merkato Area"),
  confidence = c("High: beside CMC roundabout, digitised from Sentinel-2 (Oct 2026)",
                 "High: OpenStreetMap relation 20780702",
                 "PROVISIONAL: Bole Shubu Ejersa area; exact campus not published",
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
buffers  <- st_buffer(sites, 1000)                         # 1 km buffer (section 2.3)
site_pts <- st_centroid(sites) |> suppressWarnings()
code_levels <- SITES_WKT$code
site_label  <- setNames(c("AAICC","Adwa Museum","AI University*","Aday Ababa Stadium",
                          "Chaka / Palace","Merkato"), code_levels)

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
