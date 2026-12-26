# =============================================================================
# 02_base_map.R  -  city overview, six sites, buffers, inter-site corridors base
# =============================================================================
source("R/00_setup.R")
roads <- st_read(file.path(PRO, "roads.gpkg"), quiet = TRUE)
bnd   <- st_read(file.path(PRO, "boundaries.gpkg"), quiet = TRUE)
water <- st_read(file.path(PRO, "water.gpkg"), quiet = TRUE)
fac   <- st_read(file.path(PRO, "facilities.gpkg"), "points", quiet = TRUE)
dem   <- rast(file.path(PRO, "dem30.tif"))
major <- roads |> filter(grepl("motorway|trunk|primary|secondary|tertiary", highway))
city  <- bnd |> filter(admin_level == "4", name == "Addis Ababa")
bb    <- city_box()
hs <- shade(terrain(dem, "slope", unit = "radians"), terrain(dem, "aspect", unit = "radians"), 40, 315)
fs <- fac |> filter(amenity == "fire_station")
p <- ggplot() +
  geom_raster(data = rdf(hs, 5e5), aes(x, y, alpha = 1 - v), fill = "grey35", show.legend = FALSE) +
  scale_alpha(range = c(0, .5)) +
  geom_sf(data = water |> filter(!is.na(waterway)), colour = "#5B9BD5", linewidth = .25) +
  geom_sf(data = major, aes(linewidth = grepl("trunk|motorway|primary", highway)), colour = "grey25", show.legend = FALSE) +
  scale_linewidth_manual(values = c(.18, .45)) +
  geom_sf(data = water |> filter(railway == "light_rail"), colour = "#6A3D9A", linewidth = .6, linetype = "22") +
  geom_sf(data = city, fill = NA, colour = "#B2182B", linewidth = .7) +
  geom_sf(data = buffers, fill = alpha("#F28E2B", .25), colour = "#D95F02", linewidth = .8) +
  geom_sf(data = sites, fill = "#D95F02", colour = "black", linewidth = .3) +
  geom_sf(data = fs, shape = 24, fill = "red", size = 2.6, stroke = .4) +
  site_layer(3.4, "#D95F02") + map_furniture(bb) + view(bb) + theme_map() +
  labs(title = "Study area: six COP32 priority sites with 1 km buffers",
       subtitle = "Red line: city boundary   |   Purple dashes: light rail   |   Red triangles: fire stations mapped in OpenStreetMap",
       caption = paste0("All six outlines, and the 1 km buffer around each, come from your own 6_LOCATIONS file",
                        " (AI University = ICT Park; Chaka = the whole project area).\nData: OpenStreetMap contributors (ODbL), Copernicus DEM GLO-30. UTM 37N."))
save_map(p, "01_study_area_six_sites.png")
st_drop_geometry(sites) |> mutate(area_ha = round(as.numeric(st_area(sites)) / 1e4, 1),
  buffer_area_ha = round(as.numeric(st_area(buffers)) / 1e4, 1),
  lon = round(st_coordinates(st_transform(site_pts, 4326))[, 1], 5),
  lat = round(st_coordinates(st_transform(site_pts, 4326))[, 2], 5)) |>
  write.csv(file.path(TAB, "site_register.csv"), row.names = FALSE)
