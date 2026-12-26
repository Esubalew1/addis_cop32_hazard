# =============================================================================
# 13_hotels_woreda.R  -  hotels for COP32 guests, and the woreda boundaries
# Reads the hotel list supplied by the user and the Addis Ababa woreda boundaries,
# cleans both, joins them to the six sites, writes tables and two maps.
# The web map (15_interactive_map.R) reads data/processed/hotels.gpkg and woredas.gpkg.
# =============================================================================
source("R/00_setup.R")

RAW_HOTEL <- "../uploads/Hotel Information.csv"                       # as supplied, not edited
STORE     <- file.path(RAW, "hotel_information_raw.csv")              # working copy inside the project
if (!file.exists(STORE)) file.copy(RAW_HOTEL, STORE)
said <- function(...) message(format(Sys.time(), "[%H:%M:%S] "), ...)

# ---- 1. Read the hotel list ---------------------------------------------------------------
# The file was saved with a non-Ethiopic character set, so every Amharic character became "?".
# Those cells are marked unreadable here rather than guessed; the sub-city and woreda are
# taken from the boundary file instead.
h <- read.csv(STORE, encoding = "Latin-1", na.strings = c("", "_", "NA"), check.names = FALSE,
              stringsAsFactors = FALSE)
names(h) <- c("no", "name", "owner", "manager", "phone", "subcity_raw", "woreda_raw", "place_raw",
              "email", "web", "star_raw", "x", "y")
h[] <- lapply(h, function(v) trimws(as.character(v)))
amharic <- grepl("^[?]", h$star_raw) | grepl("^[?]", h$subcity_raw)     # cells that held Amharic
star_amharic <- grepl("^[?]", h$star_raw)
h[] <- lapply(h, function(v) { v[grepl("^[?\\s/]+$", v)] <- NA; v })

unread <- function(v) !is.na(v) & grepl("^[?\\s]+$", v)                 # cells that were Amharic
clean_num <- function(v) suppressWarnings(as.numeric(gsub("[^0-9.]", "", v)))
clean_phone <- function(v) {
  d <- gsub("[^0-9]", "", v)
  ifelse(is.na(d) | d == "", NA,
    ifelse(nchar(d) == 9 & grepl("^[79]", d), paste0("+251 ", substr(d, 1, 3), " ", substr(d, 4, 6), " ", substr(d, 7, 9)),
    ifelse(nchar(d) == 9 & grepl("^1", d), paste0("+251 ", substr(d, 1, 2), " ", substr(d, 3, 5), " ", substr(d, 6, 9)),
    ifelse(nchar(d) == 10 & grepl("^0", d), paste0("+251 ", substr(d, 2, 4), " ", substr(d, 5, 7), " ", substr(d, 8, 10)),
    ifelse(nchar(d) == 12 & grepl("^251", d), paste0("+251 ", substr(d, 4, 6), " ", substr(d, 7, 9), " ", substr(d, 10, 12)),
           ifelse(nchar(d) >= 7 & nchar(d) <= 12, d, paste0(d, " (as given)")))))))
}
clean_web <- function(v) {
  w <- gsub("\\s", "", v); w <- sub("^(w\\.)?w\\.w\\.w\\.", "www.", w, ignore.case = TRUE)
  w <- sub("^(https?)(:)?/*", "", w, ignore.case = TRUE); w <- sub("/+$", "", w)
  is_email <- grepl("@", w) & !grepl("^www\\.", w)
  ok <- grepl("^www\\.[A-Za-z0-9.-]+\\.[A-Za-z]{2,}", w) | grepl("^[A-Za-z0-9.-]+\\.[A-Za-z]{2,}(/.*)?$", w)
  ifelse(is.na(w) | w == "", NA, ifelse(is_email, paste0("email: ", w), ifelse(ok, paste0("https://", w), paste0(w, " (as given, not a link)"))))
}
clean_mail <- function(v) {
  e <- gsub("\\s", "", v)
  ifelse(is.na(e) | e == "" | !grepl("^[^@]+@[^@]+\\.[A-Za-z]{2,}$", e), NA, e)
}

hot <- data.frame(
  no      = as.integer(h$no),
  name    = h$name,
  star    = ifelse(!is.na(h$star_raw) & grepl("^[1-5]$", h$star_raw), as.integer(h$star_raw), NA_integer_),
  phone   = clean_phone(h$phone),
  email   = clean_mail(h$email),
  website = clean_web(h$web),
  subcity_given = ifelse(unread(h$subcity_raw), NA, h$subcity_raw),
  woreda_given  = clean_num(h$woreda_raw),
  lon = clean_num(h$x), lat = clean_num(h$y), stringsAsFactors = FALSE)
hot$star_given_text <- star_amharic
hot$place_unreadable <- unread(h$place_raw) | is.na(h$place_raw)
hot$owner_unreadable <- unread(h$owner) | is.na(h$owner)

n_all <- nrow(hot)
no_xy <- hot[is.na(hot$lon) | is.na(hot$lat), c("no", "name")]
hot <- hot[!is.na(hot$lon) & !is.na(hot$lat), ]
said(n_all, " rows in the file; ", nrow(hot), " with usable coordinates; ", nrow(no_xy), " without (",
     paste(no_xy$name, collapse = ", "), ")")

pts <- st_as_sf(hot, coords = c("lon", "lat"), crs = 4326)
pts_m <- st_transform(pts, CRS_M)

# ---- 2. Woreda boundaries ----------------------------------------------------------------
wd <- st_read(file.path(PRO, "admin.gpkg"), layer = "woreda", quiet = TRUE)   # made by 12_admin_boundaries.R
# woreda codes arrive as "W12" from your own file and as "12" from the fallback; keep both readable
wcn <- trimws(as.character(wd$woreda))
wd$woreda <- ifelse(grepl("^[0-9]+$", wcn), sprintf("%02d", as.integer(wcn)), wcn)
wd$wid    <- paste(wd$sub_city, wd$woreda)
wd <- wd[, c("sub_city", "woreda", "wid")]
if (!all(st_is_valid(wd))) {                       # your file has one self-intersecting woreda
  said("repairing ", sum(!st_is_valid(wd)), " self-intersecting woreda polygon(s)")
  wd <- st_make_valid(wd)
}
stopifnot(!any(duplicated(wd$wid)))
wd_m <- st_transform(wd, CRS_M)
city_m <- st_union(wd_m)
said(nrow(wd), " woredas, ", round(as.numeric(st_area(st_union(wd_m))) / 1e6, 1), " km2, all valid")
ov <- lengths(st_intersects(wd_m, wd_m))
said("woredas that touch more than 12 others (possible slivers): ", sum(ov > 13))

# the 11 OSM sub-city polygons, to check the sub-city names in the boundary file
bnd <- st_read(file.path(PRO, "boundaries.gpkg"), quiet = TRUE) |> st_transform(CRS_M)
sc  <- bnd |> filter(admin_level == "6") |> select(osm_subcity = name)
sc_of <- st_intersection(st_point_on_surface(wd_m), sc)
# spellings differ between the two files (Kolfe Keranio / Kolfe Keraniyo, Gulele / Gulale, ...),
# so the names are compared on the closest spelling, not letter for letter
best <- sapply(sc_of$sub_city, function(a) unique(sc$osm_subcity)[which.min(adist(a, unique(sc$osm_subcity)))])
agree <- sum(best == sc_of$osm_subcity, na.rm = TRUE)
said("sub-city names matching an OpenStreetMap sub-city: ", agree, " of ", nrow(wd), " (",
     paste(sort(unique(wd$sub_city)), collapse = ", "), ")")
said("OSM sub-city names: ", paste(sort(unique(sc$osm_subcity)), collapse = ", "))

# ---- 3. Attach sub-city, woreda, nearest site and distance -------------------------------
j <- st_intersection(st_point_on_surface(pts_m), wd_m) |> st_drop_geometry() |>
  select(no, sub_city, woreda) |> distinct(no, .keep_all = TRUE)
hot <- merge(hot, j, by = "no", all.x = TRUE, sort = FALSE)
hot <- hot[match(pts$no, hot$no), ]
missing_w <- is.na(hot$woreda)
said("hotels placed in a woreda: ", sum(!missing_w), " of ", nrow(hot))

co <- st_coordinates(site_pts)
sn <- data.frame(code = as.character(site_pts$code), X = as.numeric(co[, 1]), Y = as.numeric(co[, 2]))
sn$site <- unname(site_label[sn$code])
xy <- st_coordinates(pts_m)
dm <- sapply(seq_len(nrow(sn)), function(k) sqrt((xy[, 1] - sn$X[k])^2 + (xy[, 2] - sn$Y[k])^2)) / 1000
hot$nearest_site <- sn$site[apply(dm, 1, which.min)]
hot$nearest_km   <- round(apply(dm, 1, min), 2)
for (k in seq_len(nrow(sn))) hot[[paste0("km_", sn$code[k])]] <- round(dm[, k], 2)
hot$in_1km <- apply(dm, 1, function(v) { i <- which(v <= 1); if (length(i)) paste(sn$site[i], collapse = ", ") else NA })
hot$in_2km <- apply(dm, 1, function(v) { i <- which(v <= 2); if (length(i)) paste(sn$site[i], collapse = ", ") else NA })

# duplicate entries: same name and within 150 m of each other
dup <- sapply(seq_len(nrow(hot)), function(i) {
  s <- which(hot$name == hot$name[i] & seq_len(nrow(hot)) != i &
             abs(hot$lon - hot$lon[i]) < .0015 & abs(hot$lat - hot$lat[i]) < .0015)
  if (length(s)) paste0("possible duplicate of #", paste(hot$no[s], collapse = ", ")) else NA })
hot$duplicate <- dup
hot$note <- apply(cbind(
  ifelse(!is.na(dup), dup, ""),
  ifelse(hot$star_given_text, "star level written in Amharic (unreadable)", ""),
  ifelse(is.na(hot$star) & !hot$star_given_text, "no star level given", ""),
  ifelse(!is.na(hot$woreda_given) & !is.na(hot$woreda) & hot$woreda_given != as.integer(hot$woreda),
         paste0("woreda in the file (#", hot$woreda_given, ") differs from the boundary file"), "")), 1,
  function(r) paste(r[nzchar(r)], collapse = "; "))
hot$note[hot$note == ""] <- NA

wd_match <- sum(!is.na(hot$woreda_given) & !is.na(hot$woreda) &
                hot$woreda_given == as.integer(hot$woreda))
wd_test <- sum(!is.na(hot$woreda_given) & !is.na(hot$woreda))
said("woreda number in the file agrees with the boundary file: ", wd_match, " of ", wd_test,
     " where both exist")

# ---- 4. Tables --------------------------------------------------------------------------
cols <- c("no", "name", "star", "phone", "email", "website", "sub_city", "woreda",
          "nearest_site", "nearest_km", "in_1km", "in_2km", "lon", "lat")
out <- hot[, c(cols, "duplicate", "note")]
out <- out[order(out$sub_city, out$woreda, out$name), ]
write.csv(out, file.path(TAB, "hotels_clean.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
said("tables/hotels_clean.csv: ", nrow(out), " hotels")

sb <- out |> group_by(sub_city = ifelse(is.na(sub_city), "Not placed", sub_city)) |>
  summarise(woredas = n_distinct(woreda[!is.na(woreda)]), hotels = n(),
            `5 star` = sum(star == 5, na.rm = TRUE), `4 star` = sum(star == 4, na.rm = TRUE),
            `3 star` = sum(star == 3, na.rm = TRUE), `2 star` = sum(star == 2, na.rm = TRUE),
            `1 star` = sum(star == 1, na.rm = TRUE), `no star` = sum(is.na(star)),
            median_km_to_site = round(median(nearest_km), 2), .groups = "drop") |>
  arrange(desc(hotels))
write.csv(sb, file.path(TAB, "hotels_by_subcity.csv"), row.names = FALSE, fileEncoding = "UTF-8")

bs <- lapply(seq_len(nrow(sn)), function(k) {
  d <- dm[, k]
  data.frame(site = sn$site[k], code = sn$code[k],
             within_1km = sum(d <= 1), from_1_to_2km = sum(d > 1 & d <= 2), from_2_to_5km = sum(d > 2 & d <= 5),
             five_star = sum(d <= 2 & hot$star == 5, na.rm = TRUE),
             four_star = sum(d <= 2 & hot$star == 4, na.rm = TRUE),
             three_star = sum(d <= 2 & hot$star == 3, na.rm = TRUE),
             no_star = sum(d <= 2 & is.na(hot$star)), median_km = round(median(d), 2)) })
bs <- do.call(rbind, bs); bs <- bs[order(-bs$within_1km), ]
write.csv(bs, file.path(TAB, "hotels_by_site.csv"), row.names = FALSE, fileEncoding = "UTF-8")

chk <- data.frame(check = c("Rows in the file", "Rows with coordinates", "Rows without coordinates",
             "Rows placed in a woreda", "Star level readable", "Star level in Amharic (unreadable)",
             "Star level missing", "Phone number usable", "Email usable", "Website usable",
             "Possible duplicate entries", "Woreda number agrees with the boundary file (of those with a number)",
             "Amharic text in the file", "Woreda boundaries", "Woreda boundaries invalid",
             "Woreda area, km2"),
  value = c(n_all, nrow(hot), nrow(no_xy), sum(!missing_w), sum(!is.na(hot$star)),
            sum(hot$star_given_text), sum(is.na(hot$star) & !hot$star_given_text), sum(!is.na(hot$phone)),
            sum(!is.na(hot$email)), sum(!is.na(hot$website) & !grepl("as given", hot$website)),
            sum(!is.na(hot$duplicate)), paste0(wd_match, " of ", wd_test), "all destroyed (shown as ?)",
            nrow(wd), sum(!st_is_valid(wd)), round(as.numeric(st_area(st_union(wd_m))) / 1e6, 1)))
write.csv(chk, file.path(TAB, "hotels_data_checks.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ---- 5. GeoPackages for the web map -----------------------------------------------------
hp <- st_as_sf(out, coords = c("lon", "lat"), crs = 4326)
hp <- hp[, setdiff(names(hp), "geometry")]
hp$geometry <- st_geometry(pts[match(out$no, pts$no), ])
st_write(hp, file.path(PRO, "hotels.gpkg"), delete_dsn = TRUE, quiet = TRUE)
wd_out <- wd_m |> mutate(hotels = sapply(seq_len(nrow(wd_m)), function(i)
  sum(st_intersects(wd_m[i, ], pts_m, sparse = FALSE)))) |>
  mutate(hotels = as.integer(hotels), area_km2 = round(as.numeric(st_area(wd_m)) / 1e6, 1))
st_write(st_transform(wd_out, 4326), file.path(PRO, "woredas.gpkg"), delete_dsn = TRUE, quiet = TRUE)
said("data/processed/hotels.gpkg and woredas.gpkg written")

# ---- 6. Maps ---------------------------------------------------------------------------
bb <- city_box()
city <- bnd |> filter(admin_level == "4", name == "Addis Ababa")
roads <- st_read(file.path(PRO, "roads.gpkg"), quiet = TRUE) |> st_transform(CRS_M) |>
  filter(grepl("motorway|trunk|primary|secondary", highway))
sr <- read.csv(file.path(TAB, "site_register.csv"), stringsAsFactors = FALSE)
map_key <- setNames(c("#1b7837", "#762a83", "#d95f02", "#1f78b4", "#e7298a", "#a6761d"), unname(site_label[sr$code]))
hot$col <- unname(map_key[hot$nearest_site])

p1 <- ggplot() +
  geom_sf(data = city, fill = "grey97", colour = "grey45", linewidth = .5) +
  geom_sf(data = roads, colour = alpha("grey20", .35), linewidth = .18) +
  geom_sf(data = wd_m, fill = NA, colour = "#8c6d4f", linewidth = .22) +
  geom_sf(data = buffers, fill = alpha("#d95f02", .07), colour = "#d95f02", linewidth = .5, inherit.aes = FALSE) +
  geom_point(data = transform(hot, X = xy[, 1], Y = xy[, 2]), aes(X, Y, size = factor(star), colour = nearest_site),
             shape = 16, alpha = .85) +
  scale_size_manual(values = c(`1` = 1.1, `2` = 1.5, `3` = 2.0, `4` = 2.5, `5` = 3.0), name = "Star level",
                    labels = c("1", "2", "3", "4", "5"), na.value = 1.2, drop = FALSE) +
  scale_colour_manual(values = map_key, limits = names(map_key), drop = FALSE, name = "Nearest site",
                      labels = sub("[*]$", "", names(map_key))) +
  site_layer(2.6) + map_furniture(bb) + view(bb) +
  theme_map(11) +
  labs(title = "Hotels for COP32 guests and the woreda boundaries",
       subtitle = sprintf("%d hotels with coordinates, %d woreda boundaries. Colour: nearest of the six sites. Grey dots: no star level given", nrow(hot), nrow(wd)),
       caption = "Woreda boundaries: Addis Ababa City Administration, through HDX (public domain). Hotel list: supplied by the user. Site positions: see Table 1.")
save_map(p1, "36_hotels_woreda.png", 11, 11)

sb2 <- read.csv(file.path(TAB, "hotels_by_subcity.csv"), check.names = FALSE, stringsAsFactors = FALSE)
sb2 <- sb2[sb2$sub_city != "Not placed", ]
lev <- sb2$sub_city[order(sb2$hotels)]
dl <- rbind(
  data.frame(sub_city = sb2$sub_city, k = "5 star", n = sb2[["5 star"]]),
  data.frame(sub_city = sb2$sub_city, k = "4 star", n = sb2[["4 star"]]),
  data.frame(sub_city = sb2$sub_city, k = "3 star", n = sb2[["3 star"]]),
  data.frame(sub_city = sb2$sub_city, k = "2 star or below", n = sb2[["2 star"]] + sb2[["1 star"]]),
  data.frame(sub_city = sb2$sub_city, k = "Not given", n = sb2[["no star"]]))
dl$x <- factor(dl$sub_city, levels = lev); dl$k <- factor(dl$k, levels = c("5 star", "4 star", "3 star", "2 star or below", "Not given"))
p2 <- ggplot(dl, aes(x, n, fill = k)) + geom_col(width = .72) + coord_flip() +
  scale_fill_manual(values = c("5 star" = "#08306B", "4 star" = "#2171B5", "3 star" = "#6BAED6", "2 star or below" = "#C6DBEF", "Not given" = "#d9d9d9"), name = NULL) +
  labs(title = "Hotels in the file by sub-city and star level", x = NULL, y = "Hotels",
       subtitle = "Sub-city from the woreda boundary file: the sub-city column of the hotel file is unreadable",
       caption = "Star levels as given in the hotel file. 52 hotels give none; 39 write it in Amharic, which the file no longer holds.") +
  theme_minimal(base_size = 12) + theme(legend.position = "top")
save_map(p2, "37_hotels_by_subcity.png", 9, 6)

said("done: 2 maps, 4 tables, 2 GeoPackages")
print(bs)
