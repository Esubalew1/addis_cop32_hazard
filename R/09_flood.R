# =============================================================================
# 09_flood.R  -  flood hazard: design rain, 2D rain-on-grid model, exposure, test against reports
# DATA    FABDEM 30 m ground surface; OSM rivers and roads; ESA WorldCover; SoilGrids texture; annual maximum
#         daily rain 1980-2018, Addis Ababa Observatory; NOAA GHCN-Daily gauge; Google Open Buildings; WorldPop
# METHOD  1 design rain (Gumbel)  2 storm shape  3 runoff (SCS curve number, less drain capacity)
#         4 terrain and channels  5 2D flow over the whole Akaki catchment  6 exposure  7 check against reports
# The set-up follows Carr et al. 2024 (Front. Environ. Sci. 12:1330295), who tested this approach in Addis Ababa.
# Step 5 needs a C++ compiler (Rtools on Windows, Xcode tools on macOS) and about 40 minutes on 2 cores. It is skipped
# when data/processed/flood_model.tif exists; delete that file to run it again.
# =============================================================================
source("R/00_setup.R"); invisible(mem.maxVSize(1000))        # keep R tidy on small machines
rd <- function(f, ...) st_read(file.path(PRO, f), quiet = TRUE, ...)
RP <- c(5, 25, 100)                                        # return periods, years

# ---- 1. Design rain ------------------------------------------------------------------
# Annual maximum daily rain, mm, Addis Ababa Observatory 1980-2018 (Agza 2026, Hydrology 14(1), Table 2, CC BY 4.0)
amax <- c(36.3,58.0,41.4,50.1,55.4,43.2,83.8,56.8,35.5,49.2,39.6,47.3,51.4,53.5,57.0,85.3,67.0,46.3,78.3,37.4,37.1,42.5,
          29.5,46.2,44.2,58.6,70.9,64.0,53.3,54.7,44.6,55.8,36.4,47.2,65.4,33.1,47.7,50.8,55.2)
nll <- function(p, x) { z <- (x - p[1]) / exp(p[2]); sum(log(exp(p[2])) + z + exp(-z)) }
gum <- function(x) { o <- optim(c(mean(x) - .45 * sd(x), log(.78 * sd(x))), nll, x = x); c(mu = o$par[1], beta = exp(o$par[2])) }
G <- gum(amax); qG <- function(T, p = G) p[[1]] - p[[2]] * log(-log(1 - 1 / T))
set.seed(1); boot <- replicate(1000, { g <- gum(qG(1 / (1 - runif(length(amax))))); qG(RP, g) })
# Share of the daily total that falls in t hours: Ethiopian Roads Authority formula, n = 0.935, as used in the same paper
rr <- function(t, b = .3, n = .935) t / 24 * ((b + 24) / (b + t))^n
rain_tab <- data.frame(return_period_y = RP, daily_mm = round(qG(RP), 1), daily_low90 = round(apply(boot, 1, quantile, .05), 1), daily_high90 = round(apply(boot, 1, quantile, .95), 1),
                       h1_mm = round(qG(RP) * rr(1), 1), h6_mm = round(qG(RP) * rr(6), 1))
write.csv(rain_tab, file.path(TAB, "flood_design_rain.csv"), row.names = FALSE)

# ---- 2. Storm shape: 6 h, 5 min blocks, heaviest burst in the middle (alternating blocks) -----
storm <- function(T) { t <- seq(5, 360, 5) / 60; inc <- sort(diff(c(0, rr(t))), decreasing = TRUE); k <- length(inc); o <- integer(k); mid <- k / 2
  pos <- order(abs(seq_len(k) - mid - .25)); o[pos] <- seq_len(k); inc[o] * qG(T) }

# ---- 3. Runoff ------------------------------------------------------------------------
dem <- crop(rast(file.path(PRO, "fabdem30.tif")), ext(452500, 508500, 970515, 1020500)); wc <- crop(rast(file.path(PRO, "worldcover30_catchment.tif")), dem)
if (!file.exists(file.path(PRO, "flood_model.tif"))) {
  tx <- resample(rast(file.path(PRO, "soil_texture250.tif")), dem, "bilinear") / 10
  hsg <- ifel(tx[["clay"]] > 40, 4, ifel(tx[["clay"]] > 20, 3, ifel(tx[["sand"]] > 90, 1, 2))); hsg <- ifel(is.na(hsg), 4, hsg)   # A-D by texture, as in HYSOGs250m
  # curve numbers for soils A-D from USDA TR-55; Manning n from HEC-RAS 2D guidance
  lk <- rbind("10" = c(30,55,70,77,.10), "20" = c(35,56,70,77,.08), "30" = c(49,69,79,84,.04), "40" = c(67,78,85,89,.05), "50" = c(77,85,90,92,.08),
              "60" = c(77,86,91,94,.03), "80" = c(98,98,98,98,.035), "90" = c(98,98,98,98,.07))
  v <- match(values(wc)[, 1], as.numeric(rownames(lk))); v[is.na(v)] <- 3L; hs <- values(hsg)[, 1]
  key <- as.integer(2 * lk[v + (hs - 1) * nrow(lk)] + (v == 5L)); mann <- unname(lk[v, 5])
  in_city <- values(rasterize(vect(rd("boundaries.gpkg") |> filter(name == "Addis Ababa")), dem, background = 0))[, 1]; key <- as.integer(key + 1000 * in_city); ks <- unique(key); cls <- match(key, ks) - 1L; rm(v, hs, key, tx, hsg, in_city); invisible(gc())
  # Areal reduction: a storm does not cover 1,458 km2 at full point depth. Full depth is kept over the city and 70% used
  # outside it, 81% on average. Keers and Westcott (1977) give 0.80 for this area and 6 h. ADDED AFTER A FIRST RUN with uniform
  # rain gave 1,119 m3/s at Akaki for 25 years, above published 100-year peaks (635-925). With the reduction the
  # 100-year peak is 991 m3/s, still a little above both. This is a plausibility check, not independent validation. The uniform-rain case is kept as run rp25_uniform.
  # net rain (m) by 5 min block and class: storm less drains (Carr et al.: 8.6 mm/h built-up, 1.8 mm/h elsewhere, half blocked), then SCS losses
  net <- function(T, drain = c(8.6, 1.8), outside = .7) sapply(ks, function(k) { af <- if (k >= 1000) 1 else outside; k <- k %% 1000; S <- 25400 / (k %/% 2) - 254
    P <- cumsum(pmax(0, af * storm(T) - drain[if (k %% 2) 1 else 2] / 12)); Q <- ifelse(P > .2 * S, (P - .2 * S)^2 / (P + .8 * S), 0); diff(c(0, Q)) / 1000 })

# ---- 4. Terrain and channels -----------------------------------------------------------
  Sys.setenv(PKG_CXXFLAGS = "-O3 -fno-math-errno -fno-trapping-math"); Rcpp::sourceCpp("R/flood2d.cpp"); z <- values(dem)[, 1]; nr <- nrow(dem); nc <- ncol(dem)
  w <- rd("water.gpkg") |> filter(waterway %in% c("river", "canal")); on_r <- rasterize(vect(w), dem, field = 1, background = 0, touches = TRUE)
  zr <- z - 3 * values(on_r)[, 1]                           # steer flow paths onto the mapped rivers (routing only)
  rt <- route_dem(zr, nr, nc); km2 <- rt$acc * 9e-4
  dam <- buffer(project(vect(cbind(38.708, 8.8133), crs = "EPSG:4326"), dem), 6000)      # Aba Samuel reservoir
  a <- mask(setValues(dem, km2), dam); outlet <- which.max(values(a)) - 1L; up <- upstream_of(rt$down, rt$order, outlet)
  message("Catchment ", round(sum(up) * 9e-4), " km2")
  # bankfull channel: Q2 = 1.7 A^0.7 m3/s (matches the published 2-year flood of 210 m3/s at Akaki), Manning depth in a 30 m wide cell
  zs <- values(focal(dem, 5, "min", na.rm = TRUE))[, 1]; far <- seq_along(z); for (k in 1:25) { n <- rt$down[far]; far <- ifelse(n < 0, far, n + 1L); far <- as.integer(far) }
  slope <- pmax((zs - zs[far]) / 600, .0008); dep <- ifelse(km2 >= 5, pmin(pmax((.035 * 1.7 * km2^.7 / (30 * sqrt(slope)))^.6, .3), 5), 0); dep[is.na(dep)] <- 0
  cv <- carve(z, rt$down, rt$order, rt$acc, dep, .5 / 9e-4)  # culverts opened on lines draining over 0.5 km2
  mann[km2 >= 5] <- .035; cls[!up | is.na(z)] <- -1L; bed <- cv$bed
  xy <- crds(project(vect(rbind(c(38.7739, 8.8624)), crs = "EPSG:4326"), dem)); rw <- rowFromY(dem, xy[2]) - 1L; cc <- colFromX(dem, xy[1]) - 1L; sec <- matrix(c(rw, cc - 25L, cc + 25L), 1)

# ---- 5. 2D flow: 5, 25 and 100 years, plus 5 years with every drain blocked and 25 years with uniform rain -----------------
  km2_r <- setValues(dem, ifelse(up, km2, NA)); hand_r <- setValues(dem, round(cv$hand, 1))
  writeRaster(c(km2_r, hand_r), file.path(tempdir(), "t.tif"), overwrite = TRUE, datatype = "FLT4S"); rm(km2_r, hand_r, cv, rt, zr, zs, far, n, slope, dep, on_r, a, km2); gc()
  runs <- list(rp5 = list(5, c(8.6, 1.8), .7), rp25 = list(25, c(8.6, 1.8), .7), rp100 = list(100, c(8.6, 1.8), .7), rp5_blocked = list(5, c(0, 0), .7), rp25_uniform = list(25, c(8.6, 1.8), 1)); out <- list(); lg <- NULL
  for (k in names(runs)) { t0 <- Sys.time(); s <- flood2d(bed, mann, cls, net(runs[[k]][[1]], runs[[k]][[2]], runs[[k]][[3]]), 300, 12 * 3600, nr, nc, 30, outlet, sec)
    d <- pmax(0, bed + s$hmax - z); d[!up] <- NA             # water above the original ground, so in-channel flow is not counted
    vel <- s$dvmax / pmax(s$hmax, .05); hr <- d * (vel + .5); hr[!up] <- NA
    d <- round(d, 3); d[which(d < .02)] <- 0; hr <- round(hr, 3)             # mm precision; films under 2 cm dropped
    f <- file.path(tempdir(), paste0(k, ".tif")); writeRaster(c(setValues(dem, d), setValues(dem, hr)), f, overwrite = TRUE, datatype = "FLT4S"); out[[k]] <- f
    lg <- rbind(lg, data.frame(run = k, peak_q_akaki_m3s = round(s$peak_q), hour_of_peak = round(s$peak_h, 1), steps = s$steps, mass_error_pct = round(s$mass_error_pct, 3), minutes = round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1))); print(tail(lg, 1)); rm(s, d, hr, vel); gc() }
  write.csv(lg, file.path(TAB, "flood_model_runs.csv"), row.names = FALSE)
  M <- c(rast(lapply(out, \(f) rast(f)[[1]])), rast(out$rp100)[[2]], rast(file.path(tempdir(), "t.tif"))[[2:1]]); names(M) <- c(names(runs), "depth_velocity_100", "hand_m", "upstream_km2")
  writeRaster(M, file.path(PRO, "flood_model.tif"), overwrite = TRUE, datatype = "FLT4S", gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3"))
}

# ---- 6. Exposure ------------------------------------------------------------------------
M <- rast(file.path(PRO, "flood_model.tif")); WET <- .2      # "flooded" means 0.2 m or deeper outside the channel
city <- rd("boundaries.gpkg") |> filter(name == "Addis Ababa"); M <- mask(crop(M, vect(city), snap = "out"), vect(city), touches = TRUE)
tidy <- function(r, d = WET) { w <- ifel(r >= d, 1, NA); p <- patches(w, directions = 8); f <- freq(p); ifel(p %in% f$value[f$count >= 4], r, 0) |> mask(r) }   # drop specks under 4 cells
dep <- rast(lapply(c("rp5", "rp25", "rp100", "rp5_blocked"), \(k) tidy(M[[k]]))); names(dep) <- c("rp5", "rp25", "rp100", "rp5_blocked")
wr <- function(r, f, dt = "FLT4S") writeRaster(r, file.path(PRO, f), overwrite = TRUE, datatype = dt, gdal = "COMPRESS=DEFLATE"); wr(dep, "flood_depth_30m.tif")
# one hazard class per cell: how often it floods, then low ground that the 30 m model may miss
low <- M[["hand_m"]] <= 2; hc <- ifel(dep[["rp5"]] >= WET, 5, ifel(dep[["rp25"]] >= WET, 4, ifel(dep[["rp100"]] >= WET, 3, ifel(low, 2, 1)))); names(hc) <- "flood_class"; wr(hc, "flood_hazard_class.tif", "INT1U")
fc <- c("5-year storm" = "#08306B", "25-year storm" = "#2171B5", "100-year storm" = "#6BAED6", "Low ground by a drainage line" = "#C7E3C0", "Not flagged" = "#F7F6F2"); lab5 <- names(fc)

b100 <- rast(file.path(PRO, "buildings_100m.tif"))[[1]]; pop <- rast(file.path(PRO, "pop2025_100m.tif"))
wet <- ifel(dep >= WET, 1, 0); names(wet) <- names(dep)
cc <- mask(b100, vect(city)); w100 <- resample(wet, b100, "average")
cx <- data.frame(storm = names(wet), flooded_km2 = round(unlist(global(wet, "sum", na.rm = TRUE)) * 9e-4, 1), pct_city = round(100 * unlist(global(wet, "mean", na.rm = TRUE)), 1),
                 buildings = round(unlist(global(w100 * cc, "sum", na.rm = TRUE)), -2))
wp <- resample(project(wet, crs(pop), method = "bilinear"), pop, "average"); cx$residents <- round(unlist(global(wp * pop, "sum", na.rm = TRUE)), -2)
write.csv(cx, file.path(TAB, "flood_city_exposure.csv"), row.names = FALSE)
sub <- rd("boundaries.gpkg") |> filter(admin_level == 6, !name %in% c("Walmara", "Sululta")) |> st_transform(CRS_M); e <- extract(wet, vect(sub), fun = mean, na.rm = TRUE)
write.csv(data.frame(subcity = sub$name, pct_5y = round(100 * e$rp5, 1), pct_25y = round(100 * e$rp25, 1), pct_100y = round(100 * e$rp100, 1), residents_25y = round(extract(wp[["rp25"]] * pop, vect(st_transform(sub, 4326)), fun = sum, na.rm = TRUE)[, 2], -2)) |> arrange(-pct_25y), file.path(TAB, "flood_by_subcity.csv"), row.names = FALSE)

main <- rd("roads.gpkg") |> filter(grepl("^(motorway|trunk|primary|secondary|tertiary)", highway))
seg <- st_segmentize(st_cast(st_geometry(st_intersection(st_geometry(main), st_buffer(st_as_sfc(st_bbox(M)), -60))), "LINESTRING", warn = FALSE), 30) |> suppressWarnings()
co <- st_coordinates(seg); i <- which(co[-1, 3] == co[-nrow(co), 3]); mid <- (co[i, 1:2] + co[i + 1, 1:2]) / 2; len <- sqrt(rowSums((co[i, 1:2] - co[i + 1, 1:2])^2))
rdp <- cbind(as.data.frame(mid), len = len, extract(dep, mid)); names(rdp)[1:2] <- c("X", "Y"); rdp <- rdp[!is.na(rdp$rp25), ]
rp <- st_as_sf(rdp, coords = c("X", "Y"), crs = CRS_M, remove = FALSE); rp <- rp[rp$rp100 >= .3, ]     # 0.3 m stops ordinary cars
bl <- rd("buildings.gpkg"); bc <- st_coordinates(st_centroid(st_geometry(bl))); bd <- extract(dep, bc)
S <- bind_rows(lapply(1:6, function(i) { b <- vect(buffers[i, ]); m <- extract(wet, b, fun = mean, na.rm = TRUE)[-1]; inb <- lengths(st_intersects(st_as_sf(as.data.frame(bc), coords = 1:2, crs = CRS_M), buffers[i, ])) > 0
  q <- rp[lengths(st_intersects(rp, buffers[i, ])) > 0, ]; f25 <- as.points(ifel(crop(dep[["rp25"]], ext(b) + 3000) >= WET, 1, NA)); sd_ <- extract(dep[["rp100"]], vect(sites[i, ]), fun = max, na.rm = TRUE, touches = TRUE)[1, 2]
  data.frame(code = sites$code[i], pct_5y = round(100 * m$rp5, 1), pct_25y = round(100 * m$rp25, 1), pct_100y = round(100 * m$rp100, 1), pct_5y_drains_blocked = round(100 * m$rp5_blocked, 1), low_ground_pct = round(100 * extract(low, b, fun = mean, na.rm = TRUE)[1, 2], 1),
    buildings_25y = sum(bd$rp25[inb] >= WET, na.rm = TRUE), buildings_100y = sum(bd$rp100[inb] >= WET, na.rm = TRUE), residents_25y = round(extract(wp[["rp25"]] * pop, project(b, crs(pop)), fun = sum, na.rm = TRUE)[1, 2], -1),
    main_road_m_5y = round(sum(q$len[q$rp5 >= .3])), main_road_m_25y = round(sum(q$len[q$rp25 >= .3])), max_depth_25y_m = round(extract(dep[["rp25"]], b, fun = max, na.rm = TRUE)[1, 2], 1), max_depth_in_site_100y_m = round(sd_, 1),
    m_site_to_25y_flood = round(min(distance(vect(sites[i, ]), f25)))) }))
u <- mask(M[["rp25_uniform"]], M[["rp25"]]); u <- tidy(u); S$pct_25y_uniform_rain <- round(100 * sapply(1:6, \(i) extract(ifel(u >= WET, 1, 0), vect(buffers[i, ]), fun = mean, na.rm = TRUE)[1, 2]), 1)
write.csv(S, file.path(TAB, "site_flood.csv"), row.names = FALSE); print(S); print(cx)

# ---- 7. Check against reported floods ------------------------------------------------------
# Every place named in the reports read, except Mango Sefer (Lafto, 2023), which could not be located. Positions follow one rule:
# the OpenStreetMap suburb or neighbourhood point if there is one, otherwise the stop, road or landmark with that name.
# The list and rule were set before this check was first run. Nothing in the model was adjusted to it.
rep_ <- read.csv(text = "place,date,lat,lon,position,source
Mekane Yesus Seminary (7 deaths),Aug 2021,8.9701,38.7324,exact,ethiopianmonitor.com 18 Aug 2021
German Square,Aug 2021,8.9646,38.7329,exact,ethiopianmonitor.com 18 Aug 2021
Golf Club,Aug 2021,9.0020,38.7236,exact,ethiopianmonitor.com 18 Aug 2021
Adey Abeba,Aug 2021,8.9568,38.7639,exact,ethiopianmonitor.com 18 Aug 2021
Asko,Aug 2021,9.0659,38.6935,area,ethiopianmonitor.com 18 Aug 2021
Ghion Hotel,Jul 2025,9.0138,38.7603,exact,addisfortune.news 3 Aug 2025
Estifanos / Menelik II Avenue,Jul 2025,9.0119,38.7626,exact,addisfortune.news 3 Aug 2025
Betel,Jul 2025,9.0009,38.6933,area,addisfortune.news 3 Aug 2025
Kotebe,Jul 2025,9.0371,38.8399,area,addisfortune.news 3 Aug 2025
Gurd Shola,2024,9.0195,38.8157,area,addisfortune.news 3 Aug 2025
Weregenu (4 deaths),Apr 2024,8.9960,38.7856,area,Addis Standard 29 Apr 2024
CMC square,Jun 2018,9.0198,38.8476,exact,ethiopianbusinessreview.net
Ambassador,2015,9.0183,38.7540,area,ethiopianbusinessreview.net
Arat Kilo,2015,9.0329,38.7634,area,ethiopianbusinessreview.net
Piassa,2015,9.0337,38.7548,area,ethiopianbusinessreview.net
Mekanisa,2023,8.9719,38.7305,area,addisfortune.news 3 Aug 2025
Summit Road,Jul 2025,9.0131,38.8327,area,addisfortune.news 3 Aug 2025
Jemo 3,Jul 2026,8.9612,38.7050,area,fact.et 20 Aug 2026", strip.white = TRUE)
rs <- st_as_sf(rep_, coords = c("lon", "lat"), crs = 4326, remove = FALSE) |> st_transform(CRS_M)
hit <- function(p, r = 300) { b <- vect(st_buffer(p, r)); data.frame(d25 = extract(dep[["rp25"]], b, fun = max, na.rm = TRUE)[, 2], share = extract(wet[["rp25"]], b, fun = mean, na.rm = TRUE)[, 2]) }
h <- hit(rs); rep_$flooded_within_300m <- h$d25 >= WET; rep_$max_depth_300m <- round(h$d25, 1); rep_$pct_area_300m <- round(100 * h$share, 1)
set.seed(7); ref <- st_as_sf(rdp[sample(nrow(rdp), 3000, prob = rdp$len), ], coords = c("X", "Y"), crs = CRS_M); hr <- hit(ref); base <- mean(hr$d25 >= WET, na.rm = TRUE)
k <- sum(rep_$flooded_within_300m); grp <- cutree(hclust(dist(st_coordinates(rs)), "single"), h = 600); u1 <- !duplicated(grp)   # neighbours within 600 m count once in the test
pv <- binom.test(sum(rep_$flooded_within_300m[u1]), sum(u1), base, alternative = "greater")$p.value
write.csv(rep_, file.path(TAB, "flood_reported_places.csv"), row.names = FALSE)
write.csv(data.frame(reported_places = nrow(rep_), with_modelled_flood_300m = k, pct = round(100 * k / nrow(rep_)), pct_random_main_road_points = round(100 * base), separate_places = sum(u1), p_value_separate_places = signif(pv, 2),
  mean_flooded_share_reported = round(100 * mean(h$share), 1), mean_flooded_share_random = round(100 * mean(hr$share, na.rm = TRUE), 1)), file.path(TAB, "flood_check.csv"), row.names = FALSE); print(rep_[, c(1, 7:9)]); print(read.csv(file.path(TAB, "flood_check.csv")))

# ---- Season: when does heavy rain fall? ------------------------------------------------------
g <- read.csv(file.path(PRO, "rain_gauge_bole.csv")) |> mutate(date = as.Date(date), y = as.integer(format(date, "%Y")), m = as.integer(format(date, "%m")))
full <- g |> count(y) |> filter(n >= 360) |> pull(y); gf <- g |> filter(y %in% full)
mon <- gf |> group_by(m) |> summarise(rain_mm = sum(rain_mm) / length(full), heavy_days_20mm = sum(rain_mm >= 20) / length(full), wettest_day_mm = max(rain_mm)); mon$month <- factor(month.abb[mon$m], month.abb)
mon$heavy_days_20mm <- sapply(mon$m, \(k) sum(gf$rain_mm[gf$m == k] >= 20) / length(full)); mon$wettest_day_mm <- sapply(mon$m, \(k) max(gf$rain_mm[gf$m == k]))
write.csv(mon |> transmute(month, rain_mm = round(rain_mm, 1), heavy_days_20mm = round(heavy_days_20mm, 2), wettest_day_mm), file.path(TAB, "flood_rain_season.csv"), row.names = FALSE)
cat("Complete gauge years:", length(full), range(full), " all November max:", max(g$rain_mm[g$m == 11]), " n Nov days ", sum(g$m == 11), "\n"); print(rain_tab); print(as.data.frame(mon))

# ---- 8. Maps and charts ------------------------------------------------------------------------
bb <- city_box(); wat <- rd("water.gpkg") |> filter(!is.na(waterway)); ink <- list(geom_sf(data = main, colour = "grey62", linewidth = .22), geom_sf(data = wat, colour = "#4A90C2", linewidth = .28), geom_sf(data = city, fill = NA, colour = "grey30", linewidth = .5))
src <- "FABDEM V1-2 (CC BY-NC-SA 4.0), OpenStreetMap (ODbL), ESA WorldCover, SoilGrids, Addis Ababa Observatory rain 1980-2018. 30 m model: street drains, culverts and walls are not resolved."
thick <- function(r) focal(r, 3, "max", na.rm = TRUE)                                       # one cell wider, so narrow flood strips stay visible at city scale
hcd <- rdf(ifel(is.na(hc), NA, ifel(thick(ifel(hc >= 3, hc, 0)) >= 3 & hc < 3, thick(ifel(hc >= 3, hc, 0)), hc)), 1e7); hcd$c <- factor(lab5[6 - hcd$v], lab5)
rs$hit <- ifelse(rep_$flooded_within_300m, "Reported flood, model agrees", "Reported flood, model misses"); rx <- cbind(st_drop_geometry(rs), st_coordinates(rs))
save_map(ggplot() + geom_raster(data = hcd, aes(x, y, fill = c)) + scale_fill_manual(values = fc, limits = lab5, name = "Floods 0.2 m or deeper in a") + ink +
  geom_point(data = rx, aes(X, Y, shape = hit), size = 3, stroke = 1.3, colour = "#C4161C", fill = "white") + scale_shape_manual(values = c("Reported flood, model agrees" = 19, "Reported flood, model misses" = 21), name = "News reports 2015-2026") +
  site_layer() + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.845, .235)) + guides(fill = guide_legend(order = 1), shape = guide_legend(order = 2)) +
  labs(title = "Flood hazard map: how rare a storm it takes to flood", subtitle = "Main rains, June to September. A 5-year storm has a 20% chance in any year. Flood strips are drawn one cell wider for legibility", caption = paste0(strwrap(src, 150), collapse = "\n")), "25_flood_hazard_map.png")

dl <- c("0.2-0.5 m","0.5-1 m","1-2 m","Over 2 m"); dc <- setNames(c("#BDD7E7","#6BAED6","#2171B5","#08306B"), dl)
dm <- function(k, t) { r <- thick(dep[[k]]) |> mask(dep[[k]]); d <- rdf(r, 1e7) |> filter(v >= WET); d$c <- cut(d$v, c(0, .5, 1, 2, 99), labels = dl, right = FALSE)
  ggplot() + geom_sf(data = city, fill = "white", colour = NA) + ink + geom_raster(data = d, aes(x, y, fill = c), show.legend = TRUE) + scale_fill_manual(values = dc, limits = dl, drop = FALSE, name = "Deepest water") + site_layer(2.8) + map_furniture(bb) + view(bb) + theme_map() + theme(legend.position = c(.87, .17)) + labs(title = t, subtitle = sprintf("%.0f mm in 6 hours. %.1f km2 of the city flooded", rain_tab$h6_mm[match(as.numeric(sub("rp", "", k)), RP)], cx$flooded_km2[cx$storm == k])) }
save_map((dm("rp5", "5-year storm") | dm("rp100", "100-year storm")) + plot_annotation(title = "Modelled flood depth outside river channels", theme = theme_map(13), caption = src), "26_flood_depth_5y_100y.png", 15, 8.6)

one <- function(i) { b <- buffers[i, ]; v <- vect(b); r <- mask(crop(hc, v, snap = "out"), v, touches = TRUE); d <- rdf(r, 1e7); d$c <- factor(lab5[6 - round(d$v)], lab5); x <- st_bbox(st_buffer(b, 60)); B <- bl[b, ]; cxy <- st_coordinates(st_centroid(st_geometry(B))); w <- extract(dep[["rp25"]], cxy)[, 1] >= WET
  q <- rp[lengths(st_intersects(rp, b)) > 0 & rp$rp25 >= .3, ]; m <- suppressWarnings(st_intersection(main, b)); u <- suppressWarnings(st_intersection(wat, b))
  ggplot() + geom_raster(data = d, aes(x, y, fill = c), show.legend = TRUE) + scale_fill_manual(values = fc, limits = lab5, drop = FALSE, name = "Floods in a") + geom_sf(data = B, fill = "grey70", colour = NA) + geom_sf(data = B[which(w), ], fill = "#C4161C", colour = NA) + geom_sf(data = m, colour = "grey25", linewidth = .45) + geom_sf(data = u, colour = "#2B7BBA", linewidth = .5) +
    geom_point(data = st_drop_geometry(q), aes(X, Y), colour = "#FF7F00", size = 1.5) + geom_sf(data = b, fill = NA, linewidth = .5) + geom_sf(data = sites[i, ], fill = NA, colour = "black", linewidth = 1) + view(x) + theme_map(10) +
    labs(title = site_label[sites$code[i]], subtitle = sprintf("25-year storm: %.1f%% of the area, %s buildings,\n%s m of main road", S$pct_25y[i], comma(S$buildings_25y[i]), comma(S$main_road_m_25y[i]))) }
save_map(wrap_plots(lapply(1:6, one), ncol = 3, guides = "collect") + plot_annotation(title = "Flood hazard inside each 1 km site buffer", subtitle = "Red: buildings with 0.2 m or more in a 25-year storm. Orange dots: main road under 0.3 m or more; bridge decks are not checked. Black outline: site", theme = theme_map(13), caption = paste0(src, "\nSite outlines from your own 6_LOCATIONS file (AI University = ICT Park).")), "27_flood_six_sites.png", 14, 10.6)

ts <- function(...) theme_chart(11) + theme(...)
p1 <- ggplot(mon, aes(month, rain_mm)) + geom_col(aes(fill = m == 11), show.legend = FALSE) + geom_text(aes(label = round(rain_mm)), vjust = -.4, size = 3.2) + scale_fill_manual(values = c("#6BAED6", "#E6550D")) + ts() + scale_y_continuous(expand = expansion(c(0, .12))) + labs(title = "Mean monthly rain, mm (COP32 month in orange)", x = NULL, y = NULL, subtitle = sprintf("Gauge, %d complete years, %d-%d", length(full), min(full), max(full)))
p2 <- ggplot(mon, aes(month, wettest_day_mm)) + geom_col(aes(fill = m == 11), show.legend = FALSE) + geom_hline(yintercept = rain_tab$daily_mm[1], linetype = 2) + annotate("text", x = 12.4, y = rain_tab$daily_mm[1] + 4, label = "5-year daily rain", hjust = 1, size = 3.2) + geom_text(aes(label = round(wettest_day_mm)), vjust = -.4, size = 3.2) + scale_fill_manual(values = c("#6BAED6", "#E6550D")) + ts() + scale_y_continuous(expand = expansion(c(0, .12))) + labs(title = "Wettest day recorded in each month, mm", subtitle = "Same gauge and years", x = NULL, y = NULL)
xs <- data.frame(T = exp(seq(log(1.05), log(200), length = 200))); xs$q <- qG(xs$T); br <- apply(replicate(500, { g <- gum(qG(1 / (1 - runif(length(amax))))); qG(xs$T, g) }), 1, quantile, c(.05, .95)); xs$lo <- br[1, ]; xs$hi <- br[2, ]; ob <- data.frame(q = sort(amax)); ob$T <- 1 / (1 - (seq_along(amax) - .44) / (length(amax) + .12))
p3 <- ggplot(xs, aes(T, q)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#C6DBEF") + geom_line(colour = "#08519C", linewidth = 1) + geom_point(data = ob, size = 1.6) + geom_point(data = data.frame(T = RP, q = qG(RP)), colour = "#C4161C", size = 3) + geom_text(data = data.frame(T = RP, q = qG(RP)), aes(label = sprintf("%d mm", round(q))), vjust = -1.4, hjust = 1.15, colour = "#C4161C", fontface = "bold", size = 3.6) + scale_x_log10(breaks = c(2, 5, 10, 25, 50, 100)) + ts() + labs(title = "Design rain: largest day by return period", subtitle = "Dots: yearly maxima 1980-2018. Line: Gumbel fit. Band: 90% range", x = "Return period, years", y = "mm in a day")
hy <- bind_rows(lapply(RP, \(T) data.frame(t = seq(5, 360, 5) / 60, i = storm(T) * 12, s = paste0(T, "-year")))); hy$s <- factor(hy$s, paste0(RP, "-year"))
p4 <- ggplot(hy, aes(t, i, colour = s)) + geom_step(linewidth = .8) + scale_colour_manual(values = c("#6BAED6","#2171B5","#08306B"), name = NULL) + ts(legend.position = c(.88, .75)) + labs(title = "Design storms fed to the model", subtitle = "5 minute rain intensity, mm per hour", x = "Hours from start", y = NULL)
save_map((p1 | p2) / (p3 | p4) + plot_annotation(title = "Rain that drives the flood maps", theme = theme_map(14), caption = "Season: NOAA GHCN-Daily, Addis Ababa Bole. Yearly maxima: Agza 2026, Hydrology 14(1), Table 2. Short-duration split: Ethiopian Roads Authority formula."), "28_flood_rain_season_design.png", 13, 9.4)

# The method diagram (map 29) is drawn in 11_method_diagrams.R
