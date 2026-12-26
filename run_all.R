# Runs the whole project from this folder, one fresh R session per step (needs about 2 GB of memory).
# Downloads are skipped when data/processed is already filled.
steps <- c("01_download_data", "02_base_map", "03_traffic_crash", "04_access_routes", "05_fire",
           "06_heat", "07_air", "08_crowd_context", "09_flood", "10_risk_summary", "11_method_diagrams", "12_admin_boundaries", "13_hotels_woreda",
           "14_flood_runoff_vulnerability", "15_interactive_map")
rs <- file.path(R.home("bin"), "Rscript")
for (s in steps) { message("== ", s)
  if (system2(rs, shQuote(file.path("R", paste0(s, ".R")))) != 0) stop("Step failed: ", s) }
writeLines(system2(rs, c("-e", shQuote("invisible(lapply(c('sf','terra','spdep','igraph','ggplot2','patchwork','MASS','dbscan','comf'), library, character.only = TRUE)); print(sessionInfo())")), stdout = TRUE, stderr = FALSE), "tables/session_info.txt")
message("Done. Maps are in maps/, tables in tables/")
