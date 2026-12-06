# ==============================================================================
# OFFLINE MAP FILES FOR EVERY PARK
# ==============================================================================
# Writes one KML per park with the trails you have not run yet, plus one for all
# parks, to exports/ (git-ignored). Open them on your phone in Organic Maps to
# see them with no signal: AirDrop, email or a cloud drive gets them there.
# The app's "Offline map for your phone" panel does the same for one park at a
# time, with whatever settings are on screen.
#
# Uses the app's defaults: default_match_m, service roads left out, the
# exclusion rules in exclude_rules_default and your app/exclusions.geojson.
# Run after 03_match_runs_to_trails.R (run_all.R does not call this).

library(sf)
library(dplyr)

source("00_config.R")
source("app/exclusions.R")
source("app/offline_export.R")
sf_use_s2(FALSE)

export_format  <- "kml"        # or "gpx"
export_dir     <- file.path(dir_project, "exports")
export_run_too <- FALSE        # TRUE: also draw trails already run, in green

D <- readRDS(file.path(dir_data, "app_data.rds"))
manual <- read_exclusions("app/exclusions.geojson")
hits <- rule_hits(D$trails_proj, D$params, "Outside park boundaries")
ex <- apply_exclusions(D$trails_proj, hits, exclude_rules_default, manual)

scope <- D$trails_ll %>% filter(!is_service, !trail_id %in% ex$trail_id)
pieces <- coverage_pieces_at(D$node_dist, D$trails_proj, default_match_m) %>% filter(trail_id %in% scope$trail_id)
parks <- setdiff(sort(unique(scope$park)), "Outside park boundaries")

dir.create(export_dir, showWarnings = FALSE)
for (pk in c(parks, "")) {
  ids <- if (nzchar(pk)) scope$trail_id[scope$park == pk] else scope$trail_id
  f <- file.path(export_dir, offline_names(pk, export_format)$file)
  msg <- export_offline(f, export_format, filter(pieces, trail_id %in% ids), scope, st_crs(D$trails_proj),
                        park = pk, thr = default_match_m, include_run = export_run_too)
  message(sprintf("%-40s %s", basename(f), sub(",.*", "", msg)))
}
message("Wrote ", length(parks) + 1, " files to ", export_dir)
