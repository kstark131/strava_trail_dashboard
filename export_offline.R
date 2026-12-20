# ==============================================================================
# OFFLINE MAP FILES FOR EVERY PARK
# ==============================================================================
# Writes one KML per focus park (focus_parks in 00_config.R) with the trails you
# have not run yet, plus one file with all of them, to exports/ (git-ignored).
# With focus_parks empty it writes every park plus an all-parks file. Open them on your phone in Organic Maps to
# see them with no signal: AirDrop, email or a cloud drive gets them there.
# The app's "Offline map for your phone" panel does the same for one park at a
# time, with whatever settings are on screen.
#
# Uses the app's defaults: default_match_m, service roads left out, the
# exclusion rules in exclude_rules_default, the minor-section rules in
# minor_rules_default (drawn amber) and your app/exclusions.geojson.
# Run after 03_match_runs_to_trails.R (run_all.R does not call this).

library(sf)
library(dplyr)

source("00_config.R")
source("app/exclusions.R")
source("app/offline_export.R")
source("app/minor.R")
sf_use_s2(FALSE)

export_format  <- "kml"        # or "gpx"
export_dir     <- file.path(dir_project, "exports")
export_run_too <- FALSE        # TRUE: also draw trails already run, in green
export_minor   <- TRUE         # FALSE: leave minor sections out of the files
export_parks   <- focus_parks  # character(0) = every park

D <- readRDS(file.path(dir_data, "app_data.rds"))
manual <- read_exclusions("app/exclusions.geojson")
hits <- rule_hits(D$trails_proj, D$params, "Outside park boundaries")
ex <- apply_exclusions(D$trails_proj, hits, exclude_rules_default, manual)

scope <- D$trails_ll %>% filter(!is_service, !trail_id %in% ex$trail_id)
params <- modifyList(as.list(D$params), list(minor_short_m = minor_short_m, minor_spur_m = minor_spur_m,
                                             minor_name_pattern = minor_name_pattern))
mn <- find_minor(coverage_pieces_at(D$node_dist, D$trails_proj, default_match_m, ll = FALSE), D$trails_proj,
                 segment_dead_ends(D$trails_proj, route_snap_m), scope$trail_id, minor_rules_default, params, manual,
                 route_snap_m)
pieces <- coverage_pieces_at(D$node_dist, D$trails_proj, default_match_m) %>% filter(trail_id %in% scope$trail_id) %>%
  mutate(minor = mn$reason[match(pid, mn$pid)])
parks <- setdiff(sort(unique(scope$park)), "Outside park boundaries")
if (length(export_parks)) {
  bad <- setdiff(export_parks, parks)
  if (length(bad)) warning("No trails to export for: ", paste(bad, collapse = ", "), call. = FALSE)
  parks <- intersect(export_parks, parks)
}
# the combined file: "" = every park, one line per park; otherwise one line per trail
all_label <- if (length(export_parks)) focus_title else ""

dir.create(export_dir, showWarnings = FALSE)
for (pk in c(parks, all_label)) {
  ids <- if (nzchar(pk) && pk != focus_title) scope$trail_id[scope$park == pk] else scope$trail_id[scope$park %in% parks]
  f <- file.path(export_dir, offline_names(pk, export_format)$file)
  msg <- export_offline(f, export_format, filter(pieces, trail_id %in% ids), scope, st_crs(D$trails_proj),
                        park = pk, thr = default_match_m, include_run = export_run_too, include_minor = export_minor)
  message(sprintf("%-40s %s", basename(f), sub(", as of.*", "", msg)))
}
message("Wrote ", length(parks) + 1, " files to ", export_dir)
