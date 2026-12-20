# ==============================================================================
# SCRIPT 3: MATCH RUNS TO TRAILS
# ==============================================================================
# For every trail node, finds the distance to the nearest point on any run.
# The match threshold itself is applied in the app, so the slider works without
# re-running this script. Re-run this after every download.
#
# Output: data/node_dist.rds (trail_id, node_i, dist_m)
#         data/node_first_run.rds (trail_id, node_i, first_date, first_activity)
#         data/park_runs.rds (miles run inside each park boundary)
#         data/app_data.rds  (everything the Shiny app needs, in lat/lon)

library(sf)
library(dplyr)
library(purrr)
library(RANN)      # fast nearest neighbour (KD-tree)

source("00_config.R")
sf_use_s2(FALSE)

activities <- readRDS(file.path(dir_data, "activities.rds"))
streams    <- readRDS(file.path(dir_data, "streams.rds"))
trails     <- readRDS(file.path(dir_data, "trails.rds"))
nodes      <- readRDS(file.path(dir_data, "nodes.rds"))
parks      <- readRDS(file.path(dir_data, "parks.rds"))

if (!"source" %in% names(streams)) streams$source <- "stream"
src <- streams %>% distinct(activity_id, source) %>% count(source)
message("Activities by track source: ", paste0(src$source, " = ", src$n, collapse = ", "))
if (any(src$source == "summary")) {
  message("  'summary' tracks are simplified polylines and match poorly. See 01_download.R.")
}

# ------------------------------------------------------------------------------
# 1. RUN TRACKS AS LINES (in metres), split at GPS gaps
# ------------------------------------------------------------------------------
pts <- st_as_sf(streams, coords = c("lng", "lat"), crs = crs_global, remove = FALSE) %>%
  st_transform(crs_projected)
xy  <- st_coordinates(pts)

track <- tibble(activity_id = pts$activity_id, time = pts$time, x = xy[, 1], y = xy[, 2]) %>%
  arrange(activity_id, time) %>%
  group_by(activity_id) %>%
  mutate(step  = sqrt((x - lag(x))^2 + (y - lag(y))^2),
         piece = cumsum(is.na(step) | step > run_gap_m)) %>%   # new piece after a gap
  ungroup()

# keep only the study area: within 5 km of any trail
bb <- st_bbox(trails)
track <- track %>%
  group_by(activity_id) %>%
  filter(any(x >= bb["xmin"] - 5000 & x <= bb["xmax"] + 5000 & y >= bb["ymin"] - 5000 & y <= bb["ymax"] + 5000)) %>%
  ungroup()

message("Median spacing between track points: ", round(median(track$step, na.rm = TRUE), 1),
        " m (full-resolution running tracks are 1 to 5 m)")

pieces <- track %>%
  group_by(activity_id, piece) %>%
  filter(n() >= 2) %>%
  group_split()

run_lines <- st_sf(
  activity_id = map_chr(pieces, ~ .x$activity_id[1]),
  piece       = map_int(pieces, ~ as.integer(.x$piece[1])),
  geometry    = st_sfc(map(pieces, ~ st_linestring(as.matrix(.x[, c("x", "y")]))), crs = crs_projected)
)
message(length(unique(run_lines$activity_id)), " activities in the study area")

# ------------------------------------------------------------------------------
# 2. DENSIFY RUNS AND BUILD THE SEARCH INDEX
# ------------------------------------------------------------------------------
run_dense <- st_segmentize(run_lines, dfMaxLength = run_densify_m)
run_pts   <- st_cast(run_dense, "POINT", warn = FALSE)      # keeps activity_id per point
run_xy    <- st_coordinates(run_pts)
message(nrow(run_xy), " densified run points")

# ------------------------------------------------------------------------------
# 3. NEAREST RUN DISTANCE FOR EVERY NODE
# ------------------------------------------------------------------------------
node_xy <- st_coordinates(nodes)
nn <- RANN::nn2(data = run_xy, query = node_xy, k = 1)
node_dist <- nodes %>%
  st_drop_geometry() %>%
  select(trail_id, node_i, n_nodes) %>%
  mutate(dist_m = pmin(nn$nn.dists[, 1], max_node_dist_m))

# ------------------------------------------------------------------------------
# 3b. THE DAY EACH NODE WAS FIRST RUN (for the year-in-review animations)
# ------------------------------------------------------------------------------
# Day by day in date order: each day's run points are searched only for nodes
# not yet run that lie near that day's tracks, and a node takes the first day
# a point came within default_match_m. Exact to the day; only nodes ever run
# get a row. Also records which activity it was.
run_date <- activities$date[match(run_pts$activity_id, activities$id)]
node_first <- tibble(trail_id = nodes$trail_id, node_i = nodes$node_i,
                     first_date = as.Date(NA), first_activity = NA_character_)
todo <- node_dist$dist_m <= default_match_m                       # nodes that will ever be run
for (d in sort(unique(run_date))) {
  on_day <- which(run_date == d)
  bx <- apply(run_xy[on_day, 1:2, drop = FALSE], 2, range)
  cand <- which(todo & node_xy[, 1] >= bx[1, 1] - default_match_m & node_xy[, 1] <= bx[2, 1] + default_match_m &
                       node_xy[, 2] >= bx[1, 2] - default_match_m & node_xy[, 2] <= bx[2, 2] + default_match_m)
  if (!length(cand)) next
  nd <- RANN::nn2(run_xy[on_day, 1:2, drop = FALSE], node_xy[cand, , drop = FALSE], k = 1)
  hit <- nd$nn.dists[, 1] <= default_match_m
  node_first$first_date[cand[hit]] <- as.Date(d, origin = "1970-01-01")
  node_first$first_activity[cand[hit]] <- run_pts$activity_id[on_day[nd$nn.idx[hit, 1]]]
  todo[cand[hit]] <- FALSE
}
node_first <- filter(node_first, !is.na(first_date))
message(sprintf("First-run dates for %d nodes, %s to %s", nrow(node_first),
                format(min(node_first$first_date)), format(max(node_first$first_date))))

# quick look at the default threshold
cov <- node_dist %>% group_by(trail_id) %>% summarise(frac = mean(dist_m <= default_match_m), .groups = "drop") %>%
  inner_join(st_drop_geometry(trails), by = "trail_id")
message(sprintf("At %d m: %.1f of %.1f trail miles run (%.1f%%), service roads excluded",
                as.integer(default_match_m),
                sum(cov$frac * cov$length_m * !cov$is_service) / 1609.344,
                sum(cov$length_m * !cov$is_service) / 1609.344,
                100 * sum(cov$frac * cov$length_m * !cov$is_service) / sum(cov$length_m * !cov$is_service)))

# ------------------------------------------------------------------------------
# 4. MILES RUN INSIDE EACH PARK
# ------------------------------------------------------------------------------
# Counted from the densified points (one every run_densify_m), which is accurate
# to a few metres per run and far faster than st_intersection on 600+ lines.
hits <- st_intersects(parks, run_pts)
park_runs <- tibble(
  park   = parks$park,
  run_mi = lengths(hits) * run_densify_m / 1609.344,
  n_runs = map_int(hits, ~ {
    if (!length(.x)) return(0L)
    tab <- table(run_pts$activity_id[.x])
    as.integer(sum(tab * run_densify_m >= 100))            # at least 100 m inside the park
  }),
  run_ids = map(hits, ~ names(which(table(run_pts$activity_id[.x]) * run_densify_m >= 100)))
)

# ------------------------------------------------------------------------------
# 5. BUNDLE FOR THE APP (lat/lon for leaflet, metres kept for line splitting)
# ------------------------------------------------------------------------------
# The map layer is simplified by run_display_simplify_m (1 m by default) only to
# keep leaflet responsive. Matching above used the unsimplified tracks. The old
# version used 3 m here.
runs_ll <- run_lines
if (run_display_simplify_m > 0) runs_ll <- st_simplify(runs_ll, dTolerance = run_display_simplify_m)
runs_ll <- runs_ll %>%
  st_transform(crs_global) %>%
  left_join(activities %>% select(id, run_name = name, date, distance_km = distance, distance_mi),
            by = c("activity_id" = "id"))

app_data <- list(
  built        = Sys.Date(),
  params       = list(node_spacing_m = node_spacing_m, max_node_dist_m = max_node_dist_m,
                      default_match_m = default_match_m, done_fraction = done_fraction,
                      route_snap_m = route_snap_m, route_default_mi = route_default_mi,
                      route_max_mi = route_max_mi,
                      exclude_rules_default = exclude_rules_default, rule_closed_pattern = rule_closed_pattern,
                      rule_proposed_pattern = rule_proposed_pattern, rule_road_types = rule_road_types,
                      minor_rules_default = minor_rules_default, minor_count_default = minor_count_default,
                      minor_short_m = minor_short_m, minor_spur_m = minor_spur_m,
                      minor_name_pattern = minor_name_pattern,
                      focus_parks = focus_parks, focus_title = focus_title),
  trail_source = trail_source,                   # "osm" adds the OpenStreetMap credit in the app
  activities   = activities,
  totals       = list(runs = nrow(activities), miles = sum(activities$distance_mi, na.rm = TRUE),
                      runs_in_area = length(unique(run_lines$activity_id))),
  trails_proj  = trails,                         # metres, for cutting run / unrun pieces
  trails_ll    = st_transform(trails, crs_global),
  node_dist    = node_dist,
  parks_ll     = parks %>% st_simplify(dTolerance = 5) %>% st_transform(crs_global) %>%
                   left_join(park_runs, by = "park"),
  runs_ll      = runs_ll
)

saveRDS(node_dist, file.path(dir_data, "node_dist.rds"))
saveRDS(node_first, file.path(dir_data, "node_first_run.rds"))
saveRDS(park_runs, file.path(dir_data, "park_runs.rds"))
saveRDS(app_data,  file.path(dir_data, "app_data.rds"))
message("Saved data/app_data.rds. Run the app with: shiny::runApp('app')")
