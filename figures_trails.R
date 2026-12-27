# ==============================================================================
# TRAIL COMPLETION FOR THE FIGURES (sourced by 04 and 05)
# ==============================================================================
# Works as in the app: service roads, exclusions and minor sections are left out
# of the totals. Always uses every run downloaded. Makes:
#   nodes     one row per 10 m of trail in the chosen parks, with the day it was first run
#   counted   the same without the minor sections

source("app/exclusions.R")
source("app/offline_export.R")
source("app/minor.R")

node_dist  <- readRDS(file.path(dir_data, "node_dist.rds"))
node_first <- readRDS(file.path(dir_data, "node_first_run.rds"))

# trails that count: in the chosen parks, not service roads, not excluded
rules    <- mget(c("rule_closed_pattern", "rule_proposed_pattern", "rule_road_types",
                   "minor_short_m", "minor_spur_m", "minor_name_pattern"))
manual   <- read_exclusions("app/exclusions.geojson")
excluded <- apply_exclusions(trails_all, rule_hits(trails_all, rules, "Outside park boundaries"), exclude_rules_default, manual)
scope    <- filter(trails_all, park %in% fig_parks, !is_service, !trail_id %in% excluded$trail_id)

# minor sections: parking lots, short bits and stubs
gaps  <- coverage_pieces_at(node_dist, trails_all, default_match_m, ll = FALSE)
minor <- find_minor(gaps, trails_all, segment_dead_ends(trails_all, route_snap_m), scope$trail_id,
                    minor_rules_default, rules, manual, route_snap_m)

nodes <- node_dist %>%
  filter(trail_id %in% scope$trail_id) %>%
  left_join(node_first, by = c("trail_id", "node_i")) %>%
  mutate(minor = paste(trail_id, node_i) %in% minor_nodes(minor, gaps, node_dist),
         park  = scope$park[match(trail_id, scope$trail_id)],
         miles = scope$length_m[match(trail_id, scope$trail_id)] / n_nodes / MI)
counted <- filter(nodes, !minor)
