# ==============================================================================
# SCRIPT 6 (optional): EVERY RUN IN THE BAY AREA
# ==============================================================================
# Runs that START inside all_runs_area (00_config.R), on any road or trail. The
# map closes in on the runs that count, so the area only decides what is too
# far away. Written to figures/:
#
#   all_1_heatmap.png    every run on one map
#   all_2_by_month.png   one small map per month
#   all_replay, all_elapsed, all_time_of_day, all_by_month   animations

source("figures_common.R")
source("figures_animations.R")

# ------------------------------------------------------------------------------
# WHICH RUNS
# ------------------------------------------------------------------------------
area <- if (is.character(all_runs_area)) all_runs_areas[[all_runs_area]] else all_runs_area
starts <- track_full[!duplicated(track_full$activity_id), ]
near <- starts$activity_id[between(starts$lon, area[["xmin"]], area[["xmax"]]) &
                           between(starts$lat, area[["ymin"]], area[["ymax"]])]

run_names <- function(ids) with(acts[match(ids, acts$id), ], sprintf("%s (%s)", name, format(date, "%b %d, %Y")))
message(sprintf("%s: %d runs, %d too far away", all_runs_title, length(near), nrow(starts) - length(near)))
message("  left out: ", paste(run_names(setdiff(starts$activity_id, near)), collapse = "; "))

points <- filter(track_full, activity_id %in% near)
runs   <- filter(acts, id %in% near)
BOX <- with(points, square_box(c(min(x), min(y), max(x), max(y))))
width <- BOX[["xmax"]] - BOX[["xmin"]]

# if one far run makes the rest tiny, tighten all_runs_area
edges <- with(points, activity_id[c(which.max(y), which.min(y), which.max(x), which.min(x))])
message(sprintf("  map %.0f miles wide, edges set by: ", width / MI),
        paste(c("north", "south", "east", "west"), run_names(edges), collapse = "; "))

thin <- thin_track(points, BOX)

# ------------------------------------------------------------------------------
# STILLS
# ------------------------------------------------------------------------------
message("Static maps")
save_png(ggplot(points, aes(x, y, group = piece)) +
           map_base(BOX, 1800) +
           geom_path(colour = PAL$run, linewidth = 0.35, alpha = 0.65) +
           map_labels(BOX) + theme_map() +
           labs(title = all_runs_title, subtitle = sprintf("%d runs, %s miles", nrow(runs), commas(sum(runs$distance_mi)))) +
           theme(plot.title = element_text(face='bold',size=18), plot.subtitle = element_text(face='bold',size=14)),
         "all_1_heatmap.png")

months <- runs %>%
  group_by(month = format(date, "%Y-%m")) %>%
  summarise(label = format(date[1], "%b %Y"))
columns <- min(5, ceiling(sqrt(nrow(months))))
rows <- ceiling(nrow(months) / columns)
save_png(thin %>%
           mutate(panel = factor(format(date, "%Y-%m"), months$month, months$label)) %>%
           ggplot(aes(x, y, group = piece)) +
           map_base(BOX, 500, linewidth = 0.2) +
           geom_path(colour = PAL$run, linewidth = 0.4, alpha = 0.85) +
           facet_wrap(~ panel, ncol = columns) +
           theme_map(9) + theme(strip.text = element_text(colour = PAL$ink, margin = margin(4, 0, 4, 0)),
                                panel.spacing = unit(6, "pt"), plot.title = element_text(size = 14)) +
           labs(title = "") +
           theme(plot.title = element_text(face='bold',size=18), strip.text = element_text(face='bold',size=14)),
         "all_2_by_month.png", width = 2.6 * columns, height = 2.85 * rows + 0.4)

# ---------------------------------------------------------------strip.text = # ------------------------------------------------------------------------------
# ANIMATIONS
# ------------------------------------------------------------------------------
if (figures_animations) {
  message("Animations")
  anim_replay(thin, BOX, "all_replay")
  anim_elapsed(thin, BOX, "all_elapsed")
  anim_time_of_day(thin, BOX, "all_time_of_day")
  anim_by_month(thin, BOX, "all_by_month")
}

upload_figures()
message("Done: ", length(out), " files in ", dir_figures)
