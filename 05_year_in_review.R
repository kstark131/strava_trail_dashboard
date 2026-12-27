# ==============================================================================
# SCRIPT 5 (optional): YEAR IN REVIEW
# ==============================================================================
# Every run from review_start to review_end, on any road or trail. The maps show
# the runs that START inside review_area and close in on those; the numbers and
# charts count them all. Settings are under FIGURES in 00_config.R. Written to figures/:
#
#   yir_poster.png          the year in numbers
#   yir_heatmap.png         every run on one map
#   yir_months.png          one small map per month
#   yir_new_vs_repeat.png   miles per month: trail you had never run before, and the rest
#   yir_calendar.png        miles run every day
#   yir_top10_longest.png   the 10 longest runs
#   yir_top10_climbs.png    The Sufferfest (top 10 climbs)
#   yir_replay, yir_elapsed, yir_time_of_day, yir_by_month, yir_proportional
#                           animations, chosen by review_animations

source("figures_common.R")
source("figures_animations.R")
source("figures_trails.R")
library(patchwork)

# ------------------------------------------------------------------------------
# 1. WHICH RUNS
# ------------------------------------------------------------------------------
first_day <- as.Date(review_start)
last_day  <- if (nzchar(review_end)) as.Date(review_end) else max(acts$date)
acts <- filter(acts, between(date, first_day, last_day))
track_full <- filter(track_full, activity_id %in% acts$id)

area <- if (is.character(review_area)) review_areas[[review_area]] else review_area
starts <- track_full[!duplicated(track_full$activity_id), ]
near <- starts$activity_id[between(starts$lon, area[["xmin"]], area[["xmax"]]) &
                           between(starts$lat, area[["ymin"]], area[["ymax"]])]

run_names <- function(ids) with(acts[match(ids, acts$id), ], sprintf("%s (%s)", name, format(date, "%b %d, %Y")))
message(sprintf("%s: %d runs, %d too far away to map", review_title, length(near), nrow(starts) - length(near)))
message("  not on the maps: ", paste(run_names(setdiff(starts$activity_id, near)), collapse = "; "))

points <- filter(track_full, activity_id %in% near)
BOX <- with(points, square_box(c(min(x), min(y), max(x), max(y))))
width <- BOX[["xmax"]] - BOX[["xmin"]]

# if one far run makes the rest tiny, tighten review_area
edges <- with(points, activity_id[c(which.max(y), which.min(y), which.max(x), which.min(x))])
message(sprintf("  map %.0f miles wide, edges set by: ", width / MI),
        paste(c("north", "south", "east", "west"), run_names(edges), collapse = "; "))

# ------------------------------------------------------------------------------
# 2. MAPS
# ------------------------------------------------------------------------------
message("Maps")
save_png(ggplot(points, aes(x, y, group = piece)) +
           map_base(BOX, 1800) +
           run_lines(0.35) +
           map_labels(BOX) + theme_map() +
           labs(title = review_title, subtitle = sprintf("%d runs, %s miles", length(near), commas(sum(acts$distance_mi[acts$id %in% near])))) +
           theme(plot.title = element_text(face = "bold", size = 18), plot.subtitle = element_text(face = "bold", size = 14)),
         "yir_heatmap.png")

months <- acts %>% filter(id %in% near) %>%
  group_by(month = format(date, "%Y-%m")) %>%
  summarise(label = format(date[1], "%b %Y"))
columns <- min(5, ceiling(sqrt(nrow(months))))
rows <- ceiling(nrow(months) / columns)
save_png(thin_track(points, BOX) %>%
           mutate(panel = factor(format(date, "%Y-%m"), months$month, months$label)) %>%
           ggplot(aes(x, y, group = piece)) +
           map_base(BOX, 500, linewidth = 0.2) +
           run_lines(0.4, 0.85) +
           facet_wrap(~ panel, ncol = columns) +
           theme_map(9) + theme(strip.text = element_text(colour = PAL$ink, face = "bold", size = 14, margin = margin(4, 0, 4, 0)),
                                panel.spacing = unit(6, "pt")),
         "yir_months.png", width = 2.6 * columns, height = 2.85 * rows + 0.4)

# ------------------------------------------------------------------------------
# 3. MILES BY MONTH, NEW TRAIL AND REPEAT
# ------------------------------------------------------------------------------
# New trail is trail in the chosen parks that no earlier run had covered, in any year
message("Charts")
month_of <- function(date) as.Date(format(date, "%Y-%m-01"))
theme_chart <- theme_minimal(base_size = 11) + theme_page +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = PAL$empty),
        axis.text = element_text(colour = PAL$muted), axis.title = element_text(colour = PAL$muted),
        plot.margin = margin(14, 14, 10, 14))

by_month <- full_join(acts %>% group_by(month = month_of(date)) %>% summarise(run = sum(distance_mi)),
                      counted %>% filter(between(first_date, first_day, last_day)) %>% group_by(month = month_of(first_date)) %>% summarise(new = sum(miles)),
                      by = "month") %>%
  mutate(new = coalesce(new, 0), other = pmax(run - new, 0))

save_png(by_month %>%
           pivot_longer(c(other, new)) %>%
           mutate(name = factor(name, c("other", "new"), c("Repeat", "New trail"))) %>%
           ggplot(aes(month, value, fill = name)) +
           geom_col(width = 24) +
           geom_text(data = filter(by_month, new >= 0.1), aes(month, run, label = sprintf("%.1f", new)), inherit.aes = FALSE,
                     vjust = -0.5, size = 3, colour = PAL$run) +
           scale_fill_manual(values = c(PAL$not_run, PAL$run), name = NULL) +
           scale_x_date(date_labels = "%b", breaks = unique(by_month$month)) +
           scale_y_continuous(expand = expansion(c(0, 0.12))) +
           labs(title = paste(review_title, "miles by month"), x = NULL, y = NULL) +
           theme_chart + theme(legend.position = "top", legend.justification = "left"),
         "yir_new_vs_repeat.png", width = 9, height = 6)

# ------------------------------------------------------------------------------
# 4. CALENDAR (at most a year, ending with the latest run)
# ------------------------------------------------------------------------------
calendar_start <- max(first_day, max(acts$date) - 364)
calendar <- tibble(date = calendar_start + 0:364) %>%
  left_join(acts %>% group_by(date) %>% summarise(miles = sum(distance_mi)), by = "date") %>%
  mutate(weekday = factor(format(date, "%a"), c("Sun", "Sat", "Fri", "Thu", "Wed", "Tue", "Mon")),
         week = (as.numeric(date - calendar_start) + as.numeric(format(calendar_start, "%u")) - 1) %/% 7)
month_starts <- filter(calendar, format(date, "%d") == "01")

save_png(ggplot(calendar, aes(week, weekday)) +
           geom_tile(aes(fill = miles), colour = PAL$bg, linewidth = 0.8) +
           scale_fill_gradient(low = colorRampPalette(c(PAL$empty, PAL$run))(4)[2], high = PAL$run, na.value = PAL$empty) +
           scale_x_continuous(breaks = month_starts$week, labels = format(month_starts$date, "%b"), position = "top", expand = c(0.01, 0)) +
           coord_equal() +
           labs(title = "Miles by day", x = NULL, y = NULL, fill = NULL) +
           theme_chart + theme(panel.grid.major.y = element_blank()),
         "yir_calendar.png", width = 10.8, height = 2.8)

# ------------------------------------------------------------------------------
# 5. TOP 10s
# ------------------------------------------------------------------------------
# Whole runs, each filling its own panel. `runs` is sorted, `label` names the panels.
top10_plot <- function(runs, label, colour, title = NULL) {
  track_full %>%
    filter(activity_id %in% runs$id) %>%
    mutate(rank = match(activity_id, runs$id)) %>%
    ggplot(aes(lon, lat, group = piece)) +
    geom_path(colour = colour, linewidth = 0.8, lineend = "round") +
    facet_wrap(~ rank, scales = "free", ncol = 5, labeller = as_labeller(\(rank) label[as.numeric(rank)])) +
    theme_map() + theme(strip.text = element_text(face = "bold", size = 9, colour = PAL$ink)) +
    labs(title = title)
}
longest <- slice_max(acts, distance_mi, n = 10, with_ties = FALSE)
save_png(top10_plot(longest, sprintf("%.1f mi", longest$distance_mi), PAL$run, "Longest runs"),
         "yir_top10_longest.png", width = 12, height = 6)

climbs <- slice_max(acts, elev_ft, n = 10, with_ties = FALSE)
save_png(top10_plot(climbs, paste(commas(climbs$elev_ft), "ft"), PAL$hot, "The Sufferfest"),
         "yir_top10_climbs.png", width = 12, height = 6)

# ------------------------------------------------------------------------------
# 6. POSTER
# ------------------------------------------------------------------------------
numbers <- tibble(
  value = c(commas(sum(acts$distance_mi)), nrow(acts), commas(sum(acts$elev_ft))),
  label = c("miles", "runs", "feet climbed"),
  x = c(0.2, 0.5, 0.8))
notes <- paste(sep = "\n",
  sprintf("Longest: %.1f mi, %s", longest$distance_mi[1], format(longest$date[1], "%b %d")),
  sprintf("Biggest climb: %s ft, %s", commas(climbs$elev_ft[1]), format(climbs$date[1], "%b %d")))

numbers_panel <- ggplot(numbers, aes(x)) +
  geom_text(aes(y = 0.65, label = value), size = 10, fontface = "bold", colour = PAL$run) +
  geom_text(aes(y = 0.15, label = label), size = 3.1, colour = PAL$muted) +
  xlim(0, 1) + ylim(0, 1) + theme_void()
notes_panel <- ggplot() +
  annotate("text", 0.5, 0, label = notes, size = 3.4, colour = PAL$ink, lineheight = 1.25) + xlim(0, 1) + theme_void()
map_panel <- ggplot(points, aes(x, y, group = piece)) +
  map_base(BOX, 900) + run_lines(0.25) + theme_void()

save_png(numbers_panel / notes_panel / map_panel + plot_layout(heights = c(0.35, 0.25, 1.6)) +
           plot_annotation(title = review_title,
                           theme = theme_map() + theme(plot.title = element_text(size = 26, face = "bold", hjust = 0.5))),
         "yir_poster.png", width = 5.4, height = 7)

# ------------------------------------------------------------------------------
# 7. ANIMATIONS
# ------------------------------------------------------------------------------
make_animations(review_animations, points, BOX, "yir")

upload_figures()
message("Done: ", length(out), " files in ", dir_figures)
