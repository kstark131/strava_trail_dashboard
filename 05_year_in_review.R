# ==============================================================================
# SCRIPT 5 (optional): YEAR IN REVIEW
# ==============================================================================
# Trail completion through the period (figures_year) in the chosen parks
# (figures_parks). Written to figures/:
#
#   yir_trails_filling           animation: trail lights up the day you first run it
#   yir_heatmap_by_month         animation: the map filling month by month
#   yir_completion_race          animation: % of each park's trails run
#   yir_completion_by_park.png   the same as a still
#   yir_new_vs_repeat.png        miles per month, new trail and the rest
#   yir_parks.png                one small map per park
#   yir_calendar.png             every day: miles run, days with new trail
#   yir_poster.png               the year in numbers
#
# Completion works as in the app: service roads, exclusions and minor sections
# are left out of the totals.

source("figures_common.R")
source("figures_animations.R")
source("app/exclusions.R")
source("app/offline_export.R")
source("app/minor.R")
library(patchwork)

start <- period[1]
percent <- function(x) sprintf(ifelse(x < 0.1, "%.1f%%", "%.0f%%"), 100 * x)
month_of <- function(date) as.Date(format(date, "%Y-%m-01"))

# ------------------------------------------------------------------------------
# 1. WHEN WAS EACH BIT OF TRAIL FIRST RUN?
# ------------------------------------------------------------------------------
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

# one row per node (a point about every 10 m of trail)
status_of <- function(date) case_when(is.na(date) ~ "not run", date < start ~ "before", TRUE ~ "this year")
nodes <- node_dist %>%
  filter(trail_id %in% scope$trail_id) %>%
  left_join(node_first, by = c("trail_id", "node_i")) %>%
  mutate(first_date = replace(first_date, first_date > period_end, NA),
         status = status_of(first_date),
         minor  = paste(trail_id, node_i) %in% minor_nodes(minor, gaps, node_dist),
         park   = scope$park[match(trail_id, scope$trail_id)],
         miles  = scope$length_m[match(trail_id, scope$trail_id)] / n_nodes / MI)
counted <- filter(nodes, !minor)

total_mi  <- sum(counted$miles)
before_mi <- sum(counted$miles[counted$status == "before"])
new_mi    <- sum(counted$miles[counted$status == "this year"])
message(sprintf("%.1f new trail miles; %s of trail run", new_mi, percent((before_mi + new_mi) / total_mi)))

parks <- counted %>%
  group_by(park) %>%
  summarise(total = sum(miles), before = sum(miles[status == "before"]), new = sum(miles[status == "this year"])) %>%
  mutate(pct_start = before / total, pct_end = (before + new) / total) %>%
  arrange(desc(new))
active_parks <- parks$park[parks$new >= 0.25]

# the trail lines, cut wherever the first-run day changes
trail_pieces <- nodes %>%
  arrange(trail_id, node_i) %>%
  mutate(day = coalesce(as.numeric(first_date), 0),
         cut = cumsum(coalesce(trail_id != lag(trail_id) | minor != lag(minor) | day != lag(day), TRUE))) %>%
  group_by(cut, trail_id, park, first_date, status, minor) %>%
  summarise(from = (min(node_i) - 1) / n_nodes[1], to = max(node_i) / n_nodes[1], .groups = "drop")
lines <- st_geometry(trails_all)[match(trail_pieces$trail_id, trails_all$trail_id)]
trail_pieces <- st_sf(trail_pieces, geometry = st_sfc(Map(line_substring, lines, trail_pieces$from, trail_pieces$to),
                                                      crs = crs_projected))

# ------------------------------------------------------------------------------
# 2. MAP ANIMATIONS
# ------------------------------------------------------------------------------
anim_trails_filling <- function(runs) {
  force(runs)                                    # so it is sent to the workers as data
  # trail lines as points, so draw_runs() can draw them
  xy <- st_coordinates(trail_pieces)
  trail <- data.frame(x = xy[, "X"], y = xy[, "Y"], piece = xy[, "L1"],
                      st_drop_geometry(trail_pieces)[xy[, "L1"], c("first_date", "status")])
  not_run    <- filter(trail, status == "not run")
  run_before <- filter(trail, status == "before")
  run_now    <- filter(trail, status == "this year")

  days <- seq(start, period_end, length.out = 200)
  new_by <- vapply(days, function(d) sum(counted$miles[counted$status == "this year" & counted$first_date <= d]), 0)
  animate_map("yir_trails_filling", EXT,
              title = paste0(figures_title, ": ", format(days, "%b %d, %Y")),
              subtitle = sprintf("%s of trail run  \u00b7  %.1f new trail miles", percent((before_mi + new_by) / total_mi), new_by),
              draw = function(i) {
                done <- run_now$first_date <= days[i]
                draw_runs(runs[runs$date <= days[i], ], PAL$run, 0.3, 0.7)            # every run, on trail or not
                draw_runs(not_run, PAL$muted, 0.9, 0.8)
                draw_runs(run_now[!done, ], PAL$muted, 0.9, 0.8)
                draw_runs(run_before, PAL$before, 1, 1.2)
                draw_runs(run_now[done, ], PAL$run, 1, 1.6)
                draw_runs(run_now[done & run_now$first_date > days[i] - 14, ], PAL$hot, 1, 2.4)      # the last two weeks
              })
}

if (figures_animations) {
  message("Animations")
  anim_by_month(thin_track(track, EXT), EXT, "yir_heatmap_by_month")
  anim_trails_filling(thin_track(track, EXT))
}

# ------------------------------------------------------------------------------
# 3. COMPLETION BY PARK
# ------------------------------------------------------------------------------
message("Charts")
theme_chart <- theme_minimal(base_size = 11) + theme_page +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = PAL$empty),
        axis.text = element_text(colour = PAL$muted), axis.title = element_text(colour = PAL$muted),
        plot.margin = margin(14, 14, 10, 14))

top_parks <- head(active_parks, 8)
park_colours <- setNames(c(PAL$run, PAL$alt, "#19b5c6", "#e6a100", "#5b8def", "#3fae6a", "#d6619b", PAL$muted)[seq_along(top_parks)],
                         top_parks)
race <- counted %>%
  filter(park %in% top_parks, status == "this year") %>%
  group_by(park, date = first_date) %>% summarise(miles = sum(miles), .groups = "drop") %>%
  complete(park, date = seq(start, period_end, by = "day"), fill = list(miles = 0)) %>%
  left_join(select(parks, park, total, before), by = "park") %>%
  group_by(park) %>% mutate(pct = (before + cumsum(miles)) / total) %>% ungroup()

race_plot <- function(until) {
  so_far <- filter(race, date <= until)
  # labels at the line ends, moved up where they would overlap
  ends <- filter(so_far, date == max(date)) %>% arrange(pct) %>%
    mutate(gap = 0.04 * max(race$pct), y = cummax(pct - row_number() * gap) + row_number() * gap)
  ggplot(so_far, aes(date, pct, colour = park)) +
    geom_line(linewidth = 0.9) +
    geom_point(data = ends, size = 2) +
    geom_text(data = ends, aes(y = y, label = paste0("   ", substr(park, 1, 24), "  ", percent(pct))), hjust = 0, size = 3.2) +
    scale_colour_manual(values = park_colours, guide = "none") +
    scale_x_date(date_labels = "%b", date_breaks = "1 month", limits = c(start, period_end), expand = c(0.01, 0)) +
    scale_y_continuous(labels = percent, limits = c(0, 1.1 * max(race$pct)), expand = c(0, 0)) +
    coord_cartesian(clip = "off") +
    labs(title = sprintf("%s: Trail Completion, %s", figures_title, period_label), x = NULL, y = NULL,
         subtitle = "Share of each park's trails run at least once") +
    theme_chart + theme(plot.margin = margin(14, 190, 10, 14))
}
save_png(race_plot(period_end), "yir_completion_by_park.png", width = 9, height = 6)

if (figures_animations) {
  days <- seq(start, period_end, length.out = 120)
  files <- frame_files("race", length(days))
  for (i in seq_along(days)) ggsave(files[i], race_plot(days[i]), width = 9, height = 6, dpi = 110, bg = PAL$bg)
  save_animation(c(files, rep(files[length(files)], 30)), "yir_completion_race", fps = 15)
}

# ------------------------------------------------------------------------------
# 4. NEW TRAIL AND REPEAT MILES BY MONTH
# ------------------------------------------------------------------------------
by_month <- full_join(acts %>% group_by(month = month_of(date)) %>% summarise(run = sum(distance_mi)),
                      counted %>% filter(status == "this year") %>% group_by(month = month_of(first_date)) %>% summarise(new = sum(miles)),
                      by = "month") %>%
  mutate(new = coalesce(new, 0), other = pmax(run - new, 0))

save_png(by_month %>%
           pivot_longer(c(other, new)) %>%
           mutate(name = factor(name, c("other", "new"), c("Everything else", "Trail you'd never run"))) %>%
           ggplot(aes(month, value, fill = name)) +
           geom_col(width = 24) +
           geom_text(data = filter(by_month, new >= 0.1), aes(month, run, label = sprintf("%.1f new", new)), inherit.aes = FALSE,
                     vjust = -0.5, size = 3, colour = PAL$run) +
           scale_fill_manual(values = c(PAL$not_run, PAL$run), name = NULL) +
           scale_x_date(date_labels = "%b", date_breaks = "1 month") +
           scale_y_continuous(expand = expansion(c(0, 0.12))) +
           labs(title = sprintf("%s: Miles by Month, %s", figures_title, period_label), x = NULL, y = "miles",
                subtitle = sprintf("%.0f of %.0f miles were on trail you'd never run before", new_mi, sum(by_month$run))) +
           theme_chart + theme(legend.position = "top", legend.justification = "left"),
         "yir_new_vs_repeat.png", width = 9, height = 6)

# ------------------------------------------------------------------------------
# 5. ONE MAP PER PARK
# ------------------------------------------------------------------------------
line_colours <- c(minor = PAL$minor, "not run" = PAL$not_run, before = PAL$before, "this year" = PAL$run)
line_widths  <- c(minor = 0.25, "not run" = 0.3, before = 0.45, "this year" = 0.6)

park_map <- function(name) {
  lines <- trail_pieces %>% filter(park == name) %>%
    mutate(status = factor(ifelse(minor, "minor", status), names(line_colours))) %>% arrange(status)
  p <- filter(parks, park == name)
  ggplot(lines) +
    geom_sf(data = filter(parks_all, park == name), fill = PAL$empty, colour = PAL$not_run, linewidth = 0.3) +
    geom_sf(aes(colour = status, linewidth = status)) +
    scale_colour_manual(values = line_colours, guide = "none") +
    scale_linewidth_manual(values = line_widths, guide = "none") +
    map_frame(square_box(st_bbox(lines))) +
    labs(title = name, subtitle = sprintf("%s run (was %s)  \u00b7  %.1f new mi", percent(p$pct_end), percent(p$pct_start), p$new)) +
    theme_map(9) + theme(plot.title = element_text(face = "bold"))
}
shown <- head(active_parks, 12)
columns <- min(4, length(shown))
save_png(wrap_plots(lapply(shown, park_map), ncol = columns) +
           plot_annotation(title = sprintf("%s: Park by Park, %s", figures_title, period_label),
                           subtitle = "Orange: first run this year   Bright: run before   Dim: not run yet", theme = theme_map(13)),
         "yir_parks.png", width = 2.7 * columns, height = 2.8 * ceiling(length(shown) / columns) + 0.7)

# ------------------------------------------------------------------------------
# 6. CALENDAR (the year, or the last 365 days)
# ------------------------------------------------------------------------------
first_day <- if (is.na(figures_year)) period_end - 364 else start
calendar <- tibble(date = first_day + 0:364) %>%
  left_join(acts %>% group_by(date) %>% summarise(miles = sum(distance_mi)), by = "date") %>%
  left_join(counted %>% group_by(date = first_date) %>% summarise(new = sum(miles)), by = "date") %>%
  mutate(weekday = factor(format(date, "%a"), c("Sun", "Sat", "Fri", "Thu", "Wed", "Tue", "Mon")),
         week = (as.numeric(date - first_day) + as.numeric(format(first_day, "%u")) - 1) %/% 7)
new_days <- filter(calendar, new >= 0.1)
month_starts <- filter(calendar, format(date, "%d") == "01")

save_png(ggplot(calendar, aes(week, weekday)) +
           geom_tile(aes(fill = miles), colour = PAL$bg, linewidth = 0.8) +
           geom_point(data = new_days, shape = 21, fill = PAL$bg, colour = PAL$ink, size = 1.3, stroke = 0.6) +
           scale_fill_gradient(low = colorRampPalette(c(PAL$empty, PAL$run))(4)[2], high = PAL$run, na.value = PAL$empty) +
           scale_x_continuous(breaks = month_starts$week, labels = format(month_starts$date, "%b"), position = "top", expand = c(0.01, 0)) +
           coord_equal() +
           labs(title = paste0(figures_title, ": Every Day"), x = NULL, y = NULL,
                subtitle = sprintf("%d days with a run, %d with new trail (circled)", sum(!is.na(calendar$miles)), nrow(new_days))) +
           theme_chart + theme(panel.grid.major.y = element_blank()),
         "yir_calendar.png", width = 10.8, height = 2.8)

# ------------------------------------------------------------------------------
# 7. POSTER
# ------------------------------------------------------------------------------
longest <- slice_max(acts, distance_mi, n = 1, with_ties = FALSE)
climb   <- slice_max(acts, elev_ft, n = 1, with_ties = FALSE)
busiest <- slice_max(by_month, run, n = 1, with_ties = FALSE)

numbers <- tibble(
  value = c(commas(sum(acts$distance_mi)), nrow(acts), commas(sum(acts$elev_ft)),
            sprintf("%.1f", new_mi), percent((before_mi + new_mi) / total_mi), sum(parks$pct_end > 0)),
  label = c("miles run", "runs", "feet climbed", "miles of new trail",
            sprintf("of the trails run (%s at the start)", percent(before_mi / total_mi)), "parks with trail run"),
  x = rep(c(0.25, 0.75), 3), y = rep(c(0.84, 0.52, 0.20), each = 2))
notes <- paste(sep = "\n",
  sprintf("Longest run: %.1f mi, %s", longest$distance_mi, format(longest$date, "%b %d")),
  sprintf("Biggest climb: %s ft, %s", commas(climb$elev_ft), format(climb$date, "%b %d")),
  sprintf("Most new trail: %s, %.1f mi", parks$park[1], parks$new[1]),
  sprintf("Biggest month: %s, %.0f mi", format(busiest$month, "%B"), busiest$run))

numbers_panel <- ggplot(numbers, aes(x, y)) +
  geom_text(aes(y = y + 0.03, label = value), size = 10, fontface = "bold", colour = PAL$run) +
  geom_text(aes(y = y - 0.14, label = label), size = 3.1, colour = PAL$muted) +
  xlim(0, 1) + ylim(0, 1) + theme_void()
notes_panel <- ggplot() +
  annotate("text", 0.5, 0, label = notes, size = 3.4, colour = PAL$ink, lineheight = 1.25) + xlim(0, 1) + theme_void()
map_panel <- ggplot(track, aes(x, y, group = piece)) +
  map_base(n = 900) + geom_path(colour = PAL$run, linewidth = 0.25, alpha = 0.65) + theme_void()

save_png(numbers_panel / notes_panel / map_panel + plot_layout(heights = c(1.1, 0.45, 1.6)) +
           plot_annotation(title = "On the Trails", subtitle = paste(figures_title, period_label, sep = ", "),
                           theme = theme_map() + theme(plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
                                                       plot.subtitle = element_text(size = 13, hjust = 0.5))),
         "yir_poster.png", width = 5.4, height = 7.2)

upload_figures()
message("Done: ", length(out), " files in ", dir_figures)
