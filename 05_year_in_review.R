# ==============================================================================
# SCRIPT 5 (optional): YEAR IN REVIEW
# ==============================================================================
# Animations and images of the year (figures_year) in the parks you choose
# (figures_parks), in the same look as 04: relief basemap, park outline, Strava
# orange, and every run in the map frame. Written to figures/ with a yir_ prefix:
#
#   yir_trails_filling     animation: trail turns orange the day you first run it
#   yir_completion_race    animation: % of each park's trails run, through the year
#   yir_completion_by_park.png   the same as a still
#   yir_heatmap_by_month   animation: the heatmap building month by month
#   yir_new_vs_repeat.png  miles per month: new trail vs everything else
#   yir_parks.png          one small map per park: run before, run this year, not run
#   yir_calendar.png       every day of the year: miles run, days with new trail
#   yir_poster.png         the year in numbers
#
# The run-by-run replay is anim_sequential in 04. Completion works as in the
# app at the default match distance: service roads, exclusions and minor
# sections are left out. It needs data/node_first_run.rds, which
# 03_match_runs_to_trails.R writes. Set figures_animations <- FALSE for the
# still images only.

source("figures_common.R")
suppressPackageStartupMessages(library(patchwork))
out <- character(0)
start <- period[1]; end <- period_end

nodes_fig <- nodes_fig %>%
  mutate(when = case_when(is.na(first_date) ~ "not run",
                          first_date < start ~ "before",
                          TRUE ~ "this year"))
counted <- filter(nodes_fig, !minor)                                 # minor sections are out of the totals
total_m <- sum(counted$len_m)
pct_start <- sum(counted$len_m[counted$when == "before"]) / total_m
pct_end   <- sum(counted$len_m[counted$when != "not run"]) / total_m
new_mi    <- sum(counted$len_m[counted$when == "this year"]) / MI
pct_txt <- function(f) paste0(vapply(100 * f, function(v) formatC(v, format = "f", digits = if (abs(v) < 10) 1 else 0), ""), "%")
message(sprintf("%s, %s: %.1f new trail miles; %s of trail run (from %s)", fig_title, period_label, new_mi,
                pct_txt(pct_end), pct_txt(pct_start)))

# per park: completion at the start and end of the period, new miles
park_tab <- counted %>% group_by(park) %>%
  summarise(total_m = sum(len_m), before_m = sum(len_m[when == "before"]), new_m = sum(len_m[when == "this year"]),
            .groups = "drop") %>%
  mutate(pct_start = before_m / total_m, pct_end = (before_m + new_m) / total_m) %>%
  arrange(desc(new_m))
active_parks <- park_tab$park[park_tab$new_m >= 0.25 * MI]             # parks with at least a quarter mile of new trail

STATUS_COL <- c(before = PAL$before, "this year" = PAL$new, "not run" = PAL$not_run, minor = PAL$minor)
STATUS_LW  <- c(minor = 0.25, "not run" = 0.3, before = 0.45, "this year" = 0.5)
# charts: plain titles on white, as in the maps
theme_chart <- function(base = 11) {
  theme_minimal(base_size = base) +
    theme(plot.background = element_rect(fill = PAL$bg, colour = NA), panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(), plot.subtitle = element_text(colour = PAL$muted),
          axis.text = element_text(colour = PAL$muted), axis.title = element_text(colour = PAL$muted),
          plot.margin = margin(14, 14, 10, 14))
}

# ------------------------------------------------------------------------------
# 1. TRAILS FILLING IN (one frame per day or two, drawn in a loop)
# ------------------------------------------------------------------------------
fp <- first_run_pieces()
fp <- fp[lengths(st_intersects(fp, st_as_sfc(st_bbox(setNames(EXT, c("xmin", "ymin", "xmax", "ymax")),
                                                     crs = st_crs(crs_projected))))) > 0, ]

if (figures_animations) {
  message("Trails filling in")
  days <- seq(start, end, by = "day")
  step <- max(1, ceiling(length(days) / 200))                         # about 10 s at 20 fps
  days <- unique(c(days[seq(1, length(days), by = step)], end))
  fresh_days <- 14                                                     # new trail shows dark red this long

  thin <- thin_track(track, 15)
  open_col <- if (basemap_on) "white" else STATUS_COL[["not run"]]     # light grey would vanish on the relief
  base <- ggplot() + map_base(px = figures_size_px, trails = FALSE) + theme_fig() +
    geom_sf(data = filter(fp, is.na(first_date) & !minor), colour = open_col, linewidth = STATUS_LW[["not run"]] + 0.1) +
    geom_sf(data = filter(fp, minor), colour = open_col, linewidth = STATUS_LW[["minor"]]) +
    geom_sf(data = filter(fp, !is.na(first_date) & first_date < start), colour = PAL$before, linewidth = STATUS_LW[["before"]])
  run_on <- filter(counted, when == "this year") %>% arrange(first_date) %>% mutate(cum = cumsum(len_m))
  tmp <- file.path(tempdir(), "yir_frames"); unlink(tmp, recursive = TRUE); dir.create(tmp)
  files <- vapply(seq_along(days), function(k) {
    d <- days[k]
    done_m <- if (any(run_on$first_date <= d)) max(run_on$cum[run_on$first_date <= d]) else 0
    p <- base +
      geom_path(data = filter(thin, date <= d), aes(x, y, group = piece), colour = PAL$run, linewidth = 0.25, alpha = 0.35) +   # every run, on trail or not
      geom_sf(data = filter(fp, !is.na(first_date), first_date >= start, first_date <= d - fresh_days),
              colour = PAL$new, linewidth = STATUS_LW[["this year"]]) +
      geom_sf(data = filter(fp, !is.na(first_date), first_date >= start, first_date > d - fresh_days, first_date <= d),
              colour = PAL$fresh, linewidth = 0.9) +
      map_labels() + map_frame() +
      labs(title = sprintf("%s: %s", fig_title, format(d, "%b %d, %Y")),
           subtitle = sprintf("%s of trail run   \u00b7   %.1f new trail miles", pct_txt(pct_start + done_m / total_m), done_m / MI))
    suppressMessages(save_frame(p, file.path(tmp, sprintf("f%04d.png", k))))
  }, "")
  out <- c(out, encode_frames(c(files, rep(files[length(files)], 40)), "yir_trails_filling", fps = 20))
}

# ------------------------------------------------------------------------------
# 2. COMPLETION THROUGH THE YEAR, BY PARK
# ------------------------------------------------------------------------------
message("Completion by park")
top_parks <- head(active_parks, 8)
race <- counted %>% filter(park %in% top_parks, when == "this year") %>%
  group_by(park, date = first_date) %>% summarise(m = sum(len_m), .groups = "drop") %>%
  complete(park = top_parks, date = seq(start, end, by = "day"), fill = list(m = 0)) %>%
  arrange(park, date) %>% group_by(park) %>% mutate(m = cumsum(m)) %>% ungroup() %>%
  left_join(select(park_tab, park, total_m, before_m), by = "park") %>%
  mutate(pct = (before_m + m) / total_m)
# the original figures' colours first: orange, purple, dark red, cyan, then a few more
park_cols <- setNames(c(PAL$run, PAL$purple, PAL$climb, "#00a6b4", "black", "#e6a100", "#3366cc", "gray55")[seq_along(top_parks)],
                      top_parks)

race_plot <- function(d) {
  ggplot(d, aes(date, pct, colour = park)) +
    geom_line(linewidth = 0.9) +
    scale_colour_manual(values = park_cols, guide = "none") +
    scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, max(race$pct) * 1.05),
                       expand = expansion(mult = c(0, 0.02))) +
    scale_x_date(date_labels = "%b", breaks = seq(as.Date(format(min(d$date), "%Y-%m-01")), max(d$date), by = "month"),
                 expand = expansion(mult = c(0.01, 0.01))) +
    coord_cartesian(clip = "off") +
    labs(title = sprintf("%s: Trail Completion, %s", fig_title, period_label), x = NULL, y = NULL,
         subtitle = "Share of each park's trails run at least once (minor sections and exclusions left out)") +
    theme_chart() + theme(plot.margin = margin(14, 190, 10, 14))    # room on the right for the park labels
}
short_name <- function(x, n = 22) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "\u2026"), x)
# nudge end labels apart so parks that finish level don't print on top of each other
spread <- function(y, gap) {
  o <- order(y); v <- y[o]
  for (i in seq_along(v)[-1]) v[i] <- max(v[i], v[i - 1] + gap)
  y[o] <- v; y
}
if (length(top_parks)) {
  ends <- race %>% group_by(park) %>% slice_max(date, n = 1, with_ties = FALSE) %>% ungroup() %>%
    mutate(label_y = spread(pct, gap = max(race$pct) * 0.035))
  p_race <- race_plot(race) +
    geom_text(data = ends, aes(y = label_y, label = sprintf("%s  %s", short_name(park), pct_txt(pct))),
              hjust = 0, nudge_x = 4, size = 3.2, show.legend = FALSE)
  out <- c(out, save_png(p_race, "yir_completion_by_park.png", w_in = 9, h_in = 6))

  if (figures_animations) {
    race_lab <- race %>% group_by(date) %>% mutate(label_y = spread(pct, gap = max(race$pct) * 0.035)) %>% ungroup()
    a <- race_plot(race_lab) +
      geom_point(size = 2) +
      geom_text(aes(y = label_y, label = sprintf("%s  %s", short_name(park), pct_txt(pct))), hjust = 0, nudge_x = 4, size = 3.2,
                show.legend = FALSE) +
      gganimate::transition_reveal(date)
    out <- c(out, save_anim(a, "yir_completion_race", nframes = 200, fps = 20, end_pause = 40,
                            px = 1200, canvas_in = 9, aspect = 2 / 3))
  }
}

# ------------------------------------------------------------------------------
# 3. NEW TRAIL VS EVERYTHING ELSE, BY MONTH
# ------------------------------------------------------------------------------
message("New vs repeat miles")
months <- seq(as.Date(format(start, "%Y-%m-01")), as.Date(format(end, "%Y-%m-01")), by = "month")
mon <- tibble(month = months) %>%
  left_join(acts %>% group_by(month = as.Date(format(date, "%Y-%m-01"))) %>% summarise(run_mi = sum(distance_mi)), by = "month") %>%
  left_join(counted %>% filter(when == "this year") %>% group_by(month = as.Date(format(first_date, "%Y-%m-01"))) %>%
              summarise(new_mi = sum(len_m) / MI), by = "month") %>%
  mutate(run_mi = coalesce(run_mi, 0), new_mi = coalesce(new_mi, 0), other_mi = pmax(run_mi - new_mi, 0))
share_new <- sum(mon$new_mi) / max(sum(mon$run_mi), 1e-9)
p_nvr <- mon %>%
  pivot_longer(c(new_mi, other_mi), names_to = "kind", values_to = "mi") %>%
  mutate(kind = factor(kind, c("other_mi", "new_mi"), c("Everything else", "Trail you'd never run"))) %>%
  ggplot(aes(month, mi, fill = kind)) +
  geom_col(width = 24) +
  geom_text(data = mon, aes(month, run_mi, label = ifelse(new_mi >= 0.1, sprintf("%.1f new", new_mi), "")),
            inherit.aes = FALSE, vjust = -0.5, size = 3, colour = PAL$run) +
  scale_fill_manual(values = c("Everything else" = "gray85", "Trail you'd never run" = PAL$run), name = NULL) +
  scale_x_date(date_labels = "%b", date_breaks = "1 month") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = sprintf("%s: Miles by Month, %s", fig_title, period_label), x = NULL, y = "miles",
       subtitle = sprintf("%.0f of %.0f miles (%s) were on trail you'd never run before",
                          sum(mon$new_mi), sum(mon$run_mi), pct_txt(share_new))) +
  theme_chart() + theme(legend.position = "top", legend.justification = "left")
out <- c(out, save_png(p_nvr, "yir_new_vs_repeat.png", w_in = 9, h_in = 6))

# ------------------------------------------------------------------------------
# 4. HEATMAP BUILDING MONTH BY MONTH
# ------------------------------------------------------------------------------
if (figures_animations) {
  message("Heatmap by month")
  hm <- thin_track(track, 10) %>% mutate(month = as.Date(format(date, "%Y-%m-01")))
  frames <- bind_rows(lapply(seq_along(months), function(k)
    hm %>% filter(month <= months[k]) %>% mutate(frame = k, current = month == months[k])))
  frame_labels <- format(months, "%B %Y")
  a <- ggplot(frames, aes(x, y, group = piece)) +
    map_base(px = figures_size_px) +
    geom_path(data = ~ filter(.x, !current), colour = PAL$run, linewidth = 0.2, alpha = 0.5) +
    geom_path(data = ~ filter(.x, current), colour = PAL$climb, linewidth = 0.4, alpha = 0.9) +
    map_labels() +
    labs(title = paste(fig_title, "Activity Density: {frame_labels[as.integer(current_frame)]}")) +
    theme_fig() +
    gganimate::transition_manual(frame)
  out <- c(out, save_anim(a, "yir_heatmap_by_month", nframes = length(months), fps = 1, end_pause = 2))
}

# ------------------------------------------------------------------------------
# 5. ONE MAP PER PARK
# ------------------------------------------------------------------------------
message("Park maps")
show <- head(active_parks, 12)
if (length(show)) {
  fp_all <- first_run_pieces()
  fp_all$status <- ifelse(fp_all$minor, "minor", ifelse(is.na(fp_all$first_date), "not run",
                                                        ifelse(fp_all$first_date < start, "before", "this year")))
  tiles <- lapply(show, function(pk) {
    d <- filter(fp_all, park == pk) %>% mutate(status = factor(status, c("minor", "not run", "before", "this year")))
    box <- square_box(st_bbox(d), pad = 0.06)
    r <- park_tab[park_tab$park == pk, ]
    ggplot(arrange(d, status)) +
      geom_sf(data = filter(parks_all, park == pk), fill = PAL$area, colour = PAL$area_line, linewidth = 0.3) +
      geom_sf(aes(colour = status, linewidth = status)) +
      scale_colour_manual(values = STATUS_COL, guide = "none") +
      scale_linewidth_manual(values = STATUS_LW, guide = "none") +
      coord_sf(crs = crs_projected, xlim = box[c(1, 3)], ylim = box[c(2, 4)], expand = FALSE, datum = NA) +
      labs(title = pk, subtitle = sprintf("%s run  (+%s pts)  \u00b7  %.1f new mi", pct_txt(r$pct_end),
                                          sub("%", "", pct_txt(r$pct_end - r$pct_start)), r$new_m / MI)) +
      theme_fig(9) + theme(plot.title = element_text(face = "bold"))
  })
  ncol <- min(4, length(tiles)); nrow <- ceiling(length(tiles) / ncol)
  p_parks <- wrap_plots(tiles, ncol = ncol) +
    plot_annotation(title = sprintf("%s: Park by Park, %s", fig_title, period_label),
                    subtitle = "Orange: first run this year   Dark grey: run before   Light grey: not run yet",
                    theme = theme_fig(13))
  out <- c(out, save_png(p_parks, "yir_parks.png", w_in = 2.7 * ncol, h_in = 2.8 * nrow + 0.7))
}

# ------------------------------------------------------------------------------
# 6. CALENDAR
# ------------------------------------------------------------------------------
message("Calendar")
cal_start <- if (is.na(figures_year)) end - 364 else start
cal <- tibble(date = seq(cal_start, cal_start + 364, by = "day")) %>%
  left_join(acts %>% group_by(date) %>% summarise(mi = sum(distance_mi)), by = "date") %>%
  left_join(counted %>% filter(when == "this year") %>% group_by(date = first_date) %>% summarise(new = sum(len_m) / MI), by = "date") %>%
  mutate(mi = coalesce(mi, 0), new = coalesce(new, 0),
         wday = factor(format(date, "%a"), c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")),
         week = as.integer(floor((as.numeric(date - cal_start) + as.integer(format(cal_start, "%u")) - 1) / 7)))
month_starts <- cal %>% filter(format(date, "%d") == "01")
p_cal <- ggplot(cal, aes(week, wday)) +
  geom_tile(aes(fill = ifelse(mi > 0, mi, NA)), colour = PAL$bg, linewidth = 0.8) +
  geom_point(data = filter(cal, new >= 0.1), shape = 21, fill = "white", colour = PAL$purple, size = 1.4, stroke = 0.7) +
  scale_fill_gradientn(colours = c("#ffd9c7", PAL$run, PAL$climb), na.value = "gray95", name = "miles") +
  scale_y_discrete(limits = rev, labels = function(x) ifelse(x %in% c("Mon", "Wed", "Fri"), x, "")) +
  scale_x_continuous(breaks = month_starts$week, labels = format(month_starts$date, "%b"), position = "top",
                     expand = expansion(add = 0.6)) +
  coord_equal() +
  labs(title = sprintf("%s: Every Day, %s", fig_title, if (is.na(figures_year)) "last 365 days" else period_label),
       x = NULL, y = NULL,
       subtitle = sprintf("%d days with a run, %d with new trail (circled)", sum(cal$mi > 0), sum(cal$new >= 0.1))) +
  theme_chart(10) + theme(panel.grid = element_blank(), legend.position = "right")
out <- c(out, save_png(p_cal, "yir_calendar.png", w_in = 10.8, h_in = 2.8))

# ------------------------------------------------------------------------------
# 7. POSTER: THE YEAR IN NUMBERS
# ------------------------------------------------------------------------------
message("Poster")
longest <- slice_max(acts, distance_mi, n = 1, with_ties = FALSE)
climb   <- slice_max(acts, elev_ft, n = 1, with_ties = FALSE)
busiest <- slice_max(mon, run_mi, n = 1, with_ties = FALSE)
big <- tibble(
  value = c(format(round(sum(acts$distance_mi)), big.mark = ","), format(nrow(acts), big.mark = ","),
            format(round(sum(acts$elev_ft, na.rm = TRUE), -2), big.mark = ","), sprintf("%.1f", new_mi),
            pct_txt(pct_end), as.character(length(unique(park_tab$park[park_tab$new_m > 0 | park_tab$before_m > 0])))),
  label = c("miles run", "runs", "feet climbed", "miles of trail run for the first time",
            sprintf("of the trails run (%s at the start)", pct_txt(pct_start)), "parks with trail run"),
  x = rep(c(0.25, 0.75), 3), y = rep(c(0.84, 0.52, 0.20), each = 2))
notes <- c(sprintf("Longest run: %.1f mi, %s", longest$distance_mi, format(longest$date, "%b %d")),
           sprintf("Biggest climb: %s ft, %s", format(round(climb$elev_ft), big.mark = ","), format(climb$date, "%b %d")),
           if (length(active_parks)) sprintf("Most new trail: %s, %.1f mi", park_tab$park[1], park_tab$new_m[1] / MI),
           sprintf("Biggest month: %s, %.0f mi", format(busiest$month, "%B"), busiest$run_mi))
p_nums <- ggplot(big) +
  geom_text(aes(x, y + 0.03, label = value), size = 10, fontface = "bold", colour = PAL$ink) +
  geom_text(aes(x, y - 0.11, label = label), size = 3.1, colour = PAL$muted, lineheight = 0.9, vjust = 1) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
  theme_void()
p_notes <- ggplot() +
  annotate("text", x = 0, y = rev(seq_along(notes)), label = notes, hjust = 0, size = 3.4, colour = PAL$ink) +
  scale_x_continuous(limits = c(0, 1), expand = c(0.04, 0)) + scale_y_continuous(limits = c(0.4, length(notes) + 0.6)) +
  theme_void()
p_map <- ggplot(thin_track(track, 10), aes(x, y, group = piece)) +
  map_base(px = 900) +
  geom_path(colour = PAL$run, linewidth = 0.25, alpha = 0.6) +
  map_labels(text_size = 2, places = FALSE) +
  theme_void()
p_poster <- (p_nums / p_notes / p_map) + plot_layout(heights = c(1.15, 0.45, 1.4)) +
  plot_annotation(title = if (is.na(figures_year)) "On the Trails" else sprintf("%s on the Trails", period_label),
                  subtitle = if (is.na(figures_year)) sprintf("%s, %s", fig_title, period_label) else fig_title,
                  theme = theme_fig() + theme(plot.title = element_text(size = 26, face = "bold", hjust = 0.5),
                                              plot.subtitle = element_text(size = 13, hjust = 0.5)))
out <- c(out, save_png(p_poster, "yir_poster.png", w_in = 5.4, h_in = 6.75))

upload_figures(out)
message("Done: ", length(out), " files in ", dir_figures)
