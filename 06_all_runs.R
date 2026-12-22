# ==============================================================================
# SCRIPT 6 (optional): EVERY RUN IN THE BAY AREA
# ==============================================================================
# The same look as 04, but for every run in the period (figures_year) that
# starts inside all_runs_area, on any road or trail. Settings are under FIGURES
# in 00_config.R. Written to figures/:
#
#   all_1_heatmap.png       every run on one map
#   all_2_by_month.png      one small map per month
#   all_replay              animation: the year run by run, with the date, runs and miles so far
#   all_elapsed             animation: every run from a common start
#   all_time_of_day         animation: every run at the time of day it happened, as if in one day
#   all_by_month            animation: the heatmap building month by month
#
# A run counts when it starts in the box. The map closes in on the runs that
# count, so the box only decides what is too far away.

source("figures_common.R")
out <- character(0)

# ------------------------------------------------------------------------------
# WHICH RUNS, AND THE MAP FRAME
# ------------------------------------------------------------------------------
lim <- if (is.character(all_runs_area)) all_runs_areas[[all_runs_area]] else all_runs_area
if (is.null(lim)) stop('all_runs_area must be one of "', paste(names(all_runs_areas), collapse = '", "'), '" or a box')
runs <- track_full %>% group_by(activity_id) %>%
  summarise(lon0 = first(lon), lat0 = first(lat), xmin = min(x), xmax = max(x), ymin = min(y), ymax = max(y)) %>%
  mutate(near = lon0 >= lim[["xmin"]] & lon0 <= lim[["xmax"]] & lat0 >= lim[["ymin"]] & lat0 <= lim[["ymax"]]) %>%
  left_join(select(acts, id, name, date, distance_mi), by = c("activity_id" = "id"))
near <- filter(runs, near); far <- filter(runs, !near)
if (!nrow(near)) stop("No runs start inside all_runs_area. Check it in 00_config.R.")
show_run <- function(r) sprintf("%s (%s)", r$name, format(r$date, "%b %d, %Y"))
message(sprintf("%s: %d of %d runs start in the box", all_runs_title, nrow(near), nrow(runs)))
if (nrow(far)) message("  left out: ", paste(head(show_run(far), 8), collapse = "; "), if (nrow(far) > 8) sprintf(" and %d more", nrow(far) - 8))

BOX <- square_box(c(min(near$xmin), min(near$ymin), max(near$xmax), max(near$ymax)))
message(sprintf("  map: %.0f x %.0f miles. Edges set by: north, %s; south, %s; east, %s; west, %s",
                (BOX[[3]] - BOX[[1]]) / MI, (BOX[[4]] - BOX[[2]]) / MI, show_run(slice_max(near, ymax, n = 1, with_ties = FALSE)),
                show_run(slice_min(near, ymin, n = 1, with_ties = FALSE)), show_run(slice_max(near, xmax, n = 1, with_ties = FALSE)),
                show_run(slice_min(near, xmin, n = 1, with_ties = FALSE))))

all_track <- filter(track_full, activity_id %in% near$activity_id)
near_acts <- acts %>% filter(id %in% near$activity_id) %>%
  arrange(date, if ("start_date_local" %in% names(.)) start_date_local else id)
step_m <- max(10, (BOX[[3]] - BOX[[1]]) / 2500)        # finer than a pixel of the animations
thin <- thin_track(all_track, step_m) %>% mutate(month = as.Date(format(date, "%Y-%m-01")))
big <- function(x) format(round(x), big.mark = ",")

# ------------------------------------------------------------------------------
# STILLS
# ------------------------------------------------------------------------------
message("Static maps")
p <- ggplot(all_track, aes(x, y, group = piece)) +
  map_base(BOX, px = 1800) +
  geom_path(colour = PAL$run, linewidth = 0.35, alpha = 0.6) +
  map_labels(BOX) +
  theme_fig() +
  labs(title = paste(all_runs_title, "Activity Density"),
       subtitle = sprintf("%s runs, %s miles, %s", big(nrow(near_acts)), big(sum(near_acts$distance_mi)), period_label))
out <- c(out, save_png(p, "all_1_heatmap.png"))

months <- seq(as.Date(format(min(near_acts$date), "%Y-%m-01")), as.Date(format(max(near_acts$date), "%Y-%m-01")), by = "month")
per_month <- near_acts %>% group_by(month = as.Date(format(date, "%Y-%m-01"))) %>% summarise(n = n(), mi = sum(distance_mi))
lab <- setNames(sprintf("%s: %d runs, %s mi", format(months, "%b %Y"), coalesce(per_month$n[match(months, per_month$month)], 0L),
                        big(coalesce(per_month$mi[match(months, per_month$month)], 0))), months)
ncol <- min(5, ceiling(sqrt(length(months))))
p <- ggplot(mutate(thin, f = factor(lab[as.character(month)], lab)), aes(x, y, group = piece)) +
  map_base(BOX, px = 500, trails = FALSE, linewidth = 0.2) +
  geom_path(colour = PAL$run, linewidth = 0.4, alpha = 0.8) +
  map_labels(BOX, text_size = 2, places = FALSE) +
  facet_wrap(~ f, ncol = ncol, drop = FALSE) +
  theme_fig(9) + theme(strip.text = element_text(face = "bold", margin = margin(3, 0, 3, 0)), panel.spacing = unit(6, "pt"),
                       plot.title = element_text(size = 14)) +
  labs(title = sprintf("%s: Month by Month", all_runs_title))
out <- c(out, save_png(p, "all_2_by_month.png", w_in = 2.6 * ncol, h_in = 2.85 * ceiling(length(months) / ncol) + 0.4))

# ------------------------------------------------------------------------------
# ANIMATIONS
# ------------------------------------------------------------------------------
if (figures_animations) {
  message("Animations (", figures_anim_format, ")")
  base <- map_base(BOX, px = figures_size_px); names_on <- map_labels(BOX)

  # Replay: each run is drawn in dark red, then joins the orange ones. Runs get
  # frames in proportion to their length, at least two each.
  ids <- near_acts$id
  n_f <- pmax(2, round(400 * near_acts$distance_mi / sum(near_acts$distance_mi)))
  thin <- thin %>% group_by(activity_id) %>% mutate(share = (row_number() - 1) / max(1, n() - 1)) %>% ungroup() %>%
    mutate(run_no = match(activity_id, ids))
  fr <- data.frame(k = rep(seq_along(ids), n_f), share = unlist(lapply(n_f, function(n) seq_len(n) / n)))
  miles <- cumsum(near_acts$distance_mi)
  tmp <- file.path(tempdir(), "all_replay"); unlink(tmp, recursive = TRUE); dir.create(tmp)
  files <- vapply(seq_len(nrow(fr)), function(i) {
    k <- fr$k[i]
    p <- ggplot(mapping = aes(x, y, group = piece)) + base +
      geom_path(data = filter(thin, run_no < k), colour = PAL$run, linewidth = 0.3, alpha = 0.6) +
      geom_path(data = filter(thin, run_no == k, share <= fr$share[i]), colour = PAL$climb, linewidth = 0.9, lineend = "round") +
      names_on +
      theme_fig() +
      labs(title = format(near_acts$date[k], "%B %d, %Y"),
           subtitle = sprintf("%d runs   \u00b7   %s miles", k, big(miles[k])))
    save_frame(p, file.path(tmp, sprintf("f%04d.png", i)))
  }, "")
  out <- c(out, encode_frames(c(files, rep(files[length(files)], 40)), "all_replay", fps = 20))

  out <- c(out, elapsed_anim(thin, BOX, "all_elapsed"))

  out <- c(out, time_of_day_anim(thin, BOX, "all_time_of_day", all_runs_title))

  files <- vapply(seq_along(months), function(k) {
    upto <- near_acts$date < seq(months[k], by = "month", length.out = 2)[2]
    p <- ggplot(mapping = aes(x, y, group = piece)) + base +
      geom_path(data = filter(thin, month < months[k]), colour = PAL$run, linewidth = 0.3, alpha = 0.6) +
      geom_path(data = filter(thin, month == months[k]), colour = PAL$climb, linewidth = 0.5, alpha = 0.9) +
      names_on +
      theme_fig() +
      labs(title = format(months[k], "%B %Y"),
           subtitle = sprintf("%d runs   \u00b7   %s miles", sum(upto), big(sum(near_acts$distance_mi[upto]))))
    save_frame(p, file.path(tmp, sprintf("m%02d.png", k)))
  }, "")
  out <- c(out, encode_frames(c(files, rep(files[length(files)], 2)), "all_by_month", fps = 1))
}

upload_figures(out)
message("Done: ", length(out), " files in ", dir_figures)
