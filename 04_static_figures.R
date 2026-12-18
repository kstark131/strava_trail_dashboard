# ==============================================================================
# SCRIPT 4 (optional): MAPS OF YOUR RUNS
# ==============================================================================
# Static maps, two animations and optional 3D renders of the runs in the parks
# and year set under FIGURES in 00_config.R (figures_parks, figures_year).
# Everything is written to figures/. 05_year_in_review.R has the trail
# completion animations and year-end images.
#
# Changes from the earlier version:
#  * Location is the parks in data/parks.rds (figures_parks; empty = all), not
#    a city boundary file, and maps are framed on where you ran.
#  * Dates are the local start date, so evening runs stay on their own day,
#    and figures_year picks one year.
#  * Runs added from GPX files are drawn too; only the grade and elevation
#    maps need Strava streams.
#  * Distance and climb are Strava's own numbers for the whole run, so the
#    top-10 lists rank the runs you'd expect.
#  * Animations use tracks thinned to one point every 10 m and save as mp4
#    (figures_anim_format), which renders in minutes rather than hours.
#  * The run-by-run replay moved to 05 and plays in date order.
#  * Tracks near privacy_zones are cut out.
#  * 3D renders are off by default (figures_3d) and use terra.

source("figures_common.R")
out <- character(0)
lab <- function(what) paste0(fig_title, ": ", what, ", ", period_label)
caption <- sprintf("%d runs", sum(acts$in_area))

# ------------------------------------------------------------------------------
# 1. STATIC MAPS
# ------------------------------------------------------------------------------
message("Static maps")

p_heat <- ggplot(track, aes(x, y, group = piece)) +
  map_base() +
  geom_path(colour = PAL$run, linewidth = 0.25, alpha = 0.45, lineend = "round") +
  labs(title = lab("every run"), caption = caption) +
  theme_fig()
out <- c(out, save_png(p_heat, "map_1_heatmap.png"))

streamed <- filter(track, source == "stream", !is.na(grade_smooth))       # grade and altitude need streams
if (nrow(streamed)) {
  p_grade <- streamed %>%
    mutate(grade = pmax(pmin(grade_smooth, 15), -15)) %>%
    ggplot(aes(x, y, group = piece, colour = grade)) +
    map_base(trails = FALSE) +
    geom_path(linewidth = 0.45, lineend = "round") +
    scale_colour_gradient2(low = "#2a7fb8", mid = "#b3ad9c", high = "#c4463b", midpoint = 0, name = "Grade %",
                           limits = c(-15, 15), breaks = c(-15, -8, 0, 8, 15), labels = c("-15", "-8", "0", "8", "15+")) +
    labs(title = lab("climbs and descents")) +
    theme_fig() + theme(legend.position = "bottom", legend.key.width = unit(1.6, "cm"), legend.key.height = unit(0.25, "cm"))
  out <- c(out, save_png(p_grade, "map_2_grade.png"))

  p_elev <- ggplot(streamed, aes(x, y, group = piece, colour = altitude * FT)) +
    map_base(trails = FALSE) +
    geom_path(linewidth = 0.45, alpha = 0.8, lineend = "round") +
    scale_colour_viridis_c(option = "turbo", name = "Elevation (ft)") +
    labs(title = lab("elevation")) +
    theme_fig() + theme(legend.position = "bottom", legend.key.width = unit(1.6, "cm"), legend.key.height = unit(0.25, "cm"))
  out <- c(out, save_png(p_elev, "map_3_altitude.png"))
}

# top 10 by Strava's distance and climb, among runs in the chosen parks; whole runs
top_runs <- function(by, label_fn, colour, file, title) {
  top <- acts %>% filter(in_area) %>% arrange(desc(.data[[by]])) %>% slice_head(n = 10) %>% mutate(rank = row_number())
  top$facet <- factor(label_fn(top), levels = label_fn(top))
  # each run is centred and scaled to fit the same box, so shapes keep their proportions
  d <- track_full %>% filter(activity_id %in% top$id) %>% left_join(select(top, id, facet), by = c("activity_id" = "id")) %>%
    group_by(activity_id) %>%
    mutate(s = max(diff(range(x)), diff(range(y))), x = (x - mean(range(x))) / s, y = (y - mean(range(y))) / s) %>%
    ungroup()
  p <- ggplot(d, aes(x, y, group = piece)) +
    geom_path(colour = colour, linewidth = 0.7, lineend = "round") +
    facet_wrap(~facet, ncol = 5) +
    coord_equal(xlim = c(-0.52, 0.52), ylim = c(-0.52, 0.52)) +
    labs(title = title) +
    theme_fig() + theme(strip.text = element_text(face = "bold", size = 8, colour = PAL$ink, margin = margin(2, 0, 4, 0)),
                        panel.spacing = unit(0.6, "cm"))
  save_png(p, file, w_px = 2160, h_px = 1150)
}
out <- c(out, top_runs("distance_mi", function(t) sprintf("#%d  %.1f mi\n%s", t$rank, t$distance_mi, format(t$date, "%b %d")),
                       PAL$run, "map_4_top10_longest.png", lab("10 longest runs")))
out <- c(out, top_runs("elev_ft", function(t) sprintf("#%d  %s ft\n%s", t$rank, format(round(t$elev_ft), big.mark = ","), format(t$date, "%b %d")),
                       "#9c2a1f", "map_5_top10_climbs.png", lab("10 biggest climbs")))

# ------------------------------------------------------------------------------
# 2. ANIMATIONS: every run at once, from a common start
# ------------------------------------------------------------------------------
if (figures_animations) {
  library(gganimate)
  message("Animations (", figures_anim_format, ")")
  thin <- thin_track(track, 10) %>%
    group_by(activity_id) %>%
    mutate(elapsed_min = (time - min(time)) / 60,
           progress = if (max(time) > min(time)) (time - min(time)) / (max(time) - min(time)) else 0) %>%
    ungroup()

  # elapsed: all runs start together; the clock is minutes since each start
  a1 <- ggplot(thin, aes(x, y, group = piece)) +
    map_base() +
    geom_path(colour = PAL$run, linewidth = 0.35, alpha = 0.5, lineend = "round") +
    labs(title = lab("every run, started together"), subtitle = "{round(frame_along)} minutes in") +
    theme_fig() +
    transition_reveal(elapsed_min)
  out <- c(out, save_anim(a1, "anim_elapsed", nframes = 240))

  # proportional: every run finishes at the same moment
  a2 <- ggplot(thin, aes(x, y, group = piece)) +
    map_base() +
    geom_path(colour = "#6a2c91", linewidth = 0.35, alpha = 0.5, lineend = "round") +
    labs(title = lab("every run, finishing together"), subtitle = "{round(frame_along * 100)}% of the way") +
    theme_fig() +
    transition_reveal(progress)
  out <- c(out, save_anim(a2, "anim_proportional", nframes = 240))
}

# ------------------------------------------------------------------------------
# 3. 3D (optional; needs a desktop R session for the rgl window)
# ------------------------------------------------------------------------------
if (figures_3d) {
  for (p in c("rayshader", "elevatr", "terra")) if (!requireNamespace(p, quietly = TRUE)) stop('install.packages("', p, '") for figures_3d')
  library(rayshader)
  message("3D renders")

  p_hex <- ggplot(track, aes(x, y)) +
    geom_hex(bins = 80, aes(fill = after_stat(count))) +
    scale_fill_viridis_c(option = "magma") +
    coord_equal() + theme_void() + theme(legend.position = "none")
  plot_gg(p_hex, width = 5, height = 5, multicore = TRUE, scale = 250, zoom = 0.6, phi = 45, theta = 30, windowsize = c(1000, 1000))
  out <- c(out, f <- file.path(dir_figures, "map_3d_density.png")); render_snapshot(f)

  # terrain of the map frame with the biggest climb on it
  box <- st_as_sf(st_as_sfc(st_bbox(setNames(EXT, c("xmin", "ymin", "xmax", "ymax")), crs = st_crs(crs_projected))))
  elev <- terra::rast(elevatr::get_elev_raster(st_transform(box, crs_global), z = 12, clip = "bbox"))
  mat <- raster_to_matrix(elev)
  mat %>%
    sphere_shade(texture = "desert") %>%
    add_shadow(ray_shade(mat, zscale = 10), 0.5) %>%
    add_shadow(ambient_shade(mat), 0) %>%
    plot_3d(mat, zscale = 10, fov = 0, theta = 45, zoom = 0.75, phi = 45, windowsize = c(1000, 1000))
  best <- acts %>% filter(in_area) %>% slice_max(elev_ft, n = 1)
  climb <- track_full %>% filter(activity_id == best$id[1])
  render_path(extent = elev, lat = climb$lat, long = climb$lon, zscale = 10, color = PAL$run, linewidth = 2, clear_previous = TRUE)
  out <- c(out, f <- file.path(dir_figures, "map_3d_biggest_climb.png")); render_snapshot(f)
}

upload_figures(out)
message("Done: ", length(out), " files in ", dir_figures)
