# ==============================================================================
# SCRIPT 4 (optional): MAPS OF YOUR RUNS AROUND THE CHOSEN PARKS
# ==============================================================================
# Every run in the map frame around figures_parks, in a park or not. Settings
# are under FIGURES in 00_config.R. Written to figures/:
#
#   map_1_heatmap.png         Activity Density
#   map_2_grade.jpg           The Pain Map: Gradient Analysis
#   map_3_altitude.png        Elevation Profile
#   map_4_top10_longest.png   the 10 longest runs
#   map_5_top10_climbs.png    The Sufferfest: Top 10 Climbs
#   anim_elapsed, anim_proportional, anim_time_of_day, anim_sequential
#   3d_density.png, 3d_climbs.png   (with figures_3d)

source("figures_common.R")
source("figures_animations.R")

# ------------------------------------------------------------------------------
# 1. STATIC MAPS
# ------------------------------------------------------------------------------
message("Static maps")
base <- map_base()
labels <- map_labels()

save_png(ggplot(track, aes(x, y, group = piece)) +
           base +
           geom_path(colour = PAL$run, linewidth = 0.3, alpha = 0.65) +
           labels + theme_map() +
           labs(title = paste(figures_title, "Activity Density")),
         "map_1_heatmap.png")

# grade and altitude need full GPS streams
streamed <- filter(track, source == "stream")

save_png(streamed %>%
           filter(abs(grade_smooth) < 20) %>%
           ggplot(aes(x, y, group = piece, colour = grade_smooth)) +
           base +
           geom_path(linewidth = 0.5) +
           scale_colour_gradient2(low = "cyan", mid = PAL$flat_grade, high = "red", name = "Grade %") +
           labels + theme_map() +
           labs(title = "The Pain Map: Gradient Analysis"),
         "map_2_grade.jpg")

save_png(ggplot(streamed, aes(x, y, group = piece, colour = altitude * FT)) +
           base +
           geom_path(linewidth = 0.5, alpha = 0.8) +
           scale_colour_viridis_c(option = "turbo", begin = 0.1, name = "Elev (ft)") +
           labels + theme_map() +
           labs(title = paste("Elevation Profile:", figures_title)),
         "map_3_altitude.png")

# ------------------------------------------------------------------------------
# 2. TOP 10s
# ------------------------------------------------------------------------------
# Whole runs, each filling its own panel. `runs` is sorted, `label` names the panels.
top10_plot <- function(runs, label, colour, title = NULL) {
  panels <- factor(paste0("#", 1:nrow(runs), ": ", label), levels = paste0("#", 1:nrow(runs), ": ", label))
  track_full %>%
    filter(activity_id %in% runs$id) %>%
    mutate(panel = panels[match(activity_id, runs$id)]) %>%
    ggplot(aes(lon, lat, group = piece)) +
    geom_path(colour = colour, linewidth = 0.8, lineend = "round") +
    facet_wrap(~ panel, scales = "free", ncol = 5) +
    theme_map() + theme(strip.text = element_text(face = "bold", size = 9, colour = PAL$ink)) +
    labs(title = title)
}
on_map <- filter(acts, id %in% track$activity_id)

longest <- slice_max(on_map, distance_mi, n = 10, with_ties = FALSE)
save_png(top10_plot(longest, sprintf("%.1f mi", longest$distance_mi), PAL$run),
         "map_4_top10_longest.png", width = 12, height = 6)

climbs <- slice_max(on_map, elev_ft, n = 10, with_ties = FALSE)
save_png(top10_plot(climbs, sprintf("%.0f ft climb", climbs$elev_ft), PAL$hot, "The Sufferfest: Top 10 Climbs"),
         "map_5_top10_climbs.png", width = 12, height = 6)

# ------------------------------------------------------------------------------
# 3. ANIMATIONS
# ------------------------------------------------------------------------------
if (figures_animations) {
  message("Animations")
  thin <- thin_track(track, EXT)
  anim_elapsed(thin, EXT, "anim_elapsed")
  anim_proportional(thin, EXT, "anim_proportional")
  anim_time_of_day(thin, EXT, "anim_time_of_day")
  anim_replay(thin, EXT, "anim_sequential")
}

# ------------------------------------------------------------------------------
# 4. 3D MAPS (needs rayshader 1.0 or newer, and elevatr)
# ------------------------------------------------------------------------------
# Drawn by rayshader's own software renderer, since macOS Tahoe has no OpenGL.
# Don't pass multicore = TRUE to plot_gg() or ray_shade(): rayshader 1.0.2 doesn't
# load itself in the workers ("'_rayshader_rayshade_multicore' not found").
if (figures_3d) {
  message("3D maps")
  library(rayshader)
  snapshot <- function(name) {
    file <- file.path(dir_figures, name)
    render_snapshot(file, software_render = TRUE, width = 1000, height = 1000, line_radius = 1.5, fsaa = 2, clear = TRUE)
    out <<- c(out, file)
    message("  ", name)
  }

  # towers where you run most
  hexes <- ggplot(track, aes(lon, lat)) +
    geom_hex(bins = 80, aes(fill = after_stat(count))) +
    scale_fill_viridis_c(option = "magma") +
    theme_void() + theme(legend.position = "none")
  plot_gg(hexes, width = 5, height = 5, zoom = 0.6, phi = 45, theta = 30, window_size = c(1000, 1000))
  snapshot("3d_density.png")

  # the 10 biggest climbs on the terrain of the chosen parks
  terrain <- elevatr::get_elev_raster(st_transform(st_sf(geometry = park_outline), crs_global), z = 12, clip = "locations")
  heights <- raster_to_matrix(terrain)
  heights %>%
    sphere_shade(texture = "desert") %>%
    add_shadow(ray_shade(heights, zscale = 3), 0.5) %>%
    add_shadow(ambient_shade(heights), 0) %>%
    plot_3d(heights, zscale = 10, fov = 0, theta = 45, zoom = 0.75, phi = 45, window_size = c(1000, 1000))
  climb_track <- filter(track_full, activity_id %in% climbs$id, !is.na(altitude))
  for (p in split(climb_track, climb_track$piece)) {
    render_path(extent = terrain, lat = p$lat, long = p$lon, altitude = p$altitude + 5,
                zscale = 10, color = PAL$run, linewidth = 2, clear_previous = FALSE)
  }
  snapshot("3d_climbs.png")
}

upload_figures()
message("Done: ", length(out), " files in ", dir_figures)
