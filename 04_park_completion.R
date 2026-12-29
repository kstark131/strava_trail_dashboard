# ==============================================================================
# SCRIPT 4 (optional): PARK COMPLETION
# ==============================================================================
# Every run downloaded, whatever the year, but only the parts inside the parks.
# Parks (figures_parks) with under parks_min_mi of trail done are left out.
# Settings are under FIGURES in 00_config.R. Written to figures/:
#
#   parks_completion.png      one small map per park: trail run and not run
#   parks_heatmap.png         every run in the parks
#   parks_grade.jpg           The Pain Map (grade)
#   parks_altitude.png        elevation
#   parks_trails_filling      animation: trail lights up the day you first run it
#   parks_3d_density.png, parks_3d_climbs.png   (with figures_3d)
#
# parks_animations can add the other animations, framed on the parks.

source("figures_common.R")
source("figures_animations.R")
source("figures_trails.R")
library(patchwork)

percent <- function(x) sprintf(ifelse(x < 0.1, "%.1f%%", "%.0f%%"), 100 * x)

# ------------------------------------------------------------------------------
# 1. HOW MUCH OF EACH PARK IS DONE
# ------------------------------------------------------------------------------
parks <- counted %>%
  group_by(park) %>%
  summarise(total = sum(miles), run = sum(miles[!is.na(first_date)])) %>%
  mutate(done = run / total) %>%
  filter(run >= parks_min_mi) %>%
  arrange(desc(run))
nodes   <- filter(nodes, park %in% parks$park)
counted <- filter(counted, park %in% parks$park)
park_outline <- st_union(st_geometry(filter(parks_all, park %in% parks$park)))
EXT <- square_box(st_bbox(park_outline))

# the runs, cut at the park boundaries (plus 15 m, for trails along the edge)
in_parks <- function(points) {
  spots <- st_as_sf(points, coords = c("x", "y"), crs = crs_projected)
  inside <- lengths(st_intersects(spots, st_buffer(park_outline, 15))) > 0
  points %>%
    mutate(piece = paste(piece, cumsum(!inside))) %>%                # leaving a park ends the line
    filter(inside) %>%
    mutate(piece = match(piece, unique(piece)))
}
track <- in_parks(in_box(track_full, EXT))

total_mi <- sum(parks$total)
message(sprintf("%d runs since %s: %.1f of %.1f trail miles run (%s)", n_distinct(track$activity_id),
                format(min(acts$date), "%B %Y"), sum(parks$run), total_mi, percent(sum(parks$run) / total_mi)))

# the trail lines, cut wherever the first-run day changes
trail_pieces <- nodes %>%
  arrange(trail_id, node_i) %>%
  mutate(day = coalesce(as.numeric(first_date), 0),
         cut = cumsum(coalesce(trail_id != lag(trail_id) | minor != lag(minor) | day != lag(day), TRUE))) %>%
  group_by(cut, trail_id, park, first_date, minor) %>%
  summarise(from = (min(node_i) - 1) / n_nodes[1], to = max(node_i) / n_nodes[1], .groups = "drop")
lines <- st_geometry(trails_all)[match(trail_pieces$trail_id, trails_all$trail_id)]
trail_pieces <- st_sf(trail_pieces, geometry = st_sfc(Map(line_substring, lines, trail_pieces$from, trail_pieces$to),
                                                      crs = crs_projected))

line_colours <- c(minor = PAL$minor, "not run" = PAL$not_run, run = PAL$run)
line_widths  <- c(minor = 0.45, "not run" = 0.45, run = 0.6)

park_map <- function(name) {
  lines <- trail_pieces %>% filter(park == name) %>%
    mutate(status = case_when(minor ~ "minor", is.na(first_date) ~ "not run", TRUE ~ "run"),
           status = factor(status, names(line_colours))) %>%
    arrange(status)
  outline <- filter(parks_all, park == name)
  near <- lengths(st_intersects(lines, st_buffer(st_geometry(outline), 200))) > 0      # EBRPD files a few bits under the wrong park
  ggplot(lines) +
    geom_sf(data = outline, fill = PAL$empty, colour = PAL$not_run, linewidth = 0.4) +
    geom_sf(aes(colour = status, linewidth = status)) +
    scale_colour_manual(values = line_colours, guide = "none") +
    scale_linewidth_manual(values = line_widths, guide = "none") +
    map_frame(square_box(st_bbox(lines[near, ]))) +
    labs(title = name, subtitle = percent(parks$done[parks$park == name])) +
    theme_map(9) + theme(plot.title = element_text(face = "bold"))
}
shown <- parks$park
columns <- min(4, length(shown))
save_png(wrap_plots(lapply(shown, park_map), ncol = columns) +
           plot_annotation(title = "East Bay Parks", theme = theme_map(13)),
         "parks_completion.png", width = 2.7 * columns, height = 2.8 * ceiling(length(shown) / columns) + 0.7)

# ------------------------------------------------------------------------------
# 2. MAPS
# ------------------------------------------------------------------------------
message("Static maps")
base <- map_base()
labels <- map_labels()

save_png(ggplot(track, aes(x, y, group = piece)) +
           base +
           run_lines(0.3) +
           labels + theme_map() +
           labs(title = figures_title),
         "parks_heatmap.png")

# grade and altitude need full GPS streams
streamed <- filter(track, source == "stream")

save_png(streamed %>%
           filter(abs(grade_smooth) < 20) %>%
           ggplot(aes(x, y, group = piece, colour = grade_smooth)) +
           base +
           geom_path(linewidth = 0.5) +
           scale_colour_gradient2(low = "cyan", mid = PAL$flat_grade, high = "red", name = "%") +
           labels + theme_map() +
           labs(title = "The Pain Map"),
         "parks_grade.jpg")

save_png(ggplot(streamed, aes(x, y, group = piece, colour = altitude * FT)) +
           base +
           geom_path(linewidth = 0.5, alpha = 0.8) +
           scale_colour_viridis_c(option = "turbo", begin = 0.1, name = "ft") +
           labels + theme_map() +
           labs(title = "Elevation"),
         "parks_altitude.png")

# ------------------------------------------------------------------------------
# 3. ANIMATIONS
# ------------------------------------------------------------------------------
# Trail lights up in the order you first ran it, from your first run to your latest
anim_trails_filling <- function(runs, box, name, n = frames_for("trails_filling")) {
  force(runs)                                    # so it is sent to the workers as data
  # trail lines as points, so draw_runs() can draw them
  xy <- st_coordinates(trail_pieces)
  trail <- data.frame(x = xy[, "X"], y = xy[, "Y"], piece = xy[, "L1"], first_date = trail_pieces$first_date[xy[, "L1"]])
  not_run <- filter(trail, is.na(first_date))
  run     <- filter(trail, !is.na(first_date))

  days <- seq(min(acts$date), max(acts$date), length.out = n)
  recent <- max(14, as.numeric(diff(range(days))) / 25)             # days a new trail stays highlighted
  done_by <- vapply(days, function(d) sum(counted$miles[which(counted$first_date <= d)]), 0)
  animate_map(name, box,
              title = format(days, "%B %d, %Y"),
              subtitle = paste(percent(done_by / total_mi), "of trails"),
              draw = function(i) {
                done <- run$first_date <= days[i]
                draw_runs(runs[runs$date <= days[i], ], PAL$run, 0.3, 0.7, edge = FALSE)       # every run in the parks
                draw_runs(not_run, PAL$muted, 0.9, 0.8, edge = FALSE)
                draw_runs(run[!done, ], PAL$muted, 0.9, 0.8, edge = FALSE)
                draw_runs(run[done, ], PAL$run, 1, 1.6)
                draw_runs(run[done & run$first_date > days[i] - recent, ], PAL$hot, 1, 2.4)
              })
}
make_animations(parks_animations, track, EXT, "parks")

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
  snapshot("parks_3d_density.png")

  # the 10 biggest climbs on the terrain of the chosen parks
  terrain <- elevatr::get_elev_raster(st_transform(st_sf(geometry = park_outline), crs_global), z = 12, clip = "locations")
  heights <- raster_to_matrix(terrain)
  heights %>%
    sphere_shade(texture = "desert") %>%
    add_shadow(ray_shade(heights, zscale = 3), 0.5) %>%
    add_shadow(ambient_shade(heights), 0) %>%
    plot_3d(heights, zscale = 10, fov = 0, theta = 45, zoom = 0.75, phi = 45, window_size = c(1000, 1000))
  climbs <- acts %>% filter(id %in% track$activity_id) %>% slice_max(elev_ft, n = 10, with_ties = FALSE)
  climb_track <- filter(track_full, activity_id %in% climbs$id, !is.na(altitude))
  for (p in split(climb_track, climb_track$piece)) {
    render_path(extent = terrain, lat = p$lat, long = p$lon, altitude = p$altitude + 5,
                zscale = 10, color = PAL$run, linewidth = 2, clear_previous = FALSE)
  }
  snapshot("parks_3d_climbs.png")
}

upload_figures()
message("Done: ", length(out), " files in ", dir_figures)
