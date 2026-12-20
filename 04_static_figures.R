# ==============================================================================
# SCRIPT 4 (optional): MAPS OF YOUR RUNS
# ==============================================================================
# The figures from the original Berkeley script, with the same look, for the
# parks and period set under FIGURES in 00_config.R (figures_parks,
# figures_year). The outline of the chosen parks, merged into one shape, takes
# the place of the city boundary. Everything is written to figures/:
#
#   map_1_heatmap.png          Activity Density
#   map_2_grade.jpg            The Pain Map: Gradient Analysis
#   map_3_altitude.png         Elevation Profile
#   map_4_top10_longest.png    the 10 longest runs
#   map_5_top10_climbs.png     The Sufferfest: Top 10 Climbs
#   anim_elapsed               every run from a common start ("Elapsed: N mins")
#   anim_proportional          every run finishing together ("Progress: N%")
#   anim_sequential            every run, one after another, in date order
#   <title>_3d_density.png, <title>_3d_climbs.png   with figures_3d (rayshader 1.0+, no OpenGL needed)
#
# Kept from the pipeline rework: the chosen parks and year, privacy_zones,
# runs imported from GPX files in the heatmap and animations, grade and
# altitude from full-resolution streams only, Strava's own distance and climb
# for the top 10, elevation in feet.

source("figures_common.R")
out <- character(0)

# ------------------------------------------------------------------------------
# 1. STATIC MAPS
# ------------------------------------------------------------------------------
message("Static maps")

p_all <- ggplot(track, aes(x, y, group = piece)) +
  boundary(fill = "gray95", colour = "gray80", linewidth = 0.5) +
  geom_path(colour = PAL$run, linewidth = 0.2, alpha = 0.5) +
  theme_fig() +
  labs(title = paste(fig_title, "Activity Density"))
out <- c(out, save_png(p_all, "map_1_heatmap.png"))

streamed <- filter(track, source == "stream", !is.na(grade_smooth))       # grade and altitude need streams
if (nrow(streamed)) {
  p_grade <- streamed %>%
    filter(grade_smooth > -20 & grade_smooth < 20) %>%
    ggplot(aes(x, y, group = piece, colour = grade_smooth)) +
    boundary(fill = "grey90", colour = "gray20", linewidth = 0.5) +
    geom_path(linewidth = 0.5) +
    scale_colour_gradient2(low = "cyan", mid = "white", high = "red", midpoint = 0, name = "Grade %") +
    theme_fig() +
    labs(title = "The Pain Map: Gradient Analysis")
  out <- c(out, save_png(p_grade, "map_2_grade.jpg"))

  p_elev <- ggplot(streamed, aes(x, y, group = piece, colour = altitude * FT)) +
    boundary(fill = NA, colour = "black", linewidth = 0.5) +
    geom_path(linewidth = 0.5, alpha = 0.6) +
    scale_colour_viridis_c(option = "turbo", name = "Elev (ft)") +
    theme_fig() +
    labs(title = paste("Elevation Profile:", fig_title))
  out <- c(out, save_png(p_elev, "map_3_altitude.png"))
}

# top 10 by Strava's distance and climb among runs in the chosen parks, drawn
# whole, each filling its own panel (free scales) as before
top_runs <- function(by) {
  top <- acts %>% filter(in_area) %>% arrange(desc(.data[[by]])) %>% slice_head(n = 10) %>% mutate(rank = row_number())
  track_full %>% filter(activity_id %in% top$id) %>%
    left_join(select(top, id, rank, distance_mi, elev_ft), by = c("activity_id" = "id"))
}
uniq <- function(x) { d <- duplicated(x); x[d] <- paste0(x[d], strrep(" ", seq_len(sum(d)))); x }  # tied labels stay apart

data_top_dist <- top_runs("distance_mi") %>% mutate(facet_label = paste0("#", rank, ": ", round(distance_mi, 1), " mi"))
p_facet_dist <- ggplot(data_top_dist, aes(x = lon, y = lat, group = piece)) +
  geom_path(colour = PAL$run, linewidth = 0.8, lineend = "round") +
  facet_wrap(~ reorder(facet_label, rank), scales = "free", ncol = 5) +
  theme_void() +
  theme(strip.text = element_text(face = "bold", size = 9), plot.background = element_rect(fill = PAL$bg, colour = NA))
out <- c(out, save_png(p_facet_dist, "map_4_top10_longest.png", w_in = 12, h_in = 6))

data_top_climb <- top_runs("elev_ft")
labs_climb <- data_top_climb %>% distinct(rank, elev_ft) %>% arrange(rank) %>% mutate(lbl = uniq(paste0(round(elev_ft, 0), " ft climb")))
data_top_climb <- data_top_climb %>% mutate(facet_label = factor(labs_climb$lbl[match(rank, labs_climb$rank)], levels = labs_climb$lbl))
p_facet_climb <- ggplot(data_top_climb, aes(x = lon, y = lat, group = piece)) +
  geom_path(colour = PAL$climb, linewidth = 0.8, lineend = "round") +
  facet_wrap(~ facet_label, scales = "free", ncol = 5) +
  theme_void() +
  theme(strip.text = element_text(face = "bold", size = 9, colour = PAL$climb),
        plot.background = element_rect(fill = PAL$bg, colour = NA)) +
  labs(title = "The Sufferfest: Top 10 Climbs")
out <- c(out, save_png(p_facet_climb, "map_5_top10_climbs.png", w_in = 12, h_in = 6))

# ------------------------------------------------------------------------------
# 2. ANIMATED MAPS
# ------------------------------------------------------------------------------
if (figures_animations) {
  library(gganimate)
  message("Animations (", figures_anim_format, ")")
  thin <- thin_track(track, 10)                        # a point every 10 m is plenty, and renders far faster

  data_elapsed <- thin %>% group_by(activity_id) %>% mutate(elapsed_seconds = time - min(time)) %>% ungroup()
  anim_elapsed <- ggplot(data_elapsed, aes(x, y, group = piece)) +
    boundary(fill = NA, colour = "black", linewidth = 0.5) +
    geom_path(alpha = 0.3, colour = PAL$run, linewidth = 0.5) +
    theme_fig() +
    transition_reveal(elapsed_seconds) +
    labs(title = "Elapsed: {round(frame_along/60)} mins")
  out <- c(out, save_anim(anim_elapsed, "anim_elapsed", nframes = 200, fps = 20))

  data_prop <- thin %>% group_by(activity_id) %>%
    mutate(total_dur = max(time) - min(time), progress = ifelse(total_dur == 0, 0, (time - min(time)) / total_dur)) %>%
    ungroup()
  anim_prop <- ggplot(data_prop, aes(x, y, group = piece)) +
    boundary(fill = NA, colour = "black", linewidth = 0.5) +
    geom_path(alpha = 0.3, colour = PAL$purple, linewidth = 0.5) +
    theme_fig() +
    transition_reveal(progress) +
    labs(title = "Progress: {round(frame_along * 100)}%")
  out <- c(out, save_anim(anim_prop, "anim_proportional", nframes = 200, fps = 20))

  # Sequential: each run drawn in turn, 100 s apart, as before. Drawn frame by
  # frame because transition_reveal() cuts corners across the map when it is
  # given a year of runs at once.
  order_ids <- acts %>% filter(in_area) %>%
    arrange(date, if ("start_date_local" %in% names(.)) start_date_local else id) %>% pull(id)
  run_len <- thin %>% group_by(activity_id) %>% summarise(d = max(time) - min(time)) %>% slice(match(order_ids, activity_id))
  run_len$start_offset <- c(0, cumsum(run_len$d + 100))[seq_len(nrow(run_len))]
  seq_data <- thin %>%
    group_by(activity_id) %>% mutate(run_duration = time - min(time)) %>% ungroup() %>%
    mutate(pseudo_time = run_len$start_offset[match(activity_id, run_len$activity_id)] + run_duration) %>%
    arrange(piece, pseudo_time)
  seq_frames <- 400
  at <- seq(min(seq_data$pseudo_time), max(seq_data$pseudo_time), length.out = seq_frames)
  base <- ggplot() + boundary(fill = NA, colour = "gray10", linewidth = 0.5) + theme_fig()
  tmp <- file.path(tempdir(), "anim_sequential"); unlink(tmp, recursive = TRUE); dir.create(tmp)
  sz <- 800; canvas <- 800 / 72                         # the original was 800 x 800 px at 72 dpi
  files <- vapply(seq_along(at), function(k) {
    p <- base + geom_path(data = filter(seq_data, pseudo_time <= at[k]), aes(x, y, group = piece),
                          colour = PAL$run, linewidth = 0.5, lineend = "round")
    save_frame(p, file.path(tmp, sprintf("f%04d.png", k)), px = sz, canvas_in = canvas)
  }, "")
  out <- c(out, encode_frames(files, "anim_sequential", fps = 15))
}

# ------------------------------------------------------------------------------
# 3. 3D MAPS (optional)
# ------------------------------------------------------------------------------
# No OpenGL window is needed. macOS Tahoe (26) dropped OpenGL support for
# XQuartz, so rgl's normal build can't load there ("Library not loaded:
# /opt/X11/lib/libGLU.1.dylib"). Following the rgl and rayshader maintainers
# (rgl issue #488, rayshader issue #27), rgl uses its null device and
# render_snapshot() draws the stills with rayshader's software renderer
# (rayvertex). This must be set before rgl loads, so it is set here, before
# library(rayshader). It works the same on every system.
if (figures_3d) {
  # find.package() checks installation without loading (requireNamespace() would load rgl)
  for (p in c("rayshader", "elevatr")) if (!length(find.package(p, quiet = TRUE))) stop('install.packages("', p, '") for figures_3d')
  if (packageVersion("rayshader") < "1.0.0")
    stop("figures_3d needs rayshader 1.0.0 or newer to render without OpenGL (you have ", packageVersion("rayshader"), "). ",
         'Update with install.packages("rayshader") or remotes::install_github("tylermorganwall/rayshader").')
  options(rgl.useNULL = TRUE)                          # also set in figures_common.R; must come before rgl loads
  if (isNamespaceLoaded("rgl") && !grepl("useNULL", getLoadedDLLs()[["rgl"]][["path"]], fixed = TRUE))
    message("rgl was already loaded with OpenGL in this R session. If the 3D step fails, restart R and run 04 again.")
  library(rayshader)
  message("3D renders (software rendered, no OpenGL window)")
  stem <- gsub("[^a-z0-9]+", "_", tolower(fig_title))
  px_3d <- 1000                                        # the original rgl window was 1000 x 1000
  snap <- function(file) {
    render_snapshot(file, software_render = TRUE, width = px_3d, height = px_3d,
                    line_radius = 1.5, fsaa = 2, clear = TRUE)   # paths are drawn as tubes; 1.5 cells wide is about 4 px
    file
  }

  p_hex <- ggplot(track, aes(x = lon, y = lat)) +
    geom_hex(bins = 80, aes(fill = after_stat(count))) +
    scale_fill_viridis_c(option = "magma", name = "Run Count") +
    theme_void() +
    theme(legend.position = "none")
  plot_gg(p_hex, width = 5, height = 5, multicore = TRUE, vertical_exaggeration = 250, zoom = 0.6, phi = 45, theta = 30,
          window_size = c(px_3d, px_3d))
  out <- c(out, snap(file.path(dir_figures, paste0(stem, "_3d_density.png"))))

  # terrain cut to the parks' outline, with the 10 biggest climbs on it
  elev_raster <- elevatr::get_elev_raster(st_transform(st_sf(geometry = area), crs_global), z = 12, clip = "locations")
  elev_matrix <- raster_to_matrix(elev_raster)
  elev_matrix %>%
    sphere_shade(texture = "desert") %>%
    add_shadow(ray_shade(elev_matrix, zscale = 3), 0.5) %>%
    add_shadow(ambient_shade(elev_matrix), 0) %>%
    plot_3d(elev_matrix, zscale = 10, fov = 0, theta = 45, zoom = 0.75, phi = 45, window_size = c(px_3d, px_3d))
  climbs <- filter(data_top_climb, !is.na(altitude))
  for (pc in unique(climbs$piece)) {                   # one path per piece, so runs aren't joined to each other
    d <- climbs[climbs$piece == pc, ]
    render_path(extent = elev_raster, lat = d$lat, long = d$lon, altitude = d$altitude + 5,
                zscale = 10, color = PAL$run, linewidth = 2, clear_previous = FALSE)
  }
  out <- c(out, snap(file.path(dir_figures, paste0(stem, "_3d_climbs.png"))))
}

upload_figures(out)
message("Done: ", length(out), " files in ", dir_figures)
