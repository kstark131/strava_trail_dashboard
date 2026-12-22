# ==============================================================================
# SHARED SET-UP FOR 04_static_figures.R, 05_year_in_review.R AND 06_all_runs.R
# ==============================================================================
# Reads the pipeline's outputs and applies the FIGURES settings in 00_config.R:
#   where:   figures_parks (park names from data/parks.rds; empty = every park)
#   when:    figures_year (NA = everything downloaded), by the local start date
#   privacy: run points within privacy_radius_m of privacy_zones are dropped
# and builds what the figures share:
#   acts         activities in the period, Strava's own distance and climb
#   EXT          the map frame around the chosen parks
#   track        every run point inside that frame, in a park or not, projected
#                and split into pieces at GPS gaps and privacy cuts
#   track_full   whole runs, without the frame clip, for every run in the period
#   map_base()   the relief basemap with the outline of the chosen parks (merged
#                into one shape, where the city boundary used to be), place
#                names and a scale bar
#   nodes_fig    trail nodes in the chosen parks with the day each was first
#                run, after exclusions and minor sections, as in the app
# plus save_png(), save_anim() / encode_frames() and upload_figures().

# rgl (used by rayshader for figures_3d) must be told before it first loads to
# use its build without OpenGL, which macOS Tahoe no longer supports. Set here,
# before any package loads, so nothing can load rgl the other way first.
options(rgl.useNULL = TRUE)
suppressPackageStartupMessages({
  library(sf); library(dplyr); library(tidyr); library(ggplot2)
})
source("00_config.R")
source("app/exclusions.R")
source("app/offline_export.R")
source("app/minor.R")
sf_use_s2(FALSE)
dir.create(dir_figures, showWarnings = FALSE, recursive = TRUE)

MI <- 1609.344; FT <- 3.28084
# the look of the original Berkeley figures: white, grey outlines, Strava orange
PAL <- list(bg = "white", ink = "black", muted = "gray40", area = "gray95", area_line = "gray80",
            run = "#fc4c02", purple = "purple", climb = "darkred",
            # trail status in 05
            not_run = "gray72", minor = "gray86", before = "gray35", new = "#fc4c02", fresh = "darkred")

# ------------------------------------------------------------------------------
# WHERE
# ------------------------------------------------------------------------------
parks_all  <- readRDS(file.path(dir_data, "parks.rds"))
trails_all <- readRDS(file.path(dir_data, "trails.rds"))
OUTSIDE <- "Outside park boundaries"

known <- setdiff(unique(c(parks_all$park, trails_all$park)), OUTSIDE)
bad <- setdiff(figures_parks, known)
if (length(bad)) {
  near <- unique(unlist(lapply(bad, function(b) agrep(b, known, value = TRUE, ignore.case = TRUE, max.distance = 0.2))))
  stop("figures_parks: no park named ", paste0('"', bad, '"', collapse = ", "), " in data/parks.rds.",
       if (length(near)) paste0(" Did you mean: ", paste0('"', near, '"', collapse = ", "), "?") else "")
}
fig_parks <- if (length(figures_parks)) figures_parks else known
fig_title <- if (nzchar(figures_title)) figures_title else if (!length(figures_parks)) "All parks" else
  if (length(focus_parks) && setequal(figures_parks, focus_parks)) focus_title else
  if (length(figures_parks) <= 3) paste(figures_parks, collapse = " & ") else paste(length(figures_parks), "parks")

# the area: the parks' polygons, plus a margin around trails of parks without one
area_geom <- c(st_geometry(parks_all[parks_all$park %in% fig_parks, ]),
               st_buffer(st_geometry(trails_all[trails_all$park %in% setdiff(fig_parks, parks_all$park), ]), 50))
area     <- st_union(area_geom)

# a box around `bb` (xmin, ymin, xmax, ymax) with width / height = aspect
square_box <- function(bb, aspect = 1, pad = 0.04) {
  bb <- unname(as.numeric(bb)); cx <- mean(bb[c(1, 3)]); cy <- mean(bb[c(2, 4)])
  w <- (bb[3] - bb[1]) * (1 + 2 * pad); h <- (bb[4] - bb[2]) * (1 + 2 * pad)
  if (w / h < aspect) w <- h * aspect else h <- w / aspect
  c(xmin = cx - w / 2, ymin = cy - h / 2, xmax = cx + w / 2, ymax = cy + h / 2)
}
EXT <- square_box(st_bbox(area))

# ------------------------------------------------------------------------------
# WHEN
# ------------------------------------------------------------------------------
acts_all <- readRDS(file.path(dir_data, "activities.rds")) %>% mutate(date = as.Date(date))
acts <- if (is.na(figures_year)) acts_all else filter(acts_all, as.integer(format(date, "%Y")) == figures_year)
if (!nrow(acts)) stop("No activities in figures_year = ", figures_year, ". Check figures_year and filter_start_date.")
period <- if (is.na(figures_year)) range(acts$date) else as.Date(paste0(figures_year, c("-01-01", "-12-31")))
period_label <- if (is.na(figures_year)) paste(format(period, "%b %Y"), collapse = " to ") else as.character(figures_year)
period_end <- min(period[2], max(acts$date))                    # animations stop at the last run
acts <- acts %>% mutate(elev_ft = if ("total_elevation_gain" %in% names(.)) total_elevation_gain * FT else NA_real_)

# ------------------------------------------------------------------------------
# TRACKS
# ------------------------------------------------------------------------------
pts <- readRDS(file.path(dir_data, "streams.rds")) %>%
  filter(activity_id %in% acts$id, !is.na(lat), !is.na(lng)) %>%
  arrange(activity_id, time) %>%
  mutate(i = row_number())
xy <- st_coordinates(st_transform(st_as_sf(pts, coords = c("lng", "lat"), crs = crs_global), crs_projected))
pts <- pts %>% mutate(x = xy[, 1], y = xy[, 2], date = acts$date[match(activity_id, acts$id)]) %>% rename(lon = lng)
rm(xy)

if (length(privacy_zones)) {
  z <- st_coordinates(st_transform(st_sfc(lapply(privacy_zones, st_point), crs = crs_global), crs_projected))
  pts <- pts[RANN::nn2(z[, 1:2, drop = FALSE], cbind(pts$x, pts$y), k = 1)$nn.dists[, 1] > privacy_radius_m, ]
} else message("No privacy_zones set in 00_config.R: tracks near home will show in the figures.")

# pieces: a new piece after a dropped point (privacy) or a jump longer than run_gap_m
split_pieces <- function(p) {
  p %>% group_by(activity_id) %>%
    mutate(brk = is.na(lag(i)) | i - lag(i) != 1 | sqrt((x - lag(x))^2 + (y - lag(y))^2) > run_gap_m,
           piece = paste(activity_id, cumsum(brk))) %>%
    ungroup() %>% select(-brk)
}
track_full <- split_pieces(pts)

run_end   <- tapply(pts$time, pts$activity_id, max)
run_start <- tapply(pts$time, pts$activity_id, min)      # so "elapsed" counts from the start, on the map or not
rm(pts)

# Points in a map frame, plus a little margin so lines run off the edge of the
# map instead of stopping short of it.
in_box <- function(p, box, margin = 0.02) {
  m <- (box[[3]] - box[[1]]) * margin
  p %>% filter(x >= box[[1]] - m, x <= box[[3]] + m, y >= box[[2]] - m, y <= box[[4]] + m) %>%
    split_pieces() %>% group_by(piece) %>% filter(n() >= 2) %>% ungroup()
}
if (figures_zoom_to_runs) {                            # frame on the runs inside the parks' own frame
  z <- in_box(track_full, EXT, 0)
  if (nrow(z)) EXT <- square_box(c(quantile(z$x, 0.001), quantile(z$y, 0.001), quantile(z$x, 0.999), quantile(z$y, 0.999)))
  rm(z)
}
track <- in_box(track_full, EXT)
acts$in_frame <- acts$id %in% track$activity_id
message(sprintf("%s, %s: %d runs, %d of them on the map (%s points)", fig_title, period_label, nrow(acts),
                sum(acts$in_frame), format(nrow(track), big.mark = ",")))

# climb from the streams when the activity list has none (e.g. GPX imports)
if (anyNA(acts$elev_ft)) {
  gain <- track_full %>% group_by(activity_id) %>%
    summarise(g = sum(pmax(diff(altitude), 0), na.rm = TRUE) * FT, .groups = "drop")
  acts$elev_ft <- coalesce(acts$elev_ft, gain$g[match(acts$id, gain$activity_id)])
}

# keep a point about every step_m along each piece (animations need far fewer points)
thin_track <- function(p, step_m = 10) {
  p %>% group_by(piece) %>%
    mutate(s = cumsum(c(0, sqrt(diff(x)^2 + diff(y)^2))), k = floor(s / step_m)) %>%
    filter(!duplicated(k) | row_number() == n()) %>%
    ungroup() %>% select(-s, -k)
}

# ------------------------------------------------------------------------------
# BASE LAYERS
# ------------------------------------------------------------------------------
clip_to <- function(x, box) {
  st_agr(x) <- "constant"
  suppressWarnings(st_intersection(x, st_as_sfc(st_bbox(box, crs = st_crs(crs_projected)))))
}
outline <- clip_to(st_sf(geometry = area), EXT)

source("figures_basemap.R")                             # map_base()

theme_fig <- function(base = 11) {
  theme_void(base_size = base) +
    theme(plot.background = element_rect(fill = PAL$bg, colour = NA),
          plot.subtitle = element_text(colour = PAL$muted),
          plot.margin = margin(6, 6, 6, 6))
}

# ------------------------------------------------------------------------------
# TRAIL COMPLETION, AS IN THE APP
# ------------------------------------------------------------------------------
# Service roads, default exclusion rules and your saved exclusions are left out;
# minor sections (at the default match distance) leave the totals.
P <- list(rule_closed_pattern = rule_closed_pattern, rule_proposed_pattern = rule_proposed_pattern,
          rule_road_types = rule_road_types, minor_short_m = minor_short_m, minor_spur_m = minor_spur_m,
          minor_name_pattern = minor_name_pattern)
manual   <- read_exclusions("app/exclusions.geojson")
excl     <- apply_exclusions(trails_all, rule_hits(trails_all, P, OUTSIDE), exclude_rules_default, manual)
scope    <- trails_all %>% filter(park %in% fig_parks, !is_service, !trail_id %in% excl$trail_id)
node_dist  <- readRDS(file.path(dir_data, "node_dist.rds"))
node_first <- readRDS(file.path(dir_data, "node_first_run.rds"))
pieces_m <- coverage_pieces_at(node_dist, trails_all, default_match_m, ll = FALSE)
mn <- find_minor(pieces_m, trails_all, segment_dead_ends(trails_all, route_snap_m), scope$trail_id,
                 minor_rules_default, P, manual, route_snap_m)

nodes_fig <- node_dist %>%
  filter(trail_id %in% scope$trail_id) %>%
  select(trail_id, node_i, n_nodes) %>%
  left_join(select(node_first, trail_id, node_i, first_date), by = c("trail_id", "node_i")) %>%
  mutate(park = scope$park[match(trail_id, scope$trail_id)],
         len_m = scope$length_m[match(trail_id, scope$trail_id)] / n_nodes,
         minor = paste(trail_id, node_i) %in% minor_nodes(mn, pieces_m, node_dist),
         first_date = if_else(first_date > period_end, as.Date(NA), first_date))    # runs after the period

# Pieces of trail with the same first-run day (NA = not run by the end of the
# period), cut where that day or the minor flag changes. Projected sf.
first_run_pieces <- function() {
  nd <- nodes_fig %>% arrange(trail_id, node_i)
  key <- paste(nd$trail_id, nd$first_date, nd$minor)
  brk <- c(TRUE, key[-1] != key[-length(key)])
  last <- c(which(brk)[-1] - 1L, nrow(nd))
  iv <- data.frame(trail_id = nd$trail_id[brk], first_date = nd$first_date[brk], minor = nd$minor[brk],
                   park = nd$park[brk], from = (nd$node_i[brk] - 1) / nd$n_nodes[brk], to = nd$node_i[last] / nd$n_nodes[brk])
  g <- st_geometry(trails_all)[match(iv$trail_id, trails_all$trail_id)]
  geoms <- unclass(g)
  for (i in which(iv$from > 0 | iv$to < 1)) geoms[[i]] <- line_substring(g[[i]], iv$from[i], iv$to[i])
  st_sf(iv, geometry = st_sfc(geoms, crs = st_crs(trails_all)))
}

# ------------------------------------------------------------------------------
# OUTPUT HELPERS
# ------------------------------------------------------------------------------
# Sizes are in inches, as in the original ggsave() calls (10 x 10 maps, 12 x 6
# top-10 grids), so text and line widths keep the same proportions.
save_png <- function(p, name, w_in = 10, h_in = w_in, dpi = 300) {
  f <- file.path(dir_figures, name)
  ggsave(f, p, width = w_in, height = h_in, dpi = dpi, bg = PAL$bg)
  message("  ", name)
  invisible(f)
}

anim_file <- function(name) file.path(dir_figures, paste0(name, ".", figures_anim_format))
# gifski makes the cleanest GIFs, as in the original script; magick is the slow fallback
has_gifski <- local({ warned <- FALSE; function() {
  ok <- requireNamespace("gifski", quietly = TRUE)
  if (!ok && !warned) { message('gifski is not installed: install.packages("gifski") for faster, cleaner GIFs'); warned <<- TRUE }
  ok
} })

# Animations keep the original canvas: gganimate's default 480 px at 72 dpi
# (6.7 in), drawn at `px` pixels, so they look the same, only sharper.
ANIM_IN <- 480 / 72
anim_size <- function(px = figures_size_px, canvas_in = ANIM_IN) list(px = px, res = px / canvas_in)

# gganimate objects: gif via gifski (install.packages("gifski"); magick if it is missing), mp4 via av
save_anim <- function(anim, name, nframes = 200, fps = 20, end_pause = 0, px = figures_size_px, canvas_in = ANIM_IN,
                      aspect = 1) {                                     # aspect = height / width
  f <- anim_file(name); sz <- anim_size(px, canvas_in)
  r <- if (figures_anim_format == "mp4") gganimate::av_renderer(f) else
    if (has_gifski()) gganimate::gifski_renderer(f) else gganimate::magick_renderer()
  a <- suppressMessages(suppressWarnings(gganimate::animate(anim, nframes = nframes, fps = fps, end_pause = end_pause,
                                                            width = sz$px, height = round(sz$px * aspect), res = sz$res, bg = PAL$bg, renderer = r)))
  if (inherits(a, "magick-image")) magick::image_write(a, f)
  message("  ", basename(f))
  invisible(f)
}

# one frame of a loop-drawn animation
save_frame <- function(p, file, px = figures_size_px, canvas_in = ANIM_IN, aspect = 1) {   # aspect = height / width
  h_in <- 2 * round(px * aspect / 2) * canvas_in / px                   # an even number of pixels, which mp4 needs
  suppressWarnings(ggsave(file, p, width = canvas_in, height = h_in, dpi = px / canvas_in, bg = PAL$bg))
  file
}

# every run from a common start, with a dot at the head of each run
elapsed_anim <- function(d, box, name) {
  d <- d %>% mutate(elapsed_seconds = time - as.numeric(run_start[as.character(activity_id)]))
  a <- ggplot(d, aes(x, y, group = piece)) +
    map_base(box, px = figures_size_px) +
    geom_path(alpha = 0.4, colour = PAL$run, linewidth = 0.5) +
    geom_point(colour = PAL$climb, size = 0.7) +
    map_labels(box) +
    theme_fig() +
    gganimate::transition_reveal(elapsed_seconds) +
    labs(title = "Elapsed: {round(frame_along/60)} mins")
  save_anim(a, name, nframes = 200, fps = 20)
}

# PNG frames drawn by a loop -> one gif or video
encode_frames <- function(files, name, fps = 20) {
  f <- anim_file(name)
  if (figures_anim_format == "mp4") {
    av::av_encode_video(files, f, framerate = fps, verbose = FALSE)
  } else if (has_gifski()) {
    d <- tryCatch(dim(png::readPNG(files[1])), error = function(e) rep(figures_size_px, 2))
    gifski::gifski(files, f, width = d[2], height = d[1], delay = 1 / fps, progress = FALSE)
  } else {
    magick::image_write(magick::image_animate(magick::image_read(files), delay = round(100 / fps), optimize = TRUE), f)
  }
  message("  ", basename(f))
  invisible(f)
}

# Every run at the time of day it happened, as if the whole period were one day.
# A dot marks each run in progress, its last few minutes are dark red, and the
# finished parts stay as faint orange lines. The strip under the map shows how
# many runs were out at each time. The day starts at 3 am, so a late run that
# passes midnight stays in one piece.
time_of_day_anim <- function(d, box, name, title, tail_min = 12, n_frames = 300) {
  if (!"start_date_local" %in% names(acts)) { message("  ", name, " skipped: no start times in activities.rds"); return(character(0)) }
  a <- acts %>% filter(id %in% d$activity_id)
  st <- if (inherits(a$start_date_local, "POSIXt")) format(a$start_date_local, "%H:%M:%S") else substr(a$start_date_local, 12, 19)
  hms <- suppressWarnings(vapply(strsplit(st, ":"), function(v) sum(as.numeric(v)[1:3] * c(3600, 60, 1)), 0))
  id <- as.character(a$id)
  runs <- data.frame(id = id, start = ifelse(hms < 3 * 3600, hms + 86400, hms), t0 = as.numeric(run_start[id]),
                     span = as.numeric(run_end[id] - run_start[id]))
  # runs drawn from a summary line have point numbers instead of seconds: spread them over the run's elapsed time
  secs <- if ("elapsed_time" %in% names(a)) as.numeric(a$elapsed_time) else rep(NA_real_, nrow(a))
  summ <- id %in% as.character(unique(d$activity_id[d$source != "stream"])) & !is.na(secs)
  runs$dur <- ifelse(summ, secs, runs$span)
  runs <- filter(runs, !is.na(start), span > 0) %>% mutate(end = start + dur)
  if (!nrow(runs)) return(character(0))
  k <- match(as.character(d$activity_id), runs$id)
  d <- d %>% mutate(clock = runs$start[k] + (time - runs$t0[k]) * runs$dur[k] / runs$span[k]) %>%
    filter(!is.na(clock)) %>% arrange(piece, clock)

  from <- floor(min(runs$start) / 1800) * 1800
  to   <- min(max(runs$end) + tail_min * 60, from + 86400)
  at   <- seq(from, to, length.out = n_frames)
  clock_txt <- function(s, f = "%I:%M %p") sub("^0", "", format(as.POSIXct(s %% 86400, origin = "1970-01-01", tz = "UTC"), f))
  grid <- data.frame(t = seq(from, to, by = 300))
  grid$n <- vapply(grid$t, function(t) sum(runs$start <= t & runs$end > t), 0L)
  hrs <- seq(ceiling(from / 7200) * 7200, to, by = 7200)
  map <- map_base(box, px = figures_size_px); names_on <- map_labels(box)
  strip <- ggplot(grid, aes(t, n)) + geom_area(fill = "gray85") +
    scale_x_continuous(breaks = hrs, labels = function(x) tolower(clock_txt(x, "%I %p")), limits = c(from, to), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0, max(grid$n, 1) * 1.05), expand = c(0, 0)) +
    theme_void(base_size = 11) + theme(axis.text.x = element_text(size = 7, colour = PAL$muted, margin = margin(t = 2)),
                                       plot.margin = margin(2, 6, 4, 6))
  tmp <- file.path(tempdir(), name); unlink(tmp, recursive = TRUE); dir.create(tmp)
  files <- vapply(seq_along(at), function(i) {
    t <- at[i]
    seen  <- filter(d, clock <= t)
    out_now <- runs$id[runs$start <= t & runs$end > t]
    heads <- seen %>% filter(as.character(activity_id) %in% out_now) %>% group_by(activity_id) %>%
      slice_max(clock, n = 1, with_ties = FALSE) %>% ungroup() %>%
      filter(clock > t - 2 * tail_min * 60)                             # no dot for a run that has left the map
    p <- ggplot(mapping = aes(x, y, group = piece)) + map +
      geom_path(data = seen, colour = PAL$run, linewidth = 0.3, alpha = 0.45) +
      geom_path(data = filter(seen, clock > t - tail_min * 60), colour = PAL$climb, linewidth = 0.7, alpha = 0.9, lineend = "round") +
      geom_point(data = heads, colour = PAL$climb, size = 1) + names_on + theme_fig() +
      labs(title = clock_txt(t), subtitle = sprintf("%s   \u00b7   %d of %d runs started, %d out now", title,
                                                     sum(runs$start <= t), nrow(runs), length(out_now)))
    s <- strip + geom_area(data = filter(grid, t <= at[i]), fill = PAL$run) +
      geom_vline(xintercept = t, colour = PAL$climb, linewidth = 0.5)
    save_frame(patchwork::wrap_plots(p, s, ncol = 1, heights = c(10, 1)), file.path(tmp, sprintf("f%04d.png", i)), aspect = 1.15)
  }, "")
  encode_frames(c(files, rep(files[length(files)], 40)), name, fps = 20)
}

upload_figures <- function(files, folder = "Strava_R_outputs") {
  if (!upload_to_gdrive || !length(files)) return(invisible())
  library(googledrive)
  target <- drive_find(pattern = folder, type = "folder", n_max = 1)
  if (!nrow(target)) target <- drive_mkdir(folder)
  for (f in files) drive_upload(media = f, path = target, overwrite = TRUE)
}
