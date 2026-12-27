# ==============================================================================
# ANIMATIONS (sourced by 04 and 05)
# ==============================================================================
# Kept fast in three ways: the map is drawn once and reused, each frame only
# adds the run lines (base graphics, not a new ggplot), and frames are drawn on
# all but one of the computer's cores at the same time.
#
#   animate_map()       the engine: background, title, your lines, scale bar
#   anim_elapsed()      every run from a common start
#   anim_proportional() every run finishing together
#   anim_replay()       one run after another, in date order
#   anim_by_month()     the map filling month by month
#   anim_time_of_day()  every run at the time of day it happened
#   make_animations()   the ones chosen in 00_config.R
#
# Speeds are in 00_config.R: figures_seconds is how long each one lasts, and
# figures_fps how smooth it is. More frames per second don't make it faster.

if (!exists("workers")) workers <- parallel::makeCluster(max(1, parallel::detectCores() - 1))      # shared by 04 and 05

# ------------------------------------------------------------------------------
# ENGINE
# ------------------------------------------------------------------------------
save_animation <- function(frames, name, fps = figures_fps) {
  file <- file.path(dir_figures, paste0(name, ".", figures_anim_format))
  size <- dim(png::readPNG(frames[1]))
  if (figures_anim_format == "mp4") {
    av::av_encode_video(frames, file, framerate = fps, verbose = FALSE)
  } else {
    gifski::gifski(frames, file, width = size[2], height = size[1], delay = 1 / fps, progress = FALSE)
  }
  out <<- c(out, file)
  message("  ", basename(file))
}

# An empty folder for one animation's frames
frame_files <- function(name, n) {
  folder <- file.path(tempdir(), name)
  unlink(folder, recursive = TRUE)
  dir.create(folder)
  file.path(folder, sprintf("%04d.png", seq_len(n)))
}

# Lines for a set of track points, one per piece. This and draw_dots() run in
# the workers, which only have base R.
draw_runs <- function(points, colour, alpha = 1, lwd = 1, edge = figures_line_edge) {
  if (!nrow(points)) return(invisible())
  gaps <- c(0, cumsum(diff(points$piece) != 0))
  x <- y <- rep(NA_real_, nrow(points) + max(gaps))           # an NA between pieces lifts the pen
  x[seq_along(gaps) + gaps] <- points$x
  y[seq_along(gaps) + gaps] <- points$y
  lwd <- lwd * figures_line_width
  if (figures_line_glow) lines(x, y, col = adjustcolor(colour, 0.12 * alpha), lwd = 4.5 * lwd)
  if (edge) {
    lines(x, y, col = edge_of(colour), lwd = lwd + 1.3)
    alpha <- 1                                                 # solid, or the edge would show through
  }
  lines(x, y, col = adjustcolor(colour, alpha), lwd = lwd)
}
draw_dots <- function(points, colour = PAL$hot, size = 0.55 * sqrt(figures_line_width)) {
  if (figures_line_edge) points(points$x, points$y, pch = 21, cex = 1.3 * size, col = edge_of(colour), bg = "white", lwd = 1)
  else points(points$x, points$y, pch = 16, cex = size, col = colour)
}

# Everything under the runs, drawn once at the size of the animation. The park
# outlines are faint so they are not mistaken for runs.
map_picture <- function(box) {
  file <- tempfile(fileext = ".png")
  ggsave(file, ggplot() + map_base(box, figures_size_px, 0.25, adjustcolor(PAL$outline, 0.4)) + theme_void(), width = 480 / 72, height = 480 / 72,
         dpi = figures_size_px / (480 / 72), bg = PAL$bg)
  png::readPNG(file, native = TRUE)
}

# draw(i) adds the lines of frame i; title (left) and subtitle (right) hold one text per frame;
# strip(i) draws an optional chart under the map.
animate_map <- function(name, box, title, draw, subtitle = "", strip = NULL, hold = 2) {
  n <- length(title)
  subtitle <- rep_len(subtitle, n)
  background <- map_picture(box)
  bar <- scale_bar(box)
  names <- places_in(box)
  files <- frame_files(name, n)
  heights <- c(title = 0.06, map = 1, if (!is.null(strip)) c(strip = 0.115))
  height_px <- 2 * round(figures_size_px * sum(heights) / 2)          # mp4 needs an even number

  draw_frame <- function(i) {
    ragg::agg_png(files[i], figures_size_px, height_px, res = figures_size_px / (480 / 72), background = PAL$bg)
    layout(matrix(seq_along(heights)), heights = heights)
    par(mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i", cex = 1, col.axis = PAL$muted)

    plot.new(); plot.window(0:1, 0:1)
    text(0.012, 0.5, title[i], adj = 0, cex = 1.15, col = PAL$ink)
    text(0.988, 0.5, subtitle[i], adj = 1, cex = 0.85, col = PAL$muted)

    plot.new(); plot.window(box[c(1, 3)], box[c(2, 4)])
    rasterImage(background, box[1], box[2], box[3], box[4])
    draw(i)
    segments(bar$x, bar$y, bar$xend, lwd = 2, col = PAL$ink)
    text((bar$x + bar$xend) / 2, bar$y + bar$gap, bar$label, cex = 0.65, col = PAL$ink)
    if (nrow(names)) text(names$x, names$y, names$label, cex = 0.6, col = PAL$ink)

    if (!is.null(strip)) strip(i)
    dev.off()
  }
  parallel::clusterExport(workers, c("PAL", "figures_size_px", "figures_line_width", "figures_line_glow", "figures_line_edge", "edge_of", "draw_runs", "draw_dots", "last_points"))
  parallel::clusterCall(workers, function(f) { draw_frame <<- f; NULL }, draw_frame)
  parallel::clusterApplyLB(workers, seq_len(n), function(i) { draw_frame(i); NULL })
  save_animation(c(files, rep(files[n], round(hold * figures_fps))), name)
}

# ------------------------------------------------------------------------------
# DATA HELPERS
# ------------------------------------------------------------------------------
# How many frames an animation gets
frames_for <- function(name) round(figures_seconds[[name]] * figures_fps)

# About one point per pixel of the animation: more can't be seen
thin_track <- function(points, box) {
  metres <- (box[["xmax"]] - box[["xmin"]]) / figures_size_px
  points %>%
    group_by(piece) %>%
    mutate(along = cumsum(sqrt((x - lag(x, default = x[1]))^2 + (y - lag(y, default = y[1]))^2)) %/% metres) %>%
    filter(!duplicated(along) | row_number() == n()) %>%
    ungroup() %>% select(-along)
}
last_points <- function(points) points[!duplicated(points$activity_id, fromLast = TRUE), ]
commas <- function(x) format(round(x), big.mark = ",", trim = TRUE)

# ------------------------------------------------------------------------------
# THE ANIMATIONS
# ------------------------------------------------------------------------------
# The clock speeds up as runs finish, so a few long runs don't drag out the end
anim_elapsed <- function(points, box, name, n = frames_for("elapsed")) {
  lengths <- tapply(points$elapsed, points$activity_id, max)
  clock <- seq(0, max(lengths), by = 10)
  still_out <- vapply(clock, function(t) mean(lengths >= t), 0)
  at <- approx(cumsum(sqrt(still_out)), clock, n = n)$y
  animate_map(name, box, title = sprintf("%.0f min", at / 60), draw = function(i) {
    so_far <- points[points$elapsed <= at[i], ]
    draw_runs(so_far, PAL$run, 0.5, 1.2)
    draw_dots(last_points(so_far))
  })
}

# Every percent of a run's time gets the same number of frames
anim_proportional <- function(points, box, name, n = frames_for("proportional")) {
  points <- points %>% group_by(activity_id) %>% mutate(progress = elapsed / max(elapsed)) %>% ungroup()
  at <- seq(0, 1, length.out = n)
  animate_map(name, box, title = sprintf("%.0f%%", 100 * at), hold = 1, draw = function(i) {
    so_far <- points[points$progress <= at[i], ]
    draw_runs(so_far, PAL$alt, 0.5, 1.2)
    draw_dots(last_points(so_far))
  })
}

# Each run is drawn in the highlight colour, then joins the others. Longer runs get more frames.
anim_replay <- function(points, box, name, n = frames_for("replay")) {
  runs <- filter(acts, id %in% points$activity_id)
  points <- points %>%
    mutate(run = match(activity_id, runs$id)) %>%
    group_by(run) %>% mutate(share = row_number() / n()) %>% ungroup()

  frames_each <- pmax(2, round(n * runs$distance_mi / sum(runs$distance_mi)))
  run   <- rep(seq_len(nrow(runs)), frames_each)
  share <- sequence(frames_each) / rep(frames_each, frames_each)

  animate_map(name, box,
              title = format(runs$date, "%B %d, %Y")[run],
              subtitle = paste(commas(cumsum(runs$distance_mi)[run]), "miles"),
              draw = function(i) {
                draw_runs(points[points$run < run[i], ], PAL$run, 0.55)
                draw_runs(points[points$run == run[i] & points$share <= share[i], ], PAL$hot, 1, 2.2)
              })
}

# Each month's runs are drawn together in the highlight colour, then join the others
anim_by_month <- function(points, box, name, n = frames_for("one_month")) {
  runs <- filter(acts, id %in% points$activity_id)
  month_of <- function(date) as.Date(format(date, "%Y-%m-01"))
  months <- seq(month_of(min(runs$date)), max(runs$date), by = "month")
  so_far <- vapply(months, function(m) sum(month_of(runs$date) <= m), 0)
  points <- points %>%
    mutate(month = month_of(date)) %>%
    group_by(activity_id) %>% mutate(share = row_number() / n()) %>% ungroup()

  month <- rep(seq_along(months), each = n)
  share <- rep(pmin(1, seq_len(n) / (0.75 * n)), length(months))      # done after 3/4 of the month's time, then a pause

  animate_map(name, box,
              title = format(months, "%B %Y")[month],
              subtitle = paste(commas(cumsum(runs$distance_mi)[so_far]), "miles")[month],
              draw = function(i) {
                draw_runs(points[points$month < months[month[i]], ], PAL$run, 0.55)
                draw_runs(points[points$month == months[month[i]] & points$share <= share[i], ], PAL$hot, 0.9, 1.4)
              })
}

# The whole period as if it were one day. The last few minutes of each run in
# progress are highlighted; the strip counts how many runs were out at each time.
anim_time_of_day <- function(points, box, name, n = frames_for("time_of_day"), tail_min = 12) {
  day <- 24 * 3600
  runs <- acts %>%
    filter(id %in% points$activity_id) %>%
    mutate(hour = as.numeric(substr(start_date_local, 12, 13)), minute = as.numeric(substr(start_date_local, 15, 16)),
           start = hour * 3600 + minute * 60,
           start = ifelse(hour < 3, start + day, start))              # the day starts at 3 am, so late runs stay whole

  # Runs with only a summary line count points instead of seconds: spread them over the run's elapsed time
  length_of <- tapply(track_full$elapsed, track_full$activity_id, max)[runs$id]
  only_summary <- runs$id %in% points$activity_id[points$source == "summary"]
  runs$seconds <- ifelse(only_summary, runs$elapsed_time, length_of)
  runs$end <- runs$start + runs$seconds

  k <- match(points$activity_id, runs$id)
  points$clock <- runs$start[k] + points$elapsed * (runs$seconds / length_of)[k]

  at <- seq(floor(min(runs$start) / 1800) * 1800, max(runs$end) + tail_min * 60, length.out = n)
  as_clock <- function(s, pattern) sub("^0", "", format(as.POSIXct(s %% day, origin = "1970-01-01", tz = "UTC"), pattern))
  out_at <- function(t) vapply(t, function(s) sum(runs$start <= s & runs$end > s), 0)
  out_now <- out_at(at)
  hours <- seq(ceiling(at[1] / 7200 + 0.2) * 7200, at[n] - 1200, by = 7200)

  animate_map(name, box,
              title = as_clock(at, "%I:%M %p"),
              subtitle = paste(out_now, "running"),
              draw = function(i) {
                so_far <- points[points$clock <= at[i], ]
                recent <- so_far[so_far$clock > at[i] - tail_min * 60, ]
                draw_runs(so_far, PAL$run, 0.45)
                draw_runs(recent, PAL$hot, 0.9, 1.7)
                draw_dots(last_points(recent[recent$activity_id %in% runs$id[runs$end > at[i]], ]))
              },
              strip = function(i) {
                area <- function(j, colour) polygon(c(at[j], rev(at[j])), c(out_now[j], 0 * j), col = colour, border = NA)
                plot.new(); plot.window(range(at), c(-0.35, 1.08) * max(out_now))
                area(seq_len(n), PAL$minor)
                area(seq_len(i), PAL$run)
                segments(at[i], 0, y1 = max(out_now), col = PAL$hot, lwd = 1.5)
                text(hours, -0.18 * max(out_now), tolower(as_clock(hours, "%I %p")), cex = 0.55, col = PAL$muted)
              })
}

# Makes the chosen animations: each `type` is one of the anim_ functions above,
# and the file is called <prefix>_<type>
make_animations <- function(types, points, box, prefix) {
  if (!figures_animations) return(invisible())
  message("Animations")
  thin <- thin_track(points, box)
  for (type in types) get(paste0("anim_", type))(thin, box, paste0(prefix, "_", type))
}
