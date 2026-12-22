# ==============================================================================
# SHARED SET-UP FOR 04, 05 AND 06
# ==============================================================================
# Reads the pipeline's outputs and the FIGURES settings in 00_config.R, and makes:
#   acts          runs in the period, one row each
#   track_full    every GPS point of those runs, in metres
#   park_outline  the chosen parks merged into one shape
#   EXT           the square map frame around those parks
#   track         the points inside that frame, in a park or not
#
# Packages: install.packages(c("sf", "dplyr", "tidyr", "ggplot2", "patchwork",
#                              "terra", "RANN", "ragg", "png", "gifski", "av"))

options(rgl.useNULL = TRUE)          # 3D maps without OpenGL (macOS Tahoe); must be set before rgl loads
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)

source("00_config.R")
sf_use_s2(FALSE)

MI <- 1609.344                       # metres in a mile
FT <- 3.28084                        # feet in a metre

# ------------------------------------------------------------------------------
# PARKS AND MAP FRAME
# ------------------------------------------------------------------------------
parks_all  <- readRDS(file.path(dir_data, "parks.rds"))
trails_all <- readRDS(file.path(dir_data, "trails.rds"))

fig_parks <- if (length(figures_parks)) figures_parks else parks_all$park      # none chosen = every park
park_outline <- st_union(st_geometry(filter(parks_all, park %in% fig_parks)))

# the smallest square around a box, with a small margin
square_box <- function(box, margin = 0.04) {
  box <- as.numeric(box)
  centre <- c(box[1] + box[3], box[2] + box[4]) / 2
  half <- max(box[3] - box[1], box[4] - box[2]) * (0.5 + margin)
  c(xmin = centre[1] - half, ymin = centre[2] - half, xmax = centre[1] + half, ymax = centre[2] + half)
}
EXT <- square_box(st_bbox(park_outline))

# ------------------------------------------------------------------------------
# RUNS
# ------------------------------------------------------------------------------
acts <- readRDS(file.path(dir_data, "activities.rds")) %>%
  mutate(date = as.Date(date), elev_ft = total_elevation_gain * FT) %>%
  filter(is.na(figures_year) | format(date, "%Y") == figures_year) %>%
  arrange(start_date_local)

period <- if (is.na(figures_year)) range(acts$date) else as.Date(paste0(figures_year, c("-01-01", "-12-31")))
period_end <- max(acts$date)
period_label <- if (is.na(figures_year)) paste(format(period, "%b %Y"), collapse = " to ") else as.character(figures_year)

# A new piece starts at each run and after each GPS gap, so gaps aren't drawn as lines
number_pieces <- function(points) {
  jump <- with(points, sqrt((x - lag(x))^2 + (y - lag(y))^2))
  new_run <- points$activity_id != lag(points$activity_id)
  mutate(points, piece = cumsum(coalesce(new_run | jump > run_gap_m, TRUE)))
}

track_full <- readRDS(file.path(dir_data, "streams.rds")) %>%
  filter(activity_id %in% acts$id) %>%
  arrange(activity_id, time) %>%
  rename(lon = lng)
track_full[c("x", "y")] <- sf_project(st_crs(crs_global), st_crs(crs_projected), track_full[c("lon", "lat")])
track_full <- track_full %>%
  group_by(activity_id) %>% mutate(elapsed = time - min(time)) %>% ungroup() %>%
  mutate(date = acts$date[match(activity_id, acts$id)])

# Cut out points near home before anything is drawn
if (length(privacy_zones)) {
  zones <- sf_project(st_crs(crs_global), st_crs(crs_projected), do.call(rbind, privacy_zones))
  near_home <- RANN::nn2(zones, track_full[c("x", "y")], k = 1)$nn.dists[, 1] <= privacy_radius_m
  track_full <- track_full[!near_home, ]
} else {
  message("privacy_zones is empty in 00_config.R: the maps will show runs starting at your home")
}
track_full <- number_pieces(track_full)

# Points inside a map frame, plus a little beyond it so lines run off the edge
in_box <- function(points, box) {
  edge <- 0.02 * (box[["xmax"]] - box[["xmin"]])
  points %>%
    filter(x > box[["xmin"]] - edge, x < box[["xmax"]] + edge, y > box[["ymin"]] - edge, y < box[["ymax"]] + edge) %>%
    number_pieces()
}
track <- in_box(track_full, EXT)
message(sprintf("%s, %s: %d runs, %d of them on the map",
                figures_title, period_label, nrow(acts), n_distinct(track$activity_id)))

# ------------------------------------------------------------------------------
# LOOK AND SAVING
# ------------------------------------------------------------------------------
source("figures_basemap.R")          # PAL, map_base(), map_labels()

theme_page <- theme(text = element_text(colour = PAL$ink),
                    plot.background = element_rect(fill = PAL$bg, colour = NA),
                    plot.subtitle = element_text(colour = PAL$muted),
                    plot.margin = margin(8, 8, 8, 8))
theme_map <- function(size = 11) theme_void(base_size = size) + theme_page

out <- character(0)                  # every file written, for the Google Drive upload
save_png <- function(plot, name, width = 10, height = width) {
  file <- file.path(dir_figures, name)
  ggsave(file, plot, width = width, height = height, dpi = 300, bg = PAL$bg)
  out <<- c(out, file)
  message("  ", name)
}

upload_figures <- function() {
  if (!upload_to_gdrive) return(invisible())
  folder <- googledrive::drive_get("Strava_R_outputs")
  if (!nrow(folder)) folder <- googledrive::drive_mkdir("Strava_R_outputs")
  for (file in out) googledrive::drive_upload(file, path = folder, overwrite = TRUE)
}
