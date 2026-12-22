# ==============================================================================
# SCRIPT 1: DOWNLOAD FROM STRAVA
# ==============================================================================
# Output: data/activities.rds  one row per run
#         data/streams.rds     every GPS point
# Only new activities are fetched; each one is saved in data/streams_full/.

library(sf)
library(dplyr)
library(purrr)
library(rStrava)
library(httr)
library(jsonlite)

source("00_config.R")

# ------------------------------------------------------------------------------
# 1. ACTIVITY LIST
# ------------------------------------------------------------------------------
# The first time, your browser opens to authorize. The token is kept in .httr-oauth.
token <- httr::config(token = strava_oauth(app_name, app_client_id, app_secret, app_scope = "activity:read_all", cache = TRUE))

# "" means no limit
first_day <- as.Date(if (nzchar(filter_start_date)) filter_start_date else "1900-01-01")
last_day  <- as.Date(if (nzchar(filter_end_date)) filter_end_date else "2999-12-31")

activities <- get_activity_list(token) %>%
  compile_activities(units = "metric") %>%                    # distance in km, elevation in m
  mutate(id = as.character(id),
         date = as.Date(start_date_local),
         distance_mi = distance / 1.609344) %>%
  filter(between(date, first_day, last_day),
         type %in% target_activities,
         distance >= min_distance_km,
         !as.logical(manual),                                 # typed-in runs have no GPS
         !Reduce(`|`, lapply(ignore_keywords, grepl, name, ignore.case = TRUE), FALSE)) %>%
  arrange(desc(start_date_local))

message(nrow(activities), " activities, ", round(sum(activities$distance_mi)), " miles")

# ------------------------------------------------------------------------------
# 2. GPS STREAMS
# ------------------------------------------------------------------------------
stream_types <- c("latlng", "time", "distance", "altitude", "grade_smooth")

request_stream <- function(id) {
  RETRY("GET", sprintf("https://www.strava.com/api/v3/activities/%s/streams", id), token,
        query = list(keys = paste(stream_types, collapse = ","), key_by_type = "true"),
        times = 3, terminate_on = 400:499)
}

fetch_stream <- function(id) {
  file <- file.path(dir_streams, paste0(id, ".rds"))
  if (file.exists(file)) return(readRDS(file))

  response <- request_stream(id)
  while (status_code(response) == 429) {                      # Strava's 15-minute limit
    message("Rate limit reached, waiting ", api_limit_wait_sec / 60, " minutes")
    Sys.sleep(api_limit_wait_sec)
    response <- request_stream(id)
  }
  if (status_code(response) != 404) stop_for_status(response) # 404 = this activity has no streams

  stream <- fromJSON(content(response, as = "text", encoding = "UTF-8"))
  latlng <- stream$latlng$data
  column <- function(name) stream[[name]]$data %||% NA        # e.g. no altitude on some devices
  points <- data.frame()
  if (length(latlng)) {
    points <- data.frame(activity_id  = id,
                         lat          = latlng[, 1],
                         lng          = latlng[, 2],
                         time         = as.numeric(column("time")),             # seconds since the start
                         distance     = as.numeric(column("distance")) / 1000,  # km
                         altitude     = as.numeric(column("altitude")),         # m
                         grade_smooth = as.numeric(column("grade_smooth")))     # percent
  }
  saveRDS(points, file)
  Sys.sleep(api_pause_sec)
  points
}

message(sum(!file.exists(file.path(dir_streams, paste0(activities$id, ".rds")))), " activities to download")
streams <- map_dfr(activities$id, fetch_stream) %>%
  filter(!is.na(lat), !is.na(lng)) %>%
  mutate(source = "stream")

# ------------------------------------------------------------------------------
# 3. RUNS WITHOUT A STREAM: use the simplified line from the activity list
# ------------------------------------------------------------------------------
decode_line <- function(id, line) {
  xy <- googlePolylines::decode(line)[[1]]
  data.frame(activity_id = id, lat = xy$lat, lng = xy$lon, time = seq_len(nrow(xy)), source = "summary")
}
no_stream <- activities %>% filter(!id %in% streams$activity_id, nzchar(coalesce(map.summary_polyline, "")))
message(nrow(no_stream), " activities use the simplified line")
streams <- bind_rows(streams, map2_dfr(no_stream$id, no_stream$map.summary_polyline, decode_line))

# ------------------------------------------------------------------------------
# 4. OPTIONAL: GPX files in gpx/ (from Strava's bulk export)
# ------------------------------------------------------------------------------
# Strava: Settings > My Account > Download or Delete Your Account > Request Your Archive.
read_gpx <- function(file) {
  points <- st_read(file, layer = "track_points", quiet = TRUE)
  xy <- st_coordinates(points)
  data.frame(activity_id = tools::file_path_sans_ext(basename(file)), lat = xy[, 2], lng = xy[, 1],
             time = seq_len(nrow(points)), altitude = points$ele, source = "gpx")
}
gpx_files <- list.files(dir_gpx, pattern = "\\.gpx$", full.names = TRUE, ignore.case = TRUE)
streams <- bind_rows(streams, map_dfr(gpx_files, read_gpx)) %>%
  arrange(activity_id, time)

# ------------------------------------------------------------------------------
# 5. SAVE
# ------------------------------------------------------------------------------
saveRDS(activities, file.path(dir_data, "activities.rds"))
saveRDS(streams,    file.path(dir_data, "streams.rds"))
message("Saved ", nrow(streams), " GPS points from ", n_distinct(streams$activity_id), " activities")
