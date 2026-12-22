# ==============================================================================
# SCRIPT 0: CONFIGURATION
# ==============================================================================
# Everything the other scripts read comes from here. Edit this file, not them.
# Run order: 01_download.R -> 02_prepare_trails.R -> 03_match_runs_to_trails.R
#            -> app/app.R (Shiny). 04_static_figures.R, 05_year_in_review.R
#            and 06_all_runs.R are optional.

# --- DIRECTORIES ---------------------------------------------------------------
# With an RStudio project open, getwd() is the project folder and relative paths
# work on any machine. Override dir_project if you keep scripts elsewhere.
dir_project <- getwd()
dir_data    <- file.path(dir_project, "data")           # RDS outputs of each script
# One RDS per activity (API cache). The folder name changed from "streams" to
# "streams_full" when the download switched to full-resolution requests, so old
# (possibly downsampled) cache files are ignored and fetched again. Delete
# data/streams/ once the new download has finished.
dir_streams <- file.path(dir_data, "streams_full")
dir_figures <- file.path(dir_project, "figures")
dir_gpx     <- file.path(dir_project, "gpx")            # optional: Strava bulk export files

# --- TRAIL DATA SOURCE ----------------------------------------------------------
# "file": your own trail and park layers (path_trails / path_parks below).
# "osm" : 02a_fetch_osm.R downloads trails inside parks and protected areas
#         from OpenStreetMap for the small box in osm_bbox (see OPENSTREETMAP
#         below) and points path_trails / path_parks at the result.
trail_source <- "file"

# Trail and park layers. Shapefile (.shp), a shapefile folder, or GeoJSON all work.
# EBRPD publishes these on its GIS Open Data hub (linked from ebparks.org/maps).
# The copies in EBRPD/ are used by default, so no machine-specific path is needed.
path_parks  <- file.path(dir_project, "EBRPD", "EBRPD_Park_Boundaries_-7891795993450239876")
path_trails <- file.path(dir_project, "EBRPD", "EBRPD_Roads_and_Trails_-1064327229162888676")

# --- FIELD NAMES IN THE TRAIL AND PARK LAYERS ---------------------------------
# Defaults match the EBRPD schema. Change these to use another agency's layers.
trail_name_fields   <- c("LOCALNAME", "REGNAME_1", "REGNAME_2", "REGNAME_3", "REGNAME_4")
trail_park_field    <- "PARK_NAME"
trail_type_field    <- "TYPE_NEW"
trail_access_field  <- "ACCESS"
trail_surface_field <- "SURFACE"
trail_uid_field     <- "GlobalID"   # stable feature id; saved exclusions refer to it
trail_notes_field   <- "NOTES"      # free text searched by the exclusion rules
park_name_field     <- "NAME"
park_status_field   <- "STATUS"
park_acres_field    <- "GIS_ACRES"
park_closed_status  <- "Landbank"   # park_status_field values for land not open to the public

# --- PROJECTIONS ---------------------------------------------------------------
crs_global    <- 4326   # WGS84 lat/lon, what Strava and leaflet use
crs_projected <- 26910  # NAD83 / UTM zone 10N, metres. All distance work happens here.
                        # Elsewhere, use your UTM zone (trail_source = "osm" picks it automatically).

# --- ACTIVITY FILTERS ----------------------------------------------------------
target_activities <- c("Run")            # e.g. c("Run", "Hike", "Walk")
# Dates must be quoted strings. Unquoted, 2025-11-15 is arithmetic (= 1999) and
# R reads it as a date in 1975, so the filter silently did nothing.
filter_start_date <- "2025-11-15"        # "" = no limit
filter_end_date   <- ""                  # "" = today
min_distance_km   <- 0.5                 # drops accidental recordings
ignore_keywords   <- c("treadmill", "indoor")

# --- MATCHING PARAMETERS -------------------------------------------------------
node_spacing_m   <- 10    # trail sample spacing. Each sample is one "node".
run_densify_m    <- 5     # run tracks get a point at least this often
run_gap_m        <- 200   # a jump longer than this between stream points is a GPS gap
max_node_dist_m  <- 250   # nearest-run distance is capped here (keeps the table small)
default_match_m  <- 30    # slider default in the app. 30 m forgives GPS drift under trees
                          # and offsets in the trail centrelines; 15 m is stricter.
done_fraction    <- 0.90  # a trail is "completed" at this share of nodes run (CityStrides uses 90%)

# --- MAP DISPLAY ---------------------------------------------------------------
# Run tracks on the app map are simplified by this many metres to keep the map
# responsive with full-resolution streams. Matching always uses unsimplified
# data. 0 = no simplification (slow with hundreds of runs); 1 m is invisible
# at any zoom level.
run_display_simplify_m <- 1

# --- STRAVA API ----------------------------------------------------------------
# Never put the secret in this file. Add these three lines to your .Renviron
# (usethis::edit_r_environ()), then restart R:
#   STRAVA_APP_NAME=DataImporter
#   STRAVA_CLIENT_ID=198319
#   STRAVA_CLIENT_SECRET=your_new_secret
# Rotate the secret on strava.com/settings/api if it has ever been committed or shared.
app_name      <- Sys.getenv("STRAVA_APP_NAME", "DataImporter")
app_client_id <- Sys.getenv("STRAVA_CLIENT_ID")
app_secret    <- Sys.getenv("STRAVA_CLIENT_SECRET")

# Strava rate limits are per app and shown on your API settings page. The download
# script pauses when it hits the 15-minute limit and resumes automatically.
api_pause_sec        <- 1.0    # wait between stream requests
api_limit_wait_sec   <- 15 * 60

# --- ROUTE SUGGESTIONS (app) ----------------------------------------------------
# The app's "Suggest a route" option strings unrun trail together into a loop.
# Trail ends within route_snap_m of another trail count as connected; GIS layers
# rarely share exact end points. Raise it if routes stop at obvious junctions.
route_snap_m       <- 15
route_default_mi   <- 5       # starting value of the length slider
route_max_mi       <- 20      # slider maximum

# --- EXCLUSIONS (app) -------------------------------------------------------------
# Trails to leave out of the completion numbers. The app has a switch for each
# rule; these are on when it opens. Rules: "closed_land" (segment lies only on
# park_closed_status land), "closed" (name or notes match rule_closed_pattern),
# "proposed" (match rule_proposed_pattern), "paved_road" (type in
# rule_road_types), "outside" (outside every park boundary). Segments and areas
# you exclude by hand are saved in app/exclusions.geojson.
exclude_rules_default <- c("closed_land", "closed", "proposed")
rule_closed_pattern   <- "closed|no public|not open|golf|private road"
rule_proposed_pattern <- "proposed|future trail"
rule_road_types       <- c("Paved Road")

# --- MINOR SECTIONS (app and export) -----------------------------------------------
# Unrun bits that aren't worth a trip are drawn amber instead of red and, unless
# you tick "Count minor sections in the totals", leave the percentages. Rules
# ("parking", "short", "spur") are switches in the app; these are on at start.
#   parking: trail name matches minor_name_pattern
#   short:   the unrun stretch (pieces joined across junctions) is under minor_short_m
#   spur:    the stretch is under minor_spur_m and ends at a dead end
minor_rules_default <- c("parking", "short", "spur")
minor_count_default <- FALSE
minor_short_m       <- 60
minor_spur_m        <- 150
minor_name_pattern  <- "parking|staging|entrance|\\blot\\b"   # regex, case-insensitive

# --- OPENSTREETMAP (trail_source = "osm") ----------------------------------------
# Only this box is downloaded, in tiles, one request at a time, and cached in
# data/osm/. The public Overpass servers are shared and run on donations:
# keep the box to the parks you actually run in.
osm_bbox           <- c(xmin = -122.27, ymin = 37.86, xmax = -122.22, ymax = 37.93)  # lon/lat (Tilden)
osm_park_pattern   <- ""      # regex on park name, e.g. "Tilden|Wildcat"; "" = every park in the box
osm_min_park_acres <- 20      # drops pocket parks and playgrounds
osm_max_area_km2   <- 250     # the script refuses a bigger box
osm_tile_deg       <- 0.05    # tile size in degrees (about 5 km)
osm_cache_days     <- 90      # tiles younger than this are not downloaded again
osm_pause_sec      <- 5       # wait between tile requests
osm_overpass_url   <- "https://overpass-api.de/api/interpreter"

# --- PRIVACY ----------------------------------------------------------------------
# Run tracks within privacy_radius_m of these lon/lat points are cut out of the
# online copy of the app and out of every figure and animation (the local app
# is unchanged). Add home, work, anywhere you start often.
# Example: list(c(-122.2700, 37.8700))
privacy_zones         <- list()
privacy_radius_m      <- 400

# --- POSIT CONNECT CLOUD (deploy_connect_cloud.R) ---------------------------------
# The login (APP_USER / APP_PASSWORD) is set as secret Variables on Connect
# Cloud, never here or in .Renviron.
deploy_app_name       <- "trail-dashboard"
deploy_upload         <- TRUE                # FALSE: only prepare the data, then use RStudio's Publish button
deploy_run_simplify_m <- 3                   # lighter run tracks online; matching is unaffected

# --- FOCUS PARKS ------------------------------------------------------------------
# The parks you are working on now. Used when no single park is chosen: the
# app's offline-map download starts with these ticked, export_offline.R writes
# files for these, and the figures default to them. Names as in the app's park
# list. character(0) = every park.
focus_parks <- c("Huckleberry",
                 "Reinhardt Redwood",
                 "Roberts",
                 "Sibley",
                 "Tilden",
                 "Tilden (Botanic Garden)",
                 "Tilden (Nature Area)",
                 "Wildcat Canyon")
focus_title <- "Focus parks"                 # how the set is named in file names and titles

# --- FIGURES (04_static_figures.R, 05_year_in_review.R, 06_all_runs.R) ------------------
# Where, for 04 and 05: park names as they appear in the app's park list
# (data/parks.rds after 02_prepare_trails.R). Empty = every park. The maps are
# framed on these parks and show every run in the frame, in a park or not;
# trail completion counts only these parks' trails.
# Your wider list, for when you want more parks in the figures:
# figures_parks <- c("Anthony Chabot", "Claremont Canyon", "Huckleberry", "Lake Chabot",
#                    "Reinhardt Redwood", "Roberts", "Sibley", "Tilden",
#                    "Tilden (Botanic Garden)", "Tilden (Nature Area)", "Wildcat Canyon")
figures_parks       <- focus_parks           # or e.g. c("Tilden", "Sibley"); character(0) = every park
figures_title       <- ""                    # name used in titles; "" = focus_title, the park names, or "All parks"
figures_zoom_to_runs <- FALSE                # TRUE: frame maps on where you ran, not the whole set of parks
# Where, for 06 (every run in the Bay Area). A run counts when it STARTS inside
# this box (degrees), so trips further away are left out. The map then closes in
# on the runs that counted. 06 prints what it left out and which runs set the
# edges of the map, so you can tighten the box if one far run makes the rest tiny.
all_runs_area <- "bay"                       # "bay", "inner" or "east_bay" below, or your own c(xmin =, ymin =, xmax =, ymax =)
all_runs_areas <- list(
  bay      = c(xmin = -123.10, ymin = 36.95, xmax = -121.45, ymax = 38.60),   # about the nine counties
  inner    = c(xmin = -122.65, ymin = 37.40, xmax = -121.85, ymax = 38.10),   # SF, Marin headlands, Oakland to Mt Diablo, Peninsula to Redwood City
  east_bay = c(xmin = -122.42, ymin = 37.65, xmax = -121.88, ymax = 38.03))   # Richmond to Hayward, out to Mt Diablo
all_runs_title <- "Bay Area"
# What is under the runs: "relief" = shaded hills, water, parks, place names and
# a scale bar (elevation tiles are downloaded once to data/terrain/, needs the
# terra package); "plain" = white with the parks and trails only.
figures_basemap  <- "relief"
# When: one calendar year, or NA for everything downloaded (see filter_start_date)
figures_year        <- NA
# Output
figures_animations  <- T                  # the slow part; FALSE for static images only
figures_anim_format <- "gif"                 # "gif" as before, or "mp4" (smaller, for phones and social)
figures_size_px     <- 800                   # animations are this many pixels wide (images are 10 in at 300 dpi)
figures_3d          <- F                 # 04 only: needs rayshader (1.0+) + elevatr; no OpenGL window, so it works on macOS Tahoe

# --- OPTIONAL OUTPUTS ----------------------------------------------------------
upload_to_gdrive <- FALSE      # 04_static_figures.R, 05_year_in_review.R and 06_all_runs.R

# --- DERIVED SETTINGS ---------------------------------------------------------
if (trail_source == "osm") {
  # 02a_fetch_osm.R writes these files with OSM tag names as fields
  path_trails <- file.path(dir_data, "osm", "trails.geojson")
  path_parks  <- file.path(dir_data, "osm", "parks.geojson")
  trail_name_fields   <- "name"
  trail_park_field    <- ""            # parks are assigned spatially in 02
  trail_type_field    <- "type"
  trail_access_field  <- "access"
  trail_surface_field <- "surface"
  park_name_field     <- "name"
  park_status_field   <- "status"
  park_acres_field    <- "acres"
  trail_uid_field     <- "osm_id"
  trail_notes_field   <- ""
  park_closed_status  <- ""
  # OSM can be anywhere, so use the WGS84 UTM zone of the box instead of 10N
  crs_projected <- 32600 + floor((mean(osm_bbox[c("xmin", "xmax")]) + 180) / 6) + 1 +
                   ifelse(mean(osm_bbox[c("ymin", "ymax")]) < 0, 100, 0)
}

for (d in c(dir_data, dir_streams, dir_figures)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)
