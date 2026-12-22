# Runs the whole pipeline. Each script can also be run on its own.
source("00_config.R")

# TRUE when `output` is missing or older than any of `inputs`, so slow steps
# are skipped when nothing they read has changed
outdated <- function(output, inputs) {
  newest_input <- max(file.mtime(c(inputs, list.files(inputs, full.names = TRUE))), na.rm = TRUE)
  is.na(file.mtime(output)) || newest_input > file.mtime(output)
}

source("01_download.R")                          # fetches new runs only

# OpenStreetMap trails, only with trail_source = "osm". Delete data/osm/ to pick up recent map edits.
if (trail_source == "osm" && outdated(path_trails, c("00_config.R", "02a_fetch_osm.R"))) source("02a_fetch_osm.R")

if (outdated(file.path(dir_data, "trails.rds"), c(path_trails, path_parks, "02_prepare_trails.R", "00_config.R"))) source("02_prepare_trails.R")
source("03_match_runs_to_trails.R")

# Optional figures, set up under FIGURES in 00_config.R
source("04_static_figures.R")
source("05_year_in_review.R")
source("06_all_runs.R")

shiny::runApp("app")
