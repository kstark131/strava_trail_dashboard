# ==============================================================================
# BASEMAP: SHADED RELIEF UNDER THE MAPS (sourced by figures_common.R)
# ==============================================================================
# relief_image(box)  the shaded hills as a picture
# map_base(box)      ggplot layers that go under the runs
# map_labels(box)    ggplot layers that go on top: scale bar, and names if wanted
#
# Elevation comes from the public Terrain Tiles on AWS (no key needed), saved in
# data/terrain/. Credits: https://github.com/tilezen/joerd/blob/master/docs/attribution.md

# ------------------------------------------------------------------------------
# COLOUR STYLES (figures_style in 00_config.R)
# ------------------------------------------------------------------------------
# shadow, mid, light   the hills, from shaded slope to flat ground to lit slope
# bg, ink, muted       page, titles, small text
# run, hot, alt        runs, the current run, the "Progress" animation
# before, not_run, minor, empty   trail status and empty tiles in the 05 charts
dark_page <- list(ink = "#ece9e2", muted = "#9aa3ad", outline = "#d5dbe1", trail = "#8b96a1", run = "#ff5a1f", hot = "#ffe28a",
                  alt = "#c79bff", flat_grade = "white", before = "#c3cad1", not_run = "#66717d", minor = "#3b444e", empty = "#222a33")
styles <- list(
  night    = c(dark_page, bg = "#0d1117", shadow = "#04070b", mid = "#26313e", light = "#93a7bd", water = "#0a1420", park = "#2f4a3c"),
  charcoal = c(dark_page, bg = "#111111", shadow = "#050505", mid = "#313131", light = "#adadad", water = "#141b22", park = "#36443a"),
  bronze   = c(dark_page, bg = "#14100c", shadow = "#080503", mid = "#3b2e23", light = "#c2a582", water = "#0f1c25", park = "#3f4a2c"),
  light    = list(bg = "white", ink = "black", muted = "gray40", outline = "gray25", trail = "gray55", run = "#fc4c02", hot = "darkred",
                  alt = "purple", flat_grade = "gray45", before = "gray35", not_run = "gray72", minor = "gray86", empty = "gray95",
                  shadow = "#6f675a", mid = "#e6e0d4", light = "#ffffff", water = "#c3d6e3", park = "#cfe0bd"))
# The light style in pale grey, so the lines stand out more
styles$grey <- modifyList(styles$light, list(outline = "gray50", shadow = "#aaaaaa", mid = "#ededed", light = "#ffffff", water = "lightblue3", shore = "#3f6b8c", park = "#e4e8e2"))
PAL <- styles[[figures_style]]

# Line colours (figures_line_colour): all runs, then the highlighted ones.
# The light and grey styles need darker versions.
run_colours <- list(
  ember   = list(dark = c("#ff5a1f", "#ffe28a"), light = c("#fc4c02", "#5c0a0a")),
  gold    = list(dark = c("#ffb000", "#fffbe8"), light = c("#a86400", "#3a1d00")),
  ice     = list(dark = c("#2ec4ff", "#ffffff"), light = c("#0068c9", "#ff4d00")),
  magenta = list(dark = c("#ff3d9a", "#ffe3f1"), light = c("#d0106e", "#2b0a3d")),
  lime    = list(dark = c("#b4f02c", "#ffffff"), light = c("#3f7d00", "#1c2b00")),
  white   = list(dark = c("#f4efe4", "#ff5a1f"), light = c("#262626", "#fc4c02")))
best_colour <- c(night = "gold", charcoal = "magenta", bronze = "ice", light = "ice", grey = "ember")      # stands out most on each style
run_colour <- if (is.na(figures_line_colour)) best_colour[[figures_style]] else figures_line_colour
PAL[c("run", "hot")] <- run_colours[[run_colour]][[if (figures_style %in% c("light", "grey")) "light" else "dark"]]

# A dark version of a line colour, drawn under the line as its edge (figures_line_edge)
edge_of <- function(colour) colorRampPalette(c(colour, "black"))(10)[8]

# The runs on a still map
run_lines <- function(linewidth, alpha = 0.65) {
  if (!figures_line_edge) return(geom_path(colour = PAL$run, linewidth = linewidth, alpha = alpha))
  list(geom_path(colour = edge_of(PAL$run), linewidth = linewidth + 0.2), geom_path(colour = PAL$run, linewidth = linewidth))
}

# ------------------------------------------------------------------------------
# ELEVATION
# ------------------------------------------------------------------------------
# Elevation in metres on a grid of n x n cells over `box`
get_elevation <- function(box, n) {
  corners <- st_bbox(st_transform(st_as_sfc(st_bbox(box, crs = st_crs(crs_projected))), crs_global))
  cell <- (box[["xmax"]] - box[["xmin"]]) / n

  # the zoom level with cells at least this fine, and the tiles that cover the box
  zoom <- ceiling(log2(40075017 * cos(corners[["ymin"]] * pi / 180) / (512 * cell)))
  zoom <- min(zoom, 13)
  tile_x <- function(lon) floor((lon + 180) / 360 * 2^zoom)
  tile_y <- function(lat) floor((1 - asinh(tan(lat * pi / 180)) / pi) / 2 * 2^zoom)
  tiles <- expand.grid(x = tile_x(corners[["xmin"]]):tile_x(corners[["xmax"]]),
                       y = tile_y(corners[["ymax"]]):tile_y(corners[["ymin"]]))

  dir.create(file.path(dir_data, "terrain"), showWarnings = FALSE)
  files <- file.path(dir_data, "terrain", sprintf("%d_%d_%d.tif", zoom, tiles$x, tiles$y))
  for (i in which(!file.exists(files))) {
    url <- sprintf("https://s3.amazonaws.com/elevation-tiles-prod/geotiff/%d/%d/%d.tif", zoom, tiles$x[i], tiles$y[i])
    download.file(url, paste0(files[i], ".part"), mode = "wb", quiet = TRUE)
    file.rename(paste0(files[i], ".part"), files[i])          # so a broken download is never kept
  }

  grid <- terra::rast(xmin = box[["xmin"]], xmax = box[["xmax"]], ymin = box[["ymin"]], ymax = box[["ymax"]],
                      resolution = cell, crs = st_crs(crs_projected)$wkt)
  terra::project(terra::merge(terra::sprc(lapply(files, terra::rast))), grid, method = "bilinear")
}

# TRUE where a patch of TRUE cells covers at least min_km2
big_patches <- function(r, min_km2) {
  patch <- terra::patches(r, directions = 4, zeroAsNA = TRUE)
  area <- terra::freq(patch)
  keep <- area$value[area$count * prod(terra::res(r)) >= min_km2 * 1e6]
  matrix(terra::values(patch)[, 1] %in% keep, nrow(r), byrow = TRUE)
}

# ------------------------------------------------------------------------------
# SHADING
# ------------------------------------------------------------------------------
relief_image <- function(box, n) {
  elev <- get_elevation(box, n)
  cell <- terra::res(elev)[1]
  land <- terra::focal(terra::clamp(elev, 0), 3, "mean", na.rm = TRUE)
  as_matrix <- function(r) as.matrix(r, wide = TRUE)

  # 1. Light: a low sun in the north-west, plus weaker light from the west and
  #    north so no slope is lost. Heights are multiplied by relief_exaggeration,
  #    and more on wide maps, where hills look flatter.
  boost <- relief_exaggeration * max(1, (cell / 20)^0.4)
  slope  <- terra::terrain(land * boost, "slope", unit = "radians")
  aspect <- terra::terrain(land, "aspect", unit = "radians")
  sun <- function(direction) as_matrix(terra::shade(slope, aspect, angle = 35, direction = direction))
  lit <- 0.65 * sun(315) + 0.2 * sun(270) + 0.15 * sun(0) - sin(35 * pi / 180)     # 0 = flat ground
  lit[is.na(lit)] <- 0

  # 2. Depth: ridges a little lighter and canyons darker than the land around them
  around <- terra::resample(terra::aggregate(land, max(2, round(900 / cell)), "mean", na.rm = TRUE), land, "bilinear")
  depth <- as_matrix(land - around)
  depth <- tanh(depth / (1.5 * sd(depth, na.rm = TRUE)))
  depth[is.na(depth)] <- 0

  # 3. Height: summits lighter than the flats
  height <- as_matrix(land); height[is.na(height)] <- 0
  height <- height / max(height)

  brightness <- pmin(pmax(0.42 + 0.62 * lit + 0.13 * depth + 0.16 * height, 0), 1)
  colour <- function(mid) colorRamp(c(PAL$shadow, mid, PAL$light))(brightness)
  picture <- colour(PAL$mid)

  parks <- terra::rasterize(terra::vect(st_union(st_geometry(parks_all))), elev, background = 0)
  in_park <- as.vector(as_matrix(parks)) == 1
  picture[in_park, ] <- colour(PAL$park)[in_park, ]

  # 4. Water: the bay and ocean are at or below sea level, reservoirs are big and exactly flat
  steps <- terra::focal(elev, 3, "max", na.rm = TRUE) - terra::focal(elev, 3, "min", na.rm = TRUE)
  water <- big_patches(elev <= 0, 0.3) | big_patches(steps < 0.05 & elev > 15, 0.12)
  picture[as.vector(water), ] <- rep(col2rgb(PAL$water), each = sum(water))

  # 5. Shoreline: the outer cells of the water, in styles that have a shore colour
  if (!is.null(PAL$shore)) {
    inner <- as_matrix(terra::focal(terra::rast(water * 1), 2 * ceiling(n / 1000) + 1, "min", na.rm = TRUE))
    shore <- as.vector(water & inner == 0)
    picture[shore, ] <- rep(col2rgb(PAL$shore), each = sum(shore))
  }

  as.raster(array(picture / 255, c(dim(height), 3)))
}

# ------------------------------------------------------------------------------
# GGPLOT LAYERS
# ------------------------------------------------------------------------------
map_frame <- function(box = EXT)
  coord_sf(crs = crs_projected, xlim = box[c(1, 3)], ylim = box[c(2, 4)], expand = FALSE, datum = NA)

crop_to <- function(shapes, box) st_crop(st_geometry(shapes), st_bbox(box, crs = st_crs(crs_projected)))

# Thin trail lines only help on maps under about 40 km wide
show_trails <- function(box) box[["xmax"]] - box[["xmin"]] < 40000

map_base <- function(box = EXT, n = 1500, linewidth = 0.4, outline = PAL$outline) {
  list(annotation_raster(relief_image(box, n), box[["xmin"]], box[["xmax"]], box[["ymin"]], box[["ymax"]], interpolate = TRUE),
       if (show_trails(box)) geom_sf(data = crop_to(trails_all, box), colour = PAL$trail, linewidth = 0.12, inherit.aes = FALSE),
       geom_sf(data = crop_to(park_outline, box), fill = NA, colour = outline, linewidth = linewidth, inherit.aes = FALSE),
       map_frame(box))
}

# a round number of miles, about a sixth of the map wide
scale_bar <- function(box) {
  width <- box[["xmax"]] - box[["xmin"]]
  miles <- c(0.25, 0.5, 1, 2, 5, 10, 20, 50)
  miles <- miles[which.min(abs(log(miles * MI / (width / 6))))]
  x <- box[["xmin"]] + 0.035 * width; y <- box[["ymin"]] + 0.03 * width
  list(x = x, xend = x + miles * MI, y = y, label = paste(miles, "mi"), gap = 0.02 * width)
}

# Peaks and towns for orientation; ft is blank for towns
PLACES <- read.csv(text = "name,lon,lat,ft
Mt Diablo,-121.9142,37.8816,3849
Mt Tamalpais,-122.5965,37.9235,2571
Mt Hamilton,-121.6419,37.3414,4265
Mission Peak,-121.8806,37.5126,2517
Vollmer Peak,-122.2208,37.8832,1905
Round Top,-122.1925,37.8494,1763
Wildcat Peak,-122.2655,37.9180,1250
Oakland,-122.2711,37.8044,
San Francisco,-122.4350,37.7600,
San Jose,-121.8863,37.3382,
Berkeley,-122.2830,37.8690,
Richmond,-122.3477,37.9358,
Orinda,-122.1797,37.8771,
Walnut Creek,-122.0652,37.9101,
Santa Rosa,-122.7141,38.4404,
Palo Alto,-122.1430,37.4419,
Fremont,-121.9886,37.5485,
Napa,-122.2869,38.2975,
Santa Cruz,-122.0308,36.9741,
Half Moon Bay,-122.4286,37.4636,
San Rafael,-122.5311,37.9735,
")
PLACES[c("x", "y")] <- sf_project(st_crs(crs_global), st_crs(crs_projected), PLACES[c("lon", "lat")])

# the names to print for figures_labels: "none", "peaks" or "all"
places_in <- function(box) {
  wide <- !show_trails(box)
  PLACES %>%
    filter(figures_labels != "none", figures_labels == "all" | !is.na(ft), is.na(ft) | !wide | ft > 2000,
           x > box[["xmin"]], x < box[["xmax"]], y > box[["ymin"]], y < box[["ymax"]]) %>%
    mutate(label = ifelse(is.na(ft), name, sprintf("\u25b2 %s %s ft", name, format(ft, big.mark = ",", trim = TRUE))))
}

map_labels <- function(box = EXT, size = 3) {
  bar <- scale_bar(box)
  list(annotate("segment", x = bar$x, xend = bar$xend, y = bar$y, yend = bar$y, colour = PAL$ink, linewidth = 0.8),
       annotate("text", x = (bar$x + bar$xend) / 2, y = bar$y + bar$gap, label = bar$label, colour = PAL$ink, size = size),
       geom_text(data = places_in(box), aes(x, y, label = label), colour = PAL$ink, size = size * 0.85, check_overlap = TRUE,
                 inherit.aes = FALSE))
}
