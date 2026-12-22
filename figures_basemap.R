# ==============================================================================
# THE BASEMAP UNDER THE FIGURES (sourced by figures_common.R)
# ==============================================================================
# map_base(box) returns ggplot layers: shaded relief, water, parks, trails, the
# outline of the chosen parks and the frame. map_labels(box) returns the place
# names, peaks and scale bar, to add after the runs so they stay readable.
#
# Elevation is the public Terrain Tiles set on AWS (no key), downloaded once to
# data/terrain/. Sources: https://github.com/tilezen/joerd/blob/master/docs/attribution.md
# The bay and ocean are the cells at or below sea level; reservoirs are large
# areas that are exactly flat. The shading is one picture placed under the plot,
# so it doesn't use up ggplot's fill or colour scales and draws fast in animations.

basemap_on <- figures_basemap == "relief"
if (!figures_basemap %in% c("relief", "plain")) stop('figures_basemap must be "relief" or "plain"')
if (basemap_on && !requireNamespace("terra", quietly = TRUE)) {
  message('install.packages("terra") for the relief basemap; drawing plain maps for now')
  basemap_on <- FALSE
}

# Bay Area names for orientation: lon, lat, and feet for peaks. The most useful come
# first; a name is skipped when it would print over an earlier one.
PLACES <- read.csv(text = "name,lon,lat,ft
Oakland,-122.2711,37.8044,
San Francisco,-122.4350,37.7600,
San Jose,-121.8863,37.3382,
Berkeley,-122.2830,37.8690,
Mt Diablo,-121.9142,37.8816,3849
Mt Tamalpais,-122.5965,37.9235,2571
Vollmer Peak,-122.2208,37.8832,1905
Round Top,-122.1925,37.8494,1763
Wildcat Peak,-122.2655,37.9180,1250
Richmond,-122.3477,37.9358,
Orinda,-122.1797,37.8771,
Moraga,-122.1297,37.8349,
Walnut Creek,-122.0652,37.9101,
Santa Rosa,-122.7141,38.4404,
Palo Alto,-122.1430,37.4419,
Fremont,-121.9886,37.5485,
Napa,-122.2869,38.2975,
Santa Cruz,-122.0308,36.9741,
Half Moon Bay,-122.4286,37.4636,
Livermore,-121.7680,37.6819,
Point Reyes Station,-122.8069,38.0691,
San Rafael,-122.5311,37.9735,
Hayward,-122.0808,37.6688,
San Mateo,-122.3255,37.5630,
Vallejo,-122.2566,38.1041,
Concord,-122.0311,37.9780,
El Cerrito,-122.3017,37.9161,
Alameda,-122.2416,37.7652,
Lafayette,-122.1180,37.8858,
Mt Hamilton,-121.6419,37.3414,4265
Mission Peak,-121.8806,37.5126,2517
Montara Mountain,-122.4775,37.5630,1898
", stringsAsFactors = FALSE)

# ------------------------------------------------------------------------------
# ELEVATION
# ------------------------------------------------------------------------------
# elevation on a grid of about n x n cells over `box` (projected metres)
get_dem <- function(box, n = 1400) {
  dir_t <- file.path(dir_data, "terrain"); dir.create(dir_t, showWarnings = FALSE, recursive = TRUE)
  ll <- st_bbox(st_transform(st_segmentize(st_as_sfc(st_bbox(box, crs = st_crs(crs_projected))), 5000), crs_global))
  res <- (box[["xmax"]] - box[["xmin"]]) / n
  z <- ceiling(log2(40075017 * cos(mean(ll[c(2, 4)]) * pi / 180) / (512 * res)))
  z <- min(13, max(6, z))
  tx <- function(l) floor((l + 180) / 360 * 2^z)
  ty <- function(l) floor((1 - asinh(tan(l * pi / 180)) / pi) / 2 * 2^z)
  g <- expand.grid(x = tx(ll[["xmin"]]):tx(ll[["xmax"]]), y = ty(ll[["ymax"]]):ty(ll[["ymin"]]))
  if (nrow(g) > 150) stop("the map area is too big for the relief basemap (", nrow(g), " tiles)")
  f <- file.path(dir_t, sprintf("%d_%d_%d.tif", z, g$x, g$y))
  need <- which(!file.exists(f))
  if (length(need)) message("  downloading ", length(need), " elevation tiles to data/terrain/")
  for (i in need) {                                    # to a .part file first, so a broken download is never kept
    part <- paste0(f[i], ".part")
    if (download.file(sprintf("https://s3.amazonaws.com/elevation-tiles-prod/geotiff/%d/%d/%d.tif", z, g$x[i], g$y[i]),
                      part, mode = "wb", quiet = TRUE) != 0) stop("download failed")
    file.rename(part, f[i])
  }
  r <- if (length(f) > 1) do.call(terra::merge, lapply(f, terra::rast)) else terra::rast(f)
  tmpl <- terra::rast(xmin = box[["xmin"]], xmax = box[["xmax"]], ymin = box[["ymin"]], ymax = box[["ymax"]],
                      resolution = res, crs = st_crs(crs_projected)$wkt)
  terra::project(r, tmpl, method = "bilinear")
}

# ------------------------------------------------------------------------------
# SHADED PICTURE
# ------------------------------------------------------------------------------
relief_cache <- new.env()
relief_image <- function(box, px) {
  key <- paste(round(box), px, collapse = "_")
  if (!is.null(relief_cache[[key]])) return(relief_cache[[key]])
  dem <- get_dem(box, px)
  res <- terra::res(dem)[1]
  # water: at or below sea level, or a big flat area (a reservoir). Small patches are dropped.
  big <- function(m, km2) { p <- terra::patches(m, directions = 4, zeroAsNA = TRUE); fr <- terra::freq(p)
    p <- terra::classify(p, cbind(fr$value, as.numeric(fr$count * res^2 >= km2 * 1e6)))
    terra::subst(p, NA, 0) }
  flat <- terra::focal(dem, 3, "max", na.rm = TRUE) - terra::focal(dem, 3, "min", na.rm = TRUE) < 0.05
  lake <- terra::focal(big(flat & dem > 15, 0.12), 3, "max", na.rm = TRUE)      # grow back the edge the test takes off
  water <- as.matrix(big(dem <= 0, 0.3), wide = TRUE) %in% 1 | as.matrix(lake, wide = TRUE) %in% 1
  # light from several sides, mostly the north-west, so no slope is lost in shadow
  dem_s <- terra::focal(terra::clamp(dem, 0), 3, "mean", na.rm = TRUE)
  boost <- if (res > 40) 3.5 else 2                    # wider maps need more relief to read as hills
  slope <- terra::terrain(dem_s * boost, "slope", unit = "radians"); aspect <- terra::terrain(dem_s, "aspect", unit = "radians")
  aspect[is.nan(aspect)] <- 0
  sh <- 0
  for (l in list(c(315, 0.55), c(270, 0.15), c(0, 0.15), c(225, 0.15)))
    sh <- sh + l[2] * terra::shade(slope, aspect, angle = 45, direction = l[1])
  s <- as.matrix(sh, wide = TRUE); s[is.na(s)] <- sin(pi / 4)
  k <- pmin(pmax(1 + 0.55 * (s - sin(pi / 4)), 0.5), 1.07)                      # 1 = flat ground
  # colour by height: near white in the flats to warm grey-brown on the summits
  h <- as.matrix(dem, wide = TRUE); h[is.na(h)] <- 0
  ramp <- colorRamp(c("#f6f5f1", "#efeadf", "#e4dac8", "#d8cab4"))(pmin(pmax(h, 0) / max(quantile(h[!water], 0.995), 100), 1))
  parks <- terra::rasterize(terra::vect(st_union(st_geometry(parks_all))), dem, background = 0)
  pk <- as.vector(as.matrix(parks, wide = TRUE)) == 1
  ramp[pk, ] <- ramp[pk, ] %*% diag(c(0.915, 0.985, 0.885))                     # a light green for parks
  rgb_m <- ramp * as.vector(k)
  rgb_m[water, ] <- rep(c(205, 221, 232), each = sum(water))
  relief_cache[[key]] <- array(pmin(rgb_m, 255) / 255, c(nrow(h), ncol(h), 3))
}

# ------------------------------------------------------------------------------
# LAYERS
# ------------------------------------------------------------------------------
# names that fit in the box, best first, none printed over another
places_in <- function(box, size) {
  xy <- st_coordinates(st_transform(st_as_sf(PLACES, coords = c("lon", "lat"), crs = crs_global), crs_projected))
  w <- box[["xmax"]] - box[["xmin"]]
  p <- PLACES %>% mutate(x = xy[, 1], y = xy[, 2], peak = !is.na(ft),
                         label = ifelse(peak, sprintf("%s\n%s ft", name, format(ft, big.mark = ",", trim = TRUE)), name),
                         half = nchar(name) * 0.0065 * size / 3 * w, y0 = y + ifelse(peak, 0.022 * w, 0)) %>%
    filter(!peak | w < 40000 | ft > 2000,               # only the big peaks on wide maps
           x - half > box[["xmin"]], x + half < box[["xmax"]], y > box[["ymin"]] + 0.09 * w, y0 < box[["ymax"]] - 0.04 * w)
  keep <- integer(0)
  for (i in seq_len(nrow(p)))
    if (!any(abs(p$x[i] - p$x[keep]) < p$half[i] + p$half[keep] & abs(p$y0[i] - p$y0[keep]) < 0.045 * w)) keep <- c(keep, i)
  p[keep, ]
}
# text with a pale edge, readable over lines and hills
halo_text <- function(d, size, colour, w, ...) {
  a <- seq(0, 2 * pi, length.out = 9)[-9]
  e <- bind_rows(lapply(a, function(t) mutate(d, x = x + cos(t) * 0.0016 * w, y = y + sin(t) * 0.0016 * w)))
  txt <- function(data, col) geom_text(data = data, aes(x, y, label = label), colour = col, size = size, lineheight = 0.85,
                                       inherit.aes = FALSE, ...)
  list(txt(e, "#fbfaf7"), txt(d, colour))
}
scale_bar <- function(box, size) {
  w <- box[["xmax"]] - box[["xmin"]]
  mi <- c(0.25, 0.5, 1, 2, 5, 10, 20, 50); mi <- mi[which.min(abs(log(mi * MI / (0.17 * w))))]
  x0 <- box[["xmin"]] + 0.035 * w; y0 <- box[["ymin"]] + 0.03 * w
  list(annotate("segment", x = x0, xend = x0 + mi * MI, y = y0, yend = y0, linewidth = 0.9, colour = "gray15"),
       halo_text(data.frame(x = x0 + mi * MI / 2, y = y0 + 0.02 * w, label = paste(mi, if (mi == 1) "mile" else "miles")), size, "gray15", w))
}

# geom_sf() resets the frame, so add this again after any geom_sf() layer
map_frame <- function(box = EXT)
  coord_sf(crs = crs_projected, xlim = box[c(1, 3)], ylim = box[c(2, 4)], expand = FALSE, datum = NA)

# Everything under the runs. dim < 1 darkens the relief (the grade map's white
# lines need it); trails adds the trail network as thin lines (only worth it on
# maps under about 40 km wide).
map_base <- function(box = EXT, px = 1500, dim = 1, trails = TRUE, outline_colour = "gray25", linewidth = 0.4) {
  w <- box[["xmax"]] - box[["xmin"]]
  shape <- clip_to(st_sf(geometry = area), box)
  img <- if (basemap_on) tryCatch(relief_image(box, px), error = function(e) {
    message("  no relief basemap (", conditionMessage(e), "); drawing plain maps"); basemap_on <<- FALSE; NULL })
  under <- if (is.null(img)) geom_sf(data = shape, fill = if (dim < 1) "grey90" else PAL$area, colour = NA, inherit.aes = FALSE) else
    annotation_raster(as.raster(img * dim), box[["xmin"]], box[["xmax"]], box[["ymin"]], box[["ymax"]], interpolate = TRUE)
  c(list(under),
    if (trails && w < 40000) list(geom_sf(data = clip_to(select(trails_all, trail_id), box), colour = "gray55", linewidth = 0.12, inherit.aes = FALSE)),
    list(geom_sf(data = shape, fill = NA, colour = outline_colour, linewidth = linewidth, inherit.aes = FALSE)),
    list(map_frame(box)))
}

map_labels <- function(box = EXT, text_size = 3, places = TRUE) {
  w <- box[["xmax"]] - box[["xmin"]]
  c(if (places && basemap_on) {
      p <- places_in(box, text_size); pk <- p[p$peak, ]; ct <- p[!p$peak, ]
      c(if (nrow(pk)) c(list(geom_point(data = pk, aes(x, y), shape = 17, size = 1.3, colour = "gray15", inherit.aes = FALSE)),
                        halo_text(mutate(pk, y = y + 0.012 * w), text_size * 0.8, "gray15", w, vjust = 0, fontface = "italic")),
        if (nrow(ct)) halo_text(ct, text_size, "gray20", w))
    },
    scale_bar(box, text_size))
}
