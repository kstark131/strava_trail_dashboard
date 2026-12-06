# ==============================================================================
# OFFLINE MAP EXPORT (sourced by app.R and export_offline.R)
# ==============================================================================
# Writes the trails you have not run as a KML or GPX file for a phone map app
# that works without signal. Organic Maps (free, iPhone and Android) is the one
# the README walks through; the same files open in OsmAnd, CalTopo, Gaia GPS
# and Google Earth.
#
# What goes in the file matches the map in the app: the same match distance,
# service-road setting and exclusions, and partly run trails contribute only
# their unrun parts. Lines are grouped so the app's track list stays short:
#   one park:   one line per named trail ("Wildcat Gorge Trail, 0.8 mi to run")
#   all parks:  one line per park
# Each line is a MultiGeometry (KML) or a track with several segments (GPX),
# simplified to about 2 m, which keeps a whole park well under 1 MB.
#
# Also here because the export needs them outside the app: line_substring()
# and coverage_pieces_at(), the run / unrun pieces the app draws.

MI_M <- 1609.344
OFFLINE_COL <- list(todo = "#c4463b", done = "#1c8a5a", route = "#6a2c91")

# Part of a projected LINESTRING between fractions `from` and `to` of its length.
line_substring <- function(l, from, to) {
  p <- unclass(l)[, 1:2, drop = FALSE]
  s <- c(0, cumsum(sqrt(rowSums(diff(p)^2)))); s <- s / s[length(s)]
  ends <- cbind(approx(s, p[, 1], c(from, to), ties = list("ordered", mean))$y,
                approx(s, p[, 2], c(from, to), ties = list("ordered", mean))$y)
  st_linestring(rbind(ends[1, ], p[s > from & s < to, , drop = FALSE], ends[2, ]))
}

# Run and unrun pieces of every trail at match distance `thr` (lat/lon). Node i
# covers the bin [(i-1)/n, i/n] of the line, so runs of covered nodes become
# [from, to]. Segments that are all run or all unrun keep their geometry; only
# mixed ones are cut.
coverage_pieces_at <- function(node_dist, trails_proj, thr) {
  nd  <- node_dist[order(node_dist$trail_id, node_dist$node_i), ]
  cov <- nd$dist_m <= thr
  brk <- c(TRUE, diff(nd$trail_id) != 0 | diff(cov) != 0)       # first node of each run
  last <- c(which(brk)[-1] - 1L, nrow(nd))                        # last node of each run
  iv <- data.frame(trail_id = nd$trail_id[brk], covered = cov[brk],
                   from = (nd$node_i[brk] - 1) / nd$n_nodes[brk], to = nd$node_i[last] / nd$n_nodes[brk])
  g <- st_geometry(trails_proj)[match(iv$trail_id, trails_proj$trail_id)]
  geoms <- unclass(g)
  for (i in which(iv$from > 0 | iv$to < 1)) geoms[[i]] <- line_substring(g[[i]], iv$from[i], iv$to[i])
  st_transform(st_sf(iv, geometry = st_sfc(geoms, crs = st_crs(trails_proj))), 4326)
}

# Lines for the file. `pieces`: coverage pieces (lat/lon) already limited to
# the trails in scope; `trails`: trail attributes (trail_id, name, park);
# `crs_m`: a projected CRS for merging and simplifying. Returns an sf with one
# row per park (or per park and trail name when by_trail), split into unrun
# and, if include_run, run lines.
offline_lines <- function(pieces, trails, crs_m, by_trail = TRUE, include_run = FALSE, simplify_m = 2) {
  if (!include_run) pieces <- pieces[!pieces$covered, ]
  if (!nrow(pieces)) return(NULL)
  info <- st_drop_geometry(trails)[, c("trail_id", "name", "park")]
  p <- merge(pieces, info, by = "trail_id")
  p$name[is.na(p$name) | !nzchar(p$name)] <- "Unnamed trail"
  p$len_m <- as.numeric(st_length(st_transform(p, crs_m)))
  p$label <- if (by_trail) p$name else p$park

  key <- paste(p$park, p$label, p$covered, sep = "\r")
  out <- lapply(split(seq_len(nrow(p)), key), function(i) {
    g <- st_transform(st_geometry(p)[i], crs_m)           # p is lat/lon
    g <- st_line_merge(st_cast(st_union(g), "MULTILINESTRING"))   # join pieces that touch
    g <- st_simplify(g, dTolerance = simplify_m)
    st_sf(park = p$park[i[1]], label = p$label[i[1]], covered = p$covered[i[1]],
          len_m = sum(p$len_m[i]), geometry = st_transform(g, 4326))
  })
  out <- do.call(rbind, out)
  out[order(out$park, out$covered, -out$len_m), ]
}

xml_esc <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE); gsub('"', "&quot;", x, fixed = TRUE)
}
# "#c4463b" -> KML's aabbggrr
kml_colour <- function(hex, alpha = "ff") {
  h <- sub("^#", "", hex); paste0(alpha, substr(h, 5, 6), substr(h, 3, 4), substr(h, 1, 2))
}
# LINESTRING / MULTILINESTRING -> list of lon/lat matrices
line_parts <- function(g) {
  if (inherits(g, "LINESTRING")) return(list(unclass(g)[, 1:2, drop = FALSE]))
  if (inherits(g, "MULTILINESTRING")) return(lapply(unclass(g), function(m) m[, 1:2, drop = FALSE]))
  if (inherits(g, "GEOMETRYCOLLECTION")) return(unlist(lapply(g, line_parts), recursive = FALSE))
  list()
}
line_title <- function(lines) {
  sprintf("%s, %.1f mi %s", lines$label, lines$len_m / MI_M, ifelse(lines$covered, "run", "to run"))
}

# KML: one Placemark per line, styled inline (Organic Maps, Google Earth,
# CalTopo and Gaia all read inline styles). The document name becomes the
# list name in Organic Maps.
write_offline_kml <- function(lines, doc_name, description, file) {
  pm <- vapply(seq_len(nrow(lines)), function(k) {
    parts <- line_parts(st_geometry(lines)[[k]])
    ls <- vapply(parts, function(m) paste0("<LineString><tessellate>1</tessellate><coordinates>",
                                           paste(sprintf("%.6f,%.6f", m[, 1], m[, 2]), collapse = " "),
                                           "</coordinates></LineString>"), "")
    col <- if (lines$covered[k]) OFFLINE_COL$done else OFFLINE_COL$todo
    paste0("<Placemark><name>", xml_esc(line_title(lines[k, ])), "</name>",
           "<description>", xml_esc(lines$park[k]), "</description>",
           "<Style><LineStyle><color>", kml_colour(col), "</color><width>", if (lines$covered[k]) 3 else 5,
           "</width></LineStyle></Style>",
           "<MultiGeometry>", paste(ls, collapse = ""), "</MultiGeometry></Placemark>")
  }, "")
  writeLines(c('<?xml version="1.0" encoding="UTF-8"?>',
               '<kml xmlns="http://www.opengis.net/kml/2.2"><Document>',
               paste0("<name>", xml_esc(doc_name), "</name>"),
               paste0("<description>", xml_esc(description), "</description>"),
               pm, "</Document></kml>"), file, useBytes = TRUE)
}

# GPX: one track per line, one segment per piece. Colour goes in OsmAnd's
# extension, which Organic Maps reads too; other apps use their own colours.
write_offline_gpx <- function(lines, doc_name, description, file) {
  trk <- vapply(seq_len(nrow(lines)), function(k) {
    parts <- line_parts(st_geometry(lines)[[k]])
    col <- if (lines$covered[k]) OFFLINE_COL$done else OFFLINE_COL$todo
    segs <- vapply(parts, function(m) paste0("<trkseg>", paste(sprintf('<trkpt lat="%.6f" lon="%.6f"/>', m[, 2], m[, 1]), collapse = ""),
                                             "</trkseg>"), "")
    paste0("<trk><name>", xml_esc(line_title(lines[k, ])), "</name><desc>", xml_esc(lines$park[k]), "</desc>",
           "<extensions><osmand:color>", col, "</osmand:color></extensions>",
           paste(segs, collapse = ""), "</trk>")
  }, "")
  writeLines(c('<?xml version="1.0" encoding="UTF-8"?>',
               paste0('<gpx version="1.1" creator="strava_trail_dashboard" xmlns="http://www.topografix.com/GPX/1/1"',
                      ' xmlns:osmand="https://osmand.net">'),
               paste0("<metadata><name>", xml_esc(doc_name), "</name><desc>", xml_esc(description), "</desc></metadata>"),
               trk, "</gpx>"), file, useBytes = TRUE)
}

# A suggested route as KML (the GPX version is write_gpx() in route_suggest.R),
# with a start point, so it can sit next to the unrun trails in Organic Maps.
write_route_kml <- function(lonlat, name, file) {
  coords <- paste(sprintf("%.6f,%.6f", lonlat[, 1], lonlat[, 2]), collapse = " ")
  writeLines(c('<?xml version="1.0" encoding="UTF-8"?>',
               '<kml xmlns="http://www.opengis.net/kml/2.2"><Document>',
               paste0("<name>", xml_esc(name), "</name>"),
               paste0("<Placemark><name>", xml_esc(name), "</name><Style><LineStyle><color>",
                      kml_colour(OFFLINE_COL$route), "</color><width>5</width></LineStyle></Style>",
                      "<LineString><tessellate>1</tessellate><coordinates>", coords, "</coordinates></LineString></Placemark>"),
               sprintf("<Placemark><name>Start: %s</name><Point><coordinates>%.6f,%.6f</coordinates></Point></Placemark>",
                       xml_esc(name), lonlat[1, 1], lonlat[1, 2]),
               "</Document></kml>"), file, useBytes = TRUE)
}

# File name and list title for an export
offline_names <- function(park, ext, date = Sys.Date()) {
  stem <- if (nzchar(park)) gsub("^_|_$", "", gsub("[^A-Za-z0-9]+", "_", park)) else "All_parks"
  list(file = sprintf("%s_not_run_%s.%s", stem, format(date), ext),
       title = sprintf("%s: not run yet (%s)", if (nzchar(park)) park else "All parks", format(date, "%d %b %Y")))
}

# Everything above in one call: writes `file` and returns a one-line summary.
export_offline <- function(file, format = c("kml", "gpx"), pieces, trails, crs_m, park = "", thr = 30,
                           include_run = FALSE, date = Sys.Date()) {
  format <- match.arg(format)
  lines <- offline_lines(pieces, trails, crs_m, by_trail = nzchar(park), include_run = include_run)
  nm <- offline_names(park, format, date)
  todo_mi <- if (is.null(lines)) 0 else sum(lines$len_m[!lines$covered]) / MI_M
  desc <- sprintf("%.1f mi not run yet, as of %s (match distance %d m). From strava_trail_dashboard.",
                  todo_mi, format(date), as.integer(thr))
  if (is.null(lines)) lines <- st_sf(park = character(), label = character(), covered = logical(),
                                     len_m = numeric(), geometry = st_sfc(crs = 4326))
  if (format == "kml") write_offline_kml(lines, nm$title, desc, file) else write_offline_gpx(lines, nm$title, desc, file)
  desc
}
