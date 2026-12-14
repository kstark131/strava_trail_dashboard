# ==============================================================================
# MINOR SECTIONS (sourced by app.R and export_offline.R)
# ==============================================================================
# Some unrun bits are not worth a trip: the end of a trail you turned round
# a few metres short of, a connector at a junction, a parking-lot loop. They
# stay on the map, in amber instead of red, and by default leave the totals,
# so the percentages track the parts of a park worth exploring.
#
# A piece of unrun trail is minor when a switched-on rule matches:
#   parking  the trail's name matches minor_name_pattern (parking lots,
#            staging areas, entrances)
#   short    its unrun stretch is shorter than minor_short_m. A stretch is a
#            chain of unrun pieces joined end to end across junctions, so a
#            20 m piece that leads into a long unrun trail is not "short".
#   spur     its stretch is shorter than minor_spur_m and runs into a dead end
#            (a segment end with no other trail within snap_m): a bench, a
#            restroom, a stub into a lot. Longer dead ends stay red.
# Your own edits win over the rules: in edit mode, "Tap to mark minor" saves
# action "minor" (always minor) or "major" (never minor) in exclusions.geojson.
#
# Parking pieces are set aside before stretches are built, so an unrun parking
# loop does not make the bit of trail next to it look long.

MINOR_RULES <- c("parking", "short", "spur")
MINOR_REASON <- c(parking = "parking or trailhead", short = "short leftover", spur = "short dead-end spur",
                  manual = "marked minor")
minor_rule_labels <- function(params) {
  c(parking = "Parking lots, staging areas, entrances",
    short   = sprintf("Short leftovers (under %d m)", as.integer(params$minor_short_m)),
    spur    = sprintf("Short dead-end spurs (under %d m)", as.integer(params$minor_spur_m)))
}

# Which ends of each segment are dead ends: no vertex of another segment
# within snap_m. Computed once from the whole layer (service roads included,
# so a trail that ends on a road is not a dead end).
segment_dead_ends <- function(trails_proj, snap_m = 15) {
  xy <- st_coordinates(trails_proj)
  first <- !duplicated(xy[, "L1"]); last <- !duplicated(xy[, "L1"], fromLast = TRUE)
  ends <- rbind(xy[first, 1:2, drop = FALSE], xy[last, 1:2, drop = FALSE])
  own  <- c(xy[first, "L1"], xy[last, "L1"])
  nn <- RANN::nn2(xy[, 1:2], ends, k = min(100, nrow(xy)), searchtype = "radius", radius = snap_m)
  other <- matrix(xy[pmax(nn$nn.idx, 1), "L1"], nrow = nrow(nn$nn.idx))
  dead <- rowSums(nn$nn.idx > 0 & other != own) == 0
  n <- nrow(trails_proj)
  data.frame(trail_id = trails_proj$trail_id, dead_start = dead[seq_len(n)], dead_end = dead[n + seq_len(n)])
}

# Minor unrun pieces. `pieces_proj`: coverage pieces in projected metres (from
# coverage_pieces_at(..., ll = FALSE)), with pid; only unrun pieces of trails
# in `scope_ids` are considered. `manual`: exclusions with any "minor" /
# "major" segment entries. Returns pid, trail_id, len_m and reason for each
# minor piece.
find_minor <- function(pieces_proj, trails_proj, dead, scope_ids, rules, params, manual = NULL, snap_m = 15) {
  none <- data.frame(pid = integer(), trail_id = integer(), len_m = numeric(), reason = character())
  p <- pieces_proj[!pieces_proj$covered & pieces_proj$trail_id %in% scope_ids, ]
  if (!nrow(p)) return(none)
  tr <- match(p$trail_id, trails_proj$trail_id)
  len <- (p$to - p$from) * trails_proj$length_m[tr]
  reason <- rep(NA_character_, nrow(p))

  if ("parking" %in% rules && nzchar(params$minor_name_pattern)) {
    hit <- grepl(params$minor_name_pattern, trails_proj$name[tr], ignore.case = TRUE, perl = TRUE)
    reason[hit] <- MINOR_REASON[["parking"]]
  }

  # stretches: pieces whose end lies within snap_m of any vertex of another piece
  rest <- which(is.na(reason))
  if (length(rest) && any(c("short", "spur") %in% rules)) {
    xy <- st_coordinates(st_geometry(p)[rest])
    vown <- rest[xy[, "L1"]]
    first <- !duplicated(xy[, "L1"]); last <- !duplicated(xy[, "L1"], fromLast = TRUE)
    ends <- rbind(xy[first, 1:2, drop = FALSE], xy[last, 1:2, drop = FALSE])
    eown <- c(rest, rest)
    nn <- RANN::nn2(xy[, 1:2], ends, k = min(50, nrow(xy)), searchtype = "radius", radius = snap_m)
    j <- nn$nn.idx; ok <- j > 0
    e <- cbind(rep(eown, ncol(j))[ok], vown[j[ok]])
    e <- e[e[, 1] != e[, 2], , drop = FALSE]
    g <- igraph::make_empty_graph(nrow(p), directed = FALSE)
    if (nrow(e)) g <- igraph::add_edges(g, t(e))
    comp <- igraph::components(g)$membership
    s_len <- tapply(len, comp, sum)[as.character(comp)]
    d <- dead[match(p$trail_id, dead$trail_id), ]
    at_dead <- (p$from <= 0 & d$dead_start) | (p$to >= 1 & d$dead_end)
    s_dead <- tapply(at_dead, comp, any)[as.character(comp)]
    in_rest <- seq_len(nrow(p)) %in% rest
    if ("short" %in% rules) reason[in_rest & is.na(reason) & s_len < params$minor_short_m] <- MINOR_REASON[["short"]]
    if ("spur" %in% rules)  reason[in_rest & is.na(reason) & s_dead & s_len < params$minor_spur_m] <- MINOR_REASON[["spur"]]
  }

  if (!is.null(manual) && nrow(manual)) {
    m <- manual[manual$kind == "segment" & manual$action %in% c("minor", "major"), ]
    uid <- trails_proj$uid[tr]
    reason[uid %in% m$uid[m$action == "minor"]] <- MINOR_REASON[["manual"]]
    reason[uid %in% m$uid[m$action == "major"]] <- NA
  }

  k <- !is.na(reason)
  data.frame(pid = p$pid[k], trail_id = p$trail_id[k], len_m = len[k], reason = reason[k])
}

# (trail_id, node_i) pairs inside minor pieces, for route suggestions to ignore
minor_nodes <- function(mn, pieces_proj, node_dist) {
  if (!nrow(mn)) return(character(0))
  pp <- pieces_proj[match(mn$pid, pieces_proj$pid), ]
  n <- node_dist$n_nodes[match(pp$trail_id, node_dist$trail_id)]
  unlist(lapply(seq_len(nrow(pp)), function(i) {
    a <- round(pp$from[i] * n[i]) + 1L; b <- round(pp$to[i] * n[i])
    if (b >= a) paste(pp$trail_id[i], a:b) else character(0)
  }))
}

# Flip "minor" on one segment, as toggle_segment() does for exclusions: a tap
# that undoes an earlier tap removes that entry.
toggle_minor <- function(manual, seg, minor_now) {
  mine <- manual$kind == "segment" & manual$uid %in% seg$uid & manual$action %in% c("minor", "major")
  if (any(mine)) return(manual[!mine, ])
  entry <- st_sf(kind = "segment", action = if (minor_now) "major" else "minor", uid = seg$uid,
                 reason = if (minor_now) "" else "Minor", name = seg$name, park = seg$park,
                 added = format(Sys.Date()), geometry = st_geometry(seg))
  rbind(manual, entry)
}
