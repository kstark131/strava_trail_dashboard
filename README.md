# Trail completion in R and Shiny

An R port of the trail dashboard, split into scripts you can change one at a time.

```
00_config.R                       paths, field names, matching parameters (no secrets)
01_download.R                     Strava auth, activity list, cached full-resolution streams
02a_fetch_osm.R                   optional: trails and parks from OpenStreetMap instead of your own layers
02_prepare_trails.R               trail and park layers -> segments, sample nodes, park assignment
03_match_runs_to_trails.R         nearest-run distance per node, miles run per park, app bundle
figures_common.R                  shared setup for 04, 05 and 06: area, period, tracks, completion by date
figures_basemap.R                 shaded relief, water, parks, place names and scale bar under the maps
04_static_figures.R               heatmap, grade and altitude maps, top-10 runs, two animations (optional)
05_year_in_review.R               year in review: trails filling in, completion by park, poster (optional)
06_all_runs.R                    every run in the Bay Area: heatmap, months, replay (optional)
90_export_json_for_html_dashboard.R  writes strava_Run.json for the Python/HTML version (optional)
app/app.R                         the Shiny dashboard
app/route_suggest.R               route suggestions (sourced by app.R)
app/exclusions.R                  exclusion rules and your saved edits (sourced by app.R)
app/exclusions.geojson            trails and areas you excluded by hand (created when you first save)
app/offline_export.R              KML / GPX files of unrun trails for an offline phone map (sourced by app.R)
app/minor.R                       finds minor unrun sections: parking bits, short leftovers, short spurs
export_offline.R                  writes those files for every park to exports/
deploy_connect_cloud.R            publishes the app to Posit Connect Cloud behind a login
run_all.R                         runs the pipeline (skipping unchanged steps) and starts the app
docs/HOSTING.md                   options and a roadmap for putting the app online
```

## Setup

1. Open `strava_trail_dashboard.Rproj` in RStudio so relative paths resolve.
2. Install packages:
   ```r
   install.packages(c("sf", "dplyr", "purrr", "stringr", "tidyverse", "rStrava", "httr",
                      "googlePolylines", "RANN", "igraph", "shiny", "bslib", "leaflet", "DT", "jsonlite"))
   ```
   `bslib` needs version 0.6 or later for `value_box(theme = ...)`.
3. Put the Strava credentials in `.Renviron` (`usethis::edit_r_environ()`), then restart R:
   ```
   STRAVA_APP_NAME=DataImporter
   STRAVA_CLIENT_ID=198319
   STRAVA_CLIENT_SECRET=...
   ```
4. The EBRPD layers in `EBRPD/` are used by default. To use other layers, set
   `path_trails` and `path_parks` in `00_config.R`; to use OpenStreetMap, see below.
5. `source("run_all.R")`, or run the scripts in order. `run_all.R` skips
   `02_prepare_trails.R` when the layers and config have not changed since it last ran.

## Excluding private and closed trails

Open "Exclusions" in the sidebar. Excluded trails leave every total, the table
and the CSV, and are drawn grey and dashed (with their own switch in the layer
control).

**Rules** use the trail layer's own data. Each has a switch, and the ones in
`exclude_rules_default` (`00_config.R`) start on. Miles are for the EBRPD layers,
service roads not counted:

| rule | what it matches | miles | on by default |
| --- | --- | --- | --- |
| Land not open to the public | segment lies only on park land with STATUS "Landbank" | 30 | yes |
| Notes say closed / golf course | name or NOTES match `rule_closed_pattern` | ~10 | yes |
| Notes say proposed / future trail | `rule_proposed_pattern` | ~10 | yes |
| Paved roads | TYPE_NEW in `rule_road_types` | 60 | no |
| Outside park boundaries | no park polygon contains the segment | 253 | no |

**Your own edits.** Choose a park and tick "Review and edit on the map".
Trails become thick and tappable (green run, red not run, grey excluded):

- Tap a trail to exclude it with the chosen reason; tap a grey one to bring it
  back, including ones a rule excluded. Tapping again undoes the tap.
- Choose "outline an area", tap points around private land or a golf course,
  then "Finish area": segments at least half inside are excluded.
- "Undo last" steps back; "Save" writes `app/exclusions.geojson`.

Segments are saved by the layer's own feature id (`trail_uid_field`, EBRPD's
GlobalID), so edits survive a fresh download of the trail layer. Commit the
file to keep it. Route suggestions never use trails excluded by hand, on closed
land, or marked closed or proposed; paved roads and trails outside parks stay
usable as connectors.

## Minor sections

Not every unrun bit is worth a trip: the last 20 m of a trail where you turned
round, a connector at a junction, a parking-lot loop. These are drawn **amber**
instead of red, and by default they leave the totals, so the percentages track
the parts of each park worth exploring. Open "Minor sections" in the sidebar to
switch each rule:

| rule | what counts as minor | setting in `00_config.R` |
| --- | --- | --- |
| Parking lots, staging areas, entrances | trail name matches the pattern | `minor_name_pattern` |
| Short leftovers | the unrun stretch is under 60 m | `minor_short_m` |
| Short dead-end spurs | the stretch is under 150 m and ends at a dead end | `minor_spur_m` |

A *stretch* is a chain of unrun pieces joined end to end across junctions, so a
tiny piece that leads into a long unrun trail stays red. A dead end is a segment
end with no other trail or road within 15 m; longer dead ends stay red, since
those are often the less-travelled parts. On the EBRPD layer the parking rule
covers about 30 miles; the other two depend on where you have run.

- "Count minor sections in the totals" puts them back in the percentages. With
  it off, the Completed box also shows the figure counting them.
- Route suggestions treat minor sections as run, so they don't detour for them.
- To overrule the rules, tick "Review and edit on the map" (Exclusions), choose
  "Tap a trail to mark it minor, or never minor", and tap: a red trail becomes
  minor, an amber one never minor; tapping again undoes it. These are saved in
  `app/exclusions.geojson` with your other edits.
- The offline export draws them as thinner amber lines named with the reason,
  e.g. "South Park Drive, 0.1 mi minor (short leftover)". Untick "Include minor
  sections" to leave them out, or hide individual lines in Organic Maps.

## Online with Posit Connect Cloud

`deploy_connect_cloud.R` publishes the app following Posit's
[command-line method](https://docs.posit.co/connect-cloud/how-to/r/shiny-r.html).
Posit is moving shinyapps.io into Connect Cloud (free shinyapps.io apps are
migrated automatically from January 2027), so this replaces the earlier
shinyapps.io script.

One-time setup (details at the top of the script):

```r
install.packages(c("rsconnect", "shinymanager"))
rsconnect::connectCloudUser()       # browser opens; authorize
```

and set `privacy_zones` in `00_config.R`: run tracks within `privacy_radius_m`
of those points are cut from the online copy. Then, after each refresh:

```r
source("run_all.R")                 # or just 01 and 03
source("deploy_connect_cloud.R")
```

After the first publish, add `APP_USER` and `APP_PASSWORD` under **Settings >
Variables** for the content on Connect Cloud and restart it. The password is
stored only there. On the free plan every app is public and listed on your
profile page, so the app's own login screen is what keeps it private; until the
password is set, the hosted app shows only a "login not configured" page.

The upload holds the app code, your exclusions and a trimmed copy of
`app_data.rds` (no run names or dates) written to `app/data/` (git-ignored; the
local app keeps reading `data/`). Your Strava secret and raw streams never leave
your machine. Exclusion edits made online last only until the app restarts, so
use Download there, put the file in `app/` and publish again. To use RStudio's
Publish button instead of `rsconnect`, set `deploy_upload <- FALSE`, run the
script to prepare the data, and include `data/app_data.rds` and
`exclusions.geojson` when publishing `app/app.R`.

## Using it on your phone

The hosted app needs signal. For parks without it, take the unrun trails with
you as a file: see [Offline on your phone](#offline-on-your-phone-organic-maps).

**The address.** Use the app's share link, not the `connect.posit.cloud/...`
page that opens after publishing (that is the management page, which asks you
to sign in to Posit). The share link is

    https://01a20636-0d10-e872-1352-f994248ec78b.share.connect.posit.cloud

or, after you set a custom name under Settings > URL on Connect Cloud,
`https://kylestark-<name>.share.connect.posit.cloud`. It is also on the Share
button of the content's card. If you delete the content and publish again it
gets a new id, so check the card.

**Signing in.** Opening the app needs only the app's own login (APP_USER /
APP_PASSWORD from Settings > Variables), not a Posit account. You will be asked
each time the page is opened fresh, so let your phone's password manager save
it. A Posit sign-in is needed only to publish or change settings.

**Make it feel like an app.** In Safari, Share > Add to Home Screen (Chrome on
Android: menu > Add to Home screen). It opens full screen from an icon. The app
sleeps when nobody is using it, so the first load can take several seconds.

**On a phone the layout changes:**

- The map fills the screen. The sidebar opens with the menu button (top left)
  and closes by itself after you choose a park, pick a trail in the table, or
  turn on "Review and edit on the map".
- A line at the top of the map shows the park and how much of it you've run.
- Tap a trail for its name and progress (hover labels don't work on touch screens).
- The ◎ button follows your GPS position: tap it once (allow location access
  when asked) and a blue dot with an accuracy circle tracks you as you move;
  the button turns blue while tracking. The map centres on you once, then
  leaves panning to you. Short GPS dropouts under trees don't stop it. Tap again
  to stop, since tracking uses battery. With "Suggest a route" on, the first
  fix also moves the route start to where you are. Location needs HTTPS, which
  the Connect Cloud link has; it won't work over plain http on your Wi-Fi.

## Offline on your phone (Organic Maps)

The hosted app needs signal; most parks don't have it. So export the trails you
haven't run as a file and open it in a map app that works offline. Google Maps
can't do this (My Maps layers aren't available offline) and Apple Maps can't
import files, so the recommended app is **Organic Maps**: free on iPhone and
Android, no account, no ads, maps stored on the phone, and it opens KML files
straight from Downloads, Mail or AirDrop.

**Focus parks.** `focus_parks` in `00_config.R` lists the parks you are working
on. When no single park is chosen in the app, the download panel shows a park
list with those already picked: remove one with its ×, type to add another, or
use the Focus parks / All parks / Clear links. The file is named after the
choice (`Focus_parks_not_run_<date>.kml`) and has one line per trail; with
every park picked it has one line per park, as before. `export_offline.R`
writes a file per focus park plus one with all of them, and the figures default
to the same parks. Re-run `03_match_runs_to_trails.R` after changing the list so
the app picks it up.

**Once:** install Organic Maps, open it while you have signal, zoom to the East
Bay and tap Download when it offers the map for that region (or find it under
Settings/Menu > Download maps). Maps are stored by region and work fully offline.

**Before a run, with signal:**

1. In the app, choose the park, open **Offline map for your phone** and tap
   **Download unrun trails** (KML). It contains exactly what the map shows as
   not run: same match distance, service-road setting and exclusions; partly run
   trails contribute only their unrun parts.
2. Open the file and pick Organic Maps (iPhone: Files > Downloads, tap the file,
   Share > Organic Maps; Android: tap the download, open with Organic Maps).
3. It appears as a list named "*Park*: not run yet (*date*)" with one red line
   per trail, named with the distance left, e.g. "Wildcat Gorge Trail, 0.8 mi to run".

**In the park:** no signal needed. Tap the location arrow for the blue dot;
tap a red line for its name. The base map is OpenStreetMap, which shows the
park's trails, so you can see how to link the red ones up.

**After new runs,** export again and delete the old list in Organic Maps
(Bookmarks and Tracks > the list > Delete), or each import adds another list.

Options in the panel:

- *GPX* instead of KML, for OsmAnd, CalTopo, Gaia GPS or a watch. Colours are
  kept for Organic Maps and OsmAnd; other apps use their own.
- *Include minor sections*: on by default, as thinner amber lines (see
  [Minor sections](#minor-sections)); untick to leave them out.
- *Also include trails already run*: adds them as thinner green lines.
- With "All parks" chosen you get one line per park instead of per trail.
- A suggested route (Route suggestion panel) downloads as GPX or KML; the KML
  shows in Organic Maps next to the unrun trails, in purple with a start point.

On a computer, `source("export_offline.R")` writes one KML per park, plus one for
all parks, to `exports/` using the defaults in `00_config.R`
(`default_match_m`, service roads off, `exclude_rules_default`,
`minor_rules_default` and your saved exclusions). AirDrop or email the ones you want to your phone.

Other apps that read these files and work offline, if you outgrow Organic Maps:
OsmAnd (free version limits map downloads), CalTopo (offline topo maps need the
Mobile plan, about $20 a year) and Gaia GPS (offline maps need a subscription).

## Route suggestions

Open "Route suggestion" in the sidebar, choose a park and tick "Suggest a route
through unrun trail" (it is off by default). Set the target length with the
slider; "Loop back to the start" is on by default, and off gives a one-way route.

The route starts where most of your runs in that park began. Click the map to
start somewhere else. The sidebar lists the trails in order, with how much of
each is new, and "GPX" downloads the route for a watch or phone app.

How it works (`app/route_suggest.R`): the park's trails become a graph whose
vertices are the same 10 m sample nodes used for matching, so partly run
trails are split exactly where your coverage stops. Trail ends within
`route_snap_m` (15 m) of another trail are joined, because GIS layers rarely
share exact end points. From the start, the route repeatedly takes the unrun
stretch with the most new distance per metre walked, as long as it can still
get back within the target length. It is a quick heuristic, not an optimum,
and it only knows what the trail layer knows: check closures and one-way or
bike-only rules before you go. It respects the match distance and the
service-road setting, and runs in well under a second for the largest EBRPD parks.

## Trails from OpenStreetMap

Set `trail_source <- "osm"` in `00_config.R` and set `osm_bbox` to a box
around the parks you run in. `02a_fetch_osm.R` downloads named parks, nature
reserves and protected areas in that box, and the paths, footways, tracks,
bridleways and steps inside them, then writes GeoJSON files that
`02_prepare_trails.R` reads as usual. Roads, sidewalks, crossings, private
land and parks under `osm_min_park_acres` are left out.

To keep the load on the shared Overpass servers small, the box is capped at
`osm_max_area_km2` (250 km2), split into tiles, requested one at a time with a
pause, and cached in `data/osm/cache/` for `osm_cache_days`. Re-running uses
the cache. `osm_park_pattern` narrows the request to parks whose name matches,
e.g. `"Tilden|Wildcat"`. The projection switches to the box's UTM zone
automatically, so OSM works outside the Bay Area too. OSM trail names and park
boundaries are less consistent than an agency layer, and many paths have no
name ("Unnamed trail"). The app credits OpenStreetMap when this source is used.

## Figures and the year in review, December 2026

`04_static_figures.R`, `05_year_in_review.R` and `06_all_runs.R` are optional and read what 03
writes, so run them after `03_match_runs_to_trails.R`. All use
`figures_common.R`, and everything you set is in the FIGURES section of
`00_config.R`:

| setting | what it does |
| --- | --- |
| `figures_parks` | park names from `parks.rds`; defaults to `focus_parks`, empty = all parks. A misspelt name stops with suggestions |
| `figures_title` | "" = "Focus parks", the park names, or "All parks" |
| `figures_basemap` | `"relief"` (default): shaded hills, water, parks, trails, place names, scale bar. `"plain"`: white with the parks and trails only |
| `all_runs_area` | for 06: runs that start inside this box count. `"bay"` (default), `"inner"`, `"east_bay"`, or your own box |
| `figures_year` | the year to show; `NA` = everything downloaded |
| `figures_zoom_to_runs` | `FALSE` (default) frames the maps on the parks, as the city boundary did; `TRUE` on where you ran |
| `figures_animations`, `figures_anim_format` | turn animations off; GIF (default) or MP4 |
| `figures_size_px` | animation width in pixels (800) |
| `figures_3d` | rayshader figures (needs rayshader 1.0 or newer and elevatr). Rendered without an OpenGL window, so it works on macOS Tahoe, where rgl can't open one |

The maps in 04 and 05 are framed on the chosen parks and show **every run in
that frame**, in a park or not; trail completion still counts only those parks'
trails. That includes streets near home, so set `privacy_zones` before you
share any figure.

The relief is made from public elevation tiles (Terrain Tiles on AWS, no key),
downloaded once to `data/terrain/`; it needs `install.packages("terra")`.
Without terra or a connection the maps are drawn plain.

The figures keep the look of the original Berkeley script: white page,
`theme_void()`, Strava orange, short titles, GIFs at 20 fps. The outline of
the chosen parks, merged into one shape, stands where the city boundary was.
Maps are saved at the original 10 x 10 in (top-10 grids 12 x 6 in) at 300 dpi.
Animations keep gganimate's original canvas (480 px at 72 dpi) and are drawn
at `figures_size_px`, so they look the same but sharper. GIFs use gifski, as before
(`install.packages("gifski")`); without it they fall back to magick, which is slower. `privacy_zones` (its own PRIVACY section) drops
GPS points near home from every figure.

**04** writes the original set:

| file | title / look |
| --- | --- |
| `map_1_heatmap.png` | "<parks> Activity Density": every run on the map, thin orange lines |
| `map_2_grade.jpg` | "The Pain Map: Gradient Analysis": cyan-white-red, grades past ±20% left out |
| `map_3_altitude.png` | "Elevation Profile: <parks>": turbo colours, in feet |
| `map_4_top10_longest.png` | the 10 longest runs, "#1: 25.9 mi", each filling its panel |
| `map_5_top10_climbs.png` | "The Sufferfest: Top 10 Climbs", dark red |
| `anim_elapsed.gif` | every run from a common start, "Elapsed: N mins" |
| `anim_proportional.gif` | every run finishing together, purple, "Progress: N%" |
| `anim_time_of_day.gif` | every run at the time of day it happened, as if the whole year were one day |
| `anim_sequential.gif` | every run in date order, 100 s apart, 800 px at 15 fps |
| `<parks>_3d_density.png`, `<parks>_3d_climbs.png` | with `figures_3d`: run-count hexes, and terrain cut to the parks with the 10 biggest climbs |

Grade and altitude use only full-resolution streams; the top 10 use Strava's
own distance and climb, among the runs on the map. `anim_sequential` is
drawn frame by frame, since `transition_reveal()` draws straight lines across
the map when given a year of runs.

**05** writes, in the same style:

- `yir_trails_filling`: the trail network filling in day by day. New trail
  shows dark red for two weeks, then orange; trail run before the period is
  dark grey and trail not run yet white. Runs off the trails are faint orange.
- `yir_completion_by_park.png` and `yir_completion_race`: share of each park's
  trails run through the period, for the parks where you ran the most new trail.
- `yir_new_vs_repeat.png`: miles by month, split into new trail and the rest.
- `yir_heatmap_by_month`: the heatmap building month by month, the current
  month in dark red.
- `yir_parks.png`: one tile per park, with the share run and what changed.
- `yir_calendar.png`: every day of the year (or the last 365 days with
  `figures_year <- NA`), coloured by miles, with circles on days you ran new trail.
- `yir_poster.png`: the totals on one page, sized for a phone.

**06** covers every run that starts inside `all_runs_area`:

- `all_1_heatmap.png`: all of them on one map.
- `all_2_by_month.png`: one small map per month, with runs and miles.
- `all_replay`: the year run by run. The current run is dark red, then joins
  the orange ones; the title keeps the date, runs and miles so far.
- `all_elapsed`: every run from a common start.
- `all_time_of_day`: every run at the local time it happened, as if the whole
  year were one day. Dots are runs in progress; the strip below counts how many
  were out at each time.
- `all_by_month`: the heatmap building month by month.

The box only decides what is too far away; the map then closes in on the runs
that counted. 06 prints the runs it left out and the run that sets each edge of
the map, so if one distant run makes the rest tiny, tighten the box.

Completion uses your exclusions and leaves minor sections out, the same as
the app's defaults. Expect a few minutes per animation; with
`figures_animations <- FALSE` the stills take seconds. Files are uploaded to
Google Drive when `upload_to_gdrive` is TRUE.

## Map colours, November 2026

"Trail colours" now defaults to **Run / not run**: every trail is cut where your
coverage stops, the parts you have run are drawn in muted green, and the parts
you have not are drawn on top in red, in both the overview and a single park.
There is no "partly run" colour in this mode. The old three-way view is still
there as **By trail: completed, partly run, not run**, which colours each whole
named trail by its share run. The cutting is done in the app without `lwgeom`
(which is no longer needed) and is cached per match distance, so the first draw
at a new distance takes about a second and later ones are instant.

## Look and layout, October 2026

Warmer page and sidebar colours, the park name next to the title, a progress
bar in the "Completed" box, and a bar behind each percentage in the table.
Map options and route suggestions are folded into an accordion so the stats
and table stay near the top. The CSS is one short block (`CSS`) near the top
of `app/app.R`.

## Putting it online

Not implemented yet. `docs/HOSTING.md` compares the options (Tailscale,
Cloudflare Tunnel + Access, Posit Connect Cloud, a small VPS)
and lays out a phased plan, starting with a privacy zone around home.

## Changes, October 2026

**Map: plain trails view.** The sidebar has a "Trail colours" choice. "Plain trails" draws every trail in one colour (service roads grey and dashed) with no run or completion data, so you can look at the trail network on its own. "Show my run tracks" is a separate checkbox, off by default. The layer control (top right) also has on/off toggles for trails and park boundaries.

**Map: more basemaps.** Esri topo, Light (Carto Positron), Satellite (Esri imagery), USGS topo, USGS imagery with topo, OpenTopoMap, OpenStreetMap, shaded relief and Dark. None needs an API key. Edit the `BASEMAPS` list near the top of `app/app.R` to add, remove or reorder them; the first one is the default.

**Track resolution.** Three things were simplifying the tracks:

1. `rStrava::get_activity_streams()` always requests `resolution = "high"` with `series_type = "distance"`, which asks Strava to resample the stream rather than return the raw recording. `01_download.R` now calls the streams endpoint directly with no resolution parameter, which returns every point.
2. The old download cached an empty file whenever the rStrava result did not have `lat`/`lng` columns, and those activities silently fell back to the summary polyline. Now only a definite "no GPS" answer is cached; errors are retried on the next run.
3. The app's run layer was simplified by 3 m and leaflet smoothed it further on screen. It is now 1 m (`run_display_simplify_m` in `00_config.R`) with less on-screen smoothing, and run tracks draw above the trails so you can see how they line up.

The stream cache moved to `data/streams_full/`, so the next run of `01_download.R` downloads every activity again at full resolution. At Strava's default read limit that is a few hours for 650 activities; leave it running, or use the bulk GPX export (below) for the backfill. Delete the old `data/streams/` folder afterwards.

`01_download.R` now prints a resolution report: activities per source and the median spacing between points. Full-resolution running tracks are 1 to 5 m apart. `03_match_runs_to_trails.R` prints the same spacing and how many activities use summary polylines.

**Date filter fix.** `filter_start_date <- 2025-11-15` without quotes is the number 1999, which R turned into a date in 1975, so the filter did nothing. It is now quoted, and the download stops with a message if a date is not quoted.

Even at full resolution, a track will usually sit a few metres off the mapped trail: phone and watch GPS is typically accurate to 3 to 10 m, worse under tree cover and in canyons, and the EBRPD centrelines have their own error. That is what the match distance slider is for.

## What changed in the download (earlier)

- Trail matching uses the `latlng` stream, not `map.summary_polyline`. Streams have a point about every second at 6 decimals. The summary polyline is a simplified line.
- Streams are cached one file per activity. Re-running fetches only new activities.
- Strava returns HTTP 429 when the 15-minute limit is reached. The script waits and continues.
- Activities with no stream (treadmill, manual) fall back to the summary polyline and are tagged `source = "summary"`.
- Alternative for the initial backfill: request your archive from Strava (Settings, My Account, Download or Delete Your Account) and drop the GPX files in `gpx/`. `01_download.R` reads them at full device resolution with no API calls. FIT files need converting first.

## How the matching works

Each trail segment is sampled every 10 m (`nodes`). Each run is turned into a line, split at GPS gaps over 200 m, densified to a point every 5 m, and indexed with a KD-tree (`RANN::nn2`). Every node stores the distance to the nearest run point. The app applies the match-distance slider to those stored distances, so changing the threshold is instant and needs no rebuild. A named trail (same name inside the same park) is completed when 90% or more of its length is within the threshold.

The default is 30 m (`default_match_m`), which forgives GPS drift under trees and offsets in the trail centrelines. 15 m is stricter and suits full-resolution streams in open country.

## The app, and where to start changing it

`app/app.R` is one file. The flow is:

```
inputs (park, thr, svc, view, q)
  -> scope()      trails in scope (park and service-road filter)
  -> cov()        coverage fraction per segment at the current threshold
  -> groups()     one row per named trail
  -> park_rows()  one row per park
  -> value boxes, table, map

inputs (park, thr, svc, route, route_mi, route_loop, map click)
  -> route()      suggested route (route_suggest.R), drawn in the "route" layer
```

Every output reads from one of those reactives, so a new filter only has to be added to `scope()` to reach everything. The map is drawn by `draw_trails()`, which takes the colour mode and works on both the first render and later updates. Suggested next changes:

1. Add a date range input. `node_dist` is precomputed against all runs, so the app would need to recompute it for the selected runs: save `run_xy` and `run_pts$activity_id` from `03_match_runs_to_trails.R` into `app_data`, then call `RANN::nn2()` inside a reactive.
2. Add a "Trails to finish" tab: `groups()` filtered to 50 to 89% complete, sorted by remaining miles.
   (Route suggestions now cover the map side of this.)
3. Colour the overview map by percent instead of three classes (`leaflet::colorNumeric`).
4. Replace the value boxes with `plotly` charts of completion over time.

## Outputs in `data/`

| file | written by | contents |
| --- | --- | --- |
| activities.rds | 01 | one row per activity, distance in km and miles |
| streams_full/*.rds | 01 | API cache, one file per activity |
| streams.rds | 01 | one row per GPS point: activity_id, lat, lng, time (s), distance (km), altitude, grade_smooth, source |
| osm/trails.geojson, osm/parks.geojson | 02a | OSM trails and parks (trail_source = "osm"); osm/cache/ holds the raw tile responses |
| app/exclusions.geojson | app | your saved exclusions (in `app/`, not `data/`, so it is committed and deployed) |
| trails.rds | 02 | sf LINESTRING per segment, UTM 10N metres, with uid, park, name, type, access, surface, notes, length_m, is_service, in_closed_land |
| nodes.rds | 02 | sf POINT per sample node: trail_id, node_i, n_nodes |
| parks.rds | 02 | sf polygon per park, unioned by name |
| node_dist.rds | 03 | trail_id, node_i, dist_m |
| node_first_run.rds | 03 | trail_id, node_i, first_date, first_activity: the first day a run came within `default_match_m` of each node |
| park_runs.rds | 03 | miles run and run count inside each park |
| app_data.rds | 03 | everything the app loads |
