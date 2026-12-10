# =============================================================================
#  SURVEY MAP: where we landed on a day, or on several days
# =============================================================================
#
#  What this does
#    Draws a relief map of the landings you list, numbered in the order you
#    made them, with the ship's GPS track if you have one. Each day gets its
#    own color. Lines never cross land: anything that would is drawn round
#    by sea. Everything it needs is on the Fram drive, so it works with no
#    internet.
#
#  How to use it (every time)
#    1. Plug in Fram.
#    2. Open this file in RStudio.
#    3. Change the four things marked  >>> EDIT  below. Nothing else.
#    4. Press Ctrl + Shift + S (or click "Source" at the top right of this
#       file). Wait. The first map of a new area takes a few minutes while
#       the terrain is built; after that the same area is quick.
#    5. The map is saved as a PNG and a PDF in  Fram:\landfall\figures
#       and the folder opens by itself when it is done.
#
#  If it stops with an error, read the red message in the Console: it says
#  what is wrong (a misspelled site code, a date it cannot read, a file it
#  cannot find). The section "IF SOMETHING GOES WRONG" at the bottom covers
#  the usual cases.
# =============================================================================


# >>> EDIT 1: the landings ------------------------------------------------------
# One visit ID per landing, exactly as on the field sheets:
#   four-letter site code - month and day - AM or PM
#   "CUVE-1215-AM" means Cuverville Island, 15 December, morning.
# Put each one in quotes and separate them with commas.

VISITS <- c(
  "NEKO-1214-AM",
  "DANC-1214-PM",
  "CUVE-1215-AM",
  "NEKO-1215-PM"
)

# The season is the year the voyage STARTED in. December 2026 and
# January 2027 are both season 2026.
SEASON <- 2026


# >>> EDIT 2: which days to map -----------------------------------------------
# One day:        DAYS <- "2026-12-15"
# Several days:   DAYS <- c("2026-12-14", "2026-12-15")
# Every day in the list above:   DAYS <- NULL
# Dates are always written year-month-day.

DAYS <- NULL


# >>> EDIT 3: GPS track files (optional) -----------------------------------------
# Copy GPX files from the phone or GPS into  Fram:\landfall\tracks
# and type their names here. Leave it as  TRACKS <- c()  if you have none;
# the landings of each day are then joined by a dashed line by sea.
# Example:  TRACKS <- c("2026-12-14.gpx", "2026-12-15.gpx")

TRACKS <- c()


# >>> EDIT 4: places that have no site code (optional) -------------------------
# For a landing at a place that is not a MAPPPD site, add a line inside
# EXTRA like the example, with the date, a name, and the position in decimal
# degrees (west and south are NEGATIVE numbers), and an optional time.
# Leave EXTRA as it is if you do not need it.

EXTRA <- data.frame(
  date = character(0),   # e.g. "2026-12-16"
  name = character(0),   # e.g. "Zodiac cruise, Errera Channel"
  lon  = numeric(0),     # e.g. -62.60
  lat  = numeric(0),     # e.g. -64.71
  time = character(0)    # e.g. "PM", "AM" or "14:30"
)
# To add one place, replace the five lines above with, for example:
#   date = "2026-12-16", name = "Zodiac cruise, Errera Channel",
#   lon = -62.60, lat = -64.71, time = "PM"


# >>> EDIT 5: how sites are labelled (optional) ----------------------------------
# "code"  labels each site with its four-letter code, such as NEKO
# "name"  labels it with its full name, such as Neko Harbor
# "both"  labels it with both, such as NEKO, Neko Harbor
# A place with no code (EDIT 4) is always labelled with its name.

LABELS <- "code"


# =============================================================================
#  NOTHING BELOW THIS LINE NEEDS CHANGING
# =============================================================================

say <- function(...) cat("\n>>", ..., "\n")

# --- Find the Fram drive, whatever letter Windows gave it ---------------------
FRAM <- NULL
for (letter in LETTERS) {
  if (file.exists(paste0(letter, ":/landfall/survey_map.R"))) { FRAM <- paste0(letter, ":"); break }
}
if (is.null(FRAM)) stop("Cannot find the Fram drive. Is it plugged in?", call. = FALSE)
say("Using the Fram drive at", FRAM)

# --- Load the mapping package, installing it from Fram if it is missing -------
if (!requireNamespace("landfall", quietly = TRUE)) {
  say("Installing the landfall package from the drive (one time only) ...")
  tarball <- list.files(file.path(FRAM, "landfall/install"), "^landfall_.*\\.tar\\.gz$",
                        full.names = TRUE)
  install.packages(tail(sort(tarball), 1), repos = NULL, type = "source")
}
library(landfall)

# --- Point the package at the maps and elevation data on Fram ------------------
landfall_paths(
  reset     = TRUE,
  cache     = file.path(FRAM, "landfall/cache"),
  rema_dir  = file.path(FRAM, "Work/neptune_G/BRI-Antarctic-Drone-Processing/rema_32m_peninsula"),
  rema_1km  = file.path(FRAM, "Datasets/REMA_v2.0/1km/rema_mosaic_1km_v2.0_filled_cop30_dem.tif"),
  spatial   = file.path(FRAM, "Work/Antarctic_Program/spatial_data"),
  contours  = file.path(FRAM, "Work/Antarctic_Program/spatial_data/add_contours/add_contours_high_res_v7.3.gpkg"),
  output    = file.path(FRAM, "landfall/figures"),
  terra_tmp = file.path(FRAM, "landfall/tmp")
)

# --- Put the landings together ---------------------------------------------------
say("Reading the landings ...")
landings <- NULL
if (length(VISITS)) landings <- landings_from_visits(VISITS, season = SEASON)
if (nrow(EXTRA)) {
  extra <- EXTRA
  if (is.null(extra$time)) extra$time <- NA
  landings <- rbind(
    if (!is.null(landings)) data.frame(date = as.character(landings$date), site = landings$site,
                                       name = NA, lon = NA, lat = NA, time = landings$time),
    data.frame(date = extra$date, site = NA, name = extra$name, lon = extra$lon,
               lat = extra$lat, time = extra$time))
}

track_files <- NULL
if (length(TRACKS)) {
  track_files <- ifelse(file.exists(TRACKS), TRACKS, file.path(FRAM, "landfall/tracks", TRACKS))
  missing <- track_files[!file.exists(track_files)]
  if (length(missing)) stop("Cannot find these track files: ", paste(missing, collapse = ", "),
                            "\nPut them in ", file.path(FRAM, "landfall/tracks"), call. = FALSE)
}

# --- Draw the map ----------------------------------------------------------------
say("Drawing the map. The first map of a new area takes a few minutes ...")
# The map is drawn small with large type, so the names and the key can be
# read from the back of a room when the picture fills a slide.
p <- day_map(landings, dates = DAYS, tracks = track_files, labels = LABELS, overwrite = TRUE,
             width = 6.5, height = 6.5, dpi = 550, text_pt = 13)

say("Landings on this map, in order:")
L <- attr(p, "landings")
if (!is.null(L)) print(L[, c("n", "date", "time", "code", "name")], row.names = FALSE)
say("Done. The map is in", file.path(FRAM, "landfall/figures"))
shell.exec(normalizePath(file.path(FRAM, "landfall/figures")))


# =============================================================================
#  IF SOMETHING GOES WRONG
# =============================================================================
#
#  "No MAPPPD site has the code 'XXXX'"
#      The site code is misspelled. The message lists the nearest codes.
#      The Oceanites site guide lists every code.
#
#  "Not a visit ID of the form CODE-MMDD-AM"
#      A visit ID is typed wrongly. It must look exactly like "CUVE-1215-AM":
#      four letters, a dash, four digits for month and day, a dash, AM or PM.
#
#  "Nothing was recorded on ..."
#      None of the landings or track points falls on the DAYS you asked for.
#      Check the dates in DAYS, or set DAYS <- NULL to map every day.
#
#  "Cannot find these track files"
#      Copy the GPX file into Fram:\landfall\tracks and type its name exactly,
#      including ".gpx".
#
#  "... already exists"
#      Should not happen (this script replaces old maps of the same days),
#      but if it does, delete the old map from Fram:\landfall\figures.
#
#  "... is 3.1 km from the track on 14 December"
#      This is a warning, and the map is still made. A landing is far from
#      the GPS track of its own day, which usually means the visit ID has the
#      wrong date or site, or the wrong track file is listed. A ship that
#      anchored well off the site can also cause it.
#
#  The track is drawn on the wrong day
#      Track points are given dates in Ushuaia time (UTC minus 3). If the
#      ship keeps a different clock, it only matters for points near midnight.
#
#  The map is blurry or has no shading in one area
#      The detailed elevation tiles on Fram cover the cruise corridor of the
#      Antarctic Peninsula. Outside it the map falls back to a coarser 1 km
#      elevation model, which still works but looks softer.
# =============================================================================
