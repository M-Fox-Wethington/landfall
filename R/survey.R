# --- Survey days ---------------------------------------------------------------
# A survey map shows where a party went on one day or on several: the landings
# numbered in the order they were made and the ship's track from a GPS log, on
# the same relief as the site maps. The window is fitted to what was visited
# rather than centered on one site.

# One color per day, in the order the days fall. Every one carries white
# numbers, so the light colors of the palette are left out.
DAY_PALETTE <- c(COLORS$orange, COLORS$print_blue, COLORS$red, COLORS$olive,
                 COLORS$teak, COLORS$navy, COLORS$brown, COLORS$slate)

# The ship's time zone on a Peninsula voyage out of Ushuaia. A track's points
# are assigned to days by the local date in this zone.
SURVEY_TZ <- "America/Argentina/Ushuaia"

#' Landings from field-sheet visit IDs
#'
#' The voyage field sheets give every landing a visit ID made of the site
#' code, the month and day, and AM or PM, such as `CUVE-1215-AM`. This turns a
#' vector of them into a landings table for [day_map()].
#'
#' @param visit_id Visit IDs of the form `CODE-MMDD-AM` or `CODE-MMDD-PM`. The
#'   code is a four-letter MAPPPD site code.
#' @param season The season the visits fall in, named by the year in which it
#'   begins, as [season_of()] names it. A visit from July to December takes
#'   that year and one from January to June the next.
#' @return A data frame with `visit_id`, `site`, `date` and `time`.
#' @examples
#' landings_from_visits(c("CUVE-1215-AM", "DANC-1215-PM", "PETE-0103-AM"), season = 2026)
#' @export
landings_from_visits <- function(visit_id, season) {
  rx <- "^([A-Z]{4})-([0-9]{2})([0-9]{2})-(AM|PM)$"
  v <- toupper(trimws(visit_id))
  bad <- v[!grepl(rx, v)]
  if (length(bad)) {
    stop("Not a visit ID of the form CODE-MMDD-AM: ", paste(bad, collapse = ", "),
         call. = FALSE)
  }
  m <- regmatches(v, regexec(rx, v))
  part <- function(k) vapply(m, `[`, "", k)
  mon <- as.integer(part(3))
  year <- ifelse(mon >= 7, season, season + 1L)
  date <- as.Date(sprintf("%04d-%02d-%s", year, mon, part(4)), optional = TRUE)
  if (anyNA(date)) {
    stop("Not a real date: ", paste(v[is.na(date)], collapse = ", "), call. = FALSE)
  }
  data.frame(visit_id = v, site = part(2), date = date, time = part(5),
             stringsAsFactors = FALSE)
}

# Minutes after midnight for ordering landings within a day. AM and PM are
# placed at 09:00 and 15:00, which orders them against each other and against
# a clock time given for another landing the same day.
time_minutes <- function(time) {
  t <- toupper(trimws(as.character(time)))
  out <- rep(NA_real_, length(t))
  out[t %in% "AM"] <- 9 * 60
  out[t %in% "PM"] <- 15 * 60
  hm <- grepl("^[0-9]{1,2}:[0-9]{2}", t)
  out[hm] <- as.numeric(sub(":.*", "", t[hm])) * 60 +
    as.numeric(substr(sub("^[0-9]{1,2}:", "", t[hm]), 1, 2))
  out
}

#' Put a landings table in order and number it
#'
#' Each row is one landing. A row gives either `site`, a four-letter MAPPPD
#' code whose name and position are looked up in MAPPPD, or `name`, `lon` and
#' `lat` for a place that is not a MAPPPD site. A `name` given beside a `site`
#' replaces MAPPPD's name on the map.
#'
#' Landings are numbered by date, then by `time` within a day, then in the
#' order of the rows. `time` may be a clock time such as `"14:30"`, or `"AM"`
#' or `"PM"`, which order as 09:00 and 15:00. A landing with no time comes
#' after the timed landings of its day.
#'
#' @param x A data frame with a `date` column and either `site`, or `name`,
#'   `lon` and `lat`, and optionally `time` and `visit_id`. The output of
#'   [landings_from_visits()] is one.
#' @return A data frame with `n`, `date`, `time`, `name`, `code` (the MAPPPD
#'   code, or `NA`), `lon`, `lat` and `visit_id`, one row per landing in the
#'   order they were made.
#' @export
as_landings <- function(x) {
  if (is.null(x)) return(NULL)
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  n <- nrow(x)
  if (!n) return(NULL)
  if (is.null(x$date)) stop("A landings table needs a date column.", call. = FALSE)
  date <- as.Date(x$date, optional = TRUE)
  if (anyNA(date)) {
    stop("These rows have no date that can be read: ", paste(which(is.na(date)), collapse = ", "),
         ". Dates are written as 2026-12-15.", call. = FALSE)
  }
  col <- function(nm, as = as.character) if (is.null(x[[nm]])) rep(NA, n) else as(x[[nm]])
  site <- toupper(trimws(col("site")))
  site[!is.na(site) & !nzchar(site)] <- NA
  name <- col("name"); lon <- col("lon", as.numeric); lat <- col("lat", as.numeric)
  code <- rep(NA_character_, n)
  for (i in seq_len(n)) {
    if (!is.na(site[i])) {
      s <- site_lookup(site[i])
      code[i] <- s$mapppd_id
      if (is.na(name[i]) || !nzchar(name[i])) name[i] <- s$name
      if (is.na(lon[i]) || is.na(lat[i])) { lon[i] <- s$lon; lat[i] <- s$lat }
    } else if (is.na(name[i]) || is.na(lon[i]) || is.na(lat[i])) {
      stop(sprintf(paste("Row %d has no MAPPPD site code and is missing a name, lon or lat.",
                         "Give either site, or name, lon and lat."), i), call. = FALSE)
    }
  }
  bad <- which(lat > -50 | lat < -90 | lon < -180 | lon > 180)
  if (length(bad)) {
    stop("These rows are not in the Antarctic: ", paste(bad, collapse = ", "),
         ". Longitude is east positive and latitude south negative.", call. = FALSE)
  }
  time <- col("time")
  mins <- time_minutes(time)
  o <- order(date, ifelse(is.na(mins), Inf, mins), seq_len(n))
  out <- data.frame(n = seq_len(n), date = date[o], time = time[o], name = name[o],
                    code = code[o], lon = lon[o], lat = lat[o], visit_id = col("visit_id")[o],
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

#' Read a GPS track
#'
#' Reads the track points of a GPX file, as a phone or a handheld GPS writes
#' it, or a CSV file with longitude, latitude and an optional time. Each point
#' is given the local date of its time in `tz`, which is how [day_map()]
#' assigns a track to days.
#'
#' A GPX file's track points are read, or its route points when it has no
#' track. Its waypoints are not, because they are places marked and not a path
#' travelled. A CSV file needs columns named `lon` or `longitude` and `lat` or
#' `latitude`, and may have `time`. A time written without a zone, such as
#' `2026-12-15 14:30:00`, is read as UTC, which is what GPS loggers record.
#'
#' @param path One or more file paths.
#' @param tz Time zone the dates are taken in.
#' @return An sf object of points with `file`, `segment`, `time` (POSIXct,
#'   UTC) and `date`, in the order they were recorded.
#' @export
read_track <- function(path, tz = SURVEY_TZ) {
  one <- function(f) {
    if (!file.exists(f)) stop("No file at ", f, call. = FALSE)
    ext <- tolower(tools::file_ext(f))
    if (ext == "gpx") {
      layers <- sf::st_layers(f)$name
      pts <- NULL
      for (l in intersect(c("track_points", "route_points"), layers)) {
        z <- sf::st_read(f, layer = l, quiet = TRUE)
        if (nrow(z)) { pts <- z; break }
      }
      if (is.null(pts)) stop("No track or route points in ", f, call. = FALSE)
      xy <- sf::st_coordinates(pts)
      seg <- if (!is.null(pts$track_seg_id)) paste(pts$track_fid, pts$track_seg_id) else
        if (!is.null(pts$route_fid)) as.character(pts$route_fid) else "1"
      time <- if (is.null(pts$time)) rep(NA, nrow(pts)) else pts$time
      d <- data.frame(lon = xy[, 1], lat = xy[, 2], seg = seg)
      d$time <- as.POSIXct(time, tz = "UTC")
    } else if (ext == "csv") {
      raw <- utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE)
      names(raw) <- tolower(trimws(names(raw)))
      pick <- function(opts) { k <- intersect(opts, names(raw)); if (length(k)) raw[[k[1]]] else NULL }
      lon <- pick(c("lon", "longitude", "long")); lat <- pick(c("lat", "latitude"))
      if (is.null(lon) || is.null(lat)) {
        stop(f, " needs columns lon and lat (or longitude and latitude).", call. = FALSE)
      }
      tm <- pick(c("time", "timestamp", "datetime"))
      d <- data.frame(lon = as.numeric(lon), lat = as.numeric(lat), seg = "1")
      d$time <- if (is.null(tm)) as.POSIXct(rep(NA_real_, nrow(d)), tz = "UTC") else
        as.POSIXct(sub("Z$", "", tm), tz = "UTC",
                   tryFormats = c("%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d %H:%M:%OS",
                                  "%Y-%m-%dT%H:%M", "%Y-%m-%d %H:%M"))
    } else {
      stop("A track is a .gpx or a .csv file: ", f, call. = FALSE)
    }
    d <- d[is.finite(d$lon) & is.finite(d$lat), ]
    d$file <- basename(f)
    d$segment <- paste(basename(f), d$seg)
    d
  }
  d <- do.call(rbind, lapply(path, one))
  d$time <- as.POSIXct(as.numeric(d$time), origin = "1970-01-01", tz = "UTC")
  d$date <- as.Date(format(d$time, "%Y-%m-%d", tz = tz))
  d <- d[order(d$segment, d$time), c("file", "segment", "time", "date", "lon", "lat")]
  rownames(d) <- NULL
  structure(sf::st_as_sf(d, coords = c("lon", "lat"), crs = 4326), tz = tz)
}

# A track's points as lines in the window's projection, one line per stretch
# of recording. A line is broken at a new file or segment, at a change of
# local date, and wherever more than `gap_min` minutes pass between two
# points, so a logger switched off overnight does not draw a straight line
# across the land between where it stopped and where it started again.
track_lines <- function(pts, crs, gap_min = 30) {
  if (is.null(pts) || !nrow(pts)) return(NULL)
  xy <- sf::st_coordinates(sf::st_transform(pts, crs))
  n <- nrow(pts)
  same <- function(a) c(FALSE, a[-1] == a[-n] | (is.na(a[-1]) & is.na(a[-n])))
  dt <- c(NA, diff(as.numeric(pts$time))) / 60
  joined <- same(pts$segment) & same(as.character(pts$date)) &
    (is.na(dt) | dt <= gap_min)
  piece <- cumsum(!joined)
  idx <- split(seq_len(n), piece)
  idx <- idx[lengths(idx) >= 2]
  if (!length(idx)) return(NULL)
  geom <- lapply(idx, function(i) sf::st_linestring(xy[i, 1:2, drop = FALSE]))
  sf::st_sf(date = pts$date[vapply(idx, `[`, 1L, 1L)],
            geometry = sf::st_sfc(geom, crs = crs))
}

# --- Routes by sea ---------------------------------------------------------------
# A line between two points may cross land: a GPS log that records sparsely cuts
# across a headland between two fixes, and a route drawn from one landing to
# the next knows nothing of the coast at all. Any such stretch is drawn instead
# along the shortest path through the water, found on a grid of the window, and
# then straightened wherever a straight line stays in the water.

# The window as a grid of land and water. Ice shelves count as land, and a
# cell the coastline touches at all counts as land. `land` is what a track is
# tested against, and `block` is the land grown by `clearance_m`, which is
# what a route is drawn round, so a redrawn line stands visibly off the shore.
sea_grid <- function(window, coast, cells_across = 600, clearance_m = NULL) {
  res <- max(20, ceiling(diff(window$xlim) / cells_across))
  tmpl <- terra::rast(xmin = window$xlim[1] - window$pad_m, xmax = window$xlim[2] + window$pad_m,
                      ymin = window$ylim[1] - window$pad_m, ymax = window$ylim[2] + window$pad_m,
                      resolution = res, crs = window$crs$wkt)
  geom <- c(sf::st_geometry(coast$land), sf::st_geometry(coast$shelves))
  # The high-resolution mainland polygon carries millions of vertices, and
  # rasterizing it as it is took 15 seconds on a 30 km window. Simplified to a
  # quarter of a cell first it takes two, and changed 428 of 722,500 cells in
  # that test, all of them inside the clearance below.
  land <- if (length(geom)) {
    v <- terra::vect(sf::st_as_sf(sf::st_simplify(geom, dTolerance = res / 4)))
    terra::values(terra::rasterize(v, tmpl, touches = TRUE, background = 0), mat = FALSE)
  } else rep(0, terra::ncell(tmpl))
  land[is.na(land)] <- 0
  e <- as.vector(terra::ext(tmpl))
  nr <- terra::nrow(tmpl); nc <- terra::ncol(tmpl)
  land <- matrix(land == 1, nrow = nr, byrow = TRUE)
  # The clearance is about a twentieth of an inch on a 12 inch map, so the
  # line sits clear of the coastline drawn beside it.
  if (is.null(clearance_m)) clearance_m <- diff(window$xlim) / 250
  k <- ceiling(clearance_m / res)
  block <- land
  if (k > 0) {
    for (dr in -k:k) for (dc in -k:k) {
      if (dr^2 + dc^2 > k^2 || (dr == 0 && dc == 0)) next
      rs <- max(1, 1 - dr):min(nr, nr - dr); cs <- max(1, 1 - dc):min(nc, nc - dc)
      block[rs, cs] <- block[rs, cs] | land[rs + dr, cs + dc]
    }
  }
  list(land = land, block = block, res = res, xmin = e[["xmin"]], ymax = e[["ymax"]],
       nr = nr, nc = nc)
}

# Row and column of the cells under points, NA outside the grid.
grid_cell <- function(g, x, y) {
  col <- floor((x - g$xmin) / g$res) + 1
  row <- floor((g$ymax - y) / g$res) + 1
  out <- row < 1 | row > g$nr | col < 1 | col > g$nc
  row[out] <- NA; col[out] <- NA
  cbind(row = row, col = col)
}

is_land <- function(g, x, y, layer = "land") {
  rc <- grid_cell(g, x, y)
  ok <- !is.na(rc[, 1])
  out <- rep(FALSE, length(x))
  out[ok] <- g[[layer]][rc[ok, , drop = FALSE]]
  out
}

# How many meters of a straight line from a to b lie over land, or over the
# land grown by the clearance when `layer` is "block".
land_along <- function(g, a, b, layer = "land") {
  d <- sqrt(sum((b - a)^2))
  n <- max(2, ceiling(d / (g$res / 2)) + 1)
  t <- seq(0, 1, length.out = n)
  sum(is_land(g, a[1] + t * (b[1] - a[1]), a[2] + t * (b[2] - a[2]), layer)) * d / (n - 1)
}

# The shortest path through the water from near a to near b, as a matrix of
# cell centers, or NULL when the water around them does not join. The search
# is made first on the part of the grid around the two points and then, if
# the way round is longer than that, on the whole window.
shortest_by_sea <- function(g, a, b) {
  d <- sqrt(sum((b - a)^2))
  for (pad in c(max(3000, 0.6 * d), Inf)) {
    rc <- grid_cell(g, c(min(a[1], b[1]) - pad, max(a[1], b[1]) + pad),
                    c(max(a[2], b[2]) + pad, min(a[2], b[2]) - pad))
    rows <- if (is.finite(pad)) seq(max(1, rc[1, 1], na.rm = TRUE), min(g$nr, rc[2, 1], na.rm = TRUE))
            else seq_len(g$nr)
    cols <- if (is.finite(pad)) seq(max(1, rc[1, 2], na.rm = TRUE), min(g$nc, rc[2, 2], na.rm = TRUE))
            else seq_len(g$nc)
    water <- !g$block[rows, cols, drop = FALSE]
    nr <- nrow(water); nc <- ncol(water)
    if (!any(water)) next
    id <- matrix(seq_len(nr * nc), nr, nc, byrow = TRUE)
    wr <- row(water)[water]; wc <- col(water)[water]
    cx <- function(c) g$xmin + (cols[c] - 0.5) * g$res
    cy <- function(r) g$ymax - (rows[r] - 0.5) * g$res
    nearest <- function(p) {
      k <- which.min((cx(wc) - p[1])^2 + (cy(wr) - p[2])^2)
      id[wr[k], wc[k]]
    }
    pairs <- function(dr, dc) {
      rs <- max(1, 1 - dr):min(nr, nr - dr); cs <- max(1, 1 - dc):min(nc, nc - dc)
      if (!length(rs) || !length(cs) || min(rs) > max(rs) || min(cs) > max(cs)) return(NULL)
      ok <- water[rs, cs, drop = FALSE] & water[rs + dr, cs + dc, drop = FALSE]
      cbind(id[rs, cs, drop = FALSE][ok], id[rs + dr, cs + dc, drop = FALSE][ok])
    }
    steps <- list(c(0, 1), c(1, 0), c(1, 1), c(1, -1))
    E <- lapply(steps, function(s) pairs(s[1], s[2]))
    wt <- unlist(Map(function(e, s) rep(g$res * sqrt(sum(s^2)), NROW(e)), E, steps))
    E <- do.call(rbind, E)
    if (is.null(E) || !nrow(E)) next
    gr <- igraph::make_graph(as.vector(t(E)), n = nr * nc, directed = FALSE)
    from <- nearest(a); to <- nearest(b)
    path <- suppressWarnings(igraph::shortest_paths(gr, from, to, weights = wt,
                                                    output = "vpath")$vpath[[1]])
    path <- as.integer(path)
    if (!length(path)) next
    r <- (path - 1) %/% nc + 1; c <- (path - 1) %% nc + 1
    return(cbind(cx(c), cy(r)))
  }
  NULL
}

# Straighten a path of cell centers: from each vertex, jump to the furthest one
# still reachable in a straight line over water.
pull_straight <- function(g, P) {
  n <- nrow(P)
  if (n <= 2) return(P)
  clear <- function(i, j) land_along(g, P[i, ], P[j, ], "block") == 0
  keep <- 1; i <- 1
  while (i < n) {
    k <- 1
    while (i + 2 * k <= n && clear(i, i + 2 * k)) k <- 2 * k
    lo <- i + k; hi <- min(n, i + 2 * k)
    while (hi > lo + 1) {
      mid <- (lo + hi) %/% 2
      if (clear(i, mid)) lo <- mid else hi <- mid
    }
    j <- if (hi > lo && clear(i, hi)) hi else lo
    keep <- c(keep, j); i <- j
  }
  P[keep, , drop = FALSE]
}

# A polyline with every stretch that crosses more than `tol` meters of land
# replaced by a path by sea. Returns the new coordinates and how many
# stretches were rerouted. An end of a rerouted stretch that sits on land,
# such as a landing site, is left off, so the line ends at the water's edge.
route_by_sea <- function(g, xy, tol) {
  out <- xy[1, , drop = FALSE]
  if (tol == 0 && is_land(g, xy[1, 1], xy[1, 2], "block")) out <- out[0, , drop = FALSE]
  moved <- 0L
  for (i in seq_len(nrow(xy) - 1)) {
    a <- xy[i, ]; b <- xy[i + 1, ]
    if (land_along(g, a, b) > tol) {
      path <- shortest_by_sea(g, a, b)
      if (!is.null(path)) {
        moved <- moved + 1L
        out <- rbind(out, pull_straight(g, path))
        if (!is_land(g, b[1], b[2], "block")) out <- rbind(out, b)
        next
      }
    }
    out <- rbind(out, b)
  }
  list(xy = unname(out), moved = moved)
}

#' The map window around a set of landings and tracks
#'
#' A square frame that holds every landing and every track point with room
#' around them, in a polar stereographic projection turned to the middle of
#' what was visited.
#'
#' @param lon,lat Longitudes and latitudes of everything the window must hold.
#' @param name Name the window's center point carries in titles.
#' @param code Short code used in the relief cache's file name.
#' @param margin_km The least room left around the outermost point, in
#'   kilometers. A wide window leaves more, an eighth of its half-width.
#' @param min_radius_km The smallest half-width, in kilometers, so a single
#'   landing still gets its surroundings.
#' @param lon_0 Central meridian, or `NULL` for the middle of `lon`.
#' @return A [site_window()].
#' @export
survey_window <- function(lon, lat, name = "Survey", code = "SURV", margin_km = 3,
                          min_radius_km = 4, lon_0 = NULL) {
  stopifnot(length(lon) == length(lat), length(lon) >= 1)
  if (is.null(lon_0)) lon_0 <- mean(range(lon))
  crs <- stere_crs(lon_0)
  xy <- sf::st_coordinates(sf::st_transform(
    sf::st_as_sf(data.frame(lon = lon, lat = lat), coords = c("lon", "lat"), crs = 4326), crs))
  half <- max(diff(range(xy[, 1])), diff(range(xy[, 2]))) / 2 / 1000
  r <- max(min_radius_km, ceiling(half + max(margin_km, half / 8)))
  ctr <- sf::st_coordinates(sf::st_transform(
    sf::st_sfc(sf::st_point(c(mean(range(xy[, 1])), mean(range(xy[, 2])))), crs = crs), 4326))
  site <- site_point(name, lon = ctr[1, 1], lat = ctr[1, 2], code = code)
  site_window(site, r, lon_0 = lon_0)
}

# The landings that lie further than `far_km` from the track of their own day,
# with the distance, or NULL when every landing on a tracked day is near it. A
# ship anchors or drifts off a landing site, so the default allows two
# kilometers before a landing is reported. A day with no track is not checked.
far_from_track <- function(Ld, lines, crs, far_km = 2) {
  if (is.null(Ld) || is.null(lines) || !nrow(Ld)) return(NULL)
  pts <- sf::st_transform(sf::st_as_sf(Ld, coords = c("lon", "lat"), crs = 4326), crs)
  km <- rep(NA_real_, nrow(Ld))
  for (i in seq_len(nrow(Ld))) {
    day <- lines[!is.na(lines$date) & lines$date == Ld$date[i], ]
    if (nrow(day)) km[i] <- min(as.numeric(sf::st_distance(pts[i, ], day))) / 1000
  }
  bad <- !is.na(km) & km > far_km
  if (!any(bad)) return(NULL)
  out <- Ld[bad, c("n", "date", "code", "name")]
  out$km <- km[bad]
  out
}

# A site's label: its MAPPPD code, its name, or both. A place with no code
# takes its name whichever is asked for.
site_label <- function(code, name, labels = "code") {
  has <- !is.na(code) & nzchar(code)
  out <- as.character(name)
  if (labels == "code") out[has] <- code[has]
  if (labels == "both") out[has] <- paste0(code[has], ", ", name[has])
  out
}

# "15 December 2026", or "14 to 16 December 2026" across days of one month.
fmt_date_span <- function(dates) {
  a <- min(dates); b <- max(dates)
  if (a == b) return(fmt_date(a))
  if (format(a, "%Y-%m") == format(b, "%Y-%m")) {
    return(sprintf("%d to %s", as.integer(format(a, "%d")), fmt_date(b)))
  }
  paste(fmt_date(a), "to", fmt_date(b))
}

# Landing numbers as they are read: "4", "1 and 3", "1 to 3", "1, 3 and 6".
fmt_numbers <- function(n) {
  n <- sort(unique(n))
  if (length(n) == 1) return(as.character(n))
  if (length(n) > 2 && all(diff(n) == 1)) return(sprintf("%d to %d", n[1], n[length(n)]))
  paste(paste(head(n, -1), collapse = ", "), "and", tail(n, 1))
}

#' Figure: where the survey went on a day or on several
#'
#' A relief map of the landings of the given days, numbered in the order they
#' were made, with the ship's track when a GPS log is given and the other
#' MAPPPD sites in the window marked. Each day takes its own color, and a map
#' of more than one day carries a key in its bottom right corner saying which
#' landings each day holds. Two landings at one place share a marker, which
#' carries both numbers.
#'
#' No line is drawn across land. Where a track jumps across land between two
#' fixes, that stretch is drawn round it by the shortest way through the water,
#' and the caption says how many stretches were. The search runs on a grid of
#' about a thousand cells across the window, and a cell the coastline touches
#' counts as land, so a route keeps a little off the shore.
#'
#' @param landings A landings table as [as_landings()] takes it, such as the
#'   output of [landings_from_visits()], or `NULL` for a track alone.
#' @param dates The days to map, as Dates or as text such as `"2026-12-15"`.
#'   `NULL` maps every day that holds a landing or a timed track point. For a
#'   run of days, pass `seq(as.Date("2026-12-14"), as.Date("2026-12-16"), by = "day")`.
#' @param tracks GPS track files (.gpx or .csv), or the result of
#'   [read_track()], or `NULL`.
#' @param tz Time zone in which a track's points are given their dates.
#' @param margin_km,lon_0 Passed to [survey_window()].
#' @param label_sites Mark and name the other MAPPPD sites in the window.
#' @param max_site_labels The most other sites to mark, nearest the middle first.
#' @param gap_min A track is broken wherever more than this many minutes pass
#'   between two points.
#' @param connect On a day with two or more landings and no track, join the
#'   landings in order with a dashed line by the shortest way through the
#'   water.
#' @param far_km A landing further than this many kilometers from the track of
#'   its own day is reported with a message, because it usually means a wrong
#'   date, track file or visit ID. The landings concerned are returned in the
#'   attribute `far_from_track`.
#' @param labels What a site is labelled with: `"code"` for its four-letter
#'   MAPPPD code, `"name"` for its full name, or `"both"`, as in
#'   `"NEKO, Neko Harbor"`. A place with no MAPPPD code always takes its name.
#' @param text_pt Size of the names in points.
#' @param source_note Print the note under the map that names the data sources
#'   and says how the lines were drawn. Off by default, because these maps are
#'   shown on slides.
#' @param arrow The north arrow glyph; see [north_arrow_circle()].
#' @param title Figure title, or `NULL` for one naming the days.
#' @param out_dir Folder to write into, or `NULL` to write nothing.
#' @param name File name stem, or `NULL` for `survey_` and the dates.
#' @param overwrite Write over files of the same name that already exist.
#' @param width,height Size in inches.
#' @param dpi Resolution of the PNG.
#' @param paths The list from [landfall_paths()].
#' @return The ggplot object, invisibly, with the attributes `landings` (the
#'   numbered landings of the mapped days), `map_layers`, and the `window`,
#'   `panel_in` and `barrier` that [check_map_labels()] reads.
#' @examples
#' \dontrun{
#' visits <- landings_from_visits(c("CUVE-1215-AM", "DANC-1215-PM"), season = 2026)
#' day_map(visits, dates = "2026-12-15", tracks = "F:/tracks/2026-12-15.gpx")
#' }
#' @export
day_map <- function(landings = NULL, dates = NULL, tracks = NULL, tz = SURVEY_TZ,
                    margin_km = 3, lon_0 = NULL, label_sites = TRUE, max_site_labels = 12,
                    gap_min = 30, connect = TRUE, far_km = 2,
                    labels = c("code", "name", "both"),
                    text_pt = 9, source_note = FALSE,
                    arrow = c("blade", "sastrugi", "dart"),
                    title = NULL, out_dir = landfall_paths()$output, name = NULL,
                    overwrite = FALSE, width = 12, height = 12, dpi = 300,
                    paths = landfall_paths()) {
  arrow <- match.arg(arrow)
  labels <- match.arg(labels)
  Ld <- as_landings(landings)
  pts <- if (is.null(tracks)) NULL else if (inherits(tracks, "sf")) tracks else read_track(tracks, tz)
  if (is.null(Ld) && is.null(pts)) stop("Give landings, tracks or both.", call. = FALSE)

  if (is.null(dates)) {
    dates <- sort(unique(c(Ld$date, pts$date[!is.na(pts$date)])))
  } else {
    dates <- sort(unique(as.Date(dates)))
  }
  if (!is.null(Ld)) {
    Ld <- Ld[Ld$date %in% dates, ]
    if (!nrow(Ld)) Ld <- NULL else Ld$n <- seq_len(nrow(Ld))
  }
  if (!is.null(pts)) {
    untimed <- is.na(pts$date)
    if (all(untimed)) {
      message("The track carries no times, so it is drawn whole and not split by day.")
    } else {
      if (any(untimed)) message(sum(untimed), " track point(s) carry no time and are left out.")
      pts <- pts[!untimed & pts$date %in% dates, ]
    }
    if (!nrow(pts)) pts <- NULL
  }
  if (is.null(Ld) && is.null(pts)) {
    stop("Nothing was recorded on ", paste(format(dates), collapse = ", "), ".", call. = FALSE)
  }
  if (!length(dates)) dates <- sort(unique(Ld$date))

  # The window holds every landing and every track point.
  ll <- rbind(if (!is.null(Ld)) data.frame(lon = Ld$lon, lat = Ld$lat),
              if (!is.null(pts)) as.data.frame(sf::st_coordinates(pts)) |>
                stats::setNames(c("lon", "lat")))
  span <- if (length(dates)) fmt_date_span(dates) else "the track"
  if (is.null(title)) title <- if (is.null(Ld)) paste("Ship track,", span) else paste("Landings,", span)
  w <- survey_window(ll$lon, ll$lat, name = title,
                     code = if (length(dates)) paste0("sv", format(min(dates), "%y%m%d")) else "svtrk",
                     margin_km = margin_km, lon_0 = lon_0)
  # The relief is kept to about 4,000 cells across, which a wide window over
  # several days needs; a site-sized window keeps the default.
  grid_res <- ceiling(2 * w$radius_km * 1000 / 4000 / 10) * 10
  L <- site_map_layers(w, paths, grid_res = if (grid_res > 50) grid_res else NULL)

  lines <- track_lines(pts, w$crs, gap_min)
  g <- sea_grid(w, L$coast)
  rerouted <- 0L
  if (!is.null(lines)) {
    # A track crossing land by more than a cell and a half is a stretch the
    # logger skipped, so that stretch goes round by sea.
    geom <- lapply(seq_len(nrow(lines)), function(i) {
      r <- route_by_sea(g, sf::st_coordinates(lines[i, ])[, 1:2, drop = FALSE], tol = 1.5 * g$res)
      rerouted <<- rerouted + r$moved
      sf::st_linestring(r$xy)
    })
    sf::st_geometry(lines) <- sf::st_sfc(geom, crs = w$crs)
  }
  far <- far_from_track(Ld, lines, w$crs, far_km)
  if (!is.null(far)) {
    for (i in seq_len(nrow(far))) {
      message(sprintf(paste("%s (landing %d) is %.1f km from the track on %s. Check the date,",
                            "the track file and the visit ID."),
                      site_label(far$code[i], far$name[i], "both"), far$n[i], far$km[i],
                      fmt_date(far$date[i])))
    }
  }
  # A day with two or more landings and no track gets a dashed route from each
  # landing to the next, by sea.
  routes <- NULL
  if (connect && !is.null(Ld)) {
    tracked <- unique(lines$date)
    for (d in unique(format(Ld$date))) {
      day <- Ld[format(Ld$date) == d, ]
      if (nrow(day) < 2 || as.Date(d) %in% tracked) next
      xy <- sf::st_coordinates(sf::st_transform(
        sf::st_as_sf(day, coords = c("lon", "lat"), crs = 4326), w$crs))
      r <- route_by_sea(g, xy, tol = 0)
      if (nrow(r$xy) >= 2) {
        routes <- rbind(routes, sf::st_sf(date = as.Date(d),
                                          geometry = sf::st_sfc(sf::st_linestring(r$xy), crs = w$crs)))
      }
    }
  }
  days <- sort(unique(c(Ld$date, lines$date[!is.na(lines$date)])))
  day_col <- stats::setNames(DAY_PALETTE[(seq_along(days) - 1) %% length(DAY_PALETTE) + 1],
                             format(days))
  colour_of <- function(d) ifelse(is.na(d), COLORS$slate, day_col[format(d)])

  # One marker per place. Landings at one place share it, numbered "2/5", in
  # the color of the first of them.
  markers <- NULL
  if (!is.null(Ld)) {
    key <- ifelse(is.na(Ld$code), sprintf("%.5f %.5f", Ld$lon, Ld$lat), Ld$code)
    first <- !duplicated(key)
    nums <- vapply(key[first], function(k) paste(Ld$n[key == k], collapse = "/"), "")
    markers <- sf::st_as_sf(data.frame(name = Ld$name[first], code = Ld$code[first],
                                       date = Ld$date[first],
                                       nums = unname(nums), lon = Ld$lon[first],
                                       lat = Ld$lat[first]),
                            coords = c("lon", "lat"), crs = 4326) |>
      sf::st_transform(w$crs)
    markers$size <- 4.4 + 1.0 * nchar(markers$nums)
    markers$fill <- colour_of(markers$date)
  }

  neighbors <- NULL
  if (label_sites) {
    neighbors <- sites_within(w$site, w$radius_km * sqrt(2), crs = w$crs)
    xy <- sf::st_coordinates(neighbors)
    inside <- xy[, 1] > w$xlim[1] & xy[, 1] < w$xlim[2] & xy[, 2] > w$ylim[1] & xy[, 2] < w$ylim[2]
    neighbors <- neighbors[inside & !neighbors$code %in% Ld$code, ]
    neighbors <- head(neighbors, max_site_labels)
    if (!nrow(neighbors)) neighbors <- NULL
  }

  # The key: one row per day, with its color and the landings it holds.
  key_rows <- NULL
  if (length(days) > 1) {
    key_rows <- data.frame(
      date = days, color = unname(day_col[format(days)]),
      text = vapply(seq_along(days), function(i) {
        n <- Ld$n[Ld$date == days[i]]
        lbl <- paste(as.integer(format(days[i], "%d")), format(days[i], "%B"))
        if (length(n)) sprintf("%s: landing%s %s", lbl, if (length(n) > 1) "s" else "",
                               fmt_numbers(n)) else paste0(lbl, ": track only")
      }, ""), stringsAsFactors = FALSE)
  }

  caption_extra <- c(
    if (!is.null(Ld)) "Landings are numbered in the order they were made.",
    if (!is.null(lines)) sprintf(paste("The ship's track is from %s, with each point given the",
                                       "local date in %s and the line broken at gaps of more",
                                       "than %g minutes."),
                                 paste(unique(pts$file), collapse = ", "), tz, gap_min),
    if (rerouted > 0) sprintf(paste("Where the log jumped across land, %d stretch%s of track %s",
                                    "drawn round it by the shortest way through the water."),
                              rerouted, if (rerouted > 1) "es" else "",
                              if (rerouted > 1) "are" else "is"),
    if (!is.null(routes)) paste("Dashed lines join a day's landings in order by the shortest way",
                                "through the water; they are not a recorded track."),
    if (!is.null(neighbors)) "Gray points are other MAPPPD sites.",
    if (labels != "name") "Sites are labelled with their MAPPPD codes.")
  caption <- paste(map_caption(L), paste(caption_extra, collapse = " "))
  caption <- if (isTRUE(source_note)) {
    paste(strwrap(caption, width = max(60, floor(20 * (width - 0.5)))), collapse = "\n")
  } else NULL
  panel_in <- map_panel_inches(w, width, height, title = title, caption = caption,
                               theme_extra = theme_site_map_titled())
  have_panel <- length(panel_in) == 2 && all(is.finite(panel_in))
  # Without a measured panel the key is placed from the figure's own size,
  # which leaves it a little inside the corner and costs nothing else.
  pin <- if (have_panel) panel_in else c(width - 1, height - 1.6)

  key_box <- NULL
  if (!is.null(key_rows)) {
    row_in <- 0.24; pad_in <- 0.12
    kw <- 0.42 + max(nchar(key_rows$text)) * text_pt * 0.0078
    kh <- 2 * pad_in + nrow(key_rows) * row_in
    key_box <- data.frame(what = "day key", x1 = pin[1] - 0.12 - kw, x2 = pin[1] - 0.12,
                          y1 = 0.12, y2 = 0.12 + kh)
    # The bottom right corner is the key's home, but a landing can sit there,
    # and larger type makes the key large enough to cover one. So every place
    # the key fits is tried, and it goes to the one nearest a corner that
    # covers no landing, no scale bar and no north arrow, covering as few of
    # the other sites as it can. With no such place it stays at home.
    if (kw < pin[1] - 0.24 && kh < pin[2] - 0.24) {
      mx0 <- diff(w$xlim) / pin[1]; my0 <- diff(w$ylim) / pin[2]
      inches <- function(pts) {
        if (is.null(pts) || !nrow(pts)) return(matrix(numeric(0), ncol = 2))
        xy <- sf::st_coordinates(pts)
        cbind((xy[, 1] - w$xlim[1]) / mx0, (xy[, 2] - w$ylim[1]) / my0)
      }
      m_in <- inches(markers); n_in <- inches(neighbors)
      r_in <- if (!is.null(markers)) marker_radius_in(max(markers$size) + 1.6) + 0.05 else 0
      fb <- furniture_boxes(pin)
      covered <- function(xy, x1, y1, pad) {
        if (!nrow(xy)) return(0L)
        sum(xy[, 1] > x1 - pad & xy[, 1] < x1 + kw + pad &
              xy[, 2] > y1 - pad & xy[, 2] < y1 + kh + pad)
      }
      cand <- expand.grid(x1 = unique(c(seq(0.12, pin[1] - 0.12 - kw, by = 0.1), pin[1] - 0.12 - kw)),
                          y1 = unique(c(seq(0.12, pin[2] - 0.12 - kh, by = 0.1), pin[2] - 0.12 - kh)))
      cand$furn <- vapply(seq_len(nrow(cand)), function(i) {
        any(cand$x1[i] < fb$x2 & cand$x1[i] + kw > fb$x1 &
              cand$y1[i] < fb$y2 & cand$y1[i] + kh > fb$y1)
      }, logical(1))
      cand$land <- vapply(seq_len(nrow(cand)), function(i) covered(m_in, cand$x1[i], cand$y1[i], r_in), 0L)
      cand$near <- vapply(seq_len(nrow(cand)), function(i) covered(n_in, cand$x1[i], cand$y1[i], 0.05), 0L)
      # Distance from the nearest corner of the panel, with home preferred on a tie.
      dx <- pmin(cand$x1 - 0.12, pin[1] - 0.12 - kw - cand$x1)
      dy <- pmin(cand$y1 - 0.12, pin[2] - 0.12 - kh - cand$y1)
      cand$corner <- dx + dy
      cand$home <- abs(cand$x1 - key_box$x1) + abs(cand$y1 - key_box$y1)
      ok <- cand[!cand$furn & cand$land == 0, ]
      if (nrow(ok)) {
        best <- ok[order(ok$near, round(ok$corner, 2), ok$home), ][1, ]
        key_box$x1 <- best$x1; key_box$x2 <- best$x1 + kw
        key_box$y1 <- best$y1; key_box$y2 <- best$y1 + kh
      }
    }
  }

  barrier <- NULL
  if (have_panel) {
    barrier <- rbind(
      lattice_in_window(rbind(furniture_boxes(panel_in), key_box), w, panel_in),
      if (!is.null(markers)) marker_barrier(markers, marker_radius_in(max(markers$size) + 1.6),
                                            w, panel_in),
      marker_barrier(neighbors, marker_radius_in(2.6), w, panel_in))
  }

  named <- NULL
  if (!is.null(markers)) {
    named <- sf::st_sf(label = site_label(markers$code, markers$name, labels),
                       size = text_pt + 1, face = "bold",
                       color = MAP_TEXT, geometry = sf::st_geometry(markers))
  }
  if (!is.null(neighbors)) {
    named <- rbind(named, sf::st_sf(label = site_label(neighbors$code, neighbors$name, labels),
                                    size = text_pt - 1, face = "plain",
                                    color = COLORS$slate, geometry = sf::st_geometry(neighbors)))
  }

  p <- map_base(L)
  if (!is.null(routes)) {
    p <- p +
      geom_sf(data = routes, color = alpha("white", 0.8), linewidth = 1.3) +
      geom_sf(data = routes, color = colour_of(routes$date), linewidth = 0.6,
              linetype = "22")
  }
  if (!is.null(lines)) {
    p <- p +
      geom_sf(data = lines, color = alpha("white", 0.8), linewidth = 1.3) +
      geom_sf(data = lines, color = colour_of(lines$date), linewidth = 0.6)
  }
  if (!is.null(named)) p <- p + name_layer(named, barrier)
  if (!is.null(neighbors)) {
    p <- p +
      geom_sf(data = neighbors, color = "white", size = 2.6, shape = 16) +
      geom_sf(data = neighbors, color = COLORS$slate, size = 1.6, shape = 16)
  }
  if (!is.null(markers)) {
    p <- p +
      geom_sf(data = markers, color = "white", size = markers$size + 1.6, shape = 16) +
      geom_sf(data = markers, color = markers$fill, size = markers$size, shape = 16) +
      geom_sf_text(data = markers, aes(label = .data$nums), color = "white",
                   fontface = "bold", size = pt_size(text_pt - 1.5))
  }
  if (!is.null(key_rows)) {
    mx <- diff(w$xlim) / pin[1]; my <- diff(w$ylim) / pin[2]
    kx <- w$xlim[1] + key_box$x1 * mx; ky <- w$ylim[1] + key_box$y1 * my
    rows <- data.frame(x = kx + 0.22 * mx,
                       y = ky + (0.12 + (rev(seq_len(nrow(key_rows))) - 0.5) * 0.24) * my,
                       color = key_rows$color, text = key_rows$text)
    p <- p +
      annotate("rect", xmin = kx, xmax = w$xlim[1] + key_box$x2 * mx, ymin = ky,
               ymax = w$ylim[1] + key_box$y2 * my, fill = alpha(MAP_PAPER, 0.92),
               color = alpha(MAP_COAST, 0.6), linewidth = 0.25) +
      geom_point(data = rows, aes(x = .data$x, y = .data$y), color = rows$color,
                 size = 3.6, shape = 16) +
      geom_text(data = rows, aes(x = .data$x + 0.2 * mx, y = .data$y, label = .data$text),
                hjust = 0, size = pt_size(text_pt), color = MAP_TEXT)
  }
  p <- p +
    coord_sf(crs = w$crs, xlim = w$xlim, ylim = w$ylim, expand = FALSE,
             datum = sf::st_crs(4326)) +
    map_furniture(arrow) +
    theme_site_map() +
    labs(title = title, caption = caption) + theme_site_map_titled()
  p <- with_map_attrs(p, w, if (have_panel) panel_in else NULL, barrier)

  if (is.null(name)) {
    name <- if (!length(dates)) "survey_track" else if (length(dates) == 1) {
      paste0("survey_", format(dates))
    } else paste0("survey_", format(min(dates)), "_to_", format(max(dates)))
  }
  save_figure(p, name, out_dir, width = width, height = height, dpi = dpi, bg = MAP_PAPER,
              overwrite = overwrite)
  attr(p, "landings") <- Ld
  attr(p, "far_from_track") <- far
  attr(p, "map_layers") <- L
  invisible(p)
}
