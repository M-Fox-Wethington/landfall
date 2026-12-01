test_that("visit IDs become dated landings in the right season", {
  v <- landings_from_visits(c("cuve-1215-am", "DANC-1215-PM", "PETE-0103-AM"), season = 2026)
  expect_equal(v$site, c("CUVE", "DANC", "PETE"))
  # January belongs to the season that began the July before.
  expect_equal(v$date, as.Date(c("2026-12-15", "2026-12-15", "2027-01-03")))
  expect_equal(v$time, c("AM", "PM", "AM"))
  expect_error(landings_from_visits("CUVE-15DEC-AM", 2026), "Not a visit ID")
  expect_error(landings_from_visits("CUVE-1332-AM", 2026), "Not a real date")
})

test_that("landings are numbered by date, then time, then row order", {
  x <- data.frame(site = c("DANC", "CUVE", "NEKO", "PETE"),
                  date = c("2026-12-15", "2026-12-15", "2026-12-14", "2026-12-15"),
                  time = c("PM", "AM", NA, NA))
  L <- as_landings(x)
  expect_equal(L$code, c("NEKO", "CUVE", "DANC", "PETE"))
  expect_equal(L$n, 1:4)
  expect_equal(L$name[1], site_lookup("NEKO")$name)
})

test_that("a clock time orders against AM and PM", {
  expect_equal(landfall:::time_minutes(c("AM", "pm", "14:30", "7:05", NA, "noon")),
               c(540, 900, 870, 425, NA, NA))
})

test_that("a landing that is not a MAPPPD site needs a name and a position", {
  ok <- as_landings(data.frame(name = "Beach", lon = -62.5, lat = -64.8, date = "2026-12-15"))
  expect_true(is.na(ok$code))
  expect_error(as_landings(data.frame(name = "Beach", lon = -62.5, date = "2026-12-15")),
               "missing a name, lon or lat")
  expect_error(as_landings(data.frame(site = "NEKO", date = "15 Dec")), "no date")
  expect_error(as_landings(data.frame(name = "B", lon = -62.5, lat = 40, date = "2026-12-15")),
               "not in the Antarctic")
})

test_that("a GPX track is read with local dates", {
  gpx <- tempfile(fileext = ".gpx")
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<gpx version="1.1" creator="test" xmlns="http://www.topografix.com/GPX/1/1">',
    '<trk><name>t</name><trkseg>',
    # 02:30 UTC on the 16th is 23:30 on the 15th in Ushuaia.
    '<trkpt lat="-64.80" lon="-62.60"><time>2026-12-16T02:30:00Z</time></trkpt>',
    '<trkpt lat="-64.81" lon="-62.58"><time>2026-12-16T02:40:00Z</time></trkpt>',
    '<trkpt lat="-64.82" lon="-62.56"><time>2026-12-16T12:00:00Z</time></trkpt>',
    '<trkpt lat="-64.83" lon="-62.54"><time>2026-12-16T12:10:00Z</time></trkpt>',
    '</trkseg></trk></gpx>'), gpx)
  pts <- read_track(gpx)
  expect_s3_class(pts, "sf")
  expect_equal(nrow(pts), 4)
  expect_equal(pts$date, as.Date(c("2026-12-15", "2026-12-15", "2026-12-16", "2026-12-16")))
  # The overnight gap and the change of date both break the line.
  lines <- landfall:::track_lines(pts, landfall:::stere_crs(-62.6), gap_min = 30)
  expect_equal(nrow(lines), 2)
  expect_equal(lines$date, as.Date(c("2026-12-15", "2026-12-16")))
})

test_that("a CSV track is read, and a time without a zone is UTC", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("Latitude,Longitude,Time", "-64.8,-62.6,2026-12-15 15:00:00",
               "-64.81,-62.59,2026-12-15 15:05:00"), f)
  pts <- read_track(f)
  expect_equal(format(pts$time[1], tz = "UTC"), "2026-12-15 15:00:00")
  expect_equal(pts$date[1], as.Date("2026-12-15"))
  bad <- tempfile(fileext = ".csv"); writeLines(c("a,b", "1,2"), bad)
  expect_error(read_track(bad), "needs columns lon and lat")
})

test_that("the survey window holds every point with room around them", {
  lon <- c(-62.63, -62.45, -63.5); lat <- c(-64.68, -64.73, -64.82)
  w <- survey_window(lon, lat, margin_km = 3)
  xy <- sf::st_coordinates(sf::st_transform(
    sf::st_as_sf(data.frame(lon = lon, lat = lat), coords = c("lon", "lat"), crs = 4326), w$crs))
  expect_true(all(xy[, 1] > w$xlim[1] + 3000 & xy[, 1] < w$xlim[2] - 3000))
  expect_true(all(xy[, 2] > w$ylim[1] + 3000 & xy[, 2] < w$ylim[2] - 3000))
  expect_equal(diff(w$xlim), diff(w$ylim))
  # A single landing still gets its surroundings.
  expect_equal(survey_window(-62.5, -64.8, min_radius_km = 4)$radius_km, 4)
})

test_that("a line across land is drawn round it by sea", {
  w <- survey_window(c(-62.6, -62.4), c(-64.8, -64.8), margin_km = 3)
  cx <- unname(w$center["x"]); cy <- unname(w$center["y"])
  # A square island 4 km across in the middle of the window.
  island <- sf::st_sfc(sf::st_polygon(list(cbind(cx + c(-2000, 2000, 2000, -2000, -2000),
                                                 cy + c(-2000, -2000, 2000, 2000, -2000)))),
                       crs = w$crs)
  coast <- list(land = sf::st_sf(geometry = island),
                shelves = sf::st_sf(geometry = sf::st_sfc(crs = w$crs)))
  g <- landfall:::sea_grid(w, coast, cells_across = 300)
  a <- c(cx - 5000, cy); b <- c(cx + 5000, cy)
  expect_gt(landfall:::land_along(g, a, b), 3500)
  r <- landfall:::route_by_sea(g, rbind(a, b), tol = 0)
  expect_equal(r$moved, 1L)
  seg_land <- vapply(seq_len(nrow(r$xy) - 1), function(i)
    landfall:::land_along(g, r$xy[i, ], r$xy[i + 1, ]), 0)
  expect_true(all(seg_land == 0))
  expect_equal(unname(r$xy[1, ]), a)
  expect_equal(unname(r$xy[nrow(r$xy), ]), b)
  # Straightening leaves a handful of vertices rather than a staircase.
  expect_lt(nrow(r$xy), 12)
  # A line that stays in the water is left alone.
  c2 <- c(cx - 5000, cy + 4000); d2 <- c(cx + 5000, cy + 4000)
  r2 <- landfall:::route_by_sea(g, rbind(c2, d2), tol = 0)
  expect_equal(r2$moved, 0L)
  expect_equal(nrow(r2$xy), 2)
})

test_that("a site is labelled by code, name or both, and a place without a code by name", {
  code <- c("NEKO", NA); name <- c("Neko Harbor", "Zodiac cruise")
  expect_equal(landfall:::site_label(code, name, "code"), c("NEKO", "Zodiac cruise"))
  expect_equal(landfall:::site_label(code, name, "name"), c("Neko Harbor", "Zodiac cruise"))
  expect_equal(landfall:::site_label(code, name, "both"), c("NEKO, Neko Harbor", "Zodiac cruise"))
})

test_that("a landing far from its own day's track is reported, and a near one is not", {
  Ld <- as_landings(data.frame(site = c("NEKO", "DANC", "CUVE"),
                               date = c("2026-12-14", "2026-12-14", "2026-12-15")))
  crs <- landfall:::stere_crs(-62.55)
  neko <- sf::st_coordinates(sf::st_transform(
    sf::st_sfc(sf::st_point(c(Ld$lon[1], Ld$lat[1])), crs = 4326), crs))
  # A track on the 14th that passes 500 m off Neko and nowhere near Danco.
  line <- sf::st_sf(date = as.Date("2026-12-14"),
                    geometry = sf::st_sfc(sf::st_linestring(rbind(neko + c(-500, -500),
                                                                  neko + c(500, -500))), crs = crs))
  far <- landfall:::far_from_track(Ld, line, crs, far_km = 2)
  expect_equal(far$code, "DANC")
  expect_gt(far$km, 2)
  # Cuverville's day has no track, so it is not checked.
  expect_null(landfall:::far_from_track(Ld[1, ], line, crs, far_km = 2))
  expect_null(landfall:::far_from_track(Ld, NULL, crs))
})

test_that("dates and landing numbers read as prose", {
  expect_equal(landfall:::fmt_date_span(as.Date("2026-12-15")), "15 December 2026")
  expect_equal(landfall:::fmt_date_span(as.Date(c("2026-12-14", "2026-12-16"))),
               "14 to 16 December 2026")
  expect_equal(landfall:::fmt_date_span(as.Date(c("2026-12-30", "2027-01-02"))),
               "30 December 2026 to 2 January 2027")
  expect_equal(landfall:::fmt_numbers(4), "4")
  expect_equal(landfall:::fmt_numbers(c(1, 3)), "1 and 3")
  expect_equal(landfall:::fmt_numbers(1:3), "1 to 3")
  expect_equal(landfall:::fmt_numbers(c(1, 3, 6)), "1, 3 and 6")
})

test_that("day_map refuses an empty request before it reads any layer", {
  expect_error(day_map(), "Give landings, tracks or both")
  v <- landings_from_visits("CUVE-1215-AM", season = 2026)
  expect_error(day_map(v, dates = "2026-12-20"), "Nothing was recorded")
})
