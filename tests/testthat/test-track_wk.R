test_that("as_track reads wk point vectors", {
  skip_if_not_installed("wk")
  pts <- wk::xy(trips0$x, trips0$y, crs = "OGC:CRS84")
  tr <- as_track(pts, date = trips0$date, id = trips0$id)
  ref <- as_track(trips0)
  expect_equal(tr$fixes$x, ref$fixes$x)
  expect_equal(tr$fixes$y, ref$fixes$y)
  expect_equal(tr$fixes$date, ref$fixes$date)
  expect_equal(tr$meta$crs, "OGC:CRS84")
  expect_true(tr$meta$longlat)
  ## crs given in ... wins
  tr2 <- as_track(pts, date = trips0$date, id = trips0$id, crs = "EPSG:3031")
  expect_equal(tr2$meta$crs, "EPSG:3031")
  expect_false(tr2$meta$longlat)

  wkt <- wk::as_wkt(wk::xy(trips0$x, trips0$y))
  expect_equal(as_track(wkt, date = trips0$date, id = trips0$id)$fixes$x, ref$fixes$x)
})

test_that("as_track rejects geometry that is not single points", {
  skip_if_not_installed("wk")
  g <- wk::wkt(c("POINT (0 0)", "LINESTRING (0 0, 1 1)"))
  expect_error(as_track(g, date = Sys.time() + 1:2, id = 1), "one non-empty point")
  g <- wk::wkt(c("POINT (0 0)", "POINT EMPTY"))
  expect_error(as_track(g, date = Sys.time() + 1:2, id = 1), "one non-empty point")
})

test_that("as_track finds a geometry column in a data frame", {
  skip_if_not_installed("wk")
  d <- data.frame(date = trips0$date, id = trips0$id, depth = seq_len(nrow(trips0)))
  d$geom <- wk::xy(trips0$x, trips0$y)
  tr <- as_track(d)
  expect_equal(tr$fixes$x, trips0$x)
  expect_equal(tr$fixes$depth, d$depth)
  expect_false("geom" %in% names(tr$fixes))

  ## an sf-like data frame names its geometry column
  class(d) <- c("sf", "data.frame")
  attr(d, "sf_column") <- "geom"
  expect_equal(as_track(d)$fixes$y, trips0$y)
})

test_that("as_track reads a trackable object without trackable", {
  skip_if_not_installed("wk")
  t0 <- ISOdatetime(2022, 1, 1, 8, 0, 0, tz = "UTC")
  d <- data.frame(animal_id = rep(c("E001", "E002"), each = 3),
                  time = rep(t0 + 3600 * 0:2, 2),
                  lon = 80 + 1:6, lat = 7 + 1:6,
                  Sex = rep(c("Female", "Male"), each = 3))
  ## geometry deliberately differs from the coordinate columns
  d$geometry <- wk::xy(d$lon + 0.5, d$lat + 0.5)
  attr(d, "trackable_time") <- "time"
  attr(d, "trackable_key") <- c("animal_id", "Sex")
  attr(d, "trackable_coords") <- c(x = "lon", y = "lat")
  class(d) <- c("trackable", "data.frame")
  tr <- as_track(d)
  expect_equal(track_tracks(tr)$id, c("E001", "E002"))
  expect_equal(tr$fixes$x, d$lon + 0.5)
  expect_equal(tr$fixes$Sex, d$Sex)
  expect_false(any(c("lon", "lat", "geometry") %in% names(tr$fixes)))
})

test_that("track_lines gives one linestring per track with time in M", {
  skip_if_not_installed("wk")
  tr <- as_track(trips0, crs = "OGC:CRS84")
  ln <- track_lines(tr)
  expect_equal(nrow(ln), nrow(track_tracks(tr)))
  expect_s3_class(ln$geometry, "wk_wkb")
  expect_true(all(wk::wk_meta(ln$geometry)$has_m))
  co <- wk::wk_coords(ln$geometry)
  expect_equal(co$x, tr$fixes$x)
  expect_equal(co$m, as.numeric(tr$fixes$date))
  expect_equal(wk::wk_crs(ln$geometry), "OGC:CRS84")
})
