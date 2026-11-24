# rb_flag_ping_land(): the pings a land layer puts on land, in a port or not, and how far in; a label, never a filter
# (2026-11-24, moved from a comparison of ping flags).

sq <- function(x0, y0, x1, y1) {
  sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
}
land <- sf::st_sfc(sq(13.50, 43.60, 13.60, 43.70), crs = 4326)
port <- sf::st_sfc(sq(13.495, 43.645, 13.505, 43.655), crs = 4326)

test_that("at sea, in a port on land, and well inland, each with how far in", {
  d <- data.frame(vid = 1, lon = c(13.45, 13.5005, 13.55), lat = 43.65)
  x <- rb_flag_ping_land(d, land, port)
  expect_equal(x[names(d)], d)
  expect_equal(x$ping_land, c(FALSE, TRUE, TRUE))
  expect_equal(x$ping_land_port, c(FALSE, TRUE, FALSE))
  expect_true(is.na(x$ping_land_m[1]))
  # 0.0005 degrees of longitude in from the edge, about 40 m; 0.05, about 4 km
  expect_equal(x$ping_land_m[2], 0.0005 * 111320 * cos(43.65 * pi / 180), tolerance = 0.02)
  expect_equal(x$ping_land_m[3], 0.05 * 111320 * cos(43.65 * pi / 180), tolerance = 0.02)
  # without ports, no port label; the layers in another CRS give the same
  expect_true(all(is.na(rb_flag_ping_land(d, land)$ping_land_port)))
  y <- rb_flag_ping_land(d, sf::st_transform(land, 3857), sf::st_sf(geometry = sf::st_transform(port, 32633)))
  expect_equal(y$ping_land, x$ping_land)
  expect_equal(y$ping_land_port, x$ping_land_port)
  expect_equal(y$ping_land_m, x$ping_land_m, tolerance = 0.01)
})

test_that("a missing position is NA, a repeated position judged once, columns named otherwise", {
  d <- data.frame(lo = c(13.55, NA, 13.55, 13.45), la = c(43.65, 43.65, 43.65, 43.65))
  x <- rb_flag_ping_land(d, land, lon = lo, lat = la)
  expect_equal(x$ping_land, c(TRUE, NA, TRUE, FALSE))
  expect_equal(x$ping_land_m[1], x$ping_land_m[3])
  expect_true(all(is.na(rb_flag_ping_land(data.frame(lon = NA_real_, lat = NA_real_), land)$ping_land)))
})

test_that("s2 is set back, and rb_flag_ping_land() refuses what it cannot judge", {
  old <- sf::sf_use_s2()
  rb_flag_ping_land(data.frame(lon = 13.55, lat = 43.65), land)
  expect_identical(sf::sf_use_s2(), old)
  expect_error(rb_flag_ping_land(data.frame(x = 1), land), "must have a column")
  expect_error(rb_flag_ping_land(data.frame(lon = 13.55, lat = 43.65), "land"), "sf or sfc")
  expect_error(rb_flag_ping_land(data.frame(lon = 13.55, lat = 43.65), land, ports = 1), "sf or sfc")
  expect_error(rb_flag_ping_land(as_lazy(data.frame(lon = 13.55, lat = 43.65)), land), "data frame")
})
