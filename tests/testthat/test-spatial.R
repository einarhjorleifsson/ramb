# A unit square at the origin and a point inside (0.5, 0.5) and outside (5.5, 5.5)
.square <- sf::st_polygon(list(matrix(
  c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
  ncol = 2,
  byrow = TRUE
)))
.poly <- sf::st_sfc(.square, crs = 4326)
.pts <- sf::st_sfc(
  sf::st_point(c(0.5, 0.5)),
  sf::st_point(c(5.5, 5.5)),
  crs = 4326
)

test_that("rb_detect_in_polygons() says which points lie inside, for an sfc and an sf data frame", {
  expect_equal(rb_detect_in_polygons(.pts, .poly), c(TRUE, FALSE))
  d <- sf::st_sf(v = 1:2, geometry = .pts)
  expect_equal(d$v[rb_detect_in_polygons(d, .poly)], 1L)
})
