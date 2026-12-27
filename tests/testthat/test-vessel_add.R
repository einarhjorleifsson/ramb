# rb_add_vessel(): a dated key put on the pings; data frame = lazy table.

t0 <- as.POSIXct("2024-03-01 06:00:00", tz = "UTC")
pings <- tibble::tibble(
  id = 1:7,
  mmsi = c(1, 1, 1, 2, 3, NA, 1),
  time = c(t0 + 86400 * c(0, 3, 4, 0, 0, 0), NA)
)
key <- tibble::tibble(
  mmsi = c(1, 1, 3),
  vid = c(10L, 20L, NA),
  d1 = as.Date(c("2024-01-01", "2024-03-05", "2024-01-01")),
  d2 = as.Date(c("2024-03-04", NA, NA)),
  basis = c("label", "witness", "reviewed: no vessel")
)

test_that("a ping gets the vessel its id had that day, both days whole; no row is lost", {
  out <- rb_add_vessel(pings, key, by = "mmsi")
  # 4 March is the last day of vessel 10, 5 March the first of 20
  expect_equal(out$vid, c(10L, 10L, 20L, NA, NA, NA, NA))
  expect_equal(out$vessel_basis, c("label", "label", "witness", "none", "reviewed: no vessel", "none", "none"))
  expect_equal(out[names(pings)], pings)
  lz <- dplyr::collect(rb_add_vessel(as_lazy(pings), as_lazy(key), by = "mmsi")) |> dplyr::arrange(id)
  expect_equal(lz$vid, out$vid)
  expect_equal(lz$vessel_basis, out$vessel_basis)
})

test_that("names that differ, no basis, two id columns, and a key with no dates", {
  k <- dplyr::transmute(key, unit = mmsi, ship = vid, a = d1, b = d2)
  out <- rb_add_vessel(pings, k, by = c(mmsi = "unit"), vid = "ship", from = "a", to = "b")
  expect_equal(out$ship[1:5], c(10L, 10L, 20L, NA, NA))
  expect_equal(out$vessel_basis[1:5], c("key", "key", "key", "none", "none"))
  p2 <- dplyr::mutate(pings, feed = c("a", "b", "a", "a", "a", "a", "a"))
  k2 <- tibble::tibble(mmsi = 1, feed = c("a", "b"), vid = c(7L, 8L))
  out <- rb_add_vessel(p2, k2, by = c("mmsi", "feed"), from = NULL, to = NULL)
  expect_equal(out$vid, c(7L, 8L, 7L, NA, NA, NA, 7L))
  # with no dates the pings need no time
  out <- rb_add_vessel(p2["mmsi"], k2[1, ], by = "mmsi", from = NULL, to = NULL)
  expect_equal(out$vid, c(7L, 7L, 7L, NA, NA, NA, 7L))
})

test_that("a key in date-times: one stretch may begin where another ends", {
  k <- tibble::tibble(mmsi = 1, vid = 1:2, d1 = c(t0[NA], t0 + 86400 * 3), d2 = c(t0 + 86400 * 3, NA))
  expect_equal(rb_add_vessel(pings, k, by = "mmsi")$vid, c(1L, 2L, 2L, NA, NA, NA, NA))
  # every stretch still open: a column of NA has no type of its own
  k <- dplyr::mutate(key[2:3, ], d2 = NA)
  expect_equal(rb_add_vessel(pings, k, by = "mmsi")$vid, c(NA, NA, 20L, NA, NA, NA, NA))
})

test_that("a key that would double pings is refused, and so is a second run", {
  k <- key
  k$d2[1] <- as.Date("2024-03-05")
  expect_error(rb_add_vessel(pings, k, by = "mmsi"), "twice at one time")
  expect_error(rb_add_vessel(as_lazy(pings), as_lazy(k), by = "mmsi"), "twice at one time")
  k$d2[1] <- NA
  expect_error(rb_add_vessel(pings, k, by = "mmsi"), "twice at one time")
  k$d2[1] <- as.Date("2023-01-01")
  expect_error(rb_add_vessel(pings, k, by = "mmsi"), "ends before it begins")
  expect_error(rb_add_vessel(pings, key, by = "mmsi", from = NULL, to = NULL), "twice at one time")
  out <- rb_add_vessel(pings, key, by = "mmsi")
  expect_error(rb_add_vessel(out, key, by = "mmsi"), "already")
  expect_error(rb_add_vessel(dplyr::rename(pings, vid = id), key, by = "mmsi"), "already has a column `vid`")
  expect_error(rb_add_vessel(pings, key[-3], by = "mmsi"), "d1")
  expect_error(rb_add_vessel(pings, key, by = "mmsi", to = NULL), "both")
  k <- dplyr::mutate(key, d1 = as.POSIXct(d1))
  expect_error(rb_add_vessel(pings, k, by = "mmsi"), "both be dates")
})
