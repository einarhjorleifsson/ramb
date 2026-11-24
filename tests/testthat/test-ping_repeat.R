# rb_flag_ping_repeat(): a ping that repeats another ping of its vessel at another time (2026-11-24, moved from a
# comparison of ping flags).

t0 <- as.POSIXct("2024-01-01", tz = "UTC")

test_that("a stretch written again an hour later carries the shift both ways", {
  d <- data.frame(
    vid = 1,
    time = t0 + 60 * c(0:4, 60:64),
    lat = c(1:5, 1:5),
    lon = 0,
    odometer = c(1:5, 1:5) * 10
  )
  x <- rb_flag_ping_repeat(d)
  expect_equal(x$ping_repeat_shift_s, rep(c(3600, -3600), each = 5))
  expect_equal(x[names(d)], d)
  # by the position alone, the same
  expect_equal(rb_flag_ping_repeat(d, cols = c(lat, lon))$ping_repeat_shift_s, x$ping_repeat_shift_s)
  expect_equal(rb_flag_ping_repeat(d, cols = c("lat", "lon"))$ping_repeat_shift_s, x$ping_repeat_shift_s)
})

test_that("a device lying still is no repeat; the nearest repeat wins; vessels apart; rows in the order given", {
  # the same values minute after minute: none labelled
  still <- data.frame(vid = 1, time = t0 + 60 * 0:5, lat = 1, lon = 0)
  expect_true(all(is.na(rb_flag_ping_repeat(still)$ping_repeat_shift_s)))
  # a ping repeated at two later times takes the nearer
  d <- data.frame(vid = 1, time = t0 + 60 * c(0, 1, 10, 11, 100), lat = c(1, 2, 1, 3, 1), lon = 0)
  expect_equal(rb_flag_ping_repeat(d)$ping_repeat_shift_s, c(600, NA, -600, NA, -5400))
  # the same values on another vessel are no repeat
  two <- data.frame(vid = c(1, 2), time = t0 + c(0, 3600), lat = 1, lon = 0)
  expect_true(all(is.na(rb_flag_ping_repeat(two)$ping_repeat_shift_s)))
  # rows shuffled come back in the order given, with the same labels
  e <- data.frame(vid = 1, time = t0 + 60 * c(0:4, 60:64), lat = c(1:5, 1:5), lon = 0)
  o <- c(7, 2, 10, 1, 5, 3, 9, 4, 8, 6)
  expect_equal(rb_flag_ping_repeat(e[o, ])$ping_repeat_shift_s, rb_flag_ping_repeat(e)$ping_repeat_shift_s[o])
  # columns named otherwise
  r <- data.frame(boat = 1, t = e$time, lat = e$lat, lon = 0)
  expect_equal(
    rb_flag_ping_repeat(r, vid = boat, time = t)$ping_repeat_shift_s,
    rb_flag_ping_repeat(e)$ping_repeat_shift_s
  )
})

test_that("rb_flag_ping_repeat() refuses what it cannot judge", {
  expect_error(rb_flag_ping_repeat(data.frame(time = t0, lat = 1)), "must have a column")
  expect_error(rb_flag_ping_repeat(data.frame(vid = 1, time = "2024-01-01")), "date-time")
  expect_error(rb_flag_ping_repeat(as_lazy(data.frame(vid = 1, time = t0, lat = 1))), "data frame")
})
