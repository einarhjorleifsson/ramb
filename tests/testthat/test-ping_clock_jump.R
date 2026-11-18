# rb_flag_ping_clock_jump(): a stream's clock that jumps ahead by a zone's step (ogis's wish list, item 3, 2026-11-18)

# A vessel along 45 N at `speed` knots, a ping a minute from `t0` (by default 00:30 UTC on the EU's change night of
# 2024, 31 March); from ping `at` on, the written clock is `jump` seconds ahead.
jump_track <- function(
  n = 60,
  at = 31,
  jump = 3600,
  speed = 8,
  t0 = "2024-03-31 00:30"
) {
  t0 <- as.POSIXct(t0, tz = "UTC")
  i <- seq_len(n) - 1
  d <- data.frame(vid = 1, time = t0 + 60 * i, lat = 45, speed = speed)
  d$lon <- 13 +
    speed * 1852 / 3600 * 60 * i / (6371000 * pi / 180 * cos(45 * pi / 180))
  if (jump != 0) {
    d$time[at:n] <- d$time[at:n] + jump
  }
  d
}

test_that("the track finds a moving stream's jump, and the shift puts it back on its first clock", {
  d <- jump_track()
  r <- rb_flag_ping_clock_jump(d)
  expect_equal(
    names(r),
    c(
      names(d),
      "ping_clock_jump_s",
      "ping_clock_jump_basis",
      "ping_clock_shift_s"
    )
  )
  expect_equal(which(!is.na(r$ping_clock_jump_s)), 31L)
  expect_equal(r$ping_clock_jump_s[31], 3600)
  expect_equal(r$ping_clock_jump_basis[31], "track")
  expect_equal(r$ping_clock_shift_s, rep(c(0, 3600), each = 30))
  expect_equal(r$time - r$ping_clock_shift_s, jump_track(jump = 0)$time)
  # two hours; half an hour only when asked for
  expect_equal(
    rb_flag_ping_clock_jump(jump_track(jump = 7200))$ping_clock_jump_s[31],
    7200
  )
  h <- jump_track(jump = 1800)
  expect_true(all(is.na(rb_flag_ping_clock_jump(h)$ping_clock_jump_s)))
  expect_equal(
    rb_flag_ping_clock_jump(h, jump_s = c(1800, 3600))$ping_clock_jump_s[31],
    1800
  )
  # the track needs no calendar: another day, no changes
  june <- jump_track(t0 = "2024-06-01 10:00")
  expect_equal(rb_flag_ping_clock_jump(june)$ping_clock_jump_basis[31], "track")
  expect_equal(
    rb_flag_ping_clock_jump(june, changes = NULL)$ping_clock_jump_s[31],
    3600
  )
  # a clock that writes every other ping 59 s late: still within tol_s
  m <- d
  m$time <- m$time + c(0, 59)
  expect_equal(which(!is.na(rb_flag_ping_clock_jump(m)$ping_clock_jump_s)), 31L)
})

test_that("an hour's silence at sea is no jump: the vessel covers an hour's distance in it", {
  d <- jump_track(n = 120, jump = 0)
  d <- d[-(31:89), ]
  r <- rb_flag_ping_clock_jump(d)
  expect_true(all(is.na(r$ping_clock_jump_s)))
  expect_true(all(r$ping_clock_shift_s == 0))
  # nor in a sparse stream, where the step left is over max_step_s (a ping every 20 min)
  s <- jump_track(n = 120, jump = 0)[c(1, 21, 41, 61, 81, 101), ]
  s$time[4:6] <- s$time[4:6] + 3600
  expect_true(all(is.na(rb_flag_ping_clock_jump(s)$ping_clock_jump_s)))
})

test_that("the calendar finds a standing vessel's jump on the night of a change, and on no other", {
  d <- jump_track(speed = 0)
  r <- rb_flag_ping_clock_jump(d)
  expect_equal(which(!is.na(r$ping_clock_jump_s)), 31L)
  expect_equal(r$ping_clock_jump_basis[31], "calendar")
  expect_equal(r$ping_clock_shift_s, rep(c(0, 3600), each = 30))
  # a speed changing across the step is not the track's either
  v <- jump_track()
  v$speed[31:60] <- 5
  expect_equal(
    rb_flag_ping_clock_jump(v)$ping_clock_jump_basis[31],
    "calendar"
  )
  # the night after, or with no changes: a standing vessel's silence, no jump
  n2 <- d
  n2$time <- n2$time + 86400
  expect_true(all(is.na(rb_flag_ping_clock_jump(n2)$ping_clock_jump_s)))
  expect_true(all(is.na(
    rb_flag_ping_clock_jump(d, changes = NULL)$ping_clock_jump_s
  )))
  # a change of one's own (the US's of 2024: 10 March, 02:00 EST = 07:00 UTC)
  us <- jump_track(speed = 0, t0 = "2024-03-10 06:30")
  expect_true(all(is.na(rb_flag_ping_clock_jump(us)$ping_clock_jump_s)))
  expect_equal(
    rb_flag_ping_clock_jump(
      us,
      changes = as.POSIXct("2024-03-10 07:00", tz = "UTC")
    )$ping_clock_jump_s[31],
    3600
  )
  # the step left does not match the cadence beside it, or the vessel moved too far in it: no jump
  k <- d
  k$time[31:60] <- k$time[31:60] + 300
  expect_true(all(is.na(rb_flag_ping_clock_jump(k)$ping_clock_jump_s)))
  f <- d
  f$lon[31:60] <- f$lon[31:60] + 0.05
  expect_true(all(is.na(rb_flag_ping_clock_jump(f)$ping_clock_jump_s)))
  # outside the window around the change
  w <- jump_track(speed = 0, t0 = "2024-03-31 04:30")
  expect_true(all(is.na(rb_flag_ping_clock_jump(w)$ping_clock_jump_s)))
  expect_equal(
    rb_flag_ping_clock_jump(w, window_s = 5 * 3600)$ping_clock_jump_s[31],
    3600
  )
})

test_that("the EU's changes are the last Sundays of March at 01:00 UTC", {
  eu <- ramb:::.rb_eu_summer_time(c(2023, 2024, 2025))
  expect_equal(
    eu,
    as.POSIXct(
      c("2023-03-26 01:00", "2024-03-31 01:00", "2025-03-30 01:00"),
      tz = "UTC"
    )
  )
})

test_that("streams are judged apart, flagged pings are skipped and take their clock's shift", {
  a <- jump_track()
  b <- jump_track(jump = 0)
  a$stream <- "ais"
  b$stream <- "vms"
  b$time <- b$time + 20
  d <- rbind(a, b)
  r <- rb_flag_ping_clock_jump(d, stream = stream)
  expect_equal(r$ping_clock_shift_s[r$stream == "vms"], rep(0, 60))
  expect_equal(
    r$ping_clock_shift_s[r$stream == "ais"],
    rep(c(0, 3600), each = 30)
  )
  expect_equal(sum(!is.na(r$ping_clock_jump_s)), 1)
  # a ping flagged as a bad position is no neighbour; a copy stays one
  d <- jump_track()
  d$ping_flag <- NA_character_
  d$ping_flag[40] <- "forward"
  d$lon[40] <- d$lon[40] + 1
  d$ping_flag[20] <- "duplicate"
  r <- rb_flag_ping_clock_jump(d)
  expect_equal(which(!is.na(r$ping_clock_jump_s)), 31L)
  expect_equal(r$ping_clock_shift_s[40], 3600)
  # no vessel or time: no shift
  d$vid[5] <- NA
  expect_true(is.na(rb_flag_ping_clock_jump(d)$ping_clock_shift_s[5]))
})

test_that("a lazy table gives what a data frame gives; columns named otherwise; refusals", {
  d <- rbind(jump_track(), transform(jump_track(speed = 0), vid = 2))
  r <- rb_flag_ping_clock_jump(d)
  l <- rb_flag_ping_clock_jump(as_lazy(d))
  expect_s3_class(l, "tbl_lazy")
  l <- as.data.frame(dplyr::collect(l))
  l <- l[order(l$vid, l$time), ]
  expect_equal(l, r, ignore_attr = TRUE)
  o <- dplyr::rename(d, boat = vid, ts = time, sog = speed)
  ro <- rb_flag_ping_clock_jump(o, speed = sog, vid = boat, time = ts)
  expect_equal(names(ro)[1:2], c("boat", "ts"))
  expect_equal(ro$ping_clock_shift_s, r$ping_clock_shift_s)
  expect_error(
    rb_flag_ping_clock_jump(d[, c("vid", "time", "lon", "lat")]),
    "speed"
  )
  expect_error(rb_flag_ping_clock_jump(r), "already has")
  expect_error(rb_flag_ping_clock_jump(d, jump_s = 200), "jump_s")
  expect_error(rb_flag_ping_clock_jump(d, changes = "us"), "changes")
  expect_error(rb_flag_ping_clock_jump(d, window_s = 0), "window_s")
})
