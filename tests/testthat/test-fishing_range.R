# rb_create_fishing_ranges(): each vessel's working speed range from its own speeds (fishycode plan 089). Simulated
# speeds only: each regime a log-normal mode, its speeds at the distribution's quantiles (no random draw, so no
# chance bumps in a tail), a ping a minute.

sim_pings <- function(vid, parts, ...) {
  sp <- unlist(lapply(parts, function(p) {
    stats::qlnorm(stats::ppoints(p[1]), log(p[2]), p[3])
  }))
  data.frame(
    vid = vid,
    time = as.POSIXct("2024-03-01", tz = "UTC") + 60 * seq_along(sp),
    speed = sp,
    ...
  )
}
# stopped, towing at 3.5 kn, steaming at 10; stopped, hauling at 1.5 kn, steaming at 8
trawler <- sim_pings(
  1L,
  list(c(150, 0.3, 0.3), c(1200, 3.5, 0.1), c(500, 10, 0.08)),
  towed = TRUE,
  gear = "OTB"
)
longliner <- sim_pings(
  2L,
  list(c(150, 0.2, 0.3), c(900, 1.5, 0.15), c(400, 8, 0.1)),
  towed = FALSE,
  gear = "LLS"
)
two <- rbind(trawler, longliner)

test_that("mode: the upper bound between working and transit, a lower bound only where the gear is towed", {
  r <- rb_create_fishing_ranges(two, method = "mode", towed = towed)
  expect_equal(r$vid, 1:2)
  expect_equal(r$range_basis, c("estimated", "estimated"))
  expect_equal(r$range_method, c("mode", "mode"))
  expect_equal(r$mode_kn, c(3.5, 1.5), tolerance = 0.1)
  expect_true(r$speed_max_kn[1] > 4 && r$speed_max_kn[1] < 9)
  expect_true(r$speed_max_kn[2] > 2 && r$speed_max_kn[2] < 7)
  expect_true(r$speed_min_kn[1] > 0.4 && r$speed_min_kn[1] < 3)
  expect_equal(r$speed_min_kn[2], 0)
  expect_true(is.na(r$mode_below_kn[2]))
  expect_true(all(is.na(r$valley_score)))
  # not told: 0 below, whatever the gear
  r0 <- rb_create_fishing_ranges(two, method = "mode")
  expect_equal(r0$speed_min_kn, c(0, 0))
  expect_equal(r0$speed_max_kn[2], r$speed_max_kn[2])
  # a towed gear's range is its peak down to a tenth, inside the low that ends it otherwise
  expect_lt(r$speed_max_kn[1], r0$speed_max_kn[1])
})

test_that("valley: the best-scored low as the upper bound; towed takes the mode rule below the valley", {
  r <- rb_create_fishing_ranges(two, method = "valley", towed = towed)
  expect_equal(r$range_method, c("valley", "valley"))
  expect_true(all(r$valley_score > 0))
  # the longliner: between hauling and steaming, nothing below
  expect_true(r$speed_max_kn[2] > 2 && r$speed_max_kn[2] < 7)
  expect_equal(r$mode_kn[2], 1.5, tolerance = 0.1)
  expect_equal(r$speed_min_kn[2], 0)
  # the trawler, stopped far below its towing on the log scale: Otsu's score parts stopped from the rest, as on the
  # Icelandic trawlers of 2018 (fishycode plan 089 §2.4). The working mode below the valley is then stopped
  expect_true(r$speed_max_kn[1] > 0.3 && r$speed_max_kn[1] < 3.5)
  expect_equal(r$mode_kn[1], 0.3, tolerance = 0.1)
  expect_true(r$speed_min_kn[1] > 0 && r$speed_min_kn[1] < 0.3)
  # a trawler that drifts near its towing speed and steams much: the valley between towing and steaming, and the
  # lower bound between drifting and towing
  drifter <- sim_pings(
    4L,
    list(c(150, 0.8, 0.2), c(1000, 3.5, 0.1), c(1200, 10, 0.08)),
    towed = TRUE
  )
  d <- rb_create_fishing_ranges(drifter, method = "valley", towed = towed)
  expect_true(d$speed_max_kn > 4 && d$speed_max_kn < 9)
  expect_equal(d$mode_kn, 3.5, tolerance = 0.1)
  expect_equal(d$mode_below_kn, 0.8, tolerance = 0.1)
  expect_true(d$speed_min_kn > 1 && d$speed_min_kn < 3)
})

test_that("mode: where the densest mode is the fastest, the densest below it works, and the note says so", {
  p <- sim_pings(1L, list(c(400, 1, 0.08), c(3000, 9, 0.04)))
  r <- rb_create_fishing_ranges(p, method = "mode")
  expect_equal(r$mode_kn, 1, tolerance = 0.1)
  expect_equal(r$mode_above_kn, 9, tolerance = 0.1)
  expect_true(r$speed_max_kn > 1.2 && r$speed_max_kn < 8)
  expect_match(r$range_note, "densest mode is the fastest")
})

test_that("the best source first: given, then measured, then estimated, each with its basis", {
  third <- sim_pings(
    3L,
    list(c(150, 0.3, 0.3), c(1000, 2.5, 0.1), c(400, 9, 0.08)),
    towed = FALSE,
    gear = "DRB"
  )
  p <- rbind(two, third)
  # the witness marks vessel 2's hauling, and says nothing of the others
  p$hauling <- ifelse(p$vid == 2L, p$speed > 1 & p$speed < 2.5, NA)
  given <- data.frame(vid = 1L, speed_min_kn = 2, speed_max_kn = 5)
  r <- rb_create_fishing_ranges(
    p,
    method = "mode",
    witness = hauling,
    range = given
  )
  expect_equal(r$range_basis, c("given", "measured", "estimated"))
  expect_equal(c(r$speed_min_kn[1], r$speed_max_kn[1]), c(2, 5))
  expect_true(r$speed_min_kn[2] > 0.7 && r$speed_min_kn[2] < 1.3)
  expect_true(r$speed_max_kn[2] > 2 && r$speed_max_kn[2] < 3)
  expect_true(is.na(r$range_method[2]))
  expect_equal(r$n_marked[3], 0L)
  expect_match(r$range_note[3], "no measured range: fewer than 100")
  expect_true(r$n_marked[2] > 800 && r$n_unmarked[2] > 400)
  # a measured range keeps its own lower bound, towed or not
  p$towed[p$vid == 2L] <- TRUE
  r2 <- rb_create_fishing_ranges(
    p,
    method = "mode",
    witness = hauling,
    towed = towed
  )
  expect_equal(r2$speed_min_kn[2], r$speed_min_kn[2])
})

test_that("no range, with why: too few speeds, one kind of speed", {
  few <- trawler[seq(1, nrow(trawler), by = 25), ]
  r <- rb_create_fishing_ranges(few, method = "mode")
  expect_equal(r$range_basis, "none")
  expect_true(is.na(r$speed_max_kn))
  expect_match(r$range_note, "fewer than 100 speeds")
  expect_equal(
    rb_create_fishing_ranges(few, method = "valley", min_n = 50)$range_basis,
    "estimated"
  )
  one <- sim_pings(1L, list(c(2000, 3, 0.05)))
  r1 <- rb_create_fishing_ranges(one, method = "valley")
  expect_equal(r1$range_basis, "none")
  expect_match(r1$range_note, "one kind")
  expect_equal(
    rb_create_fishing_ranges(one, method = "mode")$range_note,
    "the speeds show one kind only"
  )
})

test_that("speeds of 0 or less and missing ones are left out, and so is a ping with no group", {
  p <- trawler
  p$speed[1:20] <- 0
  p$speed[21:30] <- NA
  p$gear[31:40] <- NA
  r <- rb_create_fishing_ranges(p, method = "mode", by = "gear")
  expect_equal(r$gear, "OTB")
  expect_equal(r$pings, nrow(p) - 10L)
  expect_equal(r$n, nrow(p) - 40L)
  # a group with no speed above 0 gets none, with why, beside the others' ranges; with a witness too
  z <- rbind(trawler, transform(trawler[1:200, ], vid = 9L, speed = 0))
  r <- rb_create_fishing_ranges(z, method = "mode")
  expect_equal(r$range_basis, c("estimated", "none"))
  expect_equal(r$pings, c(nrow(trawler), 200L))
  expect_equal(r$n, c(nrow(trawler), 0L))
  expect_match(r$range_note[2], "fewer than 100 speeds")
  z$w <- z$speed > 3
  rw <- rb_create_fishing_ranges(z, method = "mode", witness = w)
  expect_equal(rw$range_basis[2], "none")
  expect_match(rw$range_note[2], "no measured range")
  expect_equal(
    rb_create_fishing_ranges(as_lazy(z), method = "mode") |>
      dplyr::collect() |>
      as.data.frame(),
    as.data.frame(r)
  )
})

test_that("by: a range a vessel and gear, or a gear across vessels", {
  r <- rb_create_fishing_ranges(
    two,
    method = "mode",
    by = c("vid", "gear"),
    towed = towed
  )
  expect_equal(r$gear, c("OTB", "LLS"))
  expect_equal(r$towed, c(TRUE, FALSE))
  g <- rb_create_fishing_ranges(two, method = "mode", by = "gear")
  expect_equal(g$gear, c("LLS", "OTB"))
  expect_equal(g$pings, c(nrow(longliner), nrow(trawler)))
  # `towed` may itself be a group column
  t <- rb_create_fishing_ranges(
    two,
    method = "mode",
    by = "towed",
    towed = towed
  )
  expect_equal(t$towed, c(FALSE, TRUE))
  expect_equal(t$speed_min_kn[1], 0)
  expect_true(t$speed_min_kn[2] > 0)
  # the vessel under another name
  b <- rb_create_fishing_ranges(
    dplyr::rename(two, boat = vid),
    method = "mode",
    vid = boat
  )
  expect_equal(names(b)[1], "boat")
  expect_equal(
    b$speed_max_kn,
    rb_create_fishing_ranges(two, method = "mode")$speed_max_kn
  )
})

test_that("window_s takes each ping's speed as its vessel's window median, as rb_calc_speed_smooth() does", {
  p <- two
  p$smooth <- NA_real_
  for (v in unique(p$vid)) {
    i <- p$vid == v
    p$smooth[i] <- rb_calc_speed_smooth(p$speed[i], p$time[i], window_s = 120)
  }
  a <- rb_create_fishing_ranges(p, method = "mode", window_s = 120)
  b <- rb_create_fishing_ranges(p, method = "mode", speed = smooth)
  expect_equal(
    a[c("speed_min_kn", "speed_max_kn", "n")],
    b[c("speed_min_kn", "speed_max_kn", "n")]
  )
})

test_that("a data frame and a lazy table give the same table", {
  a <- rb_create_fishing_ranges(two, method = "valley", towed = towed)
  z <- rb_create_fishing_ranges(as_lazy(two), method = "valley", towed = towed)
  expect_s3_class(z, "tbl_lazy")
  expect_equal(as.data.frame(dplyr::collect(z)), as.data.frame(a))
})

test_that("the ranges feed rb_add_fishing(method = \"speed\")", {
  r <- rb_create_fishing_ranges(two, method = "mode", towed = towed)
  p <- dplyr::left_join(
    two,
    r[c("vid", "speed_min_kn", "speed_max_kn")],
    by = "vid"
  )
  f <- rb_add_fishing(
    p,
    method = "speed",
    ping_speed_min = "speed_min_kn",
    ping_speed_max = "speed_max_kn"
  )
  towing <- f$vid == 1L & f$speed > 3 & f$speed < 4
  expect_true(mean(f$fishing[towing]) > 0.99)
  expect_true(mean(f$fishing[f$vid == 1L & f$speed > 9]) < 0.01)
})

test_that("the default method is \"mode\"", {
  expect_equal(
    rb_create_fishing_ranges(two, towed = towed),
    rb_create_fishing_ranges(two, method = "mode", towed = towed)
  )
  expect_equal(
    rb_create_fishing_ranges(two)$range_method,
    c("mode", "mode")
  )
})

test_that("misuse is refused with a reason", {
  expect_error(
    rb_create_fishing_ranges(two, method = "otsu"),
    "\"valley\" or \"mode\""
  )
  bad <- two
  bad$towed[1] <- FALSE
  expect_error(
    rb_create_fishing_ranges(bad, method = "mode", towed = towed),
    "one value within each group"
  )
  expect_silent(rb_create_fishing_ranges(
    bad,
    method = "mode",
    by = c("vid", "gear", "towed"),
    towed = towed
  ))
  expect_error(
    rb_create_fishing_ranges(two, method = "mode", towed = gear),
    "logical"
  )
  expect_error(
    rb_create_fishing_ranges(two, method = "mode", by = "time"),
    "cannot hold"
  )
  expect_error(
    rb_create_fishing_ranges(two, method = "mode", by = "nothing"),
    "must have a column"
  )
  expect_error(
    rb_create_fishing_ranges(two, method = "mode", window_s = -1),
    "window_s"
  )
  dup <- data.frame(vid = c(1L, 1L), speed_min_kn = 1, speed_max_kn = 2)
  expect_error(
    rb_create_fishing_ranges(two, method = "mode", range = dup),
    "one row a group"
  )
  wrong <- data.frame(vid = 1L, speed_min_kn = 3, speed_max_kn = 2)
  expect_error(
    rb_create_fishing_ranges(two, method = "mode", range = wrong),
    "not above"
  )
  expect_error(
    rb_create_fishing_ranges(two[c("vid", "time")], method = "mode"),
    "must have a column `speed`"
  )
})

test_that("a vessel that tows most of the time gets its whole towing speed, told in tenths of a knot or not (issue 2)", {
  for (tow in c(0.55, 0.7, 0.8, 0.9)) {
    n <- 40000 * c((1 - tow) / 3, tow, (1 - tow) * 2 / 3)
    q <- function(k) stats::ppoints(round(n[k]))
    towing <- stats::qnorm(q(2), 2.7, 0.12)
    d <- data.frame(vid = 1L, speed = c(stats::qlnorm(q(1), log(0.3), 0.6), towing, stats::qnorm(q(3), 9.5, 0.8)), towed = TRUE)
    d$time <- as.POSIXct("2018-01-01", tz = "UTC") + 120 * seq_len(nrow(d))
    for (step in c(0.1, 1e-6)) {
      r <- rb_create_fishing_ranges(transform(d, speed = round(speed / step) * step), towed = towed)
      expect_gt(mean(towing >= r$speed_min_kn & towing <= r$speed_max_kn), 0.99)
      expect_lt(r$speed_max_kn, 8)
    }
  }
})
