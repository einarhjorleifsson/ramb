# The clocks in one call (ping_clock.R): rb_add_ping_clock() against the four steps run by hand, on tracks made to a
# known lag and on the fixture of receipts (helper-clock-faults.R).

# One vessel moving east along 64 N: the reference "a", and "b" whose clock runs `lag` seconds late.
one_clock_track <- function(lag = 30, vid = 1L, speed = TRUE) {
  t0 <- as.POSIXct("2024-03-01", tz = "UTC")
  pos <- function(s) {
    -20 + 10 * 1852 / 3600 * s / (6371000 * pi / 180 * cos(64 * pi / 180))
  }
  ta <- seq(0, by = 60, length.out = 120)
  tb <- seq(5, max(ta), by = 37)
  d <- rbind(
    data.frame(
      vid = vid,
      time = t0 + ta,
      lon = pos(ta),
      lat = 64,
      speed = 10,
      stream = "a"
    ),
    data.frame(
      vid = vid,
      time = t0 + tb,
      lon = pos(tb - lag),
      lat = 64,
      speed = 10,
      stream = "b"
    )
  )
  d <- d[order(d$time), ]
  rownames(d) <- NULL
  if (!speed) {
    d$speed <- NULL
  }
  d
}

test_that("rb_add_ping_clock() moves a late stream onto the reference's clock, as the steps by hand do", {
  d <- one_clock_track(30)
  h <- rb_add_ping_clock(d, reference = "a")
  expect_named(h, c(names(d), "time_delivered", "lag_s", "lag_basis"))
  expect_equal(h$time_delivered, d$time)
  expect_equal(unique(h$lag_basis[h$stream == "a"]), "none")
  # a ping of "b" at the place of one of "a" is a copy, and has its own lag; the others their stream's
  expect_setequal(unique(h$lag_basis[h$stream == "b"]), c("measured", "copy"))
  expect_equal(unique(h$lag_s[h$stream == "b"]), 30)
  expect_equal(h$time, d$time - ifelse(d$stream == "b", 30, 0))
  # the steps by hand
  lags <- rb_create_ping_lags(d, reference = "a")
  by_hand <- rb_add_ping_own_lag(
    d,
    reference = "a",
    method = "copy",
    streams = "b"
  ) |>
    rb_add_ping_time(lags = lags)
  expect_equal(h, by_hand[names(h)])
  # a lazy table gives the same, and the rows come back in the order given
  l <- dplyr::collect(rb_add_ping_clock(as_lazy(d), reference = "a"))
  l <- as.data.frame(dplyr::arrange(l, time_delivered, stream))
  expect_equal(
    l[names(h)],
    as.data.frame(dplyr::arrange(h, time_delivered, stream)),
    ignore_attr = TRUE
  )
  s <- d[rev(seq_len(nrow(d))), ]
  expect_equal(rb_add_ping_clock(s, reference = "a")$time_delivered, s$time)
})

test_that("rb_add_ping_clock() measures by the track where no speed is recorded", {
  d <- one_clock_track(60, speed = FALSE)
  h <- rb_add_ping_clock(d, reference = "a")
  expect_equal(unique(h$lag_basis[h$stream == "b"]), "measured")
  expect_lt(abs(unique(h$lag_s[h$stream == "b"]) - 60), 3)
  expect_named(h, c(names(d), "time_delivered", "lag_s", "lag_basis"))
})

test_that("rb_add_ping_clock() leaves a stream that is not judged, and a vessel with one stream", {
  d <- rbind(
    one_clock_track(30),
    transform(one_clock_track(30, vid = 2L), stream = "a")
  )
  h <- rb_add_ping_clock(d, reference = "a", streams = "a")
  expect_equal(unique(h$lag_basis[h$stream == "b"]), "unmeasured")
  expect_equal(h$time, d$time)
  g <- rb_add_ping_clock(d, reference = "a")
  expect_equal(unique(g$lag_basis[g$vid == 2]), "none")
  expect_equal(unique(g$lag_s[g$vid == 1 & g$stream == "b"]), 30)
})

test_that("rb_add_ping_clock() reads a unit's clock from its receipt, as the steps by hand do", {
  d <- clock_faults()
  d$receipt[d$stream != "vms"] <- as.POSIXct(NA)
  keep <- c("vid", "stream", "mid", "time", "lon", "lat", "speed", "receipt")
  d <- d[d$vid %in% c(1, 5, 6), intersect(keep, names(d))]
  h <- rb_add_ping_clock(d, reference = "ais", receipt = receipt, unit = mid)
  expect_equal(unique(h$lag_basis[h$stream == "vms"]), "receipt")
  expect_equal(unique(h$lag_basis[h$stream == "ais"]), "none")
  # the fast clock of vessel 6 (300 s) is taken off, and the vessel on time is left
  expect_lt(abs(median(h$lag_s[h$vid == 6 & h$stream == "vms"]) - 300), 30)
  expect_lt(abs(median(h$lag_s[h$vid == 1 & h$stream == "vms"])), 30)
  # by hand: the lag of the pings the units stamped, the usual lag from it, then the two steps
  own <- d[
    d$stream == "ais" | (!is.na(d$receipt) & d$receipt != d$time),
    c("vid", "time", "lon", "lat", "stream")
  ]
  trk <- rb_create_ping_lags(
    own,
    reference = "ais",
    method = "track",
    min_pairs = 10
  )
  trk <- trk[trk$stream == "vms", ]
  ok <- trk[trk$outcome %in% c("aligned", "offset") & abs(trk$lag_s) <= 180, ]
  usual <- data.frame(
    stream = "vms",
    period = as.Date("2024-01-01"),
    lag_s = median(ok$lag_s)
  )
  lags <- rb_create_ping_lags(d, reference = "ais")
  lags <- rbind(lags[lags$stream != "vms", ], trk)
  by_hand <- rb_add_ping_own_lag(
    d,
    reference = "ais",
    method = c("copy", "receipt"),
    streams = "vms",
    receipt = receipt,
    unit = mid,
    lag_usual = usual
  ) |>
    rb_add_ping_time(lags = lags)
  expect_equal(h, by_hand[names(h)])
})

test_that("rb_add_ping_clock() runs where every stream is a reference: the receipt alone", {
  d <- clock_faults()
  d$receipt[d$stream != "vms"] <- as.POSIXct(NA)
  d <- d[
    d$vid %in% c(1:4, 6),
    c("vid", "stream", "mid", "time", "lon", "lat", "speed", "receipt")
  ]
  h <- rb_add_ping_clock(
    d,
    reference = c("ais", "vms"),
    receipt = receipt,
    unit = mid
  )
  expect_equal(unique(h$lag_basis[h$stream == "vms"]), "receipt")
  expect_lt(abs(median(h$lag_s[h$vid == 6 & h$stream == "vms"]) - 300), 30)
  g <- rb_add_ping_clock(d, reference = "ais", receipt = receipt, unit = mid)
  expect_equal(h$time, g$time)
})

test_that("rb_add_ping_clock() says what is wrong with its input", {
  d <- one_clock_track(30)
  expect_error(rb_add_ping_clock(d), "reference")
  expect_error(rb_add_ping_clock(d, reference = "z"), "not in `x`")
  expect_error(rb_add_ping_clock(d, reference = "a", period = NULL), "period")
  expect_error(
    rb_add_ping_clock(d[names(d) != "stream"], reference = "a"),
    "stream"
  )
  h <- rb_add_ping_clock(d, reference = "a")
  expect_error(rb_add_ping_clock(h, reference = "a"), "already")
})
