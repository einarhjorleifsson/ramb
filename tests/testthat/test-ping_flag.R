# rb_flag_ping(): step 0's row in one call, and the rule it needed, one ping at a time (fishycode plan 092 section 13).

t0 <- as.POSIXct("2024-01-01", tz = "UTC")
# a vessel at 6 knots, a ping a minute
track <- function(n = 20, vid = 1, source = "a", from = 0) {
  data.frame(
    vid = vid,
    source = source,
    time = t0 + from + 60 * (seq_len(n) - 1),
    lon = -20,
    lat = 64 + (from / 60 + seq_len(n) - 1) * 0.1 / 60
  )
}

test_that("a clean track keeps every ping; a jump, a run of bad pings and a placeholder go", {
  d <- track()
  expect_true(all(is.na(rb_flag_ping(d)$ping_flag)))
  jump <- d
  jump$lat[5] <- 65
  jump$lat[10:13] <- jump$lat[10:13] + 0.5
  jump[16, c("lon", "lat")] <- 0
  f <- rb_flag_ping(jump)
  expect_equal(which(!is.na(f$ping_flag)), c(5, 10:13, 16))
  expect_equal(f$ping_flag[c(5, 16)], c("impossible", "invalid"))
  expect_equal(f$ping_flag_basis[c(5, 16)], c("track", "recorded"))
})

test_that("the longer track stays, over a silence of any length", {
  # the first ping is the wrong one
  d <- track()
  d$lat[1] <- 66
  expect_equal(which(!is.na(rb_flag_ping(d)$ping_flag)), 1)
  # a day's silence, and the first ping after it is wrong
  d <- rbind(track(10), track(10, from = 86400))
  d$lat[11:20] <- 64.1 + (0:9) * 0.1 / 60
  d$lat[11] <- 66
  expect_equal(which(!is.na(rb_flag_ping(d)$ping_flag)), 11)
})

test_that("a long run of wrong positions far away costs no good ping", {
  # a unit that tells one place off Africa for 8 hours, on a vessel heard for two days: a scan that keeps the wrong place
  # loses the 4 days a vessel would need to come back
  d <- track(2880)
  bad <- 1000:1479
  d[bad, c("lon", "lat")] <- list(5.46, 4.81)
  f <- rb_flag_ping(d)
  expect_equal(which(!is.na(f$ping_flag)), bad)
  # two vessels under one number: the one with the more pings stays
  a <- track(100)
  b <- transform(track(60, source = "b"), time = time + 30, lat = lat + 1)
  f <- rb_flag_ping(rbind(b, a))
  expect_equal(f$source[is.na(f$ping_flag)], rep("a", 100))
})

test_that("the longest track is the longest there is, found by trying every one", {
  # the most pings of a possible track, each ping against all before it
  most <- function(d, kn, dt) {
    f <- rep(1L, nrow(d))
    for (i in seq_len(nrow(d))[-1]) {
      j <- seq_len(i - 1)
      m <- rb_calc_distance(d$lon[j], d$lat[j], rep(d$lon[i], i - 1), rep(d$lat[i], i - 1))
      ok <- m <= kn * 0.514444 * pmax(as.numeric(d$time[i]) - as.numeric(d$time[j]), dt)
      f[i] <- 1L + max(0L, f[j][ok])
    }
    max(f)
  }
  withr::with_seed(1, {
    for (k in 1:40) {
      n <- 120
      d <- data.frame(vid = 1, time = t0 + sort(sample(6 * 3600, n)), lon = -20 + cumsum(rnorm(n, 0, 0.02)), lat = 64)
      w <- sample(n, 50)
      d$lat[w] <- d$lat[w] + runif(50, -1, 1)
      f <- rb_flag_ping_impossible(d, "longest", kn_max = 20, min_dt_s = 1)
      s <- d[is.na(f$ping_flag), ]
      expect_equal(nrow(s), most(d, 20, 1))
      leg <- rb_calc_distance(s$lon[-nrow(s)], s$lat[-nrow(s)], s$lon[-1], s$lat[-1])
      expect_true(all(leg <= 20 * 0.514444 * pmax(diff(as.numeric(s$time)), 1)))
    }
  })
})

test_that("the longest track takes its two values alone, and leaves what has no place or time", {
  d <- track()
  d$lat[5] <- 66
  d$lon[9] <- NA
  d$time[12] <- NA
  f <- rb_flag_ping_impossible(d, "longest", kn_max = 40)
  expect_equal(which(!is.na(f$ping_flag)), 5)
  expect_equal(f$ping_flag[5], "impossible")
  expect_error(rb_flag_ping_impossible(d, "longest", max_gap_s = 3600), "`max_gap_s`")
  expect_error(rb_flag_ping_impossible(d, "longest", feed = source, noise_nm = 0.3), "`noise_nm`")
  expect_error(rb_flag_ping_impossible(d, "longest", vote_n = 5), "`vote_n`")
  expect_error(rb_flag_ping_impossible(d, "longest", anchor = "vote"), "`anchor")
  # an empty table, and one ping
  expect_equal(nrow(rb_flag_ping(d[0, ])), 0)
  expect_true(is.na(rb_flag_ping(d[1, ])$ping_flag))
})

test_that("two sources a few seconds and some hundred metres apart are one track", {
  a <- track()
  b <- transform(track(source = "b"), time = time + 7, lat = lat + 0.003)
  d <- rbind(a, b)
  expect_true(all(is.na(
    rb_flag_ping(d, feed = source, priority = c("a", "b"))$ping_flag
  )))
  # read with a leg's own time, the same track is all jumps
  expect_gt(
    sum(
      !is.na(
        rb_flag_ping(
          d,
          feed = source,
          priority = c("a", "b"),
          min_dt_s = 1
        )$ping_flag
      )
    ),
    5
  )
})

test_that("of two pings at one time the first source's stays, unless the track says it is wrong", {
  a <- track()
  b <- transform(track(source = "b"), lat = lat + 0.0001)
  d <- rbind(b, a)
  f <- rb_flag_ping(d, feed = source, priority = c("a", "b"))
  expect_equal(f$source[is.na(f$ping_flag)], rep("a", 20))
  expect_equal(unique(f$ping_flag[f$source == "b"]), "duplicate")
  expect_equal(unique(f$ping_flag_basis[f$source == "b"]), "priority")
  f <- rb_flag_ping(d, feed = source, priority = c("b", "a"))
  expect_equal(f$source[is.na(f$ping_flag)], rep("b", 20))
  # the first source's ping is 50 km off: the track decides, not the order
  d$lat[d$source == "a"][7] <- 64.5
  f <- rb_flag_ping(d, feed = source, priority = c("a", "b"))
  at <- f$time == t0 + 360
  expect_true(is.na(f$ping_flag[at & f$source == "b"]))
  expect_equal(f$ping_flag[at & f$source == "a"], "impossible")
})

test_that("a vessel never holds two usable pings at one time, whatever is put in", {
  d <- rbind(track(), track(), track(vid = 2), track(source = "c"))
  f <- rb_flag_ping(d, feed = source, priority = "a")
  k <- f[is.na(f$ping_flag), c("vid", "time")]
  expect_equal(anyDuplicated(k), 0L)
  expect_equal(nrow(k), 40)
  # two alike in one source: nothing decides between them
  expect_equal(sum(f$ping_flag_basis %in% "none"), 20)
  # one source needs no name and no order
  expect_equal(sum(is.na(rb_flag_ping(track())$ping_flag)), 20)
  expect_equal(
    sum(is.na(rb_flag_ping(rbind(track(), track()))$ping_flag)),
    20
  )
})

test_that("a data frame and a lazy table give the same flags, in any order of rows, under any names", {
  p <- as.data.frame(dplyr::collect(rb_read_example("dansk_planted")))
  p <- p[p$rate_s == 360 & p$vessel %in% c("EX_1", "EX_6", "EX_14"), ]
  f <- rb_flag_ping(p, feed = feed, priority = c("a", "b"))
  expect_equal(f$.rid, p$.rid)
  s <- p[rev(seq_len(nrow(p))), ]
  g <- rb_flag_ping(s, feed = feed, priority = c("a", "b"))
  expect_equal(g$ping_flag[match(f$.rid, g$.rid)], f$ping_flag)
  l <- dplyr::collect(rb_flag_ping(
    as_lazy(p),
    feed = feed,
    priority = c("a", "b"),
    batch_pings = 500
  ))
  l <- l[match(f$.rid, l$.rid), ]
  expect_equal(l$ping_flag, f$ping_flag)
  expect_equal(l$ping_flag_basis, f$ping_flag_basis)
  q <- dplyr::rename(p, boat = vid, when = time, x = lon, y = lat, src = feed)
  h <- rb_flag_ping(
    q,
    feed = src,
    priority = c("a", "b"),
    vid = boat,
    time = when,
    lon = x,
    lat = y
  )
  expect_equal(h$ping_flag, f$ping_flag)
  expect_equal(names(h)[seq_along(q)], names(q))
})

test_that("it is the three flaggers in order, and scores as its help page says", {
  d <- as.data.frame(dplyr::collect(rb_read_example("dansk_truth")))
  # its column `feed` is not the source here: `stream` is
  expect_true("feed" %in% names(d))
  expect_warning(
    f <- rb_flag_ping(d, feed = stream, priority = sort(unique(d$stream))),
    "rb_flag_ping\\(\\) compares"
  )
  expect_equal(names(f)[seq_along(d)], names(d))
  d$feed <- NULL
  three <- suppressWarnings(
    d |>
      rb_flag_ping_invalid() |>
      rb_flag_ping_impossible(
        method = "longest",
        kn_max = 40,
        min_dt_s = 60
      ) |>
      rb_flag_ping_duplicate(
        feed = stream,
        priority = sort(unique(d$stream)),
        method = "same_time"
      )
  )
  expect_equal(f$ping_flag, three$ping_flag)
  i <- d$rate_s == 60 & d$lon != d$lat
  hit <- f$ping_flag %in% "impossible"
  expect_equal(
    round(100 * mean(hit[i & d$expect == "flag position"])),
    47
  )
  expect_lt(1e4 * mean(hit[i & d$expect == "keep"]), 8)
  # at a ping every 6 minutes too
  i <- d$rate_s == 360 & d$lon != d$lat
  expect_equal(round(100 * mean(hit[i & d$expect == "flag position"])), 35)
  expect_lt(1e4 * mean(hit[i & d$expect == "keep"]), 25)
})

test_that("wrong use is told: no order for several sources, values out of range, a rule's columns with the other", {
  d <- rbind(track(), track(source = "b"))
  expect_error(rb_flag_ping(d, feed = source), "`priority` is required")
  expect_error(
    rb_flag_ping(as_lazy(d), feed = source),
    "`priority` is required"
  )
  expect_error(rb_flag_ping(d, kn_max = 0), "`kn_max`")
  expect_error(rb_flag_ping(d, min_dt_s = NA), "`min_dt_s`")
  expect_error(rb_flag_ping(d[, -3]), "must have a column")
  d$speed <- 1
  expect_error(
    rb_flag_ping_duplicate(
      d,
      feed = source,
      priority = c("a", "b"),
      speed = speed,
      method = "same_time"
    ),
    "same_time"
  )
})

test_that("a ping flagged before stays as it was and is no part of the track", {
  d <- track()
  d$lat[5] <- 65
  d$ping_flag <- NA_character_
  d$ping_flag[5] <- "by hand"
  f <- rb_flag_ping(d)
  expect_equal(f$ping_flag[5], "by hand")
  expect_true(all(is.na(f$ping_flag[-5])))
})

test_that("evidence = TRUE adds the legs of each impossible ping, and changes no flag", {
  d <- rbind(track(), transform(track(source = "b"), time = time + 20))
  d$lat[5] <- 65
  d[8, c("lon", "lat")] <- 0
  # a table may hold a column `feed` that is not the source
  d$feed <- "mine"
  p <- c("a", "b")
  f <- rb_flag_ping(d, feed = source, priority = p)
  e <- rb_flag_ping(d, feed = source, priority = p, evidence = TRUE)
  expect_equal(e[names(f)], f)
  ev <- setdiff(names(e), names(f))
  expect_setequal(ev, .rb_evidence_cols(TRUE))
  # the jump alone has legs, to the two pings either side of it, both the other source's
  expect_equal(which(!is.na(e$ping_flag_side)), 5)
  expect_equal(e$ping_flag_side[5], "both")
  expect_equal(c(e$ping_flag_prev_feed[5], e$ping_flag_next_feed[5]), c("b", "b"))
  expect_equal(c(e$ping_flag_prev_dt_s[5], e$ping_flag_next_dt_s[5]), c(40, 20))
  # no source named: the same without the sources' names
  one <- rb_flag_ping(track(), evidence = TRUE)
  expect_setequal(setdiff(names(one), names(rb_flag_ping(track()))), .rb_evidence_cols(FALSE))
  # a lazy table gives the same
  d$.rid <- seq_len(nrow(d))
  l <- as.data.frame(dplyr::collect(rb_flag_ping(as_lazy(d), feed = source, priority = p, batch_pings = 15, evidence = TRUE)))
  l <- l[order(l$.rid), ]
  expect_equal(l$ping_flag, e$ping_flag)
  expect_equal(l[ev], e[ev], ignore_attr = TRUE)
  expect_error(rb_flag_ping(d, feed = source, priority = p, evidence = NA), "`evidence`")
})
