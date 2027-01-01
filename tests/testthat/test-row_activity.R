# rb_activity() and the voyage model behind it (voyage_parts.R). The model's tests came with it from fishymodel.

# an invented trip, a ping a minute: out, the trawl set, towed and hauled as often as asked, and home
mk_voyage <- function(
  tows = 1,
  vid = 1L,
  voyage = 1L,
  seed = 1,
  tow_min = 120,
  day = 0,
  gear = "OTB"
) {
  withr::local_seed(seed)
  min <- c(60, rep(c(10, tow_min, 12), tows), 60)
  kn <- rep(c(9, rep(c(4.5, 3, 1.2), tows), 9), min)
  d <- data.frame(
    vid = vid,
    voyage_id = voyage,
    gear = gear,
    time = as.POSIXct("2024-06-01", tz = "UTC") +
      86400 * day +
      60 * seq_along(kn),
    speed = kn * exp(rnorm(length(kn), 0, .08)),
    truth = rep(
      c("steaming", rep(c("setting", "towing", "hauling"), tows), "steaming"),
      min
    )
  )
  d$lon <- -20 + cumsum(d$speed) / 60 / 26.3
  d$lat <- 64
  d
}

test_that("a trawl voyage gets its words, sections and fishing, in the order it came", {
  d <- rbind(mk_voyage(3), mk_voyage(1, vid = 2L, seed = 2))
  r <- rb_activity(d)
  expect_equal(r[names(d)], d)
  expect_gt(mean(r$activity == d$truth), .97)
  expect_equal(
    unique(r$section[r$vid == 1]),
    c("outbound", "operation", "homebound")
  )
  expect_equal(sum(rle(r$activity[r$vid == 1])$values == "towing"), 3)
  expect_identical(r$fishing, r$activity == "towing")
  expect_true(all(r$activity_basis == "voyage" & r$fishing_basis == "voyage"))
  # shuffled, lazy, and each vessel alone
  d$i <- seq_len(nrow(d))
  mixed <- d[withr::with_seed(1, sample(nrow(d))), ]
  expect_identical(rb_activity(mixed)$activity, r$activity[mixed$i])
  z <- as.data.frame(dplyr::collect(rb_activity(as_lazy(d))))
  expect_identical(z$activity[order(z$i)], r$activity)
  expect_identical(
    rb_activity(d[d$vid == 1, ])$activity,
    r$activity[d$vid == 1]
  )
})

test_that("short tows and long ones are both found, by the same boat, and no speed is asked for", {
  d <- rbind(
    mk_voyage(6, tow_min = 25),
    mk_voyage(2, voyage = 2L, tow_min = 600, seed = 2, day = 5)
  )
  r <- rb_activity(d)
  tows <- function(v) sum(rle(r$activity[r$voyage_id == v])$values == "towing")
  expect_equal(c(tows(1), tows(2)), c(6, 2))
  # the same boat at half the speed: the range follows it
  slow <- transform(d, speed = speed / 2)
  expect_gt(mean(rb_activity(slow)$activity == d$truth), .95)
  expect_false(any(c("speed", "range") %in% names(formals(rb_activity))))
})

test_that("a trawler lying at a speed of 0 is waiting, not towing", {
  d <- mk_voyage(2)
  e <- which(d$truth == "towing")[120] # the end of the first tow: the boat then lies for six hours
  lying <- d[rep(e, 360), ]
  lying$speed <- 0
  lying$truth <- "waiting"
  d <- rbind(d[1:e, ], lying, d[-(1:e), ])
  d$time <- d$time[1] + 60 * (seq_len(nrow(d)) - 1)
  r <- rb_activity(d)
  expect_gt(mean(r$activity[d$truth == "waiting"] == "waiting"), .95)
})

test_that("an operation with towed gear holds a tow", {
  # slowing down on the way home, as if to shoot and to haul, with no tow between
  d <- mk_voyage(2)
  slow <- d[rep(nrow(d), 90), ]
  slow$speed <- rep(c(4.5, 1.2, 9), c(10, 30, 50))
  slow$time <- slow$time + 60 * seq_len(90)
  slow$lon <- slow$lon + cumsum(slow$speed) / 60 / 26.3
  r <- rb_activity(rbind(d, slow))
  expect_identical(unique(utils::tail(r$section, 90)), "homebound")
  expect_false(any(utils::tail(r$fishing, 90)))
  expect_equal(sum(rle(r$activity)$values == "towing"), 2)
  # a ping stands for the time to the next one of its voyage
  operation <- c(FALSE, TRUE, TRUE, TRUE, TRUE, FALSE)
  towing <- c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE)
  e <- 600 * 0:5
  none <- function(voyage, minutes) {
    which(.rb_vp_no_tow(voyage, e, operation, towing, minutes))
  }
  expect_equal(none(rep(1, 6), 20), integer())
  expect_equal(none(rep(1, 6), 21), 2:5)
  expect_equal(none(c(1, 1, 2, 2, 2, 2), 5), 2)
})

test_that("a midwater trawler searching as fast as it tows is not fishing", {
  min <- c(60, 240, 30, 180, 90, 60)
  kn <- rep(c(11, 4, 3, 4, 2, 11), min)
  steady <- rep(c(.08, .35, .3, .05, .3, .08), min)
  truth <- rep(c("away", "searching", "shot", "tow", "hauled", "home"), min)
  d <- data.frame(
    vid = 1L,
    voyage_id = 1L,
    gear = "OTM",
    time = as.POSIXct("2024-06-01", tz = "UTC") + 60 * seq_along(kn),
    speed = withr::with_seed(1, kn * exp(rnorm(length(kn), 0, steady)))
  )
  d$lon <- -20 + cumsum(d$speed) / 60 / 26.3
  d$lat <- 64
  r <- rb_activity(d)
  expect_gt(mean(r$fishing[truth == "tow"]), .95)
  expect_lt(mean(r$fishing[truth == "searching"]), .05)
})

test_that("how far from port a ping is speaks only where the voyage runs from port to port", {
  # out 10 km, back to 4, and a second voyage that never leaves the harbour
  d <- data.frame(
    voyage_id = rep(1:2, c(5, 2)),
    lon = 0,
    lat = 60 + c(0, 5, 10, 4, 0, 0, .1) / 111.2
  )
  # 0, 5, 10, 4 and 0 km of 10; and 100 m is none of the half kilometre that is the least
  expect_equal(.rb_vp_reach_class(d), c(1, 5, 8, 5, 1, 1, 1))
  d$ported <- rep(c(TRUE, FALSE), c(5, 2))
  expect_equal(.rb_vp_reach_class(d), c(1, 5, 8, 5, 1, NA, NA))
  for (g in .rb_kinds_whole) {
    parts <- .rb_voyage_table(g)$parts$part
    expect_setequal(rownames(.rb_vp_reach[[g]]), parts)
    expect_equal(ncol(.rb_vp_reach[[g]]), 8)
  }
  # the way out is 30 km and the tow another 11: 20 minutes at a tow's speed near port, and as long far out
  kn <- c(rep(3, 40), rep(9, 110), rep(3, 120), rep(1.2, 12), rep(9, 130))
  d <- data.frame(
    vid = 1,
    voyage_id = 1,
    gear = "OTB",
    time = as.POSIXct("2024-06-01", tz = "UTC") + 60 * seq_along(kn),
    speed = kn,
    lat = 64,
    lon = -20 + cumsum(kn * rep(c(1, -1), c(282, 130))) / 60 / 26.3
  )
  near <- 1:40
  towing <- function(...) {
    r <- rb_activity(cbind(d, ...))
    sum(r$activity[near] == "towing")
  }
  known <- towing(voyage_basis = "port_calls")
  expect_equal(towing(), known)
  silent <- towing(voyage_basis = "open_start")
  expect_equal(towing(voyage_basis = NA_character_), silent)
  expect_lte(known, silent)
})

test_that("voyage_turn_cpp() measures the turn over five minutes either side", {
  # ten minutes north, then ten east, a ping a minute, 100 m a minute; then the next voyage, straight
  x <- c(rep(0, 11), 100 * 1:10, 0, 100, 200)
  y <- c(100 * 0:10, rep(1000, 10), 0, 0, 0)
  v <- rep(1:2, c(21, 3))
  e <- 60 * seq_along(x)
  r <- voyage_turn_cpp(e, x, y, v, 300, 60, 3600)
  expect_equal(r[11], 90)
  expect_equal(r[c(2, 6, 16, 20, 23)], rep(0, 5))
  expect_true(all(is.na(r[c(1, 21, 22, 24)])))
  # by the definition itself, on an uneven track
  withr::local_seed(4)
  n <- 300
  e <- cumsum(sample(c(20, 60, 200, 900, 5000), n, TRUE))
  x <- cumsum(rnorm(n, 0, 80))
  y <- cumsum(rnorm(n, 0, 80))
  v <- rep(1:3, each = 100)
  plain <- vapply(
    seq_len(n),
    function(i) {
      b <- which(v == v[i] & seq_len(n) < i)
      f <- which(v == v[i] & seq_len(n) > i)
      if (!length(b) || !length(f)) {
        return(NA_real_)
      }
      a <- if (any(e[b] <= e[i] - 300)) max(b[e[b] <= e[i] - 300]) else min(b)
      z <- if (any(e[f] >= e[i] + 300)) min(f[e[f] >= e[i] + 300]) else max(f)
      u <- c(x[i] - x[a], y[i] - y[a])
      w <- c(x[z] - x[i], y[z] - y[i])
      if (min(sqrt(sum(u^2)), sqrt(sum(w^2))) < 60 || max(e[i] - e[a], e[z] - e[i]) > 3600) {
        return(NA_real_)
      }
      acos(max(-1, min(1, sum(u * w) / sqrt(sum(u^2) * sum(w^2))))) * 180 / pi
    },
    0
  )
  expect_equal(voyage_turn_cpp(e, x, y, v, 300, 60, 3600), plain, tolerance = 1e-5)
  # a boat's own turning: more often seen in a part than in the others is above 0, and no class is impossible
  says <- .rb_vp_own_turns(
    c(rep(1, 200), rep(7, 200), NA),
    c(rep("running", 200), rep("towing", 200), "towing"),
    c("running", "towing", "lying")
  )
  expect_gt(says["running", 1], 0)
  expect_gt(says["towing", 7], 0)
  expect_true(all(is.finite(says)))
  expect_equal(colMeans(says), rep(0, 7))
})

test_that("a seine fishes from when its net goes out until the ropes are closed", {
  e <- 60 * c(0:9, 20)
  setting <- c(FALSE, rep(TRUE, 5), FALSE, TRUE, TRUE, FALSE, TRUE)
  # by time and not by pings, each setting for itself, and a setting of one ping whole
  expect_equal(
    which(.rb_net_is_out(rep(1, 11), e, setting)),
    c(4, 5, 6, 9, 11)
  )
  expect_equal(which(.rb_net_is_out(c(1, 1, 2, 2), 1:4, rep(TRUE, 4))), c(2, 4))
  d <- mk_voyage(3, gear = "SDN")
  r <- rb_activity(d)
  expect_true(all(r$fishing[r$activity == "towing"]))
  expect_false(any(r$fishing[
    r$activity %in% c("hauling", "steaming", "waiting")
  ]))
})

test_that("flagged pings, port, no speed, no gear and an answer given are each told apart", {
  d <- mk_voyage(1)
  d$ping_flag <- NA_character_
  d$ping_flag[100] <- "impossible"
  d$voyage_id[1:5] <- NA
  d$speed[101] <- NA
  d$fishing <- NA
  d$fishing[102] <- FALSE
  r <- rb_activity(d)
  expect_true(all(is.na(r[
    100,
    c("activity", "activity_basis", "section", "fishing", "fishing_basis")
  ])))
  expect_equal(unique(r$fishing_basis[1:5]), "in_port")
  expect_false(any(r$fishing[1:5]))
  expect_true(all(is.na(r$activity_basis[1:5])))
  expect_equal(
    c(r$activity_basis[101], r$fishing_basis[101]),
    c("none", "none")
  )
  expect_identical(r$fishing[102], FALSE)
  expect_equal(r$fishing_basis[102], "given")
  expect_equal(r$activity[102], "towing")
  d$gear <- NA
  expect_true(all(rb_activity(d)$activity_basis[-(1:5)] %in% c("none", NA)))
  expect_error(rb_activity(r), "already has")
  expect_error(rb_activity(d["vid"]), "time")
  expect_error(rb_activity(transform(d, fishing = 1)), "TRUE, FALSE or NA")
  expect_equal(nrow(rb_activity(d[0, ])), 0)
})

test_that("the kind of gear: ICES codes, metiers, the words, or a table of the user's own", {
  d <- mk_voyage(1)
  a <- rb_activity(d)$activity
  for (g in c("OTB_DEF_>=120_0_0", "trawl", "TBB")) {
    expect_identical(rb_activity(transform(d, gear = g))$activity, a, info = g)
  }
  expect_identical(
    rb_activity(
      transform(d, gear = 6L),
      data.frame(gear = 6L, gear_class = "trawl")
    )$activity,
    a
  )
  expect_warning(
    r <- rb_activity(transform(d, gear = "XYZ")),
    "not known for: XYZ"
  )
  expect_true(all(
    is.na(r$activity) & is.na(r$fishing) & r$activity_basis == "none"
  ))
  # a purse seine is known, and nothing here can read it: no warning, undecided
  expect_no_warning(r <- rb_activity(transform(d, gear = "PS")))
  expect_true(all(is.na(r$fishing)))
  expect_error(
    rb_activity(d, data.frame(gear = "OTB", gear_class = "towed")),
    "must be one of"
  )
  expect_error(
    rb_activity(d, data.frame(gear = "OTB", gear_class = c("trawl", "line"))),
    "one row for each"
  )
  expect_error(rb_activity(d, data.frame(gear = "OTB")), "gear_class")
})

test_that("a line is set where it is hauled, and nets likewise a day later", {
  withr::local_seed(4)
  # out and back along one line of ten miles: set at 6 knots, wait, hauled at 1.5
  kn <- rep(c(10, 6, .3, 1.5, 10), c(60, 100, 120, 400, 60)) *
    exp(rnorm(740, 0, .06))
  dir <- rep(c(1, 1, 0, -1, 1), c(60, 100, 120, 400, 60))
  t0 <- as.POSIXct("2024-06-01", tz = "UTC")
  d <- data.frame(
    vid = 1,
    voyage_id = 1,
    gear = "LLS",
    time = t0 + 60 * seq_along(kn),
    speed = kn,
    lon = cumsum(kn * dir) / 3600,
    lat = 0
  )
  r <- rb_activity(d)
  expect_gt(mean(r$activity[70:150] == "setting"), .9)
  expect_gt(mean(r$activity[300:660] == "hauling"), .9)
  expect_true(
    all(r$fishing[r$activity == "hauling"]) &&
      !any(r$fishing[r$activity == "setting"])
  )

  # nets: one voyage sets along a track, the next hauls there a day later
  set <- data.frame(
    voyage_id = 1,
    time = t0 + 60 * 1:120,
    speed = rep(6, 120) * exp(rnorm(120, 0, .06))
  )
  set$lon <- .1 + cumsum(set$speed) / 3600
  haul <- data.frame(
    voyage_id = 2,
    time = t0 + 86400 + 60 * 1:480,
    speed = rep(c(8, .8, 8), c(60, 360, 60)) * exp(rnorm(480, 0, .06))
  )
  haul$lon <- .1 +
    c(
      seq(-.13, 0, length.out = 60),
      seq(0, .08, length.out = 360),
      seq(.08, -.13, length.out = 60)
    )
  n <- rb_activity(cbind(rbind(set, haul), vid = 1, lat = 0, gear = "GNS"))
  expect_gt(mean(n$activity[1:40] == "setting"), .9)
  expect_gt(mean(n$activity[121 + 70:350] == "hauling"), .9)
  expect_true(all(n$activity_basis == "voyage"))
  expect_true(all(n$section[1:40] == "operation"))
  j <- rb_activity(transform(cbind(haul, vid = 1, lat = 0), gear = "LHM"))
  expect_setequal(j$activity, c("jigging", "steaming"))
  expect_identical(j$fishing, j$activity == "jigging")
  expect_true(all(j$activity_basis == "speed"))
})

test_that("a net boat that lies still where it set its nets is hauling, and away from them waiting", {
  # a day after the setting: half the nets hauled, a stop of an hour, the other half, then an hour's stop 5 miles off
  t0 <- as.POSIXct("2024-06-01", tz = "UTC")
  set <- data.frame(voyage_id = 1, time = t0 + 60 * 1:120, speed = 6)
  set$lon <- .1 + cumsum(set$speed) / 3600
  kn <- rep(c(8, .8, .1, .8, 8, .1, 8), c(60, 120, 60, 120, 40, 60, 60))
  haul <- data.frame(
    voyage_id = 2,
    time = t0 + 86400 + 60 * seq_along(kn),
    speed = kn
  )
  haul$lon <- .1 + cumsum(kn / 3600) - 60 * 8 / 3600
  haul$lat <- pmax(0, cumsum(ifelse(seq_along(kn) > 360, kn, 0))) / 3600
  d <- cbind(rbind(cbind(set, lat = 0), haul), vid = 1, gear = "GNS")
  d$speed <- d$speed * withr::with_seed(1, exp(rnorm(nrow(d), 0, .06)))
  stop_at <- 120 + 185:235
  stop_off <- 120 + 405:455
  r <- rb_activity(d)
  expect_true(all(r$activity[stop_at] == "hauling"))
  expect_true(all(r$activity[stop_off] == "waiting"))
  expect_identical(r$fishing[c(stop_at, stop_off)], rep(c(TRUE, FALSE), each = 51))
  # the setting not in the data: nothing says where the nets are
  expect_true(all(rb_activity(d[d$voyage_id == 2, ])$activity[stop_off - 120] == "waiting"))
})

test_that("ground run at speed is told within its distance and its hours, between the pings too", {
  # 2 km eastward in 10 minutes, then lying 200 m north of the middle of it
  ran <- function(hours, north = 200, minutes = 10) {
    d <- data.frame(
      e = c(0, 60 * minutes, 3600 * hours),
      lon = c(0, 2000, 1000) / 111200,
      lat = c(0, 0, north) / 111200,
      speed = c(6.5, 6.5, .1)
    )
    .rb_vp_ran_before(d)[3]
  }
  expect_true(ran(24))
  expect_false(ran(3))
  expect_false(ran(121))
  expect_false(ran(24, north = 400))
  # pings too far apart to say what lay between them
  expect_false(ran(24, minutes = 20))
  expect_identical(.rb_vp_ran_before(data.frame(e = 1:3, lon = 0, lat = 0, speed = 1)), rep(FALSE, 3))
})

test_that("a boat that shows no fishing speed takes the others', and the folder holds the speeds", {
  d <- do.call(rbind, lapply(1:6, function(v) mk_voyage(2, vid = v, seed = v)))
  few <- mk_voyage(1, vid = 7L, seed = 7)[seq(1, 262, by = 5), ]
  dir <- withr::local_tempdir()
  r <- rb_activity(rbind(d, few), save_to = dir)
  g <- as.data.frame(dplyr::collect(rb_read_parquet(file.path(
    dir,
    "fishing_range.parquet"
  ))))
  expect_equal(g$range_basis, c(rep("own", 6), "others"))
  expect_equal(g$speed_max[7], stats::median(g$speed_max[1:6]))
  expect_equal(g$work_kn, rep(3, 7), tolerance = .1)
  expect_equal(g$cruising_kn[1:6], rep(9, 6), tolerance = .1)
  expect_gt(mean(r$activity[r$vid == 7] == few$truth), .85)
  # alone it has no speed to go by, and is undecided
  a <- rb_activity(few)
  expect_true(all(is.na(a$fishing) & a$activity_basis == "none"))
})

test_that("voyage_path_cpp() finds the best of every possible sequence", {
  withr::local_seed(3)
  for (i in 1:50) {
    n <- 5
    K <- 3
    E <- matrix(rnorm(n * K), n)
    P <- lapply(1:2, function(g) log(prop.table(matrix(runif(K * K), K), 1)))
    gap <- sample(0:1, n, TRUE)
    first <- c(TRUE, FALSE, FALSE, i %% 2 == 0, FALSE)
    start <- log(runif(K))
    all <- as.matrix(expand.grid(rep(list(1:K), n)))
    score <- apply(all, 1, function(s) {
      sum(E[cbind(1:n, s)]) +
        sum(vapply(
          1:n,
          function(t) {
            if (first[t]) start[s[t]] else P[[gap[t] + 1]][s[t - 1], s[t]]
          },
          0
        ))
    })
    expect_equal(
      voyage_path_cpp(E, gap, P, first, start) + 1,
      unname(all[which.max(score), ])
    )
  }
})

test_that("voyage_likelihood_cpp() sums over every possible sequence, voyage by voyage", {
  withr::local_seed(5)
  n <- 6
  K <- 3
  E <- matrix(rnorm(n * K), n)
  P <- lapply(1:2, function(g) log(prop.table(matrix(runif(K * K), K), 1)))
  gap <- c(0L, 1L, 0L, 0L, 1L, 1L)
  start <- log(c(.2, .5, .3))
  one <- function(i) {
    all <- as.matrix(expand.grid(rep(list(1:K), length(i))))
    log(sum(apply(all, 1, function(s) {
      exp(
        sum(E[cbind(i, s)]) +
          start[s[1]] +
          sum(vapply(
            seq_along(i)[-1],
            function(t) P[[gap[i[t]] + 1]][s[t - 1], s[t]],
            0
          ))
      )
    })))
  }
  first <- c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)
  expect_equal(
    voyage_likelihood_cpp(E, gap, P, first, start),
    c(one(1:3), one(4:6))
  )
})

test_that("the model's parts hold together", {
  # two states have a closed form
  Q <- rbind(c(-.1, .1), c(.3, -.3))
  e <- exp(-.4 * 5)
  expect_equal(
    .rb_vp_matrix_exp(Q * 5),
    rbind(c(.75 + .25 * e, .25 - .25 * e), c(.75 - .75 * e, .25 + .75 * e)),
    tolerance = 1e-8
  )
  expect_equal(rowSums(.rb_vp_matrix_exp(Q * 600)), c(1, 1), tolerance = 1e-8)
  for (g in .rb_kinds_whole) {
    tab <- .rb_voyage_table(g)
    expect_equal(
      unname(rowSums(tab$follows)),
      rep(1, nrow(tab$parts)),
      info = g
    )
    expect_true(all(diag(tab$follows) == 0), info = g)
    expect_true(tab$work %in% tab$parts$part, info = g)
    expect_no_error(rb_activity(mk_voyage(1, gear = g)))
  }
  expect_true(all(.rb_kind_codes %in% .rb_kinds))
  op <- c(FALSE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE)
  # a stretch of one ping lasts no time, so it does not open or close the operation
  expect_equal(
    .rb_voyage_sections(rep(1, 8), 600 * 1:8, op),
    c(
      "outbound",
      "operation",
      "outbound",
      "operation",
      "operation",
      "homebound",
      "operation",
      "homebound"
    )
  )
})

test_that("a vessel whose pings all tell one speed does not stop the others", {
  set.seed(1)
  n <- 300
  own <- rep(c(9, 4.5, 3, 1.2, 9), c(60, 10, 120, 12, 98)) *
    exp(stats::rnorm(n, 0, 0.08))
  one <- function(vid, speed, gear) {
    data.frame(
      vid = vid,
      time = as.POSIXct("2024-06-01", tz = "UTC") + 300 * seq_len(n),
      lon = -20 + 0.001 * seq_len(n),
      lat = 64,
      speed = speed,
      voyage_id = 1,
      gear = gear
    )
  }
  for (gear in c("OTB", "OTM", "DRB", "SDN", "LLS", "GNS", "FPO", "LHM")) {
    good <- one(2, own, gear)
    alone <- rb_activity(good)
    for (told in c(0, 0.97, 3)) {
      both <- rb_activity(rbind(one(1, told, gear), good))
      expect_equal(nrow(both), 2 * n)
      expect_identical(both$activity[both$vid == 2], alone$activity)
    }
  }
})

test_that("inside a logged time the log answers, and outside it the voyage as before", {
  d <- mk_voyage(2)
  r0 <- rb_activity(d)
  # the log has the first tow alone, and says it began while the trawl was still going out; ten minutes of it at full speed
  d$phase <- NA_character_
  i <- 61:190
  d$phase[i] <- "tow"
  d$speed[121:145] <- 9
  r <- rb_activity(d)
  expect_true(all(
    r$activity_basis[i] == "record" & r$fishing_basis[i] == "record"
  ))
  expect_true(all(r$activity_basis[-i] == "voyage"))
  # where the speed fits the log's word stands; the fast part is no tow, whatever the log says
  expect_true(all(r$fishing[80:110]))
  expect_false(any(r$fishing[130:136]))
  expect_equal(r$fishing, r$activity == "towing")
  # the tow nobody logged is still found
  expect_equal(r$activity[205:400], r0$activity[205:400])
  expect_gt(sum(r$fishing[205:340]), 100)
  # a column of no logged times, or of a date alone, changes nothing
  for (w in list(NA, NA_character_, "day", "operation")) {
    expect_equal(
      rb_activity(transform(d, phase = w))$fishing,
      rb_activity(d[names(d) != "phase"])$fishing
    )
  }
  expect_error(rb_activity(transform(d, phase = 1)), "phase")
  # the user's own answer comes before the log's
  d$fishing <- NA
  d$fishing[100] <- FALSE
  r <- rb_activity(d)
  expect_equal(r$fishing_basis[99:101], c("record", "given", "record"))
  expect_false(r$fishing[100])
})

test_that("a logged setting is setting and never fishing, and a line's logged haul is hauling where the speed fits", {
  d <- mk_voyage(1, gear = "LLS", tow_min = 240)
  d$speed[71:310] <- 1.5 * exp(withr::with_seed(3, rnorm(240, 0, .1)))
  d$phase <- NA_character_
  d$phase[61:100] <- "set"
  d$phase[150:300] <- "haul"
  r <- rb_activity(d)
  expect_true(all(r$activity[61:100] == "setting") && !any(r$fishing[61:100]))
  expect_true(all(r$fishing[160:290]))
  expect_true(all(r$section[c(61:100, 150:300)] == "operation"))
})

test_that("the log alone answers for a seine's tow, a purse seine, and a boat that shows no speed", {
  d <- mk_voyage(1, gear = "SDN")
  d$phase <- ifelse(seq_len(nrow(d)) %in% 65:120, "tow", NA)
  r <- rb_activity(d)
  expect_true(
    all(r$fishing[65:120]) &&
      all(r$activity[65:120] %in% c("setting", "towing"))
  )
  p <- transform(
    mk_voyage(1, gear = "PS"),
    phase = ifelse(d$phase == "tow", "operation", NA)
  )
  r <- rb_activity(p)
  expect_identical(r$fishing, ifelse(seq_len(nrow(d)) %in% 65:120, TRUE, NA))
  expect_equal(unique(r$fishing_basis), c("none", "record"))
  expect_true(all(is.na(r$activity)))
  z <- as.data.frame(dplyr::collect(rb_activity(as_lazy(p))))
  expect_identical(z$fishing[order(z$time)], r$fishing)
  few <- mk_voyage(1, seed = 7)[seq(1, 262, by = 5), ]
  few$phase <- ifelse(few$truth == "towing", "tow", NA)
  r <- rb_activity(few)
  expect_identical(r$fishing, ifelse(few$truth == "towing", TRUE, NA))
  expect_equal(unique(r$activity_basis), c("none", "record"))
})

test_that("a boat with two trawls has a speed for each", {
  # a slow trawl on some voyages and a fast one on others
  one <- function(v, gear, kn) {
    d <- mk_voyage(2, voyage = v, day = v, seed = v, gear = gear)
    d$speed[d$truth == "towing"] <- d$speed[d$truth == "towing"] * kn / 3
    d
  }
  d <- rbind(
    one(1L, "OTB", 3.8),
    one(2L, "OTB", 3.8),
    one(3L, "OTT", 2.4),
    one(4L, "OTT", 2.4)
  )
  dir <- withr::local_tempdir()
  r <- rb_activity(d, save_to = dir)
  g <- as.data.frame(dplyr::collect(rb_read_parquet(file.path(
    dir,
    "fishing_range.parquet"
  ))))
  expect_equal(g$gear, c("OTB", "OTT"))
  expect_equal(g$work_kn, c(3.8, 2.4), tolerance = .1)
  expect_gt(mean(r$fishing == (d$truth == "towing")), .95)
})

test_that("`window_s` is how far either side the speed is read over, five minutes unless said", {
  # a pot boat, a ping a minute: twelve strings hauled in eight minutes each, a quarter of an hour's steaming between them
  min <- c(40, rep(c(8, 15), 12), 40)
  kn <- rep(c(8, rep(c(1, 7), 12), 8), min)
  d <- data.frame(
    vid = 1L,
    voyage_id = 1L,
    gear = "FPO",
    time = as.POSIXct("2024-06-01", tz = "UTC") + 60 * seq_along(kn),
    lon = -20 + cumsum(kn) / 60 / 26.3,
    lat = 64,
    speed = kn * withr::with_seed(1, exp(rnorm(length(kn), 0, .08)))
  )
  hauled <- kn == 1
  r <- rb_activity(d)
  expect_identical(rb_activity(d, window_s = 300), r)
  expect_identical(r$fishing, hauled)
  # ten minutes: hauls this short are lost
  expect_gt(mean(rb_activity(d, window_s = 600)$fishing != hauled), .2)
  # one odd speed in a haul: believed where each ping's own is read, and not otherwise
  odd <- which(hauled)[4]
  d$speed[odd] <- 9
  expect_true(rb_activity(d)$fishing[odd])
  own <- rb_activity(d, window_s = 0)$fishing
  expect_identical(which(own != hauled), odd)
  z <- dplyr::collect(rb_activity(as_lazy(d), window_s = 0))
  expect_identical(z$fishing[order(z$time)], own)

  for (w in list(-1, NA_real_, Inf, c(300, 600), "300", NULL)) {
    expect_error(rb_activity(d, window_s = w), "`window_s` must be one number")
  }
})

test_that("a boat whose steaming was taken for its work takes the middle boat's speeds", {
  d <- do.call(rbind, lapply(1:5, function(v) mk_voyage(2, vid = v, seed = v)))
  # heard only while it steams, at 7 and at 9 knots: the slower is taken for its work
  odd <- mk_voyage(2, vid = 6L, seed = 6)
  odd$speed <- withr::with_seed(
    1,
    rep(c(9, 7), c(150, nrow(odd) - 150)) * exp(rnorm(nrow(odd), 0, .03))
  )
  odd$lon <- -20 + cumsum(odd$speed) / 60 / 26.3
  expect_gt(sum(rb_activity(odd)$fishing_speed), 150)
  dir <- withr::local_tempdir()
  r <- rb_activity(rbind(d, odd), save_to = dir)
  g <- as.data.frame(dplyr::collect(rb_read_parquet(file.path(
    dir,
    "fishing_range.parquet"
  ))))
  expect_equal(g$range_basis, c(rep("own", 5), "others"))
  expect_equal(g$speed_max[6], stats::median(g$speed_max[1:5]))
  expect_false(any(r$fishing_speed[r$vid == 6]))
})

test_that("the answers stand side by side: the log first, the track alone, the speed alone", {
  d <- mk_voyage(2)
  d$phase <- NA_character_
  # the log has the first tow alone, twenty minutes of it before the trawl was down
  tow <- which(d$truth == "towing")[1:120]
  d$phase[c(tow, min(tow) - 1:20)] <- "tow"
  r <- rb_activity(d)
  no_log <- rb_activity(d[names(d) != "phase"])
  expect_identical(r$fishing_track, no_log$fishing)
  expect_identical(no_log$fishing_track, no_log$fishing)
  expect_identical(r$fishing_speed, no_log$fishing_speed)
  expect_false(identical(r$fishing_track, r$fishing_speed))

  # by its speed alone a pot boat has one answer without a log
  d$gear <- "FPO"
  p <- suppressWarnings(rb_activity(d[names(d) != "phase"]))
  expect_identical(p$fishing_track, p$fishing_speed)
  # an answer of the user's own moves neither of the two
  d$gear <- "OTB"
  own <- rb_activity(cbind(d[names(d) != "phase"], fishing = TRUE))
  expect_true(all(own$fishing))
  expect_identical(own$fishing_track, no_log$fishing_track)

  # in port neither; with no gear known, a purse seine or no speed, neither is told
  e <- d[1:4, names(d) != "phase"]
  e$voyage_id[1] <- NA
  e$gear[2] <- "PS"
  e$speed[3] <- NA
  e$gear[4] <- NA
  x <- rb_activity(rbind(e, transform(d[names(d) != "phase"], vid = 2L)))[1:4, ]
  expect_identical(x$fishing_track, c(FALSE, NA, NA, NA))
  expect_identical(x$fishing_speed, c(FALSE, NA, NA, NA))
  expect_error(rb_activity(r), "already has")
})

test_that("the metres along a track are the same at every longitude, across 180 degrees too", {
  far <- function(lon) {
    d <- data.frame(
      lon = (lon + c(0, 0, .02, .02) + 540) %% 360 - 180,
      lat = c(64, 64.01, 64, 64.01)
    )
    as.vector(stats::dist(.rb_vp_to_metres(d)))
  }
  at_0 <- far(0)
  expect_equal(at_0[1], 1112, tolerance = .001)
  for (lon in c(-20, 170, 179.99, -180)) {
    expect_equal(far(lon), at_0, tolerance = .001)
  }
  # a missing position is missing alone
  expect_equal(
    is.na(.rb_vp_to_metres(data.frame(lon = c(NA, -20, -20), lat = c(NA, 64, 64)))[, 1]),
    c(TRUE, FALSE, FALSE)
  )
})

test_that("the hauls are numbered through each voyage, and the log parts them", {
  d <- rbind(mk_voyage(3), mk_voyage(2, voyage = 2L, seed = 2, day = 5))
  r <- rb_activity(d)
  expect_identical(is.na(r$haul_id), !r$fishing)
  ids <- function(x, v) unique(x$haul_id[x$voyage_id == v & x$fishing])
  expect_equal(ids(r, 1), 1:3)
  expect_equal(ids(r, 2), 1:2)
  # shuffled and lazy
  d$i <- seq_len(nrow(d))
  z <- dplyr::collect(rb_activity(as_lazy(d[withr::with_seed(1, sample(nrow(d))), ])))
  expect_identical(z$haul_id[order(z$i)], r$haul_id)
  # two logged tows with nothing between them are two; one the boat steamed a while in is one
  k <- which(d$truth == "towing" & d$voyage_id == 1)[1:120]
  d$phase <- d$record_id <- NA
  d$phase[k] <- "tow"
  d$record_id[k] <- rep(c("a", "b"), each = 60)
  expect_equal(ids(rb_activity(d), 1), 1:4)
  d$record_id[k] <- "a"
  d$speed[k[50:70]] <- 9
  one <- rb_activity(d)
  expect_false(all(one$fishing[k]))
  expect_equal(ids(one, 1), 1:3)
  # an answer of the user's own is numbered as it stands
  d <- mk_voyage(2)
  d$fishing <- FALSE
  d$fishing[c(5:9, 20:30)] <- TRUE
  expect_equal(ids(rb_activity(d), 1), 1:2)
  expect_equal(which(!is.na(rb_activity(d)$haul_id)), c(5:9, 20:30))
})

test_that("a dredge's tows are parted where it turns round, and a trawl's are not", {
  # four tows of half an hour there and back, 100 m a minute, with no change of speed
  y <- cumsum(rep(rep(c(100, -100), 2), each = 30))
  n <- length(y)
  d <- data.frame(
    e = 60 * seq_len(n), lon = -20, lat = 65 + y / 111200, voyage_id = 1L,
    told = NA_character_, record = NA_character_
  )
  on <- rep(TRUE, n)
  haul <- .rb_number_hauls(d, on, "dredge")
  expect_equal(unique(haul), 1:4)
  expect_true(all(abs(which(diff(haul) == 1) - c(30, 60, 90)) <= 2))
  expect_equal(unique(.rb_number_hauls(d, on, "trawl")), 1L)
  # a logged tow is never cut, and a voyage's last ping is no neighbour of the next one's first
  logged <- transform(d, told = "towing", record = "a")
  expect_equal(unique(.rb_number_hauls(logged, on, "dredge")), 1L)
  expect_equal(.rb_number_hauls(d, !on, "dredge"), rep(NA_integer_, n))
  two <- rbind(d[1:30, ], transform(d[31:60, ], voyage_id = 2L))
  expect_equal(unique(.rb_number_hauls(two, rep(TRUE, 60), "trawl")), 1:2)
})
