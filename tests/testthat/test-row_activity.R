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
  expect_false(any(r$fishing[r$activity %in% c("hauling", "steaming", "waiting")]))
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
  own <- rep(c(9, 4.5, 3, 1.2, 9), c(60, 10, 120, 12, 98)) * exp(stats::rnorm(n, 0, 0.08))
  one <- function(vid, speed, gear) {
    data.frame(
      vid = vid, time = as.POSIXct("2024-06-01", tz = "UTC") + 300 * seq_len(n), lon = -20 + 0.001 * seq_len(n), lat = 64,
      speed = speed, voyage_id = 1, gear = gear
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
