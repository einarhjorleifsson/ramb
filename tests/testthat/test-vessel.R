# vessel.R: rb_link_vessel_tracks() by both methods and rb_link_vessel_landings(), each against a plain computation in
# R, data frame = lazy.

vt_track <- function(
  id,
  t0,
  n,
  lon0,
  lat0,
  step_s = 60,
  dlon = 0.002,
  speed = 5
) {
  tibble::tibble(
    id = id,
    time = t0 + (0:(n - 1)) * step_s,
    lon = lon0 + dlon * (0:(n - 1)) * step_s / 60,
    lat = lat0,
    speed = speed
  )
}

# hits, opportunity and n_x as plain R loops over every pair of pings
vt_brute <- function(
  x,
  y,
  dt_s = 300,
  dist_m = 2000,
  min_speed = 1,
  min_hits = 3
) {
  x <- x[x$speed >= min_speed, ]
  y <- y[y$speed >= min_speed, ]
  x$per <- as.Date(format(x$time, "%Y-%m-01", tz = "UTC"))
  out <- list()
  for (j in unique(y$mmsi)) {
    yj <- y[y$mmsi == j, ]
    hit <- opp <- logical(nrow(x))
    for (i in seq_len(nrow(x))) {
      near_t <- abs(as.numeric(yj$time) - as.numeric(x$time[i])) <= dt_s
      opp[i] <- any(near_t)
      if (opp[i]) {
        d <- rb_calc_distance(
          lon1 = x$lon[i],
          lat1 = x$lat[i],
          lon2 = yj$lon[near_t],
          lat2 = yj$lat[near_t],
          method = "haversine"
        )
        hit[i] <- any(d <= dist_m)
      }
    }
    a <- stats::aggregate(
      cbind(hits = hit, opportunity = opp, n_x = 1) ~ unit + per,
      data = data.frame(unit = x$unit, per = x$per, hit = hit, opp = opp),
      FUN = sum
    )
    a$mmsi <- j
    out[[length(out) + 1]] <- a
  }
  out <- do.call(rbind, out)
  out <- out[out$hits >= min_hits, ]
  out$score <- out$hits / out$opportunity
  out[
    order(out$unit, out$per, out$mmsi),
    c("unit", "mmsi", "per", "n_x", "hits", "opportunity", "score")
  ]
}

test_that("co-location: a partner, a sparse feed, a crossing and a vessel in port", {
  t0 <- as.POSIXct("2024-03-01 06:00", tz = "UTC")
  x <- vt_track(1L, t0, 120, -22, 66.5)
  names(x)[1] <- "unit"
  y <- dplyr::bind_rows(
    vt_track(111, t0 + 20, 120, -22, 66.5 + 0.0005), # the unit's own transponder, 55 m and 20 s off
    vt_track(222, t0 + 30, 120, -22, 66.5 + 0.009), # its pair-trawl partner, 1 km abreast
    vt_track(444, t0, 6, -22, 66.5, step_s = 1200), # a sparse feed of the same vessel
    tibble::tibble(
      # crosses the unit's track at 8 knots, an hour in
      id = 333,
      time = t0 + 1800 + (0:60) * 60,
      lon = -22 + 0.002 * 60,
      lat = 66.5 + seq(-0.133, 0.133, length.out = 61),
      speed = 8
    ),
    vt_track(999, t0, 120, -22, 67) # 55 km away all along
  )
  names(y)[1] <- "mmsi"
  # in port: the unit and a neighbour lie still side by side; not evidence
  x <- dplyr::bind_rows(
    x,
    tibble::tibble(
      unit = 1L,
      time = t0 + 86400 + (0:30) * 60,
      lon = -21,
      lat = 66,
      speed = 0
    )
  )
  y <- dplyr::bind_rows(
    y,
    tibble::tibble(
      mmsi = 555,
      time = t0 + 86400 + (0:30) * 60,
      lon = -21,
      lat = 66,
      speed = 0
    )
  )
  r <- rb_link_vessel_tracks(x, y, id_x = "unit", id_y = "mmsi")
  expect_equal(r$mmsi, c(111, 222, 444, 333)) # 999 is never near, 555 lies still
  expect_equal(r$n_x, rep(120L, 4), ignore_attr = TRUE)
  expect_equal(r$score[1:3], c(1, 1, 1))
  expect_true(r$score[4] < 0.5) # near for a quarter of an hour of the hour it was there
  expect_equal(r$hits[3], 6 * 11 - 5, ignore_attr = TRUE) # x pings within 5 min of one of 6 pings 20 min apart
  expect_equal(r$mmsi_other, c(222, 111, 111, 111))
  expect_equal(r$score_other, c(1, 1, 1, 1))
  expect_equal(r$strong, c(TRUE, TRUE, TRUE, FALSE))
  expect_equal(r$period, rep(as.Date("2024-03-01"), 4))
  expect_true(r$median_m[2] > 900 && r$median_m[2] < 1100)
  # a key pair to check that has no hits is still scored
  k <- rb_link_vessel_tracks(
    x,
    y,
    "unit",
    "mmsi",
    pairs = data.frame(unit = 1L, mmsi = 999)
  )
  expect_equal(k$hits[k$mmsi == 999], 0, ignore_attr = TRUE)
  expect_equal(k$opportunity[k$mmsi == 999], 120, ignore_attr = TRUE)
  expect_equal(k$score[k$mmsi == 999], 0)
  # every ping counts without the speed rule: the neighbour in port then links
  a <- rb_link_vessel_tracks(
    x,
    y,
    "unit",
    "mmsi",
    min_speed = NULL,
    period = NULL
  )
  expect_true(555 %in% a$mmsi)
  expect_true(all(is.na(a$period)))
  l <- dplyr::collect(rb_link_vessel_tracks(
    as_lazy(x),
    as_lazy(y),
    "unit",
    "mmsi"
  ))
  l <- l[order(l$unit, l$period, l$rank), ]
  expect_equal(as.data.frame(l), as.data.frame(r), ignore_attr = TRUE)
})

test_that("co-location equals a plain computation over every pair of pings", {
  set.seed(7)
  t0 <- as.POSIXct("2024-03-31 20:00", tz = "UTC") # the tracks cross into April
  walk <- function(id, n, lon0, lat0) {
    tibble::tibble(
      id = id,
      time = t0 + cumsum(stats::runif(n, 20, 400)),
      lon = lon0 + cumsum(stats::rnorm(n, 0, 0.01)),
      lat = lat0 + cumsum(stats::rnorm(n, 0, 0.004)),
      speed = stats::runif(n, 0, 6)
    )
  }
  x <- dplyr::bind_rows(lapply(1:3, function(i) walk(i, 150, -20, 70)))
  names(x)[1] <- "unit"
  y <- dplyr::bind_rows(lapply(1:5, function(i) walk(100 + i, 200, -20, 70)))
  names(y)[1] <- "mmsi"
  y <- dplyr::bind_rows(
    y,
    dplyr::mutate(x[x$unit == 2, ], unit = NULL, mmsi = 102, time = time + 30)
  )
  b <- vt_brute(x, y)
  r <- rb_link_vessel_tracks(x, y, "unit", "mmsi")
  expect_true(nrow(b) > 3)
  r <- r[order(r$unit, r$period, r$mmsi), ]
  expect_equal(
    as.data.frame(r[, c(
      "unit",
      "mmsi",
      "period",
      "n_x",
      "hits",
      "opportunity",
      "score"
    )]),
    b,
    ignore_attr = TRUE
  )
  # ranks and the best other id, from the result itself
  for (g in split(r, list(r$unit, r$period), drop = TRUE)) {
    g <- g[order(g$rank), ]
    expect_equal(g$rank, seq_len(nrow(g)))
    expect_true(all(diff(g$score) <= 0))
    if (nrow(g) > 1) {
      expect_equal(g$mmsi_other, c(g$mmsi[2], rep(g$mmsi[1], nrow(g) - 1)))
    }
  }
  # the same names on both sides get suffixes
  names(y)[1] <- "unit"
  s <- rb_link_vessel_tracks(x, y, "unit", "unit")
  expect_true(all(c("unit_x", "unit_y", "unit_y_other") %in% names(s)))
})

# method "days" as plain R loops: of x the first ping in every dt_s, of y the nearest in time within dt_s
vt_days_brute <- function(x, y, dt_s = 60, kn_max = 40, min_dt_s = 60) {
  x <- x[order(x$unit, x$time), ]
  x <- x[!duplicated(data.frame(x$unit, floor(as.numeric(x$time) / dt_s))), ]
  out <- NULL
  for (u in unique(x$unit)) {
    for (j in unique(y$mmsi)) {
      xu <- x[x$unit == u, ]
      yj <- y[y$mmsi == j, ]
      beside <- vapply(
        seq_len(nrow(xu)),
        function(i) {
          dt <- abs(as.numeric(yj$time) - as.numeric(xu$time[i]))
          k <- order(dt, yj$time)[1]
          if (dt[k] > dt_s) {
            return(NA)
          }
          d <- rb_calc_distance(
            lon1 = xu$lon[i],
            lat1 = xu$lat[i],
            lon2 = yj$lon[k],
            lat2 = yj$lat[k],
            method = "haversine"
          )
          d <= kn_max * 1852 / 3600 * max(dt[k], min_dt_s)
        },
        logical(1)
      )
      day <- as.Date(xu$time, tz = "UTC")[!is.na(beside)]
      beside <- beside[!is.na(beside)]
      if (length(beside) == 0) {
        next
      }
      there <- tapply(beside, as.character(day), mean) > 0.5
      out <- rbind(
        out,
        data.frame(unit = u, mmsi = j, there = sum(there), not_there = sum(!there))
      )
    }
  }
  out
}

test_that("days: one vessel, a neighbour, a day apart and a day in port", {
  t0 <- as.POSIXct("2024-03-01 06:00", tz = "UTC")
  day <- function(id, d, lat = 66.5, off = 0) vt_track(id, t0 + 86400 * d + off, 60, -22, lat)
  x <- dplyr::bind_rows(lapply(0:3, function(d) day(1, d)))
  names(x)[1] <- "unit"
  y <- dplyr::bind_rows(
    # the same vessel, 20 s off: heard on three of the four days, on one of them half a degree away
    day(111, 0, off = 20),
    day(111, 1, off = 20),
    day(111, 2, lat = 67, off = 20),
    # a neighbour 1 km off (within reach) on one day and 11 km off on the other three
    day(222, 0, lat = 66.509),
    day(222, 1, lat = 66.6),
    day(222, 2, lat = 66.6),
    day(222, 3, lat = 66.6),
    # there, but never within a minute
    day(333, 0, off = 3 * 3600)
  )
  names(y)[1] <- "mmsi"
  r <- rb_link_vessel_tracks(x, y, "unit", "mmsi", method = "days")
  expect_named(r, c("unit", "mmsi", "period", "there", "not_there"))
  expect_equal(
    as.data.frame(r),
    data.frame(unit = 1, mmsi = 111, period = as.Date("2024-03-01"), there = 2, not_there = 1),
    ignore_attr = TRUE
  )
  # a pair that is asked for is told whatever the answer; one never heard at the same time has nothing to tell
  asked <- data.frame(unit = 1, mmsi = c(222, 333, 999))
  a <- rb_link_vessel_tracks(x, y, "unit", "mmsi", method = "days", pairs = asked)
  expect_equal(a$mmsi, c(111, 222))
  expect_equal(a$there, c(2, 1), ignore_attr = TRUE)
  expect_equal(a$not_there, c(1, 3), ignore_attr = TRUE)
  # by the day, a pair counts once some day speaks for it, and then with all its days
  p <- rb_link_vessel_tracks(x, y, "unit", "mmsi", method = "days", period = "day")
  expect_equal(p$mmsi, rep(c(111, 222), c(3, 4)))
  expect_equal(p$there, c(1, 1, 0, 1, 0, 0, 0), ignore_attr = TRUE)
  expect_true(all(p$there + p$not_there == 1))
  # `min_speed` is asked of x alone, and y needs no speed for it
  still <- x
  still$speed <- 0
  y0 <- y
  y0$speed <- NULL
  expect_equal(nrow(rb_link_vessel_tracks(still, y0, "unit", "mmsi", method = "days", min_speed = 1)), 0)
  expect_equal(rb_link_vessel_tracks(x, y0, "unit", "mmsi", method = "days", min_speed = 1), r)
  expect_error(rb_link_vessel_tracks(x, y, "unit", "mmsi", method = "days", kn_max = 0), "kn_max")
})

test_that("days equal a plain computation over every moment, data frame = lazy", {
  set.seed(11)
  t0 <- as.POSIXct("2024-03-30 20:00", tz = "UTC")
  walk <- function(id, n, step) {
    tibble::tibble(
      id = id,
      time = t0 + cumsum(round(stats::runif(n, 20, step))),
      lon = -20 + cumsum(stats::rnorm(n, 0, 0.004)),
      lat = 70 + cumsum(stats::rnorm(n, 0, 0.0015))
    )
  }
  x <- dplyr::bind_rows(lapply(1:3, function(i) walk(i, 400, 700)))
  names(x)[1] <- "unit"
  y <- dplyr::bind_rows(lapply(1:4, function(i) walk(100 + i, 900, 300)))
  names(y)[1] <- "mmsi"
  y <- dplyr::bind_rows(y, dplyr::mutate(x[x$unit == 2, ], unit = NULL, mmsi = 105, time = time + 50))
  every <- expand.grid(unit = 1:3, mmsi = 101:105)
  for (s in list(c(60, 40, 60), c(300, 25, 60), c(45, 10, 120))) {
    b <- vt_days_brute(x, y, s[1], s[2], s[3])
    f <- function(x, y) {
      r <- rb_link_vessel_tracks(
        x,
        y,
        "unit",
        "mmsi",
        dt_s = s[1],
        method = "days",
        kn_max = s[2],
        min_dt_s = s[3],
        period = NULL,
        pairs = every
      )
      r <- as.data.frame(dplyr::collect(r))
      r[order(r$unit, r$mmsi), c("unit", "mmsi", "there", "not_there")]
    }
    expect_true(sum(b$there) > 0 && sum(b$not_there) > 3)
    expect_equal(f(x, y), b, ignore_attr = TRUE)
    expect_equal(f(as_lazy(x), as_lazy(y)), b, ignore_attr = TRUE)
  }
})

# landings as plain R loops
vl_brute <- function(x, l, period = FALSE) {
  x <- x[order(x$unit, x$time), ]
  x$day <- as.Date(x$time, tz = "UTC")
  out <- NULL
  for (u in unique(x$unit)) {
    xu <- x[x$unit == u, ]
    before <- c(NA, xu$port_id[-nrow(xu)])
    come <- !is.na(xu$port_id) & seq_len(nrow(xu)) > 1 & (is.na(before) | before != xu$port_id)
    come <- unique(xu[come, c("day", "port_id")])
    for (v in unique(l$vid)) {
      lv <- l[l$vid == v, ]
      days <- sort(unique(lv$date))
      met <- as.Date(character(0))
      n <- c(there = 0, not_there = 0, silent = 0, no_landing = 0)
      for (i in seq_along(days)) {
        d <- days[i]
        prev <- if (i > 1) days[i - 1] else as.Date("1900-01-01")
        ports <- lv$port_id[lv$date == d]
        last <- max(c(as.Date("1900-01-01"), come$day[come$day <= d]))
        there <- last > prev && any(come$port_id[come$day == last] %in% ports)
        if (there) {
          met <- c(met, last)
        }
        if (all(is.na(ports)) || d < min(xu$day) || d > max(xu$day)) {
          next
        }
        k <- if (there) 1 else if (any(xu$day > prev & xu$day <= d)) 2 else 3
        n[k] <- n[k] + 1
      }
      n[4] <- length(setdiff(as.character(come$day), as.character(met)))
      out <- rbind(out, data.frame(unit = u, vid = v, t(n)))
    }
  }
  out
}

test_that("landings: there, elsewhere, silent, and a coming in with nothing landed", {
  day <- function(d, h = 12) as.POSIXct("2024-03-01", tz = "UTC") + 86400 * (d - 1) + 3600 * h
  x <- tibble::tibble(
    unit = 7,
    time = day(c(1, 2, 2, 3, 5, 6, 8, 9, 20, 21, 22)),
    port_id = c(NA, "A", "A", NA, "A", NA, "B", NA, NA, "A", NA)
  )
  x$time[3] <- x$time[2] + 3600
  l <- tibble::tribble(
    ~vid, ~date, ~port_id,
    1, "2024-02-20", "A", # before the unit was heard: nothing to say
    1, "2024-03-02", "A", # the day it came in
    1, "2024-03-06", "A", # a day after it came in
    1, "2024-03-08", "C", # it came in to B
    1, "2024-03-15", "B", # its last coming in was to B, but on the day of the landing before
    1, "2024-03-18", "B", # not heard since the landing before
    1, "2024-03-21", "A",
    1, "2024-04-02", "A" # after it was last heard
  )
  l$date <- as.Date(l$date)
  one <- data.frame(unit = 7, vid = 1)
  r <- rb_link_vessel_landings(x, l, "unit", "vid", pairs = one)
  expect_named(r, c("unit", "vid", "period", "there", "not_there", "silent", "no_landing"))
  # there on the 2nd, 6th and 21st, not on the 8th and 15th, silent on the 18th; the coming in to B met no landing
  expect_equal(unlist(r[1, 4:7]), c(there = 3, not_there = 2, silent = 1, no_landing = 1))
  # there on half of the vessel's landing days is not most of them: told only when asked for
  expect_equal(nrow(rb_link_vessel_landings(x, l, "unit", "vid")), 0)
  expect_equal(rb_link_vessel_landings(x, l[-4, ], "unit", "vid")$there, 4, ignore_attr = TRUE)
  expect_equal(r$period, as.Date("2024-03-01"))
  # several landings of a day and port are one; a date with a time is its day; a landing with no port is not judged, but
  # ends the time the next looks back over
  l2 <- dplyr::bind_rows(l, l[2, ])
  l2$date <- as.POSIXct(l2$date, tz = "UTC") + 3600 * 5
  expect_equal(rb_link_vessel_landings(x, l2, "unit", "vid", pairs = one), r)
  l3 <- dplyr::bind_rows(l, tibble::tibble(vid = 1, date = as.Date("2024-03-05"), port_id = NA))
  r3 <- rb_link_vessel_landings(x, l3, "unit", "vid", pairs = one)
  expect_equal(unlist(r3[1, 4:7]), c(there = 2, not_there = 3, silent = 1, no_landing = 2))
  # a catch landed over two days: there on the first, not on the second
  l4 <- tibble::tibble(vid = 2, date = as.Date("2024-03-02") + 0:1, port_id = "A")
  a <- rb_link_vessel_landings(x, l4, "unit", "vid", pairs = data.frame(unit = 7, vid = 2))
  expect_equal(unlist(a[1, 4:7]), c(there = 1, not_there = 1, silent = 0, no_landing = 3))
  expect_error(rb_link_vessel_landings(x, l, "unit", "vid", period = "decade"), "period")
  expect_error(rb_link_vessel_landings(x, l[, -3], "unit", "vid"), "port_id")
})

test_that("landings equal a plain computation, data frame = lazy, and take ids of one name", {
  set.seed(5)
  t0 <- as.POSIXct("2024-01-01", tz = "UTC")
  x <- dplyr::bind_rows(lapply(1:3, function(u) {
    tibble::tibble(
      unit = u,
      time = t0 + sort(stats::runif(150, 0, 80 * 86400)),
      port_id = sample(c(NA, NA, "A", "B"), 150, TRUE)
    )
  }))
  l <- dplyr::bind_rows(lapply(1:4, function(v) {
    tibble::tibble(
      vid = v,
      date = as.Date("2023-12-25") + sample(0:100, 30, TRUE),
      port_id = sample(c("A", "A", "B", "C", NA), 30, TRUE)
    )
  }))
  b <- vl_brute(x, l)
  every <- expand.grid(unit = 1:3, vid = 1:4)
  f <- function(x, l) {
    r <- dplyr::collect(rb_link_vessel_landings(x, l, "unit", "vid", period = NULL, pairs = every))
    as.data.frame(r[order(r$unit, r$vid), c("unit", "vid", "there", "not_there", "silent", "no_landing")])
  }
  expect_true(all(colSums(b[3:6]) > 3))
  expect_equal(f(x, l), b, ignore_attr = TRUE)
  expect_equal(f(as_lazy(x), as_lazy(l)), b, ignore_attr = TRUE)
  # the periods add up to the whole
  m <- rb_link_vessel_landings(x, l, "unit", "vid", pairs = every)
  m <- stats::aggregate(cbind(there, not_there, silent, no_landing) ~ vid + unit, m, sum)
  expect_equal(m$there, b$there)
  expect_equal(m$no_landing, b$no_landing)
  names(x)[1] <- "vid"
  s <- rb_link_vessel_landings(x, l, pairs = data.frame(vid_x = 1, vid_y = 1))
  expect_true(all(c("vid_x", "vid_y") %in% names(s)))
})
