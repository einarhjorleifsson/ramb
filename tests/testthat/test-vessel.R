# vessel.R: rb_link_vessel_tracks() by both methods, rb_link_vessel_landings() and rb_create_vessel_key(), each against
# a plain computation in R, data frame = lazy.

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

# method "days" as plain R loops: of x the first ping in every dt_s, of y the nearest in time within dt_s; with
# `moving`, only the days on which x went further from its first ping than two pings of one moment may lie apart
vt_days_brute <- function(x, y, dt_s = 60, kn_max = 40, min_dt_s = 60, moving = TRUE) {
  x <- x[order(x$unit, x$time), ]
  if (moving) {
    went <- lapply(split(x, list(x$unit, as.Date(x$time, tz = "UTC")), drop = TRUE), function(d) {
      far <- rb_calc_distance(lon1 = d$lon[1], lat1 = d$lat[1], lon2 = d$lon, lat2 = d$lat, method = "haversine")
      if (max(far) > kn_max * 1852 / 3600 * min_dt_s) d
    })
    x <- do.call(rbind, went)
    x <- x[order(x$unit, x$time), ]
  }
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
  # no speed is needed, of either
  expect_equal(
    rb_link_vessel_tracks(x[c("unit", "time", "lon", "lat")], y[c("mmsi", "time", "lon", "lat")], "unit", "mmsi", method = "days"),
    r
  )
  expect_error(rb_link_vessel_tracks(x, y, "unit", "mmsi", method = "days", min_speed = 1), "moving")
  expect_error(rb_link_vessel_tracks(x, y, "unit", "mmsi", method = "days", moving = NA), "moving")
  expect_error(rb_link_vessel_tracks(x, y, "unit", "mmsi", method = "days", kn_max = 0), "kn_max")
})

test_that("days: a unit that lies still all day says nothing, at a quay that no list of ports holds", {
  t0 <- as.POSIXct("2024-03-01", tz = "UTC")
  # unit 1 lies at a quay for two days, a few metres off either way, sails with vessel 111 on the third, and lies there
  # again. Vessel 222 is its neighbour at the quay and stays
  at <- function(d, h) t0 + 86400 * d + 600 * h
  swing <- 1e-4 * sin(1:100)
  quay <- function(d) data.frame(time = at(d, 1:100), lon = -22 + swing, lat = 64)
  sail <- data.frame(time = at(2, 1:100), lon = -22 + 0.02 * 1:100, lat = 64)
  x <- cbind(unit = 1, rbind(quay(0), quay(1), sail, quay(3)))
  y <- rbind(
    cbind(mmsi = 111, sail),
    cbind(mmsi = 222, transform(rbind(quay(0), quay(1), quay(2), quay(3)), lon = lon + 3e-4))
  )
  y$time <- y$time + 10
  f <- function(...) {
    as.data.frame(rb_link_vessel_tracks(x, y, "unit", "mmsi", method = "days", period = NULL, ...))[2:5][-2]
  }
  expect_equal(f(), data.frame(mmsi = 111, there = 1, not_there = 0), ignore_attr = TRUE)
  expect_equal(f(moving = FALSE), data.frame(mmsi = c(111, 222), there = c(1, 3), not_there = c(0, 1)), ignore_attr = TRUE)
  # a day across the date line is a day at sea
  w <- function(d) transform(d, lon = (lon - 159 + 540) %% 360 - 180)
  z <- rb_link_vessel_tracks(w(x), w(y), "unit", "mmsi", method = "days", period = NULL)
  expect_equal(z$mmsi, 111)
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
  for (s in list(c(60, 40, 60, 1), c(300, 25, 60, 1), c(45, 10, 120, 1), c(300, 25, 60, 0))) {
    b <- vt_days_brute(x, y, s[1], s[2], s[3], s[4] == 1)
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
        moving = s[4] == 1,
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

# the rule of rb_create_vessel_key() as it is written on its help page, unit by unit, for ids `unit` and `vid`, months
vk_brute <- function(x, labels, witnesses, min_days = 10) {
  day <- function(t) as.Date(t, tz = "UTC")
  next_month <- function(p) seq(p, by = "month", length.out = 2)[2]
  ev <- do.call(rbind, lapply(seq_along(witnesses), function(i) {
    d <- as.data.frame(witnesses[[i]])
    d$no_landing <- if (is.null(d$no_landing)) 0 else d$no_landing
    cbind(w = i, d[c("unit", "vid", "period", "there", "not_there", "no_landing")])
  }))
  first <- tapply(day(x$time), x$unit, min)
  last <- tapply(day(x$time), x$unit, max)
  heard <- function(u) as.Date(c(first[[as.character(u)]], last[[as.character(u)]]), origin = "1970-01-01")
  ok <- vapply(seq_len(nrow(ev)), function(i) {
    h <- heard(ev$unit[i])
    ev$period[i] <= h[2] && next_month(ev$period[i]) > h[1] && ev$there[i] + ev$not_there[i] + ev$no_landing[i] > 0
  }, TRUE)
  ev <- ev[ok, ]
  # a pair's own time by each witness, and its days there less those not there in all of it
  own_time <- function(ev) {
    own <- lapply(split(ev, list(ev$unit, ev$vid, ev$w), drop = TRUE), function(g) {
      seen <- g$period[g$there > g$not_there]
      if (length(seen) == 0) {
        return(NULL)
      }
      h <- g[g$period >= min(seen) & g$period <= max(seen), ]
      data.frame(
        unit = g$unit[1], vid = g$vid[1], w = g$w[1], p1 = min(seen), p2 = max(seen),
        there = sum(h$there), net = sum(h$there) - sum(h$not_there), idle = sum(h$no_landing)
      )
    })
    own <- do.call(rbind, own)
    # a vessel that no label of a labelled unit names must also have landed on most of the unit's comings in
    labelled <- own$unit %in% labels$unit & !paste(own$unit, own$vid) %in% paste(labels$unit, labels$vid)
    own[own$net > 0 & (!labelled | own$there > own$idle), ]
  }
  own <- own_time(ev)
  mine <- own[paste(own$unit, own$vid) %in% paste(labels$unit, labels$vid), ]
  out <- list()
  for (u in sort(unique(x$unit))) {
    h <- heard(u)
    lb <- labels[labels$unit == u, ]
    names_ <- unique(lb$vid)
    # 1. the stretches
    if (nrow(lb) == 0) {
      st <- data.frame(vid = NA, d1 = h[1])
    } else {
      late <- day(lb$date) > h[2]
      if (all(late)) {
        st <- lb[order(lb$date, lb$vid), ][1, ]
        st <- data.frame(vid = st$vid, d1 = h[1])
      } else {
        lb <- lb[!late, ]
        lb$d1 <- pmax(day(lb$date), h[1])
        lb <- lb[order(lb$d1, -as.numeric(lb$date), lb$vid), ]
        lb <- lb[!duplicated(lb$d1), ]
        st <- lb[c(TRUE, lb$vid[-1] != lb$vid[-nrow(lb)]), c("vid", "d1")]
        st$d1[1] <- h[1]
      }
    }
    st$d2 <- c(st$d1[-1] - 1, h[2])
    e <- ev[ev$unit == u, ]
    e$at <- pmax(e$period, h[1])
    e$s <- findInterval(as.numeric(e$at), as.numeric(st$d1))
    for (i in seq_len(nrow(e))) {
      s <- e$s[i] + 1
      if (s <= nrow(st) && st$vid[s] == e$vid[i] && st$d1[s] < next_month(e$period[i])) {
        e$s[i] <- s
      }
    }
    # 2. in each stretch, the time when a vessel that a label names is seen; 3. outside it another may be named
    e$label <- e$vid %in% names_
    e$open <- vapply(seq_len(nrow(e)), function(i) {
      seen <- e$period[e$s == e$s[i] & e$label & e$there > e$not_there]
      length(seen) == 0 || e$period[i] < min(seen) || e$period[i] > max(seen)
    }, TRUE)
    here <- if (any(e$open)) own_time(e[e$open, ]) else own[0, ]
    # a unit with labels does not get a vessel for the time in which that is seen on a unit that a label says is its own
    e$free <- e$open & vapply(seq_len(nrow(e)), function(i) {
      length(names_) == 0 || !any(mine$vid == e$vid[i] & mine$p1 <= e$period[i] & mine$p2 >= e$period[i])
    }, TRUE)
    free <- if (any(e$free)) own_time(e[e$free, ]) else own[0, ]
    e$named <- vapply(seq_len(nrow(e)), function(i) {
      o <- free[free$vid == e$vid[i] & free$w == e$w[i], ]
      if (!e$free[i] || e$label[i] || is.null(o) || nrow(o) == 0) {
        return(FALSE)
      }
      around <- function(d) d[d$p1 <= o$p1 & d$p2 >= o$p2, ]
      a <- around(own[own$vid == o$vid & own$w == o$w & own$unit != u, ])
      b <- around(here[here$w <= o$w & here$vid != o$vid, ])
      o$there >= min_days &&
        !any(a$net > o$net | (a$net == o$net & a$unit < u)) &&
        !any(b$w < o$w | b$net > o$net | (b$net == o$net & b$vid < o$vid))
    }, TRUE)
    pc <- list()
    for (s in seq_len(nrow(st))) {
      es <- e[e$s == s, ]
      es <- es[es$there > es$not_there & (es$label | es$named), ]
      es <- es[order(es$period, es$w, -(es$there - es$not_there), !es$label, es$vid), ]
      es <- es[!duplicated(es$period), ]
      if (nrow(es) == 0) {
        # 4. nobody seen: the label stands
        pc[[s]] <- data.frame(vid = st$vid[s], d1 = st$d1[s], said = st$vid[s])
      } else {
        es <- es[c(TRUE, es$vid[-1] != es$vid[-nrow(es)]), ]
        pc[[s]] <- data.frame(vid = es$vid, d1 = c(st$d1[s], pmax(es$period, st$d1[s])[-1]), said = st$vid[s])
      }
    }
    pc <- do.call(rbind, pc)
    pc$said <- !is.na(pc$vid) & pc$vid == pc$said
    g <- cumsum(c(TRUE, !mapply(identical, pc$vid[-1], pc$vid[-nrow(pc)])))
    ky <- data.frame(unit = u, vid = pc$vid[!duplicated(g)], d1 = pc$d1[!duplicated(g)])
    ky$d2 <- c(ky$d1[-1] - 1, h[2])
    said <- tapply(pc$said, g, any)
    ky[c("basis", "witness")] <- NA_character_
    ky[c("there", "not_there")] <- NA_real_
    for (i in seq_len(nrow(ky))) {
      in_it <- vapply(seq_len(nrow(e)), function(j) {
        identical(e$vid[j], ky$vid[i]) && e$period[j] <= ky$d2[i] && next_month(e$period[j]) > ky$d1[i]
      }, TRUE)
      f <- e[in_it, ]
      f <- f[f$w %in% names(which(tapply(f$there + f$not_there, f$w, sum) > 0)), ]
      f <- f[f$w == suppressWarnings(min(f$w)), ]
      if (nrow(f) > 0) {
        ky$there[i] <- sum(f$there)
        ky$not_there[i] <- sum(f$not_there)
        ky$witness[i] <- names(witnesses)[f$w[1]]
      }
      ky$basis[i] <- if (is.na(ky$vid[i])) {
        "none"
      } else if (!ky$vid[i] %in% names_) {
        "witness"
      } else if (nrow(f) == 0) {
        "unchecked"
      } else if (ky$there[i] <= ky$not_there[i]) {
        "doubted"
      } else if (said[[i]]) {
        "label"
      } else {
        "other_label"
      }
    }
    out[[length(out) + 1]] <- ky
  }
  do.call(rbind, out)[c("unit", "vid", "d1", "d2", "basis", "there", "not_there", "witness")]
}

test_that("the key: a label borne out, a late one, a vessel unnamed, a boat in company", {
  m <- function(i) seq(as.Date("2024-01-01"), by = "month", length.out = 12)[i]
  heard <- function(u) data.frame(unit = u, time = as.POSIXct(c("2024-01-05", "2024-12-20"), tz = "UTC"))
  wit <- function(unit, vid, months, there, not_there = 0) {
    data.frame(unit = unit, vid = vid, period = m(months), there = there, not_there = not_there)
  }
  key <- function(...) rb_create_vessel_key(heard(1), ..., id_x = "unit", id_y = "vid")
  said <- function(vid, date) data.frame(unit = 1, vid = vid, date = as.Date(date))
  # labels alone: the first reaches back, the next holds from its day, one after the unit's last day is not heard
  r <- key(said(c(1, 2, 3), c("2024-03-01", "2024-07-10", "2025-06-01")))
  expect_named(r, c("unit", "vid", "d1", "d2", "basis", "there", "not_there", "witness"))
  expect_equal(r$vid, c(1, 2))
  expect_equal(r$d1, as.Date(c("2024-01-05", "2024-07-10")))
  expect_equal(r$d2, as.Date(c("2024-07-09", "2024-12-20")))
  expect_equal(r$basis, rep("unchecked", 2))
  # but where it is the only one, it holds for all of the time
  expect_equal(key(said(3, "2025-06-01"))$vid, 3)
  # the label of vessel 2 came in September, the vessel in June
  w <- rbind(wit(1, 1, 1:5, 4), wit(1, 2, 6:12, 3), wit(1, 1, 6:12, 0, 2))
  r <- key(said(c(1, 2), c("2024-01-01", "2024-09-15")), list(landed = w))
  expect_equal(r$vid, c(1, 2))
  expect_equal(r$d1[2], as.Date("2024-06-01"))
  expect_equal(r$basis, c("label", "label"))
  expect_equal(r$there, c(20, 21))
  # one table may be given as it is, and is then named by its number
  expect_equal(key(said(1, "2024-01-01"), wit(1, 1, 1:5, 4))$witness, "1")
  # a unit back with the vessel of an earlier label
  r <- key(said(c(1, 2), c("2024-01-01", "2024-03-01")), rbind(wit(1, 1, 1:12, 4), wit(1, 2, 3:12, 0, 4)))
  expect_equal(r[c("vid", "basis")], data.frame(vid = 1, basis = "label"), ignore_attr = TRUE)
  # a label with everything against it: another vessel, on min_days or more, in its place; nobody, and it stands
  w <- rbind(wit(1, 1, 1:12, 0, 4), wit(1, 5, 1:3, 4))
  expect_equal(key(said(1, "2024-01-01"), w)[c("vid", "basis")], data.frame(vid = 5, basis = "witness"), ignore_attr = TRUE)
  expect_equal(key(said(1, "2024-01-01"), w, min_days = 13)$basis, "doubted")
  expect_equal(key(said(1, "2024-01-01"), w, min_days = Inf)$vid, 1)
  # its vessel seen until May, another from July on, which no label names; one there on too few days is not named
  w <- rbind(wit(1, 1, 1:5, 4), wit(1, 1, 6:12, 0, 2), wit(1, 5, 7:12, 4))
  r <- key(said(1, "2024-01-01"), w)
  expect_equal(r[c("vid", "d1")], data.frame(vid = c(1, 5), d1 = as.Date(c("2024-01-05", "2024-07-01"))), ignore_attr = TRUE)
  expect_equal(r$basis, c("label", "witness"))
  expect_equal(key(said(1, "2024-01-01"), w, min_days = 25)$vid, 1)
  # a boat met all along, and once after the label's vessel was last seen, is judged on that once
  expect_equal(key(said(1, "2024-01-01"), rbind(wit(1, 1, 1:11, 4), wit(1, 5, 1:12, 3)))$vid, 1)
  # a label borne out is not given up for a vessel that was there more
  expect_equal(key(said(1, "2024-01-01"), rbind(wit(1, 1, 1:12, 3, 1), wit(1, 5, 1:12, 9)))$vid, 1)
  # no label: the vessel there most in its own time, not the boat that keeps it company, and nobody on too few days
  w <- rbind(wit(1, 6, 1:12, 9), wit(1, 7, 3:6, 8))
  expect_equal(key(NULL, w)[c("vid", "basis")], data.frame(vid = 6, basis = "witness"), ignore_attr = TRUE)
  expect_equal(key(NULL, wit(1, 7, 3, 9))[c("vid", "basis")], data.frame(vid = NA_real_, basis = "none"), ignore_attr = TRUE)
  # a vessel that is another unit's more is not this one's
  r <- rb_create_vessel_key(rbind(heard(1), heard(2)), NULL, rbind(wit(1, 6, 3:6, 5), wit(2, 6, 1:12, 9)), "unit", "vid")
  expect_equal(r$vid, c(NA, 6))
  # a boat that lands no more comes in to port every day: another's landings there do not take its label from it, but
  # name it where it has none, or where the other landed most times it came in
  w <- cbind(wit(1, 7, 1:12, 9), no_landing = 15)
  expect_equal(key(said(1, "2024-01-01"), w)[c("vid", "basis")], data.frame(vid = 1, basis = "unchecked"), ignore_attr = TRUE)
  expect_equal(key(said(7, "2024-01-01"), w)$basis, "label")
  expect_equal(key(NULL, w)$vid, 7)
  expect_equal(key(said(1, "2024-01-01"), transform(w, no_landing = 2))[c("vid", "basis")], data.frame(vid = 7, basis = "witness"), ignore_attr = TRUE)
  # nor is a vessel looked for on it while that is seen on a unit of its own, but it is from then on
  two <- function(...) rb_create_vessel_key(rbind(heard(1), heard(2)), rbind(said(1, "2024-01-01"), transform(said(7, "2024-01-01"), unit = 2)), ..., id_x = "unit", id_y = "vid")
  w <- cbind(rbind(wit(1, 7, 1:12, 9), wit(2, 7, 1:11, 5)), no_landing = 2)
  expect_equal(two(w)$vid, c(1, 7))
  w <- cbind(rbind(wit(1, 7, 1:12, 9), wit(2, 7, 1:6, 5)), no_landing = 2)
  expect_equal(two(w)[1:2, c("vid", "d1")], data.frame(vid = c(7, 7), d1 = as.Date("2024-01-05")), ignore_attr = TRUE)
  # the first witness that can say anything decides
  w <- list(beside = wit(1, 1, 1:12, 0, 5), landed = wit(1, 1, 1:12, 8))
  expect_equal(key(said(1, "2024-01-01"), w)$basis, "doubted")
  expect_equal(key(said(1, "2024-01-01"), rev(w))[c("basis", "witness")], data.frame(basis = "label", witness = "landed"), ignore_attr = TRUE)
  expect_error(key(), "labels")
  expect_error(key(said(1, "2024-01-01")[-3]), "date")
  expect_error(key(said(1, "2024-01-01"), list(near = data.frame(unit = 1, vid = 1))), "witnesses\\$near")
  expect_error(key(said(1, "2024-01-01"), period = NULL), "period")
  expect_error(key(said(1, "2024-01-01"), min_days = "ten"), "min_days")
  # ids of one name
  r <- rb_create_vessel_key(
    dplyr::rename(heard(1), vid = unit),
    data.frame(vid_x = 1, vid_y = 9, date = as.Date("2024-01-01"))
  )
  expect_equal(r$vid_y, 9)
})

test_that("the key equals a plain computation of its rule, data frame = lazy", {
  set.seed(11)
  months <- seq(as.Date("2023-01-01"), by = "month", length.out = 24)
  units <- 1:40
  t0 <- as.POSIXct("2023-01-01", tz = "UTC")
  x <- tibble::tibble(
    unit = rep(units, each = 2),
    time = t0 + 86400 * as.vector(rbind(sample(0:200, 40, TRUE), sample(300:729, 40, TRUE)))
  )
  # each unit is one vessel, half of them another later; labels late, false or missing; neighbours met now and then
  one <- sample(1:30, 40, TRUE)
  two <- ifelse(stats::runif(40) < 0.5, sample(1:30, 40, TRUE), one)
  change <- sample(6:20, 40, TRUE)
  labels <- tibble::tibble(
    unit = c(units, units, units),
    vid = c(one, two, sample(1:30, 40, TRUE)),
    date = t0 + 86400 * c(sample(-50:100, 40, TRUE), change * 30 + sample(-60:90, 40, TRUE), sample(-50:900, 40, TRUE))
  )
  labels <- labels[c(stats::runif(80) < 0.6, stats::runif(40) < 0.3), ]
  witness <- function(p_right, p_other) {
    all <- expand.grid(period = months, unit = units, vid = 1:30)
    is_it <- all$vid == ifelse(match(all$period, months) < change[all$unit], one[all$unit], two[all$unit])
    all$there <- stats::rbinom(nrow(all), ifelse(is_it, 5, 2), ifelse(is_it, p_right, p_other))
    all$not_there <- stats::rbinom(nrow(all), 3, ifelse(is_it, 0.1, 0.6))
    all$no_landing <- stats::rbinom(nrow(all), 4, ifelse(is_it, 0.1, 0.5))
    all[stats::runif(nrow(all)) < ifelse(is_it, 0.7, 0.15), c("unit", "vid", "period", "there", "not_there", "no_landing")]
  }
  w <- list(beside = witness(0.8, 0.15), landed = witness(0.6, 0.3))
  w$beside <- w$beside[w$beside$unit %% 2 == 0, names(w$beside) != "no_landing"]
  # and some units that no witness ever saw with anyone, or could say nothing of, with a label and without
  w <- lapply(w, function(d) transform(d[d$unit <= 36, ], there = ifelse(unit > 32, 0, there)))
  f <- function(x, labels, w, ...) {
    r <- dplyr::collect(rb_create_vessel_key(x, labels, w, "unit", "vid", ...))
    as.data.frame(r[order(r$unit, r$d1), ])
  }
  for (n in c(3, 10, Inf)) {
    b <- vk_brute(x, labels, w, n)
    r <- f(x, labels, w, min_days = n)
    expect_equal(r, b, ignore_attr = TRUE)
    expect_equal(f(as_lazy(x), as_lazy(labels), lapply(w, as_lazy), min_days = n), b, ignore_attr = TRUE)
  }
  b <- vk_brute(x, labels, w, 3)
  expect_setequal(b$basis, c("label", "other_label", "witness", "unchecked", "doubted", "none"))
  # a unit's rows follow each other from its first day to its last
  expect_true(all(dplyr::lead(r$d1)[-nrow(r)] == r$d2[-nrow(r)] + 1 | diff(r$unit) != 0))
  # the order of the rows given does not matter
  mix <- function(d) d[sample(nrow(d)), ]
  expect_equal(f(mix(x), mix(labels), lapply(w, mix), min_days = Inf), r, ignore_attr = TRUE)
})
