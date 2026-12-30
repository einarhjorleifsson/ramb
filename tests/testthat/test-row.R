# The row functions (row.R): rb_clock(), rb_flag(), rb_port(), rb_voyage(). Each against the functions it stands on,
# on a data frame and a lazy table, and the four as one string. The shared contract (every row back in its order, the
# construct as it came, nothing left behind) is in test-etiquette.R.

utc <- function(x) as.POSIXct(x, tz = "UTC")
box <- function(x, y, r = 0.02) {
  sf::st_polygon(list(cbind(
    x + r * c(-1, 1, 1, -1, -1),
    y + r * c(-1, -1, 1, 1, -1)
  )))
}
row_ports <- function() {
  sf::st_sf(
    port_id = c(1L, 2L, 3L),
    geometry = sf::st_sfc(box(-20, 64), box(-19, 64), box(-18, 64), crs = 4326)
  )
}
# a vessel at the hours `h` and longitudes `lon` along 64 N
row_track <- function(h, lon, vid = 1L) {
  data.frame(
    vid = vid,
    time = utc("2024-01-01") + 3600 * h,
    lon = lon,
    lat = 64
  )
}
# out of port 1, to port 2 for three hours, back to port 1, a ping an hour
row_trip <- function(vid = 1L) {
  row_track(
    0:15,
    c(
      -20,
      -20,
      -20,
      -19.8,
      -19.6,
      -19.3,
      -19,
      -19,
      -19,
      -19,
      -19.3,
      -19.6,
      -19.8,
      -20,
      -20,
      -20
    ),
    vid
  )
}
read_back <- function(dir, name) {
  as.data.frame(dplyr::collect(rb_read_parquet(file.path(
    dir,
    paste0(name, ".parquet")
  ))))
}
# a lazy result as a data frame in the order of `d`, by its row number `i`
back <- function(x) {
  x <- as.data.frame(dplyr::collect(x))
  x <- x[order(x$i), ]
  rownames(x) <- NULL
  x
}

two_feeds <- function() {
  east <- function(s) {
    -20 + 10 * 1852 / 3600 * s / (6371000 * pi / 180 * cos(64 * pi / 180))
  }
  a <- seq(0, by = 60, length.out = 120)
  b <- seq(5, max(a), by = 37)
  d <- rbind(
    data.frame(
      vid = 1L,
      time = utc("2024-03-01") + a,
      lon = east(a),
      lat = 64,
      speed = 10,
      feed = "a"
    ),
    data.frame(
      vid = 1L,
      time = utc("2024-03-01") + b,
      lon = east(b - 30),
      lat = 64,
      speed = 10,
      feed = "b"
    )
  )
  d$i <- seq_len(nrow(d))
  d
}

test_that("rb_clock() is rb_add_ping_clock(), and saves the lags it took off", {
  d <- two_feeds()
  dir <- withr::local_tempdir()
  h <- rb_clock(d, reference = "a", save_to = dir)
  expect_equal(h, rb_add_ping_clock(d, reference = "a", stream = feed))
  expect_equal(unique(h$lag_s[h$feed == "b"]), 30)
  expect_equal(back(rb_clock(as_lazy(d), reference = "a")), h)
  s <- read_back(dir, "ping_lag")
  expect_equal(sum(s$n_pings), nrow(d))
  expect_equal(unique(s$lag_s[s$feed == "b"]), 30)
  expect_equal(
    names(s),
    c(
      "vid",
      "feed",
      "month",
      "lag_basis",
      "n_pings",
      "lag_s",
      "lag_min_s",
      "lag_max_s"
    )
  )
  # the lazy route saves the same table
  dir2 <- withr::local_tempdir()
  rb_clock(as_lazy(d), reference = "a", save_to = dir2)
  expect_equal(read_back(dir2, "ping_lag"), s)
})

test_that("rb_clock() leaves one feed as it is, named or not, and asks for the reference of several", {
  d <- two_feeds()
  one <- d[d$feed == "a", ]
  for (x in list(one, one[names(one) != "feed"])) {
    h <- rb_clock(x)
    expect_equal(h$time, x$time)
    expect_equal(h$time_delivered, x$time)
    expect_true(all(h$lag_s == 0 & h$lag_basis == "none"))
  }
  expect_error(rb_clock(d), "`reference` is needed")
  expect_error(
    rb_clock(one[names(one) != "feed"], reference = "a"),
    "names no feed"
  )
  expect_error(rb_clock(rb_clock(one)), "already has")
  # a ping of no feed, or of no vessel, is not moved
  d$feed[3] <- NA
  d$vid[5] <- NA
  h <- rb_clock(d, reference = "a")
  expect_equal(h$time[c(3, 5)], d$time[c(3, 5)])
  expect_equal(h$lag_basis[c(3, 5)], c("unmeasured", "unmeasured"))
})

test_that("rb_flag() flags as rb_flag_ping() does, and fills in the speed from the good pings", {
  d <- row_track(
    c(0:5, 5) / 10,
    c(-20, -19.98, 0, -19.94, -19.92, -19.9, -19.9)
  )
  d$i <- seq_len(nrow(d))
  f <- rb_flag(d)
  expect_equal(f$ping_flag, rb_flag_ping(d)$ping_flag)
  expect_equal(f$ping_flag[3], "impossible")
  expect_equal(sum(f$ping_flag %in% "duplicate"), 1)
  # the wrong place is no neighbour: the speed is the same across it
  good <- is.na(f$ping_flag)
  expect_equal(f$speed_basis, ifelse(good, "derived", "none"))
  expect_true(all(is.na(f$speed[!good])))
  km <- rb_calc_distance(-20, 64, -19.98, 64) / 1852
  expect_equal(f$speed[good], rep(km / 0.1, sum(good)), tolerance = 0.005)
  expect_false("speed_delivered" %in% names(f))
  expect_equal(back(rb_flag(as_lazy(d))), f)
})

test_that("rb_flag() keeps the speed told, and what it replaces", {
  d <- row_track(0:5 / 10, -20 + 0.02 * 0:5)
  d$i <- seq_len(nrow(d))
  d$speed <- c(5, NA, 102.3, 0, 5, 5)
  f <- rb_flag(d)
  expect_equal(
    f$speed_basis,
    c("recorded", "derived", "derived", "recorded", "recorded", "recorded")
  )
  expect_equal(f$speed_delivered, d$speed)
  expect_equal(f$speed[c(1, 4)], c(5, 0))
  expect_true(all(f$speed[2:3] > 4 & f$speed[2:3] < 7))
  # a unit that tells 0 all day tells none
  d$speed <- 0
  f <- rb_flag(d)
  expect_true(all(f$speed_basis == "derived" & f$speed > 4))
  expect_equal(back(rb_flag(as_lazy(d))), f)
  # the speed is worked out on the time as it was delivered, within one device of one feed
  d$speed <- NULL
  d$time_delivered <- d$time
  d$time <- d$time + 1000 * (0:5)
  expect_equal(rb_flag(d)$speed, f$speed)
  two <- rbind(transform(d, unit = "x"), transform(d, unit = "y", lat = 64.001))
  two$time_delivered[7:12] <- two$time_delivered[7:12] + 30
  two$time <- two$time_delivered
  expect_equal(rb_flag(two)$speed[1:6], f$speed)
})

test_that("rb_flag() keeps a user's own flag, leaves a ping with no vessel alone, and orders the feeds itself", {
  d <- row_track(0:5 / 10, -20 + 0.02 * 0:5)
  d$i <- seq_len(nrow(d))
  d$ping_flag <- c(NA, "ashore", NA, NA, NA, NA)
  f <- rb_flag(d)
  expect_equal(f$ping_flag, d$ping_flag)
  expect_true(is.na(f$speed[2]))
  d$ping_flag <- NULL
  d$vid[2:4] <- NA
  d$lon[3] <- 5
  f <- rb_flag(d)
  expect_true(all(is.na(f$ping_flag)))
  expect_equal(f$speed_basis[2:4], rep("none", 3))
  expect_equal(back(rb_flag(as_lazy(d))), f)
  # two feeds at one time: the one with more pings stays
  e <- row_track(c(0, 1, 2, 2) / 10, c(-20, -19.98, -19.96, -19.96))
  e$feed <- c("many", "many", "many", "few")
  expect_equal(rb_flag(e)$ping_flag, c(NA, NA, NA, "duplicate"))
  expect_equal(
    rb_flag(e, priority = c("few", "many"))$ping_flag,
    c(NA, NA, "duplicate", NA)
  )
})

test_that("rb_flag() saves the flagged pings with their evidence, which the pings do not get", {
  d <- row_track(
    c(0:5, 5) / 10,
    c(-20, -19.98, 0, -19.94, -19.92, -19.9, -19.9)
  )
  dir <- withr::local_tempdir()
  f <- rb_flag(d, save_to = dir)
  expect_equal(f, rb_flag(d))
  s <- read_back(dir, "ping_flagged")
  expect_equal(sort(s$ping_flag), c("duplicate", "impossible"))
  expect_true(all(
    c("ping_flag_prev_dt_s", "ping_flag_next_dist_m") %in% names(s)
  ))
  dir2 <- withr::local_tempdir()
  expect_equal(
    dplyr::collect(rb_flag(as_lazy(d), save_to = dir2)) |> nrow(),
    nrow(d)
  )
  expect_equal(read_back(dir2, "ping_flagged"), s)
})

test_that("rb_port() and rb_voyage() give the port calls and voyages of the functions they stand on", {
  d <- rbind(row_trip(1L), row_trip(2L))
  d$i <- seq_len(nrow(d))
  P <- row_ports()
  dir <- withr::local_tempdir()
  r <- rb_voyage(rb_port(d, P, save_to = dir), save_to = dir)
  visits <- rb_create_port_calls(d, P, method = "visits")
  calls <- dplyr::filter(visits, dur_max_h >= 2)
  v <- rb_create_voyages(d, calls, min_pings = 1, by_year = FALSE)
  a <- rb_add_voyages(d, v, calls, by_year = FALSE)
  expect_equal(r$port_call_id, a$port_call_id)
  expect_equal(r$port_id, a$port_call_port_id)
  expect_equal(r$voyage_id, a$voyage_id)
  expect_equal(
    r$port_from[r$vid == 1],
    c(rep(NA, 3), rep(1, 3), rep(NA, 4), rep(2, 3), rep(NA, 3))
  )
  expect_equal(
    r$port_to[r$vid == 1],
    c(rep(NA, 3), rep(2, 3), rep(NA, 4), rep(1, 3), rep(NA, 3))
  )
  expect_equal(unique(r$voyage_basis), c("none", "port_calls"))
  expect_equal(nrow(read_back(dir, "port_visit")), nrow(visits))
  expect_equal(nrow(read_back(dir, "port_call")), nrow(calls))
  s <- read_back(dir, "voyage")
  expect_equal(
    s[c("vid", "voyage_id", "T1", "T2", "port_from", "port_to", "n_pings")],
    as.data.frame(v)[c(
      "vid",
      "voyage_id",
      "T1",
      "T2",
      "port_from",
      "port_to",
      "n_pings"
    )],
    ignore_attr = TRUE
  )
  # lazy, in one string
  expect_equal(back(rb_voyage(rb_port(as_lazy(d), P))), r)
})

test_that("a port call that no ping was heard in still parts two voyages", {
  # at sea by port 2, silent for ten hours, at sea by port 2 again
  h <- c(0, 1, 2, 3, 4, 5, 15, 16, 17, 18, 19, 20)
  d <- row_track(
    h,
    c(-20, -20, -20, -19.8, -19.6, -19.3, -19.3, -19.6, -19.8, -20, -20, -20)
  )
  P <- row_ports()
  # the silence shows it
  r <- rb_voyage(rb_port(d, P))
  expect_false(2L %in% r$port_id)
  expect_equal(r$voyage_id, c(NA, NA, NA, 1, 1, 1, 2, 2, 2, NA, NA, NA))
  expect_equal(r$port_to[4:6], rep(2L, 3))
  expect_equal(r$port_from[7:9], rep(2L, 3))
  # with port messages the silence is not used, and the messages show it
  ev <- data.frame(
    vid = 1L,
    time = utc("2024-01-01") + 3600 * c(7, 13),
    io = c("I", "U"),
    port_id = 2L
  )
  far <- data.frame(vid = 9L, time = utc("2024-01-01"), io = "I", port_id = 1L)
  expect_equal(
    max(rb_voyage(rb_port(d, P, port_events = far))$voyage_id, na.rm = TRUE),
    1
  )
  r2 <- rb_voyage(rb_port(d, P, port_events = ev))
  expect_equal(r2$voyage_id, r$voyage_id)
  # messages with no arrival or departure are believed; one marked not good is not
  expect_equal(
    rb_voyage(rb_port(
      d,
      P,
      port_events = ev[c("vid", "time", "port_id")]
    ))$voyage_id,
    r$voyage_id
  )
  bad <- transform(ev, good = FALSE)
  expect_equal(
    max(rb_voyage(rb_port(d, P, port_events = bad))$voyage_id, na.rm = TRUE),
    1
  )
  expect_error(rb_port(d, P, port_events = ev["vid"]), "`time`, `port_id`")
})

test_that("a flagged ping and one with no vessel take no part, and get empty columns", {
  d <- row_trip()
  P <- row_ports()
  want <- rb_voyage(rb_port(d, P))
  x <- rbind(
    transform(d, ping_flag = NA_character_),
    # in the middle of the first voyage, in port 3; and a ping of no vessel
    transform(row_track(4.5, -18), ping_flag = "impossible"),
    transform(row_track(4.6, -19, NA_integer_), ping_flag = NA)
  )
  r <- rb_voyage(rb_port(x, P))
  new <- setdiff(names(want), names(d))
  expect_equal(r[seq_len(nrow(d)), new], want[new])
  expect_true(all(is.na(r[17:18, new])))
})

test_that("a short visit is no port call, and the open ends of a track are named", {
  # through port 2 in one ping, never seen in port else
  d <- row_track(0:4 / 2, c(-19.4, -19.2, -19, -18.8, -18.6))
  P <- row_ports()
  r <- rb_voyage(rb_port(d, P))
  expect_true(all(is.na(r$port_call_id)))
  expect_equal(r$voyage_id, rep(1L, 5))
  expect_equal(unique(r$voyage_basis), "open")
  r <- rb_voyage(rb_port(d, P, min_dwell_s = 0))
  expect_equal(r$port_id, c(NA, NA, 2, NA, NA))
  expect_equal(
    r$voyage_basis,
    c("open_start", "open_start", "none", "open_end", "open_end")
  )
  # the pings before the first port call know the port ahead
  expect_equal(r$port_to[1:2], c(2L, 2L))
  expect_true(all(is.na(r$last_port_call_id[1:2])))
})

test_that("the rows say what they miss, and refuse to run twice", {
  d <- row_trip()
  P <- row_ports()
  expect_error(rb_port(d), "`ports` must be an sf object")
  expect_error(rb_voyage(d), "rb_port")
  r <- rb_port(d, P)
  expect_error(rb_port(r, P), "already has")
  expect_error(rb_port(d, P, min_dwell_s = NA), "min_dwell_s")
  expect_error(rb_port(d, P, save_to = 1), "`save_to`")
})

test_that("the four in one string", {
  d <- row_trip()
  d <- d[c(5, 3, 1:2, 4, 6:16), ]
  rownames(d) <- NULL
  d$i <- seq_len(nrow(d))
  P <- row_ports()
  dir <- withr::local_tempdir()
  one <- d |> rb_clock() |> rb_flag() |> rb_port(P) |> rb_voyage()
  expect_equal(one[names(d)], d)
  expect_equal(
    d |>
      rb_clock(save_to = dir) |>
      rb_flag(save_to = dir) |>
      rb_port(P, save_to = dir) |>
      rb_voyage(save_to = dir),
    one
  )
  expect_setequal(
    list.files(dir),
    paste0(
      c("ping_lag", "ping_flagged", "port_visit", "port_call", "voyage"),
      ".parquet"
    )
  )
  expect_equal(
    back(as_lazy(d) |> rb_clock() |> rb_flag() |> rb_port(P) |> rb_voyage()),
    one,
    ignore_attr = TRUE
  )
})

test_that("the rows leave nothing on the connection, and a lazy rb_port() one table", {
  d <- row_trip()
  P <- row_ports()
  ev <- data.frame(
    vid = 1L,
    time = utc("2024-01-01") + 3600 * c(6, 9),
    io = c("I", "U"),
    port_id = 2L
  )
  con <- .rb_connection()
  dir <- withr::local_tempdir()
  # made before the count: a lazy table of the test's own
  lazy_ev <- as_lazy(ev)
  lazy_d <- as_lazy(d)
  made <- function() {
    c(
      DBI::dbGetQuery(
        con,
        "SELECT table_name FROM duckdb_tables() WHERE starts_with(table_name, 'rb_')"
      )[[1]],
      DBI::dbGetQuery(
        con,
        "SELECT view_name FROM duckdb_views() WHERE starts_with(view_name, 'rb_')"
      )[[1]]
    )
  }
  rb_port(d, P)
  before <- made()
  for (e in list(NULL, ev, lazy_ev)) {
    r <- rb_voyage(rb_port(d, P, port_events = e, save_to = dir), save_to = dir)
    expect_equal(max(r$voyage_id, na.rm = TRUE), 2)
    expect_setequal(made(), before)
  }
  # on an error too
  expect_error(
    rb_port(d, P, port_events = transform(ev, io = "X"), save_to = dir),
    "arrival"
  )
  expect_error(rb_port(d, P, port_events = ev["vid"]))
  expect_setequal(made(), before)
  lazy <- rb_port(lazy_d, P, port_events = lazy_ev)
  expect_length(setdiff(made(), before), 1)
  # and it stays readable after another call
  rb_port(d, P)
  expect_equal(nrow(dplyr::collect(lazy)), nrow(d))
})

test_that("rb_effort() is rb_add_effort() within the voyage, with the engine power of the year", {
  d <- row_trip()
  d$i <- seq_len(nrow(d))
  r <- rb_voyage(rb_port(d, row_ports()))
  e <- rb_effort(r, data.frame(vid = 1L, kw = 100))
  sea <- !is.na(r$voyage_id)
  a <- rb_add_effort(r[sea, ], by = "voyage_id")
  expect_equal(e$hours[sea], a$hours)
  expect_equal(e$interval_flag[sea], a$interval_flag)
  expect_equal(e$kw_hours, e$hours * 100)
  # no time runs across the edge of a port call: each voyage and each call has one ping with none
  expect_equal(sum(e$interval_flag %in% "edge"), 5)
  expect_equal(
    back(rb_effort(as_lazy(r), as_lazy(data.frame(vid = 1L, kw = 100)))),
    e
  )
  # by year, across New Year; a year not told has no engine power
  y <- data.frame(vid = 1L, time = utc("2023-12-31 22:00") + 3600 * 0:4)
  k <- rb_effort(y, data.frame(vid = 1L, year = 2023:2024, kw = c(10, 20)))
  expect_equal(k$kw_hours, c(10, 10, 20, 20, NA))
  k <- rb_effort(y, data.frame(vid = 1L, year = 2023L, kw = 10))
  expect_equal(k$kw_hours, c(10, 10, NA, NA, NA))
  expect_equal(k$hours, c(1, 1, 1, 1, NA))
})

test_that("rb_port() is not misled by the user's own columns, whatever their names", {
  # `id` gave wrong port calls and `T_out` put every ping in port, without a message, until 2026.12.30.3
  P <- row_ports()
  d <- row_trip()
  d$i <- seq_len(nrow(d))
  want <- rb_voyage(rb_port(d, P))
  expect_equal(max(want$voyage_id, na.rm = TRUE), 2)
  own <- c(
    "id", "ID", "id0", "T_in", "T_out", "T_out0", "evidence", "evidence0",
    "port0", "port1", "port9", "calls", "c", "f", "p", "j", "k", "w"
  )
  for (n in own) {
    x <- d
    x[[n]] <- if (startsWith(n, "T_")) d$time + 7 else 101:116
    r <- rb_voyage(rb_port(x, P))
    expect_equal(r[names(want)], want, info = n)
    expect_equal(r[[n]], x[[n]], info = n)
  }
  # all but `ID` at once, which DuckDB takes for `id`; lazy
  x <- d
  x[setdiff(own, "ID")] <- 101:116
  r <- back(rb_voyage(rb_port(as_lazy(x), P)))
  expect_equal(r[names(want)], want)
  expect_equal(r[names(x)], x)
})

test_that("rb_effort() skips the flagged pings, caps a silence, and gives the area only for a width", {
  d <- row_track(c(0, 1, 2, 3, 10), -20)
  d$ping_flag <- c(NA, "impossible", NA, NA, NA)
  e <- rb_effort(d)
  expect_equal(e$hours, c(2, NA, 1, 2, NA))
  expect_equal(e$interval_flag, c(NA, NA, NA, "capped", "edge"))
  expect_equal(e$effort_basis, c("derived", NA, "derived", "derived", "none"))
  expect_true(all(is.na(e$kw_hours)))
  expect_false("pressure" %in% names(e))
  expect_equal(rb_effort(d, max_interval_s = Inf)$hours[4], 7)
  d$width <- 100
  d$speed <- 3
  expect_equal(rb_effort(d)$pressure[3], 3 * 1.852 * 0.1)
  # power on the pings
  d$kw <- 50
  expect_equal(rb_effort(d)$kw_hours[3], 50)
  expect_error(
    rb_effort(d, data.frame(vid = 1L, kw = 5)),
    "both have a column `kw`"
  )
  d$kw <- NULL
  expect_error(
    rb_effort(d, data.frame(vid = c(1L, 1L), kw = 5)),
    "one row for each `vid`"
  )
  expect_error(rb_effort(d, data.frame(vid = 1L)), "`kw`")
  expect_error(rb_effort(e), "already has")
})
