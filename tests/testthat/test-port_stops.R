# The slowest step on each visit, the speed after it, and rb_select_port_calls(), which chooses the visits that part the
# voyages by them (fishycode plan 101). The two speeds are held against a plain loop in R over random tracks.

ps_square <- function(x0, w = 0.02) {
  sf::st_polygon(list(rbind(c(x0, 64), c(x0 + w, 64), c(x0 + w, 64 + w), c(x0, 64 + w), c(x0, 64))))
}
ps_ports <- sf::st_sf(port_id = c("a", "b"), geometry = sf::st_sfc(ps_square(-22), ps_square(-21.4), crs = 4326))
ps_t0 <- as.POSIXct("2024-03-01", tz = "UTC")
ps_pings <- function(min, lon, lat = 64.01, vid = 1L) {
  tibble::tibble(vid = vid, time = ps_t0 + 60 * min, lon = lon, lat = lat)
}
ps_visits <- function(p, ...) rb_create_port_calls(p, ps_ports, method = "visits", ...)

# knots from a row to the next
ps_kn <- function(p) {
  r <- pi / 180
  i <- seq_len(nrow(p) - 1)
  a <- sin((p$lat[i + 1] - p$lat[i]) * r / 2)^2 +
    cos(p$lat[i] * r) * cos(p$lat[i + 1] * r) * sin((p$lon[i + 1] - p$lon[i]) * r / 2)^2
  2 * 3440.065 * asin(pmin(1, sqrt(a))) / (as.numeric(diff(p$time), units = "secs") / 3600)
}

test_that("the two speeds are those of a plain loop over the steps, with and without events", {
  set.seed(101)
  for (k in 1:6) {
    n <- 120
    p <- ps_pings(cumsum(sample(c(2, 10, 30, 200), n, TRUE)), -22.1 + cumsum(rnorm(n, 0.02, 0.02)) %% 0.8)
    p$speed <- ifelse(runif(n) < 0.5, NA, round(rexp(n, 0.3), 1))
    ev <- NULL
    if (k %% 2 == 0) {
      ev <- tibble::tibble(vid = 1L, time = ps_t0 + 60 * sort(runif(8, 0, max(as.numeric(p$time - ps_t0, units = "mins")))),
                           port_id = sample(c("a", "b"), 8, TRUE), good = TRUE)
    }
    v <- ps_visits(p, events = ev)
    h <- which(v$rule == "visit")
    expect_gte(length(h), 3)
    expect_true(all(is.na(v$slow_kn[-h])) && all(is.na(v$left_kn[-h])))
    kn <- ps_kn(p)
    from <- p$time[-n]
    to <- p$time[-1]
    for (i in seq_along(h)) {
      a <- v$T_in[h[i]]
      b <- v$T_out[h[i]]
      nx <- if (i < length(h)) v$T_in[h[i + 1]] else max(p$time) + 1
      slow <- kn[to >= a & from <= b]
      fast <- c(kn[to > b & from < nx], p$speed[p$time > b & p$time < nx])
      expect_equal(v$slow_kn[h[i]], if (length(slow)) min(slow) else NA_real_, tolerance = 1e-6)
      expect_equal(v$left_kn[h[i]], if (any(!is.na(fast))) max(fast, na.rm = TRUE) else NA_real_, tolerance = 1e-6)
    }
  }
})

test_that("a stop is a port call however short, and a pass is none", {
  # tied up for ten minutes in a; through b at speed
  p <- ps_pings(c(0, 10, 20, 30, 40, 50, 60, 70), c(-22.2, -22.1, -21.99, -21.99, -21.8, -21.6, -21.39, -21.2))
  v <- ps_visits(p)
  expect_equal(v$port_id, c("a", "b"))
  s <- rb_select_port_calls(v)
  expect_equal(s$port_id, "a")
  expect_equal(s$n_visits, 1L)
  expect_equal(as.data.frame(s)[names(v)], as.data.frame(v)[1, ], ignore_attr = TRUE)
  # by the length alone, neither; with no limit on it, both
  expect_equal(nrow(rb_select_port_calls(v, still_kn = 0)), 0)
  expect_equal(nrow(rb_select_port_calls(v, still_kn = 0, min_dwell_s = 0)), 2)
  # the voyages are cut there
  w <- rb_create_voyages(p, s, min_pings = 1)
  expect_equal(nrow(w), 2)
})

test_that("where the track cannot show a stop the length decides", {
  # one ping in port between two far apart: the vessel moved at 3 knots on both, over ten hours
  p <- ps_pings(c(0, 300, 600), c(-22.6, -21.99, -22.6))
  v <- ps_visits(p)
  expect_gt(v$slow_kn[v$rule == "visit"], 1)
  expect_equal(nrow(rb_select_port_calls(v)), 1)
  expect_equal(nrow(rb_select_port_calls(v, min_dwell_s = Inf)), 0)
  # and where the record begins in port
  p <- ps_pings(c(0, 10, 20), c(-21.99, -21.8, -21.6))
  expect_equal(rb_select_port_calls(ps_visits(p), min_dwell_s = Inf)$edge, "start")
})

test_that("visits with no sailing between them are one port call", {
  # moored at the edge of a: in, 100 m out, in again, for an hour; then away and back
  lon <- c(-22.2, -21.981, -21.979, -21.981, -21.979, -21.981, -21.8, -21.6, -21.8, -21.99, -21.99, -21.8)
  p <- ps_pings(c(0, 30, 60, 90, 120, 150, 180, 210, 240, 270, 300, 330), lon)
  v <- ps_visits(p, silence_steps = Inf)
  expect_equal(nrow(v), 4)
  s <- rb_select_port_calls(v)
  expect_equal(s$n_visits, c(3L, 1L))
  expect_equal(s$port_call_id, v$port_call_id[c(1, 4)])
  expect_equal(s$T_in, v$T_in[c(1, 4)])
  expect_equal(s$T_out, v$T_out[c(3, 4)])
  expect_equal(s$dur_h, c(2, 0.5))
  expect_gte(s$dur_max_h[1], s$dur_h[1])
  # a told speed between them says it sailed
  q <- p
  q$speed <- c(NA, NA, 6, rep(NA, 9))
  expect_equal(rb_select_port_calls(ps_visits(q, silence_steps = Inf))$n_visits, c(1L, 2L, 1L))
  # and so does having been somewhere else
  on_land <- data.frame(vid = 1L, time = ps_t0 + 60 * 60)
  expect_equal(rb_select_port_calls(v, apart = on_land)$n_visits, c(1L, 2L, 1L))
  expect_equal(rb_select_port_calls(v, apart = transform(on_land, vid = 2L))$n_visits, c(3L, 1L))
})

test_that("a visit passed by between two stops at one port is sailing, and a silence there is not", {
  v <- tibble::tibble(
    vid = 1L, port_call_id = 1:3, port_id = "a", T_in = ps_t0 + 3600 * c(0, 4, 8), T_out = T_in + 1800, dur_h = 0.5,
    dur_max_h = c(1, 1, 1), rule = "visit", evidence = c("events", "pings", "pings"), edge = NA_character_,
    slow_kn = c(0, 5, 0), left_kn = c(0.2, 0.2, 9)
  )
  expect_equal(rb_select_port_calls(v)$port_call_id, c(1L, 3L))
  # the same row as a silence, left out or chosen
  v$rule[2] <- v$evidence[2] <- "silence"
  v$slow_kn[2] <- v$left_kn[2] <- NA
  s <- rb_select_port_calls(v)
  expect_equal(s$n_visits, 2L)
  expect_equal(s$evidence, "events+pings")
  v$dur_max_h[2] <- 3
  s <- rb_select_port_calls(v)
  expect_equal(s$n_visits, 3L)
  expect_equal(s$rule, "visit")
  expect_equal(s$left_kn, 9)
  # the speed after the visit before a silence covers the silence
  v$left_kn[1] <- 5
  expect_equal(rb_select_port_calls(v)$n_visits, c(1L, 1L, 1L))
})

test_that("a lazy table gives a lazy answer, and leaves the result alone on the connection", {
  p <- ps_pings(c(0, 10, 20, 30, 40, 50, 60, 70), c(-22.2, -22.1, -21.99, -21.99, -21.8, -21.6, -21.39, -21.2))
  v <- ps_visits(p)
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  l <- dplyr::copy_to(con, v, "v")
  s <- rb_select_port_calls(l)
  expect_s3_class(s, "tbl_lazy")
  expect_equal(dplyr::collect(s), rb_select_port_calls(v), ignore_attr = TRUE)
  expect_equal(nrow(DBI::dbGetQuery(con, "SELECT * FROM duckdb_tables() WHERE starts_with(table_name, 'rb_')")), 1)
})

test_that("what is missing or makes no sense is said", {
  v <- ps_visits(ps_pings(c(0, 10), c(-21.99, -21.8)))
  expect_error(rb_select_port_calls(v[setdiff(names(v), "slow_kn")]), "slow_kn")
  expect_error(rb_select_port_calls(v, still_kn = -1), "still_kn")
  expect_error(rb_select_port_calls(v, min_dwell_s = NA), "min_dwell_s")
  expect_error(rb_select_port_calls(v, apart = data.frame(vid = 1)), "apart")
  expect_error(rb_select_port_calls(list()), "visits")
  expect_equal(nrow(rb_select_port_calls(v[0, ])), 0)
})
