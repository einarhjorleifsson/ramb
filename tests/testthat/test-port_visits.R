# rb_create_port_calls(method = "visits") (fishycode plan 092 §13.4): every run of pings and good events in one port,
# and every silence between two pings outside the ports in which the vessel had time for a port, each with its two
# lengths. Held against a plain loop in R over random tracks; then each of its promises on a track made for it.

vs_square <- function(x0, y0, w = 0.02) {
  sf::st_polygon(list(rbind(c(x0, y0), c(x0 + w, y0), c(x0 + w, y0 + w), c(x0, y0 + w), c(x0, y0))))
}
vs_ports <- sf::st_sf(
  port_id = c("a", "b", "c"),
  geometry = sf::st_sfc(vs_square(-22, 64), vs_square(-21.4, 64), vs_square(-21.7, 64.2), crs = 4326)
)
vs_t0 <- as.POSIXct("2024-03-01", tz = "UTC")
vs_pings <- function(min, lon, lat = 64.01, vid = 1L) {
  tibble::tibble(vid = vid, time = vs_t0 + 60 * min, lon = lon, lat = lat)
}

# the rules read off the help page, a row at a time
vs_loop <- function(p, ports, events = NULL, v_kn = 8, steps = 2, crs_m = 3575) {
  gm <- sf::st_geometry(sf::st_transform(ports, crs_m))
  pt <- sf::st_point_on_surface(gm)
  ms <- v_kn * 1852 / 3600
  xy <- function(lon, lat) {
    sf::st_transform(sf::st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"), crs = 4326), crs_m)
  }
  inside <- lengths(sf::st_intersects(sf::st_as_sf(p, coords = c("lon", "lat"), crs = 4326), ports))
  p$port <- NA_character_
  hit <- suppressMessages(sf::st_intersects(sf::st_as_sf(p, coords = c("lon", "lat"), crs = 4326), ports))
  p$port[inside > 0] <- ports$port_id[unlist(hit)]
  p$ping <- 1
  if (!is.null(events)) {
    e <- events[events$good %in% TRUE, ]
    if (nrow(e)) {
      p <- rbind(p, tibble::tibble(vid = e$vid, time = e$time, lon = NA, lat = NA, port = e$port_id, ping = 0))
    }
  }
  from <- function(r, port) {
    # the way between a row and a port's polygon: from the ping, or from the port an event names
    g <- if (is.na(r$lon)) pt[match(r$port, ports$port_id)] else sf::st_geometry(xy(r$lon, r$lat))
    as.numeric(sf::st_distance(g, gm[match(port, ports$port_id)]))
  }
  out <- list()
  for (id in unique(p$vid)) {
    q <- p[p$vid == id, ]
    q <- q[order(q$time, q$ping, q$lon, q$lat), ]
    n <- nrow(q)
    sea <- q[q$ping == 1, ]
    dt <- as.numeric(diff(sea$time), units = "secs")
    usual <- stats::median(dt[is.na(sea$port[-1]) & is.na(sea$port[-nrow(sea)]) & dt > 0])
    # runs in port
    run <- cumsum(c(TRUE, !mapply(identical, q$port[-1], q$port[-n])))
    for (k in unique(run[!is.na(q$port)])) {
      i <- which(run == k)
      b <- if (min(i) > 1) q[min(i) - 1, ]
      a <- if (max(i) < n) q[max(i) + 1, ]
      heard <- as.numeric(q$time[max(i)]) - as.numeric(q$time[min(i)])
      most <- if (is.null(a) || is.null(b)) {
        Inf
      } else {
        as.numeric(a$time) - as.numeric(b$time) - (from(b, q$port[i[1]]) + from(a, q$port[i[1]])) / ms
      }
      out[[length(out) + 1]] <- data.frame(
        vid = id, port_id = q$port[i[1]], T_in = as.numeric(q$time[min(i)]), T_out = as.numeric(q$time[max(i)]),
        dur_max_h = max(most, heard) / 3600, rule = "visit"
      )
    }
    # silences
    last <- NULL
    for (i in seq_len(n - 1)) {
      if (!is.na(q$port[i]) || !is.na(q$port[i + 1])) next
      gap <- as.numeric(q$time[i + 1]) - as.numeric(q$time[i])
      if (is.na(usual) || gap <= steps * usual) next
      d0 <- vapply(ports$port_id, function(h) from(q[i, ], h), numeric(1))
      d9 <- vapply(ports$port_id, function(h) from(q[i + 1, ], h), numeric(1))
      j <- which.min(d0 + d9)
      if (gap - (d0[j] + d9[j]) / ms <= steps * usual) next
      s <- data.frame(
        vid = id, port_id = ports$port_id[j], T_in = as.numeric(q$time[i]) + d0[j] / ms,
        T_out = as.numeric(q$time[i + 1]) - d9[j] / ms, dur_max_h = NA, rule = "silence", row.names = NULL
      )
      if (!is.null(last) && last$to == i && last$port == s$port_id) {
        out[[last$k]]$T_out <- s$T_out
        last$to <- i + 1
      } else {
        out[[length(out) + 1]] <- s
        last <- list(k = length(out), to = i + 1, port = s$port_id)
      }
    }
  }
  out <- do.call(rbind, out)
  k <- out$rule == "silence"
  out$dur_max_h[k] <- (out$T_out[k] - out$T_in[k]) / 3600
  out[order(out$vid, out$T_in, out$T_out), ]
}

test_that("the visits are those of a plain loop over the rows, with and without events", {
  p <- withr::with_seed(11, {
    dplyr::bind_rows(lapply(1:12, function(id) {
      n <- 150
      # a walk among the ports, pings 1 to 12 minutes apart with now and then hours of silence
      step <- sample(c(1, 2, 5, 10, 12), n, TRUE)
      quiet <- stats::runif(n) < 0.08
      step[quiet] <- round(stats::runif(sum(quiet), 20, 900))
      at <- sample(3, n, TRUE)
      hold <- cumsum(stats::runif(n) < 0.12)
      at <- at[match(hold, hold)]
      vs_pings(cumsum(step), c(-21.99, -21.39, -21.69)[at] + stats::rnorm(n, 0, 0.02),
               c(64.01, 64.01, 64.21)[at] + stats::rnorm(n, 0, 0.01), id)
    }))
  })
  e <- withr::with_seed(12, {
    i <- sample(nrow(p), 60)
    tibble::tibble(vid = p$vid[i], time = p$time[i] + 17, port_id = sample(c("a", "b", "c"), 60, TRUE),
                   good = sample(c(TRUE, TRUE, FALSE, NA), 60, TRUE))
  })
  for (ev in list(NULL, e)) {
    a <- rb_create_port_calls(p[sample(nrow(p)), ], vs_ports, method = "visits", events = ev, speed_kn = 8)
    b <- vs_loop(p, vs_ports, ev)
    expect_gt(sum(b$rule == "silence"), 20)
    expect_equal(nrow(a), nrow(b))
    expect_equal(a$port_id, b$port_id)
    expect_equal(a$rule, b$rule)
    expect_equal(as.numeric(a$T_in), b$T_in, tolerance = 1e-9)
    expect_equal(as.numeric(a$T_out), b$T_out, tolerance = 1e-9)
    expect_equal(a$dur_max_h, b$dur_max_h, tolerance = 1e-5)
    expect_equal(a$dur_h, as.numeric(a$T_out - a$T_in, units = "hours"))
    # a lazy table gives the same
    l <- rb_create_port_calls(as_lazy(p), vs_ports, method = "visits", events = ev, speed_kn = 8)
    expect_s3_class(l, "tbl_lazy")
    expect_equal(as.data.frame(dplyr::arrange(dplyr::collect(l), vid, port_call_id)), as.data.frame(a), ignore_attr = TRUE)
  }
})

test_that("one ping in a port is a visit, and its two lengths hold the truth between them", {
  # at sea, one ping in port a at 60 minutes, at sea 5 km east at 0 and at 120
  p <- vs_pings(c(-20, -10, 0, 60, 120, 130, 140), c(-21.7, -21.8, -21.88, -21.99, -21.88, -21.8, -21.7))
  a <- rb_create_port_calls(p, vs_ports, method = "visits", speed_kn = 10)
  expect_equal(nrow(a), 1)
  expect_equal(a$dur_h, 0)
  # 4.8 km each way at 10 knots is 15.6 minutes
  expect_gt(a$dur_max_h, 1.4)
  expect_lt(a$dur_max_h, 1.6)
  expect_equal(rb_create_port_calls(p, vs_ports, method = "visits", speed_kn = NULL)$dur_max_h, 2)
})

test_that("a silence is a visit where the vessel had time for a port, at the nearest on its way", {
  near <- vs_pings(c(0:5 * 10, 50 + 180, 240, 250), c(rep(-21.6, 4), -21.5, -21.45, -21.45, -21.5, -21.6))
  a <- rb_create_port_calls(near, vs_ports, method = "visits", speed_kn = 10)
  expect_equal(a$rule, "silence")
  expect_equal(a$port_id, "b")
  expect_equal(a$dur_h, a$dur_max_h)
  expect_true(a$T_in > near$time[6] && a$T_out < near$time[7])
  # too short for the way there and back with two steps left, too far off, or no silences asked for: none
  short <- vs_pings(c(0:5 * 10, 50 + 25, 85, 95), near$lon)
  expect_equal(nrow(rb_create_port_calls(short, vs_ports, method = "visits", speed_kn = 10)), 0)
  far <- vs_pings(c(0:5 * 10, 50 + 180, 240, 250), near$lon + 3)
  expect_equal(nrow(rb_create_port_calls(far, vs_ports, method = "visits", speed_kn = 10)), 0)
  expect_equal(nrow(rb_create_port_calls(near, vs_ports, method = "visits", speed_kn = 10, silence_steps = Inf)), 0)
  expect_equal(nrow(rb_create_port_calls(near, vs_ports, method = "visits", speed_kn = NULL)), 0)
})

test_that("a vessel moored just outside the polygon is one visit, not one a ping", {
  # a ping a minute at sea, one in five minutes for ten hours 60 m east of port a's edge
  p <- vs_pings(c(0:200, 200 + 5 * 1:120, 801:1000), c(rep(-21.7, 201), rep(-21.9788, 120), rep(-21.7, 200)))
  a <- rb_create_port_calls(p, vs_ports, method = "visits", speed_kn = 10)
  expect_equal(nrow(a), 1)
  expect_equal(a$port_id, "a")
  expect_gt(a$dur_h, 9.8)
})

test_that("a record that begins or ends in port has no longest length", {
  p <- vs_pings(0:9 * 10, c(-21.99, -21.99, -21.8, -21.6, -21.5, -21.45, -21.39, -21.39, -21.39, -21.39))
  a <- rb_create_port_calls(p, vs_ports, method = "visits", speed_kn = 10)
  expect_equal(a$edge, c("start", "end"))
  expect_equal(a$dur_max_h, c(Inf, Inf))
  b <- rb_create_port_calls(p[7:10, ], vs_ports, method = "visits", speed_kn = 10)
  expect_equal(b$edge, "both")
})

test_that("a good event is enough, and one that is not good says nothing", {
  p <- vs_pings(0:12 * 10, seq(-21.9, -21.6, length.out = 13))
  e <- tibble::tibble(vid = 1L, time = vs_t0 + 60 * c(35, 38, 95), port_id = c("c", "c", "b"), good = c(TRUE, TRUE, NA))
  a <- rb_create_port_calls(p, vs_ports, method = "visits", events = e, speed_kn = 10)
  expect_equal(nrow(a), 1)
  expect_equal(a$evidence, "events")
  expect_equal(a$dur_h, 3 / 60)
  expect_true(is.na(a$T_in_ping))
  expect_error(
    rb_create_port_calls(p, vs_ports, method = "visits", events = e[c("vid", "time", "port_id")]),
    "rb_flag_port_event"
  )
})

test_that("the voyages are cut at the visits chosen, and a visit left out stays in the voyage", {
  # port a, ten minutes in port c on the way, port b
  p <- vs_pings(0:40 * 10, c(rep(-21.99, 12), seq(-21.9, -21.7, length.out = 8), -21.69, -21.69,
                             seq(-21.65, -21.45, length.out = 7), rep(-21.39, 12)),
                c(rep(64.01, 12), seq(64.05, 64.19, length.out = 8), 64.21, 64.21,
                  seq(64.18, 64.05, length.out = 7), rep(64.01, 12)))
  a <- rb_create_port_calls(p, vs_ports, method = "visits", speed_kn = 10)
  expect_equal(a$port_id, c("a", "c", "b"))
  every <- rb_create_voyages(p, a, min_pings = 1)
  expect_equal(every$port_from, c("a", "c"))
  expect_equal(every$port_to, c("c", "b"))
  long <- rb_create_voyages(p, dplyr::filter(a, dur_max_h >= 2), min_pings = 1)
  expect_equal(long$port_from, "a")
  expect_equal(long$port_to, "b")
  expect_equal(long$n_pings, 17)
})

test_that("nothing is chosen by length inside the method, and its arguments are checked", {
  p <- vs_pings(0:9 * 10, seq(-21.99, -21.39, length.out = 10))
  expect_error(rb_create_port_calls(p, vs_ports, method = "visits", min_dwell_s = 7200), "keeps every visit")
  expect_error(rb_create_port_calls(p, method = "visits"), "needs `ports`")
  expect_error(rb_create_port_calls(p, vs_ports, method = "visits", silence_steps = -1), "silence_steps")
  expect_error(rb_create_port_calls(p, vs_ports, method = "visits", presence = TRUE), "presence")
  expect_error(rb_create_port_calls(p, vs_ports, method = "visits", min_pings = 3), "for the methods other than")
})

test_that("a window keeps the visits that overlap it, and pieces over its edge merge into the whole", {
  p <- vs_pings(0:60 * 10, c(rep(-21.7, 10), rep(-21.99, 40), rep(-21.7, 11)))
  edge <- p$time[31]
  whole <- rb_create_port_calls(p, vs_ports, method = "visits", speed_kn = 10)
  one <- rb_create_port_calls(p[1:31, ], vs_ports, method = "visits", speed_kn = 10, window = c(p$time[1], edge))
  two <- rb_create_port_calls(p[30:61, ], vs_ports, method = "visits", speed_kn = 10, window = c(edge, p$time[61] + 1))
  m <- rb_merge_port_calls(dplyr::bind_rows(one, two))
  expect_equal(nrow(m), 1)
  expect_equal(m$T_in, whole$T_in)
  expect_equal(m$T_out, whole$T_out)
})

test_that("a lazy call leaves its result alone on the caller's connection", {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = TRUE))
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  p <- vs_pings(0:60 * 10, c(rep(-21.7, 10), rep(-21.99, 40), rep(-21.7, 11)))
  DBI::dbWriteTable(con, "p", as.data.frame(p))
  l <- rb_create_port_calls(dplyr::tbl(con, "p"), vs_ports, method = "visits", speed_kn = 10)
  expect_length(setdiff(DBI::dbListTables(con), "p"), 1)
  expect_equal(nrow(dplyr::collect(l)), 1)
})

test_that("the vessel and time columns can have other names", {
  p <- vs_pings(0:9 * 10, seq(-21.99, -21.39, length.out = 10))
  a <- rb_create_port_calls(p, vs_ports, method = "visits")
  b <- rb_create_port_calls(dplyr::rename(p, boat = vid, at = time, x = lon, y = lat), vs_ports, method = "visits",
                            vid = boat, time = at, lon = x, lat = y)
  expect_equal(names(b)[1], "boat")
  expect_equal(b$T_in, a$T_in)
})
