# rb_vessel(): whose device sent the ping? On made-up tracks where each device's vessel is known.

utc <- function(x) as.POSIXct(x, tz = "UTC")
box <- function(x, y = 64, r = 0.02) {
  sf::st_polygon(list(cbind(x + r * c(-1, 1, 1, -1, -1), y + r * c(-1, -1, 1, 1, -1))))
}
vessel_ports <- function() {
  sf::st_sf(port_id = c("A", "B"), geometry = sf::st_sfc(box(-20), box(-19), crs = 4326))
}
# A device's pings for `days` days from `from`: a day trip from `port` every second day, a ping every two hours. `off` is
# the hour it sails on its day and the longitude it works at, so that two vessels are at sea in different places.
trips <- function(unit, days = 60, off = 0, feed = "ais", from = "2024-01-01", late = 0, port = "A") {
  h <- seq(0, 24 * days - 1, by = 2)
  at_sea <- (h %/% 24) %% 2 == off %% 2 & (h %% 24) >= 4 & (h %% 24) <= 18
  data.frame(
    unit = unit,
    time = utc(from) + 3600 * h + late,
    lon = c(A = -20, B = -19)[[port]] - ifelse(at_sea, 0.05 + 0.01 * (h %% 24) + 0.1 * off, 0),
    lat = 64,
    feed = feed
  )
}
# the vessel lands in `port` on the evenings of its trips
lands <- function(vid, days = 60, off = 0, from = "2024-01-01", port = "A") {
  d <- which((seq_len(days) - 1) %% 2 == off %% 2) - 1
  data.frame(vid = vid, date = as.Date(from) + d, port_id = port)
}
as_lazy <- function(d) {
  con <- duckdbfs::cached_connection()
  nm <- paste0("t_", paste(sample(letters, 12), collapse = ""))
  DBI::dbWriteTable(con, nm, as.data.frame(d), temporary = TRUE)
  dplyr::tbl(con, nm)
}
# the order in which the sources are asked, as rb_vessel() works it out
sources <- function(d, labels) {
  con <- duckdbfs::cached_connection()
  .rb_scope()
  q <- sprintf("SELECT unit, NULL AS vid, feed, time FROM (%s)", .rb_sql(.rb_as_lazy(d, con)))
  dev <- .rb_temp_table(
    con,
    sprintf("SELECT row_number() OVER (ORDER BY unit) AS device, unit, NULL AS own, count(*) AS n, 0 AS n_given FROM (%s) GROUP BY unit", q)
  )
  lab <- .rb_temp_table(con, sprintf("SELECT device FROM %s WHERE unit IN (%s)", dev, paste(labels$unit, collapse = ", ")))
  .rb_vessel_sources(q, dev, lab, NULL, con, rlang::caller_env())
}
named <- function(x) {
  x <- unique(as.data.frame(x)[c("unit", "vid", "vid_basis")])
  x <- x[order(x$unit, x$vid), ]
  rownames(x) <- NULL
  x
}

test_that("a label is checked by the landings, and stands where nobody can say", {
  d <- rbind(trips(1, off = 0), trips(2, off = 1), trips(3, off = 1), trips(4))
  labels <- data.frame(unit = 1:3, vid = c(11, 12, 13))
  # 12 lands on its days, 13 on the days device 3 was at sea and elsewhere, and 11 never lands
  landings <- rbind(lands(12, off = 1), data.frame(vid = 13, date = as.Date("2024-01-01") + 0:59, port_id = "B"))
  out <- rb_vessel(d, labels, landings, vessel_ports())
  expect_equal(nrow(out), nrow(d))
  expect_equal(out$time, d$time)
  got <- named(out)
  expect_equal(got$vid[1:3], c(11, 12, 13))
  expect_equal(got$vid_basis[1:3], c("unchecked", "label", "doubted"))
})

test_that("the landings name the vessel of a device with no label, and never set a label aside", {
  d <- rbind(trips(1), trips(2, off = 1, port = "B"))
  landings <- rbind(lands(11), lands(12, off = 1, port = "B"))
  P <- vessel_ports()
  expect_equal(named(rb_vessel(d, landings = landings, ports = P))$vid, c(11, 12))
  expect_equal(unique(rb_vessel(d, landings = landings, ports = P)$vid_basis), "witness")
  # a tug that lands nothing and moves as vessel 11 does: its label stands
  tug <- rb_vessel(d, labels = data.frame(unit = 1, vid = 90), landings, P)
  expect_equal(named(tug)$vid, c(90, 12))
  expect_equal(named(tug)$vid_basis, c("unchecked", "witness"))
  # nine days are too few to name anybody
  few <- rb_vessel(trips(1, days = 18), landings = lands(11, days = 18), ports = P)
  expect_equal(unique(few$vid_basis), "none")
  expect_true(all(is.na(few$vid)))
})

test_that("a device heard beside another feed's gets its vessel, against its own label too", {
  d <- rbind(
    trips(251000001, off = 0),
    trips(251000002, off = 1),
    trips(7, off = 0, feed = "vms", late = 20),
    trips(8, off = 1, feed = "vms", late = 20)
  )
  # 7 has no label; 8 was labelled for a vessel that has left it
  labels <- data.frame(unit = c(251000001, 251000002, 8), vid = c(11, 12, 55))
  out <- rb_vessel(d, labels)
  got <- named(out)
  expect_equal(got$vid[match(c(7, 8, 251000001, 251000002), got$unit)], c(11, 12, 11, 12))
  expect_equal(got$vid_basis[match(c(7, 8), got$unit)], c("witness", "witness"))
  # the user may trust the other feed's labels more
  other <- named(rb_vessel(d, labels, priority = "vms"))
  expect_equal(other$vid[other$unit == 8], 55)
  expect_error(rb_vessel(d, labels, priority = "sat"), "does not have: \"sat\"")
  expect_error(rb_vessel(d, labels, priority = c("vms", "vms")), "each once")
})

test_that("two feeds with the same numbers are one source, and three feeds are asked up and back", {
  d <- rbind(
    trips(251000001, off = 0, feed = "ais1"),
    trips(251000001, off = 0, feed = "ais2", late = 5),
    trips(251000002, off = 0, feed = "ais2", late = 9),
    trips(7, off = 0, feed = "vms", late = 20),
    trips(1e6, off = 0, feed = "log", late = 30)
  )
  labels <- data.frame(unit = 251000001, vid = 11)
  got <- named(rb_vessel(d[d$unit != 251000002, ], labels))
  expect_equal(got$vid, c(11, 11, 11))
  src <- sources(d, labels)
  expect_equal(src$rank[src$feed == "ais1"], src$rank[src$feed == "ais2"])
  expect_equal(src$rank[src$feed == "ais1"], 1L)
  expect_setequal(src$rank, 1:3)
})

test_that("labels hold from their day, with or without a date, and a device can pass on", {
  d <- trips(1, days = 90)
  labels <- data.frame(unit = 1, vid = c(11, 12), date = as.Date(c(NA, "2024-02-20")))
  out <- rb_vessel(d, labels)
  expect_equal(unique(out$vid[as.Date(out$time) < as.Date("2024-02-20")]), 11)
  expect_equal(unique(out$vid[as.Date(out$time) >= as.Date("2024-02-20")]), 12)
  expect_equal(unique(rb_vessel(d, labels[1, c("unit", "vid")])$vid), 11)
  # numbers in one table and text in the other
  expect_equal(unique(rb_vessel(d, data.frame(unit = "1", vid = 11))$vid), 11)
  expect_warning(rb_vessel(d, data.frame(unit = "TFAB", vid = 11)), "No row of `labels`")
})

test_that("a vessel you gave is kept, and speaks for the device's other pings", {
  d <- trips(1)
  d$vid <- NA_integer_
  d$vid[1:10] <- 5L
  out <- rb_vessel(d)
  expect_equal(names(out), c(names(d), "vid_basis"))
  expect_true(all(out$vid == 5L))
  expect_type(out$vid, "integer")
  expect_equal(out$vid_basis, rep(c("given", "unchecked"), c(10, nrow(d) - 10)))
  # a feed whose vessels are known and whose pings name no device names the other feed's
  known <- trips(NA, feed = "ais")
  known$vid <- 5L
  other <- trips(7, feed = "vms", late = 20)
  other$vid <- NA_integer_
  dir <- withr::local_tempdir()
  got <- rb_vessel(rbind(known, other), save_to = dir)
  expect_true(all(got$vid == 5L))
  expect_equal(unique(got$vid_basis[got$feed == "vms"]), "witness")
  key <- as.data.frame(dplyr::collect(rb_read_parquet(file.path(dir, "vessel_key.parquet"))))
  expect_equal(key$unit, 7)
  expect_equal(key$witness, "beside")
  # with no device at all there is nothing to find
  known$unit <- NULL
  expect_equal(unique(rb_vessel(known)$vid_basis), "given")
})

test_that("a lazy table, a data frame and an sf object give one answer, and nothing is left behind", {
  d <- rbind(trips(1), trips(2, off = 1, port = "B"), trips(7, feed = "vms", late = 20))
  d$i <- seq_len(nrow(d))
  labels <- data.frame(unit = 2, vid = 12L)
  landings <- rbind(lands(11L), lands(12L, off = 1, port = "B"))
  P <- vessel_ports()
  a <- rb_vessel(d, labels, landings, P)
  b <- as.data.frame(dplyr::collect(rb_vessel(as_lazy(d), as_lazy(labels), as_lazy(landings), P)))
  b <- b[order(b$i), ]
  rownames(b) <- NULL
  expect_equal(b, as.data.frame(a))
  s <- rb_vessel(sf::st_as_sf(d, coords = c("lon", "lat"), crs = 4326, remove = FALSE), labels, landings, P)
  expect_s3_class(s, "sf")
  expect_equal(s$vid, a$vid)
})

test_that("a flagged ping and a ping with no time are left alone", {
  d <- trips(1)
  d$ping_flag <- NA_character_
  d$ping_flag[3] <- "impossible"
  d$time[5] <- NA
  out <- rb_vessel(d, data.frame(unit = 1, vid = 11))
  expect_equal(nrow(out), nrow(d))
  expect_true(is.na(out$vid[3]) && is.na(out$vid_basis[3]))
  expect_true(is.na(out$vid[5]))
  expect_equal(unique(out$vid[-c(3, 5)]), 11)
})

test_that("rb_vessel() says what is missing", {
  d <- trips(1)
  expect_error(rb_vessel(d[names(d) != "unit"]), "`unit`")
  expect_error(rb_vessel(d), "Give `labels`, `landings` or both")
  expect_error(rb_vessel(d, landings = lands(1)), "need `ports`")
  expect_error(rb_vessel(d, labels = data.frame(unit = 1)), "vid")
  expect_error(rb_vessel(d, landings = data.frame(vid = 1, date = as.Date("2024-01-01")), ports = vessel_ports()), "port_id")
  labels <- data.frame(unit = 1, vid = 11)
  expect_error(rb_vessel(rb_vessel(d, labels), labels), "already has")
})
