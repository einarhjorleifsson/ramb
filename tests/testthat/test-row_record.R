# rb_record(): the record and the landing of each ping, on an invented vessel whose answers are known by construction

ts <- function(x) {
  as.POSIXct(
    ifelse(is.na(x), NA, paste0("2024-06-", x)),
    tz = "UTC",
    format = ifelse(nchar(x) %in% 2, "%Y-%m-%d", "%Y-%m-%d %H:%M")
  )
}
# a voyage: a ping every ten minutes from `from` to `to`
sea <- function(from, to, voyage_id, port_to = 7, vid = 1) {
  data.frame(
    vid = vid,
    time = seq(ts(from), ts(to), by = 600),
    lon = -20,
    lat = 64,
    voyage_id = voyage_id,
    port_to = port_to
  )
}
log1 <- function(record_id, gear = "OTB", date = "01", ..., vid = 1) {
  data.frame(
    record_id = record_id,
    vid = vid,
    date = as.Date(ts(date)),
    gear = gear,
    ...
  )
}
span <- function(r, id) range(r$time[r$record_id %in% id])

test_that("each kind of gear is read by the times it logs, and the pings come back as they were", {
  p <- sea("01 06:00", "01 20:00", 1)
  p <- p[sample(nrow(p)), ]
  rownames(p) <- NULL
  p$mine <- seq_len(nrow(p))
  r <- rb_record(p, log1(1, t2 = ts("01 08:00"), t3 = ts("01 11:00")))
  expect_identical(r[names(p)], p)
  expect_equal(span(r, 1), ts(c("01 08:00", "01 10:50")))
  expect_setequal(r$phase, c("tow", NA))
  expect_setequal(r$record_basis, c("recorded", "none"))
  expect_false(any(c("landing_id", "n_landings") %in% names(r)))

  # a line: set and hauled, the soak nobody's
  l <- rb_record(
    p,
    log1(
      1,
      "LLS",
      t1 = ts("01 07:00"),
      t2 = ts("01 08:00"),
      t3 = ts("01 12:00"),
      t4 = ts("01 15:00")
    )
  )
  expect_equal(range(l$time[l$phase %in% "set"]), ts(c("01 07:00", "01 07:50")))
  expect_equal(
    range(l$time[l$phase %in% "haul"]),
    ts(c("01 12:00", "01 14:50"))
  )
  expect_true(all(l$record_basis %in% c("recorded", "none")))
  expect_true(all(
    l$n_records[l$time > ts("01 08:30") & l$time < ts("01 11:30")] == 0
  ))

  j <- rb_record(p, log1(1, "LHM", t1 = ts("01 07:00"), t4 = ts("01 15:00")))
  expect_setequal(j$phase, c("jig", NA))
})

test_that("a tow with only t1 and t4 is an operation, and is not called a tow", {
  p <- sea("01 06:00", "01 20:00", 1)
  r <- rb_record(p, log1(1, t1 = ts("01 08:00"), t4 = ts("01 11:00")))
  expect_equal(span(r, 1), ts(c("01 08:00", "01 10:50")))
  expect_setequal(r$phase, c("operation", NA))
  expect_setequal(r$record_basis, c("recorded", "none"))
  # a purse seine from its first time to its last, whichever they are
  s <- rb_record(p, log1(1, "PS", t2 = ts("01 08:00"), t3 = ts("01 11:00")))
  expect_identical(s$phase, r$phase)
  expect_warning(
    u <- rb_record(p, log1(1, "XYZ", t2 = ts("01 08:00"), t3 = ts("01 11:00"))),
    "first and the last"
  )
  expect_identical(u$phase, r$phase)
})

test_that("one end and a duration, or the usual length, make the other end", {
  p <- sea("01 00:00", "28 00:00", 1)
  one <- log1(
    1,
    date = "20",
    t2 = ts("20 08:00"),
    t3 = ts(NA),
    duration_m = 120
  )
  r <- rb_record(p, one)
  expect_equal(span(r, 1), ts(c("20 08:00", "20 09:50")))
  expect_true("derived" %in% r$record_basis)
  end <- rb_record(p, transform(one, t2 = ts(NA), t3 = ts("20 10:00")))
  expect_identical(
    end[c("record_id", "phase", "record_basis")],
    r[c("record_id", "phase", "record_basis")]
  )
  # no duration: the middle of 50 tows of three hours, and not a share of a voyage of four weeks
  many <- log1(
    2:51,
    date = "02",
    t2 = ts("02 00:00") + 14400 * 0:49,
    t3 = ts("02 03:00") + 14400 * 0:49,
    duration_m = NA
  )
  r <- rb_record(p, rbind(transform(one, duration_m = NA), many))
  expect_equal(span(r, 1), ts(c("20 08:00", "20 10:50")))
  expect_identical(unique(r$record_basis[r$record_id %in% 1]), "synthesised")
})

test_that("the usual length is the vessel's own with the gear, where it has ten records", {
  p <- rbind(
    sea("01 00:00", "28 00:00", 1),
    sea("01 00:00", "28 00:00", 1, vid = 2)
  )
  # vessel 1 tows for two hours, and with another trawl for five; the others, sixty tows in all, for three
  tow <- function(id, h, vid, gear, day = 86400 * 0.25 * (id %% 60)) {
    log1(
      id,
      gear,
      "02",
      t2 = ts("02 00:00") + day,
      t3 = ts("02 00:00") + day + 3600 * h,
      vid = vid
    )
  }
  known <- rbind(
    tow(101:110, 2, 1, "OTB"),
    tow(121:130, 5, 1, "OTT"),
    tow(200:259, 3, 3, "OTB")
  )
  ask <- function(vid, gear, known) {
    l <- log1(1, gear, "27", t2 = ts("27 08:00"), t3 = ts(NA), vid = vid)
    as.numeric(diff(span(rb_record(p, rbind(l, known)), 1)), units = "mins") +
      10
  }
  expect_equal(ask(1, "OTB", known), 120)
  expect_equal(ask(1, "OTT", known), 300)
  expect_equal(ask(2, "OTB", known), 180)
  # nine of its own are too few: every vessel's
  expect_equal(ask(1, "OTB", known[known$record_id != 101, ]), 180)
  # the same for a haul with one time
  haul <- function(id, h, vid) {
    t <- ts("02 00:00") + 21600 * (id %% 60)
    log1(id, "GNS", "02", t3 = t, t4 = t + 3600 * h, vid = vid)
  }
  l <- rbind(
    log1(1:2, "GNS", "27", t3 = ts(NA), t4 = ts("27 12:00"), vid = 1:2),
    haul(101:110, 1, 1),
    haul(200:259, 4, 3)
  )
  r <- rb_record(p, l)
  expect_equal(span(r, 1), ts(c("27 11:00", "27 11:50")))
  expect_equal(span(r, 2), ts(c("27 08:00", "27 11:50")))
  expect_identical(unique(r$record_basis[r$record_id %in% 1:2]), "synthesised")
})

test_that("a date alone takes its part of the voyage, and only what no other record takes", {
  p <- rbind(
    sea("01 06:00", "04 18:00", 1),
    sea("10 06:00", "10 09:00", 2),
    sea("10 12:00", "10 15:00", 3)
  )
  r <- rb_record(
    p,
    rbind(log1(1, date = "02"), log1(2, date = "03"), log1(3, date = "10"))
  )
  # two dates share the voyage at the midnight between them; two voyages in a day: the whole day
  expect_equal(span(r, 1), ts(c("01 06:00", "02 23:50")))
  expect_equal(span(r, 2), ts(c("03 00:00", "04 17:50")))
  expect_true(all(r$record_id[r$voyage_id > 1] == 3))
  expect_setequal(r$record_basis, c("reconstructed", "synthesised", "none"))
  # a tow with its times keeps them; two dates alike are two claims
  b <- rbind(
    log1(1, date = "02", t2 = ts(NA), t3 = ts(NA)),
    log1(9, date = "02", t2 = ts("02 10:00"), t3 = ts("02 12:00"))
  )
  r <- rb_record(p, b)
  expect_equal(sum(r$record_id %in% 9), 12)
  expect_true(all(r$n_records <= 1))
  r <- rb_record(p, rbind(log1(1, date = "02"), log1(2, date = "02")))
  expect_true(all(is.na(r$record_id)) && max(r$n_records) == 2)
})

test_that("`grain` says that a record covers more than one operation", {
  p <- rbind(sea("01 06:00", "04 18:00", 1), sea("10 06:00", "10 09:00", 2))
  day <- log1(
    1,
    date = "02",
    t2 = ts("02 08:00"),
    t3 = ts("02 20:00"),
    grain = "day"
  )
  r <- rb_record(p, day)
  expect_equal(span(r, 1), ts(c("02 08:00", "02 19:50")))
  expect_setequal(r$phase, c("day", NA))
  expect_setequal(r$record_basis, c("recorded", "none"))
  r <- rb_record(p, log1(1, date = "02", grain = "trip"))
  expect_true(
    all(r$record_id[r$voyage_id == 1] == 1) &&
      all(is.na(r$record_id[r$voyage_id == 2]))
  )
  expect_error(rb_record(p, transform(day, grain = "haul")), "grain")
})

test_that("a landing came from the voyages since the landing before", {
  p <- rbind(
    sea("01 06:00", "01 18:00", 1),
    sea("03 06:00", "03 18:00", 2, 9),
    sea("05 06:00", "05 18:00", 3),
    sea("06 06:00", "06 10:00", 4),
    sea("06 14:00", "06 20:00", 5),
    sea("08 06:00", "08 18:00", 6)
  )
  land <- function(id, d, port_id = 7) {
    data.frame(
      landing_id = id,
      vid = 1,
      date = as.Date(ts(d)),
      port_id = port_id
    )
  }
  got <- function(r) {
    unname(vapply(split(r, r$voyage_id), function(x) x$landing_id[1], 0))
  }
  L <- rbind(land(11, "01"), land(12, "05"), land(13, "06"))
  r <- rb_record(p, landings = L)
  expect_equal(got(r), c(11, 12, 12, 13, 13, NA))
  expect_setequal(r$landing_basis, c("track", "none"))
  expect_equal(unique(r$n_landings[r$voyage_id == 6]), 0)
  expect_false("record_id" %in% names(r))
  # the hour says which of the day's two stops it was; two landings of a day and port take a stop each
  h <- transform(L, date = ts(c("01 20:00", "05 20:00", "06 12:00")))
  expect_equal(got(rb_record(p, landings = h)), c(11, 12, 12, 13, NA, NA))
  expect_equal(
    got(rb_record(p, landings = rbind(L, land(14, "06")))),
    c(11, 12, 12, 13, 14, NA)
  )
  # two at one stop share its voyage
  r <- rb_record(p, landings = rbind(L, land(10, "01")))
  expect_true(
    all(is.na(r$landing_id[r$voyage_id == 1])) &&
      all(r$n_landings[r$voyage_id == 1] == 2)
  )
  # port 9 is abroad: what was caught before it may have been landed there
  expect_equal(
    got(rb_record(p, landings = L, abroad = 9)),
    c(11, NA, 12, 13, 13, NA)
  )
  expect_equal(
    got(rb_record(p, landings = rbind(land(21, "03", NA), L), abroad = 9)),
    c(11, 21, 12, 13, 13, NA)
  )
})

test_that("a voyage that ended too long before the landing did not bring its catch", {
  p <- rbind(
    sea("01 06:00", "01 18:00", 1),
    sea("02 06:00", "02 18:00", 2),
    sea("03 06:00", "03 18:00", 3),
    sea("10 06:00", "10 18:00", 4)
  )
  L <- data.frame(
    landing_id = 11:13,
    vid = 1,
    date = as.Date(ts(c("01", "06", "20"))),
    port_id = 7
  )
  dir <- withr::local_tempdir()
  got <- function(..., days) {
    if (!missing(days)) {
      L$max_days <- days
    }
    r <- rb_record(p, ..., landings = L, save_to = dir)
    unname(vapply(split(r, r$voyage_id), function(x) x$landing_id[1], 0L))
  }
  # each voyage is judged by its own end: four days before landing 12, three days, and ten before landing 13
  expect_equal(got(), c(11, NA, 12, NA))
  v <- as.data.frame(rb_read_parquet(file.path(dir, "landing_voyage.parquet")))
  expect_equal(v$landing_id, 11:13)
  expect_equal(v$reason, c(NA, NA, "late"))
  expect_equal(v$landing_basis, c("track", "track", "none"))
  # the days a landing is given are its own; an empty one is the usual
  expect_equal(got(days = c(NA, NA, 10)), c(11, NA, 12, 13))
  expect_equal(got(days = c(0L, 4L, 9L)), c(11, 12, 12, NA))
  expect_equal(got(days = Inf), c(11, 12, 12, 13))
  expect_equal(got(days = NA), c(11, NA, 12, NA))
  expect_error(got(days = -1), "max_days")
  # a landing that a record names is not judged by the days
  b <- log1(
    1,
    date = "10",
    t2 = ts("10 08:00"),
    t3 = ts("10 10:00"),
    landing_id = 13L
  )
  expect_equal(got(logbook = b), c(11, NA, 12, 13))
})

test_that("nets set on one voyage and hauled on the next go to the landing of the hauling", {
  p <- rbind(
    sea("01 06:00", "01 12:00", 1),
    sea("02 06:00", "02 12:00", 2),
    sea("03 06:00", "03 12:00", 3),
    sea("04 06:00", "04 12:00", 4)
  )
  b <- log1(
    1:2,
    "GNS",
    c("02", "03"),
    t1 = ts(c("02 08:00", "03 10:00")),
    t2 = ts(c("02 09:00", "03 11:00")),
    t3 = ts(c("03 07:00", "04 07:00")),
    t4 = ts(c("03 09:00", "04 09:00"))
  )
  L <- data.frame(
    landing_id = 20:22,
    vid = 1,
    date = as.Date(ts(c("01", "03", "04"))),
    port_id = 7
  )
  dir <- withr::local_tempdir()
  got <- function(...) {
    r <- rb_record(p, ..., save_to = dir)
    unname(vapply(
      split(r$landing_id, r$voyage_id),
      function(x) if (length(unique(x)) == 1) x[1] else -1L,
      0L
    ))
  }
  # without the logbook nothing says that the second voyage only set
  expect_equal(got(landings = L), c(20, 21, 21, 22))
  # whether the records name their landing or the track has to tell
  expect_equal(got(b, L), c(20, NA, 21, 22))
  expect_equal(got(transform(b, landing_id = 21:22), L), c(20, NA, 21, 22))
  expect_equal(got(transform(b, landing_id = 21:22)), c(NA, NA, 21, 22))
  # a landing with no other voyage says why it has none
  got(
    b,
    rbind(L, transform(L[1, ], landing_id = 23L, date = as.Date(ts("02"))))
  )
  v <- as.data.frame(rb_read_parquet(file.path(dir, "landing_voyage.parquet")))
  expect_equal(v$reason[v$landing_id == 23], "only_set")
  # nor does the landing of a haul that the track lacks go to the voyage of its setting
  r <- rb_record(p[p$voyage_id < 4, ], transform(b, landing_id = 21:22))
  expect_false(22 %in% r$landing_id)
})

test_that("the landing a record names comes before the track", {
  p <- rbind(
    sea("01 06:00", "01 18:00", 1),
    sea("03 06:00", "03 18:00", 2),
    sea("05 06:00", "05 18:00", 3)
  )
  L <- data.frame(
    landing_id = c(11, 12),
    vid = 1,
    date = as.Date(ts(c("01", "05"))),
    port_id = 7
  )
  b <- log1(
    1,
    date = "03",
    t2 = ts("03 08:00"),
    t3 = ts("03 10:00"),
    landing_id = 11
  )
  dir <- withr::local_tempdir()
  r <- rb_record(p, b, L, save_to = dir)
  expect_equal(
    tapply(r$landing_id, r$voyage_id, unique) |> as.vector(),
    c(11, 11, 12)
  )
  expect_equal(unique(r$landing_basis[r$voyage_id == 2]), "record")
  expect_equal(unique(rb_record(p, b)$landing_id[p$voyage_id == 2]), 11)
  # a landing that would have no voyage left shares the logged one
  b$landing_id <- 12
  r <- rb_record(
    p[p$voyage_id < 3, ],
    b,
    transform(L, date = as.Date(ts(c("01", "03"))), landing_id = c(11, 13))
  )
  expect_equal(unique(r$n_landings[r$voyage_id == 2]), c(2, 1))
  expect_true(all(r$landing_id[r$record_id %in% 1] == 12))
})

test_that("the files hold every record and landing, the unplaced with a reason", {
  p <- rbind(
    sea("01 06:00", "01 18:00", 1),
    sea("05 06:00", "05 18:00", 2),
    sea("01 06:00", "01 18:00", 1, vid = 2)
  )
  tow <- function(id, a, b, vid = 1) {
    log1(id, date = substr(a, 1, 2), t2 = ts(a), t3 = ts(b), vid = vid)
  }
  b <- rbind(
    tow(1, "01 08:00", "01 10:00"),
    tow(2, "03 08:00", "03 10:00"),
    tow(3, "20 08:00", "20 10:00"),
    tow(4, "01 08:00", "01 10:00", 99),
    tow(5, "01 08:00", "01 10:00", NA),
    tow(6, "05 08:01", "05 08:05")
  )
  L <- data.frame(
    landing_id = 1:4,
    vid = c(1, 1, 99, NA),
    date = as.Date(ts(c("01", "05", "01", "01"))),
    port_id = 7
  )
  dir <- withr::local_tempdir()
  r <- rb_record(p, b, L, save_to = dir)
  expect_identical(r, rb_record(p, b, L))
  f <- function(n) {
    as.data.frame(rb_read_parquet(file.path(dir, paste0(n, ".parquet"))))
  }
  expect_setequal(
    list.files(dir),
    paste0(
      c("record_window", "ping_record", "record_unplaced", "landing_voyage"),
      ".parquet"
    )
  )
  u <- f("record_unplaced")
  expect_setequal(c(u$record_id, unique(f("ping_record")$record_id)), 1:6)
  expect_equal(
    u$reason[order(u$record_id)],
    c("in_port", "outside_track", "no_track", "no_vessel", "no_ping")
  )
  v <- f("landing_voyage")
  expect_setequal(v$landing_id, 1:4)
  expect_equal(
    v$reason[order(v$landing_id)],
    c(NA, NA, "no_track", "no_vessel")
  )
  w <- f("record_window")
  expect_equal(sum(w$n_pings), nrow(f("ping_record")))
})

test_that("a flagged ping, and one in port, has no record", {
  p <- sea("01 06:00", "01 18:00", 1)
  p$ping_flag <- ifelse(seq_len(nrow(p)) == 20, "impossible", NA)
  p$voyage_id[1:3] <- NA
  r <- rb_record(p, log1(1, t2 = ts("01 06:00"), t3 = ts("01 11:00")))
  expect_true(all(is.na(r[
    20,
    c("record_id", "n_records", "phase", "record_basis")
  ])))
  expect_equal(r$n_records[1:4], c(0, 0, 0, 1))
})

test_that("a lazy table gives the same, with ids that are words, and what is wrong is said", {
  p <- rbind(sea("01 06:00", "01 18:00", 1), sea("05 06:00", "05 18:00", 2))
  b <- log1(
    c("a", "b"),
    date = c("01", "05"),
    t2 = ts(c("01 08:00", "05 08:00")),
    t3 = ts(c("01 10:00", "05 10:00"))
  )
  L <- data.frame(
    landing_id = c("x", "y"),
    vid = 1,
    date = as.Date(ts(c("01", "05")))
  )
  r <- rb_record(p, b, L)
  z <- as.data.frame(dplyr::collect(rb_record(
    as_lazy(p),
    as_lazy(b),
    as_lazy(L)
  )))
  expect_equal(z[order(z$time), ], r, ignore_attr = TRUE)
  expect_equal(unique(r$landing_id), c("x", "y"))
  expect_error(rb_record(p), "logbook")
  expect_error(rb_record(p, rbind(b, b)), "species")
  expect_error(rb_record(p, transform(b, record_id = NA)), "must not be empty")
  expect_error(rb_record(p, b["vid"]), "record_id")
  expect_error(rb_record(p, transform(b, t2 = "08:00")), "date or a time")
  expect_error(
    rb_record(p[c("vid", "time", "voyage_id")], landings = L),
    "port_to"
  )
  expect_error(rb_record(r, b), "already has")
  expect_error(rb_record(p["vid"], b), "time")
  # ports that are words
  w <- transform(p, port_to = "AA")
  expect_equal(rb_record(w, b, L)$landing_id, r$landing_id)
  expect_equal(
    rb_record(w, b, transform(L, port_id = "AA"), abroad = "BB")$landing_id,
    r$landing_id
  )
  # empty tables, and a column with nothing in it
  expect_equal(nrow(rb_record(p[0, ], b, L)), 0)
  expect_true(all(rb_record(p, b[0, ], L[0, ])$n_records == 0))
  e <- transform(b, t1 = NA, duration_m = NA, landing_id = NA, grain = NA)
  expect_equal(rb_record(p, e, transform(L, port_id = NA)), r)
})
