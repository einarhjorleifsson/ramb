# rb_gear(): the gear of each ping, from its record, its voyage's records or its landings

day <- function(d) as.Date("2024-06-01") + d - 1
# a voyage a day, four pings each; `record_id` and `landing_id` as rb_record() leaves them
at_sea <- function(
  voyage_id,
  record_id = NA,
  n_records = as.integer(!is.na(record_id)),
  landing_id = NA,
  vid = 1,
  n_landings = as.integer(!is.na(landing_id))
) {
  data.frame(
    vid = vid,
    time = as.POSIXct(day(voyage_id), tz = "UTC") + 3600 * 8:11,
    voyage_id = voyage_id,
    record_id = record_id,
    n_records = n_records,
    landing_id = landing_id,
    n_landings = n_landings
  )
}
logged <- function(record_id, d, gear, vid = 1) {
  data.frame(record_id = record_id, vid = vid, date = day(d), gear = gear)
}
landed <- function(landing_id, d, gear, ..., vid = 1) {
  data.frame(
    landing_id = landing_id,
    vid = vid,
    date = day(d),
    gear = gear,
    ...
  )
}

test_that("the record comes first, then the voyage's records, then its landings", {
  p <- rbind(
    at_sea(1, c(NA, 11, 12, 13), landing_id = 501),
    at_sea(2, landing_id = 502),
    at_sea(3),
    at_sea(4, c(14, NA, NA, NA), landing_id = 504)
  )
  p <- p[sample(nrow(p)), ]
  p$mine <- seq_len(nrow(p))
  rownames(p) <- NULL
  b <- rbind(logged(11:13, 1, c("OTB", "OTT", "OTT")), logged(14, 4, NA))
  l <- landed(c(501, 502, 504), c(1, 2, 4), c("GNS", "LLS", "GNS"))
  dir <- withr::local_tempdir()
  r <- rb_gear(p, b, l, save_to = dir)
  expect_identical(r[names(p)], p)
  o <- r[order(r$time), ]
  # two trawls are one kind: the one on most records
  expect_equal(
    o$gear,
    c("OTT", "OTB", "OTT", "OTT", rep("LLS", 4), rep(NA, 4), rep("GNS", 4))
  )
  expect_equal(
    o$gear_basis,
    c(
      "voyage",
      rep("record", 3),
      rep("landing", 4),
      rep("none", 4),
      rep("landing", 4)
    )
  )
  v <- as.data.frame(rb_read_parquet(file.path(dir, "voyage_gear.parquet")))
  expect_equal(v$gear, c("OTT", "LLS", NA, "GNS"))
  expect_equal(v$n_records, c(3, 0, 0, 0))
  expect_equal(v$n_gears, c(2, 0, 0, 0))
  # the logbook alone, and the landings alone
  expect_equal(unique(rb_gear(p, b)$gear[p$voyage_id == 2]), NA_character_)
  expect_equal(unique(rb_gear(p, landings = l)$gear[p$voyage_id == 1]), "GNS")
})

test_that("records of different kinds leave the rest of the voyage without a gear, and not to its landing", {
  p <- at_sea(1, c(NA, 11, 12, NA), landing_id = 501)
  l <- landed(501, 1, "OTB")
  r <- rb_gear(p, logged(11:12, 1, c("OTB", "LLS")), l)
  expect_equal(r$gear, c(NA, "OTB", "LLS", NA))
  expect_equal(r$gear_basis, c("ambiguous", "record", "record", "ambiguous"))
  # the user's own codes: of one kind only where `gears` says so
  own <- logged(11:12, 1, c(5, 6))
  expect_no_warning(r <- rb_gear(p, own))
  expect_equal(r$gear_basis[1], "ambiguous")
  r <- rb_gear(p, own, gears = data.frame(gear = 5:6, gear_class = "trawl"))
  expect_equal(r$gear, c(5, 5, 6, 5))
})

test_that("a tie goes to the gear with more pings, then by name; landings to the weight", {
  b <- logged(11:12, 1, c("OTT", "OTB"))
  expect_equal(rb_gear(at_sea(1, c(NA, 11, 11, 12)), b)$gear[1], "OTT")
  expect_equal(rb_gear(at_sea(1, c(NA, 11, 12, NA)), b)$gear[1], "OTB")
  p <- at_sea(1, landing_id = NA, n_landings = 3)
  l <- landed(
    501:504,
    c(1, 1, 1, 9),
    c("GNS", "GNS", "LLS", "OTB"),
    kg = c(10, 10, 500, 9999)
  )
  expect_equal(unique(rb_gear(p, landings = l)$gear), "LLS")
  expect_equal(unique(rb_gear(p, landings = l[-5])$gear), "GNS")
})

test_that("a ping several records claim takes the gear they share", {
  p <- rbind(at_sea(1, NA, 2), at_sea(2, NA, 2))
  b <- rbind(
    logged(11:12, 1, "LHM"),
    logged(13:14, 2, c("LHM", "GNS")),
    logged(15, 1, "GNS", vid = 2),
    logged(16, 7, "GNS")
  )
  r <- rb_gear(p, b)
  expect_equal(r$gear, rep(c("LHM", NA), each = 4))
  expect_equal(r$gear_basis, rep(c("voyage", "ambiguous"), each = 4))
})

test_that("a gear the pings came with is kept, and flagged and port pings get none", {
  p <- at_sea(1, c(NA, 11, NA, NA))
  p$gear <- c("PS", NA, NA, NA)
  p$ping_flag <- c(NA, NA, "impossible", NA)
  p$voyage_id[4] <- NA
  b <- logged(11, 1, "OTB")
  r <- rb_gear(p, b)
  expect_equal(r$gear, c("PS", "OTB", NA, NA))
  expect_equal(r$gear_basis, c("given", "record", NA, "none"))
  p$gear <- NA
  expect_equal(rb_gear(p, b)$gear, c("OTB", "OTB", NA, NA))
  p$gear <- 3
  expect_error(rb_gear(p, b), "same codes")
})

test_that("a lazy table gives the same, empty tables pass, and what is wrong is said", {
  p <- rbind(
    at_sea(1, c(NA, 11, NA, NA), landing_id = 501),
    at_sea(2, landing_id = 502)
  )
  b <- logged(11, 1, "OTB")
  l <- landed(501:502, 1:2, "GNS")
  r <- rb_gear(p, b, l)
  z <- as.data.frame(dplyr::collect(rb_gear(
    as_lazy(p),
    as_lazy(b),
    as_lazy(l)
  )))
  expect_equal(z[order(z$time), ], r, ignore_attr = TRUE)
  expect_equal(rb_gear(p, transform(b, gear = NA), l)$gear, rep("GNS", 8))
  expect_true(all(is.na(rb_gear(p, transform(b, gear = NA))$gear)))
  expect_true(all(rb_gear(p, b[0, ], l[0, ])$gear_basis == "none"))
  expect_equal(nrow(rb_gear(p[0, ], b, l)), 0)
  expect_error(rb_gear(p), "logbook")
  expect_error(rb_gear(r, b), "already has")
  expect_error(rb_gear(p[c("vid", "time", "voyage_id")], b), "rb_record")
  expect_error(rb_gear(p, rbind(b, b)), "one row")
  expect_error(rb_gear(p, landings = l[c("landing_id", "vid", "date")]), "gear")
})

test_that("the rows go in one string, from the voyage to the effort", {
  t0 <- as.POSIXct("2024-06-01", tz = "UTC")
  set.seed(1)
  kn <- rep(c(9, 4.5, 3, 1.2, 9), c(60, 10, 120, 12, 60)) *
    exp(stats::rnorm(262, 0, 0.08))
  p <- data.frame(
    vid = 1,
    time = t0 + 60 * seq_along(kn),
    lon = -20 + cumsum(kn) / 60 / 26,
    lat = 64,
    speed = kn,
    voyage_id = 1,
    port_to = 7
  )
  land <- data.frame(
    landing_id = 501,
    vid = 1,
    date = as.Date("2024-06-01"),
    port_id = 7,
    gear = "OTB"
  )
  book <- data.frame(
    record_id = 11,
    vid = 1,
    date = as.Date("2024-06-01"),
    gear = "OTB",
    t2 = t0 + 60 * 70,
    t3 = t0 + 60 * 190
  )
  a <- p |>
    rb_record(landings = land) |>
    rb_gear(landings = land) |>
    rb_activity() |>
    rb_effort()
  b <- p |>
    rb_record(book, land) |>
    rb_gear(book, land) |>
    rb_activity() |>
    rb_effort()
  expect_equal(nrow(a), nrow(p))
  expect_setequal(a$gear_basis, "landing")
  expect_setequal(b$gear_basis, c("record", "voyage"))
  expect_equal(sum(a$hours[a$fishing]), 2, tolerance = 0.1)
  # with the log the tow is its two hours; without it the track gives nearly the same
  expect_setequal(b$activity_basis, c("record", "voyage"))
  expect_true(all(b$fishing[b$phase %in% "tow"]))
  expect_gt(mean(a$activity == b$activity), 0.95)
})
