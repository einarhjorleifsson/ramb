# rb_catch(): which part of the catch is the ping's? The kilograms on the pings and those listed as unplaced are what went
# in, whatever the user chooses.

at <- function(h) as.POSIXct("2024-06-01", tz = "UTC") + 3600 * h
day <- function(h) as.Date(at(h))
# two voyages of vessel 1, on two days, and one of vessel 2; a ping an hour
sea <- function() {
  d <- rbind(
    data.frame(vid = 1L, time = at(0:7), voyage_id = 1L, fishing = c(FALSE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE)),
    data.frame(vid = 1L, time = at(24:29), voyage_id = 2L, fishing = c(FALSE, TRUE, TRUE, FALSE, TRUE, FALSE)),
    data.frame(vid = 2L, time = at(0:4), voyage_id = 1L, fishing = FALSE)
  )
  d$port_to <- 7L
  d$hours <- rep(1, nrow(d))
  d$hours[3] <- 2
  d$i <- seq_len(nrow(d))
  d
}
book <- function() {
  data.frame(
    record_id = c(11L, 12L, 13L, 21L, 31L),
    vid = c(1L, 1L, 1L, 2L, 9L),
    date = day(c(0, 0, 24, 0, 0)),
    gear = "OTB",
    # 11 and 12 on the first voyage, 13 in the second where nobody fishes, 21 on vessel 2, 31 on one with no track
    t2 = at(c(1, 5, 27, 1, 1)),
    t3 = at(c(4, 7, 28, 3, 3))
  )
}
told <- function() {
  data.frame(
    record_id = c(11L, 11L, 12L, 13L, 21L, 31L, 99L),
    species = c("cod", "haddock", "cod", "cod", "cod", "cod", "cod"),
    kg = c(300, 100, 50, 30, 20, 10, 5)
  )
}
quiet <- function(x) suppressMessages(x)
file_of <- function(dir, name) as.data.frame(dplyr::collect(rb_read_parquet(file.path(dir, paste0(name, ".parquet")))))

test_that("a record's catch follows the hours of its chosen pings, and what has no ping is listed", {
  d <- sea()
  dir <- withr::local_tempdir()
  expect_message(
    out <- rb_catch(d, over = fishing, logged = told(), no_ping = "voyage", logbook = book(), save_to = dir),
    "35 of the 515 kg logged found no ping"
  )
  expect_equal(out[names(d)], d)
  # record 11: hours 1, 2, 1; record 12: 1, 1; record 13 has none of its own and goes to its voyage's three
  expect_equal(out$logged_kg[1:8], c(0, 100, 200, 100, 0, 25, 25, 0))
  expect_equal(out$logged_basis[1:8], c("none", rep("record", 3), "none", "record", "record", "none"))
  expect_equal(out$logged_kg[9:14], c(0, 10, 10, 0, 10, 0))
  expect_equal(unique(out$logged_basis[c(10, 11, 13)]), "voyage")
  left <- file_of(dir, "catch_unplaced_logged")
  expect_equal(left$reason[match(c(21, 31, 99), left$record_id)], c("none_chosen", "no_track", "no_record"))
  expect_equal(sum(out$logged_kg) + sum(left$kg), sum(told()$kg))
  by <- file_of(dir, "ping_catch_logged")
  expect_equal(sum(by$kg), sum(out$logged_kg))
  expect_equal(sum(by$kg[by$species == "haddock"]), 100)
})

test_that("the user chooses the pings, by any condition", {
  d <- sea()
  all <- quiet(rb_catch(d, over = !is.na(voyage_id), logged = told(), no_ping = "voyage", logbook = book()))
  expect_equal(sum(all$logged_kg), 500)
  own <- quiet(rb_catch(d, over = hours > 1 & fishing, logged = told()[1:2, ], no_ping = "voyage", logbook = book()))
  expect_equal(own$logged_kg[3], 400)
  d$mine <- d$time == at(1)
  d$mine[5:nrow(d)] <- NA
  expect_equal(quiet(rb_catch(d, over = mine, logged = told()[1:2, ], no_ping = "voyage", logbook = book()))$logged_kg[2], 400)
  expect_error(rb_catch(d, logged = told(), no_ping = "voyage", logbook = book()), "Say in `over`")
  expect_error(rb_catch(d, over = hours, logged = told(), no_ping = "voyage", logbook = book()), "must be a condition")
})

test_that("the user chooses the logged catch or the landed, and each has a column of its own", {
  d <- sea()
  land <- data.frame(landing_id = c(501L, 502L), vid = 1L, date = day(c(0, 24)), port_id = 7L)
  kg <- data.frame(landing_id = c(501L, 502L, 777L), kg = c(600, 60, 1))
  expect_error(rb_catch(d, over = fishing), "one of them")
  expect_error(rb_catch(d, over = fishing, logged = told(), landed = kg, no_ping = "voyage", logbook = book(), landings = land), "one of them")
  expect_error(rb_catch(d, over = fishing, logged = told(), no_ping = "voyage"), "needs the `logbook`")
  expect_error(rb_catch(d, over = fishing, landed = kg), "needs the `landings`")
  both <- quiet(rb_catch(d, over = fishing, logged = told(), no_ping = "voyage", logbook = book())) |>
    rb_catch(over = fishing, landed = kg, landings = land) |>
    quiet()
  # the first voyage has six hours of fishing, the second three
  expect_equal(both$landed_kg[1:8], c(0, 100, 200, 100, 0, 100, 100, 0))
  expect_equal(both$landed_kg[9:14], c(0, 20, 20, 0, 20, 0))
  expect_equal(unique(both$landed_basis[both$landed_kg > 0]), "landing")
  expect_equal(both$logged_kg[2], 100)
  expect_error(quiet(rb_catch(both, over = fishing, landed = kg, landings = land)), "already has")
})

test_that("records that share their pings, and landings that share a voyage, each give all of theirs", {
  d <- sea()
  # two records with a date alone, on one voyage: no ping can name one of them
  days <- data.frame(record_id = 1:2, vid = 1L, date = day(0), gear = "OTB")
  out <- rb_catch(d, over = fishing, logged = data.frame(record_id = 1:2, kg = c(60, 600)), no_ping = "voyage", logbook = days)
  expect_equal(sum(out$logged_kg), 660)
  expect_equal(out$logged_kg[2:4], c(110, 220, 110))
  land <- data.frame(landing_id = 1:2, vid = 1L, date = day(0), port_id = 7L)
  out <- rb_catch(d, over = fishing, landed = data.frame(landing_id = 1:2, kg = c(60, 600)), landings = land)
  expect_equal(sum(out$landed_kg), 660)
  # a record that names its landing gives its pings to that one alone, and the rest of the voyage goes to both
  b <- book()[1:2, ]
  b$landing_id <- c(1L, NA)
  out <- rb_catch(d, over = fishing, landed = data.frame(landing_id = 1L, kg = 100), landings = land, logbook = b)
  expect_equal(sum(out$landed_kg), 100)
  expect_true(all(out$landed_kg[2:4] > 0))
})

test_that("a lazy table and a data frame give one answer; flagged pings and pings in port take no part", {
  d <- sea()
  d$ping_flag <- NA_character_
  d$ping_flag[3] <- "impossible"
  d$voyage_id[4] <- NA
  a <- quiet(rb_catch(d, over = fishing, logged = told(), no_ping = "voyage", logbook = book()))
  expect_true(is.na(a$logged_kg[3]) && is.na(a$logged_basis[3]))
  expect_equal(a$logged_kg[c(2, 4)], c(400, 0))
  con <- duckdbfs::cached_connection()
  DBI::dbWriteTable(con, "rb_catch_test", d, temporary = TRUE, overwrite = TRUE)
  b <- as.data.frame(dplyr::collect(quiet(
    rb_catch(dplyr::tbl(con, "rb_catch_test"), over = fishing, logged = told(), no_ping = "voyage", logbook = book())
  )))
  b <- b[order(b$i), ]
  rownames(b) <- NULL
  expect_equal(b, a)
})

test_that("pings with no hours share evenly, a copy of a ping adds no fish, and a bad weight is told", {
  d <- sea()
  d$hours <- NA_real_
  one <- told()[1:2, ]
  expect_equal(rb_catch(d, over = fishing, logged = one, no_ping = "voyage", logbook = book())$logged_kg[2:4], rep(400 / 3, 3))
  d <- sea()
  d <- rbind(d, d[2, ])
  expect_equal(sum(rb_catch(d, over = fishing, logged = one, no_ping = "voyage", logbook = book())$logged_kg), 400)
  one$kg[2] <- NA
  expect_warning(rb_catch(d, over = fishing, logged = one, no_ping = "voyage", logbook = book()), "have no `kg`")
  one$kg[2] <- -1
  expect_error(rb_catch(d, over = fishing, logged = one, no_ping = "voyage", logbook = book()), "0 or more")
  one$record_id[1] <- NA
  expect_error(rb_catch(d, over = fishing, logged = one, no_ping = "voyage", logbook = book()), "must not be empty")
})

test_that("the user says what becomes of a record with none of the chosen pings", {
  d <- sea()
  dir <- withr::local_tempdir()
  expect_error(rb_catch(d, over = fishing, logged = told(), logbook = book()), "Say in `no_ping`")
  expect_error(rb_catch(d, over = fishing, logged = told(), no_ping = "day", logbook = book()), "Say in `no_ping`")
  land <- data.frame(landing_id = 1L, vid = 1L, date = day(0), port_id = 7L)
  kg <- data.frame(landing_id = 1L, kg = 60)
  expect_error(rb_catch(d, over = fishing, landed = kg, no_ping = "voyage", landings = land), "is for the `logged`")
  out <- quiet(rb_catch(d, over = fishing, logged = told(), no_ping = "unplaced", logbook = book(), save_to = dir))
  # record 13 stays off its voyage's pings, the others are as before
  expect_equal(sum(out$logged_kg[9:14]), 0)
  expect_equal(out$logged_kg[2:4], c(100, 200, 100))
  expect_false("voyage" %in% out$logged_basis)
  left <- file_of(dir, "catch_unplaced_logged")
  expect_equal(left$reason[left$record_id == 13], "none_chosen")
  expect_equal(sum(out$logged_kg) + sum(left$kg), sum(told()$kg))
})
