# Two character vectors as one time (R/time.R), which rb_check_trip_crosses_year() uses, and its check of the year.
test_that(".rb_timestamp joins dates and times, and sets impossible dates to NA with a warning", {
  expect_warning(
    expect_warning(
      a <- .rb_timestamp(c("14/09/2025", "29/02/2023"), c("15:30:00", "12:00:00")),
      "29/02"
    ),
    "could not be converted"
  )
  expect_equal(a[1], as.POSIXct("2025-09-14 15:30:00", tz = "GMT"))
  expect_true(is.na(a[2]))
  b <- .rb_timestamp("14/09/2025", "15:30:00", tz = "UTC")
  expect_equal(attr(b, "tzone"), "UTC")
})

test_that("rb_check_trip_crosses_year warns of a trip over the turn of the year, and only then", {
  e <- data.frame(
    FT_DDAT = c("31/12/2024", "01/01/2025"),
    FT_DTIME = c("23:59:00", "10:00:00"),
    FT_LDAT = c("01/01/2025", "01/01/2025"),
    FT_LTIME = c("00:30:00", "12:00:00")
  )
  expect_warning(out <- rb_check_trip_crosses_year(e), "cross the year")
  expect_equal(nrow(out), 2)
  expect_no_warning(rb_check_trip_crosses_year(e[2, ]))
})
