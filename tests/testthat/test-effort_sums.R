# rb_create_effort_days(), rb_create_effort_cells() and rb_create_effort_account(): what is summed from the pings' effort;
# data frame = lazy table.

t0 <- as.POSIXct("2024-03-01 00:00:00", tz = "UTC")
h <- function(x) t0 + 3600 * x
same_lazy <- function(f, x, ..., by = NULL) {
  a <- f(x, ..., by = by)
  b <- dplyr::collect(f(as_lazy(x), ..., by = by))
  if (length(by) > 0) {
    b <- b[do.call(order, unname(as.list(b[by]))), ]
  }
  expect_equal(as.data.frame(b), as.data.frame(a), ignore_attr = TRUE)
  a
}

voyages <- tibble::tibble(
  vid = c(1L, 1L, 1L, 2L, 2L, NA, 2L),
  voyage = 1:7,
  # 22-02; 10-20 the next day; exactly 24 hours, midnight to midnight; 25 hours; no end; no vessel; ends before it starts
  start = h(c(22, 34, 72, 6, 50, 0, 90)),
  end = h(c(26, 44, 96, 31, NA, 5, 80))
)

test_that("periods of 24 hours begun, and calendar dates touched", {
  p <- same_lazy(rb_create_effort_days, voyages, "periods", by = "vid")
  expect_equal(p$days, c(3, 2, 0))
  expect_equal(p$n_no_day, c(0L, 2L, 1L))
  expect_equal(p$days_basis, rep("periods", 3))
  # vessel 1: 1 and 2 March, 2 March again, 4 March (an end at midnight is not the next day)
  d <- same_lazy(rb_create_effort_days, voyages, "dates", by = "vid")
  expect_equal(d$days, c(3, 2, 0))
  v <- rb_create_effort_days(voyages, "dates", by = c("vid", "voyage"))
  expect_equal(v$days[v$voyage %in% 1:4], c(2, 1, 1, 2))
  expect_equal(sum(v$days), 6)
  one <- rb_create_effort_days(voyages, "dates", by = NULL)
  expect_equal(one$days, 5)
  expect_equal(one$n_no_day, 3L)
})

test_that("fishing days from pings, and a day shared among groups adds up", {
  p <- tibble::tibble(
    vid = c(1, 1, 1, 1, 1, 2),
    time = h(c(1, 2, 3, 4, 30, 1)),
    gear = c("a", "a", "a", "b", "b", "b"),
    hours = c(1, 1, 1, 1, 1, NA)
  )
  f <- function(x, ...) rb_create_effort_days(x, "dates", start = "time", end = NULL, ...)
  none <- same_lazy(f, p, by = "gear")
  expect_equal(none$days, c(1, 3))
  equal <- same_lazy(f, p, by = "gear", split = "equal")
  expect_equal(equal$days, c(0.5, 2.5))
  hrs <- same_lazy(f, p, by = "gear", split = "hours", hours = "hours")
  # a day with no hours is not lost
  expect_equal(hrs$days, c(0.75, 2.25))
  expect_equal(sum(hrs$days), f(p, by = NULL)$days)
  # hauls: the hours are the row's own on each date
  hauls <- tibble::tibble(vid = 1, start = h(c(18, 30)), end = h(c(30, 48)), gear = c("a", "b"))
  s <- same_lazy(rb_create_effort_days, hauls, "dates", by = "gear", split = "hours")
  expect_equal(s$days, c(1 + 6 / 24, 18 / 24))
})

test_that("the way of counting has to be named, and cannot be had from too little", {
  expect_error(rb_create_effort_days(voyages), "Say how")
  expect_error(rb_create_effort_days(voyages, "periods", end = NULL), "moment")
  expect_error(rb_create_effort_days(voyages, "periods", split = "equal"), "dates")
  expect_error(rb_create_effort_days(voyages, "dates", split = "hours", end = NULL), "hours")
  expect_error(rb_create_effort_days(voyages[-3], "dates"), "start")
})

test_that("cells: vessels counted once, few marked or emptied", {
  p <- tibble::tibble(
    vid = c(1, 2, 3, 3, 1, NA, NA),
    lon = c(1, 1, 1, 1, 2, 2, NA),
    hours = c(1, 2, 3, 4, 5, 6, NA),
    kg = 10
  )
  a <- same_lazy(rb_create_effort_cells, p, by = "lon", sum = c("hours", "kg"))
  expect_equal(a$n_vessels, c(3L, 1L, 0L))
  expect_equal(a$n_rows, c(4, 2, 1))
  expect_equal(a$hours, c(10, 11, NA))
  expect_equal(a$few_vessels, c(FALSE, TRUE, TRUE))
  e <- same_lazy(rb_create_effort_cells, p, by = "lon", sum = c("hours", "kg"), few = "empty")
  expect_equal(e$hours, c(10, NA, NA))
  expect_equal(e$kg, c(40, NA, NA))
  expect_equal(e$n_vessels, a$n_vessels)
  expect_false(any(rb_create_effort_cells(p[1:5, ], by = "lon", min_vessels = 1)$few_vessels))
  expect_error(rb_create_effort_cells(p, by = "lon", sum = "lon"), "twice")
  expect_error(rb_create_effort_cells(p, by = "lon", min_vessels = 0), "min_vessels")
  expect_error(rb_create_effort_cells(p, by = character(0)), "`by`")
})

test_that("the account closes: every ping in one place, the hours those of rb_add_effort()", {
  p <- tibble::tibble(
    vid = c(1, 1, 1, 1, 2, 2),
    time = h(c(0, 1, 5, 5.0001, 0, 1)),
    speed = 3,
    width = c(60, NA, 60, 60, NA, NA)
  )
  v <- tibble::tibble(vid = 1, kw = 100)
  e <- rb_add_effort(p, v, width = "width", min_interval_s = 5)
  a <- same_lazy(rb_create_effort_account, e)
  expect_equal(a$n_pings, 6)
  expect_equal(c(a$n_hours, a$n_edge, a$n_dropped), c(3, 2, 1))
  expect_equal(a$hours, 1 + 2 + 1)
  expect_equal(c(a$n_capped, a$hours_capped), c(1, 2))
  expect_equal(c(a$kw_hours, a$hours_no_kw), c(300, 1))
  expect_equal(a$hours_no_pressure, 3)
  expect_equal(a$pressure, sum(e$pressure, na.rm = TRUE))
  g <- same_lazy(rb_create_effort_account, e, by = "vid")
  expect_equal(sum(g$hours), a$hours)
  expect_equal(g$n_pings, g$n_hours + g$n_edge + g$n_dropped)
  # with no vessels and no width the hours are all without
  b <- rb_create_effort_account(rb_add_effort(p[c("vid", "time")]))
  expect_equal(c(b$hours_no_kw, b$hours_no_pressure), rep(b$hours, 2))
  expect_equal(c(b$kw_hours, b$pressure), c(NA_real_, NA_real_))
  expect_equal(rb_create_effort_account(rb_add_effort(p[c("vid", "time")])[c("vid", "hours", "interval_flag")]), b)
  expect_error(rb_create_effort_account(p), "rb_add_effort")
})
