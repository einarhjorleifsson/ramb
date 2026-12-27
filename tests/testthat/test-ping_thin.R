# rb_thin_ping(): every nth ping of each vessel in time, or a share at random, on data frames and lazy tables.

thin_pings <- function() {
  t0 <- as.POSIXct("2024-01-01", tz = "UTC")
  tibble::tibble(
    id = 1:25,
    vid = rep(c("a", "b"), c(15, 10)),
    time = t0 + 60 * c(0:14, 0:9)
  )
}

test_that("every keeps the first ping of each vessel and each nth after it, in time", {
  p <- thin_pings()
  s <- p[withr::with_seed(1, sample(nrow(p))), ]
  kept <- c(1L, 6L, 11L, 16L, 21L)
  out <- rb_thin_ping(s, every = 5)
  expect_setequal(out$id, kept)
  # the rows in the order they came in, the class and the columns as given
  expect_identical(out$id, s$id[s$id %in% kept])
  expect_identical(class(out), class(s))
  expect_named(out, names(s))
  # a lazy table keeps the same pings, stays lazy, and no working column is left
  lz <- rb_thin_ping(as_lazy(s), every = 5)
  expect_s3_class(lz, "tbl_lazy")
  expect_setequal(dplyr::pull(lz, id), kept)
  expect_named(dplyr::collect(lz), names(s))
  # every ping is every first ping
  expect_identical(rb_thin_ping(s, every = 1), s)
  expect_equal(nrow(dplyr::collect(rb_thin_ping(as_lazy(s), every = 1))), 25)
  # a plain data frame's automatic row names are made anew
  expect_identical(
    rownames(rb_thin_ping(as.data.frame(p), every = 5)),
    as.character(1:5)
  )
  # the user's own column names
  q <- dplyr::rename(s, boat = vid, t = time)
  expect_setequal(rb_thin_ping(q, every = 5, vid = boat, time = t)$id, kept)
  expect_setequal(
    dplyr::pull(rb_thin_ping(as_lazy(q), every = 5, vid = boat, time = t), id),
    kept
  )
})

test_that("a ping with no time is numbered after the vessel's timed pings, not dropped", {
  p <- thin_pings()
  p$time[p$id == 3L] <- NA
  # vessel a: its timed pings are ids 1, 2, 4, ..., 15, then id 3; every seventh is the 1st, 8th and 15th
  kept <- c(1L, 9L, 3L, 16L, 23L)
  expect_setequal(rb_thin_ping(p, every = 7)$id, kept)
  expect_setequal(dplyr::pull(rb_thin_ping(as_lazy(p), every = 7), id), kept)
  # a vessel with no id is a vessel of its own
  p <- thin_pings()
  p$vid[p$vid == "b"] <- NA
  expect_setequal(rb_thin_ping(p, every = 5)$id, c(1L, 6L, 11L, 16L, 21L))
  expect_setequal(
    dplyr::pull(rb_thin_ping(as_lazy(p), every = 5), id),
    c(1L, 6L, 11L, 16L, 21L)
  )
})

test_that("share keeps about that share, anew at each call, R's random stream unmoved", {
  n <- 20000L
  p <- tibble::tibble(
    id = seq_len(n),
    vid = rep(1:4, each = n / 4),
    time = as.POSIXct("2024-01-01", tz = "UTC") + seq_len(n)
  )
  withr::local_seed(42)
  before <- .Random.seed
  a <- rb_thin_ping(p, share = 0.25)
  b <- rb_thin_ping(p, share = 0.25)
  expect_identical(.Random.seed, before)
  # a standard deviation is 0.003 on all pings and 0.006 on a vessel's
  expect_lt(abs(nrow(a) / n - 0.25), 0.02)
  expect_true(all(abs(table(a$vid) / (n / 4) - 0.25) < 0.04))
  expect_false(identical(a$id, b$id))
  expect_false(is.unsorted(a$id))
  expect_identical(class(a), class(p))
  lz <- rb_thin_ping(as_lazy(p), share = 0.25)
  expect_s3_class(lz, "tbl_lazy")
  expect_lt(abs(nrow(dplyr::collect(lz)) / n - 0.25), 0.02)
  # a share of 1 keeps every ping; no column but the table's own is read
  expect_identical(rb_thin_ping(p, share = 1), p)
  expect_s3_class(rb_thin_ping(p[, "id"], share = 0.5), "tbl_df")
  expect_equal(nrow(rb_thin_ping(p[0, ], share = 0.5)), 0)
})

test_that("one of every and share, each within its bounds, and the columns every reads", {
  p <- thin_pings()
  expect_error(rb_thin_ping(p), "one of")
  expect_error(rb_thin_ping(p, every = 2, share = 0.5), "one of")
  expect_error(rb_thin_ping(p, every = 2, pace_s = 60), "one of")
  expect_error(rb_thin_ping(p, pace_s = 0), "`pace_s`")
  expect_error(rb_thin_ping(p, pace_s = Inf), "`pace_s`")
  expect_error(rb_thin_ping(p, every = 0), "`every`")
  expect_error(rb_thin_ping(p, every = 2.5), "`every`")
  expect_error(rb_thin_ping(p, every = "2"), "`every`")
  expect_error(rb_thin_ping(p, share = 0), "`share`")
  expect_error(rb_thin_ping(p, share = 1.5), "`share`")
  expect_error(rb_thin_ping(p[, c("id", "vid")], every = 2), "time")
  expect_error(rb_thin_ping(as_lazy(p[, c("id", "time")]), every = 2), "vid")
  expect_error(rb_thin_ping(1:3, share = 0.5), "data frame")
})

test_that("a pace: the first ping that comes so long after the last one kept, as a loop over the pings keeps it", {
  t0 <- as.POSIXct("2024-03-01", tz = "UTC")
  loop <- function(vid, t, pace) {
    keep <- logical(length(t))
    for (v in unique(vid)) {
      last <- -Inf
      for (i in which(vid == v)) {
        if (t[i] - last >= pace) {
          keep[i] <- TRUE
          last <- t[i]
        }
      }
    }
    keep
  }
  d <- withr::with_seed(1, {
    gaps <- sample(c(1, 7, 30, 59, 60, 61, 200, 3000), 3000, TRUE, prob = c(4, 4, 4, 2, 2, 2, 1, 1))
    tibble::tibble(id = 1:3000, vid = rep(1:3, each = 1000), s = stats::ave(gaps, rep(1:3, each = 1000), FUN = cumsum))
  })
  d$time <- t0 + d$s
  for (pace in c(60, 600)) {
    want <- d$id[loop(d$vid, d$s, pace)]
    s <- withr::with_seed(2, d[sample(nrow(d)), ])
    out <- rb_thin_ping(s, pace_s = pace)
    expect_identical(out, s[s$id %in% want, ])
    lz <- rb_thin_ping(as_lazy(s), pace_s = pace)
    expect_s3_class(lz, "tbl_lazy")
    expect_setequal(dplyr::pull(lz, id), want)
  }
  # of pings at one time the first row; none with no time; a vessel with no id is thinned as one
  q <- tibble::tibble(id = 1:6, vid = c(1, 1, 1, NA, NA, NA), time = t0 + c(0, 0, NA, 0, 30, 60))
  expect_equal(rb_thin_ping(q, pace_s = 60)$id, c(1L, 4L, 6L))
  expect_equal(nrow(dplyr::collect(rb_thin_ping(as_lazy(q), pace_s = 60))), 3)
  expect_equal(nrow(rb_thin_ping(q[0, ], pace_s = 60)), 0)
})
