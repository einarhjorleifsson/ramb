test_that("robust method encodes interior points", {
  expect_identical(rb_encode_ices_rectangle(-10.5, 62.5), "54D9")
  expect_identical(rb_encode_ices_rectangle(100, 10), NA_character_)
  expect_identical(
    rb_encode_ices_rectangle(c(-10.5, 15.2, 100), c(62.5, 54.9, 10)),
    c("54D9", "38G5", NA_character_)
  )
})

test_that("robust method handles 10-degree boundaries", {
  # floor-binning puts -10 in cell [-10, -9), midpoint -9.5, band E
  expect_identical(rb_encode_ices_rectangle(-10, 62.5), "54E0")
  expect_identical(
    rb_encode_ices_rectangle(-10, 62.5, snap_to_midpoint = FALSE),
    "54E0"
  )
  expect_identical(
    rb_encode_ices_rectangle(-20, 62.5, snap_to_midpoint = FALSE),
    "54D0"
  )
})

test_that("a missing coordinate gives NA in its place", {
  lon <- c(-21.5, NA, -20.5, -21, NaN, 100, -19.5)
  lat <- c(64.75, NA, 65.25, NA, 64.25, 10, NaN)
  expected <- c("58C8", NA, "59C9", NA, NA, NA, NA)
  expect_identical(rb_encode_ices_rectangle(lon, lat), expected)
  expect_identical(
    rb_encode_ices_rectangle(lon, lat, snap_to_midpoint = FALSE),
    expected
  )
  # the same as one position at a time
  expect_identical(
    rb_encode_ices_rectangle(lon, lat),
    vapply(
      seq_along(lon),
      function(i) rb_encode_ices_rectangle(lon[i], lat[i]),
      character(1)
    )
  )
  expect_identical(
    rb_encode_ices_rectangle(c(NA_real_, NA_real_), c(NA_real_, NA_real_)),
    c(NA_character_, NA_character_)
  )
  expect_identical(
    rb_encode_ices_rectangle(numeric(0), numeric(0)),
    character(0)
  )
})

test_that("vmstools method reproduces the legacy algorithm", {
  expect_identical(
    rb_encode_ices_rectangle(-10.5, 62.5, method = "vmstools"),
    "54D9"
  )
  # legacy band boundaries are inconsistent: right-inclusive A-D,
  # right-exclusive E-H, so the methods diverge on 10-degree longitudes
  expect_identical(
    rb_encode_ices_rectangle(-10, 62.5, method = "vmstools"),
    "54D9"
  )
  expect_identical(
    rb_encode_ices_rectangle(-20, 62.5, method = "vmstools"),
    "54C9"
  )
  # vmstools writes a missing coordinate as the string "NANANA"
  expect_identical(
    rb_encode_ices_rectangle(c(-21.5, NA), c(64.75, NA), method = "vmstools"),
    c("58C8", "NANANA")
  )
})

test_that("input validation", {
  expect_snapshot(
    rb_encode_ices_rectangle(1:3, 1:2),
    error = TRUE
  )
  expect_snapshot(
    rb_encode_ices_rectangle("a", 1),
    error = TRUE
  )
})
