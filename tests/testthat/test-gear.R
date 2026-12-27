# rb_extract_metier(): a part of a metier code, and a missing value where the code does not have it.

test_that("each part of a code, and NA where there is none", {
  x <- c("OTB_DEF_>=120_0_0", "GNS_DEF", "OTB", "", NA)
  expect_equal(rb_extract_metier(x, "gear"), c("OTB", "GNS", "OTB", NA, NA))
  expect_equal(rb_extract_metier(x, "target"), c("DEF", "DEF", NA, NA, NA))
  expect_equal(rb_extract_metier(x, "metier5"), c("OTB_DEF", "GNS_DEF", NA, NA, NA))
  expect_equal(rb_extract_metier(character(0), "metier5"), character(0))
  expect_equal(rb_extract_metier(factor("OTB_DEF"), "target"), "DEF")
})
