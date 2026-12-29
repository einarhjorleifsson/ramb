# The old names of arguments (R/renamed.R): each warns once per session and gives the same result.

pings <- dansk |>
  dplyr::filter(vessel_id %in% unique(dansk$vessel_id)[1:2]) |>
  dplyr::transmute(
    vid = as.integer(factor(vessel_id)),
    time = time_stamp,
    lon,
    lat
  ) |>
  dplyr::slice_head(n = 20000, by = vid)
ports <- sf::st_transform(dansk_harbours, 4326) |>
  dplyr::mutate(port_id = as.character(SI_HARB))

test_that("the port calls' minimum in hours, as argument and as column, warns once and gives the same calls", {
  .rb_reset_renamed()
  new <- rb_create_port_calls(pings, ports, min_dwell_s = 2 * 3600, speed_kn = NULL)
  expect_warning(
    old <- rb_create_port_calls(pings, ports, min_dwell_h = 2, speed_kn = NULL),
    "min_dwell_s"
  )
  expect_identical(old, new)
  expect_equal(attr(new, "min_dwell_s"), 7200)
  expect_no_warning(rb_create_port_calls(pings, ports, min_dwell_h = 2, speed_kn = NULL))
  ms <- data.frame(port_id = unique(new$port_id), min_dwell_s = 24 * 3600)
  new <- rb_create_port_calls(pings, ports, min_dwell_s = 7200, min_dwell = ms, speed_kn = NULL)
  expect_lt(nrow(new), nrow(old))
  ms_h <- data.frame(port_id = ms$port_id, min_dwell_h = 24)
  expect_warning(
    old <- rb_create_port_calls(pings, ports, min_dwell_s = 7200, min_dwell = ms_h, speed_kn = NULL),
    "min_dwell_s"
  )
  expect_identical(old, new)
  .rb_reset_renamed()
})
