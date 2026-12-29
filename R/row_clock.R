# row_clock.R — the clock row of the flow diagram: when was the ping sent?

#' When was it? Every feed on one clock
#'
#' A row of the fishing-activity flow. A vessel is often heard by several feeds, and each stamps its pings by a clock of
#' its own. `rb_clock()` puts them all on the clock of one, the `reference`. It is the only row that changes a column
#' you brought: `time`. The time as it came stays in `time_delivered`.
#'
#' `lag_basis` says how each ping was judged, the first of these that applies:
#'
#' * `"copy"`: the reference holds the same report, and the lag is the time between the two;
#' * `"receipt"`: the ping carries the time it was received, and its sender's clock is read from that;
#' * `"measured"`: the usual lag of the feed for that vessel and month, read from where the two put the vessel;
#' * `"none"`: no lag: the reference itself, a feed found on time, or a vessel heard by one feed only;
#' * `"unmeasured"`: the lag could not be told. The ping is not moved.
#'
#' With one feed there is nothing to compare, and the times are left as they are. The method is
#' [rb_add_ping_clock()]'s, with its defaults.
#'
#' @param pings A data frame or a lazy DuckDB table with `vid`, `time`, `lon` and `lat`. Where several feeds hear the
#'   vessels, `feed` names each ping's. If there are any: `speed` (as told, knots), `receipt` (the time the ping was
#'   received) and `unit` (the device that sent it).
#' @param reference The feed whose clock the others are put on, a value of `feed`. Where several feeds hold the same
#'   reports, name them all, the clock first. Not needed for one feed.
#' @param save_to A folder. The table behind the row is written there as `ping_lag.parquet`: a row for each vessel,
#'   feed, month and `lag_basis`, with the number of pings and their lag in seconds (the median, the least and the
#'   most). The default writes nothing.
#'
#' @return `pings`, the same rows in the same order, with `time` on the reference's clock and `time_delivered`, `lag_s`
#'   (seconds taken off; `NA` where unmeasured) and `lag_basis` added.
#' @family rows of the flow
#' @seealso [rb_flag()], the next row.
#' @export
#' @examples
#' # one vessel heard by two feeds; the clock of "sat" runs 30 seconds late
#' t0 <- as.POSIXct("2024-03-01", tz = "UTC")
#' east <- function(s) -20 + 10 * 1852 / 3600 * s / (111195 * cos(64 * pi / 180))
#' a <- seq(0, by = 60, length.out = 120)
#' b <- seq(5, max(a), by = 37)
#' pings <- rbind(
#'   data.frame(vid = 1, time = t0 + a, lon = east(a), lat = 64, speed = 10, feed = "ais"),
#'   data.frame(vid = 1, time = t0 + b, lon = east(b - 30), lat = 64, speed = 10, feed = "sat")
#' )
#' out <- rb_clock(pings, reference = "ais")
#' unique(out[c("feed", "lag_s", "lag_basis")])
rb_clock <- function(pings, reference = NULL, save_to = NULL) {
  proto <- .rb_check_input(
    pings,
    "rb_clock",
    types = c(time = "time", lon = "numeric", lat = "numeric"),
    fresh = TRUE
  )
  .rb_save_dir(save_to)
  have <- names(proto)
  feeds <- if ("feed" %in% have) {
    f <- as.character(dplyr::pull(dplyr::distinct(pings, .data$feed), 1))
    sort(f[!is.na(f)])
  }
  if (is.null(reference) && length(feeds) > 1) {
    rlang::abort(c(
      "`reference` is needed: the feed whose clock the others are put on.",
      i = sprintf(
        "The feeds of `pings`: %s.",
        paste0("\"", feeds, "\"", collapse = ", ")
      )
    ))
  }
  if (length(feeds) == 0) {
    if (!is.null(reference)) {
      rlang::abort(
        "`pings` names no feed, so it can have no `reference`: put the feed of each ping in `feed`."
      )
    }
    # one feed, unnamed: nothing to compare with
    out <- dplyr::mutate(
      pings,
      time_delivered = .data$time,
      lag_s = 0,
      lag_basis = "none"
    )
  } else {
    out <- rlang::inject(rb_add_ping_clock(
      pings,
      reference = if (is.null(reference)) feeds else reference,
      stream = feed,
      receipt = !!(if ("receipt" %in% have) as.name("receipt")),
      unit = !!(if (all(c("receipt", "unit") %in% have)) as.name("unit"))
    ))
  }
  if (!is.null(save_to)) {
    con <- .rb_con_for(out)
    .rb_scope()
    d <- .rb_as_lazy(
      if (inherits(out, "tbl_lazy")) out else .rb_with_rid(out),
      con
    )
    .rb_save(
      dplyr::tbl(
        con,
        dplyr::sql(sprintf(
          "SELECT vid, %s AS feed, date_trunc('month', time) AS month, lag_basis, count(*) AS n_pings,
                  median(lag_s) AS lag_s, min(lag_s) AS lag_min_s, max(lag_s) AS lag_max_s
           FROM (%s) WHERE vid IS NOT NULL GROUP BY ALL",
          if ("feed" %in% have) "feed" else "NULL::VARCHAR",
          .rb_sql(d)
        ))
      ),
      save_to,
      "ping_lag",
      con,
      order = c("vid", "feed", "month", "lag_basis")
    )
  }
  out
}
