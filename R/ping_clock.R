# ping_clock.R — step 0's clocks in one call: every stream of a vessel's track put on the reference stream's clock.
#
# The maintainer, 2026-12-25: "make the clock one function in ramb". The rules are the four steps' own (clock.R); what
# this function holds is which of them, in which order, and that it takes no set value of its own. The order is
# fishycode's, as its flow ran it from plan 059 on (curate/checks/ais_feed_clock.R, curate/ais_ping_tag.R).

#' Put the streams of a track on one clock
#'
#' Step 0 of the fishing-activity flow in one call, before [rb_flag_ping()]. A vessel's track is often merged from
#' several streams: a national AIS network, a commercial one, satellites, a VMS unit. Each stamps its pings by a clock
#' of its own, and a speed, a jump or a port call read across two of them is wrong by what the clocks differ. This
#' function measures how far each stream's clock is from the reference's and moves each ping's time by it. No row is
#' dropped, and the time as it was delivered stays beside the new one.
#'
#' Each ping gets the first lag that applies:
#'
#' 1. **copy**: the ping repeats a report that a reference stream also holds, at the same place while the vessel
#'    moves. Its lag is the time between the two ([rb_add_ping_own_lag()]). Needs the recorded `speed`.
#' 2. **receipt**: the ping carries the time it was received, and its unit's clock is read from the gap between the
#'    two ([rb_add_ping_own_lag()]). Only where `receipt` is given, and only for the pings that have one.
#' 3. **measured**: the lag of the ping's stream for that vessel and `period`, read from where the stream puts the
#'    vessel along its track against where the reference puts it ([rb_create_ping_lags()]), where the two differ.
#' 4. **none**: the reference itself, a stream found on time, or a vessel with one stream. Not moved.
#' 5. **unmeasured**: every other ping. Not moved, and told apart by its basis.
#'
#' How a stream's lag is measured follows from what the data hold. With a recorded `speed` it is read against the
#' reference's pings one by one (`"interpolate"`); with none, each ping is laid on the reference's track
#' (`"track"`). A stream with a `receipt` is measured on its pings stamped by the unit (a receipt other than the
#' time), by `"track"`, a unit counting from 10 pairs; and the usual lag of such a stream, which the receipt rule
#' starts from, is the median of its vessels' lags in the year, of those within three minutes.
#'
#' The reference is a convention: the stream the others are moved to, best the densest regular one or one stamped at
#' its receipt. The result is one clock, not true UTC.
#'
#' The function has no set value of its own. Each step runs with its defaults, which its help page gives and tests; to
#' move one, run the steps themselves, in the order above.
#'
#' A lag can carry a ping into another day, month or year: partition what comes out, and join anything by period, on
#' the new `time` ([rb_add_ping_time()]).
#'
#' @param x A data frame or a lazy DuckDB table with `vid`, `time`, `lon`, `lat` and the stream column, a row for
#'   each ping of each stream; the recorded `speed` (knots) where there is one.
#' @param reference The reference stream, a value of the stream column. Where several streams hold the reports that
#'   others repeat (the streams of one monitoring centre), name them all, the clock first: lags are measured against
#'   the first, and a copy may be of a report in any of them.
#' @param stream The stream column ([rb_add_ping_stream()] makes one where the data name none).
#' @param streams The streams to judge. Default `NULL`: all of them. A ping of another stream is not moved, and its
#'   basis is `"unmeasured"`: for rows on the track that are not positions of the vessel, such as port messages.
#' @param receipt The column of the time each ping was received, for the streams that have one. Default `NULL`: none.
#'   Every ping with a receipt is judged by it, so leave it empty on the pings of other streams.
#' @param unit With `receipt`: the column naming the unit whose clock stamps the ping (a transponder, a mobile id).
#'   Default `NULL`: each vessel's stream.
#' @param period The unit a stream's lag is measured over: `"day"`, `"week"`, `"month"`, `"quarter"` or `"year"`.
#' @param vid,time,lon,lat,speed The columns, if named otherwise. `speed` may be missing from `x`.
#'
#' @return `x` with the time column on the reference's clock, `time_delivered` (the time as it came), `lag_s` (the
#'   lag taken off, seconds; `NA` where unmeasured) and `lag_basis` (`"copy"`, `"receipt"`, `"measured"`, `"none"` or
#'   `"unmeasured"`). The same type, the same rows.
#' @family ping clocks
#' @export
#'
#' @examples
#' # one vessel heard by two streams; the clock of "b" runs 30 seconds late
#' t0 <- as.POSIXct("2024-03-01", tz = "UTC")
#' east <- function(s) -20 + 10 * 1852 / 3600 * s / (111195 * cos(64 * pi / 180))
#' ta <- seq(0, by = 60, length.out = 120)
#' tb <- seq(5, max(ta), by = 37)
#' d <- rbind(
#'   data.frame(vid = 1, time = t0 + ta, lon = east(ta), lat = 64, speed = 10, stream = "a"),
#'   data.frame(vid = 1, time = t0 + tb, lon = east(tb - 30), lat = 64, speed = 10, stream = "b")
#' )
#' h <- rb_add_ping_clock(d, reference = "a")
#' unique(h[, c("stream", "lag_s", "lag_basis")])
rb_add_ping_clock <- function(
  x,
  reference,
  stream = stream,
  streams = NULL,
  receipt = NULL,
  unit = NULL,
  period = "month",
  vid = vid,
  time = time,
  lon = lon,
  lat = lat,
  speed = speed
) {
  receipt_quo <- rlang::enquo(receipt)
  unit_quo <- rlang::enquo(unit)
  has_receipt <- !rlang::quo_is_null(receipt_quo)
  nm <- c(
    vid = rlang::as_name(rlang::enquo(vid)),
    time = rlang::as_name(rlang::enquo(time)),
    lon = rlang::as_name(rlang::enquo(lon)),
    lat = rlang::as_name(rlang::enquo(lat)),
    stream = rlang::as_name(rlang::enquo(stream))
  )
  sp <- rlang::as_name(rlang::enquo(speed))
  rc <- if (has_receipt) rlang::as_name(receipt_quo)
  .rb_check_input(
    x,
    "rb_add_ping_clock",
    cols = nm,
    also = if (has_receipt) c(receipt = rc) else character(0),
    types = c(time = "time", lon = "numeric", lat = "numeric"),
    fresh = TRUE
  )
  if (
    missing(reference) ||
      !is.character(reference) ||
      length(reference) == 0 ||
      anyNA(reference)
  ) {
    rlang::abort(c(
      "`reference` must name the reference stream.",
      i = "It is the stream whose clock the others are moved to, a value of the stream column."
    ))
  }
  if (!is.null(streams) && (!is.character(streams) || anyNA(streams))) {
    rlang::abort("`streams` must name streams, or be NULL for all of them.")
  }
  .rb_clock_check_period(period)
  if (is.null(period)) {
    rlang::abort(c(
      "`period` must not be NULL here.",
      i = "For one period, run the steps themselves: `rb_create_ping_lags()`, then `rb_add_ping_time()`."
    ))
  }
  has_speed <- sp %in% colnames(x)
  lazy <- inherits(x, "tbl_lazy")
  col <- lapply(c(nm, speed = sp), as.name)
  ref <- reference[1]

  have <- dplyr::pull(dplyr::distinct(x, .data[[nm[["stream"]]]]), 1)
  have <- as.character(have[!is.na(have)])
  if (!ref %in% have) {
    rlang::abort(c(
      sprintf("The reference stream \"%s\" is not in `x`.", ref),
      i = sprintf(
        "The streams of `x`: %s.",
        paste0("\"", sort(have), "\"", collapse = ", ")
      )
    ))
  }
  judged <- if (is.null(streams)) have else intersect(streams, have)
  copied <- setdiff(judged, reference)

  # the pings a lag can be read from: a vessel, a place, a judged stream; only the columns that are read
  m <- dplyr::filter(
    x,
    !is.na(.data[[nm[["vid"]]]]),
    !is.na(.data[[nm[["lon"]]]]),
    !is.na(.data[[nm[["lat"]]]]),
    .data[[nm[["stream"]]]] %in% !!union(ref, judged)
  )
  m <- dplyr::select(
    m,
    dplyr::all_of(unname(c(nm, if (has_speed) sp, rc)))
  )
  if (lazy) {
    # read three times below: once written, not three times derived; dropped when this call ends
    con <- dbplyr::remote_con(x)
    .rb_scope()
    m <- dplyr::tbl(con, .rb_temp_table(con, .rb_sql(m)))
  }
  lags_of <- function(d, method, ...) {
    out <- rlang::inject(rb_create_ping_lags(
      d,
      reference = ref,
      method = method,
      stream = !!col$stream,
      period = period,
      vid = !!col$vid,
      time = !!col$time,
      lon = !!col$lon,
      lat = !!col$lat,
      speed = !!col$speed,
      ...
    ))
    out <- as.data.frame(dplyr::collect(out))
    if (inherits(out, "sf")) sf::st_drop_geometry(out) else out
  }

  # 1 each stream's lag, by vessel and period
  lags <- lags_of(m, if (has_speed) "interpolate" else "track")

  # 2 a stream with a receipt: its lag from the pings its units stamped, and from those its usual lag by year
  with_receipt <- character(0)
  usual <- NULL
  if (has_receipt) {
    with_receipt <- dplyr::pull(
      dplyr::distinct(
        dplyr::filter(m, !is.na(.data[[rc]])),
        .data[[nm[["stream"]]]]
      ),
      1
    )
    with_receipt <- setdiff(as.character(with_receipt), ref)
  }
  if (length(with_receipt)) {
    own <- dplyr::filter(
      m,
      .data[[nm[["stream"]]]] == !!ref |
        (.data[[nm[["stream"]]]] %in%
          !!with_receipt &
          !is.na(.data[[rc]]) &
          .data[[rc]] != .data[[nm[["time"]]]])
    )
    own <- dplyr::select(own, dplyr::all_of(unname(nm)))
    trk <- lags_of(own, "track", min_pairs = 10)
    trk <- trk[trk[[nm[["stream"]]]] %in% with_receipt, , drop = FALSE]
    lags <- rbind(
      lags[!lags[[nm[["stream"]]]] %in% with_receipt, , drop = FALSE],
      trk
    )
    ok <- trk[
      trk$outcome %in%
        c("aligned", "offset") &
        !is.na(trk$lag_s) &
        abs(trk$lag_s) <= 180,
      ,
      drop = FALSE
    ]
    usual <- stats::aggregate(
      ok["lag_s"],
      list(
        stream = ok[[nm[["stream"]]]],
        period = as.Date(paste0(format(ok$period, "%Y"), "-01-01"))
      ),
      stats::median
    )
    names(usual)[1] <- nm[["stream"]]
  }

  # 3 a ping's own lag: a copy of a reference report, the receipt
  methods <- c(
    if (has_speed && length(copied)) "copy",
    if (length(with_receipt)) "receipt"
  )
  if (length(methods)) {
    x <- rlang::inject(rb_add_ping_own_lag(
      x,
      reference = reference,
      method = methods,
      # read by the copy alone; with no stream to judge as a copy there is no copy step
      streams = if (length(copied)) copied,
      stream = !!col$stream,
      vid = !!col$vid,
      time = !!col$time,
      lon = !!col$lon,
      lat = !!col$lat,
      speed = !!col$speed,
      !!!(if (length(with_receipt)) {
        list(receipt = receipt_quo, unit = unit_quo, lag_usual = usual)
      })
    ))
  }

  # 4 the time moved by the first lag that applies
  x <- rlang::inject(rb_add_ping_time(
    x,
    lags = lags,
    stream = !!col$stream,
    period = period,
    vid = !!col$vid,
    time = !!col$time
  ))
  dplyr::select(x, -dplyr::any_of(c("lag_own_s", "lag_own_basis")))
}
