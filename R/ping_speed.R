# ping_speed.R — step 0: a speed derived from the positions, within each stream, after the flags.
#
# fishycode plan 062 step 4b (asks 1 and 2, answered 2026-11-04). Until then fishycode derived the speed of its feeds
# that carry none in its union, before any flag, and 28,758 kept pings of 2017 had a bad position as a neighbour (its
# step 1 test (i)). One SQL query serves both routes, so a data frame and a lazy table give the same numbers.

# The distance of a leg on the WGS84 ellipsoid's local radii at the leg's mean latitude: the meridional radius for
# the north-south part, the prime vertical's parallel for the east-west part. Within 0.1 % of the geodesic for the
# legs a speed spans (tests/testthat/test-ping_speed.R ties it to rb_calc_distance(method = "geodesic")), and
# expressible in SQL, which Karney's algorithm is not. fishycode's union used it from its plan 059 step 8.
# `lon0`, `lat0`, `lon1`, `lat1` are SQL expressions.
.rb_ellipsoid_m_sql <- function(
  lon0 = "lon0",
  lat0 = "lat0",
  lon1 = "lon1",
  lat1 = "lat1"
) {
  .rb_fill(
    "sqrt(pow(6335439.327 / pow(1 - 0.00669437999 * pow(sin(radians(({lat0} + {lat1}) / 2)), 2), 1.5) * radians({lat1} - {lat0}), 2) + pow(6378137.0 / sqrt(1 - 0.00669437999 * pow(sin(radians(({lat0} + {lat1}) / 2)), 2)) * cos(radians(({lat0} + {lat1}) / 2)) * radians((({lon1} - {lon0} + 540) % 360) - 180), 2))"
  )
}

#' Add a speed derived from the positions, within each stream
#'
#' Step 0 of the fishing-activity flow, after the flags. Each usable ping gets the speed from the ping before it to the
#' ping after it in its stream: the distance over the time between them (a central difference), with that time beside
#' it. The first and last ping of a stream take the one leg they have. A recorded speed is not touched: this is the
#' speed of a feed that carries none, or one to hold against it.
#'
#' The distance between the ping before and the ping after is measured in one of two ways (`method`): `"net"`, straight
#' from the one to the other, or `"path"`, along the track, through the ping itself. On a straight course they are the
#' same. Where the vessel turns, the straight line is too short and its speed too low. Against the speed another source
#' told of the same vessel within 15 seconds (489,282 pings of Iceland's fleet in 2014 and 2018, most of them 5 to 15
#' minutes between the ping before and the ping after), the mean error of `"path"` is 0.44 knots and of `"net"` 0.48,
#' and at 5 to 8 knots told, 0.75 and 0.89; both read low, by 0.16 and 0.23 knots. Under half a knot, where the distance
#' is the positions' noise, `"net"` is the closer (0.27 against 0.30). So it is at a ping every 10 seconds
#' (`rb_read_example("dansk")`: 0.25 against 0.28).
#'
#' A speed is derived within one stream, never across two whose clocks may differ ([rb_add_ping_stream()]): a lag of
#' a few seconds between two feeds reads as distance. It is derived after the flags, from the pings that are left:
#'
#' * a ping flagged as a bad position (any `ping_flag` but `"duplicate"`) gets no speed, and is no ping's
#'   neighbour;
#' * a copy of a report (`"duplicate"`) is a report of its own stream: it gets no speed, but stays a neighbour in
#'   its stream. Dropped, a copy would double the time its neighbours' speeds span (fishycode plan 062, step 1);
#' * a ping with no vessel, time or position gets no speed.
#'
#' The distance is the WGS84 ellipsoid's, on its local radii at the leg's mean latitude, within 0.1 % of the
#' geodesic (Karney, [rb_calc_distance()]) for the legs a speed spans, and the same in a data frame and a lazy table.
#' Two pings of one stream at the same time and place count as one.
#'
#' With `speed`, the column of the speed over ground the source told, each ping also gets the best speed there is,
#' `ping_speed`, and where it came from, `ping_speed_basis`: `"recorded"`, the speed told; else `"derived"`, the one
#' above; else `"none"`. A speed is not told where it is missing, below 0, or 102.3 knots or more (AIS's "not
#' available"), and where the stream told 0 on every ping of the vessel's day (UTC): a unit that sends no speed often
#' sends a 0. A 0 among other speeds of the day stands: the vessel lay still. On a day a vessel truly lay still
#' throughout, the derived speed is near 0 as well, so nothing is lost. (Iceland's STK told 0 all day on 18,330
#' vessel-days of 2007-2010 on which the vessel went more than 5 km; fishycode decision 409.)
#'
#' @param x A data frame or a lazy DuckDB table with `vid`, `time`, `lon` and `lat`, and `ping_flag` if the pings
#'   have been flagged.
#' @param stream The column naming each ping's stream, or `NULL` (default): one stream per vessel.
#' @param vid,time,lon,lat The columns, if named otherwise.
#' @param speed The column of the recorded speed over ground, knots. Default `NULL`: the derived speed alone.
#' @param method How the distance is measured (see Details): `"net"` (default), straight from the ping before to the
#'   ping after; `"path"`, along the track through the ping itself, the closer to a recorded speed.
#'
#' @return `x` with `speed_derived` (knots), `speed_derived_span_s` (the seconds from the ping before to the ping
#'   after) and `speed_derived_basis` (`"derived"`, or `"none"` where the ping gets no speed), and with `speed` also
#'   `ping_speed` and `ping_speed_basis`: the same type, the same rows.
#' @family flag pings
#' @export
#'
#' @examples
#' t0 <- as.POSIXct("2024-01-01", tz = "UTC")
#' d <- data.frame(
#'   vid = 1,
#'   time = t0 + 60 * 0:4,
#'   lon = -20 + c(0, 0.002, 0.5, 0.006, 0.008),
#'   lat = 64,
#'   ping_flag = c(NA, NA, "forward", NA, NA)
#' )
#' rb_add_ping_speed(d)
#' # the speed told where there is one, else the derived
#' d$speed <- c(3.1, NA, 3.0, 3.2, NA)
#' rb_add_ping_speed(d, speed = speed)[, c("speed", "ping_speed", "ping_speed_basis")]
rb_add_ping_speed <- function(
  x,
  stream = NULL,
  vid = vid,
  time = time,
  lon = lon,
  lat = lat,
  speed = NULL,
  method = c("net", "path")
) {
  method <- match.arg(method)
  stream_quo <- rlang::enquo(stream)
  has_stream <- !rlang::quo_is_null(stream_quo)
  speed_quo <- rlang::enquo(speed)
  has_speed <- !rlang::quo_is_null(speed_quo)
  .rb_check_input(
    x,
    "rb_add_ping_speed",
    cols = c(
      vid = rlang::as_name(rlang::enquo(vid)),
      time = rlang::as_name(rlang::enquo(time)),
      lon = rlang::as_name(rlang::enquo(lon)),
      lat = rlang::as_name(rlang::enquo(lat))
    ),
    also = c(
      if (has_stream) c(stream = rlang::as_name(stream_quo)),
      if (has_speed) c(speed = rlang::as_name(speed_quo))
    ),
    types = c(
      time = "time",
      lon = "numeric",
      lat = "numeric",
      if (has_speed) c(speed = "numeric")
    )
  )
  map <- .rb_cols(
    vid = {{ vid }},
    time = {{ time }},
    lon = {{ lon }},
    lat = {{ lat }}
  )
  if (has_stream) {
    map <- c(map, stream = rlang::as_name(stream_quo))
  }
  if (has_speed) {
    map <- c(map, speed = rlang::as_name(speed_quo))
  }
  have <- colnames(x)
  out_cols <- c(
    "speed_derived",
    "speed_derived_span_s",
    "speed_derived_basis",
    if (has_speed) c("ping_speed", "ping_speed_basis")
  )
  if (any(out_cols %in% have)) {
    stop(
      "`x` already has ",
      paste(intersect(out_cols, have), collapse = ", "),
      "; drop them to derive the speed again.",
      call. = FALSE
    )
  }
  lazy_in <- inherits(x, "tbl_lazy")
  con <- .rb_con_for(x)
  .rb_scope()
  given <- x
  if (!lazy_in) {
    x <- .rb_with_rid(x)
  }
  p <- .rb_as_lazy(.rb_std_in(x, map), con)
  flagged <- "ping_flag" %in% have
  # the pings a speed is derived from: unflagged, and the copies, which stay in their stream
  usable <- if (flagged) {
    "(ping_flag IS NULL OR ping_flag = 'duplicate')"
  } else {
    "TRUE"
  }
  own <- if (flagged) "p.ping_flag IS NULL" else "TRUE"
  st <- if (has_stream) "stream" else "NULL::VARCHAR"
  dist <- if (method == "net") {
    .rb_ellipsoid_m_sql()
  } else {
    # at a stream's first and last ping one of the two legs is the ping to itself, 0
    paste0(
      "(",
      .rb_ellipsoid_m_sql(lon1 = "lon", lat1 = "lat"),
      " + ",
      .rb_ellipsoid_m_sql(lon0 = "lon", lat0 = "lat"),
      ")"
    )
  }
  same_stream <- if (has_stream) "p.stream" else "NULL::VARCHAR"
  # the speed told: a value AIS allows, in a stream that told more than 0 at some ping of the vessel's day (UTC). NaN,
  # which DuckDB puts above every number, is none.
  valid <- "(speed IS NOT NULL AND NOT isnan(CAST(speed AS DOUBLE)) AND speed >= 0 AND speed < 102.3)"
  day_cte <- if (has_speed) {
    .rb_fill(
      ",
d AS (SELECT vid AS rb_dvid, {st} AS rb_dstream, floor(epoch(time) / 86400) AS rb_day, max(speed) FILTER (WHERE {valid}) AS rb_top
      FROM p GROUP BY 1, 2, 3)"
    )
  } else {
    ""
  }
  day_join <- if (has_speed) {
    .rb_fill(
      "
  LEFT JOIN d ON p.vid = d.rb_dvid AND {same_stream} IS NOT DISTINCT FROM d.rb_dstream AND floor(epoch(p.time) / 86400) = d.rb_day"
    )
  } else {
    ""
  }
  told <- .rb_fill("({gsub('speed', 'p.speed', valid, fixed = TRUE)} AND coalesce(d.rb_top > 0, FALSE))")
  best <- if (has_speed) {
    .rb_fill(
      ",
  CASE WHEN {told} THEN CAST(p.speed AS DOUBLE) WHEN {own} THEN v.rb_speed END AS ping_speed,
  CASE WHEN {told} THEN 'recorded' WHEN {own} AND v.rb_speed IS NOT NULL THEN 'derived' ELSE 'none' END AS ping_speed_basis"
    )
  } else {
    ""
  }
  sql <- .rb_fill(
    "
WITH p AS NOT MATERIALIZED ({.rb_sql(p)}),
u AS (SELECT DISTINCT vid, {st} AS rb_stream, time, lon, lat FROM p
      WHERE {usable} AND vid IS NOT NULL AND time IS NOT NULL AND lon IS NOT NULL AND lat IS NOT NULL),
w AS (SELECT *,
        coalesce(lag(time) OVER s, time) AS t0, coalesce(lag(lon) OVER s, lon) AS lon0, coalesce(lag(lat) OVER s, lat) AS lat0,
        coalesce(lead(time) OVER s, time) AS t1, coalesce(lead(lon) OVER s, lon) AS lon1, coalesce(lead(lat) OVER s, lat) AS lat1
      FROM u WINDOW s AS (PARTITION BY vid, rb_stream ORDER BY time, lon, lat)),
v AS (SELECT vid AS rb_vid, rb_stream, time AS rb_time, lon AS rb_lon, lat AS rb_lat,
        CAST(epoch(t1) - epoch(t0) AS DOUBLE) AS rb_span,
        CASE WHEN epoch(t1) - epoch(t0) > 0 THEN {dist} / (epoch(t1) - epoch(t0)) * 1.9438444924406 END AS rb_speed
      FROM w){day_cte}
SELECT p.*,
  CASE WHEN {own} THEN v.rb_speed END AS speed_derived,
  CASE WHEN {own} AND v.rb_speed IS NOT NULL THEN v.rb_span END AS speed_derived_span_s,
  CASE WHEN {own} AND v.rb_speed IS NOT NULL THEN 'derived' ELSE 'none' END AS speed_derived_basis{best}
FROM p LEFT JOIN v ON p.vid = v.rb_vid AND {same_stream} IS NOT DISTINCT FROM v.rb_stream
  AND p.time = v.rb_time AND p.lon = v.rb_lon AND p.lat = v.rb_lat{day_join}"
  )
  out <- .rb_std_out(dplyr::tbl(con, dplyr::sql(sql)), map)
  if (lazy_in) {
    return(.rb_hold(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  .rb_as_given(out, given, ".rb_rid")
}
