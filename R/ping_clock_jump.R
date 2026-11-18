# ping_clock_jump.R — step 0: a stream's clock that jumps ahead by a zone's step partway through.
#
# The ramb wish list of ogis's track viewer, item 3 (2026-11-18), from the maintainer's own finding (me_code's trace of
# 2026-11-04): in a case study's tracks the written times jump ahead at 01:00 on both spring nights, so one stream's
# times are on two clocks. Two witnesses, at the maintainer's word (2026-11-18): the track, where the vessel moves at a
# steady speed; and the calendar, where it does not. In that case study all three jumps are of vessels standing still
# (0-0.5 knots, 0 m moved), which the track cannot judge; 35 more steps of standing vessels are an hour or two longer
# than the step before them on other dates, silences, so the calendar is the witness there. A clock set back writes an
# hour twice, which in time order interleaves two hours of track; that is not looked for here (forward jumps first).
# One SQL query serves both routes, so a data frame and a lazy table give the same.

# The EU's change to summer time: the last Sunday of March, 01:00 UTC (since 1981; the hour has been 01:00 UTC across
# the EU since 1996), for the years 1981-2100.
.rb_eu_summer_time <- function(years = 1981:2100) {
  d <- as.Date(sprintf("%d-03-31", years))
  d <- d - as.POSIXlt(d)$wday
  as.POSIXct(paste(d, "01:00:00"), tz = "UTC")
}

#' Flag a stream's clock that jumps ahead by a zone's step
#'
#' Step 0 of the fishing-activity flow. A device or a script on a clock that keeps summer time writes the pings after
#' the change an hour ahead of those before it: within one stream, the times are on two clocks. This function finds the
#' step where the clock jumps; nothing is set aside, and the written time is kept. Two witnesses judge a step from one
#' ping to the next, within a stream, in time order:
#'
#' * the track (`"track"`), where both ends record a steady speed (`min_kn` or more at each, the two within `steady` of
#'   their mean): the step's travel time is its distance (on the WGS84 ellipsoid's local radii, as
#'   [rb_add_ping_speed()]) over the mean recorded speed. The step is a jump of `J`, one of `jump_s`, where its written
#'   time less `J` is the travel time, within `tol_s` seconds and `steady` of the travel time. A silence of an hour at
#'   sea is no jump, since the vessel covers an hour's distance in it;
#' * the calendar (`"calendar"`), where the track cannot judge the step: the vessel stands still, slows or speeds up.
#'   The step is a jump of `J` where its written start lies within `window_s` of a change of clock (`changes`), its
#'   written time less `J` is the step before it or the step after it, within `tol_s` (a stream's cadence runs straight
#'   across a jump), and the positions lie no farther apart than the faster recorded speed covers in it, and 100 m. A
#'   standing vessel's silence of an hour cannot be told from a jump by its positions: on another night it is no jump.
#'
#' Either way the written time less `J` is at most `max_step_s`: a speed recorded at both ends holds over a short step
#' only, so a jump in a stream of pings more than `max_step_s` apart is not found.
#'
#' The first ping after a jump gets `ping_clock_jump_s` and the witness, and every ping the shift of its clock from the
#' stream's first: the jumps found up to and including its time (`ping_clock_shift_s`; 0 before the first).
#' `time - ping_clock_shift_s` puts the stream on its first clock; which clock is right the track cannot tell. A clock
#' set back (summer time ending) writes an hour twice and, in time order, interleaves the two hours: it is not looked
#' for, so a shift carries on past it to the stream's end.
#'
#' Pings flagged as a bad position (any `ping_flag` but `"duplicate"`) are not judged and are no ping's neighbour, as
#' in [rb_add_ping_speed()]; they take the shift of the stream's clock at their time.
#'
#' @param x A data frame or a lazy DuckDB table with `vid`, `time`, `lon`, `lat` and the recorded speed, and
#'   `ping_flag` if the pings have been flagged.
#' @param speed The recorded speed over ground, knots (below 0 or 102.3 or more counts as none). A speed derived from
#'   the positions is no witness: it reads the written time.
#' @param stream The column naming each ping's stream ([rb_add_ping_stream()]): a jump is looked for within one.
#'   Default `NULL`: one stream per vessel. Two feeds merged in one stream read as one clock.
#' @param jump_s The jumps looked for, seconds ahead (default an hour and two). Add 1800 for a zone of half hours.
#' @param changes For the calendar: the changes of clock, `"eu"` (default: the EU's change to summer time, the last
#'   Sunday of March at 01:00 UTC, 1981-2100), date-times of your own, or `NULL` for none (the track alone).
#' @param window_s For the calendar: how far from a change the step's written start may lie, seconds (default 3 h,
#'   so a clock written in a zone up to three hours from UTC is found).
#' @param min_kn,steady The speed both ends of a step must record for the track, knots, and the share of their mean by
#'   which the two may differ.
#' @param tol_s The seconds by which the written step less a jump may differ from the travel time (besides `steady` of
#'   it) or from the step beside it: the clock's grain and the error of a recorded speed over a short step.
#' @param max_step_s The longest step, after the jump is taken off, that is judged, seconds.
#' @param vid,time,lon,lat The columns, if named otherwise.
#'
#' @return `x` with `ping_clock_jump_s` (the jump, on the first ping after it; `NA` elsewhere),
#'   `ping_clock_jump_basis` (`"track"` or `"calendar"`, beside it) and `ping_clock_shift_s` (seconds; `NA` with no
#'   vessel or time): the same type, the same rows.
#' @family flag pings
#' @export
#' @examples
#' t0 <- as.POSIXct("2024-03-31 00:30", tz = "UTC")
#' # 8 knots east, a ping a minute; from 01:00 the clock writes an hour ahead
#' d <- data.frame(vid = 1, time = t0 + 60 * 0:59, lat = 45, speed = 8)
#' d$lon <- 13 + 8 * 1852 / 3600 * 60 * 0:59 / (6371000 * pi / 180 * cos(45 * pi / 180))
#' d$time[31:60] <- d$time[31:60] + 3600
#' j <- rb_flag_ping_clock_jump(d)
#' j[29:32, c("time", "ping_clock_jump_s", "ping_clock_jump_basis", "ping_clock_shift_s")]
#' # standing still in port: the calendar finds it on the night of the change, and not on another
#' d$speed <- 0
#' d$lon <- 13
#' rb_flag_ping_clock_jump(d)$ping_clock_jump_basis[31]
#' d$time <- d$time + 86400
#' rb_flag_ping_clock_jump(d)$ping_clock_jump_s[31]
rb_flag_ping_clock_jump <- function(
  x,
  speed = speed,
  stream = NULL,
  jump_s = c(3600, 7200),
  changes = "eu",
  window_s = 3 * 3600,
  min_kn = 2,
  steady = 0.2,
  tol_s = 120,
  max_step_s = 600,
  vid = vid,
  time = time,
  lon = lon,
  lat = lat
) {
  stream_quo <- rlang::enquo(stream)
  has_stream <- !rlang::quo_is_null(stream_quo)
  speed_nm <- rlang::as_name(rlang::enquo(speed))
  .rb_check_input(
    x,
    "rb_flag_ping_clock_jump",
    cols = c(
      vid = rlang::as_name(rlang::enquo(vid)),
      time = rlang::as_name(rlang::enquo(time)),
      lon = rlang::as_name(rlang::enquo(lon)),
      lat = rlang::as_name(rlang::enquo(lat))
    ),
    also = c(
      speed = speed_nm,
      if (has_stream) c(stream = rlang::as_name(stream_quo))
    ),
    types = c(
      time = "time",
      lon = "numeric",
      lat = "numeric",
      speed = "numeric"
    )
  )
  for (a in list(
    list("window_s", window_s),
    list("min_kn", min_kn),
    list("steady", steady),
    list("tol_s", tol_s),
    list("max_step_s", max_step_s)
  )) {
    if (
      !is.numeric(a[[2]]) || length(a[[2]]) != 1 || is.na(a[[2]]) || a[[2]] <= 0
    ) {
      stop(sprintf("`%s` must be one number over 0.", a[[1]]), call. = FALSE)
    }
  }
  if (
    !is.numeric(jump_s) ||
      !length(jump_s) ||
      anyNA(jump_s) ||
      any(jump_s <= 2 * tol_s)
  ) {
    stop(
      "`jump_s` must be seconds ahead, each over twice `tol_s`.",
      call. = FALSE
    )
  }
  if (identical(changes, "eu")) {
    changes <- .rb_eu_summer_time()
  }
  if (!is.null(changes) && (!inherits(changes, "POSIXct") || anyNA(changes))) {
    stop(
      "`changes` must be \"eu\", date-times (POSIXct) or NULL.",
      call. = FALSE
    )
  }
  map <- .rb_cols(
    vid = {{ vid }},
    time = {{ time }},
    lon = {{ lon }},
    lat = {{ lat }}
  )
  map <- c(map, speed = speed_nm)
  if (has_stream) {
    map <- c(map, stream = rlang::as_name(stream_quo))
  }
  have <- colnames(x)
  out_cols <- c(
    "ping_clock_jump_s",
    "ping_clock_jump_basis",
    "ping_clock_shift_s"
  )
  if (any(out_cols %in% have)) {
    stop(
      "`x` already has ",
      paste(intersect(out_cols, have), collapse = ", "),
      "; drop them to look for jumps again.",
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
  # the pings judged: unflagged, and the copies, which stay in their stream (as rb_add_ping_speed())
  usable <- if ("ping_flag" %in% have) {
    "(ping_flag IS NULL OR ping_flag = 'duplicate')"
  } else {
    "TRUE"
  }
  # the stream as text, '' for none, so the ASOF join below can match it with `=`
  st <- if (has_stream) "coalesce(CAST(stream AS VARCHAR), '')" else "''"
  num <- function(v) format(v, scientific = FALSE, digits = 15)
  J <- num(sort(jump_s))
  # the changes of clock as seconds since 1970, a list of values in the query
  ch <- if (length(changes)) {
    sprintf(
      "(VALUES %s) AS ch(rb_c)",
      paste0("(", num(as.numeric(changes)), "::DOUBLE)", collapse = ", ")
    )
  } else {
    "(SELECT NULL::DOUBLE AS rb_c WHERE FALSE) AS ch"
  }
  # a step is the jump it matches; the jumps lie over 2 tol_s apart, so it matches one at most
  track <- paste(
    sprintf(
      "WHEN abs(rb_dt - %1$s - rb_tau) <= %2$s + %3$s * rb_tau AND rb_dt - %1$s <= %4$s THEN %1$s",
      J,
      num(tol_s),
      num(steady),
      num(max_step_s)
    ),
    collapse = " "
  )
  calendar <- paste(
    sprintf(
      "WHEN rb_dt - %1$s BETWEEN 0 AND %3$s
            AND (abs(rb_dt - %1$s - rb_dtp) <= %2$s OR abs(rb_dt - %1$s - rb_dtn) <= %2$s)
            AND rb_d <= 100 + rb_vmax * 1852 / 3600 * (rb_dt - %1$s) THEN %1$s",
      J,
      num(tol_s),
      num(max_step_s)
    ),
    collapse = " "
  )
  dist <- .rb_ellipsoid_m_sql("lon0", "lat0", "lon", "lat")
  # u: one row per stream, time and place (a copy's speed averaged in); g: each step's written time, the steps beside
  # it, its distance and, where the track judges it, its travel time; j: the jump each step is; c: the shift of each
  # judged ping, the jumps summed in time order. A ping takes the jump of its own place and time, and the shift of the
  # last judged ping of its stream at or before its time (none before the first: 0).
  sql <- .rb_fill(
    "
WITH p AS NOT MATERIALIZED (SELECT *, {st} AS rb_st FROM ({.rb_sql(p)})),
u AS (SELECT vid, rb_st, time, lon, lat, avg(CASE WHEN speed >= 0 AND speed < 102.3 THEN speed END) AS rb_v
      FROM p WHERE {usable} AND vid IS NOT NULL AND time IS NOT NULL AND lon IS NOT NULL AND lat IS NOT NULL
      GROUP BY ALL),
w AS (SELECT *, lag(time) OVER s AS t0, lag(lon) OVER s AS lon0, lag(lat) OVER s AS lat0, lag(rb_v) OVER s AS v0,
             lag(time, 2) OVER s AS tm2, lead(time) OVER s AS t2
      FROM u WINDOW s AS (PARTITION BY vid, rb_st ORDER BY time, lon, lat)),
g AS (SELECT *, CAST(epoch(time) - epoch(t0) AS DOUBLE) AS rb_dt,
             CAST(epoch(t0) - epoch(tm2) AS DOUBLE) AS rb_dtp, CAST(epoch(t2) - epoch(time) AS DOUBLE) AS rb_dtn,
             {dist} AS rb_d,
             CASE WHEN coalesce(v0, 0) > coalesce(rb_v, 0) THEN coalesce(v0, 0) ELSE coalesce(rb_v, 0) END AS rb_vmax,
             CASE WHEN v0 >= {min_kn} AND rb_v >= {min_kn} AND abs(v0 - rb_v) <= {steady} * (v0 + rb_v) / 2
                  THEN {dist} / ((v0 + rb_v) / 2 * 1852 / 3600) END AS rb_tau,
             EXISTS (SELECT 1 FROM {ch} WHERE abs(epoch(w.t0) - ch.rb_c) <= {num(window_s)}) AS rb_cal
      FROM w WHERE t0 IS NOT NULL),
j AS (SELECT vid, rb_st, time, lon, lat,
             CASE WHEN rb_tau IS NOT NULL THEN CASE {track} END
                  WHEN rb_cal THEN CASE {calendar} END END AS rb_jump,
             CASE WHEN rb_tau IS NOT NULL THEN 'track' ELSE 'calendar' END AS rb_how
      FROM g),
c AS (SELECT u.vid, u.rb_st, u.time, u.lon, u.lat, j.rb_jump, CASE WHEN j.rb_jump IS NOT NULL THEN j.rb_how END AS rb_how,
             sum(coalesce(j.rb_jump, 0)) OVER (PARTITION BY u.vid, u.rb_st ORDER BY u.time, u.lon, u.lat
                                               ROWS UNBOUNDED PRECEDING) AS rb_shift
      FROM u LEFT JOIN j USING (vid, rb_st, time, lon, lat))
SELECT p.* EXCLUDE (rb_st),
  CAST(c1.rb_jump AS DOUBLE) AS ping_clock_jump_s,
  c1.rb_how AS ping_clock_jump_basis,
  CASE WHEN p.vid IS NOT NULL AND p.time IS NOT NULL THEN CAST(coalesce(c2.rb_shift, 0) AS DOUBLE) END
    AS ping_clock_shift_s
FROM p
LEFT JOIN c c1 ON p.vid = c1.vid AND p.rb_st = c1.rb_st AND p.time = c1.time AND p.lon = c1.lon AND p.lat = c1.lat
ASOF LEFT JOIN c c2 ON p.vid = c2.vid AND p.rb_st = c2.rb_st AND p.time >= c2.time"
  )
  out <- .rb_std_out(dplyr::tbl(con, dplyr::sql(sql)), map)
  if (lazy_in) {
    return(.rb_hold(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  .rb_as_given(out, given, ".rb_rid")
}
