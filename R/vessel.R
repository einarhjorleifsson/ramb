# vessel.R — the vessel stage: which ids of two position feeds are one vessel, by co-location.
#
# Generalised from fishycode's R/audit_witnesses.R (audit_w1_month(), the W1 witness of decision 047, ids by vid)
# and the plan 022 scratch run that labelled STK's units by MMSI; both ran the same blocked join by hand. Here it
# runs on the proximity engine (near.R), on ramb's sphere, with no lat/lon box and with block widths derived from the
# tolerance at each latitude instead of at 65 deg N.
#
# method = "days" and rb_link_vessel_landings() are the two witnesses of fishycode's plan 092 (section 13): was the unit
# where the vessel was? Both answer in days there against days not there, in one shape, so that they can be read
# together. The rules were chosen by tests on Iceland's fleet, in fishycode's study 2026-12-23-two-witnesses.

#' Link the vessel ids of two tracks by co-location
#'
#' Two position feeds that name vessels differently (a tracking unit and an MMSI, an MMSI and a registry number)
#' are linked where their pings move together. There are two methods: `"score"` (default) scores each pair in each
#' period and says which are strong; `"days"` counts the days on which the two were together and the days on which they
#' were not, with fewer set values.
#'
#' # The method "score"
#'
#' For each id of `x`, each id of `y` and each `period`:
#'
#' * `n_x`: the id_x's moving pings in the period;
#' * `hits`: those with a moving ping of the id_y within `dt_s` seconds and `dist_m` metres;
#' * `opportunity`: those with any moving ping of the id_y within `dt_s`, wherever it is;
#' * `score = hits / opportunity`. Dividing by the opportunity, not by `n_x`, keeps a sparse feed from looking like
#'   a failed match (fishycode decision 047: 96-100 % against 3 %).
#'
#' A ping is moving at `speed >= min_speed` knots, in both feeds: vessels lying side by side in port are not
#' evidence. The period is that of the x ping. The ids of `y` are ranked for each id of `x` and period, by score and
#' then hits; the best other id and its score are kept on every row (the runner-up for the leader, the leader for
#' the rest), so a vessel that moves with another (pair trawlers, a tender, a net buoy beside its carrier) shows its
#' partner instead of hiding it.
#'
#' The defaults are Iceland's calibration (fishycode decision 047: 5 min, 2 km, 1 knot; a random other vessel
#' scores a hit 2 in 100,000 times), and `strong` is plan 022's rule for a month. Filter both feeds to the area of
#' interest first. Linking a feed to itself pairs every id with itself; drop `id_x == id_y` from the result if that
#' is not wanted.
#'
#' # The method "days"
#'
#' One question a day: were the two in one place whenever both were heard? A moment is a ping of `x` with a ping of `y`
#' within `dt_s` seconds, a minute (of `x`, one ping in every `dt_s` counts; of `y`, the nearest in time). In it the two
#' are together where one vessel could have sent both pings: they lie no further apart than a vessel at `kn_max` knots
#' goes in the time between them, a time shorter than `min_dt_s` counting as that. It is the rule, with the values,
#' of [rb_flag_ping()]. On a day the two were `there` together if they were so in most of the day's moments, else
#' `not_there`. Days on which they were never heard within `dt_s` of each other say nothing. A source whose clock is
#' minutes off reads as not there: put the clocks right first ([rb_create_ping_lags()] measures them).
#'
#' What the days add up to is left to the reader: *there* on more days than not is the plain rule. On eight weeks of
#' Iceland's fleet (2014-2023), judged by the vessel number written on each tracking unit, it links 3,543 of 3,559 units
#' with their own MMSI, and 639 with another vessel's, 122 of them on two days or more: boats that keep company. The
#' other settings tried there:
#'
#' * A moment (`dt_s`) of 30 seconds finds 8 % fewer pairs, one of five minutes 18 % more and three times as many wrong
#'   ones. Raise it for a source that reports seldom.
#' * `kn_max` of 25 knots loses 4 more of the 3,559 and has 40 % fewer wrong ones; 60 knots wins none and has 60 % more.
#' * Asking the pings of `x` to move at a knot or more (`min_speed = 1`) loses 6 % of the pairs and a fifth of the wrong
#'   ones. It is asked of `x` alone: what lies beside a moving vessel moves.
#'
#' In port every boat lies beside others: leave the pings in port out of both tables ([rb_flag_ping_port()]). With them
#' in there are nearly six times as many wrong pairs. Where the ports are not known, `min_speed = 1` takes out four in
#' ten.
#'
#' A pair is returned if on some period's days it was there more often than not, or if it is in `pairs`: give the pairs
#' an existing key or label names there, so that one that never meets is told.
#'
#' Distances are on [rb_calc_distance()]'s sphere (haversine), and the bounds are inclusive.
#'
#' @param x,y Data frames or lazy DuckDB tables with an id, `time`, `lon`, `lat` and, unless `min_speed` is `NULL`,
#'   `speed` (knots). Lazy tables must share a connection.
#' @param id_x,id_y The id columns.
#' @param dt_s How close in time, seconds, a y ping must be: 300 by the method `"score"`, 60 by `"days"`.
#' @param dist_m How close in space, metres, it must be for a hit (`"score"`).
#' @param min_speed The speed, knots, from which a ping counts as moving; `NULL` counts every ping. By `"score"` 1,
#'   asked of both feeds; by `"days"` `NULL`, asked of `x` alone where given.
#' @param period `"day"`, `"week"`, `"month"`, `"quarter"` or `"year"`, or `NULL` for the whole span.
#' @param min_hits The hits a pair needs to be scored (`"score"`).
#' @param pairs Optional pairs to score whatever their hits, e.g. an existing key to be checked: a data frame
#'   with the result's two id columns and, optionally, `period`; without it, a pair is scored in every period its
#'   id_x has pings. By `"days"` a pair is counted in every period, and `period` is not read.
#' @param min_opportunity,min_score When a pair is `strong` (`"score"`).
#' @param method `"score"` (default) or `"days"`, see below.
#' @param kn_max,min_dt_s How far apart two pings of one moment may lie (`"days"`): as far as a vessel goes at `kn_max`
#'   knots in the time between them, or in `min_dt_s` seconds where that is longer.
#' @return By `"days"`, one row per (id_x, id_y, period): the two ids, `period`, and the number of days `there` and
#'   `not_there`. By `"score"`, one row per (id_x, id_y, period) scored: the two ids (named as in `x` and `y`, with `_x`
#'   and `_y` added when the names are the same), `period` (the period's first day; `NA` for `period = NULL`), `n_x`,
#'   `hits`, `opportunity`, `score`, `median_m` (the median distance of the hits), `rank`, `<id_y>_other`, `score_other`
#'   and `strong`. A data frame for data frame `x`, a lazy table for lazy `x`.
#' @seealso [rb_link_vessel_landings()], the other witness: was the unit in port where the vessel landed?
#' @export
#'
#' @examples
#' t0 <- as.POSIXct("2024-03-01", tz = "UTC")
#' # unit 7 and two MMSIs: one is the same vessel, heard 20 seconds later; one sails 2 km abreast
#' x <- data.frame(unit = 7, time = t0 + 60 * 0:60, lon = -22 + 0.004 * 0:60, lat = 66)
#' y <- rbind(
#'   data.frame(mmsi = 111, time = x$time + 20, lon = x$lon + 0.0013, lat = 66),
#'   data.frame(mmsi = 222, time = x$time, lon = x$lon, lat = 66.018)
#' )
#' rb_link_vessel_tracks(x, y, "unit", "mmsi", method = "days", pairs = data.frame(unit = 7, mmsi = 222))
rb_link_vessel_tracks <- function(
  x,
  y,
  id_x = "vid",
  id_y = "vid",
  dt_s = if (method == "score") 300 else 60,
  dist_m = 2000,
  min_speed = if (method == "score") 1,
  period = "month",
  min_hits = 3,
  pairs = NULL,
  min_opportunity = 20,
  min_score = 0.8,
  method = c("score", "days"),
  kn_max = 40,
  min_dt_s = 60
) {
  method <- match.arg(method)
  stopifnot(
    is.character(id_x),
    length(id_x) == 1,
    is.character(id_y),
    length(id_y) == 1,
    is.numeric(dt_s),
    length(dt_s) == 1,
    dt_s >= 0,
    is.numeric(dist_m),
    length(dist_m) == 1,
    dist_m > 0,
    is.null(min_speed) || (is.numeric(min_speed) && length(min_speed) == 1),
    is.numeric(min_hits),
    length(min_hits) == 1
  )
  .rb_check_period(period)
  sp <- if (is.null(min_speed)) character(0) else c(speed = "speed")
  .rb_check_input(
    x,
    "rb_link_vessel_tracks",
    also = c(stats::setNames(id_x, id_x), sp),
    types = c(time = "time")
  )
  .rb_need_cols(y, "y", c(id_y, "time", "lon", "lat", if (method == "score") sp))
  out_x <- if (id_x == id_y) paste0(id_x, "_x") else id_x
  out_y <- if (id_x == id_y) paste0(id_y, "_y") else id_y
  if (!is.null(pairs)) {
    .rb_need_cols(pairs, "pairs", c(out_x, out_y))
  }
  lazy_in <- inherits(x, "tbl_lazy")
  con <- .rb_con_for(x, y, pairs)
  .rb_scope()
  q <- function(v) .rb_q(con, v)
  x_sql <- .rb_in_sql(x, con)
  y_sql <- .rb_in_sql(y, con)
  moving <- if (is.null(min_speed)) {
    ""
  } else {
    sprintf(" AND speed >= %s", min_speed)
  }
  per <- .rb_period_sql(period, "time")
  if (method == "days") {
    for (a in c("dt_s", "kn_max", "min_dt_s")) {
      v <- get(a)
      if (!is.numeric(v) || length(v) != 1 || is.na(v) || v <= 0) {
        stop("`", a, "` must be one number above 0.", call. = FALSE)
      }
    }
    sql <- .rb_vessel_days_sql(
      x_sql,
      y_sql,
      q(id_x),
      q(id_y),
      q(out_x),
      q(out_y),
      moving,
      if (!is.null(pairs)) .rb_in_sql(pairs, con),
      period,
      dt_s,
      kn_max,
      min_dt_s,
      con
    )
    return(.rb_out(con, sql, lazy_in, by = c(out_x, out_y, "period"), given = x))
  }
  cand_pairs <- if (is.null(pairs)) {
    ""
  } else {
    pp <- .rb_in_sql(pairs, con)
    has_per <- "period" %in% colnames(pairs)
    if (has_per) {
      sprintf(
        "\n    UNION SELECT %s, %s, CAST(period AS DATE) FROM (%s)",
        q(out_x),
        q(out_y),
        pp
      )
    } else {
      sprintf(
        "\n    UNION SELECT pp.%s, pp.%s, xp.rb_per FROM (%s) pp JOIN (SELECT DISTINCT rb_idx, rb_per FROM xs) xp ON xp.rb_idx = pp.%s",
        q(out_x),
        q(out_y),
        pp,
        q(out_x)
      )
    }
  }
  near <- .rb_near_pairs("xs", "ys", character(0), dist_m, dt_s, con)
  sql <- .rb_fill(
    "
  WITH xs AS MATERIALIZED (
    SELECT row_number() OVER () AS rb_i, {q(id_x)} AS rb_idx, time, lon, lat, {per} AS rb_per
    FROM ({x_sql}) WHERE {q(id_x)} IS NOT NULL AND time IS NOT NULL{moving}),
  ys AS MATERIALIZED (
    SELECT row_number() OVER () AS rb_i, {q(id_y)} AS rb_idy, time, lon, lat
    FROM ({y_sql}) WHERE {q(id_y)} IS NOT NULL AND time IS NOT NULL{moving}),
  pr AS ({near}),
  hit AS (SELECT xs.rb_idx, ys.rb_idy, xs.rb_per, xs.rb_i, min(pr.d_m) AS d
          FROM pr JOIN xs ON xs.rb_i = pr.rb_ia JOIN ys ON ys.rb_i = pr.rb_ib GROUP BY ALL),
  hits AS (SELECT rb_idx, rb_idy, rb_per, count(*) AS hits, median(d) AS median_m FROM hit GROUP BY ALL),
  cand AS MATERIALIZED (
    SELECT rb_idx, rb_idy, rb_per FROM hits WHERE hits >= {min_hits}{cand_pairs}),
  xc AS (SELECT cand.rb_idy, xs.rb_idx, xs.rb_per, xs.time
         FROM cand JOIN xs ON xs.rb_idx = cand.rb_idx AND xs.rb_per IS NOT DISTINCT FROM cand.rb_per),
  prv AS (SELECT xc.*, ys.time AS rb_tp FROM xc ASOF LEFT JOIN ys ON xc.rb_idy = ys.rb_idy AND xc.time >= ys.time),
  nxt AS (SELECT prv.*, ys.time AS rb_tn FROM prv ASOF LEFT JOIN ys ON prv.rb_idy = ys.rb_idy AND prv.time <= ys.time),
  opp AS (SELECT rb_idx, rb_idy, rb_per,
                 count(*) FILTER (WHERE epoch(time) - epoch(rb_tp) <= {dt_s} OR epoch(rb_tn) - epoch(time) <= {dt_s})
                   AS opportunity
          FROM nxt GROUP BY ALL),
  nx AS (SELECT rb_idx, rb_per, count(*) AS n_x FROM xs GROUP BY ALL),
  sc AS (
    SELECT cand.*, coalesce(nx.n_x, 0) AS n_x, coalesce(hits.hits, 0) AS hits, coalesce(opp.opportunity, 0) AS opportunity,
           coalesce(hits.hits, 0)::DOUBLE / CASE WHEN opp.opportunity > 0 THEN opp.opportunity END AS score,
           hits.median_m
    FROM cand
    LEFT JOIN hits ON hits.rb_idx = cand.rb_idx AND hits.rb_idy = cand.rb_idy AND hits.rb_per IS NOT DISTINCT FROM cand.rb_per
    LEFT JOIN opp ON opp.rb_idx = cand.rb_idx AND opp.rb_idy = cand.rb_idy AND opp.rb_per IS NOT DISTINCT FROM cand.rb_per
    LEFT JOIN nx ON nx.rb_idx = cand.rb_idx AND nx.rb_per IS NOT DISTINCT FROM cand.rb_per),
  rk AS (SELECT sc.*, row_number() OVER (PARTITION BY rb_idx, rb_per ORDER BY score DESC NULLS LAST, hits DESC, rb_idy) AS rank
         FROM sc),
  ot AS (
    SELECT rk.*,
      CASE WHEN rank = 1 THEN nth_value(rb_idy, 2) OVER w ELSE first_value(rb_idy) OVER w END AS rb_other,
      CASE WHEN rank = 1 THEN nth_value(score, 2) OVER w ELSE first_value(score) OVER w END AS score_other
    FROM rk
    WINDOW w AS (PARTITION BY rb_idx, rb_per ORDER BY rank ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING))
  SELECT rb_idx AS {q(out_x)}, rb_idy AS {q(out_y)}, rb_per AS period, n_x, hits, opportunity, score, median_m, rank,
         rb_other AS {q(paste0(out_y, '_other'))}, score_other,
         coalesce(opportunity >= {min_opportunity} AND score >= {min_score}, false) AS strong
  FROM ot"
  )
  .rb_out(con, sql, lazy_in, by = c(out_x, "period", "rank"), given = x)
}

# A period's name, and the first day of the period a time or a day is in (SQL).
.rb_check_period <- function(period) {
  periods <- c("day", "week", "month", "quarter", "year")
  if (!is.null(period) && !(is.character(period) && length(period) == 1 && period %in% periods)) {
    stop(
      "`period` must be one of \"day\", \"week\", \"month\", \"quarter\", \"year\", or NULL.",
      call. = FALSE
    )
  }
}
.rb_period_sql <- function(period, time) {
  if (is.null(period)) {
    "CAST(NULL AS DATE)"
  } else {
    sprintf("CAST(date_trunc('%s', %s) AS DATE)", period, time)
  }
}

# Days there and days not there, for every pair of ids. In steps, so that only what is needed is joined:
#   hd   the pairs and days with a ping of each within reach of the other (the proximity engine)
#   v    on those days, every moment the two share: the y ping nearest in time decides it; there if most moments say so
#   kp   the pairs worth counting: there on some day, or asked for
#   sh   the days on which those pairs share a moment. One with no ping within reach is a day not there
# A moment is found by the clock: an x ping meets the y pings of its own dt_s-long interval and of the two beside it.
.rb_vessel_days_sql <- function(
  x_sql,
  y_sql,
  id_x,
  id_y,
  out_x,
  out_y,
  moving,
  pairs_sql,
  period,
  dt_s,
  kn_max,
  min_dt_s,
  con
) {
  ms <- kn_max * 1852 / 3600
  near <- .rb_near_pairs("xs", "ys", character(0), ms * max(dt_s, min_dt_s), dt_s, con)
  reach <- function(dt) .rb_fill("{ms} * CASE WHEN {dt} > {min_dt_s} THEN {dt} ELSE {min_dt_s} END")
  asked <- if (is.null(pairs_sql)) {
    ""
  } else {
    sprintf(
      "\n    UNION SELECT %1$s, %2$s FROM (%3$s) WHERE %1$s IS NOT NULL AND %2$s IS NOT NULL",
      out_x,
      out_y,
      pairs_sql
    )
  }
  shown <- if (is.null(pairs_sql)) {
    ""
  } else {
    sprintf(" OR (rb_idx, rb_idy) IN (SELECT (%s, %s) FROM (%s))", out_x, out_y, pairs_sql)
  }
  .rb_fill(
    "
  WITH xs AS MATERIALIZED (
    SELECT row_number() OVER () AS rb_i, rb_idx, time, lon, lat, CAST(time AS DATE) AS rb_day, rb_s
    FROM (SELECT {id_x} AS rb_idx, time, lon, lat, floor(epoch(time) / {dt_s})::BIGINT AS rb_s
          FROM ({x_sql})
          WHERE {id_x} IS NOT NULL AND time IS NOT NULL AND lon IS NOT NULL AND lat IS NOT NULL{moving})
    QUALIFY row_number() OVER (PARTITION BY rb_idx, rb_s ORDER BY time, lon, lat) = 1),
  ys AS MATERIALIZED (
    SELECT row_number() OVER () AS rb_i, {id_y} AS rb_idy, time, lon, lat, floor(epoch(time) / {dt_s})::BIGINT AS rb_s
    FROM ({y_sql}) WHERE {id_y} IS NOT NULL AND time IS NOT NULL AND lon IS NOT NULL AND lat IS NOT NULL),
  hd AS MATERIALIZED (
    SELECT DISTINCT xs.rb_idx, ys.rb_idy, xs.rb_day
    FROM ({near}) pr JOIN xs ON xs.rb_i = pr.rb_ia JOIN ys ON ys.rb_i = pr.rb_ib
    WHERE pr.d_m <= {reach('abs(pr.dt_s)')}),
  xb AS MATERIALIZED (
    SELECT rb_i, rb_idx, rb_day, time, lon, lat, rb_s + rb_n.n AS rb_s FROM xs, (VALUES (-1), (0), (1)) AS rb_n(n)),
  mo AS (
    SELECT hd.rb_idx, hd.rb_idy, hd.rb_day, xb.rb_i,
           arg_min(
             {.rb_haversine_sql('xb.lon', 'xb.lat', 'ys.lon', 'ys.lat')}
               <= {reach('abs(epoch(ys.time) - epoch(xb.time))')},
             (abs(epoch(ys.time) - epoch(xb.time)), ys.time, ys.lon, ys.lat)) AS rb_in
    FROM hd JOIN xb ON xb.rb_idx = hd.rb_idx AND xb.rb_day = hd.rb_day
            JOIN ys ON ys.rb_idy = hd.rb_idy AND ys.rb_s = xb.rb_s AND abs(epoch(ys.time) - epoch(xb.time)) <= {dt_s}
    GROUP BY ALL),
  v AS MATERIALIZED (
    SELECT rb_idx, rb_idy, rb_day, 2 * count(*) FILTER (WHERE rb_in) > count(*) AS rb_there FROM mo GROUP BY ALL),
  kp AS MATERIALIZED (
    SELECT DISTINCT rb_idx, rb_idy FROM v WHERE rb_there{asked}),
  sh AS (
    SELECT DISTINCT kp.rb_idx, kp.rb_idy, xb.rb_day
    FROM kp JOIN xb ON xb.rb_idx = kp.rb_idx
            JOIN ys ON ys.rb_idy = kp.rb_idy AND ys.rb_s = xb.rb_s AND abs(epoch(ys.time) - epoch(xb.time)) <= {dt_s}),
  pe AS MATERIALIZED (
    SELECT sh.rb_idx, sh.rb_idy, {.rb_period_sql(period, 'sh.rb_day')} AS rb_per,
           count(*) FILTER (WHERE coalesce(v.rb_there, false)) AS rb_there,
           count(*) FILTER (WHERE NOT coalesce(v.rb_there, false)) AS rb_not
    FROM sh LEFT JOIN v USING (rb_idx, rb_idy, rb_day) GROUP BY ALL)
  SELECT rb_idx AS {out_x}, rb_idy AS {out_y}, rb_per AS period, rb_there AS there, rb_not AS not_there
  FROM pe
  WHERE (rb_idx, rb_idy) IN (SELECT (rb_idx, rb_idy) FROM pe WHERE rb_there > rb_not){shown}"
  )
}

#' Link vessels to tracking units by where they land
#'
#' A tracking unit that is a vessel's comes in to port where and when the vessel lands. For each unit of `x` and each
#' vessel of `landings` this counts the vessel's landing days on which the unit was there, and those on which it was
#' not. It is the witness for a time or a fleet that only one source hears; where two do, [rb_link_vessel_tracks()]
#' with the method `"days"` sees more directly, and its result has the same first columns.
#'
#' **There** means that the landing and a coming in belong together: the unit came in to the port of landing, and
#' between the two days neither has the vessel landed nor the unit come in again. In other words, the unit's last
#' coming in, up to and with the day of landing, was to that port, and after the day the vessel landed before. The rule
#' holds no number of days: how long a catch may wait is told by the vessel's own landings. Each day falls in one of
#' four:
#'
#' * `there`: the vessel landed, and the unit had come in;
#' * `not_there`: the vessel landed, and the unit was elsewhere;
#' * `silent`: the vessel landed, and the unit had not been heard since the day the vessel landed before;
#' * `no_landing`: the unit came in, and the vessel landed nothing there before the unit came in again.
#'
#' A unit comes in to a port with its first ping there after a ping elsewhere (at sea or in another port). A landing
#' before the unit's first day in `x` or after its last says nothing. A catch landed over two days counts once there
#' and once not: to let the second day count as well was tried, and found few more right pairs and many more wrong
#' ones.
#'
#' It is a weaker witness than a second track: small boats come in to the same port day after day, each of them there
#' when the others land. Read the four counts together. On Iceland's fleet, 3,014 units (those of 2014, 2018, 2021 and
#' 2023, counted in each year) whose vessel a second source had confirmed:
#'
#' * As a check of a label it seldom says no to a right one: the unit was there on more days than not for all but 24.
#' * It says yes to many wrong ones too, so to choose between vessels take the one with the largest share of days
#'   there, `there / (there + not_there + silent + no_landing)`, where that is more than half. It named 2,787 of the
#'   units, 98.1 % of them rightly (96.1 % in the poorest year). The one with the most days there was right for 86.8 %:
#'   a vessel that lands more often has more days there by chance.
#'
#' A pair is returned if in some period the unit was there on most of the days the vessel landed, or if it is in
#' `pairs`: give the pairs an existing key or label names there.
#'
#' @param x A data frame or lazy DuckDB table of pings, flagged pings left out, with an id, `time` and the port each
#'   ping is in, `NA` at sea ([rb_flag_ping_port()]). All pings, not only those in port.
#' @param landings A data frame or lazy DuckDB table of landings with an id, the port and the date. Several of one day
#'   and port count once. One with no port is not judged, but ends the time the next one looks back over.
#' @param id_x,id_y The id columns.
#' @param port_x,port_y The port columns; the two must name ports alike.
#' @param date The column of the landing's date (or time) in `landings`.
#' @param period `"day"`, `"week"`, `"month"`, `"quarter"` or `"year"`, or `NULL` for the whole span.
#' @param pairs Optional pairs to count whether the unit was there or not: a data frame with the result's two id
#'   columns.
#' @return One row per (id_x, id_y, period): the two ids (named as in `x` and `landings`, with `_x` and `_y` added when
#'   the names are the same), `period` (the period's first day; `NA` for `period = NULL`), and the number of days
#'   `there`, `not_there`, `silent` and `no_landing`. A data frame for data frame `x`, a lazy table for lazy `x`.
#' @seealso [rb_link_vessel_tracks()], the other witness. [rb_link_trip_landings()] links trips to landings once the
#'   vessels are known.
#' @export
#'
#' @examples
#' day <- function(d, h) as.POSIXct("2024-03-01", tz = "UTC") + 86400 * (d - 1) + 3600 * h
#' # unit 7 comes in to port A on the 2nd and the 5th, and to B on the 8th
#' x <- data.frame(
#'   unit = 7,
#'   time = day(c(1, 2, 3, 5, 6, 8, 9), 12),
#'   port_id = c(NA, "A", NA, "A", NA, "B", NA)
#' )
#' # vessel 1 lands each time, once a day late; vessel 2 lands in A on other days
#' l <- data.frame(
#'   vid = c(1, 1, 1, 2, 2),
#'   date = as.Date("2024-03-01") + c(1, 5, 7, 2, 6),
#'   port_id = c("A", "A", "B", "A", "A")
#' )
#' rb_link_vessel_landings(x, l, "unit", "vid", pairs = data.frame(unit = 7, vid = 2))
rb_link_vessel_landings <- function(
  x,
  landings,
  id_x = "vid",
  id_y = "vid",
  port_x = "port_id",
  port_y = "port_id",
  date = "date",
  period = "month",
  pairs = NULL
) {
  for (a in c("id_x", "id_y", "port_x", "port_y", "date")) {
    v <- get(a)
    if (!is.character(v) || length(v) != 1 || is.na(v)) {
      stop("`", a, "` must be one column name.", call. = FALSE)
    }
  }
  .rb_check_period(period)
  .rb_check_input(
    x,
    "rb_link_vessel_landings",
    also = c(stats::setNames(id_x, id_x), stats::setNames(port_x, port_x)),
    types = c(time = "time")
  )
  .rb_need_cols(landings, "landings", c(id_y, port_y, date))
  out_x <- if (id_x == id_y) paste0(id_x, "_x") else id_x
  out_y <- if (id_x == id_y) paste0(id_y, "_y") else id_y
  if (!is.null(pairs)) {
    .rb_need_cols(pairs, "pairs", c(out_x, out_y))
  }
  lazy_in <- inherits(x, "tbl_lazy")
  con <- .rb_con_for(x, landings, pairs)
  .rb_scope()
  q <- function(v) .rb_q(con, v)
  asked <- if (is.null(pairs)) {
    ""
  } else {
    sprintf(
      "\n    UNION SELECT %1$s, %2$s FROM (%3$s) WHERE %1$s IS NOT NULL AND %2$s IS NOT NULL",
      q(out_x),
      q(out_y),
      .rb_in_sql(pairs, con)
    )
  }
  per <- function(day) .rb_period_sql(period, day)
  # hd the days a unit was heard; ci the days it came in, to each port, and the day it next did; ld a vessel's landing
  # days and the one before; me the landings and the comings in that belong together; kp the pairs worth counting; ev a
  # row a day of theirs
  sql <- .rb_fill(
    "
  WITH pg AS MATERIALIZED (
    SELECT rb_idx, CAST(time AS DATE) AS rb_day, rb_port,
           rb_port IS NOT NULL AND lag(time) OVER w IS NOT NULL
             AND lag(rb_port) OVER w IS DISTINCT FROM rb_port AS rb_come
    FROM (SELECT {q(id_x)} AS rb_idx, time, {q(port_x)} AS rb_port FROM ({.rb_in_sql(x, con)})
          WHERE {q(id_x)} IS NOT NULL AND time IS NOT NULL)
    WINDOW w AS (PARTITION BY rb_idx ORDER BY time, rb_port)),
  hd AS MATERIALIZED (SELECT DISTINCT rb_idx, rb_day FROM pg),
  sp AS MATERIALIZED (SELECT rb_idx, min(rb_day) AS rb_d1, max(rb_day) AS rb_d2 FROM hd GROUP BY rb_idx),
  cd AS (SELECT rb_idx, rb_day, lead(rb_day) OVER (PARTITION BY rb_idx ORDER BY rb_day) AS rb_next
         FROM (SELECT DISTINCT rb_idx, rb_day FROM pg WHERE rb_come)),
  ci AS MATERIALIZED (
    SELECT DISTINCT pg.rb_idx, pg.rb_day, pg.rb_port, cd.rb_next
    FROM pg JOIN cd USING (rb_idx, rb_day) WHERE pg.rb_come),
  lr AS MATERIALIZED (
    SELECT DISTINCT {q(id_y)} AS rb_idy, CAST({q(date)} AS DATE) AS rb_day, {q(port_y)} AS rb_port
    FROM ({.rb_in_sql(landings, con)}) WHERE {q(id_y)} IS NOT NULL AND {q(date)} IS NOT NULL),
  lb AS (SELECT rb_idy, rb_day, lag(rb_day) OVER (PARTITION BY rb_idy ORDER BY rb_day) AS rb_before
         FROM (SELECT DISTINCT rb_idy, rb_day FROM lr)),
  ld AS MATERIALIZED (SELECT lr.*, lb.rb_before FROM lr JOIN lb USING (rb_idy, rb_day) WHERE lr.rb_port IS NOT NULL),
  me AS MATERIALIZED (
    SELECT DISTINCT ci.rb_idx, ld.rb_idy, ld.rb_day AS rb_landed, ci.rb_day AS rb_came
    FROM ld JOIN ci ON ci.rb_port = ld.rb_port AND ci.rb_day <= ld.rb_day
                   AND (ci.rb_next IS NULL OR ci.rb_next > ld.rb_day)
                   AND (ld.rb_before IS NULL OR ci.rb_day > ld.rb_before)),
  mp AS (
    SELECT rb_idx, rb_idy, {per('rb_landed')} AS rb_per, count(DISTINCT rb_landed) AS rb_n
    FROM me JOIN sp USING (rb_idx) WHERE rb_landed <= rb_d2 GROUP BY ALL),
  dd AS MATERIALIZED (SELECT DISTINCT rb_idy, rb_day, rb_before FROM ld),
  mn AS (
    SELECT mp.rb_idx, mp.rb_idy, mp.rb_per, any_value(mp.rb_n) AS rb_n, count(*) AS rb_all
    FROM mp JOIN sp USING (rb_idx)
            JOIN dd ON dd.rb_idy = mp.rb_idy AND {per('dd.rb_day')} IS NOT DISTINCT FROM mp.rb_per
                   AND dd.rb_day BETWEEN sp.rb_d1 AND sp.rb_d2
    GROUP BY ALL),
  kp AS MATERIALIZED (SELECT DISTINCT rb_idx, rb_idy FROM mn WHERE 2 * rb_n > rb_all{asked}),
  kl AS (
    SELECT kp.rb_idx, kp.rb_idy, dd.rb_day, dd.rb_before
    FROM kp JOIN sp USING (rb_idx) JOIN dd ON dd.rb_idy = kp.rb_idy AND dd.rb_day BETWEEN sp.rb_d1 AND sp.rb_d2),
  kh AS (
    SELECT kl.*, hd.rb_day AS rb_heard FROM kl ASOF LEFT JOIN hd ON hd.rb_idx = kl.rb_idx AND hd.rb_day <= kl.rb_day),
  ev AS (
    SELECT kh.rb_idx, kh.rb_idy, kh.rb_day,
           CASE WHEN m.rb_idx IS NOT NULL THEN 1
                WHEN kh.rb_before IS NULL OR kh.rb_heard > kh.rb_before THEN 2 ELSE 3 END AS rb_o
    FROM kh LEFT JOIN (SELECT DISTINCT rb_idx, rb_idy, rb_landed FROM me) m
      ON m.rb_idx = kh.rb_idx AND m.rb_idy = kh.rb_idy AND m.rb_landed = kh.rb_day
    UNION ALL
    SELECT kc.rb_idx, kc.rb_idy, kc.rb_day, 4
    FROM (SELECT kp.rb_idx, kp.rb_idy, c.rb_day
          FROM kp JOIN (SELECT DISTINCT rb_idx, rb_day FROM ci) c USING (rb_idx)) kc
    WHERE (kc.rb_idx, kc.rb_idy, kc.rb_day) NOT IN (SELECT (rb_idx, rb_idy, rb_came) FROM me))
  SELECT rb_idx AS {q(out_x)}, rb_idy AS {q(out_y)}, {per('rb_day')} AS period,
         count(*) FILTER (WHERE rb_o = 1) AS there, count(*) FILTER (WHERE rb_o = 2) AS not_there,
         count(*) FILTER (WHERE rb_o = 3) AS silent, count(*) FILTER (WHERE rb_o = 4) AS no_landing
  FROM ev GROUP BY ALL"
  )
  .rb_out(con, sql, lazy_in, by = c(out_x, out_y, "period"), given = x)
}
