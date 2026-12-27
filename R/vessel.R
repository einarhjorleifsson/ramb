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
#' A day on which the unit of `x` stayed in one place says nothing either, since every vessel at the same quay is
#' beside it then. It moved on a day if some ping lies further from the day's first than two pings of one moment may lie
#' apart (`kn_max` knots for `min_dt_s` seconds, 1.2 km with the defaults). This is read from the positions, so no speed
#' is needed. `moving = FALSE` counts those days too.
#'
#' What the days add up to is left to the reader: *there* on more days than not is the plain rule. On eight weeks of
#' Iceland's fleet (2014-2023), judged by the vessel number written on each tracking unit, it links 3,543 of 3,559 units
#' with their own MMSI, and 639 with another vessel's, 122 of them on two days or more: boats that keep company. The
#' other settings tried there:
#'
#' * A moment (`dt_s`) of 30 seconds finds 8 % fewer pairs, one of five minutes 18 % more and three times as many wrong
#'   ones. Raise it for a source that reports seldom.
#' * `kn_max` of 25 knots loses 4 more of the 3,559 and has 40 % fewer wrong ones; 60 knots wins none and has 60 % more.
#'
#' In port every boat lies beside others: leave the pings in port out of both tables ([rb_flag_ping_port()]). `moving`
#' is the guard for the quay that is on no list of ports. On the same weeks (the pairs counted anew on 2026-12-27; wrong
#' ones are those met on two days or more):
#'
#' | days that count | pings in port | right pairs | wrong pairs |
#' |:--|:--|--:|--:|
#' | every day | left out | 3,543 | 122 |
#' | the unit moved | left out | 3,487 | 112 |
#' | every day | in | 3,719 | 1,370 |
#' | the unit moved | in | 3,597 | 320 |
#'
#' Asking each ping for a recorded speed of a knot or more, as `min_speed` did here until 2026.12.27, did worse with the
#' ports in: 3,432 right pairs and 502 wrong ones. A source that reports once a day or less never shows a unit moving
#' within a day: give `moving = FALSE` for it.
#'
#' A pair is returned if on some period's days it was there more often than not, or if it is in `pairs`: give the pairs
#' an existing key or label names there, so that one that never meets is told.
#'
#' Distances are on [rb_calc_distance()]'s sphere (haversine), and the bounds are inclusive.
#'
#' @param x,y Data frames or lazy DuckDB tables with an id, `time`, `lon`, `lat` and, by `"score"` unless `min_speed` is
#'   `NULL`, `speed` (knots). Lazy tables must share a connection.
#' @param id_x,id_y The id columns.
#' @param dt_s How close in time, seconds, a y ping must be: 300 by the method `"score"`, 60 by `"days"`.
#' @param dist_m How close in space, metres, it must be for a hit (`"score"`).
#' @param min_speed The speed, knots, from which a ping counts as moving, asked of both feeds; `NULL` counts every ping
#'   (`"score"`; by `"days"` see `moving`).
#' @param period `"day"`, `"week"`, `"month"`, `"quarter"` or `"year"`, or `NULL` for the whole span.
#' @param min_hits The hits a pair needs to be scored (`"score"`).
#' @param pairs Optional pairs to score whatever their hits, e.g. an existing key to be checked: a data frame
#'   with the result's two id columns and, optionally, `period`; without it, a pair is scored in every period its
#'   id_x has pings. By `"days"` a pair is counted in every period, and `period` is not read.
#' @param min_opportunity,min_score When a pair is `strong` (`"score"`).
#' @param method `"score"` (default) or `"days"`, see below.
#' @param kn_max,min_dt_s How far apart two pings of one moment may lie (`"days"`): as far as a vessel goes at `kn_max`
#'   knots in the time between them, or in `min_dt_s` seconds where that is longer.
#' @param moving `TRUE` (the default) counts only the days on which the unit of `x` moved, `FALSE` every day (`"days"`).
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
  min_dt_s = 60,
  moving = TRUE
) {
  method <- match.arg(method)
  if (method == "days" && !is.null(min_speed)) {
    stop(
      "`min_speed` is read by the method \"score\". By \"days\", `moving = TRUE` (the default) counts only the days on ",
      "which the unit of `x` moved, by its own positions.",
      call. = FALSE
    )
  }
  if (!is.logical(moving) || length(moving) != 1 || is.na(moving)) {
    stop("`moving` must be TRUE or FALSE.", call. = FALSE)
  }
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
  fast <- if (is.null(min_speed)) {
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
    FROM ({x_sql}) WHERE {q(id_x)} IS NOT NULL AND time IS NOT NULL{fast}),
  ys AS MATERIALIZED (
    SELECT row_number() OVER () AS rb_i, {q(id_y)} AS rb_idy, time, lon, lat
    FROM ({y_sql}) WHERE {q(id_y)} IS NOT NULL AND time IS NOT NULL{fast}),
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
#   xp   the pings of x; xm the days on which the unit moved: a ping further from the day's first than two pings of one
#        moment may lie apart
#   hd   the pairs and days with a ping of each within reach of the other (the proximity engine)
#   hx   the x pings of those pairs and days, made first, so that a y ping is met on its id and the clock together. As
#        one join DuckDB may meet x and y on the clock alone, where `y` is a join whose size it misjudges: 51 GB spilt
#        on a year of Iceland's pings (2026-12-24)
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
  went <- if (moving) {
    .rb_fill(
      "
  xf AS (SELECT rb_idx, rb_day, arg_min((lon, lat), (time, lon, lat)) AS rb_1 FROM xp GROUP BY ALL),
  xm AS MATERIALIZED (
    SELECT DISTINCT xp.rb_idx, xp.rb_day FROM xp JOIN xf USING (rb_idx, rb_day)
    WHERE {.rb_haversine_sql('rb_1[1]', 'rb_1[2]', 'lon', 'lat')} > {ms * min_dt_s}),"
    )
  } else {
    ""
  }
  .rb_fill(
    "
  WITH xp AS MATERIALIZED (
    SELECT {id_x} AS rb_idx, time, lon, lat, CAST(time AS DATE) AS rb_day, floor(epoch(time) / {dt_s})::BIGINT AS rb_s
    FROM ({x_sql}) WHERE {id_x} IS NOT NULL AND time IS NOT NULL AND lon IS NOT NULL AND lat IS NOT NULL),{went}
  xs AS MATERIALIZED (
    SELECT row_number() OVER () AS rb_i, rb_idx, time, lon, lat, rb_day, rb_s
    FROM xp {if (moving) 'SEMI JOIN xm USING (rb_idx, rb_day)' else ''}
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
  hx AS MATERIALIZED (
    SELECT hd.rb_idy, xb.* FROM hd JOIN xb ON xb.rb_idx = hd.rb_idx AND xb.rb_day = hd.rb_day),
  mo AS (
    SELECT hx.rb_idx, hx.rb_idy, hx.rb_day, hx.rb_i,
           arg_min(
             {.rb_haversine_sql('hx.lon', 'hx.lat', 'ys.lon', 'ys.lat')}
               <= {reach('abs(epoch(ys.time) - epoch(hx.time))')},
             (abs(epoch(ys.time) - epoch(hx.time)), ys.time, ys.lon, ys.lat)) AS rb_in
    FROM hx JOIN ys ON ys.rb_idy = hx.rb_idy AND ys.rb_s = hx.rb_s AND abs(epoch(ys.time) - epoch(hx.time)) <= {dt_s}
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
#' * It says yes to many wrong ones too, so to name a vessel ask for more than a yes. In one year the one with the
#'   largest share of days there, `there / (there + not_there + silent + no_landing)`, where that is more than half,
#'   named 2,787 of the units, 98.1 % of them rightly (96.1 % in the poorest year); the one with the most days there was
#'   right for 86.8 %, as a vessel that lands more often has more days there by chance. Over many years the share
#'   misleads: a boat met on 3 of 3 days beats the unit's own vessel at 1,500 of 1,505. [rb_create_vessel_key()], which
#'   makes the choice, takes the days there less the days not there, and asks for a fewest number of days.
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
#' @seealso [rb_link_vessel_tracks()], the other witness, and [rb_create_vessel_key()], which says from both which
#'   vessel a unit is. [rb_link_trip_landings()] links trips to landings once the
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

# The match is step 3 of fishycode's plan 092 (section 13). Its rule was chosen by trying versions of it on Iceland's
# fleet: against the trial's answer, and with labels hidden or falsified (fishycode's study 2026-12-24-the-match).

#' Create the key of which vessel each tracking unit is, and when
#'
#' A source knows a vessel by a number of its own: a transponder's, an MMSI, a logger's. This says which vessel each
#' such unit is, from two kinds of evidence. **Labels** say it: a vessel number written on the unit, the holder of its call
#' sign or MMSI in a register, each with the day it was stated. **Witnesses** check it, in days there against days not
#' there: was the unit beside the vessel ([rb_link_vessel_tracks()] with `method = "days"`), and in port where the
#' vessel landed ([rb_link_vessel_landings()])? Every unit of `x` gets an answer for all of the time it was heard, with
#' its `basis`; a unit can pass from one vessel to another.
#'
#' # The rule
#'
#' 1. A label holds from the day it was stated until the next one; the first also holds back to the unit's first day.
#' 2. In that time the witnesses look for the vessels that the unit's labels name, period by period. The one that was
#'    there on more days than not is the unit's vessel, and it changes in the period where another of them is first
#'    seen. The witnesses can so correct a label that came late, or that names a vessel that has left. They do it by
#'    whole periods: in the period a label was stated in, the unit changes vessel on the label's day, and a label some
#'    days late leaves the unit's days before it with the vessel before (see below).
#' 3. Before the first and after the last period in which one of them was seen, and in all of the time if none was, the
#'    witnesses may name another vessel: one that was there on more days than not, and on `min_days` or more, from the
#'    first period it is seen in that time to the last. No other unit may have been that vessel's on more days in all of
#'    its time, nor another vessel that unit's: a boat that keeps company with a vessel is not taken for it. To set a
#'    label aside takes more. The time in which the vessel is seen on another unit, one that a label says is its own,
#'    does not count; and by landings, the vessel must also have landed on more of the unit's comings in to port than
#'    not (`no_landing`).
#' 4. Where nobody was seen, the label stands, and `basis` says that it was not confirmed. A unit with no label has no
#'    vessel then.
#'
#' The witnesses are asked in the order they are given, and the first that can say anything about a vessel in a period
#' decides. Give the most direct first: being heard beside comes before a landing.
#'
#' # What to give it
#'
#' One source at a time. Where two sources check each other, begin with the one whose labels are best (usually MMSIs,
#' from a register); then match the other with both witnesses; then the first again (see the examples). In the first
#' round only the landings can speak, and they should name nobody: `min_days = Inf` lets them check labels and no more.
#' A ferry lands no catch, and a boat that uses its port would be taken for it.
#'
#' Give the landings witness as it comes, with its column `no_landing`: a boat that no longer fishes, and comes in to
#' port every day, was there on most days that some other boat landed. With its label right and nothing landed under it,
#' only the days it came in and that other boat landed nothing tell the two apart.
#'
#' Leave out what is not a vessel (a shore station, a net buoy) and labels known to be wrong. Give the labels' pairs as
#' `pairs` to both witnesses, so that a label that is never borne out is told, and leave pings in port out of the first
#' ([rb_flag_ping_port()]).
#'
#' # How well it does
#'
#' On Iceland's units of 2007 to 2026, 688 million pings, a longer rule had named the vessels from the same labels, the
#' register's years and a hand-made list. Of the pings that both name, 99.94 % get the same vessel. Of 864 vessel-years
#' with a logger on board, which no witness used, 855 got the logger's vessel.
#'
#' For a harder test, labels that the witnesses had borne out were hidden or falsified. The shares are of the units'
#' pings:
#'
#' | labels | units | their own vessel | another | nobody |
#' |:--|--:|--:|--:|--:|
#' | hidden on a fifth of the units | 869 | 93.4 % | 2.9 % | 3.7 % |
#' | hidden on every unit of one source | 2,256 | 98.8 % | 0.4 % | 0.8 % |
#' | hidden on every unit of both | 4,318 | 82.3 % | 7.5 % | 10.2 % |
#' | false on a tenth of the units | 423 | 85.0 % | 15.0 % | 0.0 % |
#' | units with two vessels, only the first one's kept | 117 | 90.0 % | 10.0 % | 0.0 % |
#' | units with two vessels, only the last one's kept | 117 | 95.0 % | 5.0 % | 0.0 % |
#'
#' So labels are needed, but not on every unit, and a false or a missing one is mostly found out.
#'
#' `min_days` is the one set value, and it matters only where no label is borne out. With the labels of a fifth of the
#' units hidden, 1 day gives another vessel on 6.1 % of the pings, 5 days on 4.3 %, 10 days on 2.9 %, 20 days on 2.2 %
#' and 40 days on 2.1 %, while the share that is right stays between 92.5 and 93.5 %. A unit heard for a shorter time
#' than `min_days` needs a label. Raise it where an error is worse than a gap. Counting by quarter or by year in place
#' of month agrees as well, to within 0.02 % of the pings.
#'
#' A label some days late costs those days. On the 68 changes of vessel in Iceland's units that a label dates and a
#' witness bears out, labels set 7 days late left 17 of 12.15 million pings with the vessel before, 14 days 831 and 25
#' days 2,924: a unit is mostly off while it changes vessel. Where such days matter, count the witnesses by week.
#'
#' @param x A data frame or lazy DuckDB table with the unit's id and `time`: its pings, or a row for each day it was
#'   heard. Only the first and the last day are read.
#' @param labels A data frame or lazy table with the unit, the vessel and the date the label was stated, one row a
#'   statement, or `NULL` for none. Of two made on one day the later in time holds. The id columns are named as in the
#'   result.
#' @param witnesses A named list of tables, the most direct first, each with the unit, the vessel, `period`, `there` and
#'   `not_there`, and for landings `no_landing`, as the two functions above return them. One table alone may be given as it is. An empty list leaves
#'   the labels unchecked.
#' @param id_x,id_y The id columns of the unit and of the vessel.
#' @param date The column of the statement's date (or time) in `labels`.
#' @param period The period the witnesses were counted by: `"day"`, `"week"`, `"month"`, `"quarter"` or `"year"`. A
#'   change that no label dates is placed at the start of one.
#' @param min_days The fewest days there for the witnesses to name a vessel that no label names. `Inf`: they name none.
#' @return One row for each unit and time with one vessel: the two ids (named as given, with `_x` and `_y` added when
#'   the names are the same; the vessel is `NA` where nobody is named), `d1` and `d2`, its first and last day, and
#'
#' * `basis`: `"label"`, the label holds and was borne out; `"other_label"`, another vessel that a label of the unit
#'   names was; `"witness"`, named by the witnesses alone; `"unchecked"`, the label stands and no witness could say;
#'   `"doubted"`, the label stands against the witnesses; `"none"`, nobody is named;
#' * `there` and `not_there`: the days, by the first witness that could say; and `witness`, its name.
#'
#'   A unit's rows follow each other without a gap. A data frame for data frame `x`, a lazy table for lazy `x`.
#' @seealso [rb_link_vessel_tracks()] and [rb_link_vessel_landings()], the witnesses.
#' @export
#'
#' @examples
#' day <- function(d) as.Date("2024-01-01") + d
#' # unit 7 is heard for a year. Its label says vessel 1; from July on, vessel 2 is there
#' x <- data.frame(unit = 7, time = as.POSIXct(day(c(0, 365)), tz = "UTC"))
#' labels <- data.frame(unit = 7, vid = c(1, 2), date = day(c(0, 300)))
#' landed <- data.frame(
#'   unit = 7,
#'   vid = rep(1:2, each = 12),
#'   period = seq(day(0), by = "month", length.out = 12),
#'   there = c(rep(4, 6), rep(0, 6), rep(0, 6), rep(5, 6)),
#'   not_there = c(rep(0, 6), rep(3, 6), rep(3, 6), rep(0, 6))
#' )
#' rb_create_vessel_key(x, labels, list(landed = landed), "unit", "vid")
#'
#' \dontrun{
#' # two sources that check each other: units with a number of their own, and MMSIs from a register
#' in_key <- dplyr::join_by(mmsi, dplyr::between(day, d1, d2))
#' landed <- rb_link_vessel_landings(ais, landings, "mmsi", "vid", pairs = mmsi_labels)
#' ais_key <- rb_create_vessel_key(ais, mmsi_labels, landed, "mmsi", "vid", min_days = Inf)
#' ais_vid <- dplyr::inner_join(dplyr::mutate(ais, day = as.Date(time)), ais_key, in_key)
#' key <- rb_create_vessel_key(
#'   units,
#'   labels,
#'   list(
#'     beside = rb_link_vessel_tracks(units, ais_vid, "unit", "vid", method = "days", pairs = labels),
#'     landed = rb_link_vessel_landings(units, landings, "unit", "vid", pairs = labels)
#'   ),
#'   id_x = "unit",
#'   id_y = "vid"
#' )
#' }
rb_create_vessel_key <- function(
  x,
  labels = NULL,
  witnesses = list(),
  id_x = "vid",
  id_y = "vid",
  date = "date",
  period = "month",
  min_days = 10
) {
  for (a in c("id_x", "id_y", "date")) {
    v <- get(a)
    if (!is.character(v) || length(v) != 1 || is.na(v)) {
      stop("`", a, "` must be one column name.", call. = FALSE)
    }
  }
  if (is.null(period)) {
    stop("`period` must be the period the witnesses were counted by, not NULL.", call. = FALSE)
  }
  .rb_check_period(period)
  if (!is.numeric(min_days) || length(min_days) != 1 || is.na(min_days)) {
    stop("`min_days` must be one number.", call. = FALSE)
  }
  .rb_check_input(
    x,
    "rb_create_vessel_key",
    also = stats::setNames(id_x, id_x),
    types = c(time = "time")
  )
  if (is.data.frame(witnesses) || inherits(witnesses, "tbl_lazy")) {
    witnesses <- list(witnesses)
  }
  if (is.null(labels) && length(witnesses) == 0) {
    stop("Give `labels`, `witnesses` or both: nothing else says which vessel a unit is.", call. = FALSE)
  }
  out_x <- if (id_x == id_y) paste0(id_x, "_x") else id_x
  out_y <- if (id_x == id_y) paste0(id_y, "_y") else id_y
  if (!is.null(labels)) {
    .rb_need_cols(labels, "labels", c(out_x, out_y, date))
  }
  said <- names(witnesses)
  if (is.null(said)) {
    said <- rep("", length(witnesses))
  }
  said <- ifelse(is.na(said) | said == "", as.character(seq_along(witnesses)), said)
  for (i in seq_along(witnesses)) {
    .rb_need_cols(
      witnesses[[i]],
      paste0("witnesses$", said[i]),
      c(out_x, out_y, "period", "there", "not_there")
    )
  }
  lazy_in <- inherits(x, "tbl_lazy")
  con <- do.call(.rb_con_for, c(list(x, labels), unname(witnesses)))
  .rb_scope()
  q <- function(v) .rb_q(con, v)
  u <- q(out_x)
  v <- q(out_y)
  wit_sql <- vapply(
    seq_along(witnesses),
    function(i) {
      sprintf(
        "SELECT %d AS rb_w, %s AS rb_u, %s AS rb_v, %s AS rb_p, there AS rb_t, not_there AS rb_n, %s AS rb_x FROM (%s)",
        i,
        u,
        v,
        .rb_period_sql(period, "period"),
        if ("no_landing" %in% colnames(witnesses[[i]])) "coalesce(no_landing, 0)" else "0",
        .rb_in_sql(witnesses[[i]], con)
      )
    },
    ""
  )
  lab_sql <- if (is.null(labels)) {
    # no labels: an empty table, of the witnesses' types
    sprintf("SELECT rb_u, rb_v, CAST(NULL AS TIMESTAMP) AS rb_at FROM (%s) WHERE false", wit_sql[1])
  } else {
    sprintf(
      "SELECT %s AS rb_u, %s AS rb_v, CAST(%s AS TIMESTAMP) AS rb_at FROM (%s)",
      u,
      v,
      q(date),
      .rb_in_sql(labels, con)
    )
  }
  if (length(witnesses) == 0) {
    wit_sql <- sprintf(
      "SELECT 1 AS rb_w, rb_u, rb_v, CAST(NULL AS DATE) AS rb_p, 0 AS rb_t, 0 AS rb_n, 0 AS rb_x FROM (%s) WHERE false",
      lab_sql
    )
  }
  wit_sql <- paste(wit_sql, collapse = "\n    UNION ALL ")
  fewest <- if (is.infinite(min_days)) "CAST('Infinity' AS DOUBLE)" else min_days
  witness <- if (length(said) == 0) {
    "CAST(NULL AS VARCHAR)"
  } else {
    paste0(
      "CASE rb_w ",
      paste(sprintf("WHEN %d THEN %s", seq_along(said), as.character(DBI::dbQuoteString(con, said))), collapse = " "),
      " END"
    )
  }
  # Which of two pairs was there more, net of the days not there; the lower id where they are alike
  more <- function(id) .rb_fill("(o.rb_net > c.rb_net OR (o.rb_net = c.rb_net AND o.{id} < c.{id}))")
  # un the units, their first and last day; lb the labels, nm the pairs they name; st the stretches, a label each
  # ev the evidence by period, one row a witness; es the same, in its stretch: the one the period begins in, or the next
  #    if that begins within the period and says so. It is the large one, so it alone is kept, and in 8-byte numbers
  # lt the time in a stretch when a vessel the labels name is seen; op the evidence outside it, where another may be
  #    named
  # ow, oo a pair's own time by a witness, of all the evidence and of op
  # tk the time a vessel is seen on a unit that a label says is its own; oq the evidence of op outside it, for units with
  #    a label; oc a pair's own time in oq; cw the pairs of it that the witnesses may name
  # sn the vessel seen in each period
  # pc a stretch's pieces: each vessel from the period it is first seen, the first from the start; or the label
  # ky neighbours that are one vessel, joined
  sql <- .rb_fill(
    "
  WITH un AS MATERIALIZED (
    SELECT {q(id_x)} AS rb_u, min(CAST(time AS DATE)) AS rb_a, max(CAST(time AS DATE)) AS rb_b
    FROM ({.rb_in_sql(x, con)}) WHERE {q(id_x)} IS NOT NULL AND time IS NOT NULL GROUP BY 1),
  lb AS MATERIALIZED (
    SELECT rb_u, rb_v, rb_at, rb_a, rb_b, CAST(rb_at AS DATE) > rb_b AS rb_late
    FROM ({lab_sql}) JOIN un USING (rb_u) WHERE rb_v IS NOT NULL AND rb_at IS NOT NULL),
  nm AS MATERIALIZED (SELECT DISTINCT rb_u, rb_v FROM lb),
  l1 AS (
    SELECT rb_u, rb_v, rb_a, rb_b, rb_d
    FROM (SELECT *, CASE WHEN rb_late THEN rb_a ELSE greatest(CAST(rb_at AS DATE), rb_a) END AS rb_d
          FROM lb QUALIFY NOT rb_late OR bool_and(rb_late) OVER (PARTITION BY rb_u))
    QUALIFY row_number() OVER (
      PARTITION BY rb_u, rb_d ORDER BY CASE WHEN rb_late THEN -epoch(rb_at) ELSE epoch(rb_at) END DESC, rb_v) = 1),
  l2 AS (SELECT * FROM l1 QUALIFY rb_v IS DISTINCT FROM lag(rb_v) OVER (PARTITION BY rb_u ORDER BY rb_d)),
  st AS MATERIALIZED (
    SELECT rb_u, rb_v, CASE WHEN row_number() OVER w = 1 THEN rb_a ELSE rb_d END AS rb_d1,
           coalesce(lead(rb_d) OVER w - 1, rb_b) AS rb_d2
    FROM l2 WINDOW w AS (PARTITION BY rb_u ORDER BY rb_d)
    UNION ALL SELECT rb_u, NULL, rb_a, rb_b FROM un WHERE rb_u NOT IN (SELECT rb_u FROM nm)),
  ev AS (
    SELECT rb_w, rb_u, rb_v, rb_p, CAST(sum(rb_t) AS DOUBLE) AS rb_t, CAST(sum(rb_n) AS DOUBLE) AS rb_n,
           CAST(sum(rb_x) AS DOUBLE) AS rb_x, any_value(greatest(rb_p, rb_a)) AS rb_at
    FROM ({wit_sql}) JOIN un USING (rb_u)
    WHERE rb_v IS NOT NULL AND rb_p <= rb_b AND rb_p + INTERVAL 1 {period} > rb_a
    GROUP BY rb_w, rb_u, rb_v, rb_p HAVING sum(rb_t) + sum(rb_n) + sum(rb_x) > 0),
  es AS MATERIALIZED (
    SELECT e.*, coalesce(n.rb_d1, s.rb_d1) AS rb_d1, coalesce(n.rb_d2, s.rb_d2) AS rb_d2
    FROM ev e JOIN st s ON s.rb_u = e.rb_u AND e.rb_at BETWEEN s.rb_d1 AND s.rb_d2
              LEFT JOIN st n ON n.rb_u = e.rb_u AND n.rb_v = e.rb_v AND n.rb_d1 = s.rb_d2 + 1
                             AND n.rb_d1 < e.rb_p + INTERVAL 1 {period}),
  lt AS MATERIALIZED (
    SELECT rb_u, rb_d1, min(rb_p) AS rb_p1, max(rb_p) AS rb_p2
    FROM es SEMI JOIN nm USING (rb_u, rb_v) WHERE rb_t > rb_n GROUP BY rb_u, rb_d1),
  op AS MATERIALIZED (
    SELECT es.* FROM es LEFT JOIN lt USING (rb_u, rb_d1)
    WHERE lt.rb_p1 IS NULL OR rb_p < lt.rb_p1 OR rb_p > lt.rb_p2),
  ow AS MATERIALIZED ({.rb_own_sql('es')}),
  oo AS MATERIALIZED ({.rb_own_sql('op')}),
  tk AS MATERIALIZED (SELECT rb_v, rb_p1, rb_p2 FROM ow SEMI JOIN nm USING (rb_u, rb_v)),
  oq AS MATERIALIZED (
    SELECT * FROM op WHERE rb_u NOT IN (SELECT rb_u FROM nm)
      OR NOT EXISTS (SELECT 1 FROM tk WHERE tk.rb_v = op.rb_v AND op.rb_p BETWEEN tk.rb_p1 AND tk.rb_p2)),
  oc AS MATERIALIZED ({.rb_own_sql('oq')}),
  cw AS MATERIALIZED (
    SELECT * FROM oc c
    WHERE rb_t >= {fewest} AND (rb_u, rb_v) NOT IN (SELECT (rb_u, rb_v) FROM nm)
      AND NOT EXISTS (
        SELECT 1 FROM ow o WHERE o.rb_v = c.rb_v AND o.rb_w = c.rb_w AND o.rb_u <> c.rb_u
          AND o.rb_p1 <= c.rb_p1 AND o.rb_p2 >= c.rb_p2 AND {more('rb_u')})
      AND NOT EXISTS (
        SELECT 1 FROM oo o WHERE o.rb_u = c.rb_u AND o.rb_w <= c.rb_w AND o.rb_v <> c.rb_v
          AND o.rb_p1 <= c.rb_p1 AND o.rb_p2 >= c.rb_p2 AND (o.rb_w < c.rb_w OR {more('rb_v')}))),
  sn AS MATERIALIZED (
    SELECT rb_u, rb_v, rb_p, rb_d1, rb_d2
    FROM (SELECT es.*, true AS rb_l FROM es SEMI JOIN nm USING (rb_u, rb_v)
          UNION ALL SELECT oq.*, false FROM oq SEMI JOIN cw USING (rb_u, rb_v, rb_w))
    WHERE rb_t > rb_n
    QUALIFY row_number() OVER (PARTITION BY rb_u, rb_p ORDER BY rb_w, rb_t - rb_n DESC, rb_l DESC, rb_v) = 1),
  pc AS (
    SELECT rb_u, rb_v, rb_s, CASE WHEN row_number() OVER w = 1 THEN rb_s ELSE rb_from END AS rb_d1,
           coalesce(lead(rb_from) OVER w - 1, rb_d2) AS rb_d2
    FROM (SELECT rb_u, rb_v, rb_d1 AS rb_s, rb_d2, greatest(rb_p, rb_d1) AS rb_from
          FROM sn QUALIFY rb_v IS DISTINCT FROM lag(rb_v) OVER (PARTITION BY rb_u, rb_d1 ORDER BY rb_p))
    WINDOW w AS (PARTITION BY rb_u, rb_s ORDER BY rb_from)
    UNION ALL SELECT rb_u, rb_v, rb_d1, rb_d1, rb_d2 FROM st ANTI JOIN sn USING (rb_u, rb_d1)),
  ky AS MATERIALIZED (
    SELECT rb_u, rb_v, min(rb_d1) AS rb_d1, max(rb_d2) AS rb_d2, bool_or(rb_said) AS rb_said
    FROM (SELECT *, sum(rb_new) OVER (PARTITION BY rb_u ORDER BY rb_d1) AS rb_g
          FROM (SELECT pc.rb_u, pc.rb_v, pc.rb_d1, pc.rb_d2, coalesce(pc.rb_v = st.rb_v, false) AS rb_said,
                       CASE WHEN lag(pc.rb_d1) OVER w IS NULL OR pc.rb_v IS DISTINCT FROM lag(pc.rb_v) OVER w
                            THEN 1 ELSE 0 END AS rb_new
                FROM pc JOIN st ON st.rb_u = pc.rb_u AND st.rb_d1 = pc.rb_s
                WINDOW w AS (PARTITION BY pc.rb_u ORDER BY pc.rb_d1)))
    GROUP BY rb_u, rb_v, rb_g),
  dy AS (
    SELECT ky.rb_u, ky.rb_d1, es.rb_w, sum(rb_t) AS rb_t, sum(rb_n) AS rb_n
    FROM ky JOIN es ON es.rb_u = ky.rb_u AND es.rb_v = ky.rb_v
                   AND es.rb_p <= ky.rb_d2 AND es.rb_p + INTERVAL 1 {period} > ky.rb_d1
    GROUP BY ky.rb_u, ky.rb_d1, es.rb_w HAVING sum(rb_t) + sum(rb_n) > 0
    QUALIFY row_number() OVER (PARTITION BY ky.rb_u, ky.rb_d1 ORDER BY es.rb_w) = 1)
  SELECT rb_u AS {u}, rb_v AS {v}, rb_d1 AS d1, rb_d2 AS d2,
         CASE WHEN rb_v IS NULL THEN 'none'
              WHEN (rb_u, rb_v) NOT IN (SELECT (rb_u, rb_v) FROM nm) THEN 'witness'
              WHEN rb_t IS NULL THEN 'unchecked'
              WHEN rb_t <= rb_n THEN 'doubted'
              WHEN rb_said THEN 'label' ELSE 'other_label' END AS basis,
         rb_t AS there, rb_n AS not_there, {witness} AS witness
  FROM ky LEFT JOIN dy USING (rb_u, rb_d1)"
  )
  .rb_out(con, sql, lazy_in, by = c(out_x, "d1"), given = x)
}

# A pair's own time by a witness, from the first period it is seen there to the last, and in it the days there and the
# days there less those not there (rb_create_vessel_key()). Where the unit has labels, another vessel than theirs is left
# out if the unit came in without its landing (rb_x) as often as with one: it only lands in the port the unit uses.
.rb_own_sql <- function(ev) {
  sprintf(
    "
    SELECT rb_u, rb_v, rb_w, rb_p1, rb_p2, sum(rb_t) AS rb_t, sum(rb_t) - sum(rb_n) AS rb_net
    FROM (SELECT rb_u, rb_v, rb_w, min(rb_p) AS rb_p1, max(rb_p) AS rb_p2 FROM %1$s WHERE rb_t > rb_n GROUP BY ALL)
         JOIN %1$s USING (rb_u, rb_v, rb_w)
    WHERE rb_p BETWEEN rb_p1 AND rb_p2
    GROUP BY rb_u, rb_v, rb_w, rb_p1, rb_p2
    HAVING sum(rb_t) > sum(rb_n) AND (sum(rb_t) > sum(rb_x) OR rb_u NOT IN (SELECT rb_u FROM nm)
                                      OR (rb_u, rb_v) IN (SELECT (rb_u, rb_v) FROM nm))",
    ev
  )
}

#' Put the vessel on the pings
#'
#' Joins a dated key of ids to vessels onto the pings: each ping gets the vessel its id had at that time. A ping whose
#' id the key does not hold then keeps its row, with no vessel, and is said to have none.
#'
#' The key has a row for each stretch of time an id was one vessel, as [rb_create_vessel_key()] makes it: an id, the
#' vessel, and the first and last day. With dates both days are whole and inside the stretch. With date-times the
#' stretch runs from `from` up to, but not at, `to`, so that one may begin where another ends. A missing `from` or `to`
#' is an open end. A list with no dates, `from = NULL` and `to = NULL`, holds at all times, and then a ping needs no
#' time.
#'
#' Two rows of the key that give one id at the same time would double its pings. The key is checked for it first, and
#' refused.
#'
#' @param x A data frame or lazy DuckDB table of pings, with the id and `time`. It may not have the vessel's column yet.
#' @param key The key: a data frame or lazy table.
#' @param by The id the two are joined by: one name or more, or `c(name_in_x = "name_in_key")` where they differ.
#' @param from,to The key's columns with the first and last day of a stretch, dates or date-times. `NULL`, both, for a
#'   key with no dates.
#' @param vid The key's vessel column. The pings get it under the same name.
#' @param basis The key's column that says what each stretch rests on. It is used if the key has it.
#' @param time The time column of `x`.
#' @return `x`, the same type and the same rows, with the vessel (`vid`) and `vessel_basis`: the key's own basis, or
#'   `"key"` where it gives none; `"none"` where no row of the key covers the ping. A stretch the key knows to be no
#'   vessel's gives no vessel, and the key's basis if it has one.
#' @seealso [rb_create_vessel_key()], which makes the key.
#' @export
#' @examples
#' t0 <- as.POSIXct("2024-03-01 06:00:00", tz = "UTC")
#' pings <- data.frame(mmsi = c(1, 1, 2), time = t0 + 86400 * c(0, 9, 0))
#' # the transponder moved from vessel 10 to vessel 20 on 5 March
#' key <- data.frame(
#'   mmsi = 1,
#'   vid = c(10L, 20L),
#'   d1 = as.Date(c("2024-01-01", "2024-03-05")),
#'   d2 = as.Date(c("2024-03-04", NA))
#' )
#' rb_add_vessel(pings, key, by = "mmsi")
rb_add_vessel <- function(
  x,
  key,
  by,
  from = "d1",
  to = "d2",
  vid = "vid",
  basis = "basis",
  time = "time"
) {
  if (!is.character(by) || length(by) == 0 || anyNA(by)) {
    rlang::abort("`by` must name the id column, or columns, the pings and the key are joined by.")
  }
  if (is.null(from) != is.null(to)) {
    rlang::abort("Give both `from` and `to`, or `NULL` for both: a key with no dates.")
  }
  by_x <- if (is.null(names(by))) by else ifelse(names(by) == "", by, names(by))
  by_k <- unname(by)
  dated <- !is.null(from)
  proto <- .rb_check_input(
    x,
    "rb_add_vessel",
    also = stats::setNames(by_x, by_x),
    cols = if (dated) c(time = time) else c(time = by_x[1]),
    types = if (dated) c(time = "time") else character(0),
    fresh = TRUE
  )
  if (vid %in% names(proto)) {
    rlang::abort(c(
      sprintf("`x` already has a column `%s`.", vid),
      i = "Rename it, and name it in `by` if it is the id."
    ))
  }
  .rb_need_cols(key, "key", c(by_k, vid, from, to))
  k_proto <- if (inherits(key, "tbl_lazy")) dplyr::collect(utils::head(key, 0)) else key[0, ]
  day <- FALSE
  if (dated) {
    # a column of nothing but NA is logical in R: every stretch is open at that end
    is_open <- vapply(c(from, to), function(n) is.logical(k_proto[[n]]), NA)
    is_day <- is_open | vapply(c(from, to), function(n) inherits(k_proto[[n]], "Date"), NA)
    is_time <- is_open | vapply(c(from, to), function(n) inherits(k_proto[[n]], "POSIXct"), NA)
    if (!all(is_day) && !all(is_time)) {
      rlang::abort(sprintf("The key's `%s` and `%s` must both be dates, or both date-times.", from, to))
    }
    day <- all(is_day)
  }
  lazy_in <- inherits(x, "tbl_lazy")
  con <- .rb_con_for(x, key)
  .rb_scope()
  given <- x
  if (!lazy_in) {
    x <- .rb_with_rid(x)
  }
  q <- function(n) .rb_q(con, n)
  k_id <- paste0("rb_k", seq_along(by_k))
  end_sql <- function(n) {
    if (is.logical(k_proto[[n]])) sprintf("CAST(NULL AS %s)", if (day) "DATE" else "TIMESTAMP") else q(n)
  }
  k_sql <- sprintf(
    "SELECT %s, %s AS rb_vid, %s AS rb_basis, %s FROM (%s)",
    paste(sprintf("%s AS %s", q(by_k), k_id), collapse = ", "),
    q(vid),
    if (basis %in% names(k_proto)) sprintf("CAST(%s AS VARCHAR)", q(basis)) else "CAST(NULL AS VARCHAR)",
    if (dated) {
      sprintf("%s AS rb_from, %s AS rb_to", end_sql(from), end_sql(to))
    } else {
      "NULL AS rb_from, NULL AS rb_to"
    },
    .rb_in_sql(key, con)
  )
  # Sorted by their start, two rows of an id that overlap anywhere have two neighbours that do
  clash <- if (!dated) {
    "rb_i > 1"
  } else {
    sprintf(
      "(rb_from > rb_to) OR (rb_i > 1 AND (rb_from IS NULL OR rb_last IS NULL OR rb_from %s rb_last))",
      if (day) "<=" else "<"
    )
  }
  ids <- paste(k_id, collapse = ", ")
  bad <- DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT %s, count(*) OVER () AS rb_n FROM (
         SELECT *, row_number() OVER w AS rb_i, lag(rb_to) OVER w AS rb_last FROM (%s) WHERE %s
         WINDOW w AS (PARTITION BY %s ORDER BY rb_from NULLS FIRST, rb_to NULLS LAST))
       WHERE %s ORDER BY %s LIMIT 1",
      ids,
      k_sql,
      paste(k_id, "IS NOT NULL", collapse = " AND "),
      ids,
      clash,
      ids
    )
  )
  if (nrow(bad) > 0) {
    rlang::abort(c(
      "The key gives an id twice at one time, or a stretch that ends before it begins.",
      x = sprintf(
        "%s of its rows; the first is of %s.",
        format(bad$rb_n, scientific = FALSE),
        paste(sprintf("`%s` %s", by_k, vapply(k_id, function(n) format(bad[[n]]), "")), collapse = ", ")
      ),
      i = "Each id may have one row for each stretch of time, and the stretches may not overlap."
    ))
  }
  # An open end is a day before, or after, all others. With `IS NULL OR` in its place DuckDB compared every ping with
  # every row of the key: 63 s where this takes a tenth of a second (2.2 million pings, 2026-12-27)
  never <- function(v) sprintf("CAST('%s' AS %s)", v, if (day) "DATE" else "TIMESTAMP")
  at <- if (day) sprintf("CAST(p.%s AS DATE)", q(time)) else sprintf("p.%s", q(time))
  on <- c(
    sprintf("k.%s = p.%s", k_id, q(by_x)),
    if (dated) {
      c(
        sprintf("%s >= coalesce(k.rb_from, %s)", at, never("-infinity")),
        sprintf("%s %s coalesce(k.rb_to, %s)", at, if (day) "<=" else "<", never("infinity"))
      )
    }
  )
  sql <- sprintf(
    "SELECT p.*, k.rb_vid AS %s,
       CASE WHEN k.%s IS NULL THEN 'none' ELSE coalesce(k.rb_basis, CASE WHEN k.rb_vid IS NULL THEN 'none' ELSE 'key' END)
       END AS vessel_basis
     FROM (%s) p LEFT JOIN (%s) k ON %s",
    q(vid),
    k_id[1],
    .rb_in_sql(x, con),
    k_sql,
    paste(on, collapse = " AND ")
  )
  .rb_out(con, sql, lazy_in, given = given, rid = ".rb_rid")
}
