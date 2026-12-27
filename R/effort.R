# effort.R — step 5 of the fishing-activity flow: the effort each ping stands for.
#
# fishycode plan 013, item 1 (2026-10-14). Effort is computed for every ping, fishing or not: the approaches to
# "is it fishing?" stand side by side as columns (the window, the speed range, the per-unit choice), and a
# summary picks its approach by filtering on that column. Tier 2: one DuckDB query; a data frame is registered
# and the result collected, a lazy table stays lazy. The first function to check its input against the step
# registry (registry.R).

#' Give each ping the effort it stands for
#'
#' Step 5 of the flow. Every ping gets the time it stands for (`hours`), that time times the vessel's engine
#' power (`kw_hours`) and, where the gear's width is known, the area its gear sweeps in that time (`pressure`).
#' This is done for every ping, fishing or not. Each approach to whether a ping is fishing is a column of its
#' own, so the effort of one approach is the sum over the pings that column calls fishing:
#' `pings |> dplyr::filter(fishing) |> dplyr::summarise(hours = sum(hours, na.rm = TRUE))`.
#'
#' A ping stands for the interval to the vessel's next ping (`interval = "next"`) or since its previous one
#' (`"previous"`, the ICES VMS data call's choice), within the vessel and the `by` groups (e.g. the voyage, so
#' an interval never spans a port call). An interval longer than `max_interval_s` is capped at it or dropped
#' (`long`); one shorter than `min_interval_s` is dropped. The first or last ping of a group has no interval.
#'
#' The ICES VMS data call counts otherwise, and no setting here gives its hours (its scripts of 2026, read by fishycode):
#' a ping less than 5 minutes after the vessel's previous one is taken out first; the first ping of a trip gets the
#' interval ahead, which the second ping gets as well; an interval over 4 hours counts as 8 hours, whatever its length;
#' and the only ping of a trip counts as 4.
#'
#' `pressure` is the swept area of towed gear: hours × speed × width. It is what the gear sweeps if it is
#' fishing, so sum it over fishing pings only. Pressure for static gear (quantity × soak) is not built yet.
#'
#' Missing inputs are not errors (the flow gives the same columns at every data resolution): with no engine
#' power `kw_hours` is `NA`; with no `width` `pressure` is `NA`.
#'
#' @param pings A data frame or lazy DuckDB table with `vid` and `time`; all its columns are kept.
#' @param vessels Optional data frame or lazy table with the `vessel_by` columns and the engine power (`kw`,
#'   kilowatts). `NULL` takes `kw` from `pings` if it is there.
#' @param by Further columns an interval may not cross, e.g. `"voyage"`.
#' @param interval `"next"` (the default) or `"previous"`.
#' @param max_interval_s,long The longest interval a ping stands for, in seconds, and what happens to a
#'   longer one: `"cap"` (the default) or `"drop"`. `Inf`: no limit.
#' @param min_interval_s Shorter intervals are dropped; 0 (the default) keeps them all.
#' @param kw The engine power column, in `vessels` or in `pings`.
#' @param vessel_by The columns `vessels` is joined by.
#' @param width Optional column of `pings` with the towed gear's width, metres. `NULL`: no pressure.
#' @param speed The speed column, knots; used with `width`.
#' @param vid,time The vessel and time columns.
#' @return `pings` with `hours`, `kw_hours`, `pressure` (km²), `pressure_unit` (`"km2"` where there is a
#'   pressure), `interval_flag` (`NA`, or `"edge"`, `"capped"`, `"dropped_long"`, `"dropped_short"`) and
#'   `effort_basis` (`"derived"`, or `"none"` where there are no hours): the same type, the same rows.
#' @export
#' @examples
#' t0 <- as.POSIXct("2024-03-01 06:00:00", tz = "UTC")
#' pings <- tibble::tibble(
#'   vid = 1L,
#'   time = t0 + c(0, 600, 1200, 12000),
#'   speed = c(3.2, 3.0, 3.4, 9.8),
#'   fishing = c(TRUE, TRUE, FALSE, FALSE),
#'   width = 60
#' )
#' vessels <- tibble::tibble(vid = 1L, kw = 1000)
#' e <- rb_add_effort(pings, vessels, width = "width")
#' e[, c("time", "hours", "kw_hours", "pressure", "interval_flag")]
#' # the effort of the pings called fishing
#' sum(e$hours[e$fishing])
rb_add_effort <- function(
  pings,
  vessels = NULL,
  by = NULL,
  interval = c("next", "previous"),
  max_interval_s = 7200,
  long = c("cap", "drop"),
  min_interval_s = 0,
  kw = "kw",
  vessel_by = "vid",
  width = NULL,
  speed = "speed",
  vid = "vid",
  time = "time"
) {
  interval <- match.arg(interval)
  long <- match.arg(long)
  for (a in c("max_interval_s", "min_interval_s")) {
    v <- get(a)
    if (!is.numeric(v) || length(v) != 1 || is.na(v) || v < 0) {
      rlang::abort(sprintf("`%s` must be one number of seconds, 0 or more.", a))
    }
  }
  if (is.infinite(min_interval_s)) {
    rlang::abort("`min_interval_s` must be finite: no interval is that long.")
  }
  also <- c(
    stats::setNames(by, by),
    if (!is.null(width)) c(width = width, speed = speed)
  )
  proto <- .rb_check_input(
    pings,
    "rb_add_effort",
    cols = c(vid = vid, time = time),
    also = also,
    types = c(
      time = "time",
      if (!is.null(width)) c(width = "numeric", speed = "numeric")
    ),
    fresh = TRUE
  )
  lazy_in <- inherits(pings, "tbl_lazy")
  con <- .rb_con_for(pings, vessels)
  .rb_scope()
  given <- pings
  if (!lazy_in) {
    pings <- .rb_with_rid(pings)
  }
  q <- function(x) .rb_q(con, x)
  p_sql <- .rb_in_sql(pings, con)

  # engine power: from the vessels, from the pings, or none
  if (!is.null(vessels)) {
    if (kw %in% names(proto)) {
      rlang::abort(
        c(
          sprintf("`pings` and `vessels` both have a column `%s`.", kw),
          i = "Drop one of them: the engine power is taken from one table only."
        )
      )
    }
    v_proto <- if (inherits(vessels, "tbl_lazy")) {
      dplyr::collect(utils::head(vessels, 0))
    } else {
      vessels[0, ]
    }
    miss <- setdiff(c(vessel_by, kw), names(v_proto))
    if (length(miss) > 0) {
      rlang::abort(c(
        "`vessels` must have the join columns and the engine power.",
        x = sprintf("Missing: %s.", paste0("`", miss, "`", collapse = ", "))
      ))
    }
    miss <- setdiff(vessel_by, names(proto))
    if (length(miss) > 0) {
      rlang::abort(c(
        "`pings` must have the columns `vessels` is joined by.",
        x = sprintf("Missing: %s.", paste0("`", miss, "`", collapse = ", "))
      ))
    }
    v_sql <- .rb_in_sql(vessels, con)
    on <- paste(
      sprintf("v.%s = p.%s", q(vessel_by), q(vessel_by)),
      collapse = " AND "
    )
    kw_join <- sprintf(
      "LEFT JOIN (SELECT %s, %s AS rb_kw FROM (%s)) v ON %s",
      paste(q(vessel_by), collapse = ", "),
      q(kw),
      v_sql,
      on
    )
    kw_sel <- "v.rb_kw"
  } else {
    kw_join <- ""
    kw_sel <- if (kw %in% names(proto)) {
      sprintf("CAST(p.%s AS DOUBLE)", q(kw))
    } else {
      "CAST(NULL AS DOUBLE)"
    }
  }

  part <- paste0("p.", q(c(vid, by)), collapse = ", ")
  tm <- q(time)
  dt <- if (interval == "next") {
    sprintf(
      "epoch(lead(p.%s) OVER (PARTITION BY %s ORDER BY p.%s) - p.%s)",
      tm,
      part,
      tm,
      tm
    )
  } else {
    sprintf(
      "epoch(p.%s - lag(p.%s) OVER (PARTITION BY %s ORDER BY p.%s))",
      tm,
      tm,
      part,
      tm
    )
  }
  # no limit is no comparison: R's Inf is not a number in SQL
  too_long <- if (is.infinite(max_interval_s)) "false" else sprintf("rb_dt > %s", max_interval_s)
  over <- if (long == "cap" && is.finite(max_interval_s)) sprintf("%s / 3600.0", max_interval_s) else "NULL"
  over_flag <- if (long == "cap") "'capped'" else "'dropped_long'"
  press <- if (is.null(width)) {
    "CAST(NULL AS DOUBLE)"
  } else {
    # knots × 1.852 = km/h; × hours = km; × width / 1000 = km²
    sprintf("d.hours * d.%s * 1.852 * d.%s / 1000.0", q(speed), q(width))
  }
  sql <- .rb_fill(
    "
  WITH d0 AS (SELECT p.*, {dt} AS rb_dt, {kw_sel} AS rb_kw FROM ({p_sql}) p {kw_join}),
  d AS (SELECT d0.*,
          CASE WHEN rb_dt IS NULL OR rb_dt < {min_interval_s} THEN NULL
               WHEN {too_long} THEN {over}
               ELSE rb_dt / 3600.0 END AS hours,
          CASE WHEN rb_dt IS NULL THEN 'edge'
               WHEN rb_dt < {min_interval_s} THEN 'dropped_short'
               WHEN {too_long} THEN {over_flag} END AS interval_flag
        FROM d0)
  SELECT d.* EXCLUDE (rb_dt, rb_kw, hours, interval_flag),
         d.hours,
         d.hours * d.rb_kw AS kw_hours,
         {press} AS pressure,
         CASE WHEN ({press}) IS NOT NULL THEN 'km2' END AS pressure_unit,
         d.interval_flag,
         CASE WHEN d.hours IS NULL THEN 'none' ELSE 'derived' END AS effort_basis
  FROM d"
  )
  .rb_out(con, sql, lazy_in, by = c(vid, time), given = given, rid = ".rb_rid")
}

#' Count days at sea or days of fishing
#'
#' Counts the days of a table of voyages, hauls or fishing pings, by a way of counting that is named in the call and in
#' the answer. What the days are of is what the table holds: voyages give days at sea, hauls or the pings called
#' fishing give fishing days.
#'
#' `method = "periods"` counts the periods of 24 hours that each row begins, from its start: a voyage of 25 hours is two
#' days, one of three hours is one. `"dates"` counts the calendar dates it touches: a voyage from 22:00 to 02:00 is two.
#' The two differ for the same voyages, and each differs from the hours divided by 24. A date is counted once for a
#' vessel within each group of `by`, so with `by = "vid"` two trips on one date are one day, and with the voyage in `by`
#' they are two. A period belongs to its row, so two trips are always two.
#'
#' Where `by` holds more than the vessel and its voyages, a gear or a rectangle say, a vessel may be in two groups on
#' one date. `split` says what becomes of the day. `"none"`: it counts in each, and the groups cannot be added up.
#' `"equal"`: it is shared equally among them. `"hours"`: it is shared by the hours in each. Shared days add up to the
#' vessels' days.
#'
#' The dates are those of UTC. For local dates, shift the times before the call.
#'
#' @param x A data frame or lazy DuckDB table with a row for each voyage, haul or ping.
#' @param method `"periods"` or `"dates"`.
#' @param by The columns the days are counted by. `NULL` gives one number for the whole table.
#' @param split With `"dates"`: `"none"` (the default), `"equal"` or `"hours"`.
#' @param hours With `split = "hours"` and no `end`: the column with the hours each row stands for, as
#'   [rb_add_effort()] gives them. With an `end` the hours are the row's own on that date.
#' @param vid The vessel column.
#' @param start,end The columns with the start and end of each row, date-times. `end = NULL`: each row is a moment, as a
#'   ping is, and only its date can be counted.
#' @return A table with the columns of `by`, the `days`, `n_no_day`, the number of rows that could not be counted (no
#'   vessel, a time missing, or an end before the start), and `days_basis`, the method.
#' @export
#' @examples
#' t0 <- as.POSIXct("2024-03-01 22:00:00", tz = "UTC")
#' voyages <- data.frame(vid = 1L, voyage = 1:2, start = t0 + 3600 * c(0, 10), end = t0 + 3600 * c(4, 40))
#' rb_create_effort_days(voyages, "periods")
#' rb_create_effort_days(voyages, "dates")
#' # fishing days, from the pings called fishing
#' pings <- data.frame(vid = 1L, time = t0 + 3600 * 0:5, gear = c("a", "a", "a", "a", "b", "b"))
#' rb_create_effort_days(pings, "dates", by = "gear", split = "equal", start = "time", end = NULL)
rb_create_effort_days <- function(
  x,
  method = c("periods", "dates"),
  by = "vid",
  split = c("none", "equal", "hours"),
  hours = NULL,
  vid = "vid",
  start = "start",
  end = "end"
) {
  if (missing(method)) {
    rlang::abort(c(
      "Say how the days are counted.",
      i = "`method = \"periods\"`: the periods of 24 hours each row begins. `\"dates\"`: the calendar dates it touches."
    ))
  }
  method <- match.arg(method)
  split <- match.arg(split)
  if (method == "periods" && is.null(end)) {
    rlang::abort("Periods of 24 hours need an `end`; a moment has only its date.")
  }
  if (method == "periods" && split != "none") {
    rlang::abort("`split` goes with `method = \"dates\"`: a period belongs to one row, so there is nothing to share.")
  }
  if (split == "hours" && is.null(end) && is.null(hours)) {
    rlang::abort("To share a day by hours, name the `hours` column or give an `end`.")
  }
  use_hours <- split == "hours" && is.null(end)
  .rb_check_input(
    x,
    "rb_create_effort_days",
    cols = c(vid = vid, start = start),
    also = c(
      if (!is.null(end)) c(end = end),
      if (use_hours) c(hours = hours),
      stats::setNames(by, by)
    ),
    types = c(start = "time", if (!is.null(end)) c(end = "time"), if (use_hours) c(hours = "numeric"))
  )
  own <- intersect(by, c("days", "n_no_day", "days_basis"))
  if (length(own) > 0) {
    rlang::abort(sprintf("`by` may not hold `%s`, a column of the answer.", own[1]))
  }
  lazy_in <- inherits(x, "tbl_lazy")
  con <- .rb_con_for(x)
  .rb_scope()
  q <- function(n) .rb_q(con, n)
  g <- if (length(by) > 0) paste0("rb_g", seq_along(by)) else character(0)
  lst <- function(...) paste(c(...), collapse = ", ")
  e <- if (is.null(end)) q(start) else q(end)
  # rb_ok: a row that can be counted. An end at midnight is the end of the day before
  base <- sprintf(
    "SELECT %s, %s AS rb_v, CAST(%s AS TIMESTAMP) AS rb_s, CAST(%s AS TIMESTAMP) AS rb_e, %s AS rb_h,
       coalesce(%s IS NOT NULL AND %s >= %s, false) AS rb_ok FROM (%s)",
    lst(if (length(by) > 0) sprintf("%s AS %s", q(by), g), "1 AS rb_one"),
    q(vid),
    q(start),
    e,
    if (use_hours) sprintf("CAST(%s AS DOUBLE)", q(hours)) else "CAST(NULL AS DOUBLE)",
    q(vid),
    e,
    q(start),
    .rb_in_sql(x, con)
  )
  counted <- if (method == "periods") {
    "SELECT {gg} sum(greatest(1, ceil(epoch(rb_e - rb_s) / 86400.0))) AS rb_days FROM b WHERE rb_ok GROUP BY ALL"
  } else {
    "SELECT {gg} sum(rb_share) AS rb_days FROM (
       SELECT *, {share} AS rb_share FROM (
         SELECT {gg} rb_v, rb_d, sum(coalesce(CASE WHEN {moment} THEN rb_h
             ELSE epoch(least(rb_e, rb_d + INTERVAL 1 DAY) - greatest(rb_s, CAST(rb_d AS TIMESTAMP))) / 3600.0 END, 0)) AS rb_w
         FROM (SELECT *, CAST(unnest(generate_series(date_trunc('day', rb_s),
                 date_trunc('day', CASE WHEN rb_e > rb_s THEN rb_e - INTERVAL 1 MICROSECOND ELSE rb_e END),
                 INTERVAL 1 DAY)) AS DATE) AS rb_d FROM b WHERE rb_ok)
         GROUP BY ALL)) GROUP BY ALL"
  }
  gg <- if (length(g) > 0) paste0(lst(g), ",") else ""
  moment <- if (is.null(end)) "true" else "false"
  share <- switch(
    split,
    none = "1.0",
    equal = "1.0 / count(*) OVER (PARTITION BY rb_v, rb_d)",
    # a day with no hours at all is shared equally
    hours = "CASE WHEN sum(rb_w) OVER (PARTITION BY rb_v, rb_d) > 0 THEN rb_w / sum(rb_w) OVER (PARTITION BY rb_v, rb_d)
       ELSE 1.0 / count(*) OVER (PARTITION BY rb_v, rb_d) END"
  )
  counted <- .rb_fill(counted)
  same <- if (length(g) > 0) paste(sprintf("c.%s IS NOT DISTINCT FROM a.%s", g, g), collapse = " AND ") else "true"
  sql <- sprintf(
    "WITH b AS (%s), a AS (SELECT %s count(*) FILTER (NOT rb_ok) AS rb_no FROM b GROUP BY ALL), c AS (%s)
     SELECT %s CAST(coalesce(c.rb_days, 0) AS DOUBLE) AS days, CAST(a.rb_no AS INTEGER) AS n_no_day,
       '%s' AS days_basis FROM a LEFT JOIN c ON %s",
    base,
    gg,
    counted,
    if (length(g) > 0) paste0(lst(sprintf("a.%s AS %s", g, q(by))), ",") else "",
    method,
    same
  )
  .rb_out(con, sql, lazy_in, by = by, given = x)
}

#' Sum over cells, and mark those with few vessels
#'
#' Sums the hours, the catch or any other numbers of the pings by cell, gear, month or whatever the table is by, counts
#' the vessels in each group, and marks the groups with fewer than `min_vessels`. A cell with one vessel in it shows that
#' vessel's own numbers, so tables for others often hold such cells back.
#'
#' The count is made here, from the pings, because it cannot be had from the sums: two cells with two vessels each may
#' hold two vessels together or four. For the same reason a table made at one grain says nothing of who is in the
#' cells when it is summed further; make it again from the pings.
#'
#' With `few = "flag"` nothing is held back, only marked, so that what a rule costs can be summed before it is used:
#' `sum(cells$hours[cells$few_vessels])`. With `few = "empty"` the sums of the marked groups are `NA`, and the group and
#' its count stay. Neither makes a table safe by itself: a total published beside it may give an emptied cell away, and
#' three vessels of one owner are three vessels here. Which numbers need holding back is for the one who publishes.
#'
#' @param x A data frame or lazy DuckDB table of pings or records.
#' @param by The columns of a group: a cell's two midpoints, the gear, the month.
#' @param sum The columns to sum.
#' @param min_vessels The fewest vessels a group may have and not be marked. Default 3.
#' @param few `"flag"` (the default) or `"empty"`.
#' @param vid The vessel column. Rows with no vessel are summed but add no vessel to the count.
#' @return A table with a row for each group: the columns of `by`, `n_vessels`, `n_rows`, the sums under their own names,
#'   and `few_vessels`, `TRUE` where the group has too few. A sum of nothing but missing values is `NA`.
#' @export
#' @examples
#' pings <- data.frame(vid = c(1, 2, 3, 1), lon = c(-20, -20, -20, -19), lat = 64, hours = c(1, 2, 1, 5))
#' cells <- rb_create_effort_cells(pings, by = c("lon", "lat"), sum = "hours")
#' cells
#' # the share of the hours that a rule of three vessels holds back
#' sum(cells$hours[cells$few_vessels]) / sum(cells$hours)
rb_create_effort_cells <- function(
  x,
  by,
  sum = "hours",
  min_vessels = 3,
  few = c("flag", "empty"),
  vid = "vid"
) {
  few <- match.arg(few)
  if (!is.numeric(min_vessels) || length(min_vessels) != 1 || is.na(min_vessels) || min_vessels < 1) {
    rlang::abort("`min_vessels` must be one number, 1 or more.")
  }
  for (a in c("by", "sum")) {
    v <- get(a, inherits = FALSE)
    if (!is.character(v) || length(v) == 0 || anyNA(v)) {
      rlang::abort(sprintf("`%s` must name one column or more.", a))
    }
  }
  twice <- c(intersect(by, sum), intersect(c(by, sum), c("n_vessels", "n_rows", "few_vessels")))
  if (length(twice) > 0) {
    rlang::abort(sprintf("`%s` cannot be used: it is named twice, or is a column of the answer.", twice[1]))
  }
  .rb_check_input(
    x,
    "rb_create_effort_cells",
    cols = c(vid = vid),
    also = stats::setNames(c(by, sum), c(by, sum)),
    types = stats::setNames(rep("numeric", length(sum)), sum)
  )
  lazy_in <- inherits(x, "tbl_lazy")
  con <- .rb_con_for(x)
  .rb_scope()
  q <- function(n) .rb_q(con, n)
  s <- paste0("rb_s", seq_along(sum))
  is_few <- sprintf("rb_v < %s", format(min_vessels, scientific = FALSE))
  sql <- sprintf(
    "SELECT %s, CAST(rb_v AS INTEGER) AS n_vessels, rb_n AS n_rows, %s, %s AS few_vessels
     FROM (SELECT %s, count(DISTINCT %s) AS rb_v, CAST(count(*) AS DOUBLE) AS rb_n, %s FROM (%s) GROUP BY ALL)",
    paste(q(by), collapse = ", "),
    paste(
      if (few == "empty") {
        sprintf("CASE WHEN %s THEN NULL ELSE %s END AS %s", is_few, s, q(sum))
      } else {
        sprintf("%s AS %s", s, q(sum))
      },
      collapse = ", "
    ),
    is_few,
    paste(q(by), collapse = ", "),
    q(vid),
    paste(sprintf("CAST(sum(%s) AS DOUBLE) AS %s", q(sum), s), collapse = ", "),
    .rb_in_sql(x, con)
  )
  .rb_out(con, sql, lazy_in, by = by, given = x)
}

#' The account of an effort table
#'
#' One row to go with a total of hours: how many pings it rests on, how many of them have no hours and why, how many hours
#' stand on an interval that was capped, and how many have no engine power or no swept area. It reads the flags that
#' [rb_add_effort()] leaves on each ping.
#'
#' Every ping is in one place: `n_pings` is `n_hours` + `n_edge` + `n_dropped`. The hours without power
#' (`hours_no_kw`) are in `hours` and not behind `kw_hours`, so a ratio of the two sums is wrong by their share; the same
#' goes for the area. Where no hour has power, or area, the sum is `NA`.
#'
#' @param x A data frame or lazy DuckDB table from [rb_add_effort()]. `kw_hours` and `pressure` may have been dropped.
#' @param by Columns to give an account for each group of, e.g. `"fishing"` or `c("gear", "year")`. `NULL`: one row.
#' @param vid The vessel column.
#' @return A table with the columns of `by` and
#'   - `n_vessels`, `n_pings`;
#'   - `n_hours`, the pings with hours; `n_edge`, the last (or first) of a group, which have none; `n_dropped`, those whose
#'     interval was dropped for its length;
#'   - `hours`; `n_capped` and `hours_capped`, the pings and hours of capped intervals;
#'   - `kw_hours`, and `hours_no_kw`, the hours without engine power;
#'   - `pressure`, and `hours_no_pressure`, the hours without a swept area.
#' @export
#' @examples
#' t0 <- as.POSIXct("2024-03-01 06:00:00", tz = "UTC")
#' pings <- data.frame(vid = c(1, 1, 1, 2, 2), time = t0 + c(0, 600, 12000, 0, 600))
#' e <- rb_add_effort(pings, vessels = data.frame(vid = 1, kw = 500))
#' rb_create_effort_account(e)
rb_create_effort_account <- function(x, by = NULL, vid = "vid") {
  .rb_check_input(
    x,
    "rb_create_effort_account",
    cols = c(vid = vid),
    also = stats::setNames(by, by),
    types = c(hours = "numeric")
  )
  own <- intersect(by, .rb_steps[["rb_create_effort_account"]]$adds)
  if (length(own) > 0) {
    rlang::abort(sprintf("`by` may not hold `%s`, a column of the answer.", own[1]))
  }
  # a table kept without its engine power or its area has none of either
  have <- colnames(x)
  kwh <- if ("kw_hours" %in% have) "kw_hours" else "CAST(NULL AS DOUBLE)"
  area <- if ("pressure" %in% have) "pressure" else "CAST(NULL AS DOUBLE)"
  lazy_in <- inherits(x, "tbl_lazy")
  con <- .rb_con_for(x)
  .rb_scope()
  q <- function(n) .rb_q(con, n)
  g <- if (length(by) > 0) paste0(paste(q(by), collapse = ", "), ",") else ""
  n <- function(cond) sprintf("CAST(count(*) FILTER (%s) AS DOUBLE)", cond)
  h <- function(cond) sprintf("coalesce(sum(hours) FILTER (%s), 0)", cond)
  sql <- .rb_fill(
    "SELECT {g} CAST(count(DISTINCT {q(vid)}) AS INTEGER) AS n_vessels, CAST(count(*) AS DOUBLE) AS n_pings,
       {n('hours IS NOT NULL')} AS n_hours,
       {n('hours IS NULL AND interval_flag = \\'edge\\'')} AS n_edge,
       {n('hours IS NULL AND interval_flag IS DISTINCT FROM \\'edge\\'')} AS n_dropped,
       {h('true')} AS hours,
       {n('interval_flag = \\'capped\\'')} AS n_capped, {h('interval_flag = \\'capped\\'')} AS hours_capped,
       CAST(sum({kwh}) AS DOUBLE) AS kw_hours, {h(paste(kwh, 'IS NULL'))} AS hours_no_kw,
       CAST(sum({area}) AS DOUBLE) AS pressure, {h(paste(area, 'IS NULL'))} AS hours_no_pressure
     FROM ({.rb_in_sql(x, con)}) GROUP BY ALL"
  )
  .rb_out(con, sql, lazy_in, by = by, given = x)
}
