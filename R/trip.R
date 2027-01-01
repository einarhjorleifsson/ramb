# trip.R — step 1: port calls and voyages, the two halves of a track, and the trip each ping belongs to.
#
# The "dwell" rule of rb_create_port_calls() is ported from fishycode's curate/port_stay.R (plan 011, decisions
# 060-064; ramb plan 013 phase 2), where a port call was called a stay (renamed by fishycode plan 032). A port call
# is time spent at a port, not a ping inside its polygon: one port ping followed by silence is not a port call.
# Runs in DuckDB (tier 2): a data frame is registered and the result collected; a lazy table stays lazy.

.rb_con_for <- function(x, ...) {
  # the connection of the lazy inputs, which must share one; a data frame is registered in it
  lazy <- Filter(function(t) inherits(t, "tbl_lazy"), list(x, ...))
  if (length(lazy) == 0) {
    return(.rb_connection())
  }
  cons <- lapply(lazy, dbplyr::remote_con)
  if (!all(vapply(cons, identical, logical(1), cons[[1]]))) {
    stop(
      "The lazy tables are on different DuckDB connections; open them on one (rb_read_parquet() and rb_read_example() take `con`).",
      call. = FALSE
    )
  }
  cons[[1]]
}
# A name for a table on `con`, numbered, not drawn from R's random numbers: a draw moves the caller's random
# stream (the maintainer's rule, 2026-10-27), and names drawn after set.seed() repeat. A name the connection
# already has (after the package is loaded again) is skipped.
.rb_names <- new.env(parent = emptyenv())
.rb_names$n <- 0L
.rb_name <- function(con, prefix) {
  repeat {
    .rb_names$n <- .rb_names$n + 1L
    nm <- paste0(prefix, .rb_names$n)
    if (!DBI::dbExistsTable(con, nm)) {
      return(nm)
    }
  }
}
# Data frames registered for one call, and the temporary tables it makes (.rb_temp_table()), belong to that call
# (the maintainer's rule, 2026-10-27: a function leaves the caller's session as it found it, on error too). A
# function that registers calls .rb_scope() first: when it exits, by return or by error, what it made is released,
# unless it handed it to its lazy result with .rb_hold(), which then reads it for the rest of the session. A
# release never touches what an earlier call made, so a lazy result made before stays readable. Registered frames
# left behind in a loop accumulate (fishycode R/write_parquet.R).
.rb_reg <- new.env(parent = emptyenv())
.rb_tmp <- new.env(parent = emptyenv())
.rb_scopes <- new.env(parent = emptyenv())
.rb_scopes$stack <- list()
.rb_register <- function(con, x, prefix = "rb_in_") {
  nm <- .rb_name(con, prefix)
  x <- as.data.frame(x)
  # a date-time or date stored as integer (seq() makes them) registers as INTEGER, not as a time
  for (k in names(x)) {
    if (inherits(x[[k]], c("POSIXct", "Date")) && is.integer(x[[k]])) {
      storage.mode(x[[k]]) <- "double"
    }
  }
  duckdb::duckdb_register(con, nm, x)
  assign(nm, con, envir = .rb_reg)
  nm
}
.rb_made <- function() c(ls(.rb_reg), ls(.rb_tmp))
# Open a scope in the calling function's frame; closed by an on.exit() placed there.
.rb_scope <- function(env = parent.frame()) {
  before <- .rb_made()
  .rb_scopes$stack <- c(.rb_scopes$stack, list(before))
  do.call(
    base::on.exit,
    list(substitute(.rb_close_scope(b), list(b = before)), add = TRUE),
    envir = env
  )
  invisible()
}
.rb_close_scope <- function(before) {
  .rb_release_since(before)
  n <- length(.rb_scopes$stack)
  if (n > 0) {
    .rb_scopes$stack <- .rb_scopes$stack[-n]
  }
}
# What the innermost open scope has made so far (everything, outside a scope).
.rb_own <- function() {
  n <- length(.rb_scopes$stack)
  setdiff(.rb_made(), if (n > 0) .rb_scopes$stack[[n]])
}
# Release the frames and drop the temporary tables made since `before`.
.rb_release_since <- function(before) {
  for (nm in setdiff(ls(.rb_reg), before)) {
    try(duckdb::duckdb_unregister(get(nm, envir = .rb_reg), nm), silent = TRUE)
    rm(list = nm, envir = .rb_reg)
  }
  for (nm in setdiff(ls(.rb_tmp), before)) {
    try(
      DBI::dbExecute(
        get(nm, envir = .rb_tmp),
        sprintf("DROP TABLE IF EXISTS %s", nm)
      ),
      silent = TRUE
    )
    rm(list = nm, envir = .rb_tmp)
  }
}
# Release what the current call has made, once it has collected its result.
.rb_unregister <- function(con) {
  .rb_release_since(setdiff(.rb_made(), .rb_own()))
}
# Hand what the current call has made to its lazy result `out`: kept for the session, never released.
.rb_hold <- function(out) {
  # forced first: `out` may register the very table it reads
  force(out)
  own <- .rb_own()
  rm(list = intersect(own, ls(.rb_reg)), envir = .rb_reg)
  rm(list = intersect(own, ls(.rb_tmp)), envir = .rb_tmp)
  out
}
# A query materialised once as a temporary table, where a function reads it twice and both reads must agree.
# Dropped with the registered frames when the function collects its result; kept while a lazy result needs it.
.rb_temp_table <- function(con, sql, keep = FALSE) {
  nm <- .rb_name(con, "rb_tmp_")
  DBI::dbExecute(con, sprintf("CREATE TEMP TABLE %s AS %s", nm, sql))
  if (!keep) {
    assign(nm, con, envir = .rb_tmp)
  }
  nm
}
.rb_as_lazy <- function(x, con) {
  if (inherits(x, "tbl_lazy")) {
    return(x)
  }
  dplyr::tbl(con, .rb_register(con, x))
}
.rb_sql <- function(x) as.character(dbplyr::sql_render(dplyr::ungroup(x)))

#' Create port calls from vessel tracks
#'
#' A step-1 builder of the fishing-activity flow: the port calls, the times a vessel spends in port. Port calls
#' and voyages ([rb_create_voyages()]) are the two halves of a track, and the two functions share their methods.
#'
#' * `"dwell"`: a port call is elapsed time at a port, in port for at least a minimum time (`min_dwell_s`), from
#'   any of three rules on the pings and, optionally, from declared port events (below). [rb_create_voyages()]
#'   with `method = "dwell"` cuts the track at these port calls.
#' * `"visits"`: every visit to a port, however short, with its length, and the silences that can hold one (below). None
#'   is dropped; you choose among them by their length.
#' * `"runs"`, `"jepol"`, `"cnr"`, `"iapesca"`: a port call is the time in port between two voyages of the
#'   method ([rb_create_voyages()], whose arguments for these methods go in `...`), from the end of one voyage
#'   to the start of the next, at the port the first ended in, else the port the second began from. Where
#'   neither voyage reaches a port (a long voyage split, or a silence at sea), there is no port call between
#'   them. A vessel whose record begins or ends in port has a port call there too: from its first ping to its first
#'   voyage, where that voyage comes from a port, and from its last voyage to its last ping, where that voyage ends in
#'   one (`edge` says which). A port call spans its own pings, from the first after the voyage before it to the last
#'   before the voyage after it, so no ping lies in both a voyage and a port call; a silence between a voyage and its
#'   port call lies in neither, and a port call with no ping of its own between two voyages is none. Until ramb
#'   2026.11.24 the port call ran from the voyage before's last ping to the voyage after's first, so those two pings at
#'   sea fell in it too, and a vessel's opening and closing stays in port were in no port call (found on a case study
#'   with a ping a minute, 2026-11-24: every departure and return lay two pings from the harbour instead of one, and
#'   the records in port before a vessel's first port call or after its last, 12,787, in none).
#'
#' The rules of `"dwell"`:
#'
#' * `tag_then_gap`: two consecutive pings at the same port, the first within `radius_in` of it, at least
#'   the minimum dwell apart, one of them inside the polygon;
#' * `gap_near_port`: the same, neither inside the polygon;
#' * `tag_span`: a run of pings inside the polygon spanning at least the minimum dwell;
#' * `event_pair` (with `events`): an arrival then a departure event at the same port, adjacent in the
#'   vessel's events, both judged good, at least the minimum dwell apart, and no ping between them farther than
#'   `pair_away_m` from the port (the track shows the vessel left: a pair whose events between were lost).
#'
#' Two more rules scale the minimum with the ping interval, as a time budget (`speed_kn`; fishycode plan 031 §4.1):
#' the time the vessel could have spent in port, given the pings either side and the time to sail from and to them.
#'
#' * `gap_budget`: two consecutive pings, the first within `radius_in` of a port, the second anywhere: a port call
#'   when the time between them, less the sailing time from the first ping to the port and from the port to the
#'   second, is at least the minimum dwell. Where pings are sparse, the second is often outside the departure
#'   radius that `tag_then_gap` asks for.
#' * `span_budget`: a run of pings inside the polygon, too short for `tag_span`: a port call when the time from
#'   the ping before the run to the ping after it, less the sailing time to and from the port, is at least the
#'   minimum dwell. With hourly pings a call of three hours holds only two or three pings.
#'
#' The sailing time uses each vessel's own speed (`speed_kn = "vessel"`, the default): the upper quartile of its
#' leg speeds between 2 and 30 knots (legs of 1 minute to 2 hours), or `speed_fallback_kn` where it has fewer than
#' 20 such legs; or one speed for all, `speed_kn` knots. Distances are in metres, in `crs_m`, to the port's polygon.
#' The budget is the most the vessel could have spent in port, so these rules find more calls, and also more that
#' are not calls. `speed_kn = NULL` leaves the two rules out, as was the default until ramb 2026.12.13.3: on a track
#' with sparse pings, most port calls are then not found (fishycode plan 090 §7.9; the counts are in NEWS).
#'
#' `min_dwell_s = "valley"` sets the minimum from the data (plan 031, ask a): the candidate calls (every run of
#' pings inside a port, and every silence that begins within `radius_in` of one) are measured by the time budget
#' (or by their span and silence, with `speed_kn = NULL`), and the minimum is the low point of the density of their
#' log lengths between the mode under an hour (pass-throughs) and the mode over two hours (calls). It is returned
#' as the attribute `min_dwell_s`, in seconds, and said in a message.
#'
#' For `"dwell"`, a ping takes the port among those whose `radius_out` buffer holds it, preferring one whose
#' `radius_in` buffer also holds it, then the nearest. Seeds are extended over the contiguous inside pings
#' at either end and merged; port calls from pings and from events are merged in time. `rule` names the
#' strongest evidence: event_pair > tag_then_gap > tag_span > gap_near_port > span_budget > gap_budget.
#'
#' @section Every visit:
#' Method `"visits"` has two rules and drops nothing:
#'
#' 1. A visit is a run of pings inside one port's polygon and, with `events`, of good port events that name it. One
#'    ping, or one event, is enough. A ping takes the port that holds it, as in [rb_flag_ping_port()].
#' 2. A silence between two pings outside the ports is a visit too, if the vessel had time for one: time to sail to a
#'    port and on, at its own speed (`speed_kn`), with more than `silence_steps` of its usual steps left. Its usual step
#'    is the median time between two of its pings at sea, by calendar year. The port is the one with the shortest way
#'    there and on. Silences one after another at one port are one visit: that is a vessel moored just outside the
#'    polygon.
#'
#' `rule` says which of the two it was, `"visit"` or `"silence"`, and `evidence` on what (`"pings"`, `"events"`,
#' `"events+pings"`, `"silence"`). Each has two lengths. `dur_h` is from `T_in` to `T_out`, the first and the last time
#' the vessel is known to have been there, so the least it can have been. `dur_max_h` is the most: from the ping before
#' to the ping after, less the time to sail in and out; it is `Inf` where the vessel's record begins or ends in port.
#' For a silence nothing was heard: `T_in` and `T_out` are the earliest and the latest it can have been there, and the
#' two lengths are the same.
#'
#' And two speeds, in knots, from the steps between pings. `slow_kn` is the slowest step that touches the visit, the ones
#' into and out of it included: near 0 where the vessel stood still, several knots where it passed by. `left_kn` is the
#' fastest step or told speed (a column `speed`, if the pings have one) from the visit's end until the vessel's next one.
#' Both are `NA` for a silence.
#'
#' [rb_select_port_calls()] chooses the visits that part your voyages:
#'
#' ```
#' visits <- rb_create_port_calls(pings, ports, method = "visits")
#' rb_create_voyages(pings, rb_select_port_calls(visits), min_pings = 1)
#' ```
#'
#' With `events` that tell of most visits, leave the silences out first: `dplyr::filter(visits, rule == "visit")`. A silence that no port report speaks of is less often a visit. In six years from 2008
#' to 2023 the Icelandic vessels had landed a catch in 7 to 63 % of those of two hours to three days, by year and
#' length, and in 60 to 85 % of the visits of that length. A voyage cut in two at sea loses the time from its last
#' ping to the next.
#'
#' *What the length tells.* On the tracks of the Icelandic fleet in 2014, 2018, 2021 and 2023 the vessel's own system
#' had reported 6 % of the visits under 5 minutes, 8 % of those of 5 to 15 minutes, 43 % at 15 to 30 minutes, 66 % at
#' half an hour to an hour, 87 % at one to two hours and 99 % of those over four. So a visit of a few minutes is mostly a
#' vessel passing through the port's area. There is no length at which visits begin.
#'
#' *What `silence_steps` does.* The same four years from the pings alone, with the port reports as the answer. Found: of
#' the visits that a report proves and no ping in port shows, those that a silence finds at that port; in brackets, of
#' those reported over two hours or more. Right: of the silences taken, those that overlap a visit to that port; in
#' brackets, to any port. The reports miss some short visits, so the true share right is higher.
#'
#' | `silence_steps` | Track | Found | Right |
#' |---|---|---|---|
#' | 1 | as it is | 78 to 82 % (90 to 94 %) | 45 to 85 % (49 to 88 %) |
#' | 2 | as it is | 71 to 78 % (90 to 94 %) | 79 to 89 % (86 to 92 %) |
#' | 3 | as it is | 66 to 75 % (90 to 94 %) | 85 to 89 % (91 to 93 %) |
#' | 2 | a ping an hour | 29 to 38 % (75 to 76 %) | 75 to 81 % (93 to 96 %) |
#' | 2 | a ping in two hours | 25 to 33 % (67 to 69 %) | 72 to 78 % (94 to 96 %) |
#'
#' A fixed time in place of the vessel's own step (15 minutes) did as well on the tracks as they are, but with a ping an
#' hour or in two hours (2018) only 22 to 26 % of the silences it took were a visit. `Inf` takes no visit from a
#' silence.
#'
#' @param pings A data frame or lazy DuckDB table of cleaned pings: `vid`, `time`, and `lon`, `lat` for
#'   `"dwell"` and `"visits"`; for the other methods, the columns [rb_create_voyages()] needs.
#' @param ports An sf object of port polygons with `port_id`, and for `"dwell"` optionally `radius_out`
#'   (metres; the departure radius, at least `radius_in`). Required for `"dwell"`, `"visits"` and `"iapesca"`, optional
#'   for `"cnr"`, not used by `"runs"` and `"jepol"` (they read `port_id` on the pings).
#' @param method `"dwell"`, `"runs"`, `"jepol"`, `"cnr"`, `"iapesca"` or `"visits"`.
#' @param min_dwell_s For `"dwell"`: the minimum time in port, in seconds (the default is 4 hours), where `min_dwell`
#'   has no row for the port; or `"valley"`, set from the data (above).
#' @param min_dwell_h Now `min_dwell_s`, in seconds, as the column of `min_dwell` is: the old name warns once a
#'   session and will be removed in the next release.
#' @param speed_kn For `"dwell"`: the speed of the time budget (above): `"vessel"` (the default) for each vessel's
#'   own, a speed in knots, or `NULL` for no time budget. For `"visits"`: the speed it sails in and out at; with `NULL`
#'   there are no visits from silences, and `dur_max_h` is the whole time from the ping before to the ping after.
#' @param speed_fallback_kn For `speed_kn = "vessel"`: the speed of a vessel with too few legs to measure its own.
#' @param silence_steps For `"visits"`: how many of its usual steps a vessel must have had left for a port in a silence
#'   (above). `Inf` for no visits from silences.
#' @param min_dwell For `"dwell"`: optional data frame `port_id`, `min_dwell_s`: a minimum per port, in seconds.
#' @param radius_in For `"dwell"`: the arrival radius, metres.
#' @param events For `"dwell"` and `"visits"`: optional data frame or lazy table of port events: `vid`, `time`, `io`
#'   (`"I"` arrival, `"U"` departure; not needed for `"visits"`), `port_id`, `good` (logical, as [rb_flag_port_event()]
#'   adds it), and for `presence` `lon`, `lat`. For `"visits"` any good event says that the vessel was in that port then.
#' @param presence For `"dwell"` with `events`: `TRUE` takes each good event with a position into the pings the rules
#'   read, as a report of the vessel at that place at that time (fishycode plan 048 §7.3): where a track's port events
#'   were pings, a port call that stood on them stands on them as judged events, beside the pairs. An event with no
#'   position, or not good, gives none; one equal to a ping (vessel, time and position) is that ping. `FALSE`, the
#'   default, as before.
#' @param pair_away_m For `"dwell"` with `events`: an event pair makes no port call where a ping between its arrival
#'   and departure, not at its port, lies farther than this from the port's polygon (metres, in `crs_m`): the track
#'   shows the vessel left, so events between were lost and the pair spans a trip. The ping may be a good event's
#'   presence. `NULL` for no such test (as before ramb 2026.11.07). The default, 10 km, from fishycode plan 048 step 6:
#'   on STK's pairs of 2007-2016, the pairs a logbook's fishing day contradicts had such a ping in 65 % (changed
#'   calls) to 81 % (pairs spanning several calls), those a landing at the port confirms in 0.1-10 %.
#' @param window Optional `c(from, to)` (POSIXct): keep only the port calls that overlap `[from, to)`
#'   (`T_out >= from` and `T_in < to`; for `"dwell"`, once the port calls from pings and from events are merged).
#'   For processing a long series in chunks: pad each chunk's pings with every vessel's last ping before `from`
#'   and first ping after `to`, wherever they lie (a vessel silent through a whole chunk is then seen in port across
#'   it), so that both chunks see a port call over the edge between them, each as far as its pings reach, then bind
#'   the chunks' port calls with [rb_merge_port_calls()], which joins the two pieces and numbers the port calls of the
#'   whole series (what an edge costs, with the time budget too, is in [rb_merge_port_calls()]). Until ramb
#'   2026.11.01.1 this was `t_in_window`, which kept only the
#'   port calls that begin in the window: the chunk after the edge dropped the rest of a port call begun before it,
#'   so every port call over an edge was cut at the next chunk's first ping while the vessel was heard in port.
#' @param crs_m For `"dwell"` and `"visits"`: a metric CRS for the distances to the ports (EPSG code). The default, 3575,
#'   suits the North Atlantic.
#' @param ... For `"runs"`, `"jepol"`, `"cnr"` and `"iapesca"`: arguments of [rb_create_voyages()] (such as
#'   `min_pings`, `max_dur_s`, `coast`, `cnr`, `iapesca`, or the ping columns `port_id` and `speed`).
#' @param vid,time,lon,lat The ping columns, if named otherwise.
#'
#' @return One row per port call: `vid`, `year` (of `T_in`; a port call is not cut at New Year), `port_call_id`
#'   (numbered per vessel by `T_in`, so a ping in a port call over New Year finds it by `vid` and `port_call_id`
#'   alone), `port_id`, `T_in`, `T_out`, `dur_h`, `rule`, `evidence`, `T_in_ping`, `T_out_ping`, `T_in_ev`, `T_out_ev`,
#'   `basis` (`"reconstructed"`). For `"runs"`, `"jepol"`, `"cnr"` and `"iapesca"`, `rule` and `evidence` are the method,
#'   the event times are NA, and `edge` is `"start"` or `"end"` for a port call at the edge of a vessel's record (its
#'   outer end is the vessel's first or last ping), NA for one between two voyages. For `"visits"`, `dur_max_h` follows
#'   `dur_h` (above), and `edge` is as for those methods, or `"both"` for a vessel never heard outside the port. A data
#'   frame for data frame input, a lazy table for lazy input (for `"visits"` a table already made).
#' @family trip
#' @export
rb_create_port_calls <- function(
  pings,
  ports = NULL,
  method = c("dwell", "runs", "jepol", "cnr", "iapesca", "visits"),
  min_dwell_s = 4 * 3600,
  min_dwell = NULL,
  radius_in = 2000,
  events = NULL,
  presence = FALSE,
  pair_away_m = 10000,
  window = NULL,
  crs_m = 3575,
  speed_kn = "vessel",
  speed_fallback_kn = 6,
  silence_steps = 2,
  ...,
  vid = vid,
  time = time,
  lon = lon,
  lat = lat,
  min_dwell_h = NULL
) {
  method <- match.arg(method)
  if (!is.null(min_dwell_h)) {
    .rb_renamed_arg("rb_create_port_calls", "min_dwell_h", "min_dwell_s", "in seconds")
    min_dwell_s <- if (is.numeric(min_dwell_h)) min_dwell_h * 3600 else min_dwell_h
  }
  if (is.data.frame(min_dwell) && !"min_dwell_s" %in% names(min_dwell) && "min_dwell_h" %in% names(min_dwell)) {
    .rb_renamed_arg("rb_create_port_calls", "min_dwell$min_dwell_h", "min_dwell$min_dwell_s", "in seconds")
    min_dwell$min_dwell_s <- min_dwell$min_dwell_h * 3600
  }
  if ("t_in_window" %in% ...names()) {
    stop(
      "`t_in_window` is now `window`, and keeps the port calls that overlap it, not only those that begin in it. ",
      "Bind the port calls of chunks with rb_merge_port_calls().",
      call. = FALSE
    )
  }
  window <- .rb_check_window(window)
  if (!isFALSE(presence) && method != "dwell") {
    stop("`presence` is for method \"dwell\".", call. = FALSE)
  }
  if (method == "visits" && (!missing(min_dwell_s) || !is.null(min_dwell))) {
    stop(
      "Method \"visits\" keeps every visit, however short, so it takes no `min_dwell_s` or `min_dwell`. Choose among ",
      "the visits by their length: `dplyr::filter(port_calls, dur_max_h >= 2)`.",
      call. = FALSE
    )
  }
  .rb_scope()
  if (!method %in% c("dwell", "visits")) {
    v <- rb_create_voyages(
      pings,
      method = method,
      ports = ports,
      by_year = FALSE,
      ...,
      vid = {{ vid }},
      time = {{ time }},
      lon = {{ lon }},
      lat = {{ lat }}
    )
    out <- .rb_calls_between(
      v,
      pings,
      inherits(pings, "tbl_lazy"),
      rlang::as_name(rlang::enquo(vid)),
      rlang::as_name(rlang::enquo(time)),
      method,
      window
    )
    return(.rb_as_given(out, pings))
  }
  if (...length() > 0) {
    stop(
      "The arguments in `...` are for the methods other than \"dwell\" and \"visits\".",
      call. = FALSE
    )
  }
  .rb_check_input(
    pings,
    "rb_create_port_calls",
    cols = c(
      vid = rlang::as_name(rlang::enquo(vid)),
      time = rlang::as_name(rlang::enquo(time))
    ),
    also = c(
      lon = rlang::as_name(rlang::enquo(lon)),
      lat = rlang::as_name(rlang::enquo(lat))
    ),
    types = c(time = "time", lon = "numeric", lat = "numeric")
  )
  if (is.null(ports)) {
    stop(sprintf("Method \"%s\" needs `ports`: the port polygons.", method), call. = FALSE)
  }
  map <- .rb_cols(
    vid = {{ vid }},
    time = {{ time }},
    lon = {{ lon }},
    lat = {{ lat }}
  )
  if (method == "visits") {
    return(.rb_visits(pings, ports, map, events, window, crs_m, speed_kn, speed_fallback_kn, silence_steps))
  }
  lazy_in <- inherits(pings, "tbl_lazy")
  con <- .rb_con_for(pings, events)
  .rb_extension(con, "spatial")
  p <- .rb_as_lazy(.rb_std_in(pings, map), con) |>
    dplyr::select(vid, time, lon, lat)

  # ports: polygon and the two buffers, as WKT, registered on the connection
  hb <- sf::st_make_valid(ports)
  r_out <- if ("radius_out" %in% names(hb)) {
    hb$radius_out
  } else {
    rep(radius_in, nrow(hb))
  }
  r_out <- pmax(dplyr::coalesce(r_out, radius_in), radius_in)
  buf <- function(d) {
    sf::st_transform(sf::st_buffer(sf::st_transform(hb, crs_m), d), 4326)
  }
  hw <- data.frame(
    port_id = hb$port_id,
    poly = sf::st_as_text(sf::st_geometry(hb), digits = 15),
    near_in = sf::st_as_text(sf::st_geometry(buf(radius_in)), digits = 15),
    near_out = sf::st_as_text(sf::st_geometry(buf(r_out)), digits = 15),
    poly_m = sf::st_as_text(
      sf::st_geometry(sf::st_transform(hb, crs_m)),
      digits = 15
    )
  )
  hw_nm <- .rb_register(con, hw, "rb_hw_")
  hg <- if (is.null(min_dwell)) {
    data.frame(port_id = character(0), g_h = numeric(0))
  } else {
    data.frame(port_id = min_dwell$port_id, g_h = min_dwell$min_dwell_s / 3600)
  }
  hg_nm <- .rb_register(con, hg, "rb_hg_")

  .rb_check_events(events, c("vid", "time", "io", "port_id", "good"))
  if (!(is.logical(presence) && length(presence) == 1 && !is.na(presence))) {
    stop("`presence` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(pair_away_m) && !(is.numeric(pair_away_m) && length(pair_away_m) == 1 && !is.na(pair_away_m) &&
                                 pair_away_m > 0)) {
    stop("`pair_away_m` must be NULL or a distance in metres above 0.", call. = FALSE)
  }
  if (presence) {
    if (is.null(events)) {
      stop("`presence = TRUE` takes the good events' positions: give `events`.", call. = FALSE)
    }
    miss <- setdiff(c("lon", "lat"), colnames(events))
    if (length(miss)) {
      rlang::abort(c(
        sprintf("With `presence = TRUE`, `events` must have %s.", paste0("`", miss, "`", collapse = ", ")),
        i = "An event's presence is its position at its time; an event with no position gives none."
      ))
    }
    # the good events with a position, as pings; UNION, so one equal to a ping is that ping
    pe <- .rb_as_lazy(events, con) |>
      dplyr::filter(good, !is.na(lon), !is.na(lat), !is.na(time)) |>
      dplyr::transmute(vid, time, lon = as.numeric(lon), lat = as.numeric(lat))
    p <- dplyr::union(p, pe)
  }
  ev_sql <- if (is.null(events)) {
    "SELECT NULL::INTEGER AS vid, NULL::TIMESTAMP AS time, NULL::VARCHAR AS io, NULL::VARCHAR AS port_id, NULL::BOOLEAN AS good WHERE false"
  } else {
    .rb_sql(
      .rb_as_lazy(events, con) |> dplyr::select(vid, time, io, port_id, good)
    )
  }
  budget <- !is.null(speed_kn)
  .rb_check_speed_kn(speed_kn)
  valley <- identical(min_dwell_s, "valley")
  if (!valley && !(is.numeric(min_dwell_s) && length(min_dwell_s) == 1)) {
    stop(
      "`min_dwell_s` must be a number of seconds or \"valley\".",
      call. = FALSE
    )
  }

  # The common part: the pings numbered per vessel, the ports, each ping's port, the runs inside a port, and for
  # the time budget the next ping of every ping and each vessel's speed.
  # metres from a ping to the port's polygon, in crs_m
  dm <- function(lon, lat) {
    sprintf(
      "ST_Distance(ST_Transform(ST_Point(%s, %s), 'EPSG:4326', 'EPSG:%d', always_xy := true), hm.gm)",
      lon,
      lat,
      as.integer(crs_m)
    )
  }
  spd_sql <- .rb_speed_ctes(speed_kn, speed_fallback_kn)
  pre <- sprintf(
    "
WITH seq AS (SELECT vid, time, lon, lat, row_number() OVER (PARTITION BY vid ORDER BY time, lon, lat) AS rn FROM (%s)),
harb AS (SELECT port_id AS pid, ST_GeomFromText(poly) AS g, ST_GeomFromText(near_in) AS gi, ST_GeomFromText(near_out) AS go,
                ST_GeomFromText(poly_m) AS gm FROM %s),
hg AS (SELECT port_id AS pid, g_h FROM %s),
c AS (SELECT s.vid, s.rn, s.time, h.pid, ST_Distance(ST_Point(s.lon, s.lat), h.g) AS d, ST_Intersects(h.gi, ST_Point(s.lon, s.lat)) AS near_in
      FROM seq s JOIN harb h ON ST_Intersects(h.go, ST_Point(s.lon, s.lat))),
tg AS (SELECT vid, rn, any_value(time) AS time,
              arg_min(pid, (CASE WHEN near_in THEN 0 ELSE 10 END) + d) AS h,
              min(d) = 0 AS inside,
              arg_min(near_in, (CASE WHEN near_in THEN 0 ELSE 10 END) + d) AS near_in
       FROM c GROUP BY vid, rn),
runs AS (SELECT vid, h, min(rn) AS s, max(rn) AS e, min(time) AS t_s, max(time) AS t_e
         FROM (SELECT *, rn - row_number() OVER (PARTITION BY vid, h ORDER BY rn) AS grp FROM tg WHERE inside)
         GROUP BY vid, h, grp),
a AS (SELECT *, lead(rn) OVER w AS nrn, lead(h) OVER w AS nh, lead(inside) OVER w AS nin, lead(time) OVER w AS nt
      FROM tg WINDOW w AS (PARTITION BY vid ORDER BY rn))%s",
    .rb_sql(p),
    hw_nm,
    hg_nm,
    spd_sql
  )
  # the time-budget candidates: a silence that begins within radius_in of a port (gb), and a run inside a port with
  # the pings either side of it (sb); `gmin` keeps gb to the silences that can matter
  budget_ctes <- function(gmin) {
    sprintf(
      ",
sa AS (SELECT vid, rn, time, lon, lat, lead(rn) OVER w AS nrn, lead(time) OVER w AS nt, lead(lon) OVER w AS nlon,
              lead(lat) OVER w AS nlat FROM seq WINDOW w AS (PARTITION BY vid ORDER BY rn)),
gb AS (SELECT t.vid, t.h, t.rn AS s, sa.nrn AS e, t.time AS t_s, sa.nt AS t_e, epoch(sa.nt - t.time) / 3600 AS gap_h,
              %s AS d1, %s AS d2
       FROM tg t JOIN sa ON sa.vid = t.vid AND sa.rn = t.rn JOIN harb hm ON hm.pid = t.h
       WHERE t.near_in AND sa.nrn IS NOT NULL AND epoch(sa.nt - t.time) >= %f * 3600),
sb AS (SELECT r.vid, r.h, r.s, r.e, r.t_s, r.t_e, epoch(n.time - pv.time) / 3600 AS gap_h, %s AS d1, %s AS d2
       FROM runs r JOIN seq pv ON pv.vid = r.vid AND pv.rn = r.s - 1 JOIN seq n ON n.vid = r.vid AND n.rn = r.e + 1
       JOIN harb hm ON hm.pid = r.h)",
      dm("sa.lon", "sa.lat"),
      dm("sa.nlon", "sa.nlat"),
      gmin,
      dm("pv.lon", "pv.lat"),
      dm("n.lon", "n.lat")
    )
  }

  ## the minimum from the data -----------------------------------------------------------------------------------
  if (valley) {
    cand <- if (budget) {
      paste0(
        pre,
        budget_ctes(0.25),
        "
SELECT gb.gap_h - (gb.d1 + gb.d2) / (spd.v * 1852) AS h FROM gb JOIN spd USING (vid)
UNION ALL SELECT sb.gap_h - (sb.d1 + sb.d2) / (spd.v * 1852) FROM sb JOIN spd USING (vid)"
      )
    } else {
      paste0(
        pre,
        ",
sa AS (SELECT vid, rn, lead(time) OVER w AS nt FROM seq WINDOW w AS (PARTITION BY vid ORDER BY rn))
SELECT epoch(sa.nt - t.time) / 3600 AS h FROM tg t JOIN sa USING (vid, rn) WHERE t.near_in AND sa.nt IS NOT NULL
  AND epoch(sa.nt - t.time) >= 900
UNION ALL SELECT epoch(t_e - t_s) / 3600 FROM runs"
      )
    }
    G <- .rb_dwell_valley(DBI::dbGetQuery(con, cand)$h)
    message(sprintf(
      "rb_create_port_calls(): min_dwell_s from the data, %.0f s (%.2f h)",
      G * 3600,
      G
    ))
  }
  # the rules count in hours
  if (!valley) {
    G <- min_dwell_s / 3600
  }
  G_s <- if (valley) G * 3600 else min_dwell_s
  gmin <- min(c(G, hg$g_h))

  budget_seeds <- if (budget) {
    sprintf(
      "
          UNION ALL
          SELECT gb.vid, gb.h, gb.s, gb.e, gb.t_s, gb.t_e, 'gap_budget' FROM gb JOIN spd USING (vid) LEFT JOIN hg ON hg.pid = gb.h
          WHERE gb.gap_h >= coalesce(hg.g_h, %1$f) AND gb.gap_h - (gb.d1 + gb.d2) / (spd.v * 1852) >= coalesce(hg.g_h, %1$f)
          UNION ALL
          SELECT sb.vid, sb.h, sb.s, sb.e, sb.t_s, sb.t_e, 'span_budget' FROM sb JOIN spd USING (vid) LEFT JOIN hg ON hg.pid = sb.h
          WHERE sb.gap_h - (sb.d1 + sb.d2) / (spd.v * 1852) >= coalesce(hg.g_h, %1$f)",
      G
    )
  } else {
    ""
  }
  # The pair guard (pair_away_m): a vessel's pairs never overlap (an arrival and the departure next to it), so each ping
  # goes to the pair it falls in by an ASOF join; a ping not at the pair's port and farther than pair_away_m from its
  # polygon drops the pair. Only pings at another port or at sea are measured.
  guard_sql <- if (is.null(events) || is.null(pair_away_m)) {
    ",\necall_kept AS (SELECT * FROM ecall)"
  } else {
    sprintf(
      ",
pa AS (SELECT s.vid, s.time, s.lon, s.lat, t.h FROM seq s LEFT JOIN tg t USING (vid, rn)),
ej AS (SELECT p.time, p.lon, p.lat, p.h, e.vid, e.t_in, e.t_out, e.pid
       FROM pa p ASOF JOIN (SELECT vid, pid, t_in, t_out FROM ecall) e ON e.vid = p.vid AND e.t_in < p.time),
away AS (SELECT DISTINCT ej.vid, ej.t_in FROM ej JOIN harb hm ON hm.pid = ej.pid
         WHERE ej.time < ej.t_out AND ej.h IS DISTINCT FROM ej.pid AND %s > %f),
ecall_kept AS (SELECT e.* FROM ecall e ANTI JOIN away a ON a.vid = e.vid AND a.t_in = e.t_in)",
      dm("ej.lon", "ej.lat"),
      pair_away_m
    )
  }
  sql <- sprintf(
    "%s%s,
seeds AS (SELECT vid, h, rn AS s, nrn AS e, time AS t_s, nt AS t_e,
                 CASE WHEN inside OR nin THEN 'tag_then_gap' ELSE 'gap_near_port' END AS rule
          FROM a LEFT JOIN hg ON hg.pid = a.h
          WHERE nrn = rn + 1 AND nh = h AND near_in AND epoch(nt - time) >= coalesce(hg.g_h, %f) * 3600
          UNION ALL
          SELECT vid, h, s, e, t_s, t_e, 'tag_span' FROM runs LEFT JOIN hg ON hg.pid = runs.h
          WHERE epoch(t_e - t_s) >= coalesce(hg.g_h, %f) * 3600%s),
ext AS (SELECT sd.vid, sd.h, least(sd.s, coalesce(r1.s, sd.s)) AS s, greatest(sd.e, coalesce(r2.e, sd.e)) AS e,
               least(sd.t_s, coalesce(r1.t_s, sd.t_s)) AS t_s, greatest(sd.t_e, coalesce(r2.t_e, sd.t_e)) AS t_e, sd.rule
        FROM seeds sd
        LEFT JOIN runs r1 ON r1.vid = sd.vid AND r1.h = sd.h AND sd.s BETWEEN r1.s AND r1.e
        LEFT JOIN runs r2 ON r2.vid = sd.vid AND r2.h = sd.h AND sd.e BETWEEN r2.s AND r2.e),
m AS (SELECT *, max(e) OVER (PARTITION BY vid, h ORDER BY s, e ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS pe FROM ext),
g AS (SELECT *, sum(CASE WHEN pe IS NULL OR s > pe + 1 THEN 1 ELSE 0 END) OVER (PARTITION BY vid, h ORDER BY s, e) AS grp FROM m),
pcall AS (SELECT vid, h AS pid, min(t_s) AS t_in, max(t_e) AS t_out, list_distinct(list(rule)) AS rules FROM g GROUP BY vid, h, grp),
ev AS (SELECT vid, time, io, port_id AS hid_pid, good,
              lead(io) OVER w AS nio, lead(time) OVER w AS nt, lead(port_id) OVER w AS nh, lead(good) OVER w AS ngood
       FROM (%s) WINDOW w AS (PARTITION BY vid ORDER BY time, io)),
ecall AS (SELECT vid, hid_pid AS pid, time AS t_in, nt AS t_out, ['event_pair'] AS rules
          FROM ev LEFT JOIN hg ON hg.pid = ev.hid_pid
          WHERE io = 'I' AND nio = 'U' AND good AND ngood AND hid_pid IS NOT NULL AND nh = hid_pid
            AND epoch(nt - time) >= coalesce(hg.g_h, %f) * 3600)%s,
u AS (SELECT vid, pid, t_in, t_out, rules, 'ping' AS src FROM pcall
      UNION ALL SELECT vid, pid, t_in, t_out, rules, 'ev' FROM ecall_kept),
m2 AS (SELECT *, max(t_out) OVER (PARTITION BY vid, pid ORDER BY t_in, t_out ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS pe FROM u),
g2 AS (SELECT *, sum(CASE WHEN pe IS NULL OR t_in > pe THEN 1 ELSE 0 END) OVER (PARTITION BY vid, pid ORDER BY t_in, t_out) AS grp FROM m2),
st AS (SELECT vid, pid, min(t_in) AS T_in, max(t_out) AS T_out,
              min(t_in) FILTER (src = 'ping') AS T_in_ping, max(t_out) FILTER (src = 'ping') AS T_out_ping,
              min(t_in) FILTER (src = 'ev') AS T_in_ev, max(t_out) FILTER (src = 'ev') AS T_out_ev,
              array_to_string(list_sort(list_distinct(flatten(list(rules)))), '+') AS evidence
       FROM g2 GROUP BY vid, pid, grp)
SELECT vid, year(T_in) AS year, row_number() OVER (PARTITION BY vid ORDER BY T_in, T_out, pid) AS port_call_id,
       pid AS port_id, T_in, T_out, epoch(T_out - T_in) / 3600 AS dur_h,
       CASE WHEN evidence LIKE '%%event_pair%%' THEN 'event_pair'
            WHEN evidence LIKE '%%tag_then_gap%%' THEN 'tag_then_gap'
            WHEN evidence LIKE '%%tag_span%%' THEN 'tag_span'
            WHEN evidence LIKE '%%gap_near_port%%' THEN 'gap_near_port'
            WHEN evidence LIKE '%%span_budget%%' THEN 'span_budget'
            ELSE 'gap_budget' END AS rule,
       evidence, T_in_ping, T_out_ping, T_in_ev, T_out_ev, 'reconstructed' AS basis
FROM st WHERE %s",
    pre,
    if (budget) budget_ctes(gmin) else "",
    G,
    G,
    budget_seeds,
    ev_sql,
    G,
    guard_sql,
    .rb_window_sql(window)
  )
  out <- dplyr::tbl(con, dplyr::sql(sql))
  out <- dplyr::rename(
    out,
    !!!stats::setNames(rlang::syms("vid"), map[["vid"]])
  )
  if (lazy_in) {
    attr(out, "min_dwell_s") <- G_s
    return(.rb_hold(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  out <- .rb_as_given(out[order(out[[map[["vid"]]]], out$T_in), ], pings)
  attr(out, "min_dwell_s") <- G_s
  out
}

# The port events both "dwell" and "visits" take: their columns, and that they have been judged.
.rb_check_events <- function(events, need) {
  if (is.null(events)) {
    return(invisible())
  }
  if (!(is.data.frame(events) || inherits(events, "tbl_lazy"))) {
    stop("`events` must be a data frame or a lazy DuckDB table.", call. = FALSE)
  }
  miss <- setdiff(need, colnames(events))
  if (length(miss)) {
    rlang::abort(c(
      sprintf("`events` must have %s.", paste0("`", miss, "`", collapse = ", ")),
      i = if ("good" %in% miss) "`good` says which events may be trusted: it is added by `rb_flag_port_event()`."
    ))
  }
}
.rb_check_speed_kn <- function(speed_kn) {
  if (
    !is.null(speed_kn) &&
      !identical(speed_kn, "vessel") &&
      !(is.numeric(speed_kn) && length(speed_kn) == 1 && speed_kn > 0)
  ) {
    stop(
      "`speed_kn` must be NULL, a speed in knots or \"vessel\".",
      call. = FALSE
    )
  }
}
# The CTE `spd` (vid, v): each vessel's speed in knots, from its pings in the CTE `seq` (vid, time, lon, lat, rn).
.rb_speed_ctes <- function(speed_kn, speed_fallback_kn) {
  if (identical(speed_kn, "vessel")) {
    sprintf(
      ",
legs AS (SELECT vid, 2 * 6371000 * asin(sqrt(pow(sin(radians(lead(lat) OVER w - lat) / 2), 2) +
                cos(radians(lat)) * cos(radians(lead(lat) OVER w)) * pow(sin(radians(lead(lon) OVER w - lon) / 2), 2))) AS d,
                epoch(lead(time) OVER w - time) AS dt
         FROM seq WINDOW w AS (PARTITION BY vid ORDER BY rn)),
spd0 AS (SELECT vid, count(*) AS n, quantile_cont(d / dt * 3600 / 1852, 0.75) AS v FROM legs
         WHERE dt BETWEEN 60 AND 7200 AND d / dt * 3600 / 1852 BETWEEN 2 AND 30 GROUP BY vid),
spd AS (SELECT v0.vid, CASE WHEN spd0.n >= 20 THEN spd0.v ELSE %f END AS v
        FROM (SELECT DISTINCT vid FROM seq) v0 LEFT JOIN spd0 USING (vid))",
      speed_fallback_kn
    )
  } else if (!is.null(speed_kn)) {
    sprintf(",\nspd AS (SELECT DISTINCT vid, %f AS v FROM seq)", speed_kn)
  } else {
    ""
  }
}

# The minimum dwell from the data (rb_create_port_calls(min_dwell_s = "valley"), plan 031 ask a): the low point of
# the density of the candidate calls' log lengths, between the highest mode under an hour (pass-throughs, the
# vessel's runs through a port) and the highest mode over two hours (calls). Lengths under a minute or over two
# days are left out. It takes and gives hours.
.rb_dwell_valley <- function(h) {
  h <- h[is.finite(h) & h > 1 / 60 & h < 48]
  if (length(h) < 50) {
    stop(
      "Too few candidate port calls to set `min_dwell_s` from the data; give it in seconds.",
      call. = FALSE
    )
  }
  d <- stats::density(log10(h), n = 512)
  lo <- which(d$x < 0)
  hi <- which(d$x > log10(2))
  if (!length(lo) || !length(hi)) {
    stop(
      "The candidate port calls show no pass-throughs and calls to set `min_dwell_s` between; give it in seconds.",
      call. = FALSE
    )
  }
  p1 <- lo[which.max(d$y[lo])]
  p2 <- hi[which.max(d$y[hi])]
  b <- seq(p1, p2)
  10^d$x[b[which.min(d$y[b])]]
}

# The port calls of method "visits" (fishycode plan 092 §13.4): every run of pings and good port events in one port, and
# every silence between two pings outside the ports in which the vessel had time for a port. Nothing is dropped for its
# length; the two lengths, heard (dur_h) and at most (dur_max_h), go with each.
#
# Two passes over the track: the vessel's speed and its usual step at sea first (one row a vessel and year), then the
# runs and the silences. The step is that of the pings alone, by calendar year, since a vessel's reports grew from one
# an hour to one a minute over the years. The result is made at once, also for a lazy table: it is small beside the
# track, and the voyages read it more than once.
.rb_visits <- function(pings, ports, map, events, window, crs_m, speed_kn, speed_fallback_kn, silence_steps) {
  .rb_check_events(events, c("vid", "time", "port_id", "good"))
  .rb_check_speed_kn(speed_kn)
  if (!(is.numeric(silence_steps) && length(silence_steps) == 1 && !is.na(silence_steps) && silence_steps >= 0)) {
    stop("`silence_steps` must be one number, 0 or more (`Inf` for no port calls from silences).", call. = FALSE)
  }
  lazy_in <- inherits(pings, "tbl_lazy")
  con <- .rb_con_for(pings, events)
  .rb_extension(con, "spatial")
  hb <- sf::st_make_valid(sf::st_transform(ports, 4326))
  p <- .rb_as_lazy(.rb_std_in(pings, map), con) |>
    dplyr::filter(!is.na(time), !is.na(lon), !is.na(lat))
  told <- if ("speed" %in% colnames(p)) "TRY_CAST(speed AS DOUBLE)" else "NULL::DOUBLE"
  track_sql <- sprintf("SELECT vid, time, lon, lat, %s AS speed FROM (%s)", told, .rb_sql(p))
  p <- dplyr::select(p, vid, time, lon, lat)
  p_sql <- .rb_ping_port_sql(p, hb, con)
  silences <- !is.null(speed_kn) && is.finite(silence_steps)

  # Each port in metres: its polygon, a point in it, and how far the polygon reaches from that point. The way from a
  # ping to the polygon is at most the way to the point, and at least that less the reach.
  gm <- sf::st_geometry(sf::st_transform(hb, crs_m))
  pt <- suppressWarnings(sf::st_point_on_surface(gm))
  xy <- sf::st_coordinates(pt)
  hw <- data.frame(
    port_id = hb$port_id,
    poly_m = sf::st_as_text(gm, digits = 15),
    x = xy[, 1],
    y = xy[, 2],
    reach = vapply(seq_along(gm), function(i) {
      co <- sf::st_coordinates(gm[i])
      max(sqrt((co[, 1] - xy[i, 1])^2 + (co[, 2] - xy[i, 2])^2))
    }, numeric(1))
  )
  harb <- sprintf(
    "(SELECT port_id AS pid, x, y, reach, ST_GeomFromText(poly_m) AS gm FROM %s)",
    .rb_register(con, hw, "rb_hw_")
  )
  ev_sql <- if (is.null(events)) {
    ""
  } else {
    sprintf(
      "UNION ALL SELECT DISTINCT vid, time, NULL, NULL, port_id, 0 FROM (%s) WHERE good AND time IS NOT NULL AND port_id IS NOT NULL",
      .rb_sql(.rb_as_lazy(.rb_side_in(events, map), con))
    )
  }

  # pass 1: a row a vessel with its speed (y NULL), and a row a vessel and year with its usual step at sea
  own <- .rb_temp_table(
    con,
    sprintf(
      "
WITH seq AS (SELECT *, row_number() OVER (PARTITION BY vid ORDER BY time, lon, lat) AS rn FROM (%s))%s,
sea AS (SELECT vid, year(time) AS y, epoch(lead(time) OVER w - time) AS dt, port_id, lead(port_id) OVER w AS p9
        FROM seq WINDOW w AS (PARTITION BY vid ORDER BY rn))
SELECT vid, y, median(dt) AS step, NULL::DOUBLE AS v FROM sea
WHERE port_id IS NULL AND p9 IS NULL AND dt > 0 GROUP BY vid, y%s",
      p_sql,
      .rb_speed_ctes(speed_kn, speed_fallback_kn),
      if (is.null(speed_kn)) "" else "\nUNION ALL SELECT vid, NULL, NULL, v FROM spd"
    )
  )
  # pass 2: the pings and events in port, each with what comes before and after it, and the silences at sea, longer
  # than `silence_steps` steps. An event has no position of its own here: it is at its port.
  near <- .rb_temp_table(
    con,
    sprintf(
      "
SELECT w.*, own.step FROM (
  SELECT *, lag(port_id) OVER w AS p0, lag(time) OVER w AS t0, lag(lon) OVER w AS lon0, lag(lat) OVER w AS lat0,
         lead(port_id) OVER w AS p9, lead(time) OVER w AS t9, lead(lon) OVER w AS lon9, lead(lat) OVER w AS lat9
  FROM (SELECT vid, time, lon, lat, port_id, 1 AS ping FROM (%s) %s)
  WINDOW w AS (PARTITION BY vid ORDER BY time, ping, lon, lat, port_id)) w
LEFT JOIN (SELECT * FROM %s WHERE y IS NOT NULL) own ON own.vid = w.vid AND own.y = year(w.time)
WHERE port_id IS NOT NULL OR (%s AND p9 IS NULL AND epoch(t9 - time) > %s * own.step)",
      p_sql,
      ev_sql,
      own,
      if (silences) "true" else "false",
      if (silences) format(silence_steps, digits = 15) else "0"
    )
  )
  to_m <- function(lon, lat) {
    sprintf("ST_Transform(ST_Point(%s, %s), 'EPSG:4326', 'EPSG:%d', always_xy := true)", lon, lat, as.integer(crs_m))
  }
  # seconds to sail a way of d metres at the vessel's speed; none where the speed or the way is not known
  sail <- function(d) sprintf("coalesce(%s / (v * 1852 / 3600), 0)", d)
  sql <- sprintf(
    "
WITH harb AS MATERIALIZED %1$s,
spd AS (SELECT vid, v FROM %2$s WHERE y IS NULL),
-- the runs: a row in port opens one where the row before it was not in the same port
r AS (SELECT *, sum(CASE WHEN p0 IS NOT DISTINCT FROM port_id THEN 0 ELSE 1 END)
                  OVER (PARTITION BY vid ORDER BY time, ping, lon, lat, port_id ROWS UNBOUNDED PRECEDING) AS g
      FROM %3$s WHERE port_id IS NOT NULL),
v0 AS (SELECT vid, g, any_value(port_id) AS pid, min(time) AS T_in, max(time) AS T_out,
              min(time) FILTER (ping = 1) AS T_in_ping, max(time) FILTER (ping = 1) AS T_out_ping,
              min(time) FILTER (ping = 0) AS T_in_ev, max(time) FILTER (ping = 0) AS T_out_ev,
              any_value(struct_pack(t := t0, lon := lon0, lat := lat0, pid := p0)) FILTER (p0 IS DISTINCT FROM port_id) AS b,
              any_value(struct_pack(t := t9, lon := lon9, lat := lat9, pid := p9)) FILTER (p9 IS DISTINCT FROM port_id) AS a
       FROM r GROUP BY vid, g),
-- the way in and out: from the ping before and to the ping after, or from and to the port an event names
v1 AS (SELECT v0.*, spd.v,
              ST_Distance(CASE WHEN b.lon IS NULL THEN ST_Point(hb.x, hb.y) ELSE %4$s END, h.gm) AS d0,
              ST_Distance(CASE WHEN a.lon IS NULL THEN ST_Point(ha.x, ha.y) ELSE %5$s END, h.gm) AS d9
       FROM v0 LEFT JOIN spd USING (vid) LEFT JOIN harb h ON h.pid = v0.pid
       LEFT JOIN harb hb ON hb.pid = v0.b.pid LEFT JOIN harb ha ON ha.pid = v0.a.pid),
heard AS (SELECT vid, pid, T_in, T_out,
                 CASE WHEN b.t IS NULL OR a.t IS NULL THEN 'inf'::DOUBLE
                      ELSE epoch(a.t - b.t) - %6$s - %7$s END AS most_s,
                 'visit' AS rule,
                 CASE WHEN T_in_ev IS NULL THEN 'pings' WHEN T_in_ping IS NULL THEN 'events' ELSE 'events+pings' END AS evidence,
                 T_in_ping, T_out_ping, T_in_ev, T_out_ev,
                 CASE WHEN b.t IS NULL AND a.t IS NULL THEN 'both' WHEN b.t IS NULL THEN 'start' WHEN a.t IS NULL THEN 'end' END AS edge
          FROM v1)",
    harb,
    own,
    near,
    to_m("b.lon", "b.lat"),
    to_m("a.lon", "a.lat"),
    sail("d0"),
    sail("d9")
  )
  if (silences) {
    # Of the ports a silence can hold, the one with the shortest way there and on. A port is measured only where its
    # shortest possible way is not beyond the longest possible way to another.
    sql <- sprintf(
      "%s,
s AS (SELECT *, row_number() OVER () AS k, ST_X(m0) AS x0, ST_Y(m0) AS y0, ST_X(m9) AS x9, ST_Y(m9) AS y9
      FROM (SELECT n.vid, time AS t0, t9, epoch(t9 - time) AS dt, %s * step AS least_s, v * 1852 / 3600 AS ms, %s AS m0, %s AS m9
            FROM %s n JOIN spd USING (vid) WHERE port_id IS NULL)),
c0 AS (SELECT s.k, h.pid, h.reach, sqrt((x0 - x)^2 + (y0 - y)^2) + sqrt((x9 - x)^2 + (y9 - y)^2) AS way
       FROM s JOIN harb h ON h.y BETWEEN s.y0 - (dt - least_s) * ms - h.reach AND s.y0 + (dt - least_s) * ms + h.reach),
c1 AS (SELECT k, pid FROM (SELECT *, min(way) OVER (PARTITION BY k) AS most FROM c0) WHERE way - 2 * reach <= most),
c2 AS (SELECT s.*, h.pid, ST_Distance(m0, h.gm) AS d0, ST_Distance(m9, h.gm) AS d9
       FROM c1 JOIN s USING (k) JOIN harb h USING (pid)),
c3 AS (SELECT * FROM c2 QUALIFY row_number() OVER (PARTITION BY k ORDER BY d0 + d9, pid) = 1),
c4 AS (SELECT vid, pid, t0, t9, d0, d9, ms, CASE WHEN lag(t9) OVER w = t0 AND lag(pid) OVER w = pid THEN 0 ELSE 1 END AS new
       FROM c3 WHERE dt - (d0 + d9) / ms > least_s WINDOW w AS (PARTITION BY vid ORDER BY t0)),
-- silences one after another, with no other ping between them, at one port are one: a vessel moored just outside the
-- polygon sends less often than at sea, and every step of it is a silence
c5 AS (SELECT vid, any_value(pid) AS pid, any_value(ms) AS ms, min(t0) AS t0, max(t9) AS t9, arg_min(d0, t0) AS d0,
              arg_max(d9, t9) AS d9
       FROM (SELECT *, sum(new) OVER (PARTITION BY vid ORDER BY t0 ROWS UNBOUNDED PRECEDING) AS g FROM c4) GROUP BY vid, g),
silent AS (SELECT vid, pid, t0 + to_microseconds(CAST(d0 / ms * 1e6 AS BIGINT)) AS T_in,
                  t9 - to_microseconds(CAST(d9 / ms * 1e6 AS BIGINT)) AS T_out,
                  epoch(t9 - t0) - (d0 + d9) / ms AS most_s, 'silence' AS rule, 'silence' AS evidence,
                  NULL::TIMESTAMP AS T_in_ping, NULL::TIMESTAMP AS T_out_ping, NULL::TIMESTAMP AS T_in_ev,
                  NULL::TIMESTAMP AS T_out_ev, NULL AS edge
           FROM c5)",
      sql,
      format(silence_steps, digits = 15),
      to_m("lon", "lat"),
      to_m("lon9", "lat9"),
      near
    )
  }
  sql <- sprintf(
    "%s
SELECT vid, year(T_in) AS year, row_number() OVER (PARTITION BY vid ORDER BY T_in, T_out, pid) AS port_call_id,
       pid AS port_id, T_in, T_out, epoch(T_out - T_in) / 3600 AS dur_h,
       CASE WHEN most_s < epoch(T_out - T_in) THEN epoch(T_out - T_in) ELSE most_s END / 3600 AS dur_max_h, rule, evidence,
       T_in_ping, T_out_ping, T_in_ev, T_out_ev, 'reconstructed' AS basis, edge
FROM (SELECT * FROM heard%s) WHERE %s",
    sql,
    if (silences) " UNION ALL SELECT * FROM silent" else "",
    .rb_window_sql(window)
  )
  visits <- .rb_temp_table(con, sql)
  # for a lazy table the result alone stays on the caller's connection; the steps are dropped as the call ends
  out <- dplyr::tbl(con, .rb_temp_table(con, .rb_visit_speed_sql(visits, track_sql), keep = lazy_in))
  out <- dplyr::rename(out, !!!stats::setNames(rlang::syms("vid"), map[["vid"]]))
  if (lazy_in) {
    return(out)
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  .rb_as_given(out[order(out[[map[["vid"]]]], out$port_call_id), ], pings)
}

# Each visit with its `slow_kn` and `left_kn` (the help page of rb_create_port_calls() has them): the slowest step from ping
# to ping that touches the visit, and the fastest step or told speed from its end to the vessel's next visit. Two pings of
# one second make no step. A silence was not heard, so it has neither, and is no "next visit".
.rb_visit_speed_sql <- function(visits, track_sql) {
  sprintf(
    "
WITH p AS (SELECT * FROM (%2$s) WHERE vid IN (SELECT vid FROM %1$s)),
s AS (SELECT *, 2 * 3440.065 * asin(least(1, sqrt(pow(sin(radians(lat2 - lat) / 2), 2)
                  + cos(radians(lat)) * cos(radians(lat2)) * pow(sin(radians(lon2 - lon) / 2), 2))))
               / nullif(epoch(time2 - time) / 3600, 0) AS kn
      FROM (SELECT *, lead(time) OVER w AS time2, lead(lon) OVER w AS lon2, lead(lat) OVER w AS lat2
            FROM p WINDOW w AS (PARTITION BY vid ORDER BY time, lon, lat))),
v AS (SELECT vid, port_call_id, T_in, T_out, lead(T_in) OVER (PARTITION BY vid ORDER BY T_in, port_call_id) AS t_next
      FROM %1$s WHERE rule = 'visit'),
-- a ping meets the latest visit that began by then. Its step touches that visit if the ping is in it, and the next one
-- if the step reaches it; a step over a visit that no ping was heard in touches that one too
i AS (SELECT s.*, v.port_call_id, v.T_out, v.t_next FROM s ASOF JOIN v ON s.vid = v.vid AND s.time >= v.T_in),
inside AS (SELECT vid, port_call_id, kn FROM i WHERE time <= T_out),
into_it AS (SELECT v.vid, v.port_call_id, s.kn FROM v ASOF JOIN s ON s.vid = v.vid AND s.time < v.T_in WHERE s.time2 >= v.T_in),
slow AS (SELECT vid, port_call_id, min(kn) AS slow_kn FROM (SELECT * FROM inside UNION ALL SELECT * FROM into_it) GROUP BY ALL),
-- a step over a whole visit is counted for the visits it passes by into_it, and leaves each of them
over AS (SELECT v.vid, v.port_call_id, s.kn FROM v ASOF JOIN s ON s.vid = v.vid AND s.time < v.T_in WHERE s.time2 > v.T_out),
fast AS (SELECT vid, port_call_id, max(kn) AS left_kn FROM (
           SELECT vid, port_call_id, kn FROM i WHERE time2 > T_out AND (t_next IS NULL OR time < t_next)
           UNION ALL SELECT vid, port_call_id, speed FROM i WHERE time > T_out AND (t_next IS NULL OR time < t_next)
           UNION ALL SELECT * FROM over) GROUP BY ALL)
SELECT o.*, slow_kn, left_kn FROM %1$s o LEFT JOIN slow USING (vid, port_call_id) LEFT JOIN fast USING (vid, port_call_id)",
    visits,
    track_sql
  )
}

#' Which visits to a port end a voyage?
#'
#' [rb_create_port_calls()] with `method = "visits"` gives every visit to a port, however short. This chooses, among them,
#' the port calls: those that part two voyages. A vessel that passes through a port's area has made no port call.
#'
#' 1. A visit is a port call if **the vessel stood still in it**, however short it was: the slowest step from ping to ping
#'    that touches it (`slow_kn`) is under `still_kn`.
#' 2. Where the track does not show that, a visit is a port call if it can have lasted `min_dwell_s`. Pings can be too far
#'    apart to show a stop, and a visit known only from a port report may have none.
#' 3. Where the vessel's record begins or ends in port, that visit is a port call.
#' 4. Two port calls, one after the other at one port, **with no sailing between them, are one**: no step and no told speed
#'    of `still_kn` or more (`left_kn`). A silence between them at that port is part of it. Otherwise a moored vessel whose position wanders over the port's edge would make a
#'    voyage each time.
#'
#' *What the numbers rest on.* On the Icelandic fleet of 2007 to 2026, `still_kn` of a half, one and two knots gave 2.21,
#' 2.26 and 2.33 million port calls, and agreed almost equally well with the skippers' own trips and with the landings. Of
#' the gaps between the skippers' trips of 2023 it found 99.1 %, where two hours alone found 97.2 %, and cut 6.1 % of their
#' trips inside, against 4.7 %.
#'
#' @param visits The visits, from `rb_create_port_calls(method = "visits")`: a data frame or a lazy DuckDB table. With port
#'   events that tell of most visits, leave its silences out first: `dplyr::filter(visits, rule == "visit")`.
#' @param still_kn Under this speed, in knots, the vessel stands still. 0 leaves rules 1 and 4 out.
#' @param min_dwell_s For rule 2, in seconds: two hours by default. `Inf` leaves the rule out.
#' @param apart Optional times at which the vessel is known to have been somewhere else, such as hauled out on land: `vid`
#'   and `time`. Two port calls with such a time between them are not made one.
#'
#' @return The port calls: the columns of `visits`, one row each, with `n_visits`, how many visits it is made of. One of
#'   several visits has the `port_call_id` of the first, runs from the first's `T_in` to the last's `T_out`, and has the
#'   longest of their lengths or that whole time, whichever is more. A data frame for data frame input, else a lazy table.
#' @family trip
#' @export
#' @examples
#' box <- sf::st_polygon(list(cbind(-20 + c(-1, 1, 1, -1, -1) / 50, 64 + c(-1, -1, 1, 1, -1) / 50)))
#' ports <- sf::st_sf(port_id = "home", geometry = sf::st_sfc(box, crs = 4326))
#' # in port for twenty minutes, tied up; later through the port's area at speed
#' pings <- data.frame(
#'   vid = 1, time = as.POSIXct("2024-01-01", tz = "UTC") + 600 * 0:11,
#'   lon = c(-20.2, -20.1, -20, -20, -20, -20.1, -20.2, -20.3, -20.15, -20, -19.85, -19.7), lat = 64
#' )
#' visits <- rb_create_port_calls(pings, ports, method = "visits")
#' visits[c("T_in", "T_out", "slow_kn")]
#' rb_select_port_calls(visits)[c("T_in", "T_out", "slow_kn")]
rb_select_port_calls <- function(visits, still_kn = 1, min_dwell_s = 7200, apart = NULL) {
  if (!(is.data.frame(visits) || inherits(visits, "tbl_lazy"))) {
    rlang::abort("`visits` must be a data frame or a lazy DuckDB table.")
  }
  need <- c("vid", "port_call_id", "port_id", "T_in", "T_out", "dur_h", "dur_max_h", "rule", "evidence", "edge", "slow_kn", "left_kn")
  miss <- setdiff(need, colnames(visits))
  if (length(miss)) {
    rlang::abort(sprintf(
      "`visits` must have %s: give the visits of `rb_create_port_calls(method = \"visits\")`.",
      paste0("`", miss, "`", collapse = ", ")
    ))
  }
  one <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 0
  if (!one(still_kn) || !is.finite(still_kn)) {
    rlang::abort("`still_kn` must be one speed in knots, 0 or more.")
  }
  if (!one(min_dwell_s)) {
    rlang::abort("`min_dwell_s` must be one number of seconds, 0 or more.")
  }
  if (!is.null(apart) && !all(c("vid", "time") %in% colnames(apart))) {
    rlang::abort("`apart` must have `vid` and `time`.")
  }
  lazy_in <- inherits(visits, "tbl_lazy")
  con <- .rb_con_for(visits, apart)
  .rb_scope()
  all_cols <- colnames(visits)
  whole <- c("port_call_id", "T_in", "T_out", "dur_h", "dur_max_h", "evidence", "rule", "edge", "slow_kn", "left_kn", "n_visits")
  lows <- intersect(c("T_in_ping", "T_in_ev"), all_cols)
  tops <- intersect(c("T_out_ping", "T_out_ev"), all_cols)
  # the other columns are the first visit's
  rest <- setdiff(all_cols, c("vid", whole, lows, tops))
  id <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  agg <- c(
    sprintf("first(%1$s ORDER BY T_in, port_call_id) AS %1$s", id(rest)),
    sprintf("min(%1$s) AS %1$s", lows),
    sprintf("max(%1$s) AS %1$s", tops)
  )
  ap <- if (is.null(apart)) {
    "SELECT NULL::DOUBLE AS vid, NULL::TIMESTAMP AS time WHERE false"
  } else {
    .rb_sql(dplyr::select(.rb_as_lazy(apart, con), "vid", "time"))
  }
  sql <- sprintf(
    "
WITH k AS (SELECT *, edge IS NOT NULL OR coalesce(slow_kn < %1$s, false) OR coalesce(dur_max_h * 3600 >= %2$s, false) AS rb_keep
           FROM (%3$s)),
-- a silence has no speed of its own, and the speed from the visit before it covers it
h AS (SELECT * REPLACE (CASE WHEN rule = 'visit' THEN left_kn ELSE
                          coalesce(last_value(CASE WHEN rule = 'visit' THEN coalesce(left_kn, 0) END IGNORE NULLS) OVER w, 'inf'::DOUBLE)
                        END AS left_kn), left_kn AS rb_left
      FROM k WINDOW w AS (PARTITION BY vid ORDER BY T_in, port_call_id ROWS UNBOUNDED PRECEDING)),
-- a visit left out lies between two port calls: what the vessel did after it counts as between them, and it was under way in it
g AS (SELECT *, count(*) FILTER (rb_keep) OVER (PARTITION BY vid ORDER BY T_in, port_call_id ROWS UNBOUNDED PRECEDING) AS rb_g FROM h),
b AS (SELECT vid, rb_g, max(left_kn) AS top_left, max(CASE WHEN NOT rb_keep THEN slow_kn END) AS top_by
      FROM g GROUP BY ALL),
c AS (SELECT g.*, lag(port_id) OVER w AS p0, lag(T_out) OVER w AS out0, lag(greatest(coalesce(top_left, 0), coalesce(top_by, 0))) OVER w AS top0
      FROM g JOIN b USING (vid, rb_g) WHERE rb_keep WINDOW w AS (PARTITION BY vid ORDER BY T_in, port_call_id)),
a AS (SELECT DISTINCT c.vid, c.port_call_id FROM c JOIN (%4$s) a ON a.vid = c.vid AND a.time > c.out0 AND a.time < c.T_in),
j AS (SELECT c.*, coalesce(port_id = p0 AND top0 < %1$s, false) AND a.vid IS NULL AS rb_join
      FROM c LEFT JOIN a USING (vid, port_call_id)),
n AS (SELECT *, count(*) FILTER (NOT rb_join) OVER (PARTITION BY vid ORDER BY T_in, port_call_id ROWS UNBOUNDED PRECEDING) AS rb_c FROM j),
o AS (SELECT vid, %5$s,
             first(port_call_id ORDER BY T_in, port_call_id) AS port_call_id, count(*)::INTEGER AS n_visits, min(T_in) AS rb_in, max(T_out) AS rb_out,
             max(dur_max_h) AS rb_most, min(slow_kn) AS slow_kn, last(rb_left ORDER BY T_in, port_call_id) AS left_kn,
             CASE WHEN bool_or(contains(evidence, 'events')) AND bool_or(contains(evidence, 'pings')) THEN 'events+pings'
                  WHEN bool_or(contains(evidence, 'events')) THEN 'events' WHEN bool_or(contains(evidence, 'pings')) THEN 'pings'
                  ELSE 'silence' END AS evidence,
             CASE WHEN bool_or(rule = 'visit') THEN 'visit' ELSE 'silence' END AS rule,
             CASE WHEN bool_or(edge IN ('start', 'both')) AND bool_or(edge IN ('end', 'both')) THEN 'both' ELSE min(edge) END AS edge
      FROM n GROUP BY vid, rb_c)
SELECT %6$s, n_visits FROM (SELECT *, rb_in AS T_in, rb_out AS T_out, epoch(rb_out - rb_in) / 3600 AS dur_h,
                                   greatest(rb_most, epoch(rb_out - rb_in) / 3600) AS dur_max_h FROM o)",
    format(still_kn, digits = 15),
    if (is.finite(min_dwell_s)) format(min_dwell_s, digits = 15) else "'inf'::DOUBLE",
    .rb_sql(.rb_as_lazy(visits, con)),
    ap,
    paste(agg[nzchar(agg)], collapse = ", "),
    paste(id(setdiff(all_cols, "n_visits")), collapse = ", ")
  )
  out <- dplyr::tbl(con, .rb_temp_table(con, sql, keep = lazy_in))
  if (lazy_in) {
    return(out)
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  .rb_as_given(out[order(out$vid, out$T_in, out$port_call_id), ], visits)
}

# The port calls of the methods cut from voyages: the time in port between two voyages of one vessel, at the port
# the first ended in, else the port the second began from. The voyages come uncut at New Year (by_year = FALSE), so a
# New Year cut at sea makes no port call; a split at sea or a silence with no port at either side makes none either,
# since neither voyage end has a port. A vessel's opening and closing stays in port are port calls too (`edge`), and a
# port call spans its own pings, strictly between the voyages (an edge call's outer end is itself a ping): until
# 2026.11.24 it ran from the voyage before's last ping to the voyage after's first, and there were no edge calls.
# Each ping is matched once, to the latest gap between voyages that begins at or before it (an ASOF join), and kept
# if it lies inside that gap. No other gap can hold it, since the gaps of a vessel never overlap: in the order of the
# voyages' starts, a gap ends where a voyage begins, and every later gap begins where that voyage or a later one
# ends. Until 2026.12.13.2 every gap was joined to every ping of its vessel and the pings between its ends kept: the
# same port calls, at a cost that grew with gaps times pings per vessel.
.rb_calls_between <- function(voyages, pings, lazy_in, vid_name, time_name, method, window) {
  con <- .rb_con_for(voyages)
  v <- .rb_as_lazy(voyages, con) |>
    dplyr::rename(!!!stats::setNames(rlang::syms(vid_name), "vid"))
  p <- .rb_as_lazy(pings, con) |>
    dplyr::rename(!!!stats::setNames(
      rlang::syms(c(vid_name, time_name)),
      c("vid", "time")
    ))
  win <- .rb_window_sql(window)
  sql <- sprintf(
    "
WITH v AS (SELECT vid, T1, T2, port_from, port_to FROM (%s)),
w AS (SELECT vid, T2 AS T_in, lead(T1) OVER o AS T_out, coalesce(port_to, lead(port_from) OVER o) AS port_id,
             NULL::VARCHAR AS edge
      FROM v WINDOW o AS (PARTITION BY vid ORDER BY T1, T2)),
pe AS (SELECT vid, min(time) AS t_first, max(time) AS t_last FROM (%s) GROUP BY vid),
e0 AS (SELECT v.vid, pe.t_first AS T_in, v.T1 AS T_out, v.port_from AS port_id, 'start' AS edge
       FROM v JOIN pe USING (vid) QUALIFY row_number() OVER (PARTITION BY v.vid ORDER BY v.T1, v.T2) = 1),
e1 AS (SELECT v.vid, v.T2 AS T_in, pe.t_last AS T_out, v.port_to AS port_id, 'end' AS edge
       FROM v JOIN pe USING (vid) QUALIFY row_number() OVER (PARTITION BY v.vid ORDER BY v.T2 DESC, v.T1 DESC) = 1),
-- a gap with no time in it holds no ping; left out, the gaps of a vessel begin at different times
u0 AS (SELECT * FROM w WHERE T_in < T_out UNION ALL SELECT * FROM e0 WHERE T_in < T_out
       UNION ALL SELECT * FROM e1 WHERE T_in < T_out),
-- each port call's own pings, strictly between the voyages (an edge call's outer end is itself a ping)
u AS (SELECT c.vid, c.port_id, c.edge, min(p.time) AS T_in, max(p.time) AS T_out
      FROM (%s) p ASOF JOIN u0 c ON p.vid = c.vid AND p.time >= c.T_in
      WHERE (p.time > c.T_in OR (c.edge = 'start' AND p.time = c.T_in))
        AND (p.time < c.T_out OR (c.edge = 'end' AND p.time = c.T_out))
      GROUP BY c.vid, c.port_id, c.edge, c.T_in, c.T_out),
c AS (SELECT * FROM u WHERE T_out IS NOT NULL AND port_id IS NOT NULL AND %s)
SELECT vid, year(T_in) AS year, row_number() OVER (PARTITION BY vid ORDER BY T_in, T_out, port_id) AS port_call_id,
       port_id, T_in, T_out, epoch(T_out - T_in) / 3600 AS dur_h, '%s' AS rule, '%s' AS evidence,
       T_in AS T_in_ping, T_out AS T_out_ping, NULL::TIMESTAMP AS T_in_ev, NULL::TIMESTAMP AS T_out_ev,
       'reconstructed' AS basis, edge
FROM c",
    .rb_sql(v),
    .rb_sql(p),
    .rb_sql(p),
    win,
    method,
    method
  )
  out <- dplyr::tbl(con, dplyr::sql(sql)) |>
    dplyr::rename(!!!stats::setNames(rlang::syms("vid"), vid_name))
  if (lazy_in) {
    return(.rb_hold(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  out[order(out[[vid_name]], out$T_in), ]
}

# The window of rb_create_port_calls(): NULL, or two date-times in order; a Date is taken as midnight UTC.
.rb_check_window <- function(window) {
  if (is.null(window)) {
    return(NULL)
  }
  if (inherits(window, "Date")) {
    window <- as.POSIXct(format(window), tz = "UTC")
  }
  if (
    !inherits(window, "POSIXct") ||
      length(window) != 2 ||
      anyNA(window) ||
      window[1] >= window[2]
  ) {
    stop(
      "`window` must be NULL or two date-times, `c(from, to)`, with `from` before `to`.",
      call. = FALSE
    )
  }
  window
}
# The port calls that overlap the window [from, to): a call that ends at `from` touches the chunk before and is kept,
# so that rb_merge_port_calls() can join it to the piece that chunk saw.
.rb_window_sql <- function(window) {
  if (is.null(window)) {
    return("TRUE")
  }
  sprintf(
    "T_out >= TIMESTAMP '%s' AND T_in < TIMESTAMP '%s'",
    format(window[1], "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    format(window[2], "%Y-%m-%d %H:%M:%S", tz = "UTC")
  )
}

#' Merge the port calls of chunks into the port calls of the whole series
#'
#' A step-1 builder of the fishing-activity flow, for a long series processed in chunks: it binds the port calls
#' that [rb_create_port_calls()] made chunk by chunk (with `window`) into those of the whole series. The port calls
#' of one vessel at one port that overlap or touch become one, from the earliest `T_in` to the latest `T_out`, and
#' the port calls are numbered per vessel by `T_in`.
#'
#' A chunk sees a port call only as far as its pings reach. A vessel in port over the edge between two chunks is seen
#' by both, each padded with the other's edge ping: the chunk before ends the port call at the first ping after the
#' edge, the chunk after begins it at the last ping before. With `window` both chunks keep their piece, the pieces
#' overlap or touch, and they are merged here. Merging is idempotent: the port calls of one chunk at one port neither
#' overlap nor touch (they are merged within the chunk), so the port calls of a single run come back as they are,
#' renumbered.
#'
#' A piece too short to be a port call in its own chunk (under the minimum dwell, with no silence long enough) is not
#' seen there, and the merged port call then begins (or ends) at the edge ping of the other chunk. A run on the whole
#' series would extend it over the pings inside the port on the other side of the edge, at most the minimum dwell. An
#' event pair is found only by a chunk given both its events. On fishycode's 20 years of Icelandic AIS run a year at a
#' time (1.6 million port calls), the merged port calls were those of a run on each vessel's whole series but for 4
#' short by under an hour at New Year and 77 with an event pair whose events lay in years no chunk was given together
#' (measured without the time budget).
#'
#' With the time budget (`speed_kn` of [rb_create_port_calls()], on by default since ramb 2026.12.13.3), a run of
#' pings in port that crosses an edge is not judged by `span_budget` in either chunk: that rule needs the ping before
#' the run and the ping after it, and each chunk sees one of the two. A port call that only `span_budget` finds is
#' then missed, and one found by another rule too lacks `span_budget` in its `evidence`. Chunks made by vessel, each
#' vessel's whole series in one, have no edge in time and lose nothing.
#'
#' @param calls A data frame or lazy DuckDB table of port calls, the chunks bound (`dplyr::bind_rows()`, or
#'   `dplyr::union_all()` for lazy tables): `vid`, `port_id`, `T_in`, `T_out`, and any of `rule`, `evidence`,
#'   `T_in_ping`, `T_out_ping`, `T_in_ev`, `T_out_ev` and `basis`. Other columns are dropped: their values cannot be
#'   merged. `T_in` and `T_out` must not be missing.
#' @param vid,port_id The columns, if named otherwise.
#'
#' @return One row per merged port call, in the columns of [rb_create_port_calls()] that `calls` has: `vid`, `year`
#'   (of `T_in`), `port_call_id` (numbered per vessel by `T_in` over the whole series), `port_id`, `T_in`, `T_out`,
#'   `dur_h`, then `rule` (the strongest of the merged port calls': event_pair > tag_then_gap > tag_span >
#'   gap_near_port > span_budget > gap_budget, else the first by name), `evidence` (the union), `T_in_ping` and
#'   `T_in_ev` (the earliest), `T_out_ping` and `T_out_ev` (the latest), and `basis`. A data frame for data frame
#'   input, a lazy table for lazy input.
#' @family trip
#' @export
#' @examples
#' # a vessel in a port from 20 December to 10 January, pinged hourly, then at sea
#' port <- sf::st_sf(
#'   port_id = "A",
#'   geometry = sf::st_sfc(sf::st_polygon(list(rbind(
#'     c(-22, 64), c(-21.9, 64), c(-21.9, 64.1), c(-22, 64.1), c(-22, 64)
#'   ))), crs = 4326)
#' )
#' t <- seq(as.POSIXct("2024-12-20", tz = "UTC"), as.POSIXct("2025-01-12", tz = "UTC"), by = "hour")
#' pings <- data.frame(
#'   vid = 1L, time = t, lat = 64.05,
#'   lon = ifelse(t < as.POSIXct("2025-01-10", tz = "UTC"), -21.95, -21)
#' )
#' # two chunks at New Year, each padded with the other's edge ping
#' edge <- as.POSIXct("2025-01-01", tz = "UTC")
#' y1 <- pings[t < edge | t == min(t[t >= edge]), ]
#' y2 <- pings[t >= edge | t == max(t[t < edge]), ]
#' calls <- rbind(
#'   rb_create_port_calls(y1, port, min_dwell_s = 2 * 3600, window = c(min(t), edge)),
#'   rb_create_port_calls(y2, port, min_dwell_s = 2 * 3600, window = c(edge, max(t) + 1))
#' )
#' calls[, c("port_call_id", "T_in", "T_out")] # two pieces of one port call
#' rb_merge_port_calls(calls)[, c("port_call_id", "T_in", "T_out")] # as a run on all the pings gives
rb_merge_port_calls <- function(calls, vid = vid, port_id = port_id) {
  map <- .rb_cols(vid = {{ vid }}, port_id = {{ port_id }})
  .rb_check_input(
    calls,
    "rb_merge_port_calls",
    cols = map,
    types = c(T_in = "time", T_out = "time")
  )
  if (
    is.data.frame(calls) && (anyNA(calls[["T_in"]]) || anyNA(calls[["T_out"]]))
  ) {
    stop(
      "`calls` has port calls with no `T_in` or `T_out`; a port call is merged by its times.",
      call. = FALSE
    )
  }
  .rb_scope()
  lazy_in <- inherits(calls, "tbl_lazy")
  con <- .rb_con_for(calls)
  x <- .rb_as_lazy(.rb_std_in(calls, map), con)
  have <- colnames(x)
  # the merged value of each optional column, in rb_create_port_calls()'s order
  agg <- c(
    rule = "CASE min(rk) WHEN 1 THEN 'event_pair' WHEN 2 THEN 'tag_then_gap' WHEN 3 THEN 'tag_span'
                         WHEN 4 THEN 'gap_near_port' WHEN 5 THEN 'span_budget' WHEN 6 THEN 'gap_budget'
                         ELSE min(rule) END",
    evidence = "nullif(array_to_string(list_sort(list_distinct(flatten(list(string_split(evidence, '+'))))), '+'), '')",
    T_in_ping = "min(T_in_ping)",
    T_out_ping = "max(T_out_ping)",
    T_in_ev = "min(T_in_ev)",
    T_out_ev = "max(T_out_ev)",
    basis = "min(basis)"
  )
  agg <- agg[names(agg) %in% have]
  rk <- if ("rule" %in% have) {
    ", CASE rule WHEN 'event_pair' THEN 1 WHEN 'tag_then_gap' THEN 2 WHEN 'tag_span' THEN 3
               WHEN 'gap_near_port' THEN 4 WHEN 'span_budget' THEN 5 WHEN 'gap_budget' THEN 6 ELSE 99 END AS rk"
  } else {
    ""
  }
  keep <- c("vid", "port_id", "T_in", "T_out", names(agg))
  # One order, numbered once, for both windows: two chunks often return the same call (an event pair over the edge),
  # and two windows ordered by T_in, T_out alone may put such ties in different orders, which split a group in two.
  sql <- sprintf(
    "
WITH x AS (SELECT %s%s FROM (%s)
           WHERE CASE WHEN T_in IS NULL OR T_out IS NULL
                      THEN error('`calls` has port calls with no `T_in` or `T_out`; a port call is merged by its times.')
                      ELSE TRUE END),
o AS (SELECT *, row_number() OVER (PARTITION BY vid, port_id ORDER BY T_in, T_out) AS rn FROM x),
m AS (SELECT *, max(T_out) OVER (PARTITION BY vid, port_id ORDER BY rn
                                 ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS pe FROM o),
g AS (SELECT *, sum(CASE WHEN pe IS NULL OR T_in > pe THEN 1 ELSE 0 END)
                  OVER (PARTITION BY vid, port_id ORDER BY rn ROWS UNBOUNDED PRECEDING) AS grp FROM m),
st AS (SELECT vid, port_id, min(T_in) AS T_in, max(T_out) AS T_out%s FROM g GROUP BY vid, port_id, grp)
SELECT vid, year(T_in) AS year, row_number() OVER (PARTITION BY vid ORDER BY T_in, T_out, port_id) AS port_call_id,
       port_id, T_in, T_out, epoch(T_out - T_in) / 3600 AS dur_h%s
FROM st",
    paste(keep, collapse = ", "),
    rk,
    .rb_sql(x),
    if (length(agg)) {
      paste0(", ", agg, " AS ", names(agg), collapse = "")
    } else {
      ""
    },
    if (length(agg)) paste0(", ", names(agg), collapse = "") else ""
  )
  out <- dplyr::tbl(con, dplyr::sql(sql)) |> .rb_std_out(map)
  if (lazy_in) {
    return(.rb_hold(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  out <- out[order(out[[map[["vid"]]]], out$port_call_id), ]
  .rb_as_given(out, calls)
}

# A Suggests package, checked where a function needs it.
.rb_need <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(
      sprintf(
        "This function needs the package '%s'. Install it with install.packages(\"%s\").",
        pkg,
        pkg
      ),
      call. = FALSE
    )
  }
}

# glue::glue() for SQL templates, in base R: each {expr} is evaluated in the caller's frame.
.rb_fill <- function(template, env = parent.frame()) {
  m <- gregexpr("\\{[^{}]+\\}", template)
  regmatches(template, m) <- list(vapply(
    regmatches(template, m)[[1]],
    function(e) {
      paste(
        as.character(eval(parse(text = substr(e, 2, nchar(e) - 1)), env)),
        collapse = ""
      )
    },
    character(1)
  ))
  template
}
# Voyages, and the voyage each ping belongs to. Ported from fishycode's curate/ais_trip.R (decision 061; ramb plan
# 013 phase 2). Tier 2: one DuckDB query each; a data frame is registered and the result collected, a lazy table
# stays lazy.

# A ping takes the port call it falls in; inside two overlapping port calls, the earlier one. Rows are numbered
# within the vessel (rb_rid), not over the whole table: an unpartitioned row_number() runs on one core, which made
# the step 5.5 times slower than the code it replaced (fishycode TODO 48).
# With `port_call_id` in the port calls, the ping also takes the port call's key, so a ping can carry the key and
# not the port call's values (fishycode plan 014).
.rb_ping_call_sql <- function(p_sql, s_sql, by_year, call_id = FALSE) {
  sprintf(
    "
WITH p AS (SELECT *, row_number() OVER (PARTITION BY vid ORDER BY time) AS rb_rid FROM (%s)),
s AS (SELECT vid, port_id, T_in, T_out, %s AS port_call_id FROM (%s)),
ps AS (SELECT p.*, s.port_id AS port_call_port_id, s.port_call_id FROM p LEFT JOIN s ON s.vid = p.vid AND p.time BETWEEN s.T_in AND s.T_out
       QUALIFY row_number() OVER (PARTITION BY p.vid, p.rb_rid ORDER BY s.T_in NULLS LAST, s.port_id) = 1)
SELECT *, %s AS rb_year FROM ps",
    p_sql,
    if (call_id) "port_call_id" else "NULL::BIGINT",
    s_sql,
    if (by_year) "year(time)" else "0"
  )
}

# The voyage key: one column that names a voyage across vessels and years (asked for by ogis's track viewer,
# 2026-11-18, where trip 1 of `dansk` was twelve vessels' first trip). "<vid>:<year>:<voyage_id>", or
# "<vid>:<voyage_id>" for voyages numbered over the vessel's whole series (no `year` column); NA where a part is. A
# whole number is written without decimals whatever its type, so a vessel id read as a double (an MMSI from a csv)
# gives the key that an integer or a string of its digits gives. A data frame's key is made in R, a lazy table's in
# SQL; test-trip.R pins the two to each other.
.rb_key_text <- function(x) {
  if (is.factor(x)) {
    x <- as.character(x)
  }
  out <- as.character(x)
  if (is.double(x) && !inherits(x, "integer64")) {
    w <- is.finite(x) & x == trunc(x) & abs(x) < 2^53
    out[w] <- sprintf("%.0f", x[w] + 0) # + 0: no "-0"
  }
  out
}

.rb_key_sql <- function(col, proto) {
  q <- sprintf('"%s"', col)
  if (is.character(proto) || is.factor(proto)) {
    return(sprintf("CAST(%s AS VARCHAR)", q))
  }
  d <- sprintf("CAST(%s AS DOUBLE)", q)
  sprintf(
    "CASE WHEN isfinite(%1$s) AND %1$s = trunc(%1$s) AND abs(%1$s) < 9007199254740992
     THEN CAST(CAST(%2$s AS BIGINT) AS VARCHAR) ELSE CAST(%2$s AS VARCHAR) END",
    d,
    q
  )
}

# A table that rides beside the pings (port calls, voyages) holds the vessel under the caller's name, as the function
# that made it gave it back (`rb_create_port_calls(vid = boat)` gives `boat`); here it takes the grammar's `vid`, as
# the pings do. One made under `vid` is used as it is. Until 2026.11.18 the joins read `vid` whatever the caller
# named it, and a call with `vid = boat` failed in the SQL binder.
.rb_side_in <- function(x, map) {
  have <- if (inherits(x, "tbl_lazy")) colnames(x) else names(x)
  if (!map[["vid"]] %in% have) {
    return(x)
  }
  .rb_std_in(x, map["vid"])
}

# `x` (voyages: `vid` named `vid`, `voyage_id`, and `year` where they are numbered per year) with `voyage_key` after
# `voyage_id`; a key already there is kept.
.rb_with_voyage_key <- function(x, vid = "vid") {
  have <- if (inherits(x, "tbl_lazy")) colnames(x) else names(x)
  if ("voyage_key" %in% have) {
    return(x)
  }
  parts <- c(vid, intersect("year", have), "voyage_id")
  if (inherits(x, "tbl_lazy")) {
    proto <- dplyr::collect(utils::head(
      dplyr::select(x, dplyr::all_of(parts)),
      0
    ))
    sql <- paste(
      vapply(parts, function(p) .rb_key_sql(p, proto[[p]]), ""),
      collapse = " || ':' || "
    )
    x <- dplyr::mutate(x, voyage_key = dplyr::sql(sql))
  } else {
    txt <- lapply(parts, function(p) .rb_key_text(x[[p]]))
    key <- do.call(paste, c(txt, sep = ":"))
    key[Reduce(`|`, lapply(txt, is.na))] <- NA_character_
    x$voyage_key <- key
  }
  dplyr::relocate(x, "voyage_key", .after = "voyage_id")
}

# "runs" is what the removed rb_trip() numbered, "jepol" the removed rb_trip_jepol(). The jepol cut was
# fixed on 2026-10-12 (the old function cut one ping before the longest gap); see the comment above
# .rb_jepol_one() below, and NEWS.md.

#' Create voyages from vessel tracks
#'
#' A step-1 builder of the fishing-activity flow. Five methods, one result: a table of voyages. Voyages and port
#' calls ([rb_create_port_calls()]) are the two halves of a track, and the two functions share their methods.
#'
#' * `"dwell"`: a voyage is the sea between two port calls (see [rb_create_port_calls()]). A ping takes the port
#'   call it falls in (the earlier of two that overlap), the track is cut into runs of port call and sea, and each
#'   sea run becomes a voyage, from the port of the port call before it to the port of the port call after it.
#'   A port call cuts the track whether or not a ping falls in it (until 2026.11.06.3 one that no ping fell in cut
#'   nothing, and the sea on either side of it made one voyage).
#' * `"runs"`: as `"dwell"`, but every run of pings tagged in a port ([rb_flag_ping_port()]) is a port call,
#'   however short.
#' * `"jepol"`: WKSSFGEO's rule (`define_trips_pol()`; see References): a voyage runs from the
#'   first ping at sea to the first ping back in port; voyages of `min_dur_s` or less are dropped, and
#'   with `split` one over `max_dur_s` is cut at its longest gap between pings, repeatedly. A long
#'   voyage with no inside gap of three minutes or more is left whole.
#' * `"cnr"`: CNR-IRBIM's trip finder (`create_fishing_trip()`, Galdelli et al. 2019), recoded in C++. A
#'   vessel is in port after `n_in` (4) consecutive pings in a port at a mean recorded speed under `speed_kn`
#'   (6 knots). A voyage runs from the last such ping (or the next, if it is over `shift_s`, 1 hour, later) to
#'   the ping before the `n_in`-th port ping of the next such run; a silence of over `gap_s` (4 hours) at sea
#'   also ends it, and the next starts at the ping after the silence. Two voyages split by a silence with no
#'   port at either side of it are joined, unless both ends lie in the `coast` zone and together they last
#'   `join_s` (24 hours) or more. A voyage end with no port then gets one from `ports`: after a silence that
#'   was not joined, the closest port; otherwise the port at the voyage's other end if it is among the
#'   `n_closest` (5) closest within `reach_m` (50 km), else the closest of those; with none in reach, NA. The
#'   port of an end is the port whose polygon, grown by `buffer_deg` (0.001 degrees, planar, as the R code),
#'   holds its ping, read `n_in - 1` pings before a voyage's first ping and at its last. A vessel (with
#'   `by_year`, a vessel-year) of fewer than `min_n` (10) pings has no voyages, and a missing speed never
#'   counts as slow. The `cnr` argument sets these values. Distances to the ports are on the WGS84 ellipsoid
#'   (`distance = "geodesic"`, the default, as the R code measured them; needs lwgeom) or on ramb's sphere
#'   (`"sphere"`, needs s2), whatever [sf::sf_use_s2()] says; the port buffer and the coastal zone are
#'   tested on the plane, as in the R code.
#' * `"iapesca"`: Ifremer's `Detect_FishingTrips()` with harbours (iapesca 1.3, J. Rodriguez; see References),
#'   recoded as one DuckDB query, so a lazy table (parquet) never comes into memory. A ping at the same time as an
#'   earlier one is dropped, wherever it is; then, up to `max_pass` (5) times, the first of each run of pings
#'   reached at `max_speed_kn` (25) or more. A ping is in port within a buffer of the `ports` polygons: 1 % of the
#'   track's bounding-box diagonal, at least `buf_start_m` (2,000 m) and at most `buf_max_m` (2 nautical miles);
#'   with no ping in port the buffer grows by a fifth of its way to `buf_max_m`, rounded to the metre, until a ping
#'   is in port or it reaches `buf_max_m`. A voyage runs from a ping outside the buffer to the last before a stop:
#'   a run in port of over `min_stop_s` (1 hour), timed from the last ping at sea before it to the first after it.
#'   The pings in port during a shorter stop belong to the voyage and count in `n_pings`; those in port between
#'   voyages belong to none. The geometry is planar in `crs_m` (default: the UTM zone of the pings' mean
#'   position), as the R code is with projected input (with longitude and latitude it works on s2's sphere); the
#'   buffer is GEOS's (30 segments a quarter circle), as sf's. Added here: `port_from` and `port_to`, the nearest
#'   port of the in-port ping before and after the voyage. The `iapesca` argument sets these values.
#'
#' @param pings A data frame or lazy DuckDB table with `vid` and `time`, and `port_id` for `"runs"`,
#'   `"jepol"` and `"cnr"` (NA at sea). For `"cnr"` also `speed` (knots, recorded) and `lon`, `lat`; for
#'   `"iapesca"`, `lon` and `lat`.
#' @param port_calls For `"dwell"`: port calls as returned by [rb_create_port_calls()]: `vid`, `port_id`, `T_in`,
#'   `T_out`. Every one of them parts two voyages, so give those that should: of the visits of its method `"visits"`,
#'   which keeps the shortest too, for example `dplyr::filter(port_calls, dur_max_h >= 2)`.
#' @param method `"dwell"`, `"runs"`, `"jepol"`, `"cnr"` or `"iapesca"`.
#' @param min_pings Voyages with fewer pings are dropped. They are numbered before they are dropped, so the
#'   numbers have gaps where a short voyage was. Default 10 for `"dwell"`, 1 (none dropped) otherwise.
#' @param by_year Cut voyages at New Year and number them per vessel and year.
#' @param short_pings For `"dwell"` and `"runs"`: a voyage of fewer pings is labelled `short` (with
#'   `min_pings = 1` it is kept, labelled, rather than dropped; fishycode plan 031 §4.7).
#' @param min_dur_s,max_dur_s,split For `"jepol"`: the minimum and maximum voyage length in seconds (the defaults
#'   are WKSSFGEO's, half an hour and 72 hours), and whether longer voyages are split.
#' @param min_dur_h,max_dur_h Now `min_dur_s` and `max_dur_s`, in seconds: each old name warns once a session and will
#'   be removed in the next release.
#' @param ports For `"cnr"`: an sf object of port polygons with `port_id`, for the ports of the voyage
#'   ends (see above). Without it an end takes its ping's `port_id`, and an end with none stays NA. For
#'   `"iapesca"`, required: the harbours whose buffer marks the pings in port.
#' @param coast For `"cnr"`: an sf object of the coastal zone (CNR's: the 3 nautical-mile band closed to
#'   towed gears), for the joining of voyages split by a silence. Without it they are always joined.
#' @param cnr For `"cnr"`: a list of settings, any of `n_in`, `speed_kn`, `gap_s`, `shift_s`, `join_s` (in seconds;
#'   CNR's own are 4, 1 and 24 hours), `min_n`, `buffer_deg`, `reach_m`, `n_closest`, `distance`; those left out
#'   keep CNR's values (above). The old names `gap_h`, `shift_h` and `join_h`, in hours, warn once a session and
#'   will be removed in the next release.
#' @param iapesca For `"iapesca"`: a list of settings, any of `max_speed_kn`, `max_pass`, `buf_start_m`,
#'   `buf_max_m`, `min_stop_s`, `crs_m` (an EPSG code of a projected CRS in metres); those left out keep
#'   iapesca's values (above).
#' @param batch_pings For `"jepol"` and `"cnr"` on a lazy table: about this many pings are collected at a
#'   time, whole vessels.
#' @param vid,time,port_id,speed,lon,lat The ping columns, if named otherwise. `port_calls` hold the vessel under
#'   the pings' name for it, as [rb_create_port_calls()] gives them back, or under `vid`.
#'
#' @return One row per voyage: `vid`, `year` (with `by_year`), `voyage_id`, `voyage_key`, `T1`, `T2`, `port_from`,
#'   `port_to`, `n_pings`; for `"dwell"` and `"runs"` also `open_start` and `open_end` (no port call before or
#'   after the voyage: the start or end of the vessel's series, or a New Year cut with `by_year`) and `short`
#'   (fewer than `short_pings` pings). A data frame for data frame input, a lazy table for lazy input.
#'
#'   `voyage_id` numbers a vessel's voyages from 1 (with `by_year`, each year from 1), so it names a voyage only
#'   together with `vid` (and `year`). `voyage_key` names it alone, across vessels and years: the text
#'   `"<vid>:<year>:<voyage_id>"`, or `"<vid>:<voyage_id>"` without `by_year` (`"EX_1:2013:4"`). A whole number is
#'   written without decimals whatever its type, so a vessel id read as a double gives the key its integer gives.
#'   The key is as stable as `voyage_id`: the same pings and settings give the same keys.
#'
#' @references For `"jepol"`: `define_trips_pol()` in `R/define_trips_pol.R` of the ICES Workshop WKSSFGEO,
#'   <https://github.com/ices-eg/WKSSFGEO> (MIT), which reads the harbour flag `SI_HARB` of `vmstools`' tacsat
#'   format (Hintzen, N.T., Bastardie, F., Beare, D., et al. (2012). "VMStools: Open-source software for the
#'   processing, analysis and visualisation of fisheries logbook and VMS data". Fisheries Research, 115–116,
#'   31–43. \doi{10.1016/j.fishres.2011.11.007}). Until 2026.10.28.1 this page called it the ICES VMS data call's
#'   rule; the data call's repository has never held it.
#'
#'   For `"cnr"`: Galdelli, A., Mancini, A., Tassetti, A.N., et al. (2019). "A cloud computing architecture to
#'   map trawling activities using positioning data". Proceedings of the ASME 2019 IDETC/CIE, Volume 9.
#'   \doi{10.1115/DETC2019-97779}; the R code (R4AIS v1.0.1, \doi{10.5281/zenodo.4757505}) by A. Galdelli,
#'   J. Pulcinella, A.N. Tassetti and E. Armelloni (CNR-IRBIM), GNU GPL 3, in the WKSSFGEO repository's
#'   `dev_branch`.
#'
#'   For `"iapesca"`: Rodriguez, J. iapesca: interpretation of fishing paths from vessels' geo-spatial data,
#'   R package (Ifremer), <https://gitlab.ifremer.fr/iapesca/r-packages_iapesca> (version 1.3, CC BY 4.0), whose
#'   trips the method gives on CNR-IRBIM's Italian tracks. Until 2026.10.28 it followed version 0.1 (2022, GPL), the
#'   GitHub copy its author has since deprecated (<https://github.com/JulRodrigu/r-packages_iapesca>), where a stop
#'   was timed from the previous voyage end, a ping was a duplicate when its time and its place had each occurred
#'   before, and the buffer grew by 1 % of the diagonal, at most five times (fishycode decision 232). iapesca names
#'   a trip by its last fix's date; here voyages are numbered.
#' @family trip
#' @export
rb_create_voyages <- function(
  pings,
  port_calls = NULL,
  method = c("dwell", "runs", "jepol", "cnr", "iapesca"),
  min_pings = NULL,
  by_year = TRUE,
  short_pings = 10,
  min_dur_s = 0.5 * 3600,
  max_dur_s = 72 * 3600,
  split = TRUE,
  ports = NULL,
  coast = NULL,
  cnr = list(),
  iapesca = list(),
  batch_pings = 5e7,
  vid = vid,
  time = time,
  port_id = port_id,
  speed = speed,
  lon = lon,
  lat = lat,
  min_dur_h = NULL,
  max_dur_h = NULL
) {
  method <- match.arg(method)
  if (!is.null(min_dur_h)) {
    .rb_renamed_arg("rb_create_voyages", "min_dur_h", "min_dur_s", "in seconds")
    min_dur_s <- min_dur_h * 3600
  }
  if (!is.null(max_dur_h)) {
    .rb_renamed_arg("rb_create_voyages", "max_dur_h", "max_dur_s", "in seconds")
    max_dur_s <- max_dur_h * 3600
  }
  .rb_check_input(
    pings,
    "rb_create_voyages",
    cols = c(
      vid = rlang::as_name(rlang::enquo(vid)),
      time = rlang::as_name(rlang::enquo(time))
    ),
    also = switch(
      method,
      cnr = c(
        port_id = rlang::as_name(rlang::enquo(port_id)),
        speed = rlang::as_name(rlang::enquo(speed)),
        lon = rlang::as_name(rlang::enquo(lon)),
        lat = rlang::as_name(rlang::enquo(lat))
      ),
      iapesca = c(
        lon = rlang::as_name(rlang::enquo(lon)),
        lat = rlang::as_name(rlang::enquo(lat))
      ),
      character(0)
    ),
    types = c(time = "time")
  )
  if (is.null(min_pings)) {
    min_pings <- if (method == "dwell") 10 else 1
  }
  if (method == "dwell" && is.null(port_calls)) {
    stop("Method \"dwell\" needs `port_calls`.", call. = FALSE)
  }
  if (method == "iapesca" && is.null(ports)) {
    stop(
      "Method \"iapesca\" needs `ports`: the harbour polygons.",
      call. = FALSE
    )
  }
  map <- .rb_cols(
    vid = {{ vid }},
    time = {{ time }},
    port_id = {{ port_id }},
    speed = {{ speed }},
    lon = {{ lon }},
    lat = {{ lat }}
  )
  use <- switch(
    method,
    dwell = c("vid", "time"),
    cnr = names(map),
    iapesca = c("vid", "time", "lon", "lat"),
    c("vid", "time", "port_id")
  )
  lazy_in <- inherits(pings, "tbl_lazy")
  con <- .rb_con_for(pings, port_calls)
  .rb_scope()
  # every method's voyages take their key here; a lazy result keeps what the call registered, a data frame's comes
  # back as the pings came in
  done <- function(out) {
    out <- .rb_with_voyage_key(out, map[["vid"]])
    if (lazy_in) .rb_hold(out) else .rb_as_given(out, pings)
  }
  p <- .rb_as_lazy(.rb_std_in(pings, map[use]), con)
  if (method == "cnr") {
    return(done(.rb_cut_cnr(
      p,
      con,
      lazy_in,
      map,
      min_pings,
      by_year,
      ports,
      coast,
      cnr,
      batch_pings
    )))
  }
  if (method == "iapesca") {
    return(done(.rb_cut_iapesca(
      p,
      con,
      lazy_in,
      map,
      min_pings,
      by_year,
      ports,
      iapesca
    )))
  }
  if (method == "jepol") {
    return(done(.rb_cut_jepol(
      p,
      con,
      lazy_in,
      map,
      min_pings,
      by_year,
      # WKSSFGEO's rule counts in hours
      min_dur_s / 3600,
      max_dur_s / 3600,
      split,
      batch_pings
    )))
  }
  ps <- if (method == "dwell") {
    # Every port call cuts the track, whether or not a ping falls in it: its start and end join the pings as the
    # call's own rows (rb_rid 0), so a call no ping falls in still parts the sea before it from the sea after it,
    # and a call over New Year gives the next year's first voyage its port. They count in no voyage's n_pings.
    p_sql <- .rb_sql(dplyr::select(p, vid, time))
    c_sql <- .rb_sql(.rb_as_lazy(.rb_side_in(port_calls, map), con))
    yr <- function(t) if (by_year) sprintf("year(%s)", t) else "0"
    sprintf(
      "SELECT * FROM (%s)
UNION ALL BY NAME
SELECT vid, T_in AS time, 0::BIGINT AS rb_rid, port_id AS port_call_port_id, NULL::BIGINT AS port_call_id,
       %s AS rb_year
FROM (%s) WHERE T_in IS NOT NULL AND vid IN (SELECT vid FROM (%s))
UNION ALL BY NAME
SELECT vid, T_out AS time, 0::BIGINT AS rb_rid, port_id AS port_call_port_id, NULL::BIGINT AS port_call_id,
       %s AS rb_year
FROM (%s) WHERE T_out IS NOT NULL AND vid IN (SELECT vid FROM (%s))",
      .rb_ping_call_sql(p_sql, c_sql, by_year),
      yr("T_in"),
      c_sql,
      p_sql,
      yr("T_out"),
      c_sql,
      p_sql
    )
  } else {
    sprintf(
      "SELECT *, port_id AS port_call_port_id, row_number() OVER (PARTITION BY vid ORDER BY time) AS rb_rid, %s AS rb_year FROM (%s)",
      if (by_year) "year(time)" else "0",
      .rb_sql(dplyr::select(p, vid, time, port_id))
    )
  }
  sql <- sprintf(
    "
WITH ps AS (%s),
f AS (SELECT *, port_call_port_id IS NOT NULL AS in_h,
             lag(port_call_port_id IS NOT NULL) OVER w AS p_in, lag(port_call_port_id) OVER w AS p_h
      FROM ps WINDOW w AS (PARTITION BY vid, rb_year ORDER BY time, rb_rid, port_call_port_id)),
r AS (SELECT *, sum(CASE WHEN p_in IS NULL OR in_h <> p_in OR (in_h AND port_call_port_id <> p_h) THEN 1 ELSE 0 END)
                  OVER (PARTITION BY vid, rb_year ORDER BY time, rb_rid, port_call_port_id) AS run_id FROM f),
runs AS (SELECT vid, rb_year, run_id, bool_or(in_h) AS in_h, min(port_call_port_id) AS h,
                min(time) AS T1, max(time) AS T2, count(*) AS n_pings
         FROM r GROUP BY vid, rb_year, run_id),
t AS (SELECT *, CASE WHEN NOT in_h THEN lag(h) OVER w END AS port_from,
                CASE WHEN NOT in_h THEN lead(h) OVER w END AS port_to
      FROM runs WINDOW w AS (PARTITION BY vid, rb_year ORDER BY T1, run_id)),
v AS (SELECT *, row_number() OVER (PARTITION BY vid, rb_year ORDER BY T1, run_id) AS voyage_id FROM t WHERE NOT in_h)
SELECT vid, %s voyage_id, T1, T2, port_from, port_to, n_pings,
       port_from IS NULL AS open_start, port_to IS NULL AS open_end, n_pings < %d AS short
FROM v WHERE n_pings >= %d",
    ps,
    if (by_year) "rb_year AS year," else "",
    as.integer(short_pings),
    as.integer(min_pings)
  )
  out <- dplyr::tbl(con, dplyr::sql(sql))
  out <- dplyr::rename(
    out,
    !!!stats::setNames(rlang::syms("vid"), map[["vid"]])
  )
  if (lazy_in) {
    return(done(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  done(out[order(out[[map[["vid"]]]], out$T1), ])
}

#' Add the voyage to each ping
#'
#' Step 1 of the fishing-activity flow. Each ping gets the voyage it lies in (`voyage_id` and `voyage_key`, from
#' [rb_create_voyages()]) and, with `port_calls`, the port of the port call it lies in (`port_call_port_id`) and
#' the port call's key (`port_call_id`, where the port calls carry one). `trip_id` is
#' the voyage and `trip_basis` says where it came from: `"reconstructed"` (the track) or `"none"`. Declared
#' trips (logbook) and landings as sources, and their reconciliation with the voyages, are planned for a
#' later release. No ping is dropped.
#'
#' `voyage_id` and `trip_id` number a vessel's voyages (with `by_year`, per year), so the pings of twelve vessels'
#' first voyages share `voyage_id` 1; `voyage_key` is one value per voyage across vessels and years, for grouping
#' or choosing the pings of a voyage by one column. Voyages without a `voyage_key` (made before ramb 2026.11.18) get
#' it here, as [rb_create_voyages()] makes it.
#'
#' @param pings A data frame or lazy DuckDB table with `vid` and `time`.
#' @param voyages Voyages from [rb_create_voyages()].
#' @param port_calls Optional port calls from [rb_create_port_calls()].
#' @param by_year As in [rb_create_voyages()]: voyages are numbered per vessel and year.
#' @param vid,time The ping columns, if named otherwise. `voyages` and `port_calls` hold the vessel under the pings'
#'   name for it, as [rb_create_voyages()] and [rb_create_port_calls()] give them back, or under `vid`.
#'
#' @return `pings` with `port_call_port_id` and `port_call_id` (with `port_calls`; the key where the port calls
#'   carry one), `voyage_id`, `voyage_key`, `trip_id`, `trip_basis`: the same type, the same rows.
#' @family trip
#' @export
rb_add_voyages <- function(
  pings,
  voyages,
  port_calls = NULL,
  by_year = TRUE,
  vid = vid,
  time = time
) {
  .rb_check_input(
    pings,
    "rb_add_voyages",
    cols = c(
      vid = rlang::as_name(rlang::enquo(vid)),
      time = rlang::as_name(rlang::enquo(time))
    ),
    types = c(time = "time")
  )
  map <- .rb_cols(vid = {{ vid }}, time = {{ time }})
  lazy_in <- inherits(pings, "tbl_lazy")
  con <- .rb_con_for(pings, voyages, port_calls)
  .rb_scope()
  given <- pings
  if (!lazy_in) {
    pings <- .rb_with_rid(pings)
  }
  p <- .rb_as_lazy(.rb_std_in(pings, map), con)
  # voyages made before 2026.11.18 have no key: it is made here as rb_create_voyages() makes it
  v <- .rb_with_voyage_key(.rb_as_lazy(.rb_side_in(voyages, map), con))
  base <- if (is.null(port_calls)) {
    sprintf(
      "SELECT *, NULL::VARCHAR AS port_call_port_id, NULL::BIGINT AS port_call_id, row_number() OVER (PARTITION BY vid ORDER BY time) AS rb_rid FROM (%s)",
      .rb_sql(p)
    )
  } else {
    sprintf(
      "SELECT * EXCLUDE (rb_year) FROM (%s)",
      .rb_ping_call_sql(
        .rb_sql(p),
        .rb_sql(.rb_as_lazy(.rb_side_in(port_calls, map), con)),
        by_year,
        call_id = "port_call_id" %in% colnames(port_calls)
      )
    )
  }
  yr <- if (by_year) "AND v.year = year(b.time)" else ""
  drop <- if (is.null(port_calls)) {
    "rb_rid, port_call_port_id, port_call_id"
  } else if ("port_call_id" %in% colnames(port_calls)) {
    "rb_rid"
  } else {
    "rb_rid, port_call_id"
  }
  sql <- sprintf(
    "
WITH b AS (%s), v AS (%s),
j AS (SELECT b.*, v.voyage_id, v.voyage_key FROM b LEFT JOIN v ON v.vid = b.vid %s AND b.time BETWEEN v.T1 AND v.T2
      QUALIFY row_number() OVER (PARTITION BY b.vid, b.rb_rid ORDER BY v.T1) = 1)
SELECT * EXCLUDE (%s), voyage_id AS trip_id,
       CASE WHEN voyage_id IS NULL THEN 'none' ELSE 'reconstructed' END AS trip_basis
FROM j",
    base,
    .rb_sql(v),
    yr,
    drop
  )
  out <- dplyr::tbl(con, dplyr::sql(sql))
  out <- .rb_std_out(out, map)
  if (lazy_in) {
    return(.rb_hold(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  .rb_as_given(out, given, ".rb_rid")
}

#' Link declared trips to voyages by overlap
#'
#' A step-1 link of the fishing-activity flow: each declared trip (e.g. a logbook trip) is linked to the voyage
#' ([rb_create_voyages()]) of the same vessel that overlaps it by the most seconds (ties: more pings).
#' `n_candidates` counts the voyages that overlap it at all; a link is a link, not a merge: one voyage may be
#' linked to several trips.
#'
#' @param trips A data frame or lazy DuckDB table of declared trips: `vid`, `T1`, `T2` and the trip's key
#'   columns (`keys`).
#' @param voyages Voyages from [rb_create_voyages()].
#' @param keys The columns that identify a trip, carried through (e.g. `c(".tid", "schema")`).
#' @param t2_fix `"end_of_t1_day"`: a trip window is extended to at least the end of its departure day, for
#'   logbooks that record `T2` as a date (midnight) or that put `T2` before `T1` on same-day trips; `"none"`.
#' @param vid The vessel column of `trips`, if named otherwise; `voyages` hold the vessel under the same name, as
#'   [rb_create_voyages()] gives them back, or under `vid`.
#'
#' @return One row per linked trip: `keys`, `vid`, the voyage's `year`, `voyage_id`, `voyage_key`, `T1_voyage`,
#'   `T2_voyage`, `port_from`, `port_to`, `n_pings`, `overlap_s`, `trip_span_s`, `overlap_frac`, `n_candidates`,
#'   `basis` (`"ais_overlap"`). A data frame for data frame input, a lazy table for lazy input.
#' @family trip
#' @export
rb_link_trip_voyages <- function(
  trips,
  voyages,
  keys,
  t2_fix = c("end_of_t1_day", "none"),
  vid = vid
) {
  t2_fix <- match.arg(t2_fix)
  map <- .rb_cols(vid = {{ vid }})
  lazy_in <- inherits(trips, "tbl_lazy")
  con <- .rb_con_for(trips, voyages)
  .rb_scope()
  tr <- .rb_as_lazy(.rb_std_in(trips, map), con)
  v <- .rb_with_voyage_key(.rb_as_lazy(.rb_side_in(voyages, map), con))
  kq <- paste(sprintf('"%s"', keys), collapse = ", ")
  kl <- paste(sprintf('lb."%s"', keys), collapse = ", ")
  fix <- if (t2_fix == "end_of_t1_day") {
    "greatest(T2, date_trunc('day', T1) + INTERVAL 1 DAY - INTERVAL 1 SECOND)"
  } else {
    "T2"
  }
  sql <- sprintf(
    "
WITH lb AS (SELECT %s, vid, T1, T2, %s AS T2_fix FROM (%s) WHERE vid IS NOT NULL AND T1 IS NOT NULL),
v AS (SELECT vid, year, voyage_id, voyage_key, T1, T2, port_from, port_to, n_pings FROM (%s)),
ov AS (SELECT %s, lb.vid, v.year, v.voyage_id, v.voyage_key, v.T1 AS T1_voyage, v.T2 AS T2_voyage, v.port_from, v.port_to, v.n_pings,
              date_diff('second', greatest(lb.T1, v.T1), least(lb.T2_fix, v.T2)) AS overlap_s,
              date_diff('second', lb.T1, lb.T2_fix) AS trip_span_s
       FROM lb JOIN v ON lb.vid = v.vid AND v.T1 <= lb.T2_fix AND v.T2 >= lb.T1),
ranked AS (SELECT *, row_number() OVER (PARTITION BY %s ORDER BY overlap_s DESC, n_pings DESC, T1_voyage, voyage_id) AS rn,
                  count(*) OVER (PARTITION BY %s) AS n_candidates
           FROM ov WHERE overlap_s > 0)
SELECT %s, vid, year, voyage_id, voyage_key, T1_voyage, T2_voyage, port_from, port_to, n_pings, overlap_s, trip_span_s,
       round(overlap_s::DOUBLE / nullif(trip_span_s, 0), 4) AS overlap_frac, n_candidates, 'ais_overlap' AS basis
FROM ranked WHERE rn = 1",
    kq,
    fix,
    .rb_sql(tr),
    .rb_sql(v),
    kl,
    kq,
    kq,
    kq
  )
  out <- dplyr::tbl(con, dplyr::sql(sql))
  out <- dplyr::rename(
    out,
    !!!stats::setNames(rlang::syms("vid"), map[["vid"]])
  )
  if (lazy_in) {
    return(.rb_hold(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  out <- out[do.call(order, unname(as.list(out[c(map[["vid"]], keys)]))), ]
  .rb_as_given(out, trips)
}

#' Add a time and a place to trips from ranked witnesses
#'
#' A step-1 reconciliation of the fishing-activity flow. Several sources witness the same moment of a trip, such as
#' its departure: the track measures it ([rb_link_trip_voyages()]), the logbook declares it, a notification system
#' records it. Each trip takes its time from the best-ranked witness that holds one, and its place (a port) from the
#' best-ranked witness that holds a place, each on its own: a witness may hold a time without a place. A witness that
#' knows only the day (`day`) gives way to the best lower-ranked witness with a time on that day. Every trip falls in
#' one outcome per field: no witness, one witness, every witness agrees with the chosen value (within `tolerance` for
#' the time, the same day where either knows only the day, the same value for the place), or at least one does not.
#'
#' @param trips A data frame or lazy DuckDB table of trips with their key columns (`keys`).
#' @param witnesses A data frame or lazy DuckDB table, one row per trip and witness: `keys`, `witness`, `time` and,
#'   unless `place_name` is `NULL`, `place`; optionally `day`, `TRUE` where the time is a date only (a landing day,
#'   a logbook that records the day). A trip may have no row, and a witness `NA` in either field. Where a witness has
#'   several rows for a trip, its earliest time counts.
#' @param keys The columns that identify a trip (e.g. `c(".tid", "schema")`).
#' @param rank The witnesses' names, best first. A witness that is not in `rank` is an error.
#' @param basis The basis of each witness's values, named by witness (e.g. `c(track = "reconstructed", logbook =
#'   "recorded")`). A witness not named gives `NA`; a trip with no witness gets `"none"`.
#' @param tolerance Seconds within which another witness's time agrees with the chosen one.
#' @param name The name of the time added: `"T1"` (the departure, the default) or `"T2"` (the return).
#' @param place_name The name of the place added (default `"pid1"`), or `NULL` when the witnesses hold no place.
#'
#' @return `trips` with columns added. For the time (`name`): the value, `_from` (the witness it came from),
#'   `_basis`, `_day` (`TRUE` where the value is a date only), `_n` (the witnesses that hold a time), `_outcome`
#'   (`"none"`, `"one"`, `"agree"`, `"differ"`) and `_spread_s` (the largest distance in seconds from the chosen time
#'   to another witness's, by date where either is a date only). For the place
#'   (`place_name`): the value, `_from`, `_basis`, `_n` and `_outcome`. In the construct of `trips`: a lazy table
#'   for lazy `trips`, collected for `trips` in memory whatever `witnesses` is.
#' @family trip
#' @export
#' @examples
#' t0 <- as.POSIXct("2024-03-01 06:00", tz = "UTC")
#' trips <- data.frame(tid = 1:3)
#' w <- data.frame(
#'   tid = c(1, 1, 2, 2),
#'   witness = c("track", "logbook", "logbook", "notice"),
#'   time = t0 + c(0, 600, 0, 7200),
#'   place = c("A", "A", NA, "B")
#' )
#' rb_add_trip_time(
#'   trips, w, keys = "tid", rank = c("track", "logbook", "notice"),
#'   basis = c(track = "reconstructed", logbook = "recorded", notice = "recorded")
#' )
rb_add_trip_time <- function(
  trips,
  witnesses,
  keys,
  rank,
  basis = NULL,
  tolerance = 3600,
  name = "T1",
  place_name = "pid1"
) {
  .rb_check_input(trips, "rb_add_trip_time", also = stats::setNames(keys, keys))
  place <- !is.null(place_name)
  .rb_need_cols(
    witnesses,
    "witnesses",
    c(keys, "witness", "time", if (place) "place")
  )
  if (anyDuplicated(rank) || !length(rank)) {
    rlang::abort("`rank` must name each witness once, best first.")
  }
  added <- c(
    name,
    paste0(name, c("_from", "_basis", "_day", "_n", "_outcome", "_spread_s")),
    if (place) {
      c(place_name, paste0(place_name, c("_from", "_basis", "_n", "_outcome")))
    }
  )
  have <- if (inherits(trips, "tbl_lazy")) colnames(trips) else names(trips)
  if (length(intersect(added, have))) {
    rlang::abort(c(
      "`trips` already has the columns this step adds.",
      x = paste0("`", intersect(added, have), "`", collapse = ", "),
      i = "Pass the trips' keys only, or choose another `name` or `place_name`."
    ))
  }
  # the trips' construct comes back: lazy trips give a lazy result, trips in memory a collected one
  lazy_in <- inherits(trips, "tbl_lazy")
  con <- .rb_con_for(trips, witnesses)
  .rb_scope()
  given <- trips
  if (!lazy_in) {
    trips <- .rb_with_rid(trips)
  }
  tr <- .rb_as_lazy(trips, con)
  w <- .rb_as_lazy(witnesses, con)
  seen <- dplyr::collect(dplyr::distinct(w, witness))$witness
  if (length(setdiff(seen, rank))) {
    rlang::abort(c(
      "Every witness must be ranked.",
      x = sprintf(
        "Not in `rank`: %s.",
        paste0("`", setdiff(seen, rank), "`", collapse = ", ")
      )
    ))
  }
  lit <- function(x) paste0("'", gsub("'", "''", x), "'")
  rk <- sprintf(
    "CASE witness %s END",
    paste(
      sprintf("WHEN %s THEN %d", lit(rank), seq_along(rank)),
      collapse = " "
    )
  )
  bs <- if (length(basis)) {
    sprintf(
      "CASE witness %s END",
      paste(
        sprintf("WHEN %s THEN %s", lit(names(basis)), lit(basis)),
        collapse = " "
      )
    )
  } else {
    "NULL::VARCHAR"
  }
  kq <- paste(sprintf('"%s"', keys), collapse = ", ")
  q <- function(x) sprintf('"%s"', x)
  pl <- if (place) "place" else "NULL::VARCHAR"
  wcols <- if (inherits(witnesses, "tbl_lazy")) {
    colnames(witnesses)
  } else {
    names(witnesses)
  }
  dy <- if ("day" %in% wcols) "coalesce(day, false)" else "false"
  w_sql <- .rb_sql(w)
  tr_sql <- .rb_sql(tr)
  n_t <- q(name)
  n_from <- q(paste0(name, "_from"))
  n_basis <- q(paste0(name, "_basis"))
  n_day <- q(paste0(name, "_day"))
  n_n <- q(paste0(name, "_n"))
  n_outcome <- q(paste0(name, "_outcome"))
  n_spread <- q(paste0(name, "_spread_s"))
  psel <- if (place) {
    sprintf(
      ",
       pc.rb_p AS %s, pc.rb_p_from AS %s, CASE WHEN pc.rb_p IS NULL THEN 'none' ELSE pc.rb_p_basis END AS %s,
       coalesce(pc.rb_p_n, 0) AS %s,
       CASE WHEN pc.rb_p IS NULL THEN 'none' WHEN pc.rb_p_n = 1 THEN 'one' WHEN pc.rb_p_k = 1 THEN 'agree'
            ELSE 'differ' END AS %s",
      q(place_name),
      q(paste0(place_name, "_from")),
      q(paste0(place_name, "_basis")),
      q(paste0(place_name, "_n")),
      q(paste0(place_name, "_outcome"))
    )
  } else {
    ""
  }
  pjoin <- if (place) sprintf(" LEFT JOIN pc USING (%s)", kq) else ""
  # the chosen witness first, then its values joined back: arg_min() would pass over a NULL basis. A first witness that
  # knows only the day gives way to the best witness with a time on that day (rf).
  sql <- .rb_fill(
    "
WITH w AS (SELECT {kq}, witness, time, {pl} AS place, {dy} AS rb_day, {rk} AS rb_rank, {bs} AS rb_basis FROM ({w_sql})),
ws AS (SELECT * FROM w QUALIFY row_number() OVER (PARTITION BY {kq}, witness ORDER BY time NULLS LAST) = 1),
tw AS (SELECT {kq}, arg_min(witness, rb_rank) AS rb_first, count(*) AS rb_n FROM ws WHERE time IS NOT NULL GROUP BY {kq}),
tf AS (SELECT tw.*, ws.time AS rb_t1, ws.rb_day AS rb_d1 FROM tw JOIN ws USING ({kq}) WHERE ws.witness = tw.rb_first),
rf AS (SELECT {kq}, arg_min(ws.witness, ws.rb_rank) AS rb_rf FROM ws JOIN tf USING ({kq})
       WHERE tf.rb_d1 AND NOT ws.rb_day AND ws.time IS NOT NULL AND CAST(ws.time AS DATE) = CAST(tf.rb_t1 AS DATE)
       GROUP BY {kq}),
tch AS (SELECT tf.*, coalesce(rf.rb_rf, tf.rb_first) AS rb_from FROM tf LEFT JOIN rf USING ({kq})),
tc AS (SELECT tch.*, ws.time AS rb_t, ws.rb_basis AS rb_t_basis, ws.rb_day AS rb_t_day FROM tch JOIN ws USING ({kq})
       WHERE ws.witness = tch.rb_from),
tsp AS (SELECT {kq}, max(CASE WHEN ws.rb_day OR tc.rb_t_day
                              THEN abs(epoch(CAST(CAST(ws.time AS DATE) AS TIMESTAMP)) - epoch(CAST(CAST(tc.rb_t AS DATE) AS TIMESTAMP)))
                              ELSE abs(epoch(ws.time) - epoch(tc.rb_t)) END) AS rb_spread
        FROM ws JOIN tc USING ({kq}) WHERE ws.time IS NOT NULL GROUP BY {kq}),
pw AS (SELECT {kq}, arg_min(witness, rb_rank) AS rb_p_from, count(*) AS rb_p_n, count(DISTINCT place) AS rb_p_k
       FROM ws WHERE place IS NOT NULL GROUP BY {kq}),
pc AS (SELECT pw.*, ws.place AS rb_p, ws.rb_basis AS rb_p_basis FROM pw JOIN ws USING ({kq}) WHERE ws.witness = pw.rb_p_from)
SELECT t.*,
       tc.rb_t AS {n_t}, tc.rb_from AS {n_from},
       CASE WHEN tc.rb_t IS NULL THEN 'none' ELSE tc.rb_t_basis END AS {n_basis},
       tc.rb_t_day AS {n_day},
       coalesce(tc.rb_n, 0) AS {n_n},
       CASE WHEN tc.rb_t IS NULL THEN 'none' WHEN tc.rb_n = 1 THEN 'one'
            WHEN tsp.rb_spread <= {tolerance} THEN 'agree' ELSE 'differ' END AS {n_outcome},
       tsp.rb_spread AS {n_spread}{psel}
FROM ({tr_sql}) t LEFT JOIN tc USING ({kq}) LEFT JOIN tsp USING ({kq}){pjoin}"
  )
  out <- dplyr::tbl(con, dplyr::sql(sql))
  if (lazy_in) {
    return(.rb_hold(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  .rb_as_given(out, given, ".rb_rid")
}

#' Add a gear to trips from ranked witnesses
#'
#' A step-1 reconciliation of the fishing-activity flow, as [rb_add_trip_time()] is for the departure. Several
#' sources witness a trip's gear: the logbook declares it, a landing records it, the pings carry it (as `dansk`'s
#' fishing pings do). Each witness gives the gear that holds most of its weight for the trip: the most of its rows
#' (pings, hauls), or of their `weight` (a ping's hours, a haul's kilograms); a tie goes to the gear that sorts
#' first. Each trip takes the gear of the best-ranked witness that holds one, with the share of that witness's weight
#' the gear holds. Every trip falls in one outcome: no witness, one witness, every witness gives the same gear, or at
#' least one gives another.
#'
#' A row with no gear is no vote, so a trip whose pings carry a gear on the fishing pings only is judged by those. A
#' gear predicted from the track is not made here; one made elsewhere is a witness like any other.
#'
#' @param trips A data frame or lazy DuckDB table of trips with their key columns (`keys`): voyages from
#'   [rb_create_voyages()] (`keys = "voyage_key"`), logbook trips, or another unit, such as vessels (`keys = "vid"`,
#'   with their trips as the witnesses).
#' @param witnesses A data frame or lazy DuckDB table, one row per vote: `keys`, `witness`, `gear` and optionally
#'   `weight` (non-negative; a missing weight counts 0). Pings from [rb_add_voyages()] are a witness as they are,
#'   with a column `witness` added.
#' @param keys The columns that identify a trip (e.g. `"voyage_key"`, or `c(".tid", "schema")`).
#' @param rank The witnesses' names, best first. A witness that is not in `rank` is an error.
#' @param basis The basis of each witness's gear, named by witness (e.g. `c(logbook = "recorded", pings =
#'   "derived")`). A witness not named gives `NA`; a trip with no witness gets `"none"`.
#' @param name The name of the gear added (default `"gear"`) and the stem of the other columns.
#'
#' @return `trips` with `name` (the gear, of the type of the witnesses' `gear`), `_from` (the witness it came from),
#'   `_basis`, `_share` (the share of that witness's weight for the trip that the gear holds: 1 where all its votes
#'   give it), `_n` (the witnesses that hold a gear for the trip) and `_outcome` (`"none"`, `"one"`, `"agree"`,
#'   `"differ"`). In the construct of `trips`, its rows in their order: a lazy table for lazy `trips`, collected for
#'   `trips` in memory whatever `witnesses` is.
#' @family trip
#' @export
#' @examples
#' trips <- data.frame(tid = 1:3)
#' w <- data.frame(
#'   tid = c(1, 1, 1, 1, 2, 2),
#'   witness = c("pings", "pings", "pings", "logbook", "pings", "pings"),
#'   gear = c("OTB", "OTB", "GNS", "OTB", "GNS", NA)
#' )
#' rb_add_trip_gear(
#'   trips, w, keys = "tid", rank = c("logbook", "pings"),
#'   basis = c(logbook = "recorded", pings = "derived")
#' )
rb_add_trip_gear <- function(
  trips,
  witnesses,
  keys,
  rank,
  basis = NULL,
  name = "gear"
) {
  .rb_check_input(trips, "rb_add_trip_gear", also = stats::setNames(keys, keys))
  .rb_need_cols(witnesses, "witnesses", c(keys, "witness", "gear"))
  if (anyDuplicated(rank) || !length(rank)) {
    rlang::abort("`rank` must name each witness once, best first.")
  }
  added <- c(
    name,
    paste0(name, c("_from", "_basis", "_share", "_n", "_outcome"))
  )
  have <- if (inherits(trips, "tbl_lazy")) colnames(trips) else names(trips)
  if (length(intersect(added, have))) {
    rlang::abort(c(
      "`trips` already has the columns this step adds.",
      x = paste0("`", intersect(added, have), "`", collapse = ", "),
      i = "Pass the trips' keys only, or choose another `name`."
    ))
  }
  # the trips' construct comes back: lazy trips give a lazy result, trips in memory a collected one
  lazy_in <- inherits(trips, "tbl_lazy")
  con <- .rb_con_for(trips, witnesses)
  .rb_scope()
  given <- trips
  if (!lazy_in) {
    trips <- .rb_with_rid(trips)
  }
  tr <- .rb_as_lazy(trips, con)
  w <- .rb_as_lazy(witnesses, con)
  seen <- dplyr::collect(dplyr::distinct(w, witness))$witness
  if (length(setdiff(seen, rank))) {
    rlang::abort(c(
      "Every witness must be ranked.",
      x = sprintf(
        "Not in `rank`: %s.",
        paste0("`", setdiff(seen, rank), "`", collapse = ", ")
      )
    ))
  }
  lit <- function(x) paste0("'", gsub("'", "''", x), "'")
  rk <- sprintf(
    "CASE witness %s END",
    paste(
      sprintf("WHEN %s THEN %d", lit(rank), seq_along(rank)),
      collapse = " "
    )
  )
  bs <- if (length(basis)) {
    sprintf(
      "CASE witness %s END",
      paste(
        sprintf("WHEN %s THEN %s", lit(names(basis)), lit(basis)),
        collapse = " "
      )
    )
  } else {
    "NULL::VARCHAR"
  }
  q <- function(x) sprintf('"%s"', x)
  kq <- paste(q(keys), collapse = ", ")
  wcols <- if (inherits(witnesses, "tbl_lazy")) {
    colnames(witnesses)
  } else {
    names(witnesses)
  }
  wt <- if ("weight" %in% wcols) {
    "coalesce(CAST(weight AS DOUBLE), 0)"
  } else {
    "1.0"
  }
  w_sql <- .rb_sql(w)
  tr_sql <- .rb_sql(tr)
  n_g <- q(name)
  n_from <- q(paste0(name, "_from"))
  n_basis <- q(paste0(name, "_basis"))
  n_share <- q(paste0(name, "_share"))
  n_n <- q(paste0(name, "_n"))
  n_outcome <- q(paste0(name, "_outcome"))
  # each witness's gear (wg: the most weight, then the gear that sorts first), then the best-ranked witness's
  # (ch, c); the weight over the witness's gears is summed before the gear is chosen
  sql <- .rb_fill(
    "
WITH w AS (SELECT {kq}, witness, gear AS rb_g, {wt} AS rb_w, {rk} AS rb_rank, {bs} AS rb_basis
           FROM ({w_sql}) WHERE gear IS NOT NULL),
g AS (SELECT {kq}, witness, rb_g, any_value(rb_rank) AS rb_rank, any_value(rb_basis) AS rb_basis, sum(rb_w) AS rb_w
      FROM w GROUP BY ALL),
wg AS (SELECT *, sum(rb_w) OVER (PARTITION BY {kq}, witness) AS rb_tot FROM g
       QUALIFY row_number() OVER (PARTITION BY {kq}, witness ORDER BY rb_w DESC, rb_g) = 1),
ch AS (SELECT {kq}, arg_min(witness, rb_rank) AS rb_from, count(*) AS rb_n, count(DISTINCT rb_g) AS rb_k
       FROM wg GROUP BY {kq}),
c AS (SELECT ch.*, wg.rb_g, wg.rb_basis, wg.rb_w / nullif(wg.rb_tot, 0) AS rb_share
      FROM ch JOIN wg USING ({kq}) WHERE wg.witness = ch.rb_from)
SELECT t.*,
       c.rb_g AS {n_g}, c.rb_from AS {n_from},
       CASE WHEN c.rb_g IS NULL THEN 'none' ELSE c.rb_basis END AS {n_basis},
       c.rb_share AS {n_share},
       coalesce(c.rb_n, 0) AS {n_n},
       CASE WHEN c.rb_g IS NULL THEN 'none' WHEN c.rb_n = 1 THEN 'one' WHEN c.rb_k = 1 THEN 'agree'
            ELSE 'differ' END AS {n_outcome}
FROM ({tr_sql}) t LEFT JOIN c USING ({kq})"
  )
  out <- dplyr::tbl(con, dplyr::sql(sql))
  if (lazy_in) {
    return(.rb_hold(out))
  }
  out <- dplyr::collect(out)
  .rb_unregister(con)
  .rb_as_given(out, given, ".rb_rid")
}

# The "jepol" method: whole vessels collected in batches, the rule applied in R (R/trip_jepol.R), one voyage table.
.rb_cut_jepol <- function(
  p,
  con,
  lazy_in,
  map,
  min_pings,
  by_year,
  min_dur_h,
  max_dur_h,
  split,
  batch_pings
) {
  vn <- p |> dplyr::count(vid) |> dplyr::collect()
  vn <- vn[order(-vn$n, vn$vid), ]
  batches <- if (nrow(vn)) {
    split(vn$vid, cumsum(as.numeric(vn$n)) %/% batch_pings)
  } else {
    list()
  }
  out <- lapply(batches, function(g) {
    d <- p |>
      dplyr::filter(vid %in% g) |>
      dplyr::select(vid, time, port_id) |>
      dplyr::collect()
    d <- d[order(d$vid, d$time, d$port_id, na.last = TRUE), ]
    yr <- as.numeric(format(d$time, "%Y", tz = "UTC"))
    k <- if (by_year) paste(d$vid, yr) else as.character(d$vid)
    tr <- .rb_jepol(
      k,
      d$time,
      as.integer(!is.na(d$port_id)),
      min_dur_h,
      max_dur_h,
      split
    )$trip
    f <- which(!is.na(tr))
    if (!length(f)) {
      return(NULL)
    }
    id <- unique(tr[f])
    first <- f[match(id, tr[f])]
    last <- f[length(f) + 1 - match(id, rev(tr[f]))]
    prev <- pmax(first - 1, 1)
    v <- data.frame(
      vid = d$vid[first],
      year = yr[first],
      k = k[first],
      T1 = d$time[first],
      T2 = d$time[last],
      port_from = ifelse(first > 1 & k[prev] == k[first], d$port_id[prev], NA),
      port_to = d$port_id[last],
      n_pings = as.numeric(tabulate(match(tr[f], id), length(id)))
    )
    v <- v[order(v$k, v$T1), ]
    v$voyage_id <- as.numeric(stats::ave(
      seq_len(nrow(v)),
      v$k,
      FUN = seq_along
    ))
    v
  })
  out <- do.call(rbind, out)
  if (is.null(out)) {
    out <- data.frame(
      vid = vector(class(vn$vid)[1], 0),
      year = numeric(0),
      k = character(0),
      T1 = as.POSIXct(character(0), tz = "UTC"),
      T2 = as.POSIXct(character(0), tz = "UTC"),
      port_from = character(0),
      port_to = character(0),
      n_pings = numeric(0),
      voyage_id = numeric(0)
    )
  }
  out <- out[
    out$n_pings >= min_pings,
    c(
      "vid",
      if (by_year) "year",
      "voyage_id",
      "T1",
      "T2",
      "port_from",
      "port_to",
      "n_pings"
    )
  ]
  out <- out[order(out$vid, out$T1), ]
  rownames(out) <- NULL
  names(out)[1] <- map[["vid"]]
  if (!lazy_in) {
    .rb_unregister(con)
    return(out)
  }
  dplyr::tbl(con, .rb_register(con, out, "rb_voy_"))
}
# trip_jepol.R — WKSSFGEO's trip rule (define_trips_pol), recoded in base R from rb_trip_jepol()'s
# data.table body (plan 013: recoded, not copied). Sequential (the split loop), so tier 4: one vessel at a time.
#
# A trip runs from the first ping at sea to the first ping back in harbour. Trips of min_dur hours or less are
# dropped; with split, a trip over max_dur hours is cut at its longest gap between pings, again and again.
# The original cut one ping before the longest gap (which.max over INTV[2:.N] indexes from the first row) and
# read the gap before that ping in its 3-minute test; the recode kept both defects so the port could be
# verified against the old function, and the fix of 2026-10-12 (plan 013's logic table) removed them, so the
# output no longer matches rb_trip_jepol() where a voyage is split. Where the original stopped with an error
# (a long trip with fewer than two pings inside it), the trip is left whole, as the original does for a gap
# under 3 minutes.

.rb_jepol_one <- function(time, inh, vessel, min_dur, max_dur, split) {
  o <- order(time)
  time <- time[o]
  inh <- inh[o]
  n <- length(time)
  none <- data.frame(
    vessel = vessel[0],
    trip = character(0),
    depart = time[0],
    arrival = time[0]
  )
  intv <- c(NA, diff(as.numeric(time)) / 60)
  ev <- c(0, -diff(inh))
  ev[ev == -1] <- 2
  if (all(ev == 0)) {
    return(none)
  }
  if (inh[1] == 0) {
    ev[1] <- 1
  }
  # At sea at the end: the last ping closes the open voyage. When the last ping is
  # itself a departure it opens and closes a voyage of one ping, which has no
  # duration and is dropped below. define_trips() overwrote that departure with an
  # arrival, one departure short: the departures were then recycled into a voyage
  # spanning the port call, or the vessel stopped the run ("do not pair") - 791 of
  # 34,286 Icelandic vessel-years with port pings end this way.
  last_dep <- inh[n] == 0 && ev[n] == 1
  if (inh[n] == 0 && !last_dep) {
    ev[n] <- 2
  }
  dep <- time[ev == 1]
  arr <- time[ev == 2]
  if (last_dep) {
    arr <- c(arr, time[n])
  }
  if (length(dep) != length(arr) && length(dep) != 1 && length(arr) != 1) {
    stop(
      "Vessel ",
      vessel,
      ": departures and arrivals do not pair.",
      call. = FALSE
    )
  }
  k <- max(length(dep), length(arr))
  tr <- data.frame(
    trip = paste0(vessel, "_", seq_len(k)),
    depart = rep(dep, length.out = k),
    arrival = rep(arr, length.out = k)
  )
  hrs <- function(d) as.numeric(difftime(d$arrival, d$depart, units = "hours"))
  tr$dur <- hrs(tr)
  tr <- tr[tr$dur > min_dur, ]
  if (split) {
    while (any(tr$dur > max_dur)) {
      i <- which(tr$dur > max_dur)[1]
      inside <- which(time > tr$depart[i] & time < tr$arrival[i])
      j <- if (length(inside) >= 2) which.max(intv[inside]) else integer(0)
      g <- inside[j]
      if (!length(g) || intv[g] < 3) {
        tr$dur[i] <- max_dur
        next
      }
      nt <- data.frame(
        trip = paste(tr$trip[i], 1:2, sep = "_"),
        depart = c(tr$depart[i], time[g]),
        arrival = c(time[g - 1], tr$arrival[i])
      )
      nt$dur <- hrs(nt)
      tr <- rbind(tr[-i, ], nt)
      tr <- tr[order(tr$depart), ]
    }
  }
  tr <- tr[tr$dur != 0, ]
  if (any(tr$dur < min_dur)) {
    warning(
      "At least one trip for ",
      vessel,
      " is shorter than min_dur after splitting at max_dur.",
      call. = FALSE
    )
    tr <- tr[tr$dur > min_dur, ]
  }
  if (!nrow(tr)) {
    return(none)
  }
  data.frame(
    vessel = vessel,
    trip = tr$trip,
    depart = tr$depart,
    arrival = tr$arrival
  )
}

# All vessels: the trip table, and each ping's trip (NA outside every trip).
.rb_jepol <- function(
  vessel,
  time,
  inh,
  min_dur = 0.5,
  max_dur = 72,
  split = TRUE
) {
  if (anyNA(inh)) {
    stop("The in-harbour indicator has missing values.", call. = FALSE)
  }
  idx <- split(seq_along(vessel), vessel)
  trips <- do.call(
    rbind,
    lapply(names(idx), function(v) {
      ii <- idx[[v]]
      .rb_jepol_one(time[ii], inh[ii], vessel[ii][1], min_dur, max_dur, split)
    })
  )
  trip <- rep(NA_character_, length(vessel))
  if (!is.null(trips) && nrow(trips)) {
    for (v in unique(trips$vessel)) {
      ii <- idx[[as.character(v)]]
      t <- trips[trips$vessel == v, ]
      k <- findInterval(as.numeric(time[ii]), as.numeric(t$depart))
      hit <- k > 0 & as.numeric(time[ii]) <= as.numeric(t$arrival[pmax(k, 1)])
      trip[ii[hit]] <- t$trip[k[hit]]
    }
  }
  list(trips = trips, trip = trip)
}
# The "cnr" method: CNR-IRBIM's trip finder, create_fishing_trip() of the WKSSFGEO dev_branch
# (R-dev/galdelli_pulcinella_tassetti/R/global_functions.R, GNU GPL 3), recoded. The state machine and the
# joining of voyages split by a silence run in C++ (src/trip_cnr.cpp, which says what is kept and what is not);
# the ports of the voyage ends are found here, for the few pings that need one, with sf. Whole vessels are
# collected in batches, as for "jepol", so a lazy table (parquet) never comes into memory whole.
.rb_cnr_par <- function(cnr) {
  par <- list(
    n_in = 4L,
    speed_kn = 6,
    gap_s = 4 * 3600,
    shift_s = 3600,
    join_s = 24 * 3600,
    min_n = 10L,
    buffer_deg = 0.001,
    reach_m = 50000,
    n_closest = 5L,
    distance = "geodesic"
  )
  # the old names, in hours, for one release
  for (o in intersect(names(cnr), c("gap_h", "shift_h", "join_h"))) {
    n <- sub("_h$", "_s", o)
    .rb_renamed_arg("rb_create_voyages", paste0("cnr$", o), paste0("cnr$", n), "in seconds")
    if (is.null(cnr[[n]])) {
      cnr[[n]] <- cnr[[o]] * 3600
    }
    cnr[[o]] <- NULL
  }
  bad <- setdiff(names(cnr), names(par))
  if (length(bad)) {
    stop(
      "Unknown `cnr` setting(s): ",
      paste(bad, collapse = ", "),
      ". Known: ",
      paste(names(par), collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  par <- utils::modifyList(par, cnr)
  if (!par$distance %in% c("geodesic", "sphere")) {
    stop("`cnr$distance` must be \"geodesic\" or \"sphere\".", call. = FALSE)
  }
  par
}

# The ports, once per call: the polygons on WGS84 for distances, and grown by buffer_deg on the plane (the R
# code's st_buffer(ports, 0.001) with s2 off) for the port of an end ping.
.rb_cnr_ports <- function(ports, buffer_deg) {
  if (is.null(ports)) {
    return(NULL)
  }
  if (
    !"port_id" %in% names(ports) ||
      anyDuplicated(ports$port_id) ||
      anyNA(ports$port_id)
  ) {
    stop(
      "`ports` must have a column `port_id`, unique and never NA.",
      call. = FALSE
    )
  }
  hb <- sf::st_transform(ports, 4326)
  buf <- sf::st_buffer(sf::st_set_crs(sf::st_geometry(hb), NA), buffer_deg)
  list(
    id = hb$port_id,
    geom = sf::st_geometry(hb),
    buf = buf,
    area = as.numeric(sf::st_area(buf))
  )
}

.rb_cnr_points <- function(lon, lat, crs = NA) {
  sf::st_as_sf(
    data.frame(lon = lon, lat = lat),
    coords = c("lon", "lat"),
    crs = crs
  )
}

# The port (index into P) whose grown polygon holds each point; of two, the smaller, as rb_flag_ping_port().
.rb_cnr_in_port <- function(lon, lat, P) {
  out <- rep(NA_integer_, length(lon))
  if (!length(lon)) {
    return(out)
  }
  hit <- sf::st_intersects(.rb_cnr_points(lon, lat), P$buf)
  n <- lengths(hit)
  one <- n == 1
  out[one] <- unlist(hit[one])
  for (i in which(n > 1)) {
    h <- hit[[i]]
    out[i] <- h[order(P$area[h], h)][1]
  }
  out
}

# 1 where the point lies in the coastal zone (any of its polygons), else 0; planar, as the R code.
.rb_cnr_coast <- function(lon, lat, coast) {
  if (is.null(coast) || !length(lon)) {
    return(rep(0L, length(lon)))
  }
  pmin(lengths(sf::st_intersects(.rb_cnr_points(lon, lat), coast)), 1L)
}

# Distances in metres from the points to every port, a matrix per call: "geodesic" on the WGS84 ellipsoid
# (lwgeom, which sf::st_distance() calls with s2 off, as the R code ran), "sphere" on ramb's sphere (s2,
# R = 6,371,000 m). Neither reads sf_use_s2(), so the result never depends on that global option, and neither
# is planar: st_nearest_feature() is, with s2 off.
.rb_cnr_dist_fun <- function(P, distance) {
  if (distance == "geodesic") {
    .rb_need("lwgeom")
    return(function(pts) unclass(lwgeom::st_geod_distance(pts, P$geom)))
  }
  .rb_need("s2")
  g <- s2::as_s2_geography(P$geom)
  function(pts) {
    s2::s2_distance_matrix(
      s2::as_s2_geography(sf::st_geometry(pts)),
      g,
      radius = 6371000
    )
  }
}

# The port (index into P) for open voyage ends. recover = FALSE: closest_port(), the closest at any distance.
# recover = TRUE: closest_port_recovery(), of the n_closest ports within reach_m the reference port (the voyage's
# other end) if it is among them, else the closest; NA with none in reach. Ties go to the earlier port.
.rb_cnr_closest <- function(lon, lat, ref, P, par, recover) {
  out <- rep(NA_integer_, length(lon))
  if (!length(lon)) {
    return(out)
  }
  dist <- .rb_cnr_dist_fun(P, par$distance)
  pts <- .rb_cnr_points(lon, lat, 4326)
  for (i in split(seq_along(lon), (seq_along(lon) - 1) %/% 500)) {
    m <- dist(pts[i, ])
    out[i] <- vapply(
      seq_along(i),
      function(r) {
        d <- m[r, ]
        if (!recover) {
          return(which.min(d))
        }
        cand <- which(d <= par$reach_m)
        if (!length(cand)) {
          return(NA_integer_)
        }
        cand <- cand[order(d[cand], cand)][seq_len(min(
          par$n_closest,
          length(cand)
        ))]
        rf <- ref[i[r]]
        if (!is.na(rf) && rf %in% cand) rf else cand[1]
      },
      integer(1)
    )
  }
  out
}

# One batch of whole vessels, sorted by vid, time, lon, lat; k the vessel (or vessel-year) of each ping.
.rb_cnr_batch <- function(d, k, P, coast, par) {
  grp <- match(k, unique(k))
  tm <- as.numeric(d$time)
  cut <- cnr_cut_cpp(
    grp,
    tm,
    as.integer(!is.na(d$port_id)),
    as.numeric(d$speed),
    as.integer(par$n_in),
    par$speed_kn,
    par$gap_s / 3600,
    par$shift_s / 3600,
    as.integer(par$min_n)
  )
  if (!nrow(cut)) {
    return(NULL)
  }
  # ports are coded as indices into lv, the ports' ids (or, without ports, the pings' own)
  lv <- if (is.null(P)) unique(d$port_id[!is.na(d$port_id)]) else P$id
  end_port <- function(i) {
    out <- rep(NA_integer_, length(i))
    ok <- !is.na(i)
    out[ok] <- if (is.null(P)) {
      match(d$port_id[i[ok]], lv)
    } else {
      .rb_cnr_in_port(d$lon[i[ok]], d$lat[i[ok]], P)
    }
    out
  }
  j <- cnr_join_cpp(
    cut$grp,
    cut$s,
    cut$e,
    end_port(cut$dep),
    end_port(cut$e),
    .rb_cnr_coast(d$lon[cut$s], d$lat[cut$s], coast),
    .rb_cnr_coast(d$lon[cut$e], d$lat[cut$e], coast),
    tm,
    par$join_s / 3600
  )
  if (!is.null(P)) {
    # after a silence that was not joined, each side the closest port
    f <- which(j$from_closest)
    t <- which(j$to_closest)
    j$port_from[f] <- .rb_cnr_closest(
      d$lon[j$s[f]],
      d$lat[j$s[f]],
      NULL,
      P,
      par,
      FALSE
    )
    j$port_to[t] <- .rb_cnr_closest(
      d$lon[j$e[t]],
      d$lat[j$e[t]],
      NULL,
      P,
      par,
      FALSE
    )
    # then any end still open; each end's reference is the other end's port before this step
    f0 <- j$port_from
    t0 <- j$port_to
    f <- which(is.na(f0))
    t <- which(is.na(t0))
    j$port_from[f] <- .rb_cnr_closest(
      d$lon[j$s[f]],
      d$lat[j$s[f]],
      t0[f],
      P,
      par,
      TRUE
    )
    j$port_to[t] <- .rb_cnr_closest(
      d$lon[j$e[t]],
      d$lat[j$e[t]],
      f0[t],
      P,
      par,
      TRUE
    )
  }
  data.frame(
    vid = d$vid[j$s],
    year = as.numeric(format(d$time[j$s], "%Y", tz = "UTC")),
    k = k[j$s],
    T1 = d$time[j$s],
    T2 = d$time[j$e],
    port_from = lv[j$port_from],
    port_to = lv[j$port_to],
    n_pings = as.numeric(j$e - j$s + 1)
  )
}

.rb_cut_cnr <- function(
  p,
  con,
  lazy_in,
  map,
  min_pings,
  by_year,
  ports,
  coast,
  cnr,
  batch_pings
) {
  par <- .rb_cnr_par(cnr)
  P <- .rb_cnr_ports(ports, par$buffer_deg)
  if (!is.null(coast)) {
    coast <- sf::st_set_crs(sf::st_geometry(sf::st_transform(coast, 4326)), NA)
  }
  vn <- p |> dplyr::count(vid) |> dplyr::collect()
  vn <- vn[order(-vn$n, vn$vid), ]
  batches <- if (nrow(vn)) {
    split(vn$vid, cumsum(as.numeric(vn$n)) %/% batch_pings)
  } else {
    list()
  }
  out <- lapply(batches, function(g) {
    d <- p |>
      dplyr::filter(vid %in% g) |>
      dplyr::select(vid, time, lon, lat, speed, port_id) |>
      dplyr::collect()
    d <- d[order(d$vid, d$time, d$lon, d$lat), ]
    k <- if (by_year) {
      paste(d$vid, format(d$time, "%Y", tz = "UTC"))
    } else {
      as.character(d$vid)
    }
    v <- .rb_cnr_batch(d, k, P, coast, par)
    if (is.null(v)) {
      return(NULL)
    }
    v <- v[order(v$k, v$T1), ]
    v$voyage_id <- as.numeric(stats::ave(
      seq_len(nrow(v)),
      v$k,
      FUN = seq_along
    ))
    v
  })
  out <- do.call(rbind, out)
  if (is.null(out)) {
    pid <- dplyr::collect(utils::head(dplyr::select(p, port_id), 0))$port_id
    out <- data.frame(
      vid = vector(class(vn$vid)[1], 0),
      year = numeric(0),
      T1 = as.POSIXct(character(0), tz = "UTC"),
      T2 = as.POSIXct(character(0), tz = "UTC"),
      port_from = if (is.null(P)) pid else P$id[0],
      port_to = if (is.null(P)) pid else P$id[0],
      n_pings = numeric(0),
      voyage_id = numeric(0)
    )
  }
  out <- out[
    out$n_pings >= min_pings,
    c(
      "vid",
      if (by_year) "year",
      "voyage_id",
      "T1",
      "T2",
      "port_from",
      "port_to",
      "n_pings"
    )
  ]
  out <- out[order(out$vid, out$T1), ]
  rownames(out) <- NULL
  names(out)[1] <- map[["vid"]]
  if (!lazy_in) {
    .rb_unregister(con)
    return(out)
  }
  dplyr::tbl(con, .rb_register(con, out, "rb_voy_"))
}

# The "iapesca" method: Ifremer's Detect_FishingTrips() with harbours (iapesca 1.3, J. Rodriguez, CC BY 4.0), recoded
# as one DuckDB query; checked against the R function on the Italian tracks (data-raw/iapesca_trips.R). Planar in a
# metric CRS, as the R function is with projected input. Kept from the R function so the two agree:
# - a ping at the same time as an earlier one is dropped, wherever it is (CalcSpeed's duplicated(time));
# - the buffer's step is rounded half to even, as R's round().
# Not kept: the R function loops for ever when no ping is in port and the step rounds to 0 m (the start buffer within
# 2.5 m of the cap); here the buffer then stays at its start.
# "In port" is the exact distance to the nearest harbour, and only pings within 2 m inside a buffer's edge are
# tested against GEOS's 30-segment buffer polygon, which lies inside the exact offset, at most 1.3 m short at 3.7 km.
.rb_iapesca_par <- function(iapesca) {
  par <- list(
    max_speed_kn = 25,
    max_pass = 5L,
    buf_start_m = 2000,
    buf_max_m = 2 / 0.539957 * 1000,
    min_stop_s = 3600,
    crs_m = NULL
  )
  bad <- setdiff(names(iapesca), names(par))
  if (length(bad)) {
    stop(
      "Unknown `iapesca` setting(s): ",
      paste(bad, collapse = ", "),
      ". Known: ",
      paste(names(par), collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  utils::modifyList(par, iapesca)
}

.rb_cut_iapesca <- function(
  p,
  con,
  lazy_in,
  map,
  min_pings,
  by_year,
  ports,
  iapesca
) {
  par <- .rb_iapesca_par(iapesca)
  .rb_extension(con, "spatial")
  if (is.null(par$crs_m)) {
    m <- dplyr::collect(dplyr::summarise(
      p,
      lon = mean(lon, na.rm = TRUE),
      lat = mean(lat, na.rm = TRUE)
    ))
    par$crs_m <- (if (isTRUE(m$lat >= 0)) 32600 else 32700) +
      floor((m$lon + 180) / 6) +
      1
  }
  crs <- sf::st_crs(par$crs_m)
  if (
    is.na(crs) ||
      isTRUE(crs$IsGeographic) ||
      !identical(crs$units_gdal, "metre")
  ) {
    stop("`iapesca$crs_m` must be a projected CRS in metres.", call. = FALSE)
  }
  if (!"port_id" %in% names(ports) || anyNA(ports$port_id)) {
    stop("`ports` must have a column `port_id`, never NA.", call. = FALSE)
  }
  hb <- sf::st_transform(ports, crs)
  hw <- data.frame(port_id = hb$port_id)
  hw$rb_wkb <- lapply(sf::st_as_binary(sf::st_geometry(hb)), as.raw)
  hn <- .rb_register(con, hw, "rb_harb_")
  reach <- par$buf_max_m + 2
  # pings meet harbours in square cells twice the reach wide, an equality join: on the boxes alone, four ranges,
  # DuckDB compared every ping with every harbour (2026.10.28: 26 s at 60 vessels, 85 GiB spilled at 1,800)
  gs <- sprintf("%.17g", 2 * reach)
  # a voyage's times and ports come from its own pings' rows (window functions, ordered first/last), not from joins
  # back to them: DuckDB guessed those tables empty and joined two of them on the vessel alone (336 million rows at 60
  # vessels)
  pass <- function(k) {
    sprintf(
      "
f%1$d AS (SELECT *, CASE WHEN pt IS NULL THEN FALSE WHEN t = pt THEN nm > 0 ELSE nm / ((t - pt) / 3600) >= %3$.17g END AS fl
          FROM (SELECT *, lag(t) OVER w AS pt, sqrt((x - lag(x) OVER w)^2 + (y - lag(y) OVER w)^2) * 0.539957 / 1000 AS nm
                FROM c%2$d WINDOW w AS (PARTITION BY vid, rb_year ORDER BY rid))),
c%1$d AS (SELECT vid, rb_year, time, rid, t, x, y FROM (
          SELECT *, fl AND NOT coalesce(lag(fl) OVER (PARTITION BY vid, rb_year ORDER BY rid), FALSE) AS dr FROM f%1$d)
          WHERE NOT dr)",
      k,
      k - 1,
      par$max_speed_kn
    )
  }
  np <- as.integer(par$max_pass)
  bs <- sprintf("%.17g", par$buf_start_m)
  bm <- sprintf("%.17g", par$buf_max_m)
  ms <- sprintf("%.17g", par$min_stop_s)
  sql <- paste0(
    "
WITH
s0 AS MATERIALIZED (
  SELECT vid, rb_year, time, epoch(time) AS t, ST_X(g) AS x, ST_Y(g) AS y,
         row_number() OVER (PARTITION BY vid, rb_year ORDER BY time, lon, lat) AS rid
  FROM (SELECT vid, time, lon, lat, ",
    if (by_year) "year(time)" else "0",
    " AS rb_year,
               ST_Transform(ST_Point(lon, lat), 'EPSG:4326', '",
    crs$input,
    "', always_xy := true) AS g
        FROM (",
    .rb_sql(dplyr::select(p, vid, time, lon, lat)),
    ")
        WHERE time IS NOT NULL AND lon IS NOT NULL AND lat IS NOT NULL)),
c0 AS (SELECT vid, rb_year, time, rid, t, x, y FROM (
       SELECT *, row_number() OVER (PARTITION BY vid, rb_year, t ORDER BY rid) > 1 AS dup FROM s0)
       WHERE NOT dup),",
    if (np > 0) {
      paste0(paste(sapply(seq_len(np), pass), collapse = ","), ",")
    } else {
      ""
    },
    "
cl AS MATERIALIZED (SELECT *, row_number() OVER (PARTITION BY vid, rb_year ORDER BY rid) AS r,
                           floor(x / ",
    gs,
    ")::BIGINT AS cx, floor(y / ",
    gs,
    ")::BIGINT AS cy FROM c",
    np,
    "),
v AS MATERIALIZED (SELECT vid, rb_year, b0, round_even((",
    bm,
    " - b0) / 5, 0) AS step
                   FROM (SELECT vid, rb_year, least(greatest(",
    bs,
    ", sqrt((max(x) - min(x))^2 + (max(y) - min(y))^2) / 100), ",
    bm,
    ") AS b0
                         FROM cl GROUP BY ALL)),
h AS MATERIALIZED (SELECT port_id, g AS geom, ST_XMin(g) - ",
    reach,
    " AS x0, ST_XMax(g) + ",
    reach,
    " AS x1,
                          ST_YMin(g) - ",
    reach,
    " AS y0, ST_YMax(g) + ",
    reach,
    " AS y1
                   FROM (SELECT port_id, ST_GeomFromWKB(rb_wkb) AS g FROM ",
    hn,
    ")),
hc0 AS (SELECT *, unnest(range(floor(x0 / ",
    gs,
    ")::BIGINT, floor(x1 / ",
    gs,
    ")::BIGINT + 1)) AS cx FROM h),
hc AS MATERIALIZED (SELECT *, unnest(range(floor(y0 / ",
    gs,
    ")::BIGINT, floor(y1 / ",
    gs,
    ")::BIGINT + 1)) AS cy FROM hc0),
d AS MATERIALIZED (SELECT c.vid, c.rb_year, c.r, c.x, c.y, c.cx, c.cy, min(ST_Distance(h.geom, ST_Point(c.x, c.y))) AS d,
                          arg_min(h.port_id, ST_Distance(h.geom, ST_Point(c.x, c.y))) AS pid
                   FROM cl c JOIN hc h ON h.cx = c.cx AND h.cy = c.cy
                   WHERE c.x BETWEEN h.x0 AND h.x1 AND c.y BETWEEN h.y0 AND h.y1 GROUP BY ALL),
b AS MATERIALIZED (SELECT vid, rb_year, j, step, least(b0 + j * step, ",
    bm,
    ") AS bj
                   FROM v, range(0, 9) r(j)),
x AS MATERIALIZED (SELECT d.vid, d.rb_year, d.r, b.j, bool_or(ST_Intersects(ST_Buffer(h.geom, b.bj, 30), ST_Point(d.x, d.y))) AS inp
                   FROM d JOIN b ON b.vid = d.vid AND b.rb_year = d.rb_year AND d.d > b.bj - 2 AND d.d <= b.bj
                   JOIN hc h ON h.cx = d.cx AND h.cy = d.cy
                   WHERE d.x BETWEEN h.x0 AND h.x1 AND d.y BETWEEN h.y0 AND h.y1 GROUP BY ALL),
jj AS (SELECT b.vid, b.rb_year, b.j, b.step, b.bj, coalesce(bool_or(d.d <= b.bj - 2 OR coalesce(x.inp, FALSE)), FALSE) AS any_in
       FROM b LEFT JOIN d ON d.vid = b.vid AND d.rb_year = b.rb_year
       LEFT JOIN x ON x.vid = d.vid AND x.rb_year = d.rb_year AND x.r = d.r AND x.j = b.j GROUP BY ALL),
js AS (SELECT vid, rb_year, min(j) AS js FROM jj WHERE any_in OR step = 0 OR bj >= ",
    bm,
    " GROUP BY ALL),
fb AS (SELECT jj.vid, jj.rb_year, jj.j, jj.bj AS buf FROM jj JOIN js ON js.vid = jj.vid AND js.rb_year = jj.rb_year AND js.js = jj.j),
ip AS MATERIALIZED (SELECT c.vid, c.rb_year, c.r, c.t, c.time, d.pid,
                           coalesce(d.d <= fb.buf - 2, FALSE) OR coalesce(x.inp, FALSE) AS inp
                    FROM cl c JOIN fb ON fb.vid = c.vid AND fb.rb_year = c.rb_year
                    LEFT JOIN d ON d.vid = c.vid AND d.rb_year = c.rb_year AND d.r = c.r
                    LEFT JOIN x ON x.vid = c.vid AND x.rb_year = c.rb_year AND x.r = c.r AND x.j = fb.j),
rn AS (SELECT vid, rb_year, min(r) AS r1, max(r) AS r2, min(t) AS t1, max(t) AS t2, min(time) AS time1, max(time) AS time2,
              first(CASE WHEN pin THEN ppid END ORDER BY r) AS port_from, last(CASE WHEN nin THEN npid END ORDER BY r) AS port_to
       FROM (SELECT *, r - row_number() OVER (PARTITION BY vid, rb_year ORDER BY r) AS g
             FROM (SELECT *, lag(inp) OVER w AS pin, lag(pid) OVER w AS ppid, lead(inp) OVER w AS nin, lead(pid) OVER w AS npid
                   FROM ip WINDOW w AS (PARTITION BY vid, rb_year ORDER BY r))
             WHERE NOT inp)
       GROUP BY vid, rb_year, g),
lab AS (SELECT *, sum(CASE WHEN pt IS NULL OR t1 - pt > ",
    ms,
    " THEN 1 ELSE 0 END)
                    OVER (PARTITION BY vid, rb_year ORDER BY r1 ROWS UNBOUNDED PRECEDING) AS lab
        FROM (SELECT *, lag(t2) OVER (PARTITION BY vid, rb_year ORDER BY r1) AS pt FROM rn)),
tr AS (SELECT vid, rb_year, lab, min(r1) AS r1, max(r2) AS r2, min(time1) AS time1, max(time2) AS time2,
              first(port_from ORDER BY r1) AS port_from, last(port_to ORDER BY r1) AS port_to
       FROM lab GROUP BY vid, rb_year, lab)
SELECT vid, ",
    if (by_year) "rb_year AS year, " else "",
    "CAST(lab AS DOUBLE) AS voyage_id, time1 AS T1, time2 AS T2, port_from, port_to, CAST(r2 - r1 + 1 AS DOUBLE) AS n_pings
FROM tr
WHERE r2 - r1 + 1 >= ",
    as.integer(min_pings)
  )
  out <- dplyr::tbl(con, dplyr::sql(sql))
  out <- dplyr::rename(
    out,
    !!!stats::setNames(rlang::syms("vid"), map[["vid"]])
  )
  if (lazy_in) {
    return(out)
  }
  out <- as.data.frame(dplyr::collect(out))
  .rb_unregister(con)
  out <- out[order(out[[map[["vid"]]]], out$T1), ]
  rownames(out) <- NULL
  out
}

#' Add the logbook trip to each VMS record
#'
#' Adds the logbook trip id to each VMS record of the same vessel whose
#' timestamp falls between the trip's departure and arrival; unmatched
#' records get `NA`. The match of `vmstools::mergeEflalo2Tacsat()`, but with
#' the column names passed as arguments rather than fixed.
#'
#' @param ve A data frame of VMS records, with the `vessel_id` and `time`
#'   columns.
#' @param le A data frame of logbook trips, with the `vessel_id`, `trip_id`,
#'   `departure` and `arrival` columns.
#' @param vessel_id The vessel id column (in both data frames), default `vid`.
#' @param trip_id The trip id column in `le`, default `tid`.
#' @param time The timestamp column in `ve`, default `time`.
#' @param departure,arrival The trip start and end columns in `le`, defaults
#'   `T1` and `T2`.
#'
#' @return `ve` with the trip id column added (the departure and arrival
#'   columns are not carried over).
#'
#' @references Hintzen, N.T., Bastardie, F., Beare, D., et al. (2012).
#'   "VMStools: Open-source software for the processing, analysis and
#'   visualisation of fisheries logbook and VMS data". Fisheries Research,
#'   115–116, 31–43. \doi{10.1016/j.fishres.2011.11.007}.
#' @export
rb_add_logbook_trip <- function(
  ve,
  le,
  vessel_id = vid,
  trip_id = tid,
  time = time,
  departure = T1,
  arrival = T2
) {
  # Turn column names into strings for checking
  vessel_id_chr <- as.character(substitute(vessel_id))
  trip_id_chr <- as.character(substitute(trip_id))
  time_chr <- as.character(substitute(time))
  departure_chr <- as.character(substitute(departure))
  arrival_chr <- as.character(substitute(arrival))

  # Check for required columns in VMS data
  vms_missing <- setdiff(c(vessel_id_chr, time_chr), names(ve))
  if (length(vms_missing) > 0) {
    warning(
      "Missing the following columns in VMS data: ",
      paste(vms_missing, collapse = ", ")
    )
  }

  # Check for required columns in logbook data
  logbook_missing <- setdiff(
    c(vessel_id_chr, trip_id_chr, departure_chr, arrival_chr),
    names(le)
  )
  if (length(logbook_missing) > 0) {
    warning(
      "Missing the following columns in logbook data: ",
      paste(logbook_missing, collapse = ", ")
    )
  }

  # A missing join/id column means the join below cannot run at all - return
  # the VMS data unmodified rather than letting dplyr::left_join error out
  # after the warning above has already told the caller why.
  if (length(vms_missing) > 0 || length(logbook_missing) > 0) {
    return(ve)
  }

  out <- ve |>
    dplyr::left_join(
      le |> dplyr::distinct({{ vessel_id }}, {{ trip_id }}, .keep_all = TRUE),
      by = dplyr::join_by(
        {{ vessel_id }},
        dplyr::between({{ time }}, {{ departure }}, {{ arrival }})
      )
    ) |>
    dplyr::select(-dplyr::any_of(c(departure_chr, arrival_chr)))

  # Warn if all trip_ids are NA after join
  if (all(is.na(out[[trip_id_chr]]))) {
    warning(
      "No trip IDs were matched to the VMS data. Check if timestamps and vessel IDs overlap between datasets."
    )
  }

  # Warn only on a name collision: dplyr then suffixes (.x/.y) and the
  # logbook's departure/arrival columns survive the drop in the join above
  clash <- intersect(c(departure_chr, arrival_chr), names(ve))
  if (length(clash) > 0) {
    warning(
      "Column(s) ",
      paste(clash, collapse = ", "),
      " occur in both 've' and the logbook's departure/arrival columns; ",
      "the join suffixes them (.x/.y) instead of dropping the logbook side."
    )
  }

  return(out)
}


#' Pad the port id onto the ends of a voyage
#'
#' The first ping of a voyage gets the previous ping's port id, and the last
#' ping gets the next one's, so a voyage's end pings carry the ports it sailed
#' between. A ping in port has no voyage: `NA`, as [rb_add_voyages()] leaves
#' it, or an id of 0 or less. Where the neighbour has no port id, the ping keeps
#' its own. The pings are in time order, one vessel at a time.
#'
#' @param voyage_id A voyage id, e.g. the `voyage_id` column from
#'   [rb_add_voyages()].
#' @param port_id A port id, e.g. the `port_id` column from
#'   [rb_flag_ping_port()]: the ports' own key, not a source's port code.
#'
#' @return The `port_id` vector, padded.
#' @export
#' @examples
#' rb_pad_harbour(voyage_id = c(NA, 1, 1, 1, NA), port_id = c(7, NA, NA, NA, 9))
rb_pad_harbour <- function(voyage_id, port_id) {
  sea <- !is.na(voyage_id) & voyage_id > 0
  differs <- function(x) is.na(x) | x != voyage_id
  dplyr::case_when(
    sea & differs(dplyr::lag(voyage_id)) ~ dplyr::coalesce(
      dplyr::lag(port_id),
      port_id
    ),
    sea & differs(dplyr::lead(voyage_id)) ~ dplyr::coalesce(
      dplyr::lead(port_id),
      port_id
    ),
    TRUE ~ port_id
  )
}

#' Link trips to the landings that ended them
#'
#' A step-1 builder: which landing (a sales note, a landing declaration) belongs to which trip. The trips can be
#' declared trips (a logbook's) or voyages cut from the track ([rb_create_voyages()]); the landings come from
#' a buyer or an authority, dated, sometimes with a port. Matching is a cascade of steps from the strictest
#' (same day, same port) to the loosest (two days apart, any port). A step works only on the trips and landings no
#' earlier step took, and accepts a pair only when it is the sole candidate both ways, so an ambiguous match is
#' left for a looser step or left unmatched, never guessed. `match_type` names the step.
#'
#' With `since_previous_days`, a last step links each trip still unmatched to the vessel's next landing within that
#' many days of the trip's end, matched or not: one landing then covers several trips (a weekly landing, or trips
#' landed together). `n_trips` counts the trips on each landing, so a consumer can tell one-to-one from
#' many-to-one (fishycode plan 013, item 5).
#'
#' @param trips A data frame or lazy DuckDB table: the `trip_key` columns, `vid`, `T2` (when the trip ended) and
#'   optionally the arrival port.
#' @param landings A data frame or lazy table: the `landing_key` columns, `vid`, `date` and optionally the port.
#' @param trip_key,landing_key The columns that identify a trip and a landing; their names must differ.
#' @param port_trip,port_landing The port columns, or `NULL`. Steps with `port = TRUE` need both.
#' @param steps The cascade: a data frame with `name`, `dt_days` (how far apart the trip's end date and the
#'   landing date may be) and `port` (whether the ports must agree), in the order tried.
#' @param since_previous_days `NULL`, or the last step's reach in days (e.g. 14): a count of days between two dates,
#'   as `steps`' `dt_days` is, not a length of time.
#' @param vid,T2,date The columns.
#' @return One row per link: the trip key, the landing key, `vid`, `match_type`, `dt_days` (the landing date minus
#'   the trip's end date), `n_trips` (trips on the landing) and `n_landings` (landings on the trip). In the
#'   construct of `trips`; a lazy table for lazy `trips`.
#' @export
#' @examples
#' trips <- tibble::tibble(
#'   tid = 1:4, vid = 1L, port = c("A", "A", "B", "B"),
#'   T2 = as.POSIXct(c("2024-03-01 18:00", "2024-03-03 20:00", "2024-03-05 23:30", "2024-03-06 17:00"), tz = "UTC")
#' )
#' landings <- tibble::tibble(
#'   lid = c(10, 11, 12), vid = 1L, port = c("A", "A", "B"),
#'   date = as.Date(c("2024-03-01", "2024-03-04", "2024-03-07"))
#' )
#' rb_link_trip_landings(trips, landings, "tid", "lid", port_trip = "port", port_landing = "port",
#'   since_previous_days = 3)
rb_link_trip_landings <- function(
  trips,
  landings,
  trip_key,
  landing_key,
  port_trip = NULL,
  port_landing = NULL,
  steps = data.frame(
    name = c("date_port", "date1_port", "date", "date1", "date2"),
    dt_days = c(0, 1, 0, 1, 2),
    port = c(TRUE, TRUE, FALSE, FALSE, FALSE)
  ),
  since_previous_days = NULL,
  vid = "vid",
  T2 = "T2",
  date = "date"
) {
  if (length(intersect(trip_key, landing_key)) > 0) {
    rlang::abort(c(
      "`trip_key` and `landing_key` must have different names.",
      x = sprintf(
        "Both have %s.",
        paste0("`", intersect(trip_key, landing_key), "`", collapse = ", ")
      ),
      i = "Rename one of them, e.g. `schema` to `schema_land`."
    ))
  }
  .rb_check_input(
    trips,
    "rb_link_trip_landings",
    cols = c(vid = vid, T2 = T2),
    also = c(
      stats::setNames(trip_key, trip_key),
      if (!is.null(port_trip)) c(port_trip = port_trip)
    )
  )
  .rb_need_cols(landings, "landings", c(landing_key, vid, date, port_landing))
  if (any(steps$port) && (is.null(port_trip) || is.null(port_landing))) {
    steps <- steps[!steps$port, ]
  }
  lazy_in <- inherits(trips, "tbl_lazy")
  con <- .rb_con_for(trips, landings)
  .rb_scope()
  q <- function(x) if (length(x) == 0) character(0) else .rb_q(con, x)
  t_sql <- .rb_in_sql(trips, con)
  l_sql <- .rb_in_sql(landings, con)
  tk <- paste(sprintf("t.%s", q(trip_key)), collapse = ", ")
  lk <- paste(sprintf("l.%s", q(landing_key)), collapse = ", ")
  tp <- if (is.null(port_trip)) {
    "CAST(NULL AS VARCHAR)"
  } else {
    sprintf("CAST(t.%s AS VARCHAR)", q(port_trip))
  }
  lp <- if (is.null(port_landing)) {
    "CAST(NULL AS VARCHAR)"
  } else {
    sprintf("CAST(l.%s AS VARCHAR)", q(port_landing))
  }
  # one row per trip and per landing, with a single text key each
  tt <- .rb_fill(
    "SELECT {tk}, t.{q(vid)} AS rb_vid, CAST(t.{q(T2)} AS DATE) AS rb_d, {tp} AS rb_p,
            concat_ws('|', {paste(sprintf('CAST(t.%s AS VARCHAR)', q(trip_key)), collapse = ', ')}) AS rb_tk
     FROM ({t_sql}) t"
  )
  ll <- .rb_fill(
    "SELECT {lk}, l.{q(vid)} AS rb_vid, CAST(l.{q(date)} AS DATE) AS rb_d, {lp} AS rb_p,
            concat_ws('|', {paste(sprintf('CAST(l.%s AS VARCHAR)', q(landing_key)), collapse = ', ')}) AS rb_lk
     FROM ({l_sql}) l"
  )
  taken_t <- character(0)
  taken_l <- character(0)
  links <- list()
  for (i in seq_len(nrow(steps))) {
    tu <- .rb_sql(dplyr::tbl(
      con,
      .rb_register(con, data.frame(rb_tk = taken_t))
    ))
    lu <- .rb_sql(dplyr::tbl(
      con,
      .rb_register(con, data.frame(rb_lk = taken_l))
    ))
    pc <- if (steps$port[i]) {
      "AND t.rb_p IS NOT NULL AND t.rb_p = l.rb_p"
    } else {
      ""
    }
    d <- DBI::dbGetQuery(
      con,
      .rb_fill(
        "WITH t AS (SELECT * FROM ({tt}) WHERE rb_tk NOT IN (SELECT rb_tk FROM ({tu}))),
              l AS (SELECT * FROM ({ll}) WHERE rb_lk NOT IN (SELECT rb_lk FROM ({lu}))),
              c AS (SELECT t.rb_tk, l.rb_lk, l.rb_d - t.rb_d AS dt_days
                    FROM t JOIN l ON l.rb_vid = t.rb_vid AND abs(l.rb_d - t.rb_d) <= {steps$dt_days[i]} {pc}),
              n AS (SELECT *, count(*) OVER (PARTITION BY rb_tk) AS nt, count(*) OVER (PARTITION BY rb_lk) AS nl FROM c)
         SELECT rb_tk, rb_lk, dt_days FROM n WHERE nt = 1 AND nl = 1"
      )
    )
    if (nrow(d) > 0) {
      d$match_type <- steps$name[i]
      links[[length(links) + 1]] <- d
      taken_t <- c(taken_t, d$rb_tk)
      taken_l <- c(taken_l, d$rb_lk)
    }
  }
  if (!is.null(since_previous_days)) {
    tu <- .rb_sql(dplyr::tbl(
      con,
      .rb_register(con, data.frame(rb_tk = taken_t))
    ))
    d <- DBI::dbGetQuery(
      con,
      .rb_fill(
        "WITH t AS (SELECT * FROM ({tt}) WHERE rb_tk NOT IN (SELECT rb_tk FROM ({tu})))
         SELECT t.rb_tk, l.rb_lk, l.rb_d - t.rb_d AS dt_days
         FROM t JOIN ({ll}) l ON l.rb_vid = t.rb_vid AND l.rb_d >= t.rb_d AND l.rb_d - t.rb_d <= {since_previous_days}
         QUALIFY row_number() OVER (PARTITION BY t.rb_tk ORDER BY l.rb_d, l.rb_lk) = 1"
      )
    )
    if (nrow(d) > 0) {
      d$match_type <- "since_previous"
      links[[length(links) + 1]] <- d
    }
  }
  lk_df <- if (length(links)) {
    do.call(rbind, links)
  } else {
    data.frame(
      rb_tk = character(0),
      rb_lk = character(0),
      dt_days = numeric(0),
      match_type = character(0)
    )
  }
  m_sql <- .rb_sql(dplyr::tbl(con, .rb_register(con, lk_df)))
  sql <- .rb_fill(
    "WITH m AS ({m_sql}),
          t AS ({tt}), l AS ({ll})
     SELECT {paste(sprintf('t.%s', q(trip_key)), collapse = ', ')}, {paste(sprintf('l.%s', q(landing_key)), collapse = ', ')},
            t.rb_vid AS {q(vid)}, m.match_type, CAST(m.dt_days AS INTEGER) AS dt_days,
            count(*) OVER (PARTITION BY m.rb_lk) AS n_trips, count(*) OVER (PARTITION BY m.rb_tk) AS n_landings
     FROM m JOIN t ON t.rb_tk = m.rb_tk JOIN l ON l.rb_lk = m.rb_lk"
  )
  if (lazy_in) {
    return(.rb_hold(dplyr::tbl(con, dplyr::sql(sql))))
  }
  out <- DBI::dbGetQuery(con, sql)
  .rb_unregister(con)
  .rb_as_given(
    out[do.call(order, unname(as.list(out[c(vid, trip_key)]))), ],
    trips
  )
}
