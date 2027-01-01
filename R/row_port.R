# row_port.R — the port row of the flow diagram: was the vessel in port, and between which two ports is it at sea?

#' Was it in port?
#'
#' A row of the fishing-activity flow. Each ping gets the port call it lies in, or, at sea, the port the vessel came from
#' and the port it went to next.
#'
#' A **port call** is a visit to a port in which the vessel stood still, under `still_kn`, however short the visit was. Where
#' the pings are too far apart to show it, it is a visit that can have lasted `min_dwell_s`, two hours by default. Two visits
#' to one port with no sailing between them are one port call ([rb_select_port_calls()]). What can show a visit, named in
#' `port_basis`:
#'
#' * `"pings"`: pings inside the port;
#' * `"events"`: a port message (`port_events`), or both (`"events+pings"`);
#' * `"silence"`: a silence at sea long enough to sail to a port, stay and sail on. Used only where there are no
#'   `port_events`: where the ports' own reports tell of most visits, a silence they do not speak of is mostly none.
#'
#' At sea it is `"none"`. A port call may hold no ping at all. It still counts: `last_port_call_id` goes up for the pings
#' after it, which is how [rb_voyage()] tells two voyages apart with no other table. A vessel passing through a port's
#' area has made no port call, and those pings are at sea.
#'
#' The visits are those of [rb_create_port_calls()]'s method `"visits"`, and [rb_select_port_calls()] chooses among them.
#'
#' @param pings A data frame or a lazy DuckDB table with `vid`, `time`, `lon` and `lat`. Flagged pings ([rb_flag()]) are
#'   left out, and get empty columns.
#' @param ports The ports' outlines, an sf object with `port_id`.
#' @param port_events Messages from ports, or `NULL`: `vid`, `time` and `port_id`. With `io` (`"I"` arrival, `"U"`
#'   departure) and, if known, `lon` and `lat`, each is first held against the track and the ports
#'   ([rb_flag_port_event()]), and only the good ones count; with a column `good` of your own, that is used. With
#'   neither, every message is believed.
#' @param still_kn Under this speed, in knots, the vessel stands still. 0 judges by the length of the visit alone.
#' @param min_dwell_s A visit with no stop seen is a port call if it can have lasted this many seconds. `Inf` leaves those
#'   out.
#' @param save_to A folder. The tables behind the row are written there: `port_visit.parquet`, every visit and silence
#'   however short, and `port_call.parquet`, the port calls. Both carry `port_call_id`, the beginning and the end, the least
#'   and the most the visit can have lasted, and its slowest step. The default writes nothing.
#'
#' @return `pings`, the same rows in the same order, with `port_call_id` and `port_id` (in port; else `NA`),
#'   `last_port_call_id` (the vessel's latest port call so far; `NA` before its first), `port_from` and `port_to` (at
#'   sea: the ports either side; `NA` where the track begins or ends at sea) and `port_basis`. A `port_call_id` is a
#'   number within its vessel; the numbers have gaps where a visit is no
#'   port call of its own.
#' @family rows of the flow
#' @seealso [rb_voyage()], the next row.
#' @export
#' @examples
#' box <- function(x, y) sf::st_polygon(list(cbind(x + c(-1, 1, 1, -1, -1) / 50, y + c(-1, -1, 1, 1, -1) / 50)))
#' ports <- sf::st_sf(port_id = c("home", "away"), geometry = sf::st_sfc(box(-20, 64), box(-19, 64), crs = 4326))
#' pings <- data.frame(
#'   vid = 1, time = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:9,
#'   lon = c(-20, -20, -20, -19.7, -19.4, -19, -19, -19, -19, -19.4), lat = 64
#' )
#' rb_port(pings, ports)
rb_port <- function(
  pings,
  ports,
  port_events = NULL,
  still_kn = 1,
  min_dwell_s = 7200,
  save_to = NULL
) {
  proto <- .rb_check_input(
    pings,
    "rb_port",
    types = c(time = "time", lon = "numeric", lat = "numeric"),
    fresh = TRUE
  )
  if (
    missing(ports) || !inherits(ports, "sf") || !"port_id" %in% names(ports)
  ) {
    rlang::abort(
      "`ports` must be an sf object of the ports' outlines, with a column `port_id`."
    )
  }
  if (
    !is.numeric(still_kn) ||
      length(still_kn) != 1 ||
      !is.finite(still_kn) ||
      still_kn < 0
  ) {
    rlang::abort("`still_kn` must be one speed in knots, 0 or more.")
  }
  if (
    !is.numeric(min_dwell_s) ||
      length(min_dwell_s) != 1 ||
      is.na(min_dwell_s) ||
      min_dwell_s < 0
  ) {
    rlang::abort("`min_dwell_s` must be one number of seconds, 0 or more.")
  }
  .rb_save_dir(save_to)
  con <- .rb_con_for(pings, port_events)
  .rb_scope()
  p <- .rb_row_in(pings, con)
  usable <- .rb_usable_sql(names(proto))
  calls <- .rb_row_calls(
    p,
    usable,
    ports,
    port_events,
    still_kn,
    min_dwell_s,
    save_to,
    con
  )
  # read twice below, and once more by a lazy result
  assign(calls, con, envir = .rb_tmp)

  # Each ping meets the latest call that began by then. It lies in that call or, at sea, after it; where the call before
  # ends at the very second this one begins, a ping of that second is the earlier's. Before a vessel's first call there is
  # none to meet, and the port ahead is the first call's.
  # What the SQL adds is named `rb_`: beside `p.*` a column of the user's by the same name would be read in its place.
  out <- dplyr::tbl(
    con,
    dplyr::sql(sprintf(
      "
WITH calls AS (SELECT vid, CAST(port_call_id AS INTEGER) AS rb_id, port_id AS rb_port, T_in AS rb_in_at,
                      T_out AS rb_out_at, evidence AS rb_ev FROM (%1$s)),
c AS (SELECT *, lag(rb_id) OVER w AS rb_id0, lag(rb_port) OVER w AS rb_port0, lag(rb_out_at) OVER w AS rb_out0,
             lag(rb_ev) OVER w AS rb_ev0, lead(rb_port) OVER w AS rb_port9
      FROM calls WINDOW w AS (PARTITION BY vid ORDER BY rb_id)
      QUALIFY row_number() OVER (PARTITION BY vid, rb_in_at ORDER BY rb_id DESC) = 1),
f AS (SELECT vid, arg_min(rb_port, rb_id) AS rb_port1 FROM calls GROUP BY vid),
p AS (SELECT *, (%2$s) AS rb_ok FROM (%3$s)),
j AS (SELECT p.*, c.* EXCLUDE (vid, rb_in_at, rb_out0), coalesce(p.rb_ok AND c.rb_out0 >= p.time, FALSE) AS rb_before
      FROM p ASOF LEFT JOIN c ON p.vid = c.vid AND p.time >= c.rb_in_at),
k AS (SELECT j.*, f.rb_port1, coalesce(j.rb_ok AND (j.rb_before OR j.time <= j.rb_out_at), FALSE) AS rb_in
      FROM j LEFT JOIN f ON f.vid = j.vid)
SELECT %4$s,
       CASE WHEN rb_before THEN rb_id0 WHEN rb_in THEN rb_id END AS port_call_id,
       CASE WHEN rb_before THEN rb_port0 WHEN rb_in THEN rb_port END AS port_id,
       CASE WHEN rb_before THEN rb_id0 WHEN rb_ok THEN rb_id END AS last_port_call_id,
       CASE WHEN rb_ok AND NOT rb_in THEN rb_port END AS port_from,
       CASE WHEN rb_ok AND NOT rb_in THEN CASE WHEN rb_id IS NULL THEN rb_port1 ELSE rb_port9 END END AS port_to,
       CASE WHEN rb_before THEN rb_ev0 WHEN rb_in THEN rb_ev WHEN rb_ok THEN 'none' END AS port_basis
FROM k",
      paste("SELECT * FROM", calls),
      usable,
      .rb_sql(p),
      paste(DBI::dbQuoteIdentifier(con, colnames(p)), collapse = ", ")
    ))
  )
  .rb_row_out(out, pings, con)
}

# The port calls of the pings `p`, those that part voyages, as a temporary table: its name. Everything else made on the way
# is dropped here, so that a lazy result keeps this one table alone.
.rb_row_calls <- function(
  p,
  usable,
  ports,
  port_events,
  still_kn,
  min_dwell_s,
  save_to,
  con
) {
  .rb_scope()
  track <- dplyr::tbl(
    con,
    dplyr::sql(sprintf(
      "SELECT vid, time, lon, lat, %s AS speed FROM (%s) WHERE %s",
      if ("speed" %in% colnames(p)) "TRY_CAST(speed AS DOUBLE)" else "NULL::DOUBLE",
      .rb_sql(p),
      usable
    ))
  )
  events <- .rb_row_events(
    port_events,
    ports,
    track,
    con,
    call = rlang::caller_env()
  )
  visits <- .rb_adopt(
    con,
    rb_create_port_calls(track, ports, method = "visits", events = events)
  )
  known <- if (is.null(events)) visits else dplyr::filter(visits, .data$rule == "visit")
  calls <- .rb_adopt(con, rb_select_port_calls(known, still_kn = still_kn, min_dwell_s = min_dwell_s))
  .rb_save(visits, save_to, "port_visit", con, order = c("vid", "port_call_id"))
  .rb_save(calls, save_to, "port_call", con, order = c("vid", "port_call_id"))
  .rb_temp_table(con, .rb_sql(calls), keep = TRUE)
}

# The port messages as rb_create_port_calls() takes them, with `good`: the user's own, else judged by
# rb_flag_port_event() where they say arrival or departure, else all believed.
.rb_row_events <- function(
  events,
  ports,
  track,
  con,
  call = rlang::caller_env()
) {
  if (is.null(events)) {
    return(NULL)
  }
  if (!(is.data.frame(events) || inherits(events, "tbl_lazy"))) {
    rlang::abort(
      "`port_events` must be a data frame or a lazy DuckDB table.",
      call = call
    )
  }
  miss <- setdiff(c("vid", "time", "port_id"), colnames(events))
  if (length(miss)) {
    rlang::abort(
      sprintf(
        "`port_events` must have %s.",
        paste0("`", miss, "`", collapse = ", ")
      ),
      call = call
    )
  }
  e <- .rb_as_lazy(events, con)
  if ("good" %in% colnames(e)) {
    return(e)
  }
  if (!"io" %in% colnames(e)) {
    return(dplyr::mutate(e, good = TRUE))
  }
  e <- .rb_adopt(con, rb_flag_port_event(e, ports = ports, pings = track))
  dplyr::tbl(
    con,
    .rb_temp_table(
      con,
      .rb_sql(dplyr::select(e, "vid", "time", "io", "port_id", "good"))
    )
  )
}
