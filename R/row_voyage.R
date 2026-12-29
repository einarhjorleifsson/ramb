# row_voyage.R — the voyage row of the flow diagram: which voyage is the ping of?

#' Which voyage?
#'
#' A row of the fishing-activity flow. A voyage is everything a vessel does between two port calls, fishing or not.
#' [rb_port()] has said for each ping which port call came last, so the voyage follows from the pings alone: at sea, a
#' new one begins where the last port call is another.
#'
#' `voyage_basis` says how sure its two ends are:
#'
#' * `"port_calls"`: a port call on either side;
#' * `"open_start"`, `"open_end"`, `"open"`: the track begins at sea, ends at sea, or both, so the voyage was longer than
#'   what is seen of it;
#' * `"none"`: in port, no voyage.
#'
#' @param pings The pings from [rb_port()]: a data frame or a lazy DuckDB table with `vid`, `time`, `port_call_id`,
#'   `last_port_call_id`, `port_from` and `port_to`. Flagged pings are left out, and get empty columns.
#' @param save_to A folder. The table behind the row is written there as `voyage.parquet`: a row for each voyage, with
#'   its first and last ping at sea (`T1`, `T2`), the two ports and the number of pings. The default writes nothing.
#'
#' @return `pings`, the same rows in the same order, with `voyage_id` (`NA` in port) and `voyage_basis`. A voyage is
#'   numbered within its vessel, from 1, over the whole of the data: it is not cut at New Year.
#' @family rows of the flow
#' @seealso [rb_port()], the row before.
#' @export
#' @examples
#' # what rb_port() has added to six pings: out, a call at port 7 that no ping was heard in, out again
#' pings <- data.frame(
#'   vid = 1, time = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:5, lon = -20, lat = 64,
#'   port_call_id = c(1, NA, NA, NA, NA, 3), last_port_call_id = c(1, 1, 1, 2, 2, 3),
#'   port_from = c(NA, 5, 5, 7, 7, NA), port_to = c(NA, 7, 7, 5, 5, NA)
#' )
#' rb_voyage(pings)
rb_voyage <- function(pings, save_to = NULL) {
  proto <- .rb_check_input(
    pings,
    "rb_voyage",
    types = c(time = "time"),
    fresh = TRUE
  )
  .rb_save_dir(save_to)
  con <- .rb_con_for(pings)
  .rb_scope()
  p <- .rb_row_in(pings, con)
  usable <- .rb_usable_sql(names(proto))
  # one row a voyage: the sea pings that share a vessel and a last port call; written once, since it is read again below
  v <- .rb_temp_table(
    con,
    sprintf(
      "
SELECT vid, CAST(row_number() OVER (PARTITION BY vid ORDER BY min(time)) AS INTEGER) AS voyage_id,
       min(time) AS T1, max(time) AS T2, any_value(port_from) AS port_from, any_value(port_to) AS port_to,
       count(*) AS n_pings,
       CASE WHEN any_value(port_from) IS NULL AND any_value(port_to) IS NULL THEN 'open'
            WHEN any_value(port_from) IS NULL THEN 'open_start' WHEN any_value(port_to) IS NULL THEN 'open_end'
            ELSE 'port_calls' END AS voyage_basis,
       last_port_call_id AS rb_last
FROM (%s) WHERE %s AND port_call_id IS NULL GROUP BY vid, last_port_call_id",
      .rb_sql(p),
      usable
    )
  )
  .rb_save(
    dplyr::select(dplyr::tbl(con, v), -"rb_last"),
    save_to,
    "voyage",
    con,
    order = c("vid", "voyage_id")
  )
  # the pings at sea, not in port, by the key they are joined on: a condition on the pings alone in ON makes a nested loop
  out <- dplyr::tbl(
    con,
    dplyr::sql(sprintf(
      "
SELECT %s, v.voyage_id, CASE WHEN p.rb_ok THEN coalesce(v.voyage_basis, 'none') END AS voyage_basis
FROM (SELECT *, (%s) AS rb_ok, CASE WHEN rb_ok AND port_call_id IS NULL THEN vid END AS rb_vid FROM (%s)) p
LEFT JOIN %s v ON v.vid = p.rb_vid AND v.rb_last IS NOT DISTINCT FROM p.last_port_call_id",
      paste0("p.", DBI::dbQuoteIdentifier(con, colnames(p)), collapse = ", "),
      usable,
      .rb_sql(p),
      v
    ))
  )
  .rb_row_out(out, pings, con)
}
