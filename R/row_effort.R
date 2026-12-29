# row_effort.R — the effort row of the flow diagram: how much time does the ping stand for?

#' How much time does the ping stand for?
#'
#' A row of the fishing-activity flow. Every ping gets the time to the vessel's next ping, fishing or not. The effort of
#' whatever you choose is then the sum over the pings you keep:
#' `pings |> dplyr::filter(fishing) |> dplyr::summarise(hours = sum(hours, na.rm = TRUE))`.
#'
#' The next ping is looked for within the same voyage ([rb_voyage()]) or the same port call ([rb_port()]), where the pings
#' have them, and among the good pings only. So no time is counted across a port call or up to a wrong position, and the
#' last ping of a voyage stands for no time.
#'
#' `interval_flag` says where the time is not simply that:
#'
#' * `"capped"`: the next ping came later than `max_interval_s`, and only that much is counted;
#' * `"edge"`: there is no next ping, and no time.
#'
#' The method is [rb_add_effort()]'s, with its defaults.
#'
#' @param pings A data frame or a lazy DuckDB table with `vid` and `time`. If there are any: `voyage_id` and
#'   `port_call_id`, `kw` (the vessel's engine power, kW), and `width` with `speed` (the width of a towed gear in metres,
#'   and knots). Flagged pings ([rb_flag()]) are left out, and get empty columns.
#' @param vessels The engine power of the vessels, or `NULL`: `vid`, `kw` and, where it changes, `year`. One row a vessel,
#'   or a vessel and year.
#' @param max_interval_s The longest time a ping can stand for, in seconds. After a longer silence it is not known what
#'   the vessel did. `Inf` sets no limit.
#'
#' @return `pings`, the same rows in the same order, with `hours`, `kw_hours` (hours times the engine power; `NA` where it
#'   is not known), `interval_flag` and `effort_basis` (`"derived"`, or `"none"` where there are no hours). Where the pings
#'   have a `width`, also `pressure`: the area in km² that the gear sweeps in the time, if it is fishing. Sum it over
#'   fishing pings only.
#' @family rows of the flow
#' @export
#' @examples
#' pings <- data.frame(
#'   vid = 1, time = as.POSIXct("2024-03-01", tz = "UTC") + c(0, 600, 1200, 12000), voyage_id = 1,
#'   fishing = c(TRUE, TRUE, FALSE, FALSE)
#' )
#' out <- rb_effort(pings, vessels = data.frame(vid = 1, kw = 1000))
#' out
#' # the effort of the pings called fishing
#' sum(out$hours[out$fishing])
rb_effort <- function(pings, vessels = NULL, max_interval_s = 7200) {
  proto <- .rb_check_input(
    pings,
    "rb_effort",
    types = c(time = "time"),
    fresh = TRUE
  )
  have <- names(proto)
  con <- .rb_con_for(pings, vessels)
  .rb_scope()
  by_year <- .rb_effort_vessels(vessels, have)
  if (by_year) {
    vessels <- dplyr::rename(vessels, .rb_year = "year")
  }
  p <- .rb_row_in(pings, con)
  width <- "width" %in% have
  x <- dplyr::tbl(
    con,
    dplyr::sql(sprintf(
      "SELECT *, coalesce(%s, FALSE) AS \".rb_ok\", year(time) AS \".rb_year\" FROM (%s)",
      .rb_usable_sql(have),
      .rb_sql(p)
    ))
  )
  x <- .rb_adopt(
    con,
    rb_add_effort(
      x,
      vessels = if (!is.null(vessels)) {
        dplyr::select(vessels, "vid", "kw", dplyr::any_of(".rb_year"))
      },
      by = c(".rb_ok", intersect(c("voyage_id", "port_call_id"), have)),
      vessel_by = c("vid", if (by_year) ".rb_year"),
      max_interval_s = max_interval_s,
      width = if (width) "width"
    )
  )
  added <- c(
    "hours",
    "kw_hours",
    "interval_flag",
    "effort_basis",
    if (width) "pressure"
  )
  out <- dplyr::mutate(
    x,
    dplyr::across(dplyr::all_of(added), \(v) dplyr::if_else(.rb_ok, v, NA))
  )
  .rb_row_out(
    dplyr::select(out, dplyr::all_of(c(colnames(p), added))),
    pings,
    con
  )
}

# The vessels' table, checked: is the engine power by year? A vessel in two rows would double its pings.
.rb_effort_vessels <- function(vessels, have, call = rlang::caller_env()) {
  if (is.null(vessels)) {
    return(FALSE)
  }
  if (!(is.data.frame(vessels) || inherits(vessels, "tbl_lazy"))) {
    rlang::abort(
      "`vessels` must be a data frame or a lazy DuckDB table.",
      call = call
    )
  }
  miss <- setdiff(c("vid", "kw"), colnames(vessels))
  if (length(miss)) {
    rlang::abort(
      sprintf(
        "`vessels` must have %s.",
        paste0("`", miss, "`", collapse = ", ")
      ),
      call = call
    )
  }
  if ("kw" %in% have) {
    rlang::abort(
      "`pings` and `vessels` both have a column `kw`: drop one of them.",
      call = call
    )
  }
  key <- c("vid", intersect("year", colnames(vessels)))
  twice <- dplyr::ungroup(vessels) |>
    dplyr::count(dplyr::across(dplyr::all_of(key)), name = "n_rows") |>
    dplyr::filter(.data$n_rows > 1) |>
    utils::head(1) |>
    dplyr::collect()
  if (nrow(twice)) {
    rlang::abort(
      sprintf(
        "`vessels` must have one row for each %s.",
        paste0("`", key, "`", collapse = " and ")
      ),
      call = call
    )
  }
  "year" %in% key
}
