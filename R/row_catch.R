# row_catch.R — the catch row of the flow diagram: which part of the catch is the ping's?
#
# The choices are the user's, and none has a default (the maintainer, 2026-12-30): which pings share the catch, whether it is
# the logged catch or the landed, and what becomes of a record with none of those pings. The links between pings, records and landings are worked out again from the
# tables rb_record() was given, by the same code: a ping that several records claim can only say "several".

#' Which part of the catch is the ping's?
#'
#' The last row of the fishing-activity flow, and the only one that asks you to choose. A catch is told for a haul, a day or
#' a landing, never for a ping. `rb_catch()` divides it over the pings you say, by the time each stands for (`hours`).
#'
#' **You choose which pings share the catch**, in `over`: any condition on the columns of the pings. `over = fishing` takes
#' [rb_activity()]'s answer. `over = speed > 2 & speed < 4` is a speed range of your own, and `over = !is.na(record_id)` every
#' ping of a logbook record, whatever the vessel did.
#'
#' **You choose which catch**: `logged`, as the skipper wrote it, or `landed`, as it was weighed. They are two measures of
#' the same fish, so they are never added. One call takes one of them. Call the function twice to have both, in two columns.
#'
#' **You choose what becomes of a record with none of those pings**, in `no_ping`: `"voyage"` moves its catch to the chosen
#' pings of its voyage, `"unplaced"` lists it as unplaced. The first keeps more of the catch on the map, the second keeps every
#' kilogram inside the record it was logged for.
#'
#' # Where the kilograms go
#'
#' * **Logged:** a record's catch goes to the chosen pings of that record (`"record"`). If it has none
#'   and `no_ping = "voyage"`, it goes to all the chosen pings of the voyage the record lies in (`"voyage"`).
#' * **Landed:** a landing's catch goes to the chosen pings of the voyages it came from (`"landing"`). A ping whose record
#'   names its landing takes from that one alone.
#'
#' Kilograms with no chosen ping are not moved further. They are in `catch_unplaced_logged.parquet` or
#' `catch_unplaced_landed.parquet`, with the reason, and a message says how many there are. So what is on the pings and
#' what is in that file add up to what you gave.
#'
#' **All species together.** A ping has one row, and its kilograms are the sum over the species. The kilograms of each species
#' are in `ping_catch_logged.parquet` or `ping_catch_landed.parquet`. For one species alone, give a table with only that
#' species.
#'
#' **A rule, not a measurement.** That the catch follows the hours means one catch rate for the whole haul, day or landing.
#' The coarser the unit, the less the result says of where in it the fish were caught.
#'
#' @param pings The pings from [rb_effort()]: a data frame or a lazy DuckDB table with `vid`, `time`, `voyage_id`, `hours`,
#'   and the columns `over` uses. For the landed catch also `port_to`.
#' @param over Which pings share the catch: a condition on the columns of `pings`, as in [dplyr::filter()]. A ping for
#'   which it is `NA` takes no part.
#' @param logged The logged catch, a row for each record and species: `record_id`, `kg` and, if you have it, `species`.
#'   Needs `logbook`.
#' @param landed The landed catch, a row for each landing and species: `landing_id`, `kg` and, if you have it, `species`.
#'   Needs `landings`, or a `logbook` that names them.
#' @param no_ping For the `logged` catch: `"voyage"` or `"unplaced"`, what becomes of a record that has none of the chosen
#'   pings. A landing's catch is over whole voyages already, so with `landed` it is left out.
#' @param logbook,landings,gears,abroad The same tables that [rb_record()] was given.
#' @param save_to A folder. The tables behind the row are written there, for the logged catch `ping_catch_logged.parquet`, a
#'   row for each ping, record and species (`vid`, `time`, `record_id`, `species`, `kg`, `basis`), and
#'   `catch_unplaced_logged.parquet`, a row for each record and species with no ping (`record_id`, `species`, `kg`,
#'   `reason`); for the landed catch the two ending `_landed`, with `landing_id`. The default writes nothing.
#'
#' @return `pings`, the same rows in the same order, with `logged_kg` and `logged_basis` (`"record"`, `"voyage"` or
#'   `"none"`), or `landed_kg` and `landed_basis` (`"landing"` or `"none"`). A ping with no catch has 0, a flagged one `NA`.
#' @family rows of the flow
#' @seealso [rb_effort()], the row before.
#' @export
#' @examples
#' # what the rows before have made of a voyage: a tow of two hours in it, and an hour of fishing nobody logged
#' at <- function(h) as.POSIXct("2024-06-01", tz = "UTC") + 3600 * h
#' pings <- data.frame(
#'   vid = 1, time = at(0:5), voyage_id = 1, port_to = 7, hours = c(1, 1, 1, 1, 1, NA),
#'   fishing = c(FALSE, TRUE, TRUE, FALSE, TRUE, FALSE)
#' )
#' logbook <- data.frame(record_id = 11, vid = 1, date = as.Date(at(0)), gear = "OTB", t2 = at(1), t3 = at(3))
#' landings <- data.frame(landing_id = 501, vid = 1, date = as.Date(at(0)), port_id = 7)
#' pings |>
#'   rb_catch(over = fishing, logged = data.frame(record_id = 11, kg = 1000), no_ping = "voyage", logbook = logbook) |>
#'   rb_catch(over = fishing, landed = data.frame(landing_id = 501, kg = 900), landings = landings)
rb_catch <- function(
  pings,
  over,
  logged = NULL,
  landed = NULL,
  no_ping = NULL,
  logbook = NULL,
  landings = NULL,
  gears = NULL,
  abroad = NULL,
  save_to = NULL
) {
  proto <- .rb_check_input(pings, "rb_catch", types = c(time = "time", hours = "numeric"))
  have <- names(proto)
  if (missing(over)) {
    rlang::abort(c(
      "Say in `over` which pings share the catch.",
      i = "Such as `over = fishing`, or any other condition on the columns of `pings`."
    ))
  }
  if (is.null(logged) == is.null(landed)) {
    rlang::abort(c(
      "Give the `logged` catch or the `landed`, one of them.",
      i = "They are two measures of the same fish. Call rb_catch() twice to have both, each in its own column."
    ))
  }
  what <- if (is.null(landed)) "logged" else "landed"
  key <- if (what == "logged") "record_id" else "landing_id"
  if (what == "logged" && !(is.character(no_ping) && length(no_ping) == 1 && no_ping %in% c("voyage", "unplaced"))) {
    rlang::abort(c(
      "Say in `no_ping` what becomes of a record with none of the chosen pings.",
      i = "\"voyage\" moves its catch to the chosen pings of its voyage, \"unplaced\" lists it as unplaced."
    ))
  }
  if (what == "landed" && !is.null(no_ping)) {
    rlang::abort("`no_ping` is for the `logged` catch: a landing's is over whole voyages already.")
  }
  if (what == "logged" && is.null(logbook)) {
    rlang::abort("The `logged` catch needs the `logbook`: the table rb_record() was given.")
  }
  if (what == "landed" && is.null(landings) && is.null(logbook)) {
    rlang::abort("The `landed` catch needs the `landings`: the table rb_record() was given.")
  }
  if (!is.null(landings) && what == "landed" && !"port_to" %in% have) {
    rlang::abort(c("`pings` must have a column `port_to` for the landings.", i = "It is added by `rb_port()`."))
  }
  add <- paste0(what, c("_kg", "_basis"))
  if (any(add %in% have)) {
    rlang::abort(c(
      sprintf("`pings` already has %s.", paste0("`", intersect(add, have), "`", collapse = ", ")),
      i = "rb_catch() has probably been run on it already; drop those columns to run it again."
    ))
  }
  .rb_save_dir(save_to)
  con <- .rb_con_for(pings, logged, landed, logbook, landings, gears)
  .rb_scope()
  given <- .rb_catch_table(con, if (what == "logged") logged else landed, what, key)
  p <- .rb_row_in(pings, con)
  temp <- function(...) .rb_temp_table(con, sprintf(...))
  chosen <- dplyr::mutate(p, rb_over = {{ over }})
  if (!is.logical(dplyr::collect(utils::head(dplyr::select(chosen, "rb_over"), 0))$rb_over)) {
    rlang::abort("`over` must be a condition, `TRUE` or `FALSE` for each ping.")
  }
  usable <- .rb_usable_sql(have)
  # the pings at sea, one a vessel and time, as rb_record() reads them; and how many hours of them are chosen (`n` pings)
  sea <- temp(
    "SELECT vid, time, any_value(voyage_id) AS voyage_id, %s AS port_to,
            count(*) FILTER (rb_over) AS n, coalesce(sum(hours) FILTER (rb_over), 0) AS w
     FROM (%s) WHERE %s AND voyage_id IS NOT NULL GROUP BY vid, time",
    if ("port_to" %in% have) "any_value(port_to)" else "NULL",
    .rb_sql(chosen),
    usable
  )
  voyage <- temp(
    "SELECT vid, voyage_id, min(time) AS T1, max(time) AS T2, any_value(port_to) AS port_to FROM %s GROUP BY ALL",
    sea
  )
  rec <- if (!is.null(logbook)) .rb_record_logbook(con, logbook, gears, sea, voyage, NULL)
  unit <- if (what == "logged") {
    .rb_catch_logged(con, given, rec, sea, voyage, no_ping)
  } else {
    .rb_catch_landed(con, given, rec, landings, sea, voyage, abroad)
  }
  # a unit's catch over its pings by their hours, or evenly where they have none
  part <- temp(
    "SELECT u.*, CASE WHEN sum(s.w) OVER g > 0 THEN s.w / sum(s.w) OVER g ELSE s.n / sum(s.n) OVER g END AS part
     FROM %s u JOIN %s s USING (vid, time) WINDOW g AS (PARTITION BY u.id)",
    unit$ping,
    sea
  )
  out_sql <- function(sql) dplyr::tbl(con, dplyr::sql(sql))
  .rb_save(
    out_sql(sprintf(
      "SELECT a.vid, a.time, a.id AS %s, c.species, c.kg * a.part AS kg, a.basis FROM %s a JOIN %s c USING (id)
       WHERE a.part > 0",
      key,
      part,
      given
    )),
    save_to,
    paste0("ping_catch_", what),
    con,
    order = c("vid", "time", key, "species")
  )
  left <- temp(
    "SELECT c.id AS %s, c.species, c.kg, r.reason FROM %s c JOIN (%s) r USING (id)
     WHERE c.id NOT IN (SELECT id FROM %s)",
    key,
    given,
    unit$reason,
    part
  )
  .rb_save(dplyr::tbl(con, left), save_to, paste0("catch_unplaced_", what), con, order = c(key, "species"))
  .rb_catch_tell(con, given, left, what, key)
  kg <- temp(
    "SELECT a.vid, a.time, sum(a.part * c.kg) AS kg, min(a.basis) AS basis
     FROM %s a JOIN (SELECT id, sum(kg) AS kg FROM %s GROUP BY id) c USING (id) WHERE a.part > 0 GROUP BY ALL",
    part,
    given
  )
  # two pings of one time, which only an unflagged copy can be, share what that time has
  out <- dplyr::tbl(
    con,
    dplyr::sql(sprintf(
      "SELECT %s,
              CASE WHEN p.rb_ok THEN coalesce(k.kg * CASE WHEN s.w > 0 THEN coalesce(p.hours, 0) / s.w ELSE 1.0 / s.n END, 0) END
                AS %s,
              CASE WHEN k.kg IS NOT NULL THEN k.basis WHEN p.rb_ok THEN 'none' END AS %s
       FROM (SELECT *, coalesce(%s, FALSE) AS rb_ok, CASE WHEN rb_ok AND voyage_id IS NOT NULL AND rb_over THEN vid END AS rb_vid
             FROM (%s)) p
       LEFT JOIN %s s ON s.vid = p.rb_vid AND s.time = p.time
       LEFT JOIN %s k ON k.vid = p.rb_vid AND k.time = p.time",
      paste0("p.", DBI::dbQuoteIdentifier(con, colnames(p)), collapse = ", "),
      add[1],
      add[2],
      usable,
      .rb_sql(chosen),
      sea,
      kg
    ))
  )
  .rb_row_out(out, pings, con)
}

# The catch as it is read: a temporary table with `id`, `species` and `kg`, a row for each of the first two.
.rb_catch_table <- function(con, x, arg, key, call = rlang::caller_env()) {
  if (!(is.data.frame(x) || inherits(x, "tbl_lazy"))) {
    rlang::abort(sprintf("`%s` must be a data frame or a lazy DuckDB table.", arg), call = call)
  }
  .rb_need_cols(x, arg, c(key, "kg"), call = call)
  t <- .rb_temp_table(
    con,
    sprintf(
      "SELECT %s AS id, %s AS species, sum(CAST(kg AS DOUBLE)) AS kg, count(*) - count(kg) AS empty, bool_or(kg < 0) AS minus
       FROM (%s) GROUP BY ALL",
      key,
      if ("species" %in% colnames(x)) "species" else "CAST(NULL AS VARCHAR)",
      .rb_in_sql(x, con)
    )
  )
  n <- DBI::dbGetQuery(
    con,
    sprintf("SELECT coalesce(sum(empty), 0) AS empty, coalesce(bool_or(minus), FALSE) AS minus, count(*) - count(id) AS lost FROM %s", t)
  )
  if (n$lost > 0) {
    rlang::abort(sprintf("`%s` in `%s` must not be empty in any row.", key, arg), call = call)
  }
  if (n$minus) {
    rlang::abort(sprintf("`kg` in `%s` must be 0 or more.", arg), call = call)
  }
  if (n$empty > 0) {
    rlang::warn(sprintf("%s rows of `%s` have no `kg`, and are left out.", format(n$empty, big.mark = ","), arg), call = call)
  }
  .rb_temp_table(con, sprintf("SELECT id, species, kg FROM %s WHERE kg IS NOT NULL", t))
}

# The pings of each record's catch (`ping`: id, vid, time, basis) and, for every record with a catch, what to say if it has
# none (`reason`, as SQL).
.rb_catch_logged <- function(con, given, rec, sea, voyage, no_ping) {
  temp <- function(...) .rb_temp_table(con, sprintf(...))
  own <- temp(
    "SELECT m.record_id AS id, m.vid, m.time FROM %s m JOIN %s s USING (vid, time)
     WHERE s.n > 0 AND m.record_id IN (SELECT id FROM %s)",
    rec$match,
    sea,
    given
  )
  # the voyage of a record with no chosen ping: the one its stretch shares the most time with
  up <- temp(
    "SELECT w.record_id AS id, v.vid, v.voyage_id FROM %s w JOIN %s v ON v.vid = w.vid AND v.T1 <= w.T2 AND v.T2 >= w.T1
     WHERE w.record_id IN (SELECT id FROM %s) AND w.record_id NOT IN (SELECT id FROM %s)
     QUALIFY row_number() OVER (PARTITION BY w.record_id
       ORDER BY w.phase = 'set', epoch(least(w.T2, v.T2) - greatest(w.T1, v.T1)) DESC, v.voyage_id) = 1",
    rec$window,
    voyage,
    given,
    own
  )
  list(
    ping = temp(
      "SELECT id, vid, time, 'record' AS basis FROM %s
       UNION ALL
       SELECT u.id, s.vid, s.time, 'voyage' FROM %s u JOIN %s s USING (vid, voyage_id) WHERE s.n > 0 AND %s",
      own,
      up,
      sea,
      no_ping == "voyage"
    ),
    reason = sprintf(
      "SELECT c.id, CASE WHEN b.record_id IS NULL THEN 'no_record' WHEN b.vid IS NULL THEN 'no_vessel'
                         WHEN b.vid NOT IN (SELECT vid FROM %3$s) THEN 'no_track'
                         WHEN c.id NOT IN (SELECT record_id FROM %2$s) THEN 'no_time'
                         WHEN c.id IN (SELECT id FROM %4$s) THEN 'none_chosen' ELSE 'no_voyage' END AS reason
       FROM (SELECT DISTINCT id FROM %5$s) c LEFT JOIN %1$s b ON b.record_id = c.id",
      rec$table,
      rec$window,
      voyage,
      up,
      given
    )
  )
}

# The same for each landing's catch: the pings whose record names the landing, and the rest of its voyages' pings.
.rb_catch_landed <- function(con, given, rec, landings, sea, voyage, abroad) {
  temp <- function(...) .rb_temp_table(con, sprintf(...))
  if (is.null(landings) && !isTRUE(rec$names_landing)) {
    rlang::abort(
      "The `landed` catch needs the `landings`: no record of the `logbook` names one.",
      call = rlang::caller_env()
    )
  }
  link <- .rb_record_landings(con, landings, rec, voyage, abroad, NULL)$link
  named <- if (isTRUE(rec$names_landing)) {
    sprintf("SELECT vid, time, landing_id FROM %s WHERE landing_id IS NOT NULL AND phase <> 'set'", rec$ping)
  }
  list(
    ping = temp(
      "SELECT DISTINCT id, vid, time, 'landing' AS basis FROM (
         %s
         SELECT l.landing_id AS id, s.vid, s.time FROM %s l JOIN %s s USING (vid, voyage_id) WHERE s.n > 0 %s)
       WHERE id IN (SELECT id FROM %s)",
      if (is.null(named)) {
        ""
      } else {
        sprintf(
          "SELECT m.landing_id AS id, m.vid, m.time FROM (%s) m JOIN %s s USING (vid, time) WHERE s.n > 0 UNION ALL",
          named,
          sea
        )
      },
      link,
      sea,
      if (is.null(named)) "" else sprintf("AND (s.vid, s.time) NOT IN (SELECT (vid, time) FROM (%s))", named),
      given
    ),
    reason = sprintf(
      "SELECT c.id, CASE WHEN u.linked THEN 'none_chosen' WHEN u.why IS NOT NULL THEN u.why %s ELSE 'no_voyage' END AS reason
       FROM (SELECT DISTINCT id FROM %s) c
       LEFT JOIN (SELECT landing_id, bool_or(voyage_id IS NOT NULL) AS linked, any_value(basis) FILTER (voyage_id IS NULL) AS why
                  FROM %s GROUP BY 1) u ON u.landing_id = c.id %s",
      if (is.null(landings)) {
        ""
      } else {
        sprintf(
          "WHEN b.landing_id IS NULL THEN 'no_landing' WHEN b.vid IS NULL THEN 'no_vessel'
           WHEN b.vid NOT IN (SELECT vid FROM %s) THEN 'no_track'",
          voyage
        )
      },
      given,
      link,
      if (is.null(landings)) {
        ""
      } else {
        sprintf("LEFT JOIN (SELECT landing_id, vid FROM (%s)) b ON b.landing_id = c.id", .rb_in_sql(landings, con))
      }
    )
  )
}

# Say how much found no ping, and why.
.rb_catch_tell <- function(con, given, left, what, key) {
  d <- DBI::dbGetQuery(
    con,
    sprintf("SELECT reason, sum(kg) AS kg, count(DISTINCT %s) AS n FROM %s GROUP BY 1 HAVING sum(kg) > 0 ORDER BY 2 DESC", key, left)
  )
  if (nrow(d) == 0) {
    return(invisible())
  }
  all <- DBI::dbGetQuery(con, sprintf("SELECT sum(kg) AS kg FROM %s", given))$kg
  num <- function(x) format(round(x), big.mark = ",", trim = TRUE)
  rlang::inform(c(
    sprintf("%s of the %s kg %s found no ping (%.1f %%).", num(sum(d$kg)), num(all), what, 100 * sum(d$kg) / all),
    stats::setNames(sprintf("%s: %s kg.", .rb_catch_why[d$reason], num(d$kg)), rep("*", nrow(d)))
  ))
}
.rb_catch_why <- c(
  none_chosen = "`over` keeps none of the pings",
  no_voyage = "the vessel was on no voyage then",
  no_track = "the vessel is not in the pings",
  no_vessel = "the vessel is not known",
  no_time = "the record has no date",
  no_record = "the record is not in the logbook",
  no_landing = "the landing is not in the landings",
  late = "every voyage ended too long before the landing",
  only_set = "the voyage only set its gear"
)
