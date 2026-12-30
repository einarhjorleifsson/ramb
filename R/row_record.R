# row_record.R — the record row of the flow diagram: which logbook record and which landing is the ping of?

#' Which logbook record, and which landing?
#'
#' A row of the fishing-activity flow. Every ping at sea gets the logbook record it belongs to, with what the vessel was
#' doing for that record, and the landing its voyage went to. Give the logbook, the landings, or both.
#'
#' **The record.** A record covers a stretch of time, and the vessel's pings in that stretch are its pings. `phase` says
#' which stretch, and `record_basis` where its two ends come from:
#'
#' * `"tow"`: a towed gear, from `t2` to `t3`. Where the logbook has only `t1` and `t4`, the phase is `"operation"`: the tow
#'   lies somewhere inside, and [rb_activity()] looks for it. A purse seine, and a gear of unknown kind, are always an
#'   `"operation"`, from the first time to the last;
#' * `"set"` and `"haul"`: longlines, nets and pots, from `t1` and from `t3` to `t4`. The soak between them is nobody's: the
#'   vessel may be at another record meanwhile;
#' * `"jig"`: from `t1` to `t4`;
#' * `"day"`: somewhere in this time, and no more is known. A record with a date alone takes its part of the voyage the
#'   vessel was on that day, the voyage's dates sharing it by the nearest; where there were several voyages that day, or
#'   none, the whole day. So does a record that covers more than one operation (`grain`), from its first time to its last.
#'   A `"day"` takes only pings that no other record takes.
#'
#' `record_basis` is `"recorded"` (both ends are the logbook's), `"derived"` (one end, and `duration_m`), `"synthesised"`
#' (an end is the usual length for that vessel and gear, or it is the whole day), `"reconstructed"` (from the voyage), `"capped"` (cut
#' where the vessel's next record begins, for it is busy with one at a time) or `"none"`. The usual length is the middle one of
#' the vessel's own records with the gear, where it has ten; else of every vessel's with the gear, where there are 50.
#'
#' **You say which times yours are.** `t1` and `t2` are the start and end of setting, `t3` and `t4` of hauling. A trawler
#' that logs two times may mean the tow (`t2`, `t3`) or the whole operation (`t1`, `t4`), and nothing here guesses which.
#'
#' **A record logged as a few minutes** has often had its start and end entered together, when the work was over. Give the one
#' time that is true and leave the other empty, and the window takes the usual length from there: for a tow mostly the start
#' (`t2`), for a line or a net the end of the hauling (`t4`). For a purse seine leave the end empty.
#'
#' **The landing.** `landing_basis` is `"record"` where a logbook record says which landing it went to, and `"track"` where
#' the landing is the vessel's next: it came from the voyages after the stop of the landing before, up to its own stop. A
#' landing's stop is a voyage's end in the landing's port on its day; else any stop that day; else the last one before. In
#' Iceland in 2017 and 2019 the rule alone found 96 % of the voyages that the logbook ties to a landing. It needs the time of
#' day in `date` for a vessel that lands and is out again on the same day: with the day alone it takes the later stop.
#'
#' A voyage that ended more than three days before the landing did not bring its catch: the vessel was more likely out
#' again on a voyage the track lacks. Where a catch may wait longer, such as one frozen on board, give the days in
#' `max_days`. A landing that a record names is never judged by the days.
#'
#' Longlines, nets and pots may be set on one voyage and hauled on another. The landing goes to the voyage that hauled them,
#' and a voyage on which the logbook has only the setting goes to no landing.
#'
#' **Where several claim a ping**, two date-only records on one day or two landings at one stop, the id is empty and
#' `n_records` or `n_landings` says how many. The files behind the row have them all.
#'
#' @param pings The pings from [rb_voyage()]: a data frame or a lazy DuckDB table with `vid`, `time` and `voyage_id`, and
#'   for the landings `port_to`. Flagged pings are left out, and get empty columns; pings in port belong to no record.
#' @param logbook The logbook, a row for each record: `record_id`, `vid`, `date` and `gear`; and where you have them `t1`
#'   to `t4`, `duration_m` (minutes), `landing_id`, and `grain`, what one record covers: `"operation"` (one tow or set, the
#'   default), `"operations"`, `"day"` or `"trip"`. The species caught are not wanted here.
#' @param landings The landings, a row for each: `landing_id`, `vid` and `date`, a day or a time, and where you have it
#'   `port_id`, and `max_days`, the days there can be from a voyage's end to this landing (3 where it is empty or missing;
#'   `Inf` for no limit). Landings of one vessel and day are taken in the order of `landing_id`. Leave out those with no
#'   catch.
#' @param gears Which kind of gear each of your gears is, as in [rb_activity()]; and, if you have it, `set_max_min`, the
#'   minutes a setting usually takes, for records with no end of the setting. The vessel's own middle setting with the gear
#'   comes before it, where the vessel has recorded ten.
#' @param abroad The `port_id` of ports whose landings are not in `landings`, such as those of other countries. A stop there
#'   ends what a later landing can have come from, for the catch may have been landed there. A landing with no `port_id`
#'   is looked for there first.
#' @param save_to A folder. The tables behind the row are written there: `record_window.parquet`, a row for each record and
#'   phase (`T1`, `T2`, `record_basis`, `n_pings`); `ping_record.parquet`, a row for each ping and record;
#'   `record_unplaced.parquet`, the records that got no ping, with the reason; and `landing_voyage.parquet`, a row for each
#'   landing and voyage, or for a landing with no voyage the reason. The default writes nothing.
#'
#' @return `pings`, the same rows in the same order, with `record_id`, `n_records`, `phase` and `record_basis` where there
#'   is a `logbook`, and `landing_id`, `n_landings` and `landing_basis` where there are `landings` or the logbook names them.
#' @family rows of the flow
#' @seealso [rb_voyage()], the row before.
#' @export
#' @examples
#' # what rb_voyage() has made of a day: a voyage of nine hours to port 7, a ping an hour
#' pings <- data.frame(
#'   vid = 1, time = as.POSIXct("2024-06-01 08:00", tz = "UTC") + 3600 * 0:8, lon = -20, lat = 64,
#'   voyage_id = 1, port_to = 7
#' )
#' logbook <- data.frame(
#'   record_id = c(11, 12), vid = 1, date = as.Date("2024-06-01"), gear = "OTB",
#'   t2 = as.POSIXct(c("2024-06-01 09:30", "2024-06-01 13:00"), tz = "UTC"),
#'   t3 = as.POSIXct(c("2024-06-01 12:00", "2024-06-01 15:30"), tz = "UTC")
#' )
#' landings <- data.frame(landing_id = 501, vid = 1, date = as.Date("2024-06-01"), port_id = 7)
#' rb_record(pings, logbook, landings)
rb_record <- function(
  pings,
  logbook = NULL,
  landings = NULL,
  gears = NULL,
  abroad = NULL,
  save_to = NULL
) {
  proto <- .rb_check_input(pings, "rb_record", types = c(time = "time"))
  have <- names(proto)
  if (is.null(logbook) && is.null(landings)) {
    rlang::abort("Give the `logbook`, the `landings`, or both.")
  }
  again <- intersect(
    c(
      if (!is.null(logbook)) {
        c("record_id", "n_records", "phase", "record_basis")
      },
      c("landing_id", "n_landings", "landing_basis")
    ),
    have
  )
  if (length(again)) {
    rlang::abort(c(
      sprintf(
        "`pings` already has %s.",
        paste0("`", again, "`", collapse = ", ")
      ),
      i = "rb_record() has probably been run on it already; drop those columns to run it again."
    ))
  }
  if (!is.null(landings) && !"port_to" %in% have) {
    rlang::abort(c(
      "`pings` must have a column `port_to` for the landings.",
      i = "It is added by `rb_port()`."
    ))
  }
  .rb_save_dir(save_to)
  con <- .rb_con_for(pings, logbook, landings, gears)
  .rb_scope()
  p <- .rb_row_in(pings, con)
  usable <- .rb_usable_sql(have)
  # the pings a record can have: at sea, one a vessel and time
  sea <- .rb_temp_table(
    con,
    sprintf(
      "SELECT vid, time, any_value(voyage_id) AS voyage_id, %s AS port_to FROM (%s)
       WHERE %s AND voyage_id IS NOT NULL GROUP BY vid, time",
      if ("port_to" %in% have) "any_value(port_to)" else "NULL",
      .rb_sql(p),
      usable
    )
  )
  voyage <- .rb_temp_table(
    con,
    sprintf(
      "SELECT vid, voyage_id, min(time) AS T1, max(time) AS T2, any_value(port_to) AS port_to FROM %s GROUP BY ALL",
      sea
    )
  )
  rec <- if (!is.null(logbook)) {
    .rb_record_logbook(con, logbook, gears, sea, voyage, save_to)
  }
  land <- if (!is.null(landings) || isTRUE(rec$names_landing)) {
    .rb_record_landings(con, landings, rec, voyage, abroad, save_to)
  }
  add <- c(
    if (!is.null(rec)) {
      "CASE WHEN r.n = 1 THEN r.record_id END AS record_id, CASE WHEN p.rb_ok THEN coalesce(r.n, 0) END AS n_records,
       CASE WHEN r.n = 1 THEN r.phase END AS phase,
       CASE WHEN r.n = 1 THEN r.basis WHEN p.rb_ok THEN 'none' END AS record_basis"
    },
    if (!is.null(land)) {
      # the landing its record names, else the voyage's
      own <- if (isTRUE(rec$names_landing)) {
        "CASE WHEN r.phase <> 'set' THEN r.landing_id END"
      } else {
        "NULL"
      }
      sprintf(
        "CASE WHEN %1$s IS NOT NULL THEN %1$s WHEN l.n = 1 THEN l.landing_id END AS landing_id,
         CASE WHEN %1$s IS NOT NULL THEN 1 WHEN p.rb_ok THEN coalesce(l.n, 0) END AS n_landings,
         CASE WHEN %1$s IS NOT NULL THEN 'record' WHEN p.rb_ok THEN coalesce(l.basis, 'none') END AS landing_basis",
        own
      )
    }
  )
  out <- dplyr::tbl(
    con,
    dplyr::sql(sprintf(
      "
SELECT %s, %s
FROM (SELECT *, coalesce(%s, FALSE) AS rb_ok, CASE WHEN rb_ok AND voyage_id IS NOT NULL THEN vid END AS rb_vid
      FROM (%s)) p %s %s",
      paste0("p.", DBI::dbQuoteIdentifier(con, colnames(p)), collapse = ", "),
      paste(add, collapse = ", "),
      usable,
      .rb_sql(p),
      if (is.null(rec)) {
        ""
      } else {
        sprintf(
          "LEFT JOIN %s r ON r.vid = p.rb_vid AND r.time = p.time",
          rec$ping
        )
      },
      if (is.null(land)) {
        ""
      } else {
        sprintf(
          "LEFT JOIN %s l ON l.vid = p.rb_vid AND l.voyage_id = p.voyage_id",
          land$voyage
        )
      }
    ))
  )
  .rb_row_out(out, pings, con)
}

# A table the user hands in beside the pings, as SQL: its columns `needs` checked, those in `helps` made NULL of the type
# given where they are missing, the rest left behind; one row for each `key`.
.rb_record_table <- function(
  con,
  x,
  arg,
  key,
  needs,
  helps,
  call = rlang::caller_env(2)
) {
  if (!(is.data.frame(x) || inherits(x, "tbl_lazy"))) {
    rlang::abort(
      sprintf("`%s` must be a data frame or a lazy DuckDB table.", arg),
      call = call
    )
  }
  miss <- setdiff(needs, colnames(x))
  if (length(miss)) {
    rlang::abort(
      sprintf(
        "`%s` must have %s.",
        arg,
        paste0("`", miss, "`", collapse = " and ")
      ),
      call = call
    )
  }
  helps <- helps[!names(helps) %in% needs]
  got <- intersect(names(helps), colnames(x))
  lacks <- setdiff(names(helps), got)
  x <- dplyr::select(dplyr::ungroup(x), dplyr::all_of(c(needs, got)))
  proto <- dplyr::collect(utils::head(x, 0))
  when <- intersect(c("date", "t1", "t2", "t3", "t4"), names(proto))
  bad <- when[
    !vapply(proto[when], inherits, logical(1), c("POSIXct", "Date"))
  ]
  # a column with nothing in it has no type of its own
  bad <- bad[vapply(
    bad,
    function(b) {
      nrow(dplyr::collect(utils::head(
        dplyr::filter(x, !is.na(.data[[b]])),
        1
      ))) >
        0
    },
    logical(1)
  )]
  if (length(bad)) {
    rlang::abort(
      sprintf(
        "`%s` in `%s` must be a date or a time.",
        paste(bad, collapse = "`, `"),
        arg
      ),
      call = call
    )
  }
  sql <- .rb_sql(.rb_as_lazy(x, con))
  # an id keeps the type it has; a column handed in with nothing in it has the wrong one
  cast <- setdiff(got, "landing_id")
  sql <- sprintf(
    "SELECT %s FROM (%s)",
    paste(
      c(
        setdiff(names(proto), cast),
        if (length(cast)) {
          sprintf("CAST(%1$s AS %2$s) AS %1$s", cast, helps[cast])
        },
        if (length(lacks)) {
          sprintf("CAST(NULL AS %s) AS %s", helps[lacks], lacks)
        }
      ),
      collapse = ", "
    ),
    sql
  )
  t <- .rb_temp_table(con, sql)
  n <- DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT count(*) AS n, count(%1$s) AS k, count(DISTINCT %1$s) AS d FROM %2$s",
      key,
      t
    )
  )
  if (n$k < n$n) {
    rlang::abort(
      sprintf("`%s` in `%s` must not be empty in any row.", key, arg),
      call = call
    )
  }
  if (n$d < n$n) {
    rlang::abort(
      c(
        sprintf("`%s` must have one row for each `%s`.", arg, key),
        x = sprintf("%d rows have %d of them.", n$n, n$d),
        i = "Leave the species out: a row for each species would count the same time several times."
      ),
      call = call
    )
  }
  t
}

.rb_record_class <- c(
  trawl = "towed",
  pelagic = "towed",
  dredge = "towed",
  seine = "towed",
  line = "static",
  nets = "static",
  pots = "static",
  jig = "jigged"
)

# The logbook's part: the stretch of each record, and the pings in it. Gives the names of two temporary tables, `window`
# (a row a record and phase) and `ping` (a row a ping); and for rb_catch() those of `match` (a row a ping and record that
# claims it) and `table` (the logbook as it is read); and whether any record names its landing.
.rb_record_logbook <- function(con, logbook, gears, sea, voyage, save_to) {
  call <- rlang::caller_env()
  b <- .rb_record_table(
    con,
    logbook,
    "logbook",
    "record_id",
    c("record_id", "vid", "date", "gear"),
    c(
      t1 = "TIMESTAMP",
      t2 = "TIMESTAMP",
      t3 = "TIMESTAMP",
      t4 = "TIMESTAMP",
      duration_m = "DOUBLE",
      landing_id = "INTEGER",
      grain = "VARCHAR"
    )
  )
  grains <- c("operation", "operations", "day", "trip")
  odd <- setdiff(
    DBI::dbGetQuery(
      con,
      sprintf("SELECT DISTINCT grain FROM %s WHERE grain IS NOT NULL", b)
    )$grain,
    grains
  )
  if (length(odd)) {
    rlang::abort(
      c(
        sprintf(
          "`grain` must be one of %s.",
          paste0("\"", grains, "\"", collapse = ", ")
        ),
        x = sprintf("It has %s.", paste0("\"", odd, "\"", collapse = ", "))
      ),
      call = call
    )
  }
  kinds <- .rb_gear_kinds(
    dplyr::tbl(con, b),
    gears,
    call = call,
    then = "Their records are placed by the first and the last of their times."
  )
  kinds$rb_class <- unname(.rb_record_class[kinds$rb_kind])
  kinds$usual_set <- if ("set_max_min" %in% colnames(gears)) {
    u <- dplyr::collect(dplyr::distinct(dplyr::select(
      dplyr::ungroup(gears),
      "gear",
      "set_max_min"
    )))
    as.numeric(u$set_max_min[match(kinds$gear, u$gear)])
  } else {
    rep(NA_real_, nrow(kinds))
  }
  kinds <- .rb_register(con, kinds)
  # What rb_create_record_windows() is given. A stretch from the first time to the last, whatever happened inside it, goes
  # in as a jig's, and is named after. A record of more than one operation takes no part in one-at-a-time, and nor does a
  # record with a date alone: both are "day", below.
  prep <- .rb_temp_table(
    con,
    sprintf(
      "
WITH s0 AS (SELECT vid, gear, epoch(t2 - t1) / 60.0 AS m FROM %1$s WHERE t2 > t1),
-- the usual tow and jigging: what a record with one end and no duration lasted, as rb_create_record_windows() has it for a haul
u0 AS (SELECT * FROM (
        SELECT b.vid, b.gear, epoch(CASE k.rb_class WHEN 'towed' THEN b.t3 - b.t2 WHEN 'jigged' THEN b.t4 - b.t1 END) / 60.0 AS m
        FROM %1$s b JOIN %2$s k ON k.gear = b.gear WHERE coalesce(b.grain, 'operation') = 'operation')
      WHERE m > 0),
-- the vessel's own with the gear, where it has enough of them; else every vessel's with the gear
s AS (SELECT gear, median(m) AS m FROM s0 GROUP BY gear HAVING count(*) >= 50),
u AS (SELECT gear, median(m) AS m FROM u0 GROUP BY gear HAVING count(*) >= 50),
s1 AS (SELECT vid, gear, median(m) AS m FROM s0 GROUP BY vid, gear HAVING count(*) >= %4$d),
u1 AS (SELECT vid, gear, median(m) AS m FROM u0 GROUP BY vid, gear HAVING count(*) >= %4$d),
x AS (SELECT b.* REPLACE (coalesce(b.grain, 'operation') AS grain), k.rb_class AS class,
             coalesce(CASE WHEN b.t2 > b.t1 THEN epoch(b.t2 - b.t1) / 60.0 END, s1.m, k.usual_set, s.m) AS set_max_min,
             CASE WHEN b.duration_m > 0 THEN b.duration_m END AS stated_m, coalesce(u1.m, u.m) AS usual_m,
             least(b.t1, b.t2, b.t3, b.t4) AS t_min, greatest(b.t1, b.t2, b.t3, b.t4) AS t_max
      FROM %1$s b LEFT JOIN %2$s k ON k.gear = b.gear LEFT JOIN s ON s.gear = b.gear
           LEFT JOIN u ON u.gear = b.gear LEFT JOIN s1 ON s1.vid = b.vid AND s1.gear = b.gear
           LEFT JOIN u1 ON u1.vid = b.vid AND u1.gear = b.gear),
y AS (SELECT *, grain = 'operation' AND (class IS NULL OR (class = 'towed' AND t2 IS NULL AND t3 IS NULL)) AS whole FROM x),
-- the voyage of a date: the only one the vessel was on that day
v AS (SELECT y.record_id, any_value(v.voyage_id) AS voyage_id, any_value(v.T1) AS v1, any_value(v.T2) AS v2
      FROM y JOIN %3$s v ON v.vid = y.vid AND v.T1 < date_trunc('day', y.date) + INTERVAL 1 DAY
                         AND v.T2 >= date_trunc('day', y.date)
      GROUP BY y.record_id HAVING count(*) = 1)
SELECT y.record_id, y.vid, y.gear, y.date, y.landing_id, y.grain, y.whole, y.t_min, y.t_max,
       CASE WHEN y.whole THEN 'jigged' WHEN y.grain = 'operation' THEN y.class ELSE 'none' END AS gear_class,
       y.set_max_min, (y.t2 > y.t1) AS set_known,
       CASE WHEN y.whole THEN y.t_min ELSE y.t1 END AS t1,
       CASE WHEN y.class = 'towed' AND y.t2 IS NULL
            THEN y.t3 - to_seconds(CAST(60 * coalesce(y.stated_m, y.usual_m) AS BIGINT)) ELSE y.t2 END AS t2, y.t3,
       CASE WHEN y.whole THEN CASE WHEN y.t_max > y.t_min THEN y.t_max END ELSE y.t4 END AS t4,
       CASE WHEN y.class IS NULL OR y.class = 'static' OR y.whole THEN y.stated_m ELSE coalesce(y.stated_m, y.usual_m) END AS duration_m,
       y.stated_m IS NULL AS usual, coalesce(y.class = 'towed' AND y.t2 IS NULL AND NOT y.whole, FALSE) AS from_end, v.voyage_id, v.v1, v.v2
FROM y LEFT JOIN v ON v.record_id = y.record_id",
      b,
      kinds,
      voyage,
      as.integer(.rb_own_records)
    )
  )
  w <- .rb_adopt(
    con,
    rb_create_record_windows(
      dplyr::filter(dplyr::tbl(con, prep), !is.na(.data$vid)),
      key = "record_id",
      trip = "voyage_id",
      trip_start = "v1",
      trip_end = "v2"
    )
  )
  window <- .rb_temp_table(
    con,
    sprintf(
      "
SELECT record_id, vid, gear, landing_id, CASE WHEN whole AND phase = 'jig' THEN 'operation' ELSE phase END AS phase,
       CASE WHEN span THEN t_min WHEN trip THEN v1 ELSE w_start END AS T1,
       CASE WHEN span THEN t_max WHEN trip THEN v2 + INTERVAL 1 MICROSECOND ELSE w_end END AS T2,
       CASE WHEN span OR (phase = 'set' AND set_known AND win_closed_by = 'max') THEN 'recorded'
            WHEN trip THEN 'reconstructed'
            WHEN phase IN ('tow', 'jig') AND win_basis IN ('derived', 'recorded') AND (from_end OR win_basis = 'derived')
              THEN CASE WHEN usual THEN 'synthesised' ELSE 'derived' END
            ELSE win_basis END AS basis
FROM (SELECT *, phase = 'day' AND grain <> 'operation' AND coalesce(t_max > t_min, FALSE) AS span,
             phase = 'day' AND grain = 'trip' AND NOT coalesce(t_max > t_min, FALSE) AND voyage_id IS NOT NULL AS trip
      FROM (%s))",
      .rb_sql(w)
    )
  )
  # a ping in two phases of one record is hauling before it is setting; a "day" takes what no other record does
  match <- .rb_temp_table(
    con,
    sprintf(
      "
WITH m AS (SELECT s.vid, s.time, w.record_id, w.landing_id, w.phase, w.basis, w.phase = 'day' AS day
           FROM %1$s s JOIN %2$s w ON w.vid = s.vid AND s.time >= w.T1 AND s.time < w.T2),
d AS (SELECT DISTINCT ON (vid, time, record_id) * FROM m ORDER BY vid, time, record_id, phase = 'set')
SELECT * EXCLUDE (day) FROM d QUALIFY NOT (day AND bool_or(NOT day) OVER (PARTITION BY vid, time))",
      sea,
      window
    )
  )
  ping <- .rb_temp_table(
    con,
    sprintf(
      "SELECT vid, time, count(*) AS n, any_value(record_id) AS record_id, any_value(phase) AS phase,
              any_value(basis) AS basis, CASE WHEN count(*) = 1 THEN any_value(landing_id) END AS landing_id
       FROM %s GROUP BY vid, time",
      match
    )
  )
  if (!is.null(save_to)) {
    save <- function(name, sql, order) {
      .rb_save(dplyr::tbl(con, dplyr::sql(sql)), save_to, name, con, order)
    }
    save(
      "record_window",
      sprintf(
        "SELECT w.record_id, w.vid, w.gear, w.phase, w.T1, w.T2, w.basis AS record_basis, coalesce(m.n, 0) AS n_pings
         FROM %s w LEFT JOIN (SELECT record_id, phase, count(*) AS n FROM %s GROUP BY ALL) m
           ON m.record_id = w.record_id AND m.phase = w.phase",
        window,
        match
      ),
      c("vid", "T1", "record_id")
    )
    save(
      "ping_record",
      sprintf(
        "SELECT vid, time, record_id, phase, basis AS record_basis FROM %s",
        match
      ),
      c("vid", "time", "record_id")
    )
    save(
      "record_unplaced",
      sprintf(
        "
WITH t AS (SELECT vid, min(T1) AS a, max(T2) AS b FROM %3$s GROUP BY vid),
w AS (SELECT record_id, min(T1) AS a, max(T2) AS b, bool_or(T2 > T1) AS some FROM %2$s GROUP BY record_id)
SELECT b.record_id, b.vid, b.date, b.gear,
       CASE WHEN b.vid IS NULL THEN 'no_vessel' WHEN t.vid IS NULL THEN 'no_track' WHEN w.a IS NULL THEN 'no_time'
            WHEN NOT w.some THEN 'overlap' WHEN w.b < t.a OR w.a > t.b THEN 'outside_track'
            WHEN EXISTS (SELECT 1 FROM %5$s s WHERE s.vid = b.vid AND s.time >= w.a AND s.time < w.b) THEN 'taken'
            WHEN EXISTS (SELECT 1 FROM %3$s v WHERE v.vid = b.vid AND v.T1 < w.b AND v.T2 >= w.a) THEN 'no_ping'
            ELSE 'in_port' END AS reason
FROM (SELECT * FROM %1$s ANTI JOIN (SELECT DISTINCT record_id FROM %4$s) USING (record_id)) b
LEFT JOIN t ON t.vid = b.vid LEFT JOIN w ON w.record_id = b.record_id",
        b,
        window,
        voyage,
        match,
        sea
      ),
      c("vid", "date", "record_id")
    )
  }
  list(
    window = window,
    ping = ping,
    match = match,
    table = b,
    names_landing = DBI::dbGetQuery(
      con,
      sprintf("SELECT count(landing_id) > 0 AS x FROM %s", b)
    )$x
  )
}

# Days from a voyage's end to its landing, at most, where the user gives none. Of the landings a logged haul goes to in
# Iceland, 99.9 % of the fresh come within three days; by the rule alone the late ones were hundreds of times as many
# (fishycode decision 470).
.rb_landing_days <- 3

# The landings' part: the voyages each came from. Gives the name of a temporary table `voyage` with a row a voyage: how many
# landings it went to, and which where it is one; and for rb_catch() that of `link`, a row a landing and voyage, or a
# landing and in `basis` why it has none.
.rb_record_landings <- function(con, landings, rec, voyage, abroad, save_to) {
  stops <- .rb_temp_table(
    con,
    sprintf(
      "SELECT *, row_number() OVER (PARTITION BY vid ORDER BY T1, voyage_id) AS k FROM %s",
      voyage
    )
  )
  # the voyage a record lies in: the one its stretch shares the most time with, the setting left out
  logged <- if (isTRUE(rec$names_landing)) {
    .rb_temp_table(
      con,
      sprintf(
        "
SELECT DISTINCT landing_id, vid, voyage_id FROM (
  SELECT w.record_id, w.landing_id, v.vid, v.voyage_id,
         row_number() OVER (PARTITION BY w.record_id ORDER BY epoch(least(w.T2, v.T2) - greatest(w.T1, v.T1)) DESC, v.voyage_id) AS i
  FROM %s w JOIN %s v ON v.vid = w.vid AND v.T1 < w.T2 AND v.T2 >= w.T1 WHERE w.T2 > w.T1 AND w.phase <> 'set')
WHERE i = 1 AND landing_id IS NOT NULL",
        rec$window,
        stops
      )
    )
  }
  # every voyage with a record that names a landing is the logbook's to give
  if (is.null(landings)) {
    link <- .rb_temp_table(
      con,
      sprintf(
        "SELECT landing_id, vid, voyage_id, 'record' AS basis FROM %s",
        logged
      )
    )
  } else {
    l <- .rb_record_table(
      con,
      landings,
      "landings",
      "landing_id",
      c("landing_id", "vid", "date"),
      c(
        port_id = DBI::dbGetQuery(
          con,
          sprintf(
            "SELECT data_type FROM duckdb_columns() WHERE table_name = '%s' AND column_name = 'port_to'",
            stops
          )
        )$data_type[1],
        max_days = "DOUBLE"
      )
    )
    if (
      DBI::dbGetQuery(
        con,
        sprintf("SELECT count(*) FILTER (max_days < 0) > 0 AS x FROM %s", l)
      )$x
    ) {
      rlang::abort(
        "`max_days` in `landings` must be 0 or more.",
        call = rlang::caller_env()
      )
    }
    span <- .rb_register(con, .rb_record_spans(con, l, stops, abroad))
    # the voyages that only set their gear landed none of its catch
    set_only <- if (is.null(rec)) {
      "SELECT NULL AS vid, NULL AS voyage_id WHERE FALSE"
    } else {
      sprintf(
        "SELECT v.vid, v.voyage_id FROM %s w JOIN %s v ON v.vid = w.vid AND v.T1 < w.T2 AND v.T2 >= w.T1
         WHERE w.T2 > w.T1 GROUP BY ALL HAVING bool_and(w.phase = 'set')",
        rec$window,
        stops
      )
    }
    none <- if (is.null(logged)) {
      "SELECT NULL AS landing_id, NULL AS vid, NULL AS voyage_id WHERE FALSE"
    } else {
      sprintf("SELECT landing_id, vid, voyage_id FROM %s", logged)
    }
    # `s` is what the rule alone gives, `r` what is left of it within the days allowed and without the voyages that only
    # set their gear. A landing whose every voyage is another's by the logbook (a catch landed in two places) shares them
    link <- .rb_temp_table(
      con,
      sprintf(
        "
WITH g AS (%1$s),
s AS (SELECT l.landing_id, v.vid, v.voyage_id, s.stop, s.first,
             date_diff('day', v.T2, l.date) <= coalesce(l.max_days, %5$s) AS in_time
      FROM %2$s s JOIN (SELECT *, row_number() OVER (ORDER BY landing_id) AS rb_l FROM %3$s) l ON l.rb_l = s.rb_l
      JOIN %4$s v ON v.vid = l.vid AND v.k > s.k0 AND v.k <= s.k1),
r AS (SELECT * FROM s ANTI JOIN (%6$s) USING (vid, voyage_id) WHERE in_time),
a AS (SELECT landing_id, vid, voyage_id, 'record' AS basis, FALSE AS shared FROM g
      UNION ALL
      SELECT landing_id, vid, voyage_id, 'track', FALSE FROM r ANTI JOIN g USING (vid, voyage_id)),
u AS (SELECT * FROM a UNION ALL
      SELECT landing_id, vid, voyage_id, 'track', TRUE FROM r ANTI JOIN a USING (landing_id))
SELECT landing_id, vid, voyage_id, u.basis, u.shared, s.stop, s.first
FROM (SELECT * FROM u UNION ALL
      SELECT landing_id, NULL, NULL, CASE WHEN bool_or(in_time) THEN 'only_set' ELSE 'late' END, NULL
      FROM s ANTI JOIN u USING (landing_id) GROUP BY landing_id) u
LEFT JOIN s USING (landing_id, vid, voyage_id)",
        none,
        span,
        l,
        stops,
        .rb_landing_days,
        set_only
      )
    )
    .rb_save(
      dplyr::tbl(
        con,
        dplyr::sql(sprintf(
          "
SELECT coalesce(l.landing_id, u.landing_id) AS landing_id, coalesce(l.vid, u.vid) AS vid, l.date, u.voyage_id,
       CASE WHEN u.voyage_id IS NULL THEN 'none' ELSE u.basis END AS landing_basis,
       CASE WHEN u.voyage_id IS NOT NULL THEN NULL WHEN u.basis IS NOT NULL THEN u.basis WHEN l.vid IS NULL THEN 'no_vessel'
            WHEN l.vid NOT IN (SELECT vid FROM %3$s) THEN 'no_track' ELSE 'no_voyage' END AS reason,
       u.shared, u.stop, u.first, date_diff('day', v.T2, l.date) AS days_after
FROM %1$s l FULL JOIN %2$s u ON u.landing_id = l.landing_id
LEFT JOIN %3$s v ON v.vid = u.vid AND v.voyage_id = u.voyage_id",
          l,
          link,
          stops
        ))
      ),
      save_to,
      "landing_voyage",
      con,
      order = c("vid", "date", "landing_id", "voyage_id")
    )
  }
  list(
    voyage = .rb_temp_table(
      con,
      sprintf(
        "SELECT vid, voyage_id, count(DISTINCT landing_id) AS n, any_value(landing_id) AS landing_id,
                CASE WHEN bool_or(basis = 'record') THEN 'record' ELSE 'track' END AS basis
         FROM %s WHERE voyage_id IS NOT NULL GROUP BY vid, voyage_id",
        link
      )
    ),
    link = link
  )
}

# The voyages (k0, k1] each landing came from, by the track alone: fishycode decision 467, with no country in it. `l` is
# the landings and `stops` the voyages, numbered `k` within a vessel. Of several stops that fit a landing, the last not yet
# taken, leaving one for each later landing of the same day and port; two landings at one stop share its voyages.
.rb_record_spans <- function(con, l, stops, abroad) {
  away <- if (length(abroad)) {
    sprintf(
      "s.port_to IN (SELECT port_id FROM %s) IS TRUE",
      .rb_register(con, data.frame(port_id = unique(abroad[!is.na(abroad)])))
    )
  } else {
    "FALSE"
  }
  L <- DBI::dbGetQuery(
    con,
    sprintf(
      "
SELECT rb_l, dense_rank() OVER (ORDER BY vid) AS g, epoch(date_trunc('day', date)) / 86400 AS d,
       CASE WHEN date > date_trunc('day', date) THEN epoch(date) END AS last, dense_rank() OVER (ORDER BY port_id) AS p,
       port_id IS NULL AS no_port,
       count(*) OVER (PARTITION BY vid, date_trunc('day', date), port_id) -
         row_number() OVER (PARTITION BY vid, date_trunc('day', date), port_id ORDER BY date, landing_id) AS later
FROM (SELECT *, row_number() OVER (ORDER BY landing_id) AS rb_l FROM %1$s) l
WHERE vid IN (SELECT vid FROM %2$s) AND date IS NOT NULL ORDER BY vid, date_trunc('day', date), date, landing_id",
      l,
      stops
    )
  )
  # the ports numbered as the landings' are
  S <- DBI::dbGetQuery(
    con,
    sprintf(
      "
SELECT dense_rank() OVER (ORDER BY s.vid) AS g, epoch(s.T1) AS t1, epoch(s.T2) AS t2, p.p,
       %3$s AS away
FROM (SELECT * FROM %2$s WHERE vid IN (SELECT vid FROM %1$s WHERE date IS NOT NULL)) s
LEFT JOIN (SELECT DISTINCT port_id, dense_rank() OVER (ORDER BY port_id) AS p FROM %1$s) p ON p.port_id = s.port_to
ORDER BY s.vid, s.k",
      l,
      stops,
      away
    )
  )
  L$p[L$no_port] <- NA
  sl <- split(seq_len(nrow(L)), L$g)
  ss <- split(seq_len(nrow(S)), S$g)
  out <- lapply(names(sl), function(g) {
    a <- L[sl[[g]], ]
    b <- S[ss[[g]], ]
    n <- nrow(a)
    p <- b$p
    away <- b$away
    in_day <- floor(b$t2 / 86400)
    # the last stop begun by the landing's day, and the first not yet left before it
    hi <- findInterval(a$d, in_day)
    lo <- findInterval(a$d - 1, floor(b$t1[-1] / 86400)) + 1
    k0 <- k1 <- rep(NA_integer_, n)
    stop <- rep(NA_character_, n)
    first <- rep(FALSE, n)
    prev <- 0L
    prev0 <- NA_integer_
    for (i in seq_len(n)) {
      if (hi[i] == 0) {
        next
      }
      on <- if (lo[i] <= hi[i]) lo[i]:hi[i] else integer()
      h <- if (is.na(a$p[i])) on[away[on]] else on[p[on] %in% a$p[i]]
      if (length(h)) {
        stop[i] <- if (is.na(a$p[i])) "abroad" else "port"
      } else if (length(on)) {
        h <- on
        stop[i] <- "other_port"
      } else {
        h <- hi[i]
        stop[i] <- "before"
      }
      # a stop that began after the time of the landing is not it
      if (length(h) > 1 && !is.na(a$last[i])) {
        early <- h[b$t2[h] <= a$last[i]]
        h <- if (length(early)) early else h[1]
      }
      h <- h[h >= prev]
      if (!length(h)) {
        h <- prev
      }
      new <- h[h > prev]
      pick <- if (length(new)) {
        new[max(1, length(new) - a$later[i])]
      } else {
        prev
      }
      if (prev == 0) {
        first[i] <- TRUE
        prev0 <- pick - 1
      } else if (pick != prev) {
        prev0 <- prev
      }
      k0[i] <- prev0
      k1[i] <- prev <- pick
    }
    z <- which(away)
    if (length(z)) {
      w <- c(0, z)[findInterval(k1 - 1, z) + 1]
      k0 <- pmax(k0, w)
    }
    data.frame(rb_l = a$rb_l, k0 = k0, k1 = k1, stop = stop, first = first)
  })
  out <- if (length(out)) {
    dplyr::bind_rows(out)
  } else {
    data.frame(
      rb_l = numeric(0),
      k0 = integer(0),
      k1 = integer(0),
      stop = character(0),
      first = logical(0)
    )
  }
  out[!is.na(out$k1), ]
}
