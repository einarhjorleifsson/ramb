# row_gear.R — the gear row of the flow diagram: with which gear?

#' With which gear?
#'
#' A row of the fishing-activity flow. Every ping at sea gets a gear, from the first of these that has one. `gear_basis`
#' says which it was:
#'
#' * `"given"`: a `gear` the pings came with;
#' * `"record"`: the logbook record the ping belongs to;
#' * `"voyage"`: the other records of its voyage, the gear on most of them;
#' * `"landing"`: the landings the voyage went to, the gear with most of the weight (`kg`), or on most landings where no
#'   weight is given. Only for a voyage with no record;
#' * `"ambiguous"`: no gear. The records of the voyage are of different kinds, such as a trawl and a longline, and the ping
#'   is in none of them;
#' * `"none"`: no gear. Nothing says, or the ping is in port.
#'
#' Two gears of one kind, such as two trawls, are not ambiguous: [rb_activity()] reads them alike, and the one on most
#' records is named. A tie goes to the gear with more pings in its records, then to the first by name.
#'
#' **One set of codes.** The gears of the pings, the logbook and the landings are compared as they are written, so they must
#' be in the same codes.
#'
#' @param pings The pings from [rb_record()]: a data frame or a lazy DuckDB table with `vid`, `time`, `voyage_id`, and
#'   `record_id` and `n_records` for the logbook, `landing_id` and `n_landings` for the landings. If they have a column
#'   `gear`, its answers are kept and only the empty ones filled. Flagged pings are left out, and get no basis.
#' @param logbook The logbook, as [rb_record()] was given it: `record_id`, `vid`, `date` and `gear`.
#' @param landings The landings, as [rb_record()] was given them, with their gear: `landing_id`, `vid`, `date` and `gear`,
#'   and `kg` where you have it, the weight of the whole landing. A landing from more than one gear has the one with most of
#'   its weight.
#' @param gears Which kind of gear each of your gears is, as in [rb_activity()]. `NULL`, the default, where `gear` holds
#'   the words of [rb_activity()], or ICES gear or metier codes. A gear of unknown kind is a kind of its own.
#' @param save_to A folder. The table behind the row is written there as `voyage_gear.parquet`: a row for each voyage, with
#'   its `gear` and `gear_basis`, how many records and landings it has a gear from (`n_records`, `n_landings`), and how
#'   many different gears its records have (`n_gears`). The default writes nothing.
#'
#' @return `pings`, the same rows in the same order, with `gear` and `gear_basis`.
#' @family rows of the flow
#' @seealso [rb_record()], the row before, and [rb_activity()], the row after.
#' @export
#' @examples
#' # what rb_record() has made of two voyages: a tow on the first, nothing logged on the second, which was landed
#' pings <- data.frame(
#'   vid = 1, time = as.POSIXct("2024-06-01", tz = "UTC") + 3600 * 0:5, voyage_id = c(1, 1, 1, 2, 2, 2),
#'   record_id = c(NA, 11, NA, NA, NA, NA), n_records = c(0, 1, 0, 0, 0, 0),
#'   landing_id = c(501, 501, 501, 502, 502, 502), n_landings = 1
#' )
#' day <- as.Date("2024-06-01")
#' logbook <- data.frame(record_id = 11, vid = 1, date = day, gear = "OTB")
#' landings <- data.frame(landing_id = c(501, 502), vid = 1, date = day, gear = c("OTB", "GNS"))
#' rb_gear(pings, logbook, landings)
rb_gear <- function(
  pings,
  logbook = NULL,
  landings = NULL,
  gears = NULL,
  save_to = NULL
) {
  proto <- .rb_check_input(pings, "rb_gear", types = c(time = "time"))
  have <- names(proto)
  if (is.null(logbook) && is.null(landings)) {
    rlang::abort("Give the `logbook`, the `landings`, or both.")
  }
  if ("gear_basis" %in% have) {
    rlang::abort(c(
      "`pings` already has `gear_basis`.",
      i = "rb_gear() has probably been run on it already; drop `gear` and `gear_basis` to run it again."
    ))
  }
  need <- c(
    if (!is.null(logbook)) c("record_id", "n_records"),
    if (!is.null(landings)) c("landing_id", "n_landings")
  )
  if (!all(need %in% have)) {
    rlang::abort(c(
      sprintf(
        "`pings` must have %s.",
        paste0("`", setdiff(need, have), "`", collapse = " and ")
      ),
      i = "They are added by `rb_record()`, given the same tables."
    ))
  }
  .rb_save_dir(save_to)
  con <- .rb_con_for(pings, logbook, landings, gears)
  .rb_scope()
  p <- .rb_row_in(pings, con)
  usable <- .rb_usable_sql(have)
  table <- function(x, arg, key, helps = character(0)) {
    if (is.null(x)) {
      return(NULL)
    }
    .rb_record_table(
      con,
      x,
      arg,
      key,
      c(key, "vid", "date", "gear"),
      helps,
      call = rlang::caller_env()
    )
  }
  b <- table(logbook, "logbook", "record_id")
  l <- table(landings, "landings", "landing_id", c(kg = "DOUBLE"))
  .rb_gear_codes(con, c(logbook = b, landings = l), proto)
  or_null <- function(x) if (x %in% need) x else paste("NULL AS", x)
  sea <- .rb_temp_table(
    con,
    sprintf(
      "SELECT vid, voyage_id, time, %s FROM (%s) WHERE %s AND voyage_id IS NOT NULL",
      paste(
        vapply(
          c("record_id", "n_records", "landing_id", "n_landings"),
          or_null,
          ""
        ),
        collapse = ", "
      ),
      .rb_sql(p),
      usable
    )
  )
  voyage <- .rb_temp_table(
    con,
    sprintf(
      "SELECT vid, voyage_id, min(time) AS T1, max(time) AS T2, max(n_records) AS n_records, max(n_landings) AS n_landings
       FROM %s GROUP BY ALL",
      sea
    )
  )
  by_record <- if (!is.null(b)) .rb_gear_records(con, b, gears, sea, voyage)
  by_landing <- if (!is.null(l)) .rb_gear_landings(con, l, sea, voyage)
  # a voyage's gear: its records', and its landings' only where no record has one
  r <- !is.null(by_record)
  g <- !is.null(by_landing)
  v <- .rb_temp_table(
    con,
    sprintf(
      "SELECT v.vid, v.voyage_id, %s AS gear, %s AS gear_basis, %s AS n_records, %s AS n_landings, %s AS n_gears
       FROM %s v %s %s",
      if (r && g) {
        "CASE WHEN r.vid IS NULL THEN g.gear WHEN r.n_kinds = 1 THEN r.gear END"
      } else if (r) {
        "CASE WHEN r.n_kinds = 1 THEN r.gear END"
      } else {
        "g.gear"
      },
      sprintf(
        "CASE %s %s ELSE 'none' END",
        if (r) {
          "WHEN r.n_kinds = 1 THEN 'voyage' WHEN r.n_kinds > 1 THEN 'ambiguous'"
        } else {
          ""
        },
        if (g) "WHEN g.vid IS NOT NULL THEN 'landing'" else ""
      ),
      if (r) "coalesce(r.n_records, 0)" else "0",
      if (g) "coalesce(g.n_landings, 0)" else "0",
      if (r) "coalesce(r.n_gears, 0)" else "0",
      voyage,
      if (r) {
        sprintf("LEFT JOIN %s r USING (vid, voyage_id)", by_record)
      } else {
        ""
      },
      if (g) {
        sprintf("LEFT JOIN %s g USING (vid, voyage_id)", by_landing)
      } else {
        ""
      }
    )
  )
  .rb_save(
    dplyr::tbl(con, v),
    save_to,
    "voyage_gear",
    con,
    order = c("vid", "voyage_id")
  )
  given <- "gear" %in% have
  own <- if (given) "p.rb_ok AND p.gear IS NOT NULL" else "FALSE"
  rec <- if (r) "b.gear IS NOT NULL" else "FALSE"
  out <- dplyr::tbl(
    con,
    dplyr::sql(sprintf(
      "
SELECT %s, %s AS gear,
       CASE WHEN %s THEN 'given' WHEN %s THEN 'record' WHEN p.rb_ok THEN coalesce(v.gear_basis, 'none') END AS gear_basis
FROM (SELECT *, coalesce(%s, FALSE) AS rb_ok, CASE WHEN rb_ok AND voyage_id IS NOT NULL THEN vid END AS rb_vid %s
      FROM (%s)) p
LEFT JOIN %s v ON v.vid = p.rb_vid AND v.voyage_id = p.voyage_id %s",
      paste0(
        "p.",
        DBI::dbQuoteIdentifier(con, setdiff(colnames(p), "gear")),
        collapse = ", "
      ),
      # a flagged ping keeps what it came with
      sprintf(
        "coalesce(%s)",
        paste(
          c(
            if (given && !is.logical(proto$gear)) "p.gear",
            if (r) "b.gear",
            "v.gear",
            "NULL"
          ),
          collapse = ", "
        )
      ),
      own,
      rec,
      usable,
      if (r) {
        ", CASE WHEN rb_ok AND voyage_id IS NOT NULL THEN record_id END AS rb_rec"
      } else {
        ""
      },
      .rb_sql(p),
      v,
      if (r) sprintf("LEFT JOIN %s b ON b.record_id = p.rb_rec", b) else ""
    ))
  )
  .rb_row_out(out, pings, con)
}

# The gears of the three tables are laid beside each other: words in one and numbers in another are two sets of codes
.rb_gear_codes <- function(con, tables, proto, call = rlang::caller_env()) {
  words <- vapply(
    tables,
    function(t) {
      x <- DBI::dbGetQuery(
        con,
        sprintf("SELECT gear FROM %s WHERE gear IS NOT NULL LIMIT 1", t)
      )$gear
      if (length(x)) is.character(x) || is.factor(x) else NA
    },
    logical(1)
  )
  if ("gear" %in% names(proto) && !is.logical(proto$gear)) {
    words <- c(words, pings = is.character(proto$gear) || is.factor(proto$gear))
  }
  empty <- names(words)[is.na(words)]
  words <- words[!is.na(words)]
  if (length(unique(words)) > 1) {
    rlang::abort(
      c(
        "`gear` must be in the same codes everywhere.",
        x = sprintf(
          "It is words in `%s` and numbers in `%s`.",
          paste(names(words)[words], collapse = "` and `"),
          paste(names(words)[!words], collapse = "` and `")
        )
      ),
      call = call
    )
  }
  # a column with nothing in it has no type of its own: it takes that of the others
  type <- if (any(words)) {
    "VARCHAR"
  } else if (length(setdiff(names(words), "pings"))) {
    DBI::dbGetQuery(
      con,
      sprintf(
        "SELECT data_type FROM duckdb_columns() WHERE table_name = '%s' AND column_name = 'gear'",
        tables[[setdiff(names(words), "pings")[1]]]
      )
    )$data_type[1]
  } else if (length(words)) {
    "DOUBLE"
  } else {
    "VARCHAR"
  }
  for (t in tables[empty]) {
    DBI::dbExecute(
      con,
      sprintf("ALTER TABLE %s ALTER gear TYPE %s", t, type)
    )
  }
  invisible()
}

# The gear on most of a voyage's records. A ping that several records claim does not name them: they are then the vessel's
# records of those days that no ping names.
.rb_gear_records <- function(con, b, gears, sea, voyage) {
  kinds <- .rb_register(
    con,
    .rb_gear_kinds(
      dplyr::tbl(con, b),
      gears,
      call = rlang::caller_env(),
      then = NULL
    )
  )
  .rb_temp_table(
    con,
    sprintf(
      "
WITH a AS (SELECT vid, voyage_id, record_id, count(*) AS n FROM %1$s WHERE record_id IS NOT NULL GROUP BY ALL),
s AS (SELECT v.vid, v.voyage_id, b.record_id, 0 AS n FROM %2$s v
      JOIN (SELECT * FROM %3$s ANTI JOIN a USING (record_id)) b
        ON b.vid = v.vid AND b.date < date_trunc('day', v.T2) + INTERVAL 1 DAY AND b.date >= date_trunc('day', v.T1)
      WHERE v.n_records > 1),
g AS (SELECT u.vid, u.voyage_id, b.gear, coalesce(k.rb_kind, CAST(b.gear AS VARCHAR)) AS kind, count(*) AS n, sum(u.n) AS n_ping
      FROM (SELECT * FROM a UNION ALL SELECT * FROM s) u JOIN %3$s b ON b.record_id = u.record_id
      LEFT JOIN %4$s k ON k.gear = b.gear WHERE b.gear IS NOT NULL GROUP BY ALL)
SELECT vid, voyage_id, first(gear ORDER BY n DESC, n_ping DESC, gear) AS gear, count(DISTINCT kind) AS n_kinds,
       count(DISTINCT gear) AS n_gears, CAST(sum(n) AS INTEGER) AS n_records
FROM g GROUP BY vid, voyage_id",
      sea,
      voyage,
      b,
      kinds
    )
  )
}

# The gear of most of what a voyage landed. Where several landings share a voyage no ping names them: they are then the
# vessel's next ones after it, as many as the pings say.
.rb_gear_landings <- function(con, l, sea, voyage) {
  .rb_temp_table(
    con,
    sprintf(
      "
WITH a AS (SELECT DISTINCT vid, voyage_id, landing_id FROM %1$s WHERE landing_id IS NOT NULL),
s AS (SELECT v.vid, v.voyage_id, l.landing_id FROM %2$s v
      JOIN %3$s l ON l.vid = v.vid AND l.date >= date_trunc('day', v.T2) WHERE v.n_landings > 1
      QUALIFY row_number() OVER (PARTITION BY v.vid, v.voyage_id ORDER BY l.date, l.landing_id) <= v.n_landings),
g AS (SELECT u.vid, u.voyage_id, l.gear, count(*) AS n, sum(l.kg) AS kg
      FROM (SELECT * FROM a UNION SELECT * FROM s) u JOIN %3$s l ON l.landing_id = u.landing_id
      WHERE l.gear IS NOT NULL GROUP BY ALL)
SELECT vid, voyage_id, first(gear ORDER BY kg DESC NULLS LAST, n DESC, gear) AS gear, CAST(sum(n) AS INTEGER) AS n_landings
FROM g GROUP BY vid, voyage_id",
      sea,
      voyage,
      l
    )
  )
}
