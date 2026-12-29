# row_vessel.R — the vessel row of the flow diagram: whose device sent the ping?
#
# The match is rb_create_vessel_key(), with its two witnesses. What this file adds is the order in which feeds that
# check each other are asked, and what the landings may say. Both were chosen on Iceland's fleet, 2007 to 2026
# (fishycode plan 099, "Vessel, tested 2026-12-29"): the order up and back again gives, for two feeds, the three rounds
# of fishycode's own key.

#' Whose device sent the ping?
#'
#' A row of the fishing-activity flow, and the first. A source knows a vessel by a number of its own: an MMSI, a
#' transponder's or a logger's number. `rb_vessel()` says which vessel that is, on each day, and puts it in `vid`.
#'
#' A **label** says it: a row in a register, a number written on the device. Two witnesses check the label, by counting
#' the days on which they agree with it and the days on which they do not:
#'
#' * was the device **heard beside** another device of the same vessel, one of another feed?
#' * was the device in **port where the vessel landed**?
#'
#' `vid_basis` says how each answer was reached:
#'
#' * `"given"`: `vid` was filled in when the pings came. It is never changed, and it counts as a label for the device's
#'   other pings;
#' * `"label"`: the label, and a witness agrees;
#' * `"other_label"`: another vessel that a label of the device names, for the witnesses saw that one. So a label that
#'   came late, or was left behind when the device was moved, is put right;
#' * `"witness"`: no label holds, and the witnesses name the vessel, on ten days or more;
#' * `"unchecked"`: the label, and no witness could say;
#' * `"doubted"`: the label, though the witnesses speak against it. Look at these;
#' * `"none"`: nobody is named, and `vid` is empty.
#'
#' **What each witness may do.** Being heard beside a vessel's other device can set a label aside. The landings cannot: they
#' check a label, and name the vessel of a device that has none. A boat that lands nothing, such as a tug, comes in to a port
#' where somebody always lands, and would be taken for one of them. For the same reason, leave out devices that are not a
#' vessel's (a buoy, a shore station), and look at `"witness"` before you rely on it.
#'
#' **Which feed is asked first** matters, for each feed is checked by those asked before it. The feeds are asked from the first
#' to the last, and back again. The first are those you name in `priority`; then a feed whose vessels you have given; then
#' those that know a vessel by its MMSI, because an MMSI is registered to a vessel, while a number on a device may be the
#' device's own; then those with most of their pings labelled. Feeds that share numbers, such as two AIS providers, are
#' asked as one.
#'
#' # How well it does
#'
#' On Iceland's fleet, 580 million pings of 2007 to 2026 in two sources, it names the same vessel as the country's own key on
#' 99.99 % of the pings. In harder cases, the share of the pings that got the right vessel, another and none:
#'
#' | what it was given | right | another | none |
#' |:--|--:|--:|--:|
#' | two sources, the labels hidden on a fifth of the devices | 93 to 96 % | 1 to 5 % | 2 to 3 % |
#' | one year, two sources, labels in one of them alone and no landings: the other source | 93 % | 0.1 % | 7 % |
#' | one year, one source, the landings and no label | 63 to 73 % | 1 to 2 % | 26 to 34 % |
#'
#' The method is [rb_create_vessel_key()]'s, by month. Give it a whole year or more where you can: a witness needs days.
#'
#' @param pings A data frame or a lazy DuckDB table with `unit` (the device that sent the ping), `time`, `lon` and `lat`.
#'   Where several sources hear the vessels, `feed` names each ping's; two devices of different feeds must not have the
#'   same number. `vid`, if you have it for some of the pings or for all. With `vid` and no `unit` there is nothing to
#'   find, and only `vid_basis` is added.
#' @param labels What is known of the devices, or `NULL`: a data frame or lazy table with `unit` and `vid`, and `date`, the
#'   day it was stated. A row is one statement. It holds from that day until the next one about the device, and the first
#'   holds back to the beginning; one with no date holds from the beginning.
#' @param landings The landings, or `NULL`: `vid`, `date` and `port_id`. They need `ports`.
#' @param ports The ports' outlines, an sf object with `port_id`. Without `landings` they are still of use: vessels lying
#'   side by side in port are then not taken for one.
#' @param priority The feeds in the order you trust their labels, the best first: values of `feed`. Those you leave out
#'   follow. Not needed for one feed.
#' @param save_to A folder. The table behind the row is written there as `vessel_key.parquet`: a row for each device and
#'   time with one vessel, with `unit`, `vid`, the first and last day (`d1`, `d2`), `basis`, and the days on which the witness
#'   agreed and did not (`there`, `not_there`, `witness`: `"beside"` or `"landed"`). The default writes nothing.
#'
#' @return `pings`, the same rows in the same order, with `vid` filled in where it was empty, and `vid_basis` added.
#' @family rows of the flow
#' @seealso [rb_clock()], the next row.
#' @export
#' @examples
#' box <- function(x) sf::st_polygon(list(cbind(x + c(-1, 1, 1, -1, -1) / 50, 64 + c(-1, -1, 1, 1, -1) / 50)))
#' ports <- sf::st_sf(port_id = c("home", "away"), geometry = sf::st_sfc(box(-20), box(-19), crs = 4326))
#' # device 7 is home on every second day and at sea between; vessel 1 lands there on those days
#' pings <- data.frame(
#'   unit = 7, time = as.POSIXct("2024-01-01", tz = "UTC") + 43200 * 0:59,
#'   lon = rep(c(-20, -20.5, -20.8, -20.5), 15), lat = 64
#' )
#' landings <- data.frame(vid = 1, date = as.Date("2024-01-03") + 2 * 0:13, port_id = "home")
#' # with a label, which the landings agree with; and with none
#' unique(rb_vessel(pings, labels = data.frame(unit = 7, vid = 1), landings, ports)[c("vid", "vid_basis")])
#' unique(rb_vessel(pings, landings = landings, ports = ports)[c("vid", "vid_basis")])
rb_vessel <- function(pings, labels = NULL, landings = NULL, ports = NULL, priority = NULL, save_to = NULL) {
  proto <- .rb_check_input(
    pings,
    "rb_vessel",
    types = c(time = "time", lon = "numeric", lat = "numeric"),
    fresh = TRUE
  )
  have <- names(proto)
  if (!any(c("unit", "vid") %in% have)) {
    rlang::abort("`pings` must have a column `unit`, the device that sent each ping, or `vid`, its vessel.")
  }
  if (!is.null(labels)) {
    .rb_need_cols(labels, "labels", c("unit", "vid"))
  }
  if (!is.null(landings)) {
    .rb_need_cols(landings, "landings", c("vid", "date", "port_id"))
    if (is.null(ports)) {
      rlang::abort("`landings` need `ports`: was the device in the port where the vessel landed?")
    }
  }
  if (!is.null(ports) && !(inherits(ports, "sf") && "port_id" %in% names(ports))) {
    rlang::abort("`ports` must be an sf object of the ports' outlines, with a column `port_id`.")
  }
  .rb_save_dir(save_to)
  if (!"unit" %in% have) {
    if (!is.null(save_to)) {
      rlang::inform("The vessels are given and no device is named, so there is no `vessel_key` to write.")
    }
    return(dplyr::mutate(pings, vid_basis = dplyr::if_else(is.na(.data$vid), "none", "given")))
  }
  # a column with no value in it says nothing, whatever its type
  given <- "vid" %in% have && !is.logical(proto$vid)
  if (is.null(labels) && is.null(landings) && !given) {
    rlang::abort("Give `labels`, `landings` or both: nothing else says which vessel a device is.")
  }
  con <- .rb_con_for(pings, labels, landings)
  .rb_scope()
  p <- .rb_row_in(pings, con)
  key <- .rb_vessel_key(p, have, given, labels, landings, ports, priority, con)
  assign(key, con, envir = .rb_tmp)
  .rb_save(
    dplyr::tbl(con, dplyr::sql(sprintf("SELECT * EXCLUDE (device) FROM %s WHERE unit IS NOT NULL", key))),
    save_to,
    "vessel_key",
    con,
    order = c("unit", "d1")
  )
  key <- .rb_temp_table(
    con,
    sprintf("SELECT unit AS rb_unit, vid AS rb_vid, d1 AS rb_d1, basis AS rb_basis FROM %s WHERE unit IS NOT NULL", key)
  )
  own <- if (given) "p.vid" else "NULL"
  # a flagged ping, and one with no time, get no answer
  ok <- paste(c("p.time IS NOT NULL", if ("ping_flag" %in% have) "p.ping_flag IS NULL"), collapse = " AND ")
  cols <- paste0("p.", DBI::dbQuoteIdentifier(con, setdiff(colnames(p), "vid")))
  # `vid` stays in its place where it was one of the columns
  vid <- sprintf("coalesce(%s, CASE WHEN %s THEN k.rb_vid END) AS vid", own, ok)
  cols <- append(cols, vid, after = if ("vid" %in% colnames(p)) match("vid", colnames(p)) - 1 else length(cols))
  out <- dplyr::tbl(
    con,
    dplyr::sql(sprintf(
      "SELECT %s, CASE WHEN %s IS NOT NULL THEN 'given' WHEN %s THEN coalesce(k.rb_basis, 'none') END AS vid_basis
       FROM (%s) p ASOF LEFT JOIN %s k ON k.rb_unit = p.unit AND CAST(p.time AS DATE) >= k.rb_d1",
      paste(cols, collapse = ", "),
      own,
      ok,
      .rb_sql(p),
      key
    ))
  )
  .rb_row_out(out, pings, con)
}

# The key of the pings `p`, as a temporary table: its name. One row a device and time with one vessel; a vessel whose
# pings name no device is one of its own, with `unit` empty. Everything else made on the way is dropped here.
.rb_vessel_key <- function(p, have, given, labels, landings, ports, priority, con, call = rlang::caller_env()) {
  .rb_scope()
  ask <- function(...) DBI::dbGetQuery(con, sprintf(...))
  temp <- function(...) .rb_temp_table(con, sprintf(...))
  tb <- function(...) dplyr::tbl(con, dplyr::sql(sprintf(...)))
  feed <- if ("feed" %in% have) "coalesce(CAST(feed AS VARCHAR), '')" else "''"

  # The vessels and the devices may be numbers in one table and text in another: all are read as the pings' own
  type <- function(sql, col) ask("SELECT column_type FROM (DESCRIBE SELECT %s FROM (%s)) LIMIT 1", col, sql)[[1]]
  lab_sql <- if (!is.null(labels)) .rb_in_sql(labels, con)
  lan_sql <- if (!is.null(landings)) .rb_in_sql(landings, con)
  t_unit <- type(.rb_sql(p), "unit")
  t_vid <- type(if (given) .rb_sql(p) else if (!is.null(labels)) lab_sql else lan_sql, "vid")

  q <- sprintf(
    "SELECT unit, %s AS vid, %s AS feed, time, lon, lat, %s AS rb_ok FROM (%s)
     WHERE time IS NOT NULL",
    if (given) "vid" else sprintf("CAST(NULL AS %s)", t_vid),
    feed,
    .rb_usable_sql(setdiff(have, "vid")),
    .rb_sql(p)
  )
  # a device: a unit, or a given vessel whose pings name none
  dev <- temp(
    "SELECT CAST(row_number() OVER (ORDER BY unit, own) AS INTEGER) AS device, * FROM (
       SELECT unit, CASE WHEN unit IS NULL THEN vid END AS own, count(*) AS n, count(vid) AS n_given,
              min(CAST(time AS DATE)) AS a, max(CAST(time AS DATE)) AS b
       FROM (%s) WHERE unit IS NOT NULL OR vid IS NOT NULL GROUP BY ALL)",
    q
  )
  same <- "d.unit IS NOT DISTINCT FROM p.unit AND d.own IS NOT DISTINCT FROM CASE WHEN p.unit IS NULL THEN p.vid END"

  # What is said of each device: its labels, and the vessels given on its pings, from where they change
  said <- character(0)
  if (!is.null(labels)) {
    at <- if ("date" %in% colnames(labels)) "CAST(date AS TIMESTAMP)" else "CAST(NULL AS TIMESTAMP)"
    said <- sprintf(
      "SELECT d.device, l.vid, l.date FROM %s d JOIN (
         SELECT TRY_CAST(unit AS %s) AS unit, CAST(vid AS %s) AS vid, coalesce(%s, TIMESTAMP '1900-01-01') AS date
         FROM (%s)) l ON l.unit = d.unit WHERE l.vid IS NOT NULL",
      dev,
      t_unit,
      t_vid,
      at,
      lab_sql
    )
    if (ask("SELECT count(*) FROM (%s)", said)[[1]] == 0) {
      rlang::warn("No row of `labels` names a `unit` of `pings`, so they say nothing. Are the two written alike?", call = call)
    }
  }
  if (given) {
    said <- c(
      said,
      sprintf(
        "SELECT device, vid, CAST(time AS TIMESTAMP) AS date FROM (
           SELECT d.device, p.vid, p.time FROM (%s) p JOIN %s d ON %s WHERE p.vid IS NOT NULL)
         QUALIFY vid IS DISTINCT FROM lag(vid) OVER (PARTITION BY device ORDER BY time, vid)",
        q,
        dev,
        same
      )
    )
  }
  lab <- if (length(said)) {
    temp("%s", paste(said, collapse = " UNION ALL "))
  } else {
    temp("SELECT device, CAST(NULL AS %s) AS vid, CAST(NULL AS TIMESTAMP) AS date FROM %s WHERE false", t_vid, dev)
  }

  # The sources, in the order they are asked
  src <- .rb_vessel_sources(q, dev, lab, priority, con, call)
  n <- max(src$rank)
  s <- .rb_register(con, src)
  dev <- temp(
    "SELECT d.*, coalesce(m.rank, (SELECT rank FROM %2$s WHERE feed IS NULL)) AS src
     FROM %1$s d LEFT JOIN (
       SELECT p.unit, min(s.rank) AS rank FROM (SELECT DISTINCT unit, feed FROM (%3$s)) p JOIN %2$s s ON s.feed = p.feed
       WHERE p.unit IS NOT NULL GROUP BY 1) m ON m.unit = d.unit",
    dev,
    s,
    q
  )

  # The two witnesses, in days by month
  beside <- landed <- NULL
  if (n > 1 || !is.null(landings)) {
    e <- sprintf("SELECT d.device, d.src, p.time, p.lon, p.lat FROM (%s) p JOIN %s d ON %s WHERE p.rb_ok", q, dev, same)
    e <- if (is.null(ports)) {
      temp("SELECT *, CAST(NULL AS VARCHAR) AS port_id FROM (%s)", e)
    } else {
      .rb_extension(con, "spatial")
      temp("%s", .rb_ping_port_sql(tb("%s", e), ports, con))
    }
    if (!is.null(landings)) {
      landed <- temp(
        "%s",
        .rb_sql(.rb_adopt(
          con,
          rb_link_vessel_landings(
            tb("SELECT device, time, port_id FROM %s", e),
            tb("SELECT CAST(vid AS %s) AS vid, date, port_id FROM (%s)", t_vid, lan_sql),
            id_x = "device",
            id_y = "vid",
            pairs = tb("SELECT DISTINCT device, vid FROM %s", lab)
          )
        ))
      )
      # they check a label, and name the vessel of a device that has none
      landed <- sprintf(
        "SELECT * FROM %1$s WHERE (device, vid) IN (SELECT (device, vid) FROM %2$s)
           OR device NOT IN (SELECT device FROM %2$s)",
        landed,
        lab
      )
    }
    beside <- .rb_vessel_beside(e, lab, n, con)
  }

  # The feeds are asked from the first to the last and back, each checked by those that have an answer by then
  whole <- if (given) {
    # a device whose every ping has its vessel is not asked about
    temp(
      "SELECT d.device, p.vid, min(CAST(p.time AS DATE)) AS d1, max(CAST(p.time AS DATE)) AS d2, 'given' AS basis,
              CAST(NULL AS DOUBLE) AS there, CAST(NULL AS DOUBLE) AS not_there, CAST(NULL AS VARCHAR) AS witness
       FROM (%s) p JOIN %s d ON %s WHERE d.n_given = d.n GROUP BY ALL",
      q,
      dev,
      same
    )
  }
  keys <- rep(NA_character_, n)
  for (i in c(seq_len(n), rev(seq_len(n - 1)))) {
    mine <- sprintf("device IN (SELECT device FROM %s WHERE src = %d)", dev, i)
    told <- keys[-i][!is.na(keys[-i])]
    wit <- list(
      beside = if (length(told) && !is.null(beside)) {
        tb(
          "SELECT b.device, k.vid, b.period, b.there, b.not_there FROM (SELECT * FROM %s WHERE %s) b
           JOIN (%s) k ON k.device = b.other AND b.period BETWEEN date_trunc('month', k.d1) AND k.d2
           WHERE k.vid IS NOT NULL AND k.basis <> 'doubted'",
          beside,
          mine,
          paste("SELECT * FROM", told, collapse = " UNION ALL ")
        )
      },
      landed = if (!is.null(landed)) tb("SELECT * FROM (%s) WHERE %s", landed, mine)
    )
    k <- .rb_adopt(
      con,
      rb_create_vessel_key(
        tb("SELECT device, CAST(unnest([a, b]) AS TIMESTAMP) AS time FROM %s WHERE src = %d", dev, i),
        tb("SELECT * FROM %s WHERE %s", lab, mine),
        wit[!vapply(wit, is.null, NA)],
        id_x = "device",
        id_y = "vid",
        # the first of several is only checked: the others may know better
        min_days = if (n > 1 && all(is.na(keys))) Inf else 10
      )
    )
    keys[i] <- if (is.null(whole)) {
      temp("%s", .rb_sql(k))
    } else {
      temp(
        "SELECT * FROM (%1$s) WHERE device NOT IN (SELECT device FROM %2$s)
         UNION ALL SELECT * FROM %2$s WHERE %3$s",
        .rb_sql(k),
        whole,
        mine
      )
    }
  }
  .rb_temp_table(
    con,
    sprintf(
      "SELECT d.unit, k.* FROM (%s) k JOIN %s d USING (device)",
      paste("SELECT * FROM", keys, collapse = " UNION ALL "),
      dev
    ),
    keep = TRUE
  )
}

# The sources of the pings, a row for each `feed` with the `rank` in which its source is asked. Feeds that share a unit
# number their vessels alike, and are one source. Given vessels with no unit are a source with no feed (NA).
.rb_vessel_sources <- function(q, dev, lab, priority, con, call) {
  # the feeds, and the feeds that share a unit with each
  f <- DBI::dbGetQuery(
    con,
    sprintf(
      "WITH u AS (SELECT DISTINCT feed, unit FROM (%s) WHERE unit IS NOT NULL)
       SELECT DISTINCT a.feed, b.feed AS other FROM u a JOIN u b USING (unit) ORDER BY 1, 2",
      q
    )
  )
  feeds <- unique(f$feed)
  src <- seq_along(feeds)
  repeat {
    new <- vapply(feeds, function(x) min(src[feeds %in% f$other[f$feed == x]]), 1L)
    if (identical(unname(new), src)) {
      break
    }
    src <- unname(new)
  }
  if (!is.null(priority)) {
    if (!is.character(priority) || anyNA(priority) || anyDuplicated(priority)) {
      rlang::abort("`priority` must be the names of feeds, each once, the best labelled first.", call = call)
    }
    miss <- setdiff(priority, feeds)
    if (length(miss)) {
      rlang::abort(
        c(
          sprintf("`priority` names a feed that `pings` does not have: %s.", paste0("\"", miss, "\"", collapse = ", ")),
          i = sprintf("The feeds of `pings`: %s.", paste0("\"", feeds, "\"", collapse = ", "))
        ),
        call = call
      )
    }
  }
  # by source: are its vessels given, are its numbers MMSIs, how many of its pings have a label
  by <- DBI::dbGetQuery(
    con,
    sprintf(
      "WITH u AS (SELECT DISTINCT feed, unit FROM (%s) WHERE unit IS NOT NULL)
       SELECT u.feed, sum(d.n) AS n, sum(d.n_given) AS given, count(*) AS units,
              count(*) FILTER (WHERE regexp_matches(CAST(TRY_CAST(d.unit AS BIGINT) AS VARCHAR), '^[2-7][0-9]{8}$')) AS mmsi,
              coalesce(sum(d.n) FILTER (WHERE d.device IN (SELECT device FROM %s)), 0) AS labelled
       FROM u JOIN %s d ON d.unit = u.unit GROUP BY 1",
      q,
      lab,
      dev
    )
  )
  by <- by[match(feeds, by$feed), ]
  at <- function(v) as.numeric(tapply(v, src, sum))
  first <- as.numeric(tapply(match(feeds, priority), src, function(v) if (all(is.na(v))) Inf else min(v, na.rm = TRUE)))
  id <- sort(unique(src))
  rank <- order(
    first,
    at(by$given) < at(by$n),
    2 * at(by$mmsi) <= at(by$units),
    -at(by$labelled) / at(by$n),
    id
  )
  out <- data.frame(feed = feeds, rank = match(src, id[rank]))
  alone <- DBI::dbGetQuery(con, sprintf("SELECT count(*) FROM %s WHERE unit IS NULL", dev))[[1]] > 0
  if (alone) {
    # known vessels go before all but the feeds the user puts first
    k <- length(unique(out$rank[feeds %in% priority]))
    out$rank <- out$rank + (out$rank > k)
    out <- rbind(out, data.frame(feed = NA_character_, rank = k + 1L))
  }
  out$rank <- as.integer(out$rank)
  out
}

# Heard beside: the days on which a device and one of another source were together outside every port, and those on
# which they were not, by month, each pair both ways. A temporary table's name, NULL for one source.
.rb_vessel_beside <- function(e, lab, n, con) {
  if (n < 2) {
    return(NULL)
  }
  size <- DBI::dbGetQuery(con, sprintf("SELECT src, count(*) AS n FROM %s GROUP BY 1", e))
  size <- size$n[match(seq_len(n), size$src)]
  one <- utils::combn(n, 2, simplify = FALSE)
  days <- lapply(one, function(ij) {
    # the smaller is held against the larger
    ij <- ij[order(size[ij], na.last = FALSE)]
    at_sea <- function(i, as) {
      dplyr::tbl(
        con,
        dplyr::sql(sprintf(
          "SELECT device AS %s, time, lon, lat FROM %s WHERE src = %d AND port_id IS NULL",
          as,
          e,
          i
        ))
      )
    }
    .rb_temp_table(
      con,
      .rb_sql(.rb_adopt(
        con,
        rb_link_vessel_tracks(
          at_sea(ij[1], "device"),
          at_sea(ij[2], "other"),
          "device",
          "other",
          method = "days",
          # devices that labels give to one vessel, so that two never heard together are told too
          pairs = dplyr::tbl(
            con,
            dplyr::sql(sprintf(
              "SELECT DISTINCT a.device, b.device AS other FROM %1$s a JOIN %1$s b USING (vid)
               WHERE a.device IN (SELECT device FROM %2$s WHERE src = %3$d)
                 AND b.device IN (SELECT device FROM %2$s WHERE src = %4$d)",
              lab,
              e,
              ij[1],
              ij[2]
            ))
          )
        )
      ))
    )
  })
  .rb_temp_table(
    con,
    paste(
      sprintf(
        "SELECT device, other, period, there, not_there FROM %1$s
         UNION ALL SELECT other, device, period, there, not_there FROM %1$s",
        days
      ),
      collapse = " UNION ALL "
    )
  )
}
