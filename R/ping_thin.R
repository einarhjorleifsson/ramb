# ping_thin.R — fewer pings of each vessel: every nth in time, one at a set pace, or a share at random.
#
# Asked by the maintainer, 2026-11-05: a lazy sample of pings to plot. dplyr's sample_frac() has no lazy form,
# dbplyr's slice_sample() takes a count only, and duckplyr's falls back to dplyr, the whole table in R.

#' Thin the pings of each vessel
#'
#' Keeps fewer pings, for a plot or a first look at a long track: every nth ping of each vessel in time (`every`), or
#' about a share of the pings drawn at random (`share`). Or it thins a track as many suppliers do before they deliver it,
#' to a ping every so many seconds (`pace_s`). Give one of the three.
#'
#' It reads no flag and judges no ping, so it is no filter of the flow. A step that reads the time between pings (a
#' speed, a port call, an effort) runs on the pings as they are, before any thinning.
#'
#' With `every`, the first ping of each vessel is kept and then each `every`-th after it, so the same pings are kept at
#' every call. A ping with no time is numbered after the vessel's timed pings; it is not dropped for having none.
#' Pings of a vessel at the same time are numbered in the order of the rows in a data frame, and in no set order on a
#' lazy table.
#'
#' With `pace_s`, a vessel's first ping is kept, and then each time the first that comes `pace_s` seconds or more after the
#' last one kept. So no two kept pings lie closer than that, and where the track was sparser already every ping stays.
#' Of pings at the same time one is kept, the first in a data frame. A ping with no time has no place in the pace and is
#' left out. Thin a whole track and cut it afterwards: a track cut first starts its count anew in each part. Two feeds
#' thinned to one pace can be compared, which they cannot be as they came.
#'
#' With `share`, each ping is kept with that probability: a vessel keeps about that share of its pings, and one of few
#' pings may keep none. Each call draws anew, in DuckDB, so the caller's random number stream is not moved and
#' `set.seed()` does not make the draw repeat; for the same pings at every call use `every`. A lazy table is drawn when
#' it is computed: `compute()` or `collect()` it once to hold one sample.
#'
#' @param x A data frame or a lazy DuckDB table of pings.
#' @param every A whole number, 1 or more: keep every `every`-th ping of each vessel in time.
#' @param pace_s A number of seconds above 0: keep a ping only if it comes this long, or longer, after the last one kept.
#' @param share A number above 0 and at most 1: keep about this share of the pings.
#' @param vid,time The vessel and time columns, if named otherwise. `every` and `pace_s` read them.
#'
#' @return `x` with fewer rows: the same type and columns, and a data frame's rows in the order they came in.
#' @export
#' @examples
#' t0 <- as.POSIXct("2024-01-01", tz = "UTC")
#' d <- data.frame(vid = rep(1:2, each = 10), time = t0 + 60 * rep(0:9, 2))
#' # the first ping of each vessel, and each fifth after it
#' rb_thin_ping(d, every = 5)
#' # a ping every three minutes at the most
#' rb_thin_ping(d, pace_s = 180)
#' # about half of the pings, another half at each call
#' nrow(rb_thin_ping(d, share = 0.5))
rb_thin_ping <- function(
  x,
  every = NULL,
  share = NULL,
  pace_s = NULL,
  vid = vid,
  time = time
) {
  vid <- rlang::as_name(rlang::enquo(vid))
  time <- rlang::as_name(rlang::enquo(time))
  if (is.null(every) + is.null(share) + is.null(pace_s) != 2) {
    rlang::abort("Give one of `every`, `share` and `pace_s`.")
  }
  one <- function(v) is.numeric(v) && length(v) == 1 && !is.na(v)
  if (!is.null(share)) {
    if (!(one(share) && share > 0 && share <= 1)) {
      rlang::abort("`share` must be a number above 0 and at most 1.")
    }
    .rb_check_input(x, "rb_thin_ping")
    if (inherits(x, "tbl_lazy")) {
      return(dplyr::filter(x, dplyr::sql("random()") < !!share))
    }
    # drawn in DuckDB, as on a lazy table: R's random number stream is the caller's
    u <- DBI::dbGetQuery(
      .rb_connection(),
      sprintf(
        "SELECT random() AS u FROM range(%s)",
        format(nrow(x), scientific = FALSE)
      )
    )$u
    return(.rb_thin_rows(x, u < share))
  }
  if (!is.null(pace_s)) {
    if (!(one(pace_s) && is.finite(pace_s) && pace_s > 0)) {
      rlang::abort("`pace_s` must be a number of seconds above 0.")
    }
    .rb_check_input(
      x,
      "rb_thin_ping",
      also = c(vid = vid, time = time),
      types = c(time = "time")
    )
    return(.rb_thin_pace(x, pace_s, vid, time))
  }
  if (!(one(every) && every >= 1 && every == round(every))) {
    rlang::abort("`every` must be a whole number, 1 or more.")
  }
  .rb_check_input(
    x,
    "rb_thin_ping",
    also = c(vid = vid, time = time),
    types = c(time = "time")
  )
  if (inherits(x, "tbl_lazy")) {
    con <- dbplyr::remote_con(x)
    q <- function(n) as.character(DBI::dbQuoteIdentifier(con, n))
    i <- dplyr::sql(sprintf(
      "row_number() OVER (PARTITION BY %s ORDER BY %s NULLS LAST)",
      q(vid),
      q(time)
    ))
    return(
      x |>
        dplyr::mutate(.rb_i = !!i) |>
        dplyr::filter((.data[[".rb_i"]] - 1) %% !!every == 0) |>
        dplyr::select(-dplyr::all_of(".rb_i"))
    )
  }
  # each vessel's pings numbered in time, a ping with no time last and ties in the order of the rows
  v <- x[[vid]]
  o <- order(v, x[[time]], na.last = TRUE)
  g <- v[o]
  i <- stats::ave(seq_along(o), match(g, unique(g)), FUN = seq_along)
  keep <- logical(length(o))
  keep[o] <- (i - 1) %% every == 0
  .rb_thin_rows(x, keep)
}

# The rows of a data frame of any kind that `keep` marks, its class kept and automatic row names made anew.
.rb_thin_rows <- function(x, keep) {
  auto <- .row_names_info(x) < 0L
  out <- x[which(keep), , drop = FALSE]
  if (auto && !inherits(x, "data.table")) {
    rownames(out) <- NULL
  }
  out
}

# One ping at a set pace. Each ping's next one to keep is the first `pace_s` or more after it, so the pings kept are the
# chain from a vessel's first. A ping after a silence of `pace_s` or more is kept whatever came before it, so a chain
# starts there as well, and the one before it ends. The chains are walked in leaps that double: rb_s0 holds the starts
# and rb_j0 each ping's next; rb_s1 the first two of each chain, rb_s2 the first four, and so on. 24 leaps reach 16
# million pings kept without a silence. One ping at a time, in a recursive query, took 106 s on 24 million pings where
# this takes 17, and keeps the same (2026-12-27).
.rb_thin_pace <- function(x, pace_s, vid, time) {
  lazy_in <- inherits(x, "tbl_lazy")
  con <- .rb_con_for(x)
  .rb_scope()
  # of a data frame only the vessel and the time are sent
  d <- if (lazy_in) x else tibble::tibble(rb_v = x[[vid]], rb_time = x[[time]], .rb_rid = seq_len(nrow(x)))
  v <- if (lazy_in) .rb_q(con, vid) else "rb_v"
  tm <- if (lazy_in) .rb_q(con, time) else "rb_time"
  first <- if (lazy_in) "" else "ORDER BY \".rb_rid\""
  d_sql <- .rb_in_sql(d, con)
  us <- format(ceiling(pace_s * 1e6), scientific = FALSE)
  n <- 24L
  leaps <- paste(
    vapply(
      seq_len(n),
      function(i) {
        .rb_fill(
          "rb_s{i} AS MATERIALIZED (
             SELECT rb_v, rb_t FROM rb_s{i - 1} UNION ALL
             SELECT s.rb_v, j.rb_to FROM rb_s{i - 1} s
             JOIN rb_j{i - 1} j ON j.rb_v IS NOT DISTINCT FROM s.rb_v AND j.rb_t = s.rb_t),
           rb_j{i} AS MATERIALIZED (
             SELECT a.rb_v, a.rb_t, b.rb_to FROM rb_j{i - 1} a
             JOIN rb_j{i - 1} b ON b.rb_v IS NOT DISTINCT FROM a.rb_v AND b.rb_t = a.rb_to)"
        )
      },
      ""
    ),
    collapse = ",\n"
  )
  sql <- .rb_fill(
    "WITH rb_g AS (
       SELECT rb_v, rb_t, rb_t - lag(rb_t) OVER (PARTITION BY rb_v ORDER BY rb_t) AS rb_gap
       FROM (SELECT DISTINCT {v} AS rb_v, epoch_us({tm}) AS rb_t FROM ({d_sql}) WHERE {tm} IS NOT NULL)),
     rb_n AS MATERIALIZED (
       SELECT rb_v, rb_t, rb_gap IS NULL OR rb_gap >= {us} AS rb_start,
         min(rb_t) OVER (PARTITION BY rb_v ORDER BY rb_t RANGE BETWEEN {us} FOLLOWING AND UNBOUNDED FOLLOWING) AS rb_to
       FROM rb_g),
     rb_s0 AS MATERIALIZED (SELECT rb_v, rb_t FROM rb_n WHERE rb_start),
     rb_j0 AS MATERIALIZED (
       SELECT a.rb_v, a.rb_t, a.rb_to FROM rb_n a
       JOIN rb_n b ON b.rb_v IS NOT DISTINCT FROM a.rb_v AND b.rb_t = a.rb_to AND NOT b.rb_start),
     {leaps}
     SELECT p.* EXCLUDE (rb_i) FROM (
       SELECT *, row_number() OVER (PARTITION BY {v}, {tm} {first}) AS rb_i FROM ({d_sql}) WHERE {tm} IS NOT NULL) p
     JOIN rb_s{n} k ON k.rb_v IS NOT DISTINCT FROM p.{v} AND k.rb_t = epoch_us(p.{tm}) WHERE p.rb_i = 1"
  )
  out <- .rb_out(con, sql, lazy_in)
  if (lazy_in) {
    return(out)
  }
  .rb_thin_rows(x, seq_len(nrow(x)) %in% out$.rb_rid)
}
