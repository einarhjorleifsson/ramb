# ping_thin.R — fewer pings of each vessel, for a plot or a first look: every nth in time, or a share at random.
#
# Asked by the maintainer, 2026-11-05: a lazy sample of pings to plot. dplyr's sample_frac() has no lazy form,
# dbplyr's slice_sample() takes a count only, and duckplyr's falls back to dplyr, the whole table in R.

#' Thin the pings of each vessel
#'
#' Keeps fewer pings, for a plot or a first look at a long track: every nth ping of each vessel in time (`every`), or
#' about a share of the pings drawn at random (`share`). Give one of the two.
#'
#' It reads no flag and judges no ping, so it is no filter of the flow. A step that reads the time between pings (a
#' speed, a port call, an effort) runs on the pings as they are, before any thinning.
#'
#' With `every`, the first ping of each vessel is kept and then each `every`-th after it, so the same pings are kept at
#' every call. A ping with no time is numbered after the vessel's timed pings; it is not dropped for having none.
#' Pings of a vessel at the same time are numbered in the order of the rows in a data frame, and in no set order on a
#' lazy table.
#'
#' With `share`, each ping is kept with that probability: a vessel keeps about that share of its pings, and one of few
#' pings may keep none. Each call draws anew, in DuckDB, so the caller's random number stream is not moved and
#' `set.seed()` does not make the draw repeat; for the same pings at every call use `every`. A lazy table is drawn when
#' it is computed: `compute()` or `collect()` it once to hold one sample.
#'
#' @param x A data frame or a lazy DuckDB table of pings.
#' @param every A whole number, 1 or more: keep every `every`-th ping of each vessel in time.
#' @param share A number above 0 and at most 1: keep about this share of the pings.
#' @param vid,time The vessel and time columns, if named otherwise. Only `every` reads them.
#'
#' @return `x` with fewer rows: the same type and columns, and a data frame's rows in the order they came in.
#' @export
#' @examples
#' t0 <- as.POSIXct("2024-01-01", tz = "UTC")
#' d <- data.frame(vid = rep(1:2, each = 10), time = t0 + 60 * rep(0:9, 2))
#' # the first ping of each vessel, and each fifth after it
#' rb_thin_ping(d, every = 5)
#' # about half of the pings, another half at each call
#' nrow(rb_thin_ping(d, share = 0.5))
rb_thin_ping <- function(
  x,
  every = NULL,
  share = NULL,
  vid = vid,
  time = time
) {
  vid <- rlang::as_name(rlang::enquo(vid))
  time <- rlang::as_name(rlang::enquo(time))
  if (is.null(every) == is.null(share)) {
    rlang::abort("Give one of `every` and `share`.")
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
