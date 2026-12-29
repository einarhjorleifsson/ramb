#' Each vessel's working speed range, from its own speeds
#'
#' Step 4 of the fishing-activity flow, before [rb_add_fishing()]: the speeds at which a vessel works its gear, read
#' from its own pings rather than set beforehand (fishycode plan 089). One row per group, the vessel by default, with
#' the range, the source it came from and the evidence it rests on. Each group takes the best source it has:
#'
#' * **given**: `range` holds the group: its `speed_min_kn` and `speed_max_kn` are used as they are.
#' * **measured**: `witness` names a column that marks the pings an independent source says are fishing (`TRUE`: a
#'   hauler sensor running, a recorded haul or tow) or not (`FALSE`; `NA` is no word). The range is the stretch of
#'   speeds, around the speed the marked pings are most often at, at which a ping is more often marked than not; its
#'   lower bound is 0 where the marked pings are the more common all the way down. It needs `min_n` speeds each way.
#' * **estimated**: from the group's own speeds, on the density of their log (a Gaussian kernel with bandwidth
#'   `0.9 * sd * n^-0.2`), by `method`:
#'   * `"valley"`: the upper bound is the low point of the density that best parts the slower speeds from the
#'     faster. Each low between two modes is scored by Otsu's measure, the share of speeds either side times the
#'     squared distance between the two sides' mean log speeds (the valley-emphasis method, Ng 2006).
#'   * `"mode"`: the working mode is the densest mode, since towing or hauling takes most of a fishing day; the
#'     upper bound is the lowest point between it and the densest mode above it (transit, or a static gear's
#'     setting). Where the densest mode is the fastest, the densest below it is taken as the working mode, and
#'     `range_note` says so.
#'
#'   The lower bound is 0, since a static gear can be hauled with the vessel all but still, unless `towed` is `TRUE`
#'   for the group. A towed gear is towed at a steady speed, so its range is the peak round the working mode: down and
#'   up to where the density has fallen to a tenth of its top, and never past the lowest point between the mode and the
#'   densest mode either side. That is the tow itself; shooting and hauling back are mostly slower. On four years of a
#'   national fleet's logged tows a fifth to a fifteenth did about as well as a tenth. Under `"valley"` the working mode
#'   is the densest mode below the valley.
#' * **none**: no source gives a range, and `range_note` says why.
#'
#' The bandwidth takes the standard deviation alone, not the quartiles that R's [stats::bw.nrd0()] also weighs. A vessel
#' that tows most of the time has both quartiles inside its towing speeds, the bandwidth then resolves single tenths of a
#' knot, and the range ends a tenth or two from the mode. On the Icelandic tows and hauls of 2018 the quartiles left out
#' 666,941 of the pings in them, the standard deviation 271,321, and no gear did worse by more than 0.6 %.
#'
#' `method` is `"mode"` by default: tested against recorded fishing times on the Icelandic track of 2018 and on a
#' second dataset of static gear, it put fewer pings in the wrong outcome, all gears together (fishycode plan 089,
#' step 3). `"valley"` did better on gillnet. Where the densest mode is the fastest (a vessel whose speeds, smoothed,
#' are mostly steaming), `"mode"` takes the densest mode below it, which can be the slower part of the steaming;
#' `"valley"` does not fall into that. And on a towed gear's flat density, a small change in the speeds can move the
#' lower bound between two near-equal lows.
#'
#' **The speeds** are those of `x`, which should be the pings at sea: a vessel's time in port makes stopped its
#' densest mode. With `window_s`, a ping's speed is the median of its vessel's speeds within `window_s` seconds
#' either side, as [rb_add_fishing()] takes it. Speeds of 0 or less are left out (the density is of their log), and
#' so is a ping whose `by` columns are missing. The speeds are counted in bins of the log speed 0.005 wide (half a
#' per cent of speed) where they lie, in DuckDB, and the density is made from the counts: a lazy table of any size
#' gives R a few thousand counts a group, and a data frame is binned the same way, so the two give the same ranges.
#'
#' The function labels nothing and drops nothing. Join its table to the pings by the `by` columns and give the range
#' to [rb_add_fishing()] (`method = "speed"`, `ping_speed_min = "speed_min_kn"`, `ping_speed_max = "speed_max_kn"`).
#' A group with too few speeds gets no range: call the function again with a coarser `by` (the gear across vessels,
#' say) and take that range where the finer one has none.
#'
#' @param x A data frame or a lazy DuckDB table of pings with `vid`, `time` and `speed`. Only these columns, the `by`
#'   columns, `towed` and `witness` are read.
#' @param method The estimate: `"mode"` (the default) or `"valley"`.
#' @param by The names of the columns a range is for, e.g. `c("vid", "gear")` or `"gear"`. `NULL` (the default): the
#'   vessel.
#' @param speed The speed over ground, knots: recorded, or derived from the track ([rb_add_ping_speed()]).
#' @param window_s Half the speed window, in seconds: each ping's speed is the median of its vessel's speeds within
#'   `window_s` either side ([rb_calc_speed_smooth()]). 0 (the default) reads each ping's own speed.
#' @param towed A logical column, one value within each group: `TRUE` where the group's gear is towed, which gives
#'   an estimate a lower bound from the data. `NULL` (the default), `FALSE` or `NA`: a lower bound of 0.
#' @param witness A logical column: `TRUE` where an independent source says the vessel is fishing, `FALSE` where it
#'   says not, `NA` where it says nothing. `NULL` (the default): no witness.
#' @param range A data frame of ranges given: the `by` columns, `speed_min_kn` and `speed_max_kn`, a row a group.
#'   `NULL` (the default): none.
#' @param min_n The fewest speeds an estimate is read from, and a measured range from each way.
#' @param vid,time The columns, if named otherwise.
#'
#' @return A table of its own, in the class of `x` (a lazy table stays lazy), a row a group, sorted by the `by`
#'   columns:
#'   * the `by` columns, and `towed` where given (`NA` where the group's is not known);
#'   * `pings`: the group's rows; `n`: its speeds over 0; `n_marked`, `n_unmarked`: those the witness marks fishing
#'     and not (0 with no witness);
#'   * `speed_min_kn`, `speed_max_kn`: the range;
#'   * `range_basis`: `"given"`, `"measured"`, `"estimated"` or `"none"`; `range_method`: `method` where estimated;
#'     `range_note`: why there is none, or how the estimate was read;
#'   * the estimate's evidence: `bw`, the bandwidth on the log scale; `mode_kn`, the working mode; `mode_above_kn`,
#'     the densest mode above it; `mode_below_kn`, the densest mode below it where a lower bound was sought;
#'     `valley_score`, Otsu's measure at the valley (`"valley"` only).
#' @references
#' Otsu N. (1979). A threshold selection method from gray-level histograms. IEEE Transactions on Systems, Man, and
#' Cybernetics 9:62-66.
#'
#' Ng H.-F. (2006). Automatic thresholding for defect detection. Pattern Recognition Letters 27:1644-1649.
#' @family fishing
#' @export
#'
#' @examples
#' # a vessel drifting, towing and steaming, a ping a minute
#' speed <- c(
#'   qlnorm(ppoints(150), log(0.8), 0.2),
#'   qlnorm(ppoints(1000), log(3.5), 0.1),
#'   qlnorm(ppoints(1200), log(10), 0.08)
#' )
#' pings <- data.frame(
#'   vid = 1L,
#'   time = as.POSIXct("2024-03-01", tz = "UTC") + 60 * seq_along(speed),
#'   speed = speed,
#'   towed = TRUE
#' )
#' rb_create_fishing_ranges(pings, towed = towed)
#' rb_create_fishing_ranges(pings, method = "valley", towed = towed)
rb_create_fishing_ranges <- function(
  x,
  method = "mode",
  by = NULL,
  speed = speed,
  window_s = 0,
  towed = NULL,
  witness = NULL,
  range = NULL,
  min_n = 100,
  vid = vid,
  time = time
) {
  if (
    !(is.character(method) &&
      length(method) == 1 &&
      method %in% c("valley", "mode"))
  ) {
    stop("`method` must be \"valley\" or \"mode\".", call. = FALSE)
  }
  if (
    !(is.numeric(window_s) &&
      length(window_s) == 1 &&
      !is.na(window_s) &&
      window_s >= 0)
  ) {
    stop("`window_s` must be one number of seconds, 0 or more.", call. = FALSE)
  }
  if (
    !(is.numeric(min_n) && length(min_n) == 1 && !is.na(min_n) && min_n >= 2)
  ) {
    stop("`min_n` must be one number, 2 or more.", call. = FALSE)
  }
  vid_col <- rlang::as_name(rlang::enquo(vid))
  time_col <- rlang::as_name(rlang::enquo(time))
  speed_col <- rlang::as_name(rlang::enquo(speed))
  towed_quo <- rlang::enquo(towed)
  has_towed <- !rlang::quo_is_null(towed_quo)
  towed_col <- if (has_towed) rlang::as_name(towed_quo)
  witness_quo <- rlang::enquo(witness)
  has_witness <- !rlang::quo_is_null(witness_quo)
  witness_col <- if (has_witness) rlang::as_name(witness_quo)
  if (
    !is.null(by) &&
      !(is.character(by) && length(by) >= 1 && !anyNA(by) && !anyDuplicated(by))
  ) {
    stop(
      "`by` must be the names of the columns a range is for, or NULL (the vessel).",
      call. = FALSE
    )
  }
  by_cols <- if (is.null(by)) vid_col else by
  if (any(c(time_col, speed_col, witness_col) %in% by_cols)) {
    stop(
      "`by` cannot hold the time, the speed or the witness column.",
      call. = FALSE
    )
  }
  others <- setdiff(by_cols, c(vid_col, towed_col))
  .rb_check_input(
    x,
    "rb_create_fishing_ranges",
    cols = c(vid = vid_col, time = time_col, speed = speed_col),
    also = c(
      stats::setNames(others, others),
      if (has_towed) c(towed = towed_col),
      if (has_witness) c(witness = witness_col)
    ),
    types = c(time = "time", speed = "numeric")
  )
  proto <- if (inherits(x, "tbl_lazy")) {
    dplyr::collect(utils::head(x, 0))
  } else {
    x[0, , drop = FALSE]
  }
  for (k in c(towed_col, witness_col)) {
    if (!is.logical(proto[[k]])) {
      stop(sprintf("`%s` must be a logical column.", k), call. = FALSE)
    }
  }
  given <- .rb_fr_given(range, by_cols)

  map <- c(vid = vid_col, time = time_col, speed = speed_col)
  if (has_towed) {
    map <- c(map, towed = towed_col)
  }
  if (has_witness) {
    map <- c(map, witness = witness_col)
  }
  con <- .rb_con_for(x)
  .rb_scope()
  keep <- unique(c(unname(map), others))
  p <- .rb_clock_in(dplyr::select(x, dplyr::all_of(keep)), map, con)
  src <- .rb_sql(p)
  q <- function(nm) as.character(DBI::dbQuoteIdentifier(con, nm))
  # the groups' columns as the query holds them: the vessel and `towed` under the grammar's names
  g_in <- ifelse(
    by_cols == vid_col,
    "vid",
    ifelse(by_cols %in% towed_col, "towed", by_cols)
  )
  g_q <- vapply(g_in, q, "")
  g_list <- paste(g_q, collapse = ", ")
  g_ok <- paste(sprintf("%s IS NOT NULL", g_q), collapse = " AND ")
  sm <- .rb_speed_smooth_sql("CAST(speed AS DOUBLE)", window_s)
  tow <- if (has_towed) "CAST(towed AS BOOLEAN)" else "CAST(NULL AS BOOLEAN)"
  mark <- if (has_witness) {
    "CAST(witness AS BOOLEAN)"
  } else {
    "CAST(NULL AS BOOLEAN)"
  }
  ok <- "rb_sp > 0 AND isfinite(rb_sp)"
  base <- .rb_fill(
    "
WITH s AS (SELECT {g_list}, {tow} AS rb_towed, {mark} AS rb_mark, {sm} AS rb_sp
           FROM ({src}) WHERE vid IS NOT NULL AND time IS NOT NULL),
k AS (SELECT * FROM s WHERE {g_ok})"
  )
  # one pass over the pings (the smoothing is the costly part): the counts by group, towed, mark and bin of the log
  # speed, a speed of 0 or less or none in no bin; the groups' counts and the bins are both read from them
  cells <- DBI::dbGetQuery(
    con,
    .rb_fill(
      "{base}
SELECT {g_list}, rb_towed, rb_mark, CASE WHEN {ok} THEN CAST(floor(ln(rb_sp) / {.rb_fr_width}) AS BIGINT) END AS rb_bin,
       count(*) AS rb_n
FROM k GROUP BY ALL"
    )
  )
  cells$rb_bin <- as.numeric(cells$rb_bin)
  cells$rb_n <- as.numeric(cells$rb_n)
  ck <- do.call(paste, c(unname(as.list(cells[g_in])), sep = "\r"))
  first <- !duplicated(ck)
  f <- factor(ck, levels = ck[first])
  in_bin <- !is.na(cells$rb_bin)
  sum_by <- function(w) {
    as.integer(round(as.numeric(tapply(cells$rb_n * w, f, sum))))
  }
  groups <- cells[first, g_in, drop = FALSE]
  groups$pings <- sum_by(1)
  groups$n <- sum_by(in_bin)
  groups$n_marked <- sum_by(in_bin & cells$rb_mark %in% TRUE)
  groups$n_unmarked <- sum_by(in_bin & cells$rb_mark %in% FALSE)
  groups$rb_told <- sum_by(!is.na(cells$rb_towed))
  groups$rb_true <- sum_by(cells$rb_towed %in% TRUE)
  bins <- cells[in_bin, c(g_in, "rb_bin", "rb_mark", "rb_n"), drop = FALSE]
  if (has_towed && !towed_col %in% by_cols) {
    mixed <- groups$rb_told > 0 &
      (groups$rb_told < groups$pings |
        (groups$rb_true > 0 & groups$rb_true < groups$rb_told))
    if (any(mixed)) {
      stop(
        sprintf(
          "`towed` must be one value within each group: %d of %d groups have more.",
          sum(mixed),
          nrow(groups)
        ),
        "\nGive the gear in `by` too (e.g. `by = c(\"vid\", \"gear\")`), so that each group has one.",
        call. = FALSE
      )
    }
  }
  towed_v <- if (!has_towed) {
    rep(NA, nrow(groups))
  } else if (towed_col %in% by_cols) {
    as.logical(groups[["towed"]])
  } else {
    ifelse(groups$rb_told > 0, groups$rb_true == groups$rb_told, NA)
  }
  # back to the user's names
  names(groups)[match(g_in, names(groups))] <- by_cols
  names(bins)[match(g_in, names(bins))] <- by_cols
  o <- do.call(order, unname(as.list(groups[by_cols])))
  groups <- groups[o, , drop = FALSE]
  towed_v <- towed_v[o]
  key <- function(d) do.call(paste, c(unname(as.list(d[by_cols])), sep = "\r"))
  gkey <- key(groups)
  idx <- split(seq_len(nrow(bins)), factor(key(bins), levels = gkey))
  gv <- if (is.null(given)) {
    NULL
  } else {
    given[match(gkey, key(given)), c("speed_min_kn", "speed_max_kn")]
  }

  res <- lapply(seq_along(gkey), function(i) {
    b <- bins[idx[[i]], c("rb_bin", "rb_mark", "rb_n"), drop = FALSE]
    if (
      !is.null(gv) && !is.na(gv$speed_min_kn[i]) && !is.na(gv$speed_max_kn[i])
    ) {
      return(.rb_fr_row(gv$speed_min_kn[i], gv$speed_max_kn[i], "given"))
    }
    note_w <- NULL
    if (has_witness) {
      m <- .rb_fr_measured(
        b[b$rb_mark %in% TRUE, ],
        b[b$rb_mark %in% FALSE, ],
        min_n
      )
      if (!is.null(m$max)) {
        return(.rb_fr_row(m$min, m$max, "measured"))
      }
      note_w <- paste("no measured range:", m$why)
    }
    all <- .rb_fr_by_bin(b)
    e <- .rb_fr_estimated(
      all$rb_bin,
      all$rb_n,
      method,
      isTRUE(towed_v[i]),
      min_n
    )
    note <- paste(c(note_w, e$note), collapse = "; ")
    .rb_fr_row(
      e$min,
      e$max,
      if (is.na(e$max)) "none" else "estimated",
      method = if (is.na(e$max)) NA_character_ else method,
      note = if (nzchar(note)) note else NA_character_,
      bw = e$bw,
      mode = e$mode,
      mode_above = e$mode_above,
      mode_below = e$mode_below,
      score = e$score
    )
  })
  est <- if (length(res)) {
    do.call(rbind, res)
  } else {
    .rb_fr_row(NA, NA, "none")[0, ]
  }
  out <- groups[by_cols]
  if (has_towed && !towed_col %in% by_cols) {
    out[[towed_col]] <- towed_v
  }
  out <- cbind(out, groups[c("pings", "n", "n_marked", "n_unmarked")], est)
  rownames(out) <- NULL
  if (inherits(x, "tbl_lazy")) {
    return(.rb_hold(dplyr::tbl(con, .rb_register(con, out, "rb_ranges_"))))
  }
  .rb_unregister(con)
  .rb_as_given(out, x)
}

# The width of a bin of the log speed (natural log): half a per cent of speed. A convention (fishycode plan 089 §4),
# kept only while no call is changed by it against the speeds unbinned (plan 089 step 3).
.rb_fr_width <- 0.005

# The counts by bin, the witness's marks pooled; a group with no speed above 0 has no bins
.rb_fr_by_bin <- function(d) {
  if (!nrow(d)) {
    return(data.frame(rb_bin = numeric(0), rb_n = numeric(0)))
  }
  stats::aggregate(rb_n ~ rb_bin, data = d, FUN = sum)
}

# One row of the result
.rb_fr_row <- function(
  min,
  max,
  basis,
  method = NA_character_,
  note = NA_character_,
  bw = NA_real_,
  mode = NA_real_,
  mode_above = NA_real_,
  mode_below = NA_real_,
  score = NA_real_
) {
  data.frame(
    speed_min_kn = as.numeric(min),
    speed_max_kn = as.numeric(max),
    range_basis = basis,
    range_method = method,
    range_note = note,
    bw = as.numeric(bw),
    mode_kn = as.numeric(mode),
    mode_above_kn = as.numeric(mode_above),
    mode_below_kn = as.numeric(mode_below),
    valley_score = as.numeric(score)
  )
}

# The ranges given, checked: a row a group, a range of 0 or more whose lower bound is not above its upper
.rb_fr_given <- function(range, by_cols) {
  if (is.null(range)) {
    return(NULL)
  }
  if (inherits(range, "tbl_lazy")) {
    range <- dplyr::collect(range)
  }
  if (!is.data.frame(range)) {
    stop("`range` must be a data frame, or NULL.", call. = FALSE)
  }
  need <- c(by_cols, "speed_min_kn", "speed_max_kn")
  miss <- setdiff(need, names(range))
  if (length(miss)) {
    stop(
      sprintf(
        "`range` must have the columns %s.",
        paste0("`", miss, "`", collapse = ", ")
      ),
      call. = FALSE
    )
  }
  range <- as.data.frame(range)[need]
  if (anyDuplicated(range[by_cols])) {
    stop("`range` must have one row a group.", call. = FALSE)
  }
  lo <- range$speed_min_kn
  hi <- range$speed_max_kn
  if (
    !is.numeric(lo) || !is.numeric(hi) || any(lo < 0 | hi < lo, na.rm = TRUE)
  ) {
    stop(
      "`range` must give speeds of 0 or more, `speed_min_kn` not above `speed_max_kn`.",
      call. = FALSE
    )
  }
  range
}

# A towed gear's range ends where its peak has fallen to this share of its top
.rb_fr_edge <- 0.1

# The bandwidth of binned values, 0.9 sd n^-0.2: z the bins' centres, n their counts. It is R's nrd0 without its
# quartiles. nrd0 takes the smaller of the sd and the quartiles' spread, and where a vessel tows most of the time both
# quartiles lie inside the towing speeds: the bandwidth then resolves single tenths of a knot, and the range ends at the
# dip next to one (issue 2). On Iceland's 2018 the quartiles left out 395,000 more of the 3.9 million pings in otter
# trawl tows.
.rb_fr_bw <- function(z, n) {
  N <- sum(n)
  0.9 * sqrt(sum(n * (z - sum(z * n) / N)^2) / (N - 1)) * N^(-0.2)
}

# The density of binned log speeds, with its highs and lows. A density under its maximum times sqrt(eps) counts as 0
# (rounding in the tails); a flat stretch counts once, at its middle.
.rb_fr_density <- function(bin, n, bw = NULL, from = NULL, to = NULL) {
  z <- (bin + 0.5) * .rb_fr_width
  N <- sum(n)
  if (is.null(bw)) {
    bw <- .rb_fr_bw(z, n)
  }
  args <- list(z, weights = n / N, bw = bw, n = 1024)
  if (!is.null(from)) {
    args <- c(args, list(from = from, to = to))
  }
  d <- do.call(stats::density, args)
  y <- d$y
  y_raw <- y
  y[y < max(y) * sqrt(.Machine$double.eps)] <- 0
  rl <- rle(y)
  end <- cumsum(rl$lengths)
  mid <- end - (rl$lengths - 1) %/% 2 - (rl$lengths - 1) %% 2
  step <- diff(rl$values)
  list(
    x = d$x,
    y = y,
    y_raw = y_raw,
    bw = bw,
    z = z,
    n = n,
    N = N,
    high = mid[which(c(FALSE, step > 0) & c(step < 0, FALSE))],
    low = mid[which(c(FALSE, step < 0) & c(step > 0, FALSE))]
  )
}

# The range estimated from a group's binned speeds
.rb_fr_estimated <- function(bin, n, method, towed, min_n) {
  out <- list(
    min = NA_real_,
    max = NA_real_,
    note = NULL,
    bw = NA_real_,
    mode = NA_real_,
    mode_above = NA_real_,
    mode_below = NA_real_,
    score = NA_real_
  )
  none <- function(why) {
    out$note <- why
    out
  }
  if (sum(n) < min_n) {
    return(none(sprintf("fewer than %d speeds", as.integer(min_n))))
  }
  if (length(bin) < 2) {
    return(none("one speed only"))
  }
  d <- .rb_fr_density(bin, n)
  out$bw <- d$bw
  y <- d$y
  high <- d$high
  if (length(high) < 2) {
    return(none("the speeds show one kind only"))
  }
  lowest <- function(a, b) {
    k <- seq(a, b)
    k[which.min(y[k])]
  }
  densest <- function(k) k[which.max(y[k])]
  note <- NULL
  if (method == "valley") {
    low <- d$low[d$low > min(high) & d$low < max(high)]
    if (!length(low)) {
      return(none("the speeds show one kind only"))
    }
    # Otsu's measure at each low: the binned speeds at or below it against those above
    o <- order(d$z)
    zs <- d$z[o]
    ns <- d$n[o]
    cn <- cumsum(ns)
    cs <- cumsum(ns * zs)
    k <- findInterval(d$x[low], zs)
    nb <- ifelse(k > 0, cn[pmax(k, 1)], 0)
    sb <- ifelse(k > 0, cs[pmax(k, 1)], 0)
    share <- nb / d$N
    score <- ifelse(
      nb > 0 & nb < d$N,
      share *
        (1 - share) *
        (sb / pmax(nb, 1) - (cs[length(cs)] - sb) / pmax(d$N - nb, 1))^2,
      0
    )
    v <- low[which.max(score)]
    out$score <- max(score)
    m <- densest(high[high < v])
    out$mode_above <- exp(d$x[densest(high[high > v])])
  } else {
    m <- densest(high)
    if (!any(high > m)) {
      m <- densest(high[high < m])
      note <- "the densest mode is the fastest: the densest below it taken as the working mode"
    }
    ma <- densest(high[high > m])
    v <- lowest(m, ma)
    out$mode_above <- exp(d$x[ma])
  }
  out$mode <- exp(d$x[m])
  out$max <- exp(d$x[v])
  out$min <- 0
  if (towed) {
    below <- high[high < m]
    lo <- 1
    if (length(below)) {
      mb <- densest(below)
      out$mode_below <- exp(d$x[mb])
      lo <- lowest(mb, m)
    }
    under <- which(y <= .rb_fr_edge * y[m])
    out$min <- exp(d$x[max(lo, under[under < m])])
    out$max <- exp(d$x[min(v, under[under > m])])
  }
  out$note <- if (length(note)) paste(note, collapse = "; ")
  out
}

# The range measured where a witness marks the work: the densities of the marked and the unmarked speeds, each
# weighted by its count, on one grid. The range runs from the marked speeds' mode, down and up, to where the unmarked
# become the more common; 0 below where the marked are the more common all the way down, and no range where they are
# all the way up.
.rb_fr_measured <- function(a, b, min_n) {
  none <- function(why) list(min = NULL, max = NULL, why = why)
  a <- .rb_fr_by_bin(a)
  b <- .rb_fr_by_bin(b)
  if (sum(a$rb_n) < min_n || sum(b$rb_n) < min_n) {
    return(none(sprintf(
      "fewer than %d marked or unmarked speeds",
      as.integer(min_n)
    )))
  }
  if (nrow(a) < 2 || nrow(b) < 2) {
    return(none("the marked or the unmarked pings at one speed only"))
  }
  za <- (a$rb_bin + 0.5) * .rb_fr_width
  zb <- (b$rb_bin + 0.5) * .rb_fr_width
  ha <- .rb_fr_bw(za, a$rb_n)
  hb <- .rb_fr_bw(zb, b$rb_n)
  from <- min(za, zb) - 3 * max(ha, hb)
  to <- max(za, zb) + 3 * max(ha, hb)
  da <- .rb_fr_density(a$rb_bin, a$rb_n, bw = ha, from = from, to = to)
  db <- .rb_fr_density(b$rb_bin, b$rb_n, bw = hb, from = from, to = to)
  # the densities as made, not floored: the comparison runs into the tails
  more <- da$y_raw * da$N > db$y_raw * db$N
  m <- which.max(da$y_raw)
  if (!more[m]) {
    return(none("the marked pings are nowhere the more common"))
  }
  g <- length(more)
  lo <- m
  while (lo > 1 && more[lo - 1]) {
    lo <- lo - 1
  }
  hi <- m
  while (hi < g && more[hi + 1]) {
    hi <- hi + 1
  }
  if (hi == g) {
    return(none(
      "the marked pings are the more common up to the fastest speeds"
    ))
  }
  list(min = if (lo == 1) 0 else exp(da$x[lo]), max = exp(da$x[hi]), why = NULL)
}
