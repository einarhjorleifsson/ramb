# ping_flag.R — step 0's row of the flow in one call: every ping of a vessel, from every source, on one track, each
# labelled usable or not.
#
# fishycode plan 092 section 13 (the maintainer, 2026-12-23: "write it as ramb functions from the start"). The rules
# are the flaggers' own (ping.R); what this function holds is which of them, in which order, and with how few set
# values. The tests behind each choice are in fishycode's study 2026-12-23-one-track.

#' Flag the pings of one track, from every source that hears the vessel
#'
#' Step 0 of the fishing-activity flow in one call. A vessel is often heard by several sources: a national AIS network,
#' a commercial one, satellites, a VMS unit, a logger on board. Put all their pings in one table, `vid` the vessel; this
#' function takes each vessel's pings as one track in time order and says of each ping whether it can be used. No row is
#' dropped: the track is the pings whose `ping_flag` is `NA`.
#'
#' Three tests, each on the pings the ones before left:
#'
#' 1. **invalid**: the position is a placeholder ([rb_flag_ping_invalid()]).
#' 2. **impossible**: the ping is not on the vessel's track. The track is the most pings that one vessel could have
#'    sailed, every step from one to the next at `kn_max` or less ([rb_flag_ping_impossible()], method `"longest"`).
#' 3. **duplicate**: the vessel is heard twice at one time. One ping stays, of the feed first in `priority`
#'    ([rb_flag_ping_duplicate()], method `"same_time"`).
#'
#' After the second test no leg of the track is faster than `kn_max`: whatever is left, a vessel could have done. A wrong
#' position costs no good ping after it, however far off it is and however long it lasts, as long as the true pings are
#' the more. Where two vessels are heard under one `vid`, the one with the more pings stays. The sources are tested
#' together, not each by itself, because each fills the other's silences: a unit that reports once an hour can be 40
#' miles off and still be possible, until a second source says where the vessel was in between.
#'
#' There are two set values, and both are generous on purpose: they are to catch the impossible, not the unlikely.
#'
#' * `kn_max`, the fastest any vessel in the data goes. On tracks with planted faults (`rb_read_example("dansk_truth")`,
#'   a ping a minute), 40, 50 and 60 knots catch 47, 44 and 39 % of the wrong positions, and flag 8, 6 and 6 good pings
#'   in 10,000. At 25 knots it is 52 % and 42 good pings: vessels that truly sail faster are lost.
#' * `min_dt_s`, the shortest time a leg is taken to last: how far apart the sources' clocks and places may be. Two
#'   sources that stamp one report some seconds apart would otherwise read as a jump. On the same tracks, 10, 60 and 120
#'   seconds catch 52, 47 and 38 %, and flag 37, 8 and 5 good pings in 10,000.
#'
#' With fewer pings there is less to go by: at a ping every 6 minutes the defaults catch 35 % of the wrong positions,
#' and flag 24 good pings in 10,000 (these tracks also hold pings stamped up to an hour late). A fault smaller than
#' what the two values allow is not found either: a ping a kilometre off the track is possible. Where the vessels' own
#' speed over ground is recorded, [rb_flag_ping_impossible()] with the method `"local"` finds more of those (69 %), at
#' the cost of more good pings (278 in 10,000) and with more constants. The clocks of the sources are taken as they are;
#' [rb_add_ping_time()] puts them on one clock first, where they differ by minutes.
#'
#' The speed of the pings of a source that tells none comes after: [rb_add_ping_speed()].
#'
#' With `evidence = TRUE` each impossible ping also gets the legs to the nearest pings of the track on either side, their
#' time, distance and source, and which side was impossible (the columns are those of [rb_flag_ping_impossible()]), so
#' that a flag can be looked at one by one.
#'
#' @param x A data frame or a lazy DuckDB table with `vid`, `time`, `lon` and `lat`, a row for each ping of each source.
#' @param feed The column naming each ping's source. Default `NULL`: one source.
#' @param priority The sources, the most trusted first: which ping stays where two are at one time. A source not listed
#'   ranks last. Needed where `feed` names more than one source, since the order is a judgement about them. It matters
#'   little: it decides nothing but which of two pings at one time stays.
#' @param kn_max The fastest a vessel can go, knots.
#' @param min_dt_s A time step shorter than this counts as this many seconds.
#' @param vid,time,lon,lat The columns, if named otherwise.
#' @param batch_pings For a lazy table: pings per batch of whole vessels.
#' @param evidence `TRUE` adds the evidence columns, see Details. Default `FALSE`.
#'
#' @return `x` with `ping_flag` (`NA` for a ping of the track, else `"invalid"`, `"impossible"` or
#'   `"duplicate"`) and `ping_flag_basis` added or updated, and with `evidence = TRUE` the evidence columns: the same
#'   type, the same rows. A ping flagged before stays flagged and is not tested.
#' @family flag pings
#' @export
#'
#' @examples
#' t0 <- as.POSIXct("2024-01-01", tz = "UTC")
#' # two sources hear one vessel; one ping is a placeholder, one a jump, and at 2 minutes both hear it
#' d <- data.frame(
#'   vid = 1,
#'   source = c("vms", "ais", "vms", "ais", "ais", "ais", "vms"),
#'   time = t0 + 60 * c(0, 1, 2, 2, 3, 4, 5),
#'   lon = c(-20, -19.996, -19.992, -19.9921, 0, -19.2, -19.98),
#'   lat = c(64, 64, 64, 64, 0, 64, 64)
#' )
#' rb_flag_ping(d, feed = source, priority = c("vms", "ais"))
rb_flag_ping <- function(
  x,
  feed = NULL,
  priority = NULL,
  kn_max = 40,
  min_dt_s = 60,
  vid = vid,
  time = time,
  lon = lon,
  lat = lat,
  batch_pings = 5e6,
  evidence = FALSE
) {
  feed_quo <- rlang::enquo(feed)
  has_feed <- !rlang::quo_is_null(feed_quo)
  .rb_check_input(
    x,
    "rb_flag_ping",
    cols = c(
      vid = rlang::as_name(rlang::enquo(vid)),
      time = rlang::as_name(rlang::enquo(time)),
      lon = rlang::as_name(rlang::enquo(lon)),
      lat = rlang::as_name(rlang::enquo(lat))
    ),
    also = if (has_feed) {
      c(feed = rlang::as_name(feed_quo))
    } else {
      character(0)
    },
    types = c(time = "time", lon = "numeric", lat = "numeric")
  )
  for (a in c("kn_max", "min_dt_s")) {
    v <- get(a)
    if (!is.numeric(v) || length(v) != 1 || is.na(v) || v <= 0) {
      stop("`", a, "` must be one number above 0.", call. = FALSE)
    }
  }
  if (!is.logical(evidence) || length(evidence) != 1 || is.na(evidence)) {
    stop("`evidence` must be TRUE or FALSE.", call. = FALSE)
  }
  .rb_warn_unharmonised(x, "rb_flag_ping")
  map <- .rb_cols(
    vid = {{ vid }},
    time = {{ time }},
    lon = {{ lon }},
    lat = {{ lat }}
  )
  lazy <- inherits(x, "tbl_lazy")
  x <- .rb_flag_init(.rb_std_in(x, map))
  # the source keeps its own name, so a table may hold a column `feed` beside the one named here; a source that is one
  # of the four columns has been renamed with it
  src <- if (has_feed) rlang::as_name(feed_quo)
  src <- c(names(map)[match(src, map)], src)
  src <- src[!is.na(src)][1]
  if (has_feed && is.null(priority)) {
    priority <- if (lazy) {
      dplyr::pull(dplyr::distinct(x, .data[[src]]), 1)
    } else {
      unique(x[[src]])
    }
    priority <- stats::na.omit(as.character(priority))
    if (length(priority) > 1) {
      stop(
        "`priority` is required: the sources in `feed`, the most trusted first.",
        call. = FALSE
      )
    }
  }
  ev_feed <- evidence && has_feed
  ev_cols <- if (evidence) .rb_evidence_cols(has_feed) else character(0)
  fun <- function(d) {
    d <- rb_flag_ping_invalid(d)
    # on the columns it reads, the source as `feed`, so a table may hold a column of that name; the source only names
    # the pings of the evidence (`noise_nm = 0`: it frees no leg)
    s <- as.data.frame(d)[c("vid", "time", "lon", "lat", "ping_flag", "ping_flag_basis")]
    if (ev_feed) {
      s$feed <- d[[src]]
    }
    # the clocks were warned of once, above
    s <- suppressWarnings(
      rlang::inject(rb_flag_ping_impossible(
        s,
        method = "longest",
        kn_max = kn_max,
        min_dt_s = min_dt_s,
        feed = !!(if (ev_feed) as.name("feed")),
        evidence = evidence
      )),
      classes = "ramb_unharmonised"
    )
    for (nm in c("ping_flag", "ping_flag_basis", ev_cols)) {
      d[[nm]] <- s[[nm]]
    }
    i <- which(is.na(d$ping_flag))
    same <- .rb_same_time(
      d$vid[i],
      d$time[i],
      d$lon[i],
      d$lat[i],
      if (has_feed) d[[src]][i] else rep("one", length(i)),
      if (has_feed) priority else "one"
    )
    new <- !is.na(same)
    d$ping_flag[i[new]] <- "duplicate"
    d$ping_flag_basis[i[new]] <- same[new]
    d
  }
  x <- if (lazy) {
    # the three tests in one pass: each alone would write the whole table again
    .rb_label_lazy(
      x,
      fun,
      cols = unique(c("time", "lon", "lat", if (has_feed) src)),
      order_by = unique(c("time", "lon", "lat", if (has_feed) src)),
      batch_pings = batch_pings,
      what = "rb_flag_ping()",
      extra = ev_cols
    )
  } else {
    fun(x)
  }
  .rb_std_out(x, map)
}
