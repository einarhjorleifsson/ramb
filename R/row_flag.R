# row_flag.R — the flag row of the flow diagram: can the ping be used? And the speed, which can be worked out only once
# the wrong positions are known.

#' Is the position wrong? And how fast was the vessel?
#'
#' A row of the fishing-activity flow. Each vessel's pings, from every feed together, are read as one track, and a ping
#' that cannot be used is flagged. It stays in the table; the rows of the flow after this one leave it alone.
#'
#' `ping_flag` is `NA` for a good ping, else the first of these tests that it fails:
#'
#' * `"invalid"`: a placeholder, not a position, such as (0, 0);
#' * `"impossible"`: not on the vessel's track, which is the most of its pings that one vessel could have sailed at
#'   `kn_max` or less;
#' * `"duplicate"`: a second ping at the same time.
#'
#' **The speed** is filled in here, since it can be worked out only from the good positions. Where the source told a speed
#' it is kept (`speed_basis` `"recorded"`). Where it told none, `speed` is the way along the feed's own track, from the
#' ping before to the ping after, over the time between (`"derived"`), or empty where there is no other ping
#' (`"none"`). A source tells no speed where it is missing or above `kn_max`, and on a day when it told 0 on every ping of
#' the vessel: a unit that sends no speed often sends a 0. The speed as it came stays in `speed_delivered`.
#'
#' The methods are [rb_flag_ping()]'s and [rb_add_ping_speed()]'s.
#'
#' @param pings A data frame or a lazy DuckDB table with `vid`, `time`, `lon` and `lat`; if there are any, `feed` (the
#'   feed of each ping), `speed` (as told, knots) and `unit` (the device that sent it: a speed is worked out within one
#'   device's pings). A `ping_flag` of your own is kept, and those pings are not tested.
#' @param priority The feeds, the most trusted first: which of two pings at one time stays. The default is the feed with
#'   the most pings first. It decides nothing else.
#' @param kn_max The fastest that any vessel in the data can go, knots. Meant to be generous.
#' @param save_to A folder. The table behind the row is written there as `ping_flagged.parquet`: the flagged pings, each
#'   impossible one with the time and distance to the nearest good ping on either side. The default writes nothing.
#'
#' @return `pings`, the same rows in the same order, with `ping_flag`, `ping_flag_basis`, `speed` and `speed_basis`, and
#'   `speed_delivered` where the pings came with a speed.
#' @family rows of the flow
#' @seealso [rb_port()], the next row.
#' @export
#' @examples
#' t0 <- as.POSIXct("2024-01-01", tz = "UTC")
#' pings <- data.frame(
#'   vid = 1, time = t0 + 600 * 0:5, lon = c(-20, -19.95, 0, -15, -19.8, -19.75), lat = c(64, 64, 0, 64, 64, 64)
#' )
#' rb_flag(pings)
rb_flag <- function(pings, priority = NULL, kn_max = 40, save_to = NULL) {
  proto <- .rb_check_input(
    pings,
    "rb_flag",
    types = c(
      time = "time",
      lon = "numeric",
      lat = "numeric",
      speed = "numeric"
    ),
    fresh = TRUE
  )
  .rb_save_dir(save_to)
  have <- names(proto)
  has_feed <- "feed" %in% have
  has_speed <- "speed" %in% have
  if (has_feed && is.null(priority)) {
    n <- dplyr::collect(dplyr::count(
      dplyr::ungroup(.rb_plain(pings)),
      .data$feed
    ))
    n <- n[!is.na(n$feed), ]
    priority <- as.character(n$feed[order(-n$n, as.character(n$feed))])
  }
  x <- rlang::inject(rb_flag_ping(
    pings,
    feed = !!(if (has_feed) as.name("feed")),
    priority = if (has_feed) priority,
    kn_max = kn_max,
    evidence = !is.null(save_to)
  ))
  if (!inherits(x, "tbl_lazy")) {
    # in a data frame the pings with no vessel are read as a vessel of their own; a lazy table leaves them out
    i <- is.na(x$vid) &
      (if ("ping_flag" %in% have) is.na(pings$ping_flag) else TRUE)
    x$ping_flag[i] <- NA_character_
    x$ping_flag_basis[i] <- NA_character_
  }
  if (!is.null(save_to)) {
    con <- .rb_con_for(x)
    .rb_scope()
    d <- .rb_as_lazy(if (inherits(x, "tbl_lazy")) x else .rb_with_rid(x), con)
    .rb_save(
      dplyr::select(
        dplyr::filter(d, !is.na(.data$ping_flag)),
        -dplyr::any_of(".rb_rid")
      ),
      save_to,
      "ping_flagged",
      con,
      order = c("vid", "time")
    )
    x <- dplyr::select(
      x,
      -dplyr::any_of(setdiff(.rb_evidence_cols(TRUE), have))
    )
  }

  # The speed: within one device of one feed, by the time as it was delivered, so that two clocks never meet in a speed.
  # The caller's `speed` and `time` step aside for the call. The expressions are built first, since a lazy table would
  # read an `if` inside mutate() as SQL.
  parts <- lapply(intersect(c("feed", "unit"), have), function(k) {
    rlang::expr(dplyr::coalesce(as.character(.data[[!!k]]), ""))
  })
  source <- if (length(parts)) {
    rlang::expr(paste0(!!!utils::head(c(rbind(parts, ":")), -1)))
  } else {
    ""
  }
  told <- if (has_speed) {
    rlang::expr(dplyr::if_else(
      .data$speed > !!kn_max,
      NA_real_,
      as.numeric(.data$speed)
    ))
  } else {
    NA_real_
  }
  x <- dplyr::mutate(
    x,
    .rb_told = !!told,
    .rb_source = !!source,
    .rb_time = .data$time
  )
  if (has_speed) {
    x <- dplyr::rename(x, speed_delivered = "speed")
  }
  if ("time_delivered" %in% have) {
    x <- dplyr::mutate(x, time = .data$time_delivered)
  }
  x <- rb_add_ping_speed(
    x,
    stream = .rb_source,
    speed = .rb_told,
    method = "path"
  )
  x <- dplyr::mutate(
    x,
    time = .data$.rb_time,
    speed = dplyr::if_else(
      .data$ping_speed <= !!kn_max,
      .data$ping_speed,
      NA_real_
    )
  )
  x <- dplyr::mutate(
    x,
    speed_basis = dplyr::if_else(
      is.na(.data$speed),
      "none",
      .data$ping_speed_basis
    )
  )
  dplyr::select(
    x,
    dplyr::all_of(c(
      have,
      setdiff(c("ping_flag", "ping_flag_basis"), have),
      setdiff("speed", have),
      if (has_speed) "speed_delivered",
      "speed_basis"
    ))
  )
}

# An sf object without its geometry, which count() would unite; anything else as it is.
.rb_plain <- function(x) if (inherits(x, "sf")) sf::st_drop_geometry(x) else x
