# ping_land.R — a ping on land: where a land layer puts it, in a port or not, and how far in.
#
# Moved into ramb from a comparison of ping flags on a track with a ping a minute (2026-11-22) at the maintainer's word,
# 2026-11-24: "I would actually move codes that will anyhow be part of ramb to ramb, now". The computation is unchanged.
# Land is a label and a test, never a filter (the maintainer, 2026-11-24): "removing points on land is a bad move ... if
# they do not get flagged as needing to be dropped in downstream analysis, that is a test that the method is not
# working".

#' Label the pings a land layer puts on land, and how far in
#'
#' Each ping is placed against a layer of land polygons: on land or at sea, in a port polygon or not, and how far
#' inland. A label, not a removal: a ping on land is kept, and `ping_flag` is untouched.
#'
#' Removing the pings on land before a track is cut into trips loses the stays in port wherever the land layer draws a
#' harbour's berths as land, and the trips either side of such a stay become one. A position thrown inland by the
#' receiver is a different thing from a berth the layer draws as land a few tens of metres in, and a vessel carried on
#' a trailer, or standing in a boatyard, is on land for real. The label keeps them apart for the reader:
#' `ping_land_port` says whether a port polygon holds the ping, `ping_land_m` how far in it lies. It is also a test of
#' a cleaning: a ping thrown inland that the flags keep is a fault the flags missed.
#'
#' Data frames only (collect a lazy table's positions first). Distances are taken on an azimuthal equidistant
#' projection centred on the pings, so the layers may be in any CRS and the area anywhere; the land is cut to 10 km
#' beyond the pings' extent first, so `ping_land_m` is measured to the coast within it. A position repeated (a vessel at
#' a berth) is judged once. s2 is switched off while it runs and set back after.
#'
#' @param x A data frame of pings with longitude and latitude (WGS 84).
#' @param land An sf or sfc object of land polygons, in any CRS (a coastline file, a country's regions).
#' @param ports An sf or sfc object of port polygons, in any CRS, or `NULL`.
#' @param lon,lat The position columns, if named otherwise.
#'
#' @return `x`, the same type with the same rows in the same order, with three columns added:
#'   * `ping_land`: `TRUE` where the land layer puts the ping on land, `FALSE` at sea, `NA` without a position;
#'   * `ping_land_port`: `TRUE` where the ping lies in a port polygon, `NA` without `ports` or a position;
#'   * `ping_land_m`: how far inland the ping lies, metres to the land's edge, `NA` at sea.
#' @family flag pings
#' @export
#' @examples
#' # land, and a port across its edge: a ping at sea, one in the port on land, one inland
#' sq <- function(x0, y0, x1, y1) {
#'   sf::st_polygon(list(rbind(c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
#' }
#' land <- sf::st_sfc(sq(13.50, 43.60, 13.60, 43.70), crs = 4326)
#' port <- sf::st_sfc(sq(13.495, 43.645, 13.505, 43.655), crs = 4326)
#' d <- data.frame(vid = 1, lon = c(13.45, 13.5005, 13.55), lat = 43.65)
#' rb_flag_ping_land(d, land, port)
rb_flag_ping_land <- function(x, land, ports = NULL, lon = lon, lat = lat) {
  lon <- rlang::as_name(rlang::enquo(lon))
  lat <- rlang::as_name(rlang::enquo(lat))
  .rb_check_input(
    x,
    "rb_flag_ping_land",
    cols = c(lon = lon, lat = lat),
    types = c(lon = "numeric", lat = "numeric")
  )
  if (inherits(x, "tbl_lazy")) {
    stop("`x` must be a data frame: collect() a lazy table first.", call. = FALSE)
  }
  is_geo <- function(g) inherits(g, c("sf", "sfc"))
  if (!is_geo(land)) {
    stop("`land` must be an sf or sfc object of polygons.", call. = FALSE)
  }
  if (!is.null(ports) && !is_geo(ports)) {
    stop("`ports` must be NULL or an sf or sfc object of polygons.", call. = FALSE)
  }
  # s2 off while it runs, the option set back as it was (unset, if it was), so the session is left as found
  op <- options("sf_use_s2")
  on.exit(options(op), add = TRUE)
  suppressMessages(sf::sf_use_s2(FALSE))
  xl <- x[[lon]]
  xa <- x[[lat]]
  ok <- is.finite(xl) & is.finite(xa)
  key <- paste(xl, xa)
  u <- ok & !duplicated(key)
  pos <- data.frame(lon = xl[u], lat = xa[u])
  x$ping_land <- NA
  x$ping_land_port <- NA
  x$ping_land_m <- NA_real_
  if (!nrow(pos)) {
    return(x)
  }
  crs <- sprintf(
    "+proj=aeqd +lat_0=%.5f +lon_0=%.5f +units=m",
    stats::median(pos$lat),
    stats::median(pos$lon)
  )
  pts <- sf::st_transform(
    sf::st_as_sf(pos, coords = c("lon", "lat"), crs = 4326),
    crs
  )
  # the land around the pings only, as one geometry
  box <- sf::st_buffer(sf::st_as_sfc(sf::st_bbox(pts)), 10000)
  ld <- sf::st_geometry(land) |> sf::st_make_valid() |> sf::st_transform(crs)
  ld <- suppressWarnings(sf::st_intersection(
    ld[lengths(sf::st_intersects(ld, box)) > 0],
    box
  )) |>
    sf::st_union()
  on <- lengths(sf::st_intersects(pts, ld)) > 0
  inport <- if (is.null(ports)) {
    rep(NA, nrow(pos))
  } else {
    pg <- sf::st_transform(sf::st_make_valid(sf::st_geometry(ports)), crs)
    lengths(sf::st_intersects(pts, sf::st_union(pg))) > 0
  }
  depth <- rep(NA_real_, nrow(pos))
  if (any(on)) {
    depth[on] <- as.numeric(sf::st_distance(
      pts[on, ],
      sf::st_cast(sf::st_boundary(ld), "MULTILINESTRING")
    ))
  }
  m <- match(key, key[u])
  m[!ok] <- NA
  x$ping_land <- on[m]
  x$ping_land_port <- inport[m]
  x$ping_land_m <- depth[m]
  x
}
