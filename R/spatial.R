#' Detect points inside polygons
#'
#' @param points POINTs, as an sf or sfc object.
#' @param polygons POLYGONs, as an sf or sfc object, in the same CRS as
#'   `points`.
#'
#' @return A logical vector, `TRUE` where the point lies in a polygon.
#'
#' @export
rb_detect_in_polygons <- function(points, polygons) {
  # the checks
  if (!inherits(sf::st_geometry(points), "sfc_POINT")) {
    stop("Expected first object to be POINTs")
  }
  if (!inherits(sf::st_geometry(polygons), "sfc_POLYGON")) {
    stop("Expected latter object to be POLYGONs")
  }

  if (sf::st_crs(points) != sf::st_crs(polygons)) {
    stop("The objects do not have the same projections")
  }

  # the meat
  i <- sf::st_intersects(points, polygons) |> lengths() > 0
  return(i)
}
