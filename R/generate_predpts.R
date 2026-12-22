#' Generate stream network prediction locations
#' 
#' @description Generate stream network prediction locations along an edges object.
#' 
#' @param edges An `sf` object with LINESTRING geometry created
#'   using \code{\link{lines_to_lsn}}.
#' @param density Number of points per map unit of length. Defaults to
#'   1/1000 (one point per kilometer when map units are meters).
#'   May also be a units object accepted by \code{sf::st_line_sample()}.
#' @param ... Additional arguments passed to \code{sf::st_line_sample()},
#'   such as n, type, and sample.
#' @details This function is a wrapper for \code{sf::st_line_sample()}.
#'   All edge attributes are copied except for rid, ratio, snapdist, fid, upDist,
#'   pid, locID, and netID. Point-level covariates.
#'   Prediction locations must then be into the landscape network using
#'   \code{\link{sites_to_lsn}}, then \code{\link{updist_sites}},
#'   \code{\link{afv_sites}}, and \code{\link{ssn_assemble}}, as for other
#'   prediction datasets.
#' @return An sf object with POINT geometry and one row per prediction location.
#' @export
#' @examples
#' preds <- generate_predpts(MF_streams)
#' plot(sf::st_geometry(MF_streams))
#' plot(sf::st_geometry(preds), add = TRUE, col = "blue", cex = 0.5, pch = 19)
generate_predpts <- function(edges, density = 1 / 1000, ...) {
  if (!inherits(edges, "sf")) {
    stop("edges must be an sf object.", call. = FALSE)
  }
  if (!all(st_geometry_type(edges) == "LINESTRING")) {
    stop("edges must have LINESTRING geometry. Use sf::st_cast() to convert MULTILINESTRING geometries.", call. = FALSE)
  }
  if (isTRUE(st_is_longlat(edges))) {
    stop("edges must have a projected coordinate reference system. Reproject edges using sf::st_transform().", call. = FALSE)
  }
  dots <- list(...)
  if (missing(density) && is.null(dots$n) && is.null(dots$sample) &&
      !identical(st_crs(edges)$units, "m")) {
    warning("The default density assumes map units of meters, but edges does not use meters. Consider setting density.", call. = FALSE)
  }

  pts <- st_line_sample(edges, density = density, ...)
  n_pts <- vapply(pts, nrow, integer(1))
  keep <- n_pts > 0
  if (!any(keep)) {
    stop("No prediction points were generated. Check density and the units of the coordinate reference system.", call. = FALSE)
  }

  # drop names downstream SSNbler functions add, so they run with default arguments
  reserved <- c("rid", "ratio", "snapdist", "fid", "upDist", "pid", "locID", "netID")
  attrs <- st_drop_geometry(edges)
  attrs <- attrs[, !(tolower(names(attrs)) %in% tolower(reserved)), drop = FALSE]
  attrs <- attrs[rep(which(keep), n_pts[keep]), , drop = FALSE]
  rownames(attrs) <- NULL

  # empties must be dropped before casting; st_cast misaligns them silently (could also use !st_is_empty() first)
  st_sf(attrs, geometry = st_cast(pts[keep], "POINT"))
}
