expected_n <- function(x, density = 1 / 1000) {
  sum(round(density * as.numeric(sf::st_length(x))))
}

test_that("generate_predpts returns points with edge attributes", {
  pred <- generate_predpts(MF_streams)
  expect_s3_class(pred, "sf")
  expect_true(all(sf::st_geometry_type(pred) == "POINT"))
  expect_false(any(sf::st_is_empty(pred)))
  expect_equal(nrow(pred), expected_n(MF_streams))
  expect_equal(sf::st_crs(pred), sf::st_crs(MF_streams))
  expect_equal(nrow(generate_predpts(MF_streams, density = 1 / 500)), expected_n(MF_streams, 1 / 500))
})

test_that("generated points snap to their source edges", {
  pred <- generate_predpts(edges_lsn)
  expect_false("rid" %in% names(pred))
  snapped <- sites_to_lsn(pred, edges_lsn, snap_tolerance = 1,
                          save_local = FALSE, verbose = FALSE)
  n_pts <- round(as.numeric(sf::st_length(edges_lsn)) / 1000)
  expect_equal(snapped$rid, rep(edges_lsn$rid, n_pts))
  idx <- match(snapped$rid, edges_lsn$rid)
  expect_equal(snapped$COMID, edges_lsn$COMID[idx])
  expect_equal(snapped$SLOPE, edges_lsn$SLOPE[idx])
})

test_that("reserved attributes are removed case-insensitively", {
  edges <- MF_streams
  reserved <- c("RID", "ratio", "snapdist", "fid", "upDist", "pid", "locID", "netID")
  for (nm in reserved) {
    edges[[nm]] <- seq_len(nrow(edges))
  }
  expect_false(any(tolower(reserved) %in% tolower(names(generate_predpts(edges)))))
  pred <- generate_predpts(edges[, reserved])
  expect_identical(names(pred), "geometry")
})

test_that("unsupported inputs give informative errors", {
  expect_error(generate_predpts(sf::st_drop_geometry(MF_streams)), "sf object")
  expect_error(generate_predpts(MF_obs), "LINESTRING geometry")
  expect_error(generate_predpts(sf::st_transform(MF_streams, 4326)), "projected")
  expect_error(generate_predpts(sf::st_cast(MF_streams, "MULTILINESTRING")),
               "LINESTRING geometry")
  expect_error(generate_predpts(MF_streams, density = 1e-9), "No prediction points")
  edges <- sf::st_transform(MF_streams, 2241)
  expect_warning(generate_predpts(edges), "default density")
  expect_no_warning(generate_predpts(edges, density = 1 / 1000))
})

test_that("points are spaced along individual edges", {
  edges <- sf::st_sf(
    edge_id = c("a", "b", "c"),
    geometry = sf::st_sfc(
      sf::st_linestring(rbind(c(0, 100), c(2000, 100))),
      sf::st_linestring(rbind(c(0, 200), c(200, 200))),
      sf::st_linestring(rbind(c(0, 300), c(1200, 300))),
      crs = 5070
    )
  )
  pred <- generate_predpts(edges)
  expect_equal(unname(sf::st_coordinates(pred)), cbind(c(500, 1500, 600), c(100, 100, 300)))
  expect_equal(pred$edge_id, c("a", "a", "c"))
  pred <- generate_predpts(edges, sample = 0.5)
  expect_equal(unname(sf::st_coordinates(pred)), cbind(c(1000, 100, 600), c(100, 200, 300)))
  expect_equal(nrow(generate_predpts(edges, n = 2)), 6)
  set.seed(1)
  pred <- generate_predpts(edges, type = "random")
  set.seed(1)
  pts <- sf::st_line_sample(edges, density = 1 / 1000, type = "random")
  pts <- sf::st_cast(pts[!sf::st_is_empty(pts)], "POINT")
  expect_equal(sf::st_coordinates(pred), sf::st_coordinates(pts))
})