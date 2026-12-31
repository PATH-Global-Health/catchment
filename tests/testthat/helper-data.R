# Small synthetic friction/population raster on a WGS84 grid for fast tests.
make_test_raster <- function(nrow = 20, ncol = 20, vmin = 0.001, vmax = 0.02,
                             seed = 1) {
  r <- terra::rast(nrows = nrow, ncols = ncol,
                   xmin = 30, xmax = 30.4, ymin = -1, ymax = -0.6,
                   crs = "EPSG:4326")
  set.seed(seed)
  terra::values(r) <- stats::runif(terra::ncell(r), vmin, vmax)
  r
}

# A handful of points that fall inside make_test_raster()'s extent.
make_test_points <- function(n = 4) {
  set.seed(2)
  data.frame(
    label = paste0("hf", seq_len(n)),
    x = stats::runif(n, 30.05, 30.35),
    y = stats::runif(n, -0.95, -0.65),
    weight = stats::runif(n, 5, 50)
  )
}

# A small catchment problem built without any rasters on disk: a 20 x 20
# population grid, `n` facilities, and straight-line travel times in minutes.
make_small_problem <- function(n = 5) {
  pop  <- make_test_raster(vmin = 50, vmax = 500, seed = 7)
  locs <- make_test_points(n)
  locs$weight <- round(locs$weight * 20)
  xy   <- terra::crds(pop)
  tmat <- sapply(seq_len(n), function(j) {
    sqrt((xy[, 1] - locs$x[j])^2 + (xy[, 2] - locs$y[j])^2) * 600
  })
  colnames(tmat) <- locs$label
  class(tmat) <- c("travel_mat", class(tmat))
  list(pop = pop, locs = locs, tmat = tmat)
}
