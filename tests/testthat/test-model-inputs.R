# prepare_data() must hand the C++ template matrices whose dimensions agree:
# TMB does not check them, and a mismatch crashes the R session.

test_that("prepare_data errors when the pixel count does not match pop_raster", {
  p <- make_small_problem()

  short <- p$tmat[1:200, ]
  class(short) <- class(p$tmat)
  expect_error(suppressMessages(prepare_data(short, p$pop, p$locs)),
               "200 pixels.*400 valid")

  dense  <- suppressMessages(initial_access_surface(p$tmat, sparse = FALSE))
  sparse <- suppressMessages(initial_access_surface(p$tmat, sparse = TRUE))
  expect_error(suppressMessages(prepare_data(dense[1:200, ], p$pop, p$locs)),
               "200 pixels.*400 valid")
  expect_error(suppressMessages(prepare_data(sparse[, 1:200], p$pop, p$locs)),
               "200 pixels.*400 valid")
})

test_that("sparse and dense access surfaces give the same fit", {
  skip_on_cran()
  skip_if_not_installed("INLA")
  p <- make_small_problem()

  fit <- function(sparse) {
    pmat <- suppressMessages(initial_access_surface(p$tmat, sparse = sparse))
    dat  <- suppressMessages(prepare_data(pmat, p$pop, p$locs))
    utils::capture.output(
      mod <- suppressMessages(catchment_model(dat, decay = "none", time = FALSE)))
    mod
  }
  dense  <- fit(FALSE)
  sparse <- fit(TRUE)

  expect_equal(catchment_populations(sparse), catchment_populations(dense))
  expect_equal(terra::values(get_prob_raster(sparse, "hf2")),
               terra::values(get_prob_raster(dense, "hf2")))
})
