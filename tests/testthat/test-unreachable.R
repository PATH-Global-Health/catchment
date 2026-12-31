# NA travel times mean "no route". An unreachable facility must get no weight.

.tt <- function(...) {
  m <- rbind(...)
  colnames(m) <- c("A", "B", "C")
  class(m) <- c("travel_mat", class(m))
  m
}

test_that("unreachable facilities get no weight", {
  tmat <- .tt(c(NA, 350, 400),     # everything reachable is over the threshold
              c(NA,  20,  40),
              c(20,  30,  40))
  p <- suppressMessages(initial_access_surface(tmat, sparse = FALSE))

  expect_equal(unname(p[1, ]), c(0, 1, 0))         # nearest reachable facility
  expect_equal(unname(p[2, ]), c(0, 0.8, 0.2))     # 1/20^2 : 1/40^2
  expect_true(all(p[3, ] > 0))
  expect_equal(unname(rowSums(p)), rep(1, 3))

  # the same holds with the threshold off and with a facility limit
  p <- suppressMessages(initial_access_surface(tmat, force_threshold = NA,
                                               sparse = FALSE))
  expect_equal(unname(p[1:2, "A"]), c(0, 0))
  p <- suppressMessages(initial_access_surface(tmat, n_fac_limit = 1,
                                               sparse = FALSE))
  expect_equal(unname(p), rbind(c(0, 1, 0), c(0, 1, 0), c(1, 0, 0)))
})

test_that("the C++ travel template drops unreachable facilities", {
  tmat <- .tt(c(NA, 350, 400), c(NA, 20, 40))
  expect_equal(unname(as.matrix(.build_travel_sparse(tmat))),
               cbind(c(0, 350, 0), c(0, 20, 40)))
})

test_that("pixels with no reachable facility are shared equally, with a warning", {
  tmat <- .tt(c(NA, NA, NA), c(20, 30, 40))
  expect_warning(
    p <- suppressMessages(initial_access_surface(tmat, n_fac_limit = 2,
                                                 sparse = FALSE)),
    "1 of 2 pixels")
  expect_equal(unname(p[1, ]), rep(1 / 3, 3))

  # equal stored times, so every decay shape also shares the pixel equally
  tt <- as.matrix(.build_travel_sparse(tmat, n_fac_limit = 2))
  expect_true(all(tt[, 1] > 0))
  expect_length(unique(tt[, 1]), 1)
})

test_that("a travel matrix with no finite times is an error", {
  expect_error(suppressMessages(initial_access_surface(.tt(rep(NA_real_, 3)))),
               "no finite")
})

test_that("prepare_data warns once about unreachable pixels", {
  p <- make_small_problem()
  p$tmat[1:3, ] <- NA
  w <- testthat::capture_warnings(
    suppressMessages(prepare_data(p$tmat, p$pop, p$locs)))
  expect_length(grep("3 of 400 pixels", w), 1)
})
