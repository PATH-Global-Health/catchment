# exp(-d / tau) and d^-a underflow to 0 for long travel times. A pixel whose only
# facility is far away must still be allocated to it, not become 0 / 0.

.remote_travel <- function(dat) {
  ts <- as.matrix(dat$travel_sparse)
  ts[, 1] <- 0
  ts[1, 1] <- 3000
  dat$travel_sparse <- Matrix::Matrix(ts, sparse = TRUE)
  dat
}

test_that(".reconstruct_probs is finite for remote pixels and steep decay", {
  ts <- Matrix::Matrix(rbind(c(3000, 10), c(0, 20)), sparse = TRUE)
  probs <- function(decay, dpar) {
    .reconstruct_probs(list(
      obj = list(env = list(last.par.best = c(log_hf_mass = 0, log_hf_mass = 0))),
      decay = decay, decay_param = dpar, data = list(travel_sparse = ts)))
  }
  e <- probs("exponential", 3)
  expect_equal(e[1, ], c(1, 0))
  expect_equal(e[2, ], c(1, exp(-10 / 3)) / (1 + exp(-10 / 3)))
  pw <- probs("power", 100)
  expect_equal(pw[1, ], c(1, 0))
  expect_equal(pw[2, ], c(1, 2^-100))
})

test_that("the C++ objective and gradient are finite for remote pixels", {
  skip_on_cran()
  skip_if_not_installed("INLA")
  p   <- make_small_problem()
  dat <- .remote_travel(suppressMessages(prepare_data(p$tmat, p$pop, p$locs)))

  steep <- c(exponential = 3, power = 100)
  for (decay in names(steep)) {
    utils::capture.output(obj <- make_model_object(dat, decay = decay))
    par <- obj$env$par
    par["log_decay"] <- log(steep[[decay]])
    expect_true(is.finite(obj$env$f(par)), label = paste(decay, "objective"))
    expect_true(all(is.finite(obj$env$f(par, order = 1))),
                label = paste(decay, "gradient"))
    expect_equal(sum(obj$report(par)$pop_hf), sum(dat$pop_vec))
  }
})
