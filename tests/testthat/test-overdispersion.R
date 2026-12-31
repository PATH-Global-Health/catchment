# The negative binomial is parameterised by its size phi: var = mu + mu^2 / phi.

# Minimal stand-in for a fitted model, so these tests need neither INLA nor a fit.
.fake_fit <- function(mu, observed, family = "poisson", phi = NULL) {
  structure(list(
    obj    = list(report = function(...) list(case_hf = mu)),
    fit    = list(par = c(log_nb_phi = if (is.null(phi)) NA else log(phi))),
    family = family,
    data   = list(weights = observed,
                  which_not_NA = as.numeric(!is.na(observed)),
                  loc_labels = paste0("hf", seq_along(mu)))
  ), class = c("catchment_fit", "list"))
}

test_that("the C++ negative-binomial likelihood matches dnbinom(size = phi)", {
  skip_on_cran()
  skip_if_not_installed("INLA")
  p   <- make_small_problem()
  dat <- suppressMessages(prepare_data(p$tmat, p$pop, p$locs))
  utils::capture.output(obj <- make_model_object(dat, family = "nb"))

  par <- obj$env$par
  par["beta_0"] <- -4
  mu  <- obj$report(par)$case_hf
  nll <- function(phi) {
    par["log_nb_phi"] <- log(phi)
    obj$env$f(par)
  }
  expected <- function(phi) {
    -sum(stats::dnbinom(dat$weights, size = phi, mu = mu, log = TRUE)) -
      stats::dnorm(log(phi), 2, 1, log = TRUE)
  }
  # only the likelihood and the phi prior depend on phi
  expect_equal(nll(5) - nll(50), expected(5) - expected(50), tolerance = 1e-6)
})

test_that("the negative binomial approaches the Poisson as phi grows", {
  skip_on_cran()
  skip_if_not_installed("INLA")
  p   <- make_small_problem()
  dat <- suppressMessages(prepare_data(p$tmat, p$pop, p$locs))
  nll <- function(family) {
    utils::capture.output(obj <- make_model_object(dat, family = family))
    par <- obj$env$par
    par["beta_0"] <- -4
    par["log_nb_phi"] <- log(1e7)
    prior <- if (family == "nb") stats::dnorm(log(1e7), 2, 1, log = TRUE) else 0
    if (family == "poisson") par <- par[names(par) != "log_nb_phi"]
    obj$env$f(par) + prior
  }
  expect_equal(nll("nb"), nll("poisson"), tolerance = 1e-3)
})

test_that("posterior_predict draws have variance mu + mu^2 / phi", {
  mu   <- c(100, 1000)
  yrep <- posterior_predict(.fake_fit(mu, mu, "nb", phi = 5), nsim = 20000,
                            seed = 1)
  expect_equal(unname(colMeans(yrep)), mu, tolerance = 0.05)
  expect_equal(unname(apply(yrep, 2, var)), mu + mu^2 / 5, tolerance = 0.1)
})

test_that("pp_check dispersion responds to the observed counts", {
  set.seed(1)
  mu   <- runif(200, 100, 1000)
  disp <- function(y, ...) {
    pp_check(.fake_fit(mu, y, ...), seed = 1, plot = FALSE)$dispersion
  }
  y_pois <- rpois(200, mu)
  y_nb   <- rnbinom(200, mu = mu, size = 5)

  expect_equal(disp(y_pois), 1, tolerance = 0.3)
  expect_gt(disp(y_nb), 20)                          # Poisson fit, NB data
  expect_equal(disp(y_nb, family = "nb", phi = 5), 1, tolerance = 0.3)
  # facilities with no count are ignored
  y_pois[1:5] <- NA
  expect_true(is.finite(disp(y_pois)))
})
