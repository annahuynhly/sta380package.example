# tests.R
#
# Run from this folder with:
#   source("functions.R")
#   testthat::test_file("tests.R")

library(testthat)

rho <- 0.7
sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
mu_vec <- c(0, 0)
Y0 <- c(0, 0)

samplers <- list(
  mh_ind = rbivariate.mh_ind,
  rwmh = rbivariate.rwmh,
  gibbs = gibbs_sampler
)

for (name in names(samplers)) {
  sampler <- samplers[[name]]

  test_that(paste(name, "returns an Nx2 matrix"), {
    set.seed(1)
    sim <- sampler(N = 500, burn = 50, Y0 = Y0,
                   sigma_matrix = sigma_matrix, mu_vec = mu_vec)
    expect_true(is.matrix(sim))
    expect_equal(dim(sim), c(500, 2))
    expect_false(anyNA(sim))
  })

  test_that(paste(name, "matches the target distribution"), {
    set.seed(1)
    sim <- sampler(N = 20000, burn = 100, Y0 = Y0,
                   sigma_matrix = sigma_matrix, mu_vec = mu_vec)
    # Marginal means
    expect_equal(unname(colMeans(sim)), c(0, 0), tolerance = 0.1)
    # Marginal standard deviations
    expect_equal(unname(apply(sim, 2, sd)), c(1, 1), tolerance = 0.1)
    # Correlation between the two variables
    expect_equal(cor(sim[, 1], sim[, 2]), rho, tolerance = 0.1)
  })

  test_that(paste(name, "gives the same samples for the same seed"), {
    set.seed(10)
    a <- sampler(100, 10, Y0, sigma_matrix, mu_vec)
    set.seed(10)
    b <- sampler(100, 10, Y0, sigma_matrix, mu_vec)
    expect_identical(a, b)
  })
}

test_that("rwmh and Gibbs handle a non-standard mean and covariance", {
  sig <- matrix(c(4, -1, -1, 2), 2, 2)
  for (sampler in list(rbivariate.rwmh, gibbs_sampler)) {
    set.seed(2)
    sim <- sampler(20000, 200, c(3, -2), sig, c(3, -2))
    expect_equal(unname(colMeans(sim)), c(3, -2), tolerance = 0.15)
    expect_equal(unname(apply(sim, 2, var)), c(4, 2), tolerance = 0.15)
  }
})
