rho <- 0.7
sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
mu_vec <- c(0, 0)
Y0 <- c(0, 0)

# getting a list of the three MCMC functions
samplers <- list(
  mh_ind = rbivariate.mh_ind,
  rwmh = rbivariate.rwmh,
  gibbs = gibbs_sampler
)

for (name in names(samplers)) {
  sampler <- samplers[[name]]

  test_that(paste(name, "matches the target distribution"), {
    set.seed(1)
    # note: sampler here is either rbivariate.mh_ind,
    # rbivariate.rwmh or gibbs_sampler
    sim <- sampler(N = 20000, burn = 100, Y0 = Y0,
                   sigma_matrix = sigma_matrix, mu_vec = mu_vec)
    expect_equal(dim(sim), c(20000, 2))
    expect_equal(unname(colMeans(sim)), c(0, 0), tolerance = 0.1)
    expect_equal(unname(apply(sim, 2, sd)), c(1, 1), tolerance = 0.1)
    expect_equal(cor(sim[, 1], sim[, 2]), rho, tolerance = 0.1)
  })

  test_that(paste(name, "handles zero burn-in and a single sample"), {
    set.seed(1)
    expect_equal(nrow(sampler(10, 0, Y0, sigma_matrix, mu_vec)), 10)
    one <- sampler(1, 0, Y0, sigma_matrix, mu_vec)
    expect_equal(dim(one), c(1, 2))
  })

  if (name != "mh_ind") {
    # The independence sampler's proposal is fixed at N(0, I)
    test_that(paste(name, "respects a non-zero mean and covariance"), {
      set.seed(2)
      sig <- matrix(c(4, -1, -1, 2), 2, 2)
      sim <- sampler(20000, 200, c(3, -2), sig, c(3, -2))
      expect_equal(unname(colMeans(sim)), c(3, -2), tolerance = 0.15)
      expect_equal(unname(apply(sim, 2, var)), c(4, 2), tolerance = 0.15)
    })
  }

  # order of inputs: N,burn,Y0,sigma_matrix,mu_vec
  test_that(paste(name, "rejects invalid inputs"), {
    expect_error(sampler("a", 10, Y0, sigma_matrix, mu_vec), "`N`")
    expect_error(sampler(-5, 10, Y0, sigma_matrix, mu_vec), "`N`")
    expect_error(sampler(2.5, 10, Y0, sigma_matrix, mu_vec), "`N`")
    expect_error(sampler(NA_real_, 10, Y0, sigma_matrix, mu_vec), "`N`")
    expect_error(sampler(c(10, 20), 10, Y0, sigma_matrix, mu_vec), "`N`")
    expect_error(sampler(10, -1, Y0, sigma_matrix, mu_vec), "`burn`")
    expect_error(sampler(10, "a", Y0, sigma_matrix, mu_vec), "`burn`")
    expect_error(sampler(10, 1.5, Y0, sigma_matrix, mu_vec), "`burn`")
    expect_error(sampler(10, 10, "a", sigma_matrix, mu_vec), "`Y0`")
    expect_error(sampler(10, 10, c(0, 0, 0), sigma_matrix, mu_vec), "`Y0`")
    expect_error(sampler(10, 10, c(0, NA), sigma_matrix, mu_vec), "`Y0`")
    expect_error(sampler(10, 10, c(0, Inf), sigma_matrix, mu_vec), "`Y0`")
    expect_error(sampler(10, 10, Y0, sigma_matrix, c(0, 0, 0)), "`mu_vec`")
    expect_error(sampler(10, 10, Y0, sigma_matrix, c(NA, 0)), "`mu_vec`")
    expect_error(sampler(10, 10, Y0, sigma_matrix, "a"), "`mu_vec`")
    expect_error(sampler(10, 10, Y0, c(1, 0, 0, 1), mu_vec), "`sigma_matrix`")
    expect_error(sampler(10, 10, Y0, diag(3), mu_vec), "`sigma_matrix`")
    expect_error(sampler(10, 10, Y0, matrix(c(1, NA, NA, 1), 2), mu_vec),
                 "`sigma_matrix`")
    expect_error(sampler(10, 10, Y0, matrix(c(1, 0.5, 0.2, 1), 2), mu_vec),
                 "symmetric")
    expect_error(sampler(10, 10, Y0, matrix(c(1, 2, 2, 1), 2), mu_vec),
                 "positive definite")
    expect_error(sampler(10, 10, Y0, matrix(c(-1, 0, 0, 1), 2), mu_vec),
                 "positive definite")
  })
}
