# functions.R
#
# Three introductory MCMC samplers for the bivariate Gaussian distribution.
#
# Note on external packages: the samplers themselves (the proposals, the
# acceptance-rejection steps and the Gibbs updates) are written from scratch in
# base R. The one exception is `mvtnorm::dmvnorm()`, which evaluates the target
# bivariate Gaussian density in the two Metropolis-Hastings samplers. We keep it
# because the density is only used to *evaluate* the target, not to
# generate any of the samples.

#' An independence Metropolis-Hastings algorithm for generating the
#' bivariate Gaussian distribution.
#' @description This uses the bivariate standard Gaussian as
#' the proposal distribution.
#' @param N represents the number of samples to retain after discarding the
#' number of burn-in samples.
#' @param burn number of initial samples to discard as burn-in, to reduce the
#' dependence from the starting state.
#' @param Y0 represents the initial state of the MCMC chain: a numeric vector
#' of length 2.
#' @param sigma_matrix a 2x2 positive definite covariance matrix of the
#' target bivariate Gaussian distribution from which we want to sample.
#' @param mu_vec a vector of size 2 that represents the means of the
#' target bivariate Gaussian distribution from which we want to sample.
#' @return an Nx2 matrix of samples generated using the independence
#' Metropolis-Hastings algorithm.
#' @examples
#' set.seed(1)
#' rho <- 0.7
#' sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
#' mu_vec <- c(0, 0)
#' sim <- rbivariate.mh_ind(N = 1000, burn = 100, Y0 = c(0, 0),
#'                          sigma_matrix = sigma_matrix, mu_vec = mu_vec)
#' colMeans(sim)
#' @importFrom stats rnorm runif dnorm
#' @export
rbivariate.mh_ind <- function(N, burn, Y0, sigma_matrix, mu_vec) {
  V1 <- rnorm(N + burn)
  V2 <- rnorm(N + burn)
  U <- runif(N + burn)
  Y <- matrix(NA, nrow = N + burn + 1, ncol = 2)
  Y[1, ] <- Y0
  for (t in 1:(N + burn)) {
    Yt <- Y[t, ]
    Vt <- c(V1[t], V2[t])

    # Calculating the acceptance probability
    qV  <- dnorm(Vt[1]) * dnorm(Vt[2])
    qY  <- dnorm(Yt[1]) * dnorm(Yt[2])
    piV <- mvtnorm::dmvnorm(Vt, mean = mu_vec, sigma = sigma_matrix)
    piY <- mvtnorm::dmvnorm(Yt, mean = mu_vec, sigma = sigma_matrix)

    pt <- min(1, (piV * qY) / (piY * qV))  # acceptance prob
    # The acceptance-rejection portion
    if (U[t] < pt) {
      Y[t + 1, ] <- Vt
    } else {
      Y[t + 1, ] <- Yt
    }
  }
  Y[-(1:(burn + 1)), , drop = FALSE]
}

#' A random walk Metropolis-Hastings algorithm for generating the
#' bivariate Gaussian distribution.
#' @description Here, the proposal distribution is a random
#' walk with independent Gaussian increments whose variances are taken from the
#' diagonal of the 2x2 positive definite covariance matrix.
#' @inheritParams rbivariate.mh_ind
#' @return an Nx2 matrix of samples generated using the random walk
#' Metropolis-Hastings algorithm.
#' @examples
#' set.seed(1)
#' rho <- 0.7
#' sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
#' mu_vec <- c(0, 0)
#' sim <- rbivariate.rwmh(N = 1000, burn = 100, Y0 = c(0, 0),
#'                        sigma_matrix = sigma_matrix, mu_vec = mu_vec)
#' colMeans(sim)
#' @importFrom stats rnorm runif
#' @export
rbivariate.rwmh <- function(N, burn, Y0, sigma_matrix, mu_vec) {
  Z1 <- rnorm(N + burn, 0, sqrt(sigma_matrix[1, 1]))
  Z2 <- rnorm(N + burn, 0, sqrt(sigma_matrix[2, 2]))
  U <- runif(N + burn)
  Y <- matrix(NA, nrow = N + burn + 1, ncol = 2)
  Y[1, ] <- Y0
  for (t in 1:(N + burn)) {
    Yt <- Y[t, ]
    Vt <- c(Yt[1] + Z1[t], Yt[2] + Z2[t])
    # Calculating the acceptance probability
    num <- mvtnorm::dmvnorm(Vt, mean = mu_vec, sigma = sigma_matrix)
    denom <- mvtnorm::dmvnorm(Yt, mean = mu_vec, sigma = sigma_matrix)
    pt <- min(1, num / denom)
    # The acceptance-rejection portion
    if (U[t] < pt) {
      Y[t + 1, ] <- Vt
    } else {
      Y[t + 1, ] <- Yt
    }
  }
  Y[-(1:(burn + 1)), , drop = FALSE]
}

#' A Gibbs sampler for generating the bivariate Gaussian distribution.
#' @inheritParams rbivariate.mh_ind
#' @return an Nx2 matrix (columns `X` and `Y`) of samples generated using the
#' Gibbs sampler.
#' @examples
#' set.seed(1)
#' rho <- 0.7
#' sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
#' mu_vec <- c(0, 0)
#' sim <- gibbs_sampler(N = 1000, burn = 100, Y0 = c(0, 0),
#'                      sigma_matrix = sigma_matrix, mu_vec = mu_vec)
#' colMeans(sim)
#' @importFrom stats rnorm
#' @export
gibbs_sampler <- function(N, burn, Y0, sigma_matrix, mu_vec) {
  sigX <- sqrt(sigma_matrix[1, 1])
  sigY <- sqrt(sigma_matrix[2, 2])
  rho <- sigma_matrix[1, 2] / (sigX * sigY)
  muX <- mu_vec[1]
  muY <- mu_vec[2]

  coef_X <- rho * (sigX / sigY)
  coef_Y <- rho * (sigY / sigX)
  sd_X <- sqrt(sigX^2 * (1 - rho^2))
  sd_Y <- sqrt(sigY^2 * (1 - rho^2))

  X <- Y <- rep(NA, N + burn + 1)
  X[1] <- Y0[1]
  Y[1] <- Y0[2]

  for (t in 2:(N + burn + 1)) {
    X[t] <- rnorm(1, mean = muX + coef_X * (Y[t - 1] - muY), sd = sd_X)
    Y[t] <- rnorm(1, mean = muY + coef_Y * (X[t] - muX), sd = sd_Y)
  }

  keep <- -(1:(burn + 1))
  cbind(X = X[keep], Y = Y[keep])
}
