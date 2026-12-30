# A random walk Metropolis-Hastings algorithm for generating the bivariate Gaussian distribution.

Here, the proposal distribution is a random walk with independent
Gaussian increments whose variances are taken from the diagonal of the
2x2 positive definite covariance matrix.

## Usage

``` r
rbivariate.rwmh(N, burn, Y0, sigma_matrix, mu_vec)
```

## Arguments

- N:

  represents the number of samples to retain after discarding the number
  of burn-in samples.

- burn:

  number of initial samples to discard as burn-in, to reduce the
  dependence from the starting state.

- Y0:

  represents the initial state of the MCMC chain: a numeric vector of
  length 2.

- sigma_matrix:

  a 2x2 positive definite covariance matrix of the target bivariate
  Gaussian distribution from which we want to sample.

- mu_vec:

  a vector of size 2 that represents the means of the target bivariate
  Gaussian distribution from which we want to sample.

## Value

an Nx2 matrix of samples generated using the random walk
Metropolis-Hastings algorithm.

## Examples

``` r
set.seed(1)
rho <- 0.7
sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
mu_vec <- c(0, 0)
sim <- rbivariate.rwmh(N = 1000, burn = 100, Y0 = c(0, 0),
                       sigma_matrix = sigma_matrix, mu_vec = mu_vec)
colMeans(sim)
#> [1] -0.09059044 -0.09508524
```
