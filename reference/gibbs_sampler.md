# A Gibbs sampler for generating the bivariate Gaussian distribution.

A Gibbs sampler for generating the bivariate Gaussian distribution.

## Usage

``` r
gibbs_sampler(N, burn, Y0, sigma_matrix, mu_vec)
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

an Nx2 matrix (columns `X` and `Y`) of samples generated using the Gibbs
sampler.

## Examples

``` r
set.seed(1)
rho <- 0.7
sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
mu_vec <- c(0, 0)
sim <- gibbs_sampler(N = 1000, burn = 100, Y0 = c(0, 0),
                     sigma_matrix = sigma_matrix, mu_vec = mu_vec)
colMeans(sim)
#>           X           Y 
#> -0.06809574 -0.04011320 
```
