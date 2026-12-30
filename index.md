# sta380package.example

An example R package for the STA380 project (Winter 2027). It simulates
from a bivariate Gaussian distribution using three introductory MCMC
methods:

- [`rbivariate.mh_ind()`](https://annahuynhly.github.io/sta380package.example/reference/rbivariate.mh_ind.md):
  independence Metropolis–Hastings,
- [`rbivariate.rwmh()`](https://annahuynhly.github.io/sta380package.example/reference/rbivariate.rwmh.md):
  random walk Metropolis–Hastings, and
- [`gibbs_sampler()`](https://annahuynhly.github.io/sta380package.example/reference/gibbs_sampler.md):
  the Gibbs sampler.

The website link is
[annahuynhly.github.io/sta380package.example/](https://github.com/annahuynhly/sta380package.example).

## Installation

You can install the development version from
[GitHub](https://github.com/annahuynhly/sta380package.example) with:

``` r

# install.packages("pak")
pak::pak("annahuynhly/sta380package.example")
```

## Example

``` r

library(sta380package.example)

rho <- 0.7
sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2)
sim <- gibbs_sampler(N = 1000, burn = 100, Y0 = c(0, 0),
                     sigma_matrix = sigma_matrix, mu_vec = c(0, 0))
colMeans(sim)
```

## Other folders

None of these folders are part of the package.

- `submissions/2027/` holds the example files for each project
  checkpoint: group formation, proposal, and basic implementation.
- `submissions/2026/` and `shiny-app/` are archived from a previous year
  of the course, when the project was an MCMC package with a Shiny app.
