<<<<<<< HEAD
# sta380package.example

<!-- badges: start -->
<!-- badges: end -->

An example R package for the STA380 project (Winter 2027). It simulates from a 
bivariate Gaussian distribution using three introductory MCMC methods:

- `rbivariate.mh_ind()`: independence Metropolis–Hastings,
- `rbivariate.rwmh()`: random walk Metropolis–Hastings, and
- `gibbs_sampler()`: the Gibbs sampler.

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

- `submissions/2027/` holds the example files for each project checkpoint: group formation, proposal, and basic implementation.
- `submissions/2026/` and `shiny-app/` are archived from a previous year of the course, when the project was an MCMC package with a Shiny app.
=======
This package is an example for educational purposes only.

You can download the contents of this `R` package using
```
remotes::install_github("annahuynhly/sta380package.example")
```

Feel free to use the following to view documentation for the functions:
- `??sta380package.example::rbivariate.mh_ind`
- `??sta380package.example::rbivariate.rwmh`
- `??sta380package.example::gibbs_sampler`
>>>>>>> 98c45ea55771da9d3a6ec63849a77f1855cb332f
