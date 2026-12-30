# Profiling the Samplers

This article profiles the three samplers in `sta380package.example`
using `profvis` (Wickham et al. 2024). We load the package with
`load_all()` rather than
[`library()`](https://rdrr.io/r/base/library.html) so that `profvis` can
show the source lines of our own functions.

``` r

pkgload::load_all("../..")
#> ℹ Loading sta380package.example
```

## Profile

The examples below match the vignette: the bivariate Gaussian with
$`\mu_1 = \mu_2 = 0`$, $`\sigma_1 = \sigma_2 = 1`$ and $`\rho = 0.7`$.

``` r

profvis::profvis({
  set.seed(1)
  N <- 20000
  burn <- 100
  rho <- 0.7
  sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
  mu_vec <- c(0, 0)
  Y0 <- c(0, 0)
  sim1 <- rbivariate.mh_ind(N, burn, Y0, sigma_matrix, mu_vec)
  sim2 <- rbivariate.rwmh(N, burn, Y0, sigma_matrix, mu_vec)
  sim3 <- gibbs_sampler(N, burn, Y0, sigma_matrix, mu_vec)
})
```

## Discussion

In the graph and data tab above, almost all of the time is spent in the
two Metropolis–Hastings samplers, and within them almost all of it is
spent on the lines that call
[`mvtnorm::dmvnorm()`](https://rdrr.io/pkg/mvtnorm/man/Mvnorm.html) (two
calls per iteration, one for the proposal and one for the current
state).

The Gibbs sampler is quicker because each iteration only draws two
Gaussian variates. Timed separately with $`N = 20000`$ and 100 burn-in
draws, the three samplers take roughly 2380 ms (independence MH), 2250
ms (random walk MH) and 30 ms (Gibbs) my laptop (MacBook Air M1); exact
times vary by machine.

The algorithm could be improved for speed. However, I kept the loops in
the original form of how MCMC algorithms are taught for clarity.

One change to improve the independence sampler is to call `dmvnorm()` at
once on all proposals before the loop.

Genz, Alan, and Frank Bretz. 2009. *Computation of Multivariate Normal
and t Probabilities*. Lecture Notes in Statistics. Springer-Verlag.

R Core Team. 2026. *R: A Language and Environment for Statistical
Computing*. R Foundation for Statistical Computing.
<https://doi.org/10.32614/R.manuals>.

Voss, Jochen. 2013. *An Introduction to Statistical Computing: A
Simulation-Based Approach*. John Wiley & Sons.

Wickham, Hadley. 2011. “Testthat: Get Started with Testing.” *The R
Journal* 3: 5–10. <https://journal.r-project.org/articles/RJ-2011-002/>.

Wickham, Hadley, Winston Chang, Javier Luraschi, and Timothy Mastny.
2024. *Profvis: Interactive Visualizations for Profiling r Code*.
<https://doi.org/10.32614/CRAN.package.profvis>.
