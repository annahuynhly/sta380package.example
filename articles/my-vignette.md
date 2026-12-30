# Example Vignette

``` r

library(sta380package.example)
```

## Statistical Concepts Explained

Markov chain Monte Carlo (MCMC) methods draw samples from a *target
distribution* by simulating a Markov chain whose stationary distribution
is that target. “Monte Carlo” refers to any method that relies on random
simulation.

Many MCMC methods exist. This package implements three: independent
Metropolis–Hastings (MH), random walk MH, and the Gibbs sampler. Here
the target is a bivariate Gaussian distribution.

### Metropolis–Hastings

Metropolis–Hastings algorithms are essentially a Markov chain version of
the accept/reject algorithm.

Let $`f`$ be the target density and $`g(y \mid x)`$ a proposal density,
meaning the density used to suggest a new value $`y`$ when the chain is
at $`x`$. Choose a starting value $`X^{(0)}`$. Then, for
$`t = 1, 2, \dots`$:

1.  Generate a candidate $`Y`$ from $`g(\cdot \mid X^{(t-1)})`$.

2.  Generate $`U \sim \text{Uniform}(0, 1)`$.

3.  Set $`X^{(t)} = Y`$ (accept) if

    ``` math
    U \leq \min\left\{1, \frac{f(Y) \, g(X^{(t-1)} \mid Y)}{f(X^{(t-1)}) \, g(Y \mid X^{(t-1)})}\right\},
    ```

    and otherwise set $`X^{(t)} = X^{(t-1)}`$ (reject).

#### Independent Metropolis–Hastings

The proposal ignores the current state, so $`g(y \mid x) = g(y)`$ and
the ratio becomes

``` math
\frac{f(Y) \, g(X^{(t-1)})}{f(X^{(t-1)}) \, g(Y)}.
```

Our function uses a bivariate standard Gaussian for $`g`$.

#### Random Walk Metropolis–Hastings

The candidate is a random step from the current state,
$`Y = X^{(t-1)} + Z`$, where $`Z`$ has density $`g_Z`$. This gives
$`g(y \mid x) = g_Z(y - x)`$. If $`g_Z`$ is symmetric about $`0`$, then
$`g(y \mid x) = g(x \mid y)`$, the proposal densities cancel, and the
ratio becomes

``` math
\frac{f(Y)}{f(X^{(t-1)})}.
```

Our function draws the two components of $`Z`$ independently, with
$`Z_j \sim N(0, \sigma_j^2)`$.

### Gibbs Sampler

The Gibbs sampler targets a random vector
$`\mathbf{X} = (X_1, \dots, X_d)`$ by updating one component at a time
from its *full conditional* density $`f_j(x_j \mid \mathbf{x}_{-j})`$,
where $`\mathbf{x}_{-j}`$ contains every component except the $`j`$th.
We must be able to sample from each of these densities.

Choose a starting value $`\mathbf{X}^{(0)}`$. Then, for
$`t = 1, 2, \dots`$, generate in order

``` math
\begin{aligned}
X_1^{(t)} &\sim f_1(\cdot \mid X_2^{(t-1)}, \dots, X_d^{(t-1)}), \\
X_2^{(t)} &\sim f_2(\cdot \mid X_1^{(t)}, X_3^{(t-1)}, \dots, X_d^{(t-1)}), \\
&\;\;\vdots \\
X_d^{(t)} &\sim f_d(\cdot \mid X_1^{(t)}, \dots, X_{d-1}^{(t)}).
\end{aligned}
```

Each update conditions on the most recent value of every other
component.

For our bivariate Gaussian with correlation $`\rho`$, the full
conditionals are

``` math
\begin{aligned}
X_1 \mid X_2 = x_2 &\sim N\left(\mu_1 + \rho \frac{\sigma_1}{\sigma_2}(x_2 - \mu_2), \; \sigma_1^2 (1 - \rho^2)\right), \\
X_2 \mid X_1 = x_1 &\sim N\left(\mu_2 + \rho \frac{\sigma_2}{\sigma_1}(x_1 - \mu_1), \; \sigma_2^2 (1 - \rho^2)\right).
\end{aligned}
```
The Gibbs sampler is a special case of MH. To update component $`j`$, we
propose $`\mathbf{y} = (y_j, \mathbf{x}_{-j})`$ from the current state
$`\mathbf{x} = (x_j, \mathbf{x}_{-j})`$ using the full conditional,
$`g(\mathbf{y} \mid \mathbf{x}) = f_j(y_j \mid \mathbf{x}_{-j})`$. The
target factors as
$`f(\mathbf{x}) = f_j(x_j \mid \mathbf{x}_{-j}) \, f_{-j}(\mathbf{x}_{-j})`$,
where $`f_{-j}`$ is the marginal density of the other components. The MH
ratio is therefore

``` math
\frac{f(\mathbf{y}) \, g(\mathbf{x} \mid \mathbf{y})}{f(\mathbf{x}) \, g(\mathbf{y} \mid \mathbf{x})}
= \frac{f_j(y_j \mid \mathbf{x}_{-j}) \, f_{-j}(\mathbf{x}_{-j}) \, f_j(x_j \mid \mathbf{x}_{-j})}{f_j(x_j \mid \mathbf{x}_{-j}) \, f_{-j}(\mathbf{x}_{-j}) \, f_j(y_j \mid \mathbf{x}_{-j})}
= 1.
```

Every candidate is accepted, so the algorithm needs no accept/reject
step.

### Generating Samples

``` r

set.seed(1)
N <- 10000
burn <- 100
rho <- 0.7
sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
mu_vec <- c(0, 0)
Y0 <- c(0, 0)
sim_attempt1 = rbivariate.mh_ind(N, burn, Y0, sigma_matrix, mu_vec)
```

### Scatterplot

``` r

par(mfcol=c(1,1))
plot(sim_attempt1[,1], sim_attempt1[,2],
     xlab = "Variable 1",
     ylab = "Variable 2",
     main = "Scatter plot of the simulated bivariate Gaussian samples obtained 
     via the independence Metropolis–Hastings algorithm.")
```

![](my-vignette_files/figure-html/unnamed-chunk-3-1.png)

### Checking Gaussian Assumptions

``` r

par(mfcol=c(2,2))
xx = seq(-4,4,by=0.01)
hist(sim_attempt1[,1], breaks=100, freq=FALSE, 
     main = "Histogram of Variable 1",
     xlab = "Variable 1",
     col = "#6699FF", border = "white")
lines(xx, dnorm(xx), col="red", lwd = 2, lty = 2)
qqnorm(sim_attempt1[,1], main = "Gaussian Q–Q Plot for Variable 1",
       col = "#6699FF")
qqline(sim_attempt1[,1], col="red", lwd = 2, lty = 2)

hist(sim_attempt1[,2], breaks=100, freq=FALSE,
     main = "Histogram of Variable 2",
     xlab = "Variable 2",
     col = "#05DEB2", border = "white")
lines(xx, dnorm(xx), col="red", lwd = 2, lty = 2)
qqnorm(sim_attempt1[,2], main = "Gaussian Q–Q Plot for Variable 2",
       col = "#05DEB2")
qqline(sim_attempt1[,2], col="red", lwd = 2, lty = 2)
```

![](my-vignette_files/figure-html/unnamed-chunk-4-1.png)

## Random Walk Metropolis–Hastings

### Generating Samples

``` r

set.seed(1)
N <- 10000
burn <- 100
rho <- 0.7
sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
mu_vec <- c(0, 0)
Y0 <- c(0, 0)
sim_attempt2 <- rbivariate.rwmh(N, burn, Y0, sigma_matrix, mu_vec)
```

### Scatterplot

``` r

par(mfcol=c(1,1))
plot(sim_attempt2[,1], sim_attempt2[,2],
     xlab = "Variable 1",
     ylab = "Variable 2",
     main = "Scatter plot of the simulated bivariate Gaussian samples obtained 
     via the Random Walk Metropolis–Hastings algorithm.")
```

![](my-vignette_files/figure-html/unnamed-chunk-6-1.png)

### Checking Gaussian Assumptions

``` r

par(mfcol=c(2,2))
xx = seq(-4,4,by=0.01)
hist(sim_attempt2[,1], breaks=100, freq=FALSE, 
     main = "Histogram of Variable 1",
     xlab = "Variable 1",
     col = "#6699FF", border = "white")
lines(xx, dnorm(xx), col="red", lwd = 2, lty = 2)
qqnorm(sim_attempt2[,1], main = "Gaussian Q–Q Plot for Variable 1",
       col = "#6699FF")
qqline(sim_attempt2[,1], col="red", lwd = 2, lty = 2)

hist(sim_attempt2[,2], breaks=100, freq=FALSE,
     main = "Histogram of Variable 2",
     xlab = "Variable 2",
     col = "#05DEB2", border = "white")
lines(xx, dnorm(xx), col="red", lwd = 2, lty = 2)
qqnorm(sim_attempt2[,2], main = "Gaussian Q–Q Plot for Variable 2",
       col = "#05DEB2")
qqline(sim_attempt2[,2], col="red", lwd = 2, lty = 2)
```

![](my-vignette_files/figure-html/unnamed-chunk-7-1.png)

## Gibbs Sampler

### Generating Samples

``` r

set.seed(1)
N <- 10000
burn <- 100
rho <- 0.7
sigma_matrix <- matrix(c(1, rho, rho, 1), nrow = 2, ncol = 2)
mu_vec <- c(0, 0)
Y0 <- c(0, 0)
sim_attempt3 <- gibbs_sampler(N, burn, Y0, sigma_matrix, mu_vec)
```

### Scatterplot

``` r

par(mfcol=c(1,1))
plot(sim_attempt3[,1], sim_attempt3[,2],
     xlab = "Variable 1",
     ylab = "Variable 2",
     main = "Scatter plot of the simulated bivariate Gaussian samples obtained 
     via the Gibbs sampler.")
```

![](my-vignette_files/figure-html/unnamed-chunk-9-1.png)

### Checking Gaussian Assumptions

``` r

par(mfcol=c(2,2))
xx = seq(-4,4,by=0.01)
hist(sim_attempt3[,1], breaks=100, freq=FALSE, 
     main = "Histogram of Variable 1",
     xlab = "Variable 1",
     col = "#6699FF", border = "white")
lines(xx, dnorm(xx), col="red", lwd = 2, lty = 2)
qqnorm(sim_attempt3[,1], main = "Gaussian Q–Q Plot for Variable 1",
       col = "#6699FF")
qqline(sim_attempt3[,1], col="red", lwd = 2, lty = 2)

hist(sim_attempt3[,2], breaks=100, freq=FALSE,
     main = "Histogram of Variable 2",
     xlab = "Variable 2",
     col = "#05DEB2", border = "white")
lines(xx, dnorm(xx), col="red", lwd = 2, lty = 2)
qqnorm(sim_attempt3[,2], main = "Gaussian Q–Q Plot for Variable 2",
       col = "#05DEB2")
qqline(sim_attempt3[,2], col="red", lwd = 2, lty = 2)
```

![](my-vignette_files/figure-html/unnamed-chunk-10-1.png)

## Comparison of All Three

Looking at the results from all three samples, it appears that the Gibbs
sampler gives the closest result to what we tried to simulate (although
this has not been statistically verified.)

``` r

sims <- list(sim_attempt1, sim_attempt2, sim_attempt3)

# Means
sapply(sims, function(m) mean(m[,1]))
#> [1] -0.009663456  0.026183222 -0.015361894

# Standard Deviations
sapply(sims, function(m) sd(m[,1]))
#> [1] 0.9839124 0.9782859 1.0027028

# Correlations
sapply(sims, function(m) cor(m[,1], m[,2]))
#> [1] 0.6860910 0.6916874 0.7009409
```

## Generative AI Statement

Claude Code (Anthropic) was used to double check issues within the
package, and helped write tests to achieve 100% coverage.

## Bibliography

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
