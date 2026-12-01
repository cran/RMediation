# RMediation <img src="man/figures/logo.png" align="right" height="139" alt="RMediation website" />

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/RMediation)](https://CRAN.R-project.org/package=RMediation)
[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![R-CMD-check](https://github.com/data-wise/rmediation/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/data-wise/rmediation/actions/workflows/R-CMD-check.yaml)
[![Website](https://github.com/data-wise/rmediation/actions/workflows/pkgdown.yaml/badge.svg)](https://data-wise.github.io/rmediation/)
[![R-hub](https://github.com/data-wise/rmediation/actions/workflows/rhub.yaml/badge.svg)](https://github.com/data-wise/rmediation/actions/workflows/rhub.yaml)
[![Codecov](https://codecov.io/gh/data-wise/rmediation/graph/badge.svg)](https://app.codecov.io/gh/data-wise/rmediation)
[![r-universe](https://data-wise.r-universe.dev/badges/RMediation)](https://data-wise.r-universe.dev/RMediation)
<!-- badges: end -->

<div class="home-hero">

**RMediation** computes confidence intervals for indirect effects in mediation analysis. It uses the exact distribution of the product of regression coefficients, Monte Carlo sampling and MBCO tests, instead of the normal-theory (Sobel) interval, which is often inaccurate because the product of two normals is not normal.

[Getting started](https://data-wise.github.io/rmediation/articles/getting-started.html)

</div>

## Pick your method

<div class="model-grid">

- [Estimates and SEs in hand](https://data-wise.github.io/rmediation/articles/methods-comparison.html)
  `medci()`: DOP, Monte Carlo or delta-method CI for `a*b`
- [A lavaan model](https://data-wise.github.io/rmediation/articles/indirect-effects-lavaan.html)
  `ci(fit)`: one interval per `:=`
- [Serial mediators](https://data-wise.github.io/rmediation/articles/serial-mediation-with-medfit.html)
  `a1*a2*b` via medfit, `ci()` or `pprodnormal3()`
- [Test an indirect effect](https://data-wise.github.io/rmediation/articles/mbco.html)
  `mbco()` and `mbco_product_null()` (MBCO)
- [medfit SEM fits](https://data-wise.github.io/rmediation/articles/mbco-semfit.html)
  `mbco()` on two `SEMFit` objects
- [Unmeasured confounding](https://data-wise.github.io/rmediation/articles/omitted-confounder-sensitivity.html)
  `ml_omitted_confounder()` for two-level models

</div>

The package supports single mediator models (X → M → Y), sequential mediators (X → M₁ → M₂ → Y), parallel mediators with complex indirect effects, and any product of normal random variables. Not sure which one? Start with [Getting started](https://data-wise.github.io/rmediation/articles/getting-started.html) or the [Quick Reference](https://data-wise.github.io/rmediation/articles/refcard.html).

## Try It Online (No Install)

The core confidence-interval methods run in the browser through the
[mediation-apps](https://data-wise.github.io/mediation-apps/) Shiny front end—no R
installation required:

- **[Distribution-of-Product CI calculator](https://data-wise.github.io/mediation-apps/medci/)** — a live front end for `medci()`
- **[Monte Carlo / Asymptotic-Delta CI calculator](https://data-wise.github.io/mediation-apps/medmc/)** — built on `ci(type = "mc")` and `ci(type = "asymp")`

Useful for quick checks, teaching, and for collaborators who do not use R.

## Why RMediation?

Traditional methods (e.g., Sobel test) assume the indirect effect *ab* follows a normal distribution. This assumption is often violated because the product of two normal variables is *not* normally distributed—especially when effect sizes are small or sample sizes are modest.

**RMediation** provides methods that correctly handle this non-normality:

| Method | Best For | Speed |
|--------|----------|-------|
| **DOP** (Distribution of Product) | Two- and three-variable products; publication-quality results | Fast |
| **Monte Carlo** | Complex models; 4+ variable products | Moderate |
| **MBCO** (Model-Based Constrained Optimization) | Hypothesis testing; bootstrap inference | Slower |

## Installation

### From CRAN (Stable)

```r
install.packages("RMediation")
```

### From GitHub (release 1.11.3)

CRAN serves RMediation 1.6.1. For the 1.11.3 GitHub release, use the tagged install commands below.

```r
# Using pak (recommended)
pak::pak("Data-Wise/rmediation@v1.11.3")

# Or using remotes
remotes::install_github("Data-Wise/rmediation", ref = "v1.11.3")
```

For the development branch, use `@dev` or `ref = "dev"` instead.

### From r-universe (development binaries)

The development version is also published at the
[Data-Wise r-universe](https://data-wise.r-universe.dev/RMediation) as a
prebuilt binary (no compiler needed):

```r
install.packages(
  "RMediation",
  repos = c("https://data-wise.r-universe.dev", "https://cloud.r-project.org")
)
```

## Usage

### Basic Example: Single Mediator

When you have coefficient estimates and standard errors (e.g., from a published study):

```r
library(RMediation)

# Path coefficients: a = 0.5 (SE = 0.08), b = 0.6 (SE = 0.04)
# Compute 95% CI for the indirect effect ab
medci(mu.x = 0.5, mu.y = 0.6,
      se.x = 0.08, se.y = 0.04,
      rho = 0, type = "dop")

#> $`95% CI`
#> [1] 0.2010806 0.4053620
#> 
#> $Estimate
#> [1] 0.3
#> 
#> $SE
#> [1] 0.05209837
```

### Sequential Mediators (3+ Variables)

For models with multiple sequential mediators (X → M₁ → M₂ → Y), use the `ci()` function with a formula:

```r
# Four-path indirect effect: b1 * b2 * b3 * b4
ci(c(b1 = 1.0, b2 = 0.7, b3 = 0.6, b4 = 0.45),
   Sigma = c(0.05, 0, 0, 0,    # Covariance matrix (lower triangle)
             0.05, 0, 0,
             0.03, 0,
             0.03),
   quant = ~ b1 * b2 * b3 * b4,
   type = "MC",
   n.mc = 1e5)
```

### With lavaan Models

RMediation integrates directly with [lavaan](https://lavaan.ugent.be/) SEM models:

```r
library(lavaan)
library(RMediation)

# Define mediation model with labeled paths
model <- '
  m ~ a*x
  y ~ b*m + c*x

  # Define indirect effect
  ab := a*b
'

fit <- sem(model, data = mydata)

# Compute CI for indirect effect (auto-detects 'ab := a*b')
ci(fit, type = "dop")
```

`ci(fit)` returns one interval per `:=`. A product of two coefficients (`a*b`) gets the interval
you ask for with `type`. A product of three coefficients (`a*b*c`) gets the exact three-factor
interval, whatever `type` is. A product of four or more coefficients, or any other formula such as
`a*b + c`, gets a Monte Carlo interval, with a warning when you set `type` yourself (so does a
product of three or more that repeats a coefficient, such as `a*b*a`, since 1.11.0). A definition
can use another one (`abc := ab*c`); one that cannot be resolved gets a warning and a `NULL`
entry, and the other intervals are still returned.

### Serial Mediation via medfit

For serial chains (`X → M1 → M2 → Y`), let [medfit](https://data-wise.github.io/medfit/)
fit the model and extract the coefficients + covariance, then pass the result
straight to `ci()`. medfit is an optional (`Suggests`) dependency.

```r
library(RMediation)

# medfit extracts a SerialMediationData object from a lavaan or lm/glm fit...
mu <- medfit::extract_mediation(
  fit, treatment = "X", mediator = c("M1", "M2"), outcome = "Y"
)

# ...and RMediation computes the CI for the serial indirect effect a * d1 * b
ci(mu, level = 0.95, type = "MC")
```

See `vignette("serial-mediation-with-medfit")` for the full lavaan and lm/glm
workflow.

### Three-Variable Indirect Effects (ProductNormal3)

For sequential indirect effects of the form `a1 * a2 * b` (e.g., X → M1 → M2 → Y),
use `ProductNormal3` and its exact `pprodnormal3()` CDF:

```r
library(RMediation)

# Path coefficients and their joint covariance
mu  <- c(a1 = 0.5, a2 = 0.4, b = 0.6)
Sigma <- diag(c(0.01, 0.01, 0.01))  # independent paths

# Exact 95% CI for the a1*a2*b sequential indirect effect
pn3 <- ProductNormal3(mu = mu, Sigma = Sigma)
ci(pn3, level = 0.95)

#>      lower      upper 
#> 0.04797581 0.21980280 

# Direct CDF query
pprodnormal3(q = 0, mean = mu, cov = Sigma)  # P(a1*a2*b <= 0)
```

> **Requires RMediation >= 1.7.0.** Earlier versions return wrong values when the
> `a1`/`a2` covariance is ill-conditioned — silently, and without a diagnostic.
> Strongly correlated path estimates are ordinary in mediation models, so this
> affects realistic input.

### Using the S7 ProductNormal Class

For programmatic use, create `ProductNormal` objects directly:

```r
# Define distribution of two correlated normal variables
pn <- ProductNormal(
  mu = c(0.5, 0.3),
  Sigma = matrix(c(0.01, 0.002,
                   0.002, 0.01), 2, 2)
)

# Compute confidence interval
ci(pn, level = 0.95, type = "dop")

# Get CDF and quantiles
cdf(pn, q = 0.15)
dist_quantile(pn, p = 0.975)

# View summary
summary(pn)
```

### Hypothesis Testing with MBCO

`mbco(h0, h1)` compares a fitted restricted model (`h0`) with its full
model (`h1`). OpenMx models support asymptotic and bootstrap tests; see `?mbco`
for clean-start product-null construction and bootstrap arguments.

For a product null (`a*b = 0`), use `mbco_product_null()` rather than one
nonlinear constraint. A single constraint can land on the wrong branch, and OpenMx
can silently drop an equality constraint whose Jacobian is zero at the starting
values ([OpenMx/OpenMx#433](https://github.com/OpenMx/OpenMx/issues/433)). When
`mbco()` finds that `h0` came back identical to `h1` although its constraint was
violated, it refits `h0` and warns with class `RMediation_constraint_not_enforced`;
the warning cannot tell this cause from a violation within the feasibility
tolerance.

Two medfit `SEMFit` objects support asymptotic comparisons with **medfit >=
0.8.0** (GitHub/r-universe), without OpenMx:

```r
d <- as.data.frame(RMediation::memory_exp)
d$x <- as.numeric(d$x) - 1
syntax <- paste("repetition ~ a1*x", "imagery ~ a2*x",
                "recall ~ cp*x + b1*repetition + b2*imagery", sep = "\n")
full <- medfit::fit_sem(syntax, d)
null <- medfit::fit_sem(paste(syntax, "a1*b1 == 0", sep = "\n"), d)
RMediation::mbco(null, full) # statistic 0.0831, df 1, p = 0.7731
```

medfit fits each product-zero branch from clean starts and selects the smallest
discrepancy. RMediation compares the fitted pair without refitting, retains
medfit's compatibility checks, and refuses ordinary chi-square p-values for
active tested bounds. Bootstrap types and OpenMx fitting controls are not
supported for SEMFit pairs. The analyst remains responsible for substantive
nesting and a valid reference distribution for other nonlinear restrictions.

## Sensitivity to an Omitted Confounder

`ml_omitted_confounder()` shows how an unmeasured, standardized confounder of
the mediator-outcome relation, described by its correlations with the treatment,
mediator and outcome, would change the between- and within-cluster indirect
effects of a two-level (1-1-1) model. See
`vignette("omitted-confounder-sensitivity")`.

```r
R <- matrix(c(1, .3, .2, .3, 1, .4, .2, .4, 1), 3)
res <- ml_omitted_confounder(
  between = list(a = 0.3, b = 0.4, cor = R, sd = c(1, 1, 1)),
  r_za = c(0, 0.1)
)
res
plot(res, r_za = 0.1)
```

The default screen keeps only admissible (positive-definite) grid points; use
`screen = "none"` to reproduce the published tables.

## Key Functions

| Function | Purpose |
|----------|---------|
| `medci()` | CI for product of two normal variables |
| `ci()` | CI for any function of parameters (formulas, lavaan, ProductNormal, ProductNormal3) |
| `mbco()` | Asymptotic and OpenMx bootstrap MBCO hypothesis tests; the result records its provenance in `@provenance` (versions, `type`, `R`, `RNGkind()`, run time; not the seed) |
| `mbco_product_null()` | MBCO test of a product null (`a*b = 0`, serial products) as an intersection-union test over single-path nulls, avoiding the wrong-branch failure of one nonlinear constraint |
| `ml_omitted_confounder()` | Sensitivity of two-level (1-1-1) indirect effects to an omitted confounder (Tofighi & Kelley, 2016) |
| `ci_mediation_data()`, `ci_serial_mediation_data()` | CI for a medfit `MediationData` or `SerialMediationData` object (also reached through `ci()`) |
| `pprodnormal()` | CDF of product of two normals |
| `qprodnormal()` | Quantiles of product of two normals |
| `dprodnormal()` | Exact density of the product of two normals |
| `pprodnormal3()` | Exact CDF of product of three normals (`a1*a2*b`); takes a vector of `q` and `lower.tail` (since 1.11.0) |
| `qprodnormal3()` | Quantiles of the product of three normals (since 1.11.0); `lower.tail`, vectorized in `p` |
| `dprodnormal3()` | Exact density of the product of three normals |
| `pMC()`, `qMC()` | Monte Carlo CDF and quantile for any function of coefficient estimates |
| `ProductNormal()` | S7 class for two-variable product distributions |
| `ProductNormal3()` | S7 class for three-variable sequential indirect effects |

## Learn More

- [Quick Reference](https://data-wise.github.io/rmediation/articles/refcard.html): which function answers which question, and the classed conditions it can signal.
- [Cookbook](https://data-wise.github.io/rmediation/articles/cookbook.html): short recipes that run as written.
- [Status and Roadmap](https://data-wise.github.io/rmediation/articles/roadmap.html): what is settled, the CRAN hold and its criteria, and what could come next.
- [Technical Notes](https://data-wise.github.io/rmediation/articles/technical-notes.html): why the integrator, the exact CDF, point masses, the densities and the MBCO checks behave as they do.

## Part of the Mediationverse

**RMediation** is part of the [**mediationverse**](https://data-wise.github.io/mediationverse/)—a suite of R packages for comprehensive mediation analysis:

| Package | Purpose |
|---------|---------|
| [**mediationverse**](https://data-wise.github.io/mediationverse/) | Meta-package: install and load all packages |
| [**medfit**](https://data-wise.github.io/medfit/) | Model fitting and coefficient extraction |
| [**probmed**](https://data-wise.github.io/probmed/) | Probabilistic effect size (P_med) |
| **RMediation** | Confidence intervals (DOP, Monte Carlo, MBCO) |
| [**medrobust**](https://github.com/data-wise/medrobust) | Sensitivity analysis | [github](https://github.com/data-wise/medrobust) |
| [**medsim**](https://github.com/Data-Wise/medsim) | Simulation infrastructure |

Install the entire ecosystem:

```r
pak::pak("Data-Wise/mediationverse")
library(mediationverse)  # Loads all packages
```

## Citation

If you use RMediation in your research, please cite:

```
Tofighi, D., & MacKinnon, D. P. (2011). RMediation: An R package for mediation
analysis confidence intervals. Behavior Research Methods, 43, 692-700.
https://doi.org/10.3758/s13428-011-0076-x
```

For Monte Carlo CIs in SEM:

```
Tofighi, D., & MacKinnon, D. P. (2016). Monte Carlo confidence intervals for
complex functions of indirect effects. Structural Equation Modeling: A
Multidisciplinary Journal, 23, 194-205.
https://doi.org/10.1080/10705511.2015.1057284
```

For sequential mediation and CI method comparisons:

```
Tofighi, D., & Kelley, K. (2020). Indirect effects in sequential mediation
models: Evaluating methods for hypothesis testing and confidence interval
formation. Multivariate Behavioral Research, 55(2), 188-210.
https://doi.org/10.1080/00273171.2019.1618545
```

For MBCO and bootstrap methods:

```
Tofighi, D., & Kelley, K. (2020). Improved inference in mediation analysis:
Introducing the model-based constrained optimization procedure.
Psychological Methods, 25(4), 496-515. https://doi.org/10.1037/met0000259

Tofighi, D. (2020). Bootstrap model-based constrained optimization tests of
indirect effects. Frontiers in Psychology, 10, 2989.
https://doi.org/10.3389/fpsyg.2019.02989
```

## Getting Help

- [Package documentation](https://data-wise.github.io/rmediation/)
- [Report issues](https://github.com/data-wise/rmediation/issues)
- [Mediationverse roadmap](https://data-wise.github.io/mediationverse/articles/roadmap.html)

## License

GPL-3
