
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ggfunction <img src="man/figures/logo.png" align="right" height="138" alt="ggfunction hex sticker" />

<!-- badges: start -->

[![Project Status: Active - The project has reached a stable, usable
state and is being actively
developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License:
MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

**ggfunction** extends [**ggplot2**](https://ggplot2.tidyverse.org/)
with geoms and stats for plotting mathematical functions, theoretical
distributions, empirical distribution summaries, and censored survival
estimators directly from function objects or sample data.

## Installation

Install the stable release from CRAN with:

``` r
install.packages("ggfunction")
```

Development versions and issue tracking are available at
<https://github.com/dusty-turner/ggfunction>.
<!-- TODO-CRAN: If README is regenerated before CRAN acceptance, switch this
paragraph back to development-install wording. -->

## Start here

For focused workflows, see:

- `vignette("complex-functions", package = "ggfunction")` for the color
  styles and contours of complex functions.
- `vignette("probability-geoms", package = "ggfunction")` for PDFs,
  PMFs, CDFs, support-aware probability shading, and HDRs.
- `vignette("empirical-geoms", package = "ggfunction")` for ECDF, EQF,
  PP/QQ/SP diagnostics, Kaplan-Meier, and Nelson-Aalen layers.
- `vignette("numerical-conversions", package = "ggfunction")` for
  conversion routes, `support` versus `xlim`, and approximation caveats.

Three compact examples:

``` r
library("ggfunction")

ggplot() +
  geom_pdf(
    fun = dbeta,
    xlim = c(0, 1),
    support = c(0, 1),
    args = list(shape1 = 2, shape2 = 5),
    p_lower = 0.1,
    p_upper = 0.9
  )
```

<img src="man/figures/readme-readme-pdf-support-1.png" alt="" width="60%" />

``` r
ggplot() +
  geom_cdf(
    pdf_fun = dnorm,
    xlim = c(-4, 4),
    support = c(-Inf, Inf)
  )
```

<img src="man/figures/readme-readme-cross-cdf-from-pdf-1.png" alt="" width="60%" />

``` r
set.seed(1)
df <- data.frame(x = rnorm(80))

ggplot(df, aes(x = x)) +
  geom_ecdf(conf_int = TRUE)
```

<img src="man/figures/readme-readme-ecdf-1.png" alt="" width="60%" />

## Overview

The package is organized around four families of geoms:

| Family | Geom | Maps | Description |
|----|----|----|----|
| **Dimensional** | `geom_function_1d_1d()` | $\mathbb{R} \to \mathbb{R}$ | Scalar functions with optional interval shading |
|  | `geom_function_1d_2d()` | $\mathbb{R} \to \mathbb{R}^2$ | Parametric curves |
|  | `geom_function_2d_1d()` | $\mathbb{R}^2 \to \mathbb{R}$ | Scalar fields (raster, contour, filled contour) |
|  | `geom_function_2d_2d()` | $\mathbb{R}^2 \to \mathbb{R}^2$ | Vector fields (arrows, streamlines) |
|  | `geom_function_complex()` | $\mathbb{C} \to \mathbb{C}$ | Complex functions (domain coloring, contours) |
| **Probability** | `geom_pdf()` |  | Probability density function |
|  | `geom_pdf_2d()` |  | Bivariate PDF highest density regions (via ggdensity) |
|  | `geom_pmf()` |  | Probability mass function (lollipop) |
|  | `geom_pmf_2d()` |  | Bivariate PMF (balloon plot or tile heatmap) |
|  | `geom_cdf()` |  | Cumulative distribution function |
|  | `geom_cdf_discrete()` |  | Discrete CDF (step function) |
|  | `geom_survival()` |  | Survival function $S(x) = 1 - F(x)$ |
|  | `geom_survival_discrete()` |  | Discrete survival function (step function) |
|  | `geom_qf()` |  | Quantile function |
|  | `geom_qf_discrete()` |  | Discrete quantile function (step function) |
|  | `geom_hf()` |  | Hazard function $h(x) = f(x)/S(x)$ |
|  | `geom_chf()` |  | Cumulative hazard function $H(x) = -\log S(x)$ |
| **Data** | `geom_ecdf()` |  | Empirical CDF with DKW confidence ribbon |
|  | `geom_eqf()` |  | Empirical quantile function with confidence ribbon |
|  | `geom_ppplot()` |  | PP diagnostic plot with DKW confidence ribbon |
|  | `geom_qqplot()` |  | QQ diagnostic plot with DKW confidence ribbon |
|  | `geom_spplot()` |  | Stabilized probability (SP) plot with DKW confidence ribbon |
|  | `geom_epmf()` |  | Empirical PMF (lollipop) |
|  | `geom_echf()` |  | Empirical cumulative hazard with DKW confidence band |
| **Censored Data** | `geom_ecdf_km()` |  | Kaplan-Meier survival curve with simultaneous equal-precision band |
|  | `geom_echf_na()` |  | Nelson-Aalen cumulative hazard with pointwise intervals |

## Dimensional Taxonomy

### Scalar functions: `geom_function_1d_1d()`

`geom_function_1d_1d()` evaluates a function
$f\colon \mathbb{R} \to \mathbb{R}$ at `n` equally-spaced points over
`xlim` and draws it as a curve, extending `ggplot2::stat_function()`
with built-in region shading. The following example plots the sine
function over one full period.

``` r
library("ggfunction")

ggplot() +
  geom_function_1d_1d(fun = sin, xlim = c(0, 2*pi))
```

<img src="man/figures/readme-1d-1d-1.png" alt="" width="60%" />

**Shading intervals.** The `shade_from` and `shade_to` parameters fill
the region between the curve and the $x$-axis over a specified interval.
Here we shade the sine function between $-1$ and $1$.

``` r
ggplot() +
  geom_function_1d_1d(fun = sin, xlim = c(-3, 3), shade_from = -1, shade_to = 1)
```

<img src="man/figures/readme-1d-1d-shade-1.png" alt="" width="60%" />

### Parametric curves: `geom_function_1d_2d()`

`geom_function_1d_2d()` evaluates a parametric curve
$\boldsymbol{\gamma}(t) = (x(t),\, y(t))$ over the range `tlim` with
step size `dt`, coloring the path by the time parameter by default. The
following example traces the lemniscate of Bernoulli – a figure-eight
curve along which the product of distances to the two foci is constant –
$\boldsymbol{\gamma}(t) = \bigl(\cos t\,/\,(1 + \sin^2 t),\; \sin t\cos t\,/\,(1 + \sin^2 t)\bigr)$.

``` r
lemniscate <- function(t) c(cos(t) / (1 + sin(t)^2), sin(t) * cos(t) / (1 + sin(t)^2))

ggplot() +
  geom_function_1d_2d(fun = lemniscate, tlim = c(0, 1.9 * pi))
```

<img src="man/figures/readme-1d-2d-1.png" alt="" width="60%" />

**Arrowheads and tail points.** Setting `tail_point = TRUE` and passing
`grid::arrow()` to `arrow` marks the starting position of the curve with
a point and the tail with an arrowhead, respectively, useful for showing
an initial condition and direction of the curve.

``` r
ggplot() +
  geom_function_1d_2d(
    fun = lemniscate, tlim = c(0, 1.9 * pi), tail_point = TRUE,
    arrow = grid::arrow(angle = 30, length = grid::unit(0.02, "npc"), type = "closed")
  )
```

<img src="man/figures/readme-1d-2d-arrows-and-tail-1.png" alt="" width="60%" />

**Parameterized families.** Extra parameters for `fun` are passed via
`args`. The following example traces a Lissajous figure, a closed curve
that results when two sinusoids with a rational frequency ratio are
combined.

``` r
lissajous <- function(t, a = 3, b = 2, delta = pi/2) {
  c(sin(a * t + delta), sin(b * t))
}

ggplot() +
  geom_function_1d_2d(
    fun = lissajous, tlim = c(0, 1.9 * pi),
    args = list(a = 3, b = 2, delta = pi/2)
  )
```

<img src="man/figures/readme-1d-2d-lissajous-1.png" alt="" width="60%" />

### Scalar fields: `geom_function_2d_1d()`

`geom_function_2d_1d()` visualizes a scalar field
$f\colon \mathbb{R}^2 \to \mathbb{R}$ over `xlim` $\times$ `ylim`.
Rasters evaluate it on an $n \times n$ grid; contours are traced
adaptively when the optional
[isobandf](https://github.com/dkahle/isobandf) package is installed, and
on a grid otherwise. The function must accept a numeric vector of length
2 and return a scalar; extracting components with `x <- v[1]; y <- v[2]`
is the recommended pattern. The example below renders
$f(x,y) = \sin(2\pi x) + \sin(2\pi y)$ as a raster heatmap (the default
`type`).

``` r
f <- function(v) {
  x <- v[1]; y <- v[2]
  sin(2*pi*x) + sin(2*pi*y)
}

ggplot() +
  geom_function_2d_1d(fun = f, xlim = c(-1, 1), ylim = c(-1, 1))
```

<img src="man/figures/readme-2d-1d-raster-1.png" alt="" width="60%" />

**Alpha rasters.** The default raster maps function values to `fill`,
yielding the usual continuous fill scale and legend. For opacity-based
displays, set `raster_aes = "alpha"` to keep a fixed dark-gray fill and
scale finite values to literal 0–1 alpha values.

``` r
h <- function(v) exp(-(v[1]^2 + v[2]^2) / 2)

ggplot() +
  geom_function_2d_1d(
    fun = h,
    xlim = c(-4, 4),
    ylim = c(-4, 4),
    raster_aes = "alpha"
  ) +
  coord_equal()
```

<img src="man/figures/readme-2d-1d-alpha-raster-1.png" alt="" width="60%" />

**Contour modes.** The `type` argument switches among three visual
encodings of the same field. `"contour"` draws iso-level curves colored
by level value; `"contour_filled"` draws filled regions between levels;
both respond to `bins`, `binwidth`, and `breaks`.

``` r
ggplot() +
  geom_function_2d_1d(fun = f, xlim = c(-1, 1), ylim = c(-1, 1), type = "contour")
```

<img src="man/figures/readme-2d-1d-contour-1.png" alt="" width="60%" />

``` r
ggplot() +
  geom_function_2d_1d(fun = f, xlim = c(-1, 1), ylim = c(-1, 1), type = "contour_filled")
```

<img src="man/figures/readme-2d-1d-filled-1.png" alt="" width="60%" />

**Adaptive contours.** With
[isobandf](https://github.com/dkahle/isobandf) installed
(`pak::pak("dkahle/isobandf")`), contours of a function are traced by
its quadtree, which spends evaluations near the requested levels rather
than on a uniform grid. Without it, a message says that a 50 $\times$ 50
grid was used. A single numeric break goes straight to the backend, so a
zero set costs a few hundred evaluations. Supplying `n` (or
`method = "grid"`) always uses the regular grid, so the plot is the same
on every computer, and `contour_args` passes method controls such as
`max_depth`.

``` r
circle <- function(v) sum(v^2) - 0.5

ggplot() +
  geom_function_2d_1d(fun = circle, type = "contour", breaks = 0) +
  coord_equal()
```

<img src="man/figures/readme-2d-1d-zero-set-1.png" alt="" width="60%" />

**Parameterized fields.** As with the other function geoms, extra
parameters for `fun` are passed via `args`.

``` r
g <- function(v, a = 1, b = 1) a * sin(v[1]) + b * cos(v[2])

ggplot() +
  geom_function_2d_1d(fun = g, xlim = c(-5, 5), ylim = c(-5, 5), args = list(a = 2, b = 0.5))
```

<img src="man/figures/readme-2d-1d-args-1.png" alt="" width="60%" />

### Vector fields: `geom_function_2d_2d()`

`geom_function_2d_2d()` visualizes a vector field
$\mathbf{F}\colon \mathbb{R}^2 \to \mathbb{R}^2$ via
[**ggvfields**](https://CRAN.R-project.org/package=ggvfields). The
function should accept a length-2 vector and return a length-2 vector.
By default (`type = "vector"`) it draws short arrows at each grid point
colored by field magnitude; `type = "stream"` switches to integral-curve
streamlines. The following example shows the rotation field
$\mathbf{F}(x,y) = (-y,\, x)$.

``` r
f <- function(u) {
  x <- u[1]; y <- u[2]
  c(-y, x)
}

ggplot() +
  geom_function_2d_2d(fun = f, xlim = c(-1, 1), ylim = c(-1, 1))
```

<img src="man/figures/readme-2d-2d-1.png" alt="" width="60%" />

**Stream field.** Setting `type = "stream"` renders the field as
integral curves computed by numerical integration, colored by average
speed along each curve.

``` r
ggplot() +
  geom_function_2d_2d(fun = f, xlim = c(-1, 1), ylim = c(-1, 1), type = "stream")
```

<img src="man/figures/readme-2d-2d-stream-1.png" alt="" width="60%" />

### Complex functions: `geom_function_complex()`

`geom_function_complex()` colors each point $z$ of the complex plane by
the value $f(z)$. The hue is the argument, and by default the lightness
is the modulus, so zeros are black and poles are white.
`type = "contour"` traces curves of constant modulus, argument, real
part or imaginary part. The function takes and returns complex vectors.
This is $f(z) = (z^2 + 1)/(z^2 - 1)$:

``` r
f <- function(z) (z^2 + 1) / (z^2 - 1)

ggplot() +
  geom_function_complex(fun = f, xlim = c(-2, 2), ylim = c(-2, 2)) +
  coord_equal()
```

<img src="man/figures/readme-complex-1.png" alt="" width="60%" />

`scale_fill_complex()` has other styles.
`vignette("complex-functions", package = "ggfunction")` compares them
all.

## Probability Distributions

The probability family provides a geom for each of the standard
functions associated with a distribution. Each accepts its native
function type via `fun` (e.g. `dnorm` for `geom_pdf()`, `pnorm` for
`geom_cdf()`), but most also accept alternate function types that are
converted internally—for example, `geom_cdf(pdf_fun = dnorm)` derives
the CDF by numerical integration, and `geom_pdf(hf_fun = h)` derives the
density from a hazard function. Distribution parameters are passed via
`args`; finite-support hazards should pass their support origin with
`hf_lower`.

### Cross-conversion

The following examples demonstrate this cross-conversion feature.

**CDF from a PDF.** Here we obtain the standard normal CDF from `dnorm`
alone—no call to `pnorm` required. The CDF is derived by numerical
integration.

``` r
ggplot() +
  geom_cdf(pdf_fun = dnorm, xlim = c(-3, 3))
```

<img src="man/figures/readme-cross-cdf-from-pdf-1.png" alt="" width="60%" />

**PDF from a hazard function.** Given a Weibull hazard function $h(x)$,
`geom_pdf()` recovers the density via the identity
$f(x) = h(x)\exp(-H(x))$. Since the Weibull support begins at 0, we pass
`hf_lower = 0` so the cumulative hazard is integrated from the support
origin.

``` r
h_weibull <- function(x, shape, scale) {
  (shape / scale) * (x / scale)^(shape - 1)
}

ggplot() +
  geom_pdf(hf_fun = h_weibull, hf_lower = 0, xlim = c(0.01, 5), args = list(shape = 2, scale = 1))
```

<img src="man/figures/readme-cross-pdf-from-hf-1.png" alt="" width="60%" />

### PDF: `geom_pdf()`

`geom_pdf()` draws a probability density function as a filled area. It
validates that the supplied function integrates to 1 over `xlim`,
warning via [**cli**](https://cli.r-lib.org/) if it does not. The basic
call draws the full density with no shading.

``` r
ggplot() +
  geom_pdf(fun = dnorm, xlim = c(-3, 3))
```

<img src="man/figures/readme-geom-pdf-1.png" alt="" width="60%" />

**Single threshold.** The `p` parameter shades from the left boundary up
to the $p$-quantile (`lower.tail = TRUE`, the default). Setting
`lower.tail = FALSE` shades the upper tail instead. Here we shade the
lower 97.5%.

``` r
ggplot() +
  geom_pdf(fun = dnorm, xlim = c(-3, 3), p = 0.975)
```

<img src="man/figures/readme-geom-pdf-p-1.png" alt="" width="60%" />

**Two-sided interval.** `p_lower` and `p_upper` together shade the
central region between two quantiles—the natural picture for a
confidence interval. The following example shades the central 95%.

``` r
ggplot() +
  geom_pdf(fun = dnorm, xlim = c(-3, 3), p_lower = 0.025, p_upper = 0.975)
```

<img src="man/figures/readme-pdf-twosided-1.png" alt="" width="60%" />

**Tail shading.** Setting `shade_outside = TRUE` inverts the two-sided
region, shading both tails. This is the rejection region of a two-sided
hypothesis test at level $\alpha = 0.05$.

``` r
ggplot() +
  geom_pdf(
    fun = dnorm, xlim = c(-3, 3),
    p_lower = 0.025, p_upper = 0.975, shade_outside = TRUE
  )
```

<img src="man/figures/readme-pdf-tails-1.png" alt="" width="60%" />

**Highest density region.** `shade_hdr` shades the smallest region of
the domain containing the specified probability mass—the [highest
density
region](https://en.wikipedia.org/wiki/Credible_interval#Highest_density_interval)
(HDR). For multimodal densities this region can be disconnected. The
following example uses an asymmetric mixture of two normals; the 80% HDR
captures both modes as two disjoint intervals, with more area allocated
to the taller, narrower component.

``` r
f_mix <- function(x) 0.6 * dnorm(x, mean = -2, sd = 0.6) + 0.4 * dnorm(x, mean = 2, sd = 1.2)
ggplot() +
  geom_pdf(fun = f_mix, xlim = c(-5, 6), shade_hdr = 0.8)
```

<img src="man/figures/readme-pdf-hdr-1.png" alt="" width="60%" />

**Composing distributions.** Every **ggfunction** layer is a standard
**ggplot2** layer, so multiple distributions compose freely. Here we
overlay two normal densities with different means and spreads.

``` r
ggplot() +
  geom_pdf(fun = dnorm, xlim = c(-5, 8), alpha = 0.4) +
  geom_pdf(fun = dnorm, xlim = c(-5, 8),
    args = list(mean = 3, sd = 1.5), alpha = 0.4)
```

<img src="man/figures/readme-pdf-compose-1.png" alt="" width="60%" />

### Bivariate PDF: `geom_pdf_2d()`

`geom_pdf_2d()` visualizes a theoretical bivariate density through its
highest density regions or as a raw density raster. It is a thin wrapper
around [**ggdensity**](https://jamesotto852.github.io/ggdensity/) for
HDRs: the function is supplied in **ggfunction**’s `fun(c(x, y))`
convention and adapted internally, while HDR computation, probability
labels, and default aesthetics are delegated to
`ggdensity::geom_hdr_fun()` (filled regions, the default `type = "hdr"`)
or `ggdensity::geom_hdr_lines_fun()` (`type = "hdr_lines"`). With
`type = "raster"`, the density is evaluated on the requested grid and
drawn with the alpha-raster mode of `geom_function_2d_1d()`: a dark-gray
fill with alpha scaled to literal 0–1 transparency. Parameters pass via
`args` as usual.

``` r
dbvn <- function(v, mu = c(0, 0), Sigma = diag(2)) {
  x <- matrix(v - mu, ncol = 1)
  Sinv <- solve(Sigma)
  1 / (2 * pi * sqrt(det(Sigma))) * exp(-0.5 * as.numeric(t(x) %*% Sinv %*% x))
}

ggplot() +
  geom_pdf_2d(fun = dbvn, xlim = c(-3, 3), ylim = c(-3, 3), probs = c(0.5, 0.8, 0.95)) +
  coord_equal()
```

<img src="man/figures/readme-pdf-2d-1.png" alt="" width="60%" />

**HDR contour lines.** `type = "hdr_lines"` draws only the region
boundaries. Here a correlated covariance matrix is passed via `args`.

``` r
Sigma <- matrix(c(1, 0.6, 0.6, 1), 2, 2)

ggplot() +
  geom_pdf_2d(
    fun = dbvn, args = list(Sigma = Sigma),
    xlim = c(-3, 3), ylim = c(-3, 3),
    probs = c(0.5, 0.8, 0.95), type = "hdr_lines"
  ) +
  coord_equal()
```

<img src="man/figures/readme-pdf-2d-lines-1.png" alt="" width="60%" />

**Raw density raster.** `type = "raster"` plots the evaluated density
grid directly. The default fill is fixed dark gray, the lowest finite
density is transparent, and the highest finite density is opaque.

``` r
ggplot() +
  geom_pdf_2d(fun = dbvn, xlim = c(-3, 3), ylim = c(-3, 3), type = "raster") +
  coord_equal()
```

<img src="man/figures/readme-pdf-2d-raster-1.png" alt="" width="60%" />

For arbitrary iso-density contours not calibrated to probability
content, use `geom_function_2d_1d()` with `type = "contour"` or
`"contour_filled"`.

### PMF: `geom_pmf()`

`geom_pmf()` evaluates a probability mass function at each integer in
`xlim` and renders the result as a lollipop chart—vertical segments
capped with points. Distribution parameters are supplied via `args`. The
following example plots a $\text{Binomial}(10, 0.3)$ distribution.

``` r
ggplot() +
  geom_pmf(fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.3))
```

<img src="man/figures/readme-geom-pmf-1.png" alt="" width="60%" />

**Single threshold.** The `p` parameter shades lollipops up to the
$p$-quantile (the unshaded region is rendered at reduced opacity). Here
we shade the lower 80% of a $\text{Binomial}(10, 0.5)$ distribution.

``` r
ggplot() +
  geom_pmf(fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.5), p = 0.8)
```

<img src="man/figures/readme-geom-pmf-p-1.png" alt="" width="60%" />

**Highest density regions.** `shade_hdr` accepts one or more coverage
levels and shades the smallest sets of support points whose total
probability mass meets or exceeds each target. Each support point’s
smallest containing HDR is mapped to `alpha` as an ordered factor with a
legend—the same convention as `geom_pmf_2d()`. For a symmetric unimodal
PMF these are central intervals; for a skewed distribution they are
asymmetric. Here the 50/80/95% HDRs of a $\text{Binomial}(10, 0.3)$
distribution are highlighted.

Two properties of discrete shading are worth keeping in mind. First, it
almost always *overshoots*: a discrete distribution can rarely hit a
target coverage exactly, so the smallest region with coverage at least
the target is used and a message reports the achieved coverages (the
cumulative `p`/`p_lower`/`p_upper` intervals likewise include the
support point that crosses each threshold). Second, HDRs never split
ties: each HDR is the probability-threshold set $\{x : p(x) \ge c\}$, so
support points with exactly equal mass are always included or excluded
together—another source of overshoot.

``` r
ggplot() +
  geom_pmf(fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.3),
    shade_hdr = c(0.5, 0.8, 0.95))
```

<img src="man/figures/readme-geom-pmf-hdr-1.png" alt="" width="60%" />

**Viridis HDR fill.** `shade_hdr` maps HDR membership to `alpha` by
default. When the alpha encoding is too subtle, map `after_stat(probs)`
to a discrete fill scale instead and fix `alpha = 1`: the lollipop
points use a fillable shape, so the HDR colors fill the points beneath
black outlines. (Mapping `colour` instead carries the HDR colors to the
sticks and outlines too.)

``` r
ggplot() +
  geom_pmf(
    fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.3),
    shade_hdr = c(0.5, 0.8, 0.95),
    mapping = aes(fill = after_stat(probs)), alpha = 1
  ) +
  scale_fill_viridis_d()
```

<img src="man/figures/readme-geom-pmf-hdr-viridis-1.png" alt="" width="60%" />

**Explicit support.** When the support is not a sequence of consecutive
integers, pass the exact support points via `support`. Here we plot the
distribution of the sample mean $\bar X$ of 10 iid
$\text{Bernoulli}(0.3)$ draws. The support is
$\{0, 0.1, 0.2, \ldots, 1\}$ and the PMF is binomial:
$P(\bar X = k/10) = \binom{10}{k}0.3^k 0.7^{10-k}$.

``` r
f_mean <- function(x, prob) dbinom(round(x * 10), size = 10, prob = prob)
ggplot() +
  geom_pmf(fun = f_mean, support = seq(0, 1, by = 0.1), args = list(prob = 0.3))
```

<img src="man/figures/readme-geom-pmf-support-1.png" alt="" width="60%" />

### Bivariate PMF: `geom_pmf_2d()`

`geom_pmf_2d()` evaluates a bivariate mass function on a discrete
lattice—integers spanning `xlim` $\times$ `ylim` by default, or exact
values via `support_x`/`support_y`. The function uses the same
`fun(c(x, y))` convention as the other bivariate layers, with parameters
passed via `args`. The default `type = "point"` renders a balloon plot
with size encoding the probability mass; `scale_size_area()` makes area
proportional to mass and zero mass vanish.

``` r
dbinom2 <- function(v, sizes = c(10, 10), probs = c(0.5, 0.5)) {
  dbinom(v[1], sizes[1], probs[1]) * dbinom(v[2], sizes[2], probs[2])
}

ggplot() +
  geom_pmf_2d(fun = dbinom2, xlim = c(0, 10), ylim = c(0, 10), args = list(probs = c(0.3, 0.7))) +
  scale_size_area()
```

<img src="man/figures/readme-pmf-2d-1.png" alt="" width="60%" />

**Tile heatmap.** `type = "tile"` encodes mass by fill instead.

``` r
ggplot() +
  geom_pmf_2d(fun = dbinom2, xlim = c(0, 10), ylim = c(0, 10), args = list(probs = c(0.3, 0.7)),
    type = "tile")
```

<img src="man/figures/readme-pmf-2d-tile-1.png" alt="" width="60%" />

**Highest density regions.** `shade_hdr` accepts one or more coverage
levels. Each lattice point is assigned the smallest HDR that contains
it, and the assignment is mapped to `alpha` as an ordered factor—the
same legend convention as `geom_pdf_2d()`—so points outside all
requested regions are nearly transparent. Exact coverages may not be
achievable for a discrete distribution, in which case the smallest HDRs
with at least the target coverages are used and a message reports the
actual coverages; as in the univariate case, lattice points with exactly
equal mass are always assigned to the same region, so the achieved
coverage almost always overshoots the target.

``` r
ggplot() +
  geom_pmf_2d(fun = dbinom2, xlim = c(0, 10), ylim = c(0, 10), shade_hdr = c(0.5, 0.8, 0.95)) +
  scale_size_area()
```

<img src="man/figures/readme-pmf-2d-hdr-1.png" alt="" width="60%" />

**Viridis HDR fill.** If the alpha encoding is too subtle, map the HDR
levels to `fill` with a discrete viridis palette instead, fixing
`alpha = 1` to turn off the default encoding; the points use a fillable
shape by default. Probability mass stays encoded by point size. The fill
also makes the discrete-HDR properties above easy to see: the regions
overshoot their targets, and points of nearly identical size can carry
different HDR colors—those masses differ slightly, while exactly tied
masses always share a region.

``` r
ggplot() +
  geom_pmf_2d(
    fun = dbinom2, xlim = c(0, 10), ylim = c(0, 10), args = list(probs = c(0.3, 0.7)),
    shade_hdr = c(0.5, 0.8, 0.95),
    mapping = aes(fill = after_stat(probs)), alpha = 1
  ) +
  scale_size_area() +
  scale_fill_viridis_d()
```

<img src="man/figures/readme-pmf-2d-viridis-1.png" alt="" width="60%" />

**Non-product support.** Distributions like the trinomial live on a
simplex rather than a full product lattice. Evaluate over a bounding
lattice, returning 0 off the support; zero-mass cells are dropped by
default (`drop_zeros = TRUE`).

``` r
dtrinom <- function(v, size = 8, prob = c(0.3, 0.3, 0.4)) {
  if (sum(v) > size) return(0)
  dmultinom(c(v, size - sum(v)), prob = prob)
}

ggplot() +
  geom_pmf_2d(fun = dtrinom, xlim = c(0, 8), ylim = c(0, 8)) +
  scale_size_area() +
  coord_equal()
```

<img src="man/figures/readme-pmf-2d-trinomial-1.png" alt="" width="60%" />

### CDF: `geom_cdf()` and `geom_cdf_discrete()`

The cumulative distribution function $F(x) = P(X \le x)$ is available
for both continuous and discrete distributions.

**Continuous (`geom_cdf()`).** Draws the CDF as a line. Here we plot the
standard normal CDF.

``` r
ggplot() +
  geom_cdf(fun = pnorm, xlim = c(-3, 3))
```

<img src="man/figures/readme-geom-cdf-1.png" alt="" width="60%" />

**Shading.** Like `geom_pdf()`, `geom_cdf()` accepts `p` for a single
threshold, `p_lower`/`p_upper` for a two-sided interval, and
`lower.tail` for tail direction. Here we shade up to the 90th
percentile.

``` r
ggplot() +
  geom_cdf(fun = pnorm, xlim = c(-3, 3), p = 0.9)
```

<img src="man/figures/readme-geom-cdf-p-1.png" alt="" width="60%" />

**Discrete (`geom_cdf_discrete()`).** Takes a PMF, accumulates it into
the right-continuous step-function CDF, and renders it with horizontal
segments, dashed vertical jumps, open circles at the lower limit of each
jump, and closed circles at the achieved value. For PMF-derived CDFs,
`support` is the full computational support and `xlim` only filters the
displayed range. The following example plots the $\text{Poisson}(5)$
CDF.

``` r
ggplot() +
  geom_cdf_discrete(pmf_fun = dpois, xlim = c(0, 15), support = 0:50, args = list(lambda = 5))
```

<img src="man/figures/readme-discrete-cdf-1.png" alt="" width="60%" />

**Shading.** The discrete CDF accepts the same `p`, `lower.tail`, and
`p_lower`/`p_upper` arguments as `geom_cdf()` and `geom_pmf()`: atoms
inside the requested region draw at full opacity while the rest are
dimmed. Here we highlight the lower half of the
$\text{Binomial}(10, 0.5)$ distribution.

``` r
ggplot() +
  geom_cdf_discrete(pmf_fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.5),
    p = 0.5)
```

<img src="man/figures/readme-discrete-cdf-p-1.png" alt="" width="60%" />

**Hiding points and lines.** `show_points = FALSE` and
`show_vert = FALSE` remove the endpoint circles and vertical jump
segments, leaving only the horizontal staircase. By default, points and
vertical jump segments are shown only when there are 50 or fewer support
points; for larger supports they are hidden automatically.

``` r
ggplot() +
  geom_cdf_discrete(pmf_fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.5),
    show_points = FALSE, show_vert = FALSE)
```

<img src="man/figures/readme-discrete-cdf-no-points-lines-1.png" alt="" width="60%" />

**Explicit support.** Pass the full set of non-integer support points
directly via `support`. Here we plot the CDF of the sample mean of 10
iid $\text{Bernoulli}(0.3)$ draws.

``` r
f_mean <- function(x, prob) dbinom(round(x * 10), size = 10, prob = prob)
ggplot() +
  geom_cdf_discrete(pmf_fun = f_mean, support = seq(0, 1, by = 0.1), args = list(prob = 0.3))
```

<img src="man/figures/readme-discrete-cdf-support-1.png" alt="" width="60%" />

### Survival function: `geom_survival()` and `geom_survival_discrete()`

The survival function $S(x) = 1 - F(x) = P(X > x)$ gives the probability
of surviving past $x$.

**Continuous (`geom_survival()`).** Accepts a survival function directly
via `fun`, or derives $S$ from a CDF via `cdf_fun`, a PDF via `pdf_fun`,
a quantile function via `qf_fun`, or a hazard function via `hf_fun`. The
following example shows the survival function of an
$\text{Exponential}(0.5)$ distribution, which decays as
$S(x) = e^{-0.5x}$.

``` r
ggplot() +
  geom_survival(cdf_fun = pexp, xlim = c(0, 10), args = list(rate = 0.5))
```

<img src="man/figures/readme-survival-1.png" alt="" width="60%" />

**From a hazard function.** When `hf_fun` is supplied, the survival
function is derived by numerically integrating the cumulative hazard,
$S(x) = e^{-H(x)}$. Here the Weibull hazard $h(t) = 2t$ yields
$S(t) = e^{-t^2}$.

``` r
ggplot() +
  geom_survival(hf_fun = function(t) 2 * t, support = c(0, Inf), xlim = c(0, 3))
```

<img src="man/figures/readme-survival-hf-1.png" alt="" width="60%" />

**Shading.** `geom_survival()` accepts the same `p`, `lower.tail`, and
`p_lower`/`p_upper` arguments as `geom_cdf()`, interpreted as cumulative
probabilities from the left ($F = 1 - S$). Here we shade up to the
median survival time.

``` r
ggplot() +
  geom_survival(cdf_fun = pexp, xlim = c(0, 10), args = list(rate = 0.5), p = 0.5)
```

<img src="man/figures/readme-survival-p-1.png" alt="" width="60%" />

**Discrete (`geom_survival_discrete()`).** Takes a PMF and renders
$S(x) = 1 - F(x)$ as a right-continuous step function using the same
visual conventions as `geom_cdf_discrete()`. As with the discrete CDF,
PMF-derived survival curves require the full computational support. The
following example plots the $\text{Binomial}(10, 0.5)$ survival
function.

``` r
ggplot() +
  geom_survival_discrete(pmf_fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.5))
```

<img src="man/figures/readme-discrete-survival-1.png" alt="" width="60%" />

**Shading.** The discrete survival function accepts the same shading
arguments as `geom_cdf_discrete()`, with `p` interpreted as cumulative
probability from the left. Here we highlight the upper quartile.

``` r
ggplot() +
  geom_survival_discrete(pmf_fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.5),
    p = 0.25, lower.tail = FALSE)
```

<img src="man/figures/readme-discrete-survival-p-1.png" alt="" width="60%" />

**Hiding points.** Setting `show_points = FALSE` removes the endpoint
circles.

``` r
ggplot() +
  geom_survival_discrete(pmf_fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.5),
    show_points = FALSE)
```

<img src="man/figures/readme-discrete-survival-no-points-1.png" alt="" width="60%" />

**Explicit support.** The survival function of the sample mean of 10 iid
$\text{Bernoulli}(0.3)$ draws.

``` r
f_mean <- function(x, prob) dbinom(round(x * 10), size = 10, prob = prob)
ggplot() +
  geom_survival_discrete(pmf_fun = f_mean, support = seq(0, 1, by = 0.1), args = list(prob = 0.3))
```

<img src="man/figures/readme-discrete-survival-support-1.png" alt="" width="60%" />

### Quantile function: `geom_qf()` and `geom_qf_discrete()`

The quantile function $Q(p) = \inf\{x : F(x) \ge p\}$ inverts the CDF.

**Continuous (`geom_qf()`).** Evaluates a quantile function over the
unit interval $(0, 1)$ and draws it as a curve. Like the other
continuous distribution geoms, it can also derive the quantile function
from a CDF (`cdf_fun`), PDF (`pdf_fun`), survival function
(`survival_fun`), or hazard function (`hf_fun`), and `xlim` restricts
the drawn probability range. The following example plots the standard
normal quantile function.

``` r
ggplot() +
  geom_qf(fun = qnorm)
```

<img src="man/figures/readme-geom-qf-1.png" alt="" width="60%" />

**Discrete (`geom_qf_discrete()`).** Takes a PMF and renders the
quantile function as a left-continuous step function on the unit
interval, with closed circles at the bottom of each jump (the value is
achieved) and open circles at the top (the next value is not yet
reached). PMF-derived quantile functions are inverted after the CDF is
computed on the full support. The following example plots the
$\text{Binomial}(10, 0.5)$ quantile function.

``` r
ggplot() +
  geom_qf_discrete(pmf_fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.5))
```

<img src="man/figures/readme-discrete-qf-1.png" alt="" width="60%" />

**Parameterized families.** Here we plot a $\text{Poisson}(5)$ discrete
quantile function.

``` r
ggplot() +
  geom_qf_discrete(pmf_fun = dpois, xlim = c(0, 15), support = 0:50, args = list(lambda = 5))
```

<img src="man/figures/readme-discrete-qf-pois-1.png" alt="" width="60%" />

**Hiding points.** Setting `show_points = FALSE` removes the endpoint
circles, leaving only the horizontal and vertical lines.

``` r
ggplot() +
  geom_qf_discrete(pmf_fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.5),
    show_points = FALSE)
```

<img src="man/figures/readme-discrete-qf-no-points-1.png" alt="" width="60%" />

**Hiding vertical lines.** Setting `show_vert = FALSE` removes the
dashed vertical jump segments, leaving only the horizontal steps and
endpoint circles.

``` r
ggplot() +
  geom_qf_discrete(pmf_fun = dbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.5),
    show_vert = FALSE)
```

<img src="man/figures/readme-discrete-qf-no-vert-1.png" alt="" width="60%" />

**Explicit support.** The quantile function of the sample mean of 10 iid
$\text{Bernoulli}(0.3)$ draws.

``` r
f_mean <- function(x, prob) dbinom(round(x * 10), size = 10, prob = prob)
ggplot() +
  geom_qf_discrete(pmf_fun = f_mean, support = seq(0, 1, by = 0.1), args = list(prob = 0.3))
```

<img src="man/figures/readme-discrete-qf-support-1.png" alt="" width="60%" />

### Hazard function: `geom_hf()`

`geom_hf()` plots the hazard function $h(x) = f(x) / S(x)$, the
instantaneous rate of failure at time $x$ conditional on survival to
that point. It accepts a hazard function directly via `fun`, or derives
$h$ from `pdf_fun` and/or `cdf_fun` (when only one is provided, the
other is derived numerically). Shared parameters go in `args`; use
`pdf_args` and `cdf_args` for overrides when the two functions have
different parameterizations. The exponential distribution’s constant
hazard confirms the memoryless property.

``` r
ggplot() +
  geom_hf(pdf_fun = dexp, cdf_fun = pexp, xlim = c(0.01, 10), args = list(rate = 0.5))
```

<img src="man/figures/readme-hazard-1.png" alt="" width="60%" />

**Canonical hazard shapes.** Three canonical shapes arise in reliability
modeling: decreasing (infant mortality), constant (memoryless), and
increasing (wear-out). The Weibull distribution with `shape < 1` gives a
decreasing hazard; the normal distribution’s hazard is eventually
increasing.

``` r
library(patchwork)

p_decr <- ggplot() +
  geom_hf(pdf_fun = dweibull, cdf_fun = pweibull,
    xlim = c(0.01, 5), args = list(shape = 0.5, scale = 2)) +
  ggtitle("Decreasing (Weibull)")

p_incr <- ggplot() +
  geom_hf(pdf_fun = dnorm, cdf_fun = pnorm,
    xlim = c(-3, 3)) +
  ggtitle("Increasing (Normal)")

p_decr | p_incr
```

<img src="man/figures/readme-hazard-shapes-1.png" alt="" width="60%" />

### Cumulative hazard function: `geom_chf()`

`geom_chf()` plots the cumulative hazard function $H(x) = -\log S(x)$,
which accumulates the instantaneous hazard over time. It accepts a
cumulative hazard function directly via `fun`, or derives $H$ from any
other characterization: `hf_fun` (integrated numerically), `cdf_fun`
($H = -\log(1 - F)$), `survival_fun` ($H = -\log S$), `pdf_fun`
(integrated to CDF then transformed), or `qf_fun` (interpolated to CDF
then transformed). The exponential distribution’s cumulative hazard is
linear, confirming its constant hazard rate.

``` r
ggplot() +
  geom_chf(cdf_fun = pexp, xlim = c(0, 10), args = list(rate = 0.5))
```

<img src="man/figures/readme-chf-1.png" alt="" width="60%" />

## Data Functions

The data family works with an observed numeric sample rather than a
function object. Supply a vector of data via `aes(x = ...)` and the geom
handles the rest. All four geoms use the same visual language as their
theoretical counterparts in the Probability section.

``` r
set.seed(1)
df_single <- data.frame(x = rnorm(80))
df_two <- data.frame(
  x     = c(rnorm(60), rnorm(60, mean = 2)),
  group = rep(c("A", "B"), each = 60)
)
```

### Empirical CDF: `geom_ecdf()`

`geom_ecdf()` plots the empirical cumulative distribution function of a
sample as a right-continuous step function, using the same visual
conventions as `geom_cdf_discrete()`. A 95% simultaneous DKW/Massart
confidence ribbon is drawn by default; set `conf_int = FALSE` to
suppress it.

``` r
ggplot(df_single, aes(x = x)) +
  geom_ecdf()
```

<img src="man/figures/readme-ecdf-1.png" alt="" width="60%" />

**Multiple groups.** Map `color` to a grouping variable to overlay ECDFs
for several groups. Each group gets its own confidence ribbon, computed
from that group’s sample size.

``` r
ggplot(df_two, aes(x = x, color = group)) +
  geom_ecdf()
```

<img src="man/figures/readme-ecdf-grouped-1.png" alt="" width="60%" />

**Controlling the band.** Use `level` to change the confidence level and
`conf_alpha` to adjust ribbon transparency.

``` r
ggplot(df_single, aes(x = x)) +
  geom_ecdf(level = 0.99, conf_alpha = 0.15)
```

<img src="man/figures/readme-ecdf-level-1.png" alt="" width="60%" />

### Empirical quantile function: `geom_eqf()`

`geom_eqf()` plots the empirical quantile function
$Q_n(p) = \inf\{x : \hat{F}_n(x) \ge p\}$ as a left-continuous step
function on $[0, 1]$, using the same visual conventions as
`geom_qf_discrete()`. The confidence ribbon inverts the DKW/Massart ECDF
band: at probability $p$ the band spans
$[Q_n(p - \varepsilon), Q_n(p + \varepsilon)]$.

``` r
ggplot(df_single, aes(x = x)) +
  geom_eqf()
```

<img src="man/figures/readme-eqf-1.png" alt="" width="60%" />

**Multiple groups.**

``` r
ggplot(df_two, aes(x = x, color = group)) +
  geom_eqf()
```

<img src="man/figures/readme-eqf-grouped-1.png" alt="" width="60%" />

### PP and QQ diagnostic plots: `geom_ppplot()` and `geom_qqplot()`

`geom_ppplot()` and `geom_qqplot()` compare sample order statistics to a
fully specified null distribution. Both draw 95% DKW/Massart confidence
bands by default, add a dashed identity line, and map point color to the
sample value (PP) or plotting position (QQ). They use ggplot2’s default
continuous color scale unless you add your own.

``` r
ggplot(df_single, aes(sample = x)) +
  geom_ppplot(fun = pnorm, null_type = "continuous")
```

<img src="man/figures/readme-ppplot-1.png" alt="" width="60%" />

``` r
ggplot(df_single, aes(sample = x)) +
  geom_qqplot(fun = qnorm)
```

<img src="man/figures/readme-qqplot-1.png" alt="" width="60%" />

**Black points.** Set a fixed color when you want an uncolored
diagnostic plot.

``` r
ggplot(df_single, aes(sample = x)) +
  geom_qqplot(fun = qnorm, color = "black")
```

<img src="man/figures/readme-qqplot-black-1.png" alt="" width="60%" />

**Spectral scale.** A rainbow palette can help viewers with typical
color vision distinguish variation in the computed variable (`x` in PP
plots or `p` in QQ plots) across the points.

``` r
pp <- ggplot(df_single, aes(sample = x)) +
  geom_ppplot(fun = pnorm, null_type = "continuous", shape = 21, color = "black",
              aes(fill = after_stat(sample))) +
  scale_fill_gradientn(colors = rainbow(10))
  
qq <- ggplot(df_single, aes(sample = x)) +
  geom_qqplot(fun = qnorm, shape = 21, color = "black", aes(fill = after_stat(p))) +
  scale_fill_gradientn(colors = rainbow(10), limits = c(0, 1))

pp + qq
```

<img src="man/figures/readme-qqplot-spectral-1.png" alt="" width="60%" />

### Stabilized probability plot: `geom_spplot()`

`geom_spplot()` draws Michael’s (1983) stabilized probability (SP) plot:
a PP plot with both coordinates passed through the arcsine-square-root
variance-stabilizing transform $g(p) = \tfrac{2}{\pi} \arcsin \sqrt{p}$.
Under the null the transformed points have approximately equal variance
across the whole unit interval, so departures in the tails are as
visible as departures in the middle. The interface matches
`geom_ppplot()`: supply a CDF via `fun` (parameters via `args`); the 95%
DKW/Massart band is carried to the stabilized scale.

``` r
ggplot(df_single, aes(sample = x)) +
  geom_spplot(fun = pnorm, null_type = "continuous")
```

<img src="man/figures/readme-spplot-1.png" alt="" width="60%" />

### Empirical PMF: `geom_epmf()`

`geom_epmf()` tabulates the empirical probability mass function—placing
mass $c_k / n$ at each distinct observed value $x_k$—and renders it as a
lollipop chart using the same visual conventions as `geom_pmf()`.

``` r
ggplot(df_single, aes(x = x)) +
  geom_epmf()
```

<img src="man/figures/readme-epmf-1.png" alt="" width="60%" />

**Multiple groups.**

``` r
ggplot(df_two, aes(x = x, color = group)) +
  geom_epmf()
```

<img src="man/figures/readme-epmf-grouped-1.png" alt="" width="60%" />

### Empirical cumulative hazard: `geom_echf()`

`geom_echf()` computes the empirical cumulative hazard function
$\hat{H}_n(x) = -\log(1 - \hat{F}_n(x))$ and renders it as a
right-continuous step function. A 95% simultaneous confidence band is
drawn by default, derived by transforming the DKW bounds on the CDF to
the cumulative hazard scale.

``` r
ggplot(df_single, aes(x = x)) +
  geom_echf()
```

<img src="man/figures/readme-echf-1.png" alt="" width="60%" />

**Multiple groups.**

``` r
ggplot(df_two, aes(x = x, color = group)) +
  geom_echf()
```

<img src="man/figures/readme-echf-grouped-1.png" alt="" width="60%" />

**Goodness-of-fit check.** Overlaying `geom_chf()` on `geom_echf()`
provides a visual test: if the theoretical cumulative hazard lies within
the confidence band, the data are consistent with the model.

``` r
ggplot(df_single, aes(x = x)) +
  geom_echf(show_points = FALSE, show_vert = FALSE) +
  geom_chf(cdf_fun = pnorm, xlim = range(df_single$x),
           args = list(mean = mean(df_single$x), sd = sd(df_single$x)),
           color = "red")
```

<img src="man/figures/readme-echf-gof-1.png" alt="" width="60%" />

## Censored Data Functions

When survival data are right-censored (some event times unobserved),
classical empirical estimators break down. The censored data family
provides Kaplan-Meier and Nelson-Aalen estimators that correctly account
for censoring.

``` r
set.seed(42)
n_cens <- 60
true_time <- rexp(n_cens, rate = 0.5)
cens_time <- rexp(n_cens, rate = 0.2)
df_cens <- data.frame(
  time   = pmin(true_time, cens_time),
  status = as.integer(true_time <= cens_time)
)
```

### Kaplan-Meier survival curve: `geom_ecdf_km()`

`geom_ecdf_km()` computes the Kaplan-Meier product-limit estimator from
right-censored data and renders it as a decreasing step function. The
`status` aesthetic indicates whether each observation is an event (1) or
censored (0). A simultaneous equal-precision confidence band and
censoring marks are drawn by default. The band covers the range set by
`ep_range`, by default from about the first 5% to the last 5% of the
events, because no band holds its level at the very ends of the curve.

``` r
ggplot(df_cens, aes(x = time, status = status)) +
  geom_ecdf_km()
```

<img src="man/figures/readme-km-1.png" alt="" width="60%" />

**Goodness-of-fit overlay.** Overlaying the theoretical survival curve
on the Kaplan-Meier estimate provides a visual check: if the curve lies
within the confidence band wherever the band is drawn, the data are
consistent with the model. Here we overlay the true $\text{Exp}(0.5)$
survival function.

``` r
ggplot(df_cens, aes(x = time, status = status)) +
  geom_ecdf_km(show_points = FALSE, show_vert = FALSE) +
  geom_survival(cdf_fun = pexp, xlim = c(0, max(df_cens$time)),
    args = list(rate = 0.5), color = "red")
```

<img src="man/figures/readme-km-gof-1.png" alt="" width="60%" />

### Nelson-Aalen cumulative hazard: `geom_echf_na()`

`geom_echf_na()` computes the Nelson-Aalen cumulative hazard estimator
from right-censored data and renders it as an increasing step function
with pointwise normal confidence intervals drawn as thin vertical bars
by default.

``` r
ggplot(df_cens, aes(x = time, status = status)) +
  geom_echf_na()
```

<img src="man/figures/readme-na-1.png" alt="" width="60%" />

## Getting help

- Browse the [vignette](vignettes/ggfunction.Rmd) for a guided
  walkthrough
- File bugs or feature requests at
  <https://github.com/dusty-turner/ggfunction/issues>
