# ggfunction (development version)

## Complex functions

* **`geom_function_complex()` draws functions of a complex variable.** Each point
  of the complex plane is colored by the value of the function there (domain
  coloring). `type = "contour"` traces curves of constant modulus, argument,
  real part or imaginary part, and draws no false lines along branch cuts or
  through poles.
* **`scale_fill_complex()` and `scale_colour_complex()` turn complex numbers into
  colors.** The hue is the argument, and `style` says what the lightness shows:
  `"modulus"` (the default), `"phase"`, `"bands"` or `"tiles"`. `palette` takes
  any function from complex numbers to colors. The scales are the default for
  every layer that maps a complex variable to `fill` or `colour`.
* **`guide_complex()`** is their legend, a disc of complex numbers.
* `vignette("complex-functions")` compares the styles.

## Statistical corrections

These changes alter plots. Each was found by checking what the package draws
against a relation that must hold; the checks are now part of the test suite
(see `inst/verification/README.md`).

* **Kaplan-Meier bands now reach their confidence level.** The default 95% band
  of `geom_ecdf_km()` contained the true survival curve in only about 83% of
  simulated samples. It now does so in at least 95% from 30 observations on,
  with and without censoring. The limits are computed on the
  arcsine-square-root scale (Borgan and Liestøl, 1990), and
  `ep_range = c(0.05, 0.95)` is the new default. As a consequence the band is
  wider, and it no longer spans every event time: it runs from about the first
  5% to the last 5% of the events and ends at an event, not at the end of
  follow-up. `ep_range = NULL` still spans every event time with a finite
  variance.
* **Densities are integrated reliably.** Routes that start from a density or a
  hazard (`pdf_fun`, `hf_fun`, and probability shading in `geom_pdf()`) could
  miss a narrow or distant peak and silently return 0. For example,
  `geom_pdf(fun = dnorm, args = list(mean = 100, sd = 1), xlim = c(96, 104),
  p = 0.975)` shaded the whole curve, and other parameter values gave an error.
  The support is now split around the modes of the function before it is
  integrated.
* **Transformed axes.** The bands of `geom_ecdf()` and `geom_echf()` and all of
  `geom_eqf()` ignored a transformed y scale, and `geom_eqf()` also applied a
  transformed x scale to the data. Empirical and survival layers were wrong on
  a reversed x scale, where they accumulated from the wrong end. All of them now
  show the same statistics on every scale. `geom_eqf()` accepts
  `aes(sample = )`, which no scale touches.
* **Discrete shading at attainable probabilities.** Sums of masses round, so a
  probability that some atoms attain exactly (such as 0.8 from 0.1 + 0.7) could
  shade one atom too many. The same applied to discrete HDRs.
* **Discrete layers with `xlim` but no `support`** started their first step at 0
  (or at 1 for survival) even when the window began inside the distribution, and
  shaded from the wrong place. The CDF just below the window is now evaluated.
* **Highest density regions** of `geom_pdf()` have exact end points and hold
  their coverage to about 1e-5. They were cut at points of the display grid.
* The `geom_eqf()` band was wrong between two of its jumps, where
  `p` passes the DKW half-width.
* `level` is validated wherever a band or interval is requested. The critical
  value of the Kaplan-Meier band no longer fails at levels of 0.5 or less.
* A quantile function that decreases, such as an upper-tail quantile function,
  is now rejected instead of being inverted to a wrong CDF.
* A function that returns a single number, such as the constant hazard
  `function(x) 1`, gave no curve where it had to be integrated, as in
  `geom_chf(hf_fun = )`. It is now evaluated point by point.
* Layers work without attaching the package. Several of them, such as
  `ggfunction::geom_ecdf()` and `ggfunction::geom_cdf_discrete()`, failed with
  "object 'Geom' not found" unless ggplot2 was attached.

## Curves and bands run to the edge of the panel

Some curves used to stop short of the panel edge and others did not, for no
reason that the reader could see. There is now one rule for all one-dimensional
layers: **a curve or band is drawn to the edge of the panel, unless what it shows
ends before that.** It ends before that in three cases.

* The quantity is not defined further out. Quantile functions and PP and SP plots
  end at probabilities 0 and 1. A density or hazard that jumps at the end of its
  support ends there.
* The data say nothing further out. Kaplan-Meier and Nelson-Aalen curves end at
  the last follow-up time, and `geom_echf()` at the largest observation.
* `xlim` covers only a part of the axis.

What this changes:

* `geom_pdf()`, `geom_survival()`, `geom_hf()`, `geom_chf()`, and
  `geom_function_1d_1d()` fill the panel when `xlim` is not given, as
  `geom_cdf()` did. All but the last also do so when `xlim` is the whole axis.
  `geom_function_1d_1d()` still stops exactly at its `xlim`, because that is the
  only way to say where a function is defined.
* A CDF, survival function or cumulative hazard that has reached its limit keeps
  it to the edge of the panel, so a survival function shown from time 0 on is 1
  to the left of it. A formula for a hazard shown from time 0 on is not used
  before time 0.
* `geom_echf()` ends at the largest observation, where the estimate becomes
  infinite. It was continued at its last finite value.
* `geom_ecdf_km()` stays at 0 to the panel edge when the last observation is an
  event. Without censoring it is now exactly the complement of `geom_ecdf()`.
* The band of `geom_qqplot()` runs to the panel edge, or to the end of the
  support. It used to stop a little beyond the outermost points, although it
  holds at every probability.
* The caps of the intervals of `geom_echf_na()` no longer widen the axis, which
  made a curve with `xlim = c(0, max(time))` stop just short of the edge.
* Cumulative hazards and quantile functions that go to infinity run off the
  panel. `geom_qf()` includes the probabilities 0 and 1.
* `geom_cdf_discrete()` and `geom_survival_discrete()` with an `xlim` inside the
  distribution, on a wider axis, were drawn flat past atoms at which they
  change. They now stop at the next atom.

Mistakes in the same code that are now fixed:

* `support` applies to functions that are given directly. `geom_pdf(fun =
  function(x) 2 * x, support = c(0, 1))` drew the formula outside of [0, 1] too.
* Shaded regions were drawn as a polygon that crossed itself under
  `scale_x_reverse()`, and rested on the wrong side under `coord_flip()`, like
  the sticks of `geom_pmf()`. `coord_flip()` also cut off `geom_cdf()` and the
  step layers in the wrong places.
* `geom_cdf()` without `xlim` ignored a mapping such as
  `aes(y = after_stat(cdf * 100))`. In the step layers such a mapping moved the
  curve but not its open circles.
* A density or hazard derived from a CDF or survival function was half of its
  value at the end of a support that was not declared.
* `geom_qf()` no longer inherits the aesthetics of the plot, like the other
  theoretical layers. It failed next to `geom_eqf()` with `aes(sample = )`.

## Function contours traced by isobandf

* `geom_function_2d_1d()` now contours a supplied function directly.
  [isobandf](https://github.com/dkahle/isobandf) traces the contours when it is
  installed, with an adaptive quadtree: a 17 x 17 discovery mesh refined to a
  65 x 65 lattice near the requested levels (`max_depth = 6`). A single explicit
  level such as `breaks = 0` costs a few hundred evaluations instead of 2,500.
* **isobandf is optional.** Without it, contours are traced on a regular
  50 x 50 grid, as in earlier versions, and a message says so once per session.
  Because the two can differ in detail, set `method` or `n` when a plot must
  look the same on every computer: `method = "grid"` (or any `n`) does not use
  isobandf. Any other `method`, and `contour_args`, are an error without it.
* New arguments `method` (any of isobandf's seven methods), `input` (the
  calling convention: `"point"`, the default and previous convention, or
  `"xy"`, `"scalar"` or `"data.frame"`) and `contour_args` (a named list of
  method controls: `min_depth`, `max_depth`, `lipschitz`, `project_depth`,
  `decider` and `refine`). Unknown, duplicated or inapplicable controls, and
  invalid values, are rejected before `fun` is called. Using these
  arguments on a raster or precomputed layer is an error.
* Numeric `breaks` go straight to the backend. Automatic breaks (`bins`,
  `binwidth`, or none) and break functions or formulas are computed from
  the pooled range of each panel's initial mesh, whose samples are then
  reused. If refinement finds values outside automatic breaks, the breaks
  are recomputed once for the whole layer; remaining gaps produce one
  warning.
* Function contours keep ggplot2's contour data contract: numeric `level`
  for lines; an ordered `level` factor with every interval (including
  empty ones) for bands, plus `level_low`, `level_high`, `level_mid` and a
  `subgroup` ring id that keeps holes with their shells. Interval labels
  gain precision until close breaks print distinctly.
* Under transformed scales, contours are sampled uniformly in panel
  coordinates and `fun` is evaluated at the inverse-transformed location,
  so contour lines are exact where they are drawn.
* Empty or entirely non-finite contour layers return zero rows with one
  warning; a fixed `colour` on contour lines no longer conflicts with the
  default `colour = after_stat(level)` mapping.

## Correctness overhaul

This release implements the July 2026 correctness review: a package-wide
coordinate contract, exact probability computations, structural input
validation, and repaired survival/diagnostic statistics. Externally visible
changes are listed below.

### Transformed scales and the coordinate contract

* All public `xlim`, `ylim`, `support`, `support_x`, and `support_y`
  arguments are now interpreted in **data coordinates**. Under a transformed
  position scale (log, log10, reverse, ...), evaluation grids are built
  evenly in panel (transformed) space, functions are evaluated at the
  inverse-transformed data-space values, and output positions are
  transformed exactly once. This intentionally differs from
  `ggplot2::stat_function()`, which treats its `xlim` as transformed
  scale-space: `geom_function_1d_1d(fun = identity, xlim = c(1, 100)) +
  scale_x_log10()` now evaluates at data values 1..100 (panel positions
  0..2), where `stat_function()` would evaluate at 10^1..10^100.
* Generated-position stats retain raw evaluation values alongside panel
  positions as computed variables: `x_eval`/`y_eval` (evaluation points),
  `y_raw`, `density`, `mass`, `cdf`, `survival`, `hazard`, `cumhazard`,
  `q`, and `sample`, accessible via `after_stat()`.
* 2D grids (rasters, contours, PMF lattices) are panel-uniform under
  transformed scales; vector- and stream-field types
  (`geom_function_2d_2d()`), which delegate to ggvfields in raw
  coordinates, now reject transformed position scales with a clear error
  instead of drawing an incorrect plot.
* Mathematical baselines and probability endpoints (density/mass/hazard
  zero, probability 0 and 1) train scales only when finite under the active
  transformation; otherwise they are retained as metadata and
  baseline-anchored geometry is clipped to the visible panel boundary with
  one documented warning (e.g. under `scale_y_log10()`).
* `dt` in `geom_function_1d_2d()` is now an exact positive step magnitude:
  evaluations are exactly `dt` apart, the terminal endpoint is appended when
  the span is not an exact multiple, reversed `tlim` steps backwards, and
  invalid values error at construction. Previously `dt` was converted to an
  approximate point count.

### Probability computation fixes

* CDF/PDF/survival shading boundaries are now exact distributional
  quantiles computed once per group in the Stat from raw probabilities —
  independent of grid resolution and y scale. Raw boundaries are exposed as
  `shade_x_lower_raw`/`shade_x_upper_raw` (with `shade_lower`/`shade_upper`
  for `geom_pdf()`); a boundary outside `xlim` keeps its exact metadata and
  clips visually instead of being clamped to the window edge (the previous
  "not reached" warning is gone because nothing is misdrawn anymore).
* Function-only `geom_cdf()` layers now have a finite default evaluation
  range with documented precedence (explicit `xlim`, then a trained scale
  window, then finite `support`, then the panel fallback `c(0, 1)`); they
  previously warned and drew nothing.
* Hazard conversions are numerically stable deep in the tail: the
  survival route uses the logarithmic derivative, PDF routes divide by an
  upper-tail integral, and a CDF-only route warns when `F(x)` has rounded
  to 1 (`as_hf_1d(survival_fun = function(x) exp(-x))` is now exactly 1 at
  x = 40 instead of 0). Hazard-derived CHF/CDF/survival/PDF values are exact
  at support endpoints (`H = Inf`, `F = 1`, `S = 0`, density 0) without
  spurious integration warnings, and `hf_lower` is validated against the
  upper support endpoint.
* The direct discrete quantile-function route recovers exact cumulative
  boundaries by monotone bisection, so rare atoms (e.g.
  `qbinom(size = 1, prob = 0.99995)`) are no longer dropped; bounded integer
  support is inferred from `Q(0)`/`Q(1)` up to an internal 10,000-point cap
  (supply `support`, `pmf_fun`, or `cdf_fun` beyond it); zero-mass support
  points are dropped from QF geometry; and an unverified observed maximum is
  no longer pinned to probability 1.
* Narrowed discrete windows (`xlim` inside `support`) preserve true
  predecessor values: the first visible CDF step starts at F of the
  preceding support point rather than 0, survival at S rather than 1, and
  the QF at its true left boundary.

### Validation (two tiers: structure errors, plausibility alerts)

* PMFs are evaluated exactly once per Stat computation and structurally
  validated: numeric output, one value per support point, finite,
  non-negative, positive total. Structural invalidity always errors —
  independent of `options(ggfunction.check)` — because no coherent display
  exists for such input.
* Distributional plausibility is a diagnostic tier that alerts and
  proceeds: a PMF whose declared support carries total mass measurably
  different from 1 (beyond 1e-2), direct discrete survival/CDF values
  outside [0, 1] beyond roundoff (roundoff excursions are clamped), and
  non-monotone cumulative sources all alert and are drawn as declared. The
  discrete constructors (`geom_pmf()`, `geom_pmf_2d()`,
  `geom_cdf_discrete()`, `geom_survival_discrete()`, `geom_qf_discrete()`)
  gained a `check` argument; these diagnostics are silenced by
  `check = FALSE` or `options(ggfunction.check = FALSE)`.
* Separately, a request for a quantity the declared object does not possess
  warns unconditionally rather than fabricating an answer: a shading
  probability exceeding the mass attained on a (possibly truncated)
  declared support warns and shades the attainable region, and the discrete
  quantile function simply ends at the attained mass instead of pinning the
  observed maximum to probability 1.
* Probability shading arguments share one strict validator across geoms:
  scalar `p` in (0, 1), `p_lower`/`p_upper` supplied together with
  `p_lower < p_upper`, no `p` alongside the pair, and
  `shade_outside = TRUE` only with a complete pair.
* Plotting-position offsets `a` in `geom_ppplot()`, `geom_spplot()` and
  `geom_qqplot()` must lie in [0, 1), checked when the layer is
  constructed. Such offsets keep each plotting position between
  `(i - 1)/n` and `i/n`, which the DKW band's coverage guarantee requires;
  previously any offset giving increasing positions in (0, 1) was accepted,
  and at `a = -10` the nominal 95% PP band covered only about 91% of
  samples. `band_max` must be `NULL`, `Inf`, or one finite non-negative
  number.

### Survival and empirical statistics

* Logical and integer 0/1 `status` now produce identical Kaplan-Meier and
  Nelson-Aalen results: status is normalized before ggplot2's implicit
  grouping, so a logical status no longer splits the risk set into
  event-only and censor-only curves. Factor and character status vectors
  are rejected with a clear error instead of being interpreted through
  their integer codes.
* Constructor-local mappings (e.g. `geom_ecdf(aes(x = z))`,
  `geom_ecdf_km(aes(x = time, status = status))`) now reach every auxiliary
  layer (bands, censor marks, intervals) and produce the same statistics as
  plot-global mappings.
* The equal-precision KM confidence band no longer draws a false zero-width
  interval at a terminal event where the Greenwood variance is singular.
  `geom_ecdf_km()` gained `ep_range = c(a_L, a_U)` to set the
  equal-precision domain. Invalid domains omit the band with a warning or
  error directly — never a pointwise-normal fallback.
* All-censored data now draw S(t) = 1 (KM) and H(t) = 0 (Nelson-Aalen)
  over the observed follow-up instead of nothing; curves extend
  horizontally through trailing censoring; each grouped curve stops at its
  own maximum follow-up; and censor marks no longer change the trained
  x domain.
* The `geom_echf()` band now covers the whole line, as the `geom_ecdf()`
  band does: it runs to the left and right panel edges instead of stopping
  at the first and last observations. Upper limits above `band_max`
  (default `log(2n)`), including the infinite ones where `F_n + eps >= 1`,
  are drawn open-ended to the top panel edge instead of being flattened at
  the cap, which understated them and could exclude the true cumulative
  hazard. The clipping message is gone. `band_max = Inf` draws every finite
  upper limit exactly.
* Ribbons now always mean simultaneous confidence bands and error bars
  always mean pointwise intervals. `geom_echf_na(conf_geom = "ribbon")`,
  which drew the pointwise Nelson-Aalen intervals as a ribbon, now errors,
  and `StatECHFNABand` is no longer exported.
* Probability-valued geoms (CDF/ECDF/survival/KM, and the QF/PP/SP
  probability axes) train their scales on the transform-valid mathematical
  endpoints 0 and 1, including in narrowed windows; cumulative hazards
  train on raw zero when the transformation allows it.

### Diagnostic (PP/SP/QQ) plots

* The canonical input aesthetic is now the non-positional
  `aes(sample = )` (as in `ggplot2::stat_qq()`), so the null CDF/quantile
  function always receives raw observations even under transformed output
  scales. Legacy `aes(x = )` still works on identity x scales with a
  deprecation warning and aborts under a transformed x scale. The new
  vignette `vignette("sample-aesthetic")` documents the failure mode this
  prevents in detail.
* PP/SP confidence bands are continuous-null procedures and now require an
  explicit declaration: `geom_ppplot()`/`geom_spplot()` gained
  `null_type` (`"continuous"`/`"discrete"`); a band request without it, or
  with a discrete null, errors at construction. The point diagnostic with
  `conf_int = FALSE` needs no declaration. QQ plots are unaffected.

### Other user-visible changes

* `geom_cdf()` and `geom_survival()` probability shading now defaults to a
  translucent fill (alpha 0.35, matching `geom_pdf()`) instead of opaque
  grey; a supplied `alpha` aesthetic overrides, and the curve itself keeps
  full opacity. Shaded regions are translucent by default across the
  package.

* `geom_pdf_2d()` now requires a finite function domain for a
  function-only layer (`xlim`/`ylim`, or `hdr_xlim`/`hdr_ylim` for HDR
  types); the raster type previously defaulted silently to `[-1, 1]^2`
  while HDR types warned and drew nothing.
* Contour scalar fields (`geom_function_2d_1d()`) populate every facet
  with an equivalent grid, accept precomputed `x`/`y`/`z` data with
  `fun = NULL`, and preserve auxiliary mapped aesthetics; raster mode maps
  `fill = after_stat(z)` by default in both `geom_function_2d_1d()` and
  `stat_function_2d_1d()`, retaining it under auxiliary mappings.
* `geom_function_1d_1d()` honors `colour`/`color` and mapped colour/fill
  (fixed defaults moved into the geom); shading inserts exact
  `shade_from`/`shade_to` evaluation rows and trains the zero baseline;
  fill that varies within one shaded group errors clearly.
* Unshaded discrete pieces dim multiplicatively (0.3 x the resolved alpha),
  so a low user alpha can never render dimmed pieces more opaque than
  highlighted ones; HDR labels use an adaptive-precision formatter so close
  coverages (e.g. 0.5001 and 0.5004) get distinct labels.
* Overriding a package-added default mapping with a static aesthetic no
  longer triggers a duplicated-aesthetic warning; genuinely user-duplicated
  aesthetics keep ggplot2's native diagnostics.
* Attaching ggfunction no longer touches the RNG (`.Random.seed`); the
  citation reminder is deterministic and can be silenced with
  `options(ggfunction.quiet = TRUE)`.
* ggfunction now requires ggplot2 >= 4.0.0 (the package already relied on
  scale-transformation accessors introduced after the previously declared
  minimum).

## Earlier development changes

* `geom_qf()` and `geom_survival()` gained an `hf_fun` source (with
  `hf_lower`), so quantile and survival curves can now be derived from a hazard
  function like the other continuous distribution geoms.
* `geom_qf()` gained `xlim` (the drawn probability range) and `check`/
  `check_tol` validity diagnostics.
* `geom_survival()` gained probability shading (`p`, `lower.tail`,
  `p_lower`/`p_upper`, and a `fill` argument), mirroring `geom_cdf()`, plus
  `check`/`check_tol` diagnostics that replace the previous unconditional
  monotonicity warning.
* `geom_hf()` and `geom_chf()` gained `check`/`check_tol` validity diagnostics
  (non-negativity, and monotonicity for cumulative hazards).
* The discrete step geoms `geom_cdf_discrete()`, `geom_survival_discrete()`,
  and `geom_qf_discrete()` gained tail/interval shading (`p`, `lower.tail`,
  `p_lower`/`p_upper`, `shade_outside`) consistent with `geom_pmf()`:
  highlighted atoms draw at full opacity while the rest are dimmed.
* Fixed a bug where `geom_pdf()`, `geom_cdf()`, `geom_survival()`, and
  `geom_hf()` silently overrode a user-supplied `colour` argument (or a mapped
  `colour`/`fill` aesthetic) with their fixed `color` default, drawing the
  layer in black and emitting a duplicated-aesthetics warning.

# ggfunction 0.1.0

* Initial release of mathematical-function taxonomy layers:
  `geom_function_1d_1d()`, `geom_function_1d_2d()`,
  `geom_function_2d_1d()`, and `geom_function_2d_2d()`.
* Added centralized internal conversion helpers for continuous distribution
  routes among PDFs, CDFs, survival functions, quantile functions, hazards, and
  cumulative hazards.
* Added theoretical probability layers for PDF/PMF, CDF, survival, quantile,
  hazard, and cumulative-hazard displays, including support-aware tail,
  interval, and HDR shading where supported.
* `geom_pmf()` gained a `type` argument to render a probability mass function as
  bars (`type = "bar"`) in addition to the default lollipop display, with the
  same cumulative/HDR shading in both modes.
* Added bivariate probability layers for theoretical PDF and PMF displays,
  including HDR/raster behavior for PDFs and point/tile behavior for PMFs.
* Added empirical complete-data layers: `geom_ecdf()` and `geom_eqf()` with
  DKW/Massart bands, `geom_epmf()` as an empirical mass/lollipop display, and
  `geom_echf()` as a complete-data empirical cumulative-hazard display with a
  transformed DKW band.
* Added diagnostic layers `geom_ppplot()`, `geom_qqplot()`, and
  `geom_spplot()`, including support for fully specified null references and a
  clear fitted-null caveat for inferred parameters.
* Added censored-data layers: `geom_ecdf_km()` for Kaplan-Meier survival curves
  and `geom_echf_na()` for Nelson-Aalen cumulative hazards, with distinct
  confidence-display conventions for simultaneous bands versus pointwise
  intervals.
* Added `support` arguments to continuous theoretical distribution geoms so
  numerical integration, inversion, endpoint checks, and probability shading
  are separated from the visible `xlim` display window.
* Updated `geom_pdf()` probability shading so `p`, `p_lower`, and `p_upper`
  refer to distributional probabilities over `support` instead of mass
  renormalized over `xlim`.
* Added `hdr_xlim` for univariate PDF HDR shading and `hdr_xlim`/`hdr_ylim`
  controls for bivariate HDR delegation.
* `geom_echf_na()` draws pointwise Nelson-Aalen confidence intervals as gray
  error bars at event times (`conf_geom = "errorbar"`), visually
  distinguishing them from the simultaneous Kaplan-Meier ribbon band;
  `conf_geom = "none"` suppresses them.
* Added manual benchmark and accuracy scripts under `inst/benchmarks/` for
  future manuscript evidence.
