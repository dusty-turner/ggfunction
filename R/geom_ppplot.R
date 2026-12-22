#' PP, QQ, and Stabilized Probability Diagnostic Plots
#'
#' `geom_ppplot()`, `geom_qqplot()`, and `geom_spplot()` create one-sample
#' probability-probability, quantile-quantile, and stabilized probability
#' diagnostic layers for comparing a sample to a fully specified null
#' distribution. Each draws the order-statistic points, an optional identity
#' line, and a simultaneous 95% DKW/Massart confidence band by default.
#'
#' @details
#' Suppose \eqn{X_1, \ldots, X_n} are compared against a fully specified null
#' distribution \eqn{F_0}, with quantile function
#' \eqn{Q_0 = F_0^{\leftarrow}}. Let
#' \eqn{x_{(1)} \le \cdots \le x_{(n)}} denote the sample order statistics and
#' let \eqn{p_i} be the plotting positions returned by [stats::ppoints()], which
#' by default are \eqn{p_i = (i - 0.5) / n}.
#'
#' A probability-probability (PP) plot displays
#' \eqn{F_0(x_{(i)})} against \eqn{p_i}. A quantile-quantile (QQ) plot displays
#' \eqn{x_{(i)}} against \eqn{Q_0(p_i)}. A stabilized probability (SP) plot
#' applies Michael's arcsine-square-root variance-stabilizing transform
#' \deqn{
#'   g(p) = \frac{2}{\pi}\sin^{-1}\sqrt{p}
#' }
#' to both PP coordinates, displaying \eqn{g\{F_0(x_{(i)})\}} against
#' \eqn{g(p_i)}. In each case, agreement with the null model is represented by
#' the identity line \eqn{y = x}. Michael (1983) discusses acceptance regions for
#' PP, QQ, and stabilized probability plots.
#'
#' The confidence band is based on the probability integral transform: under
#' \eqn{H_0: F_X = F_0}, the transformed observations
#' \eqn{U_i = F_0(X_i)} are iid \eqn{\mathrm{Uniform}(0, 1)}. The
#' Dvoretzky--Kiefer--Wolfowitz/Massart inequality gives, with
#' \eqn{\alpha = 1 - \mathrm{level}},
#' \deqn{
#'   \varepsilon_{n,\alpha} =
#'   \sqrt{\frac{\log(2/\alpha)}{2n}} .
#' }
#' Thus the PP band is drawn on the probability scale as
#' \deqn{
#'   \max(0, p - \varepsilon_{n,\alpha})
#'   \le F_0(x_{(i)}) \le
#'   \min(1, p + \varepsilon_{n,\alpha}),
#' }
#' the SP band is obtained by applying \eqn{g(\cdot)} to the probability
#' coordinates and these probability limits, and the QQ band is obtained by
#' transforming these probability limits back to
#' the data scale:
#' \deqn{
#'   Q_0\{\max(0, p - \varepsilon_{n,\alpha})\}
#'   \le x_{(i)} \le
#'   Q_0\{\min(1, p + \varepsilon_{n,\alpha})\}.
#' }
#' The band of `geom_qqplot()` holds at every probability, so it runs to the edge
#' of the panel, or to the end of the support of \eqn{F_0} if that comes first.
#' It does not affect the default x and y scales, which are determined by the
#' QQ points.
#'
#' Points far from the identity line, and especially points outside the band,
#' are visual evidence against the specified null distribution. The band is
#' finite-sample and distribution-free for a fully specified \eqn{F_0}; if
#' parameters are estimated from the same data, the display is best interpreted
#' as an informal diagnostic. Under the fully specified-null assumptions, DKW
#' bands can be conservative, so power can be low.
#'
#' @inheritParams ggplot2::geom_point
#' @param fun Null distribution function. For `geom_ppplot()` and
#'   `geom_spplot()`, this is a CDF such as [pnorm]. For `geom_qqplot()`, this
#'   is a quantile function such as [qnorm].
#' @param pdf_fun,cdf_fun,survival_fun,qf_fun,hf_fun Alternate null
#'   distribution representations. `geom_ppplot()` and `geom_spplot()` accept
#'   `pdf_fun`, `survival_fun`, `qf_fun`, or `hf_fun` and convert them to a CDF.
#'   `geom_qqplot()` accepts `cdf_fun`, `pdf_fun`, `survival_fun`, or `hf_fun`
#'   and converts them to a quantile function.
#' @param hf_lower Lower integration limit for `hf_fun`. Defaults to `-Inf`.
#' @param args A named list of additional arguments passed to the supplied
#'   distribution function.
#' @param null_type Declares the type of the null distribution for
#'   `geom_ppplot()` and `geom_spplot()`: `"continuous"` or `"discrete"`.
#'   The PP/SP confidence bands are continuous-null procedures, so a band
#'   request (`conf_int = TRUE`) requires `null_type = "continuous"`;
#'   declaring `"discrete"` with a band aborts. With `conf_int = FALSE` the
#'   point diagnostic needs no declaration and remains interpretable for
#'   discrete nulls (ties then reflect the null's atoms). An arbitrary R
#'   function cannot be classified reliably, so the declaration is explicit
#'   rather than guessed. `geom_qqplot()` has no such restriction.
#' @param conf_int Logical. If `TRUE` (the default), draw a simultaneous
#'   DKW/Massart confidence band.
#' @param level Confidence level for the DKW band. Defaults to `0.95`.
#' @param conf_alpha Alpha (transparency) of the confidence ribbon. Defaults
#'   to `0.4`.
#' @param band_n Number of points used to draw the DKW ribbon. Defaults to
#'   `501`.
#' @param a Plotting-position offset passed to [stats::ppoints()], a number in
#'   \eqn{[0, 1)}. Defaults to `1 / 2`, giving \eqn{p_i = (i - 0.5) / n}. Such
#'   offsets keep each plotting position between \eqn{(i - 1)/n} and
#'   \eqn{i/n}, which the confidence band's coverage guarantee requires.
#' @param identity_line Logical. If `TRUE` (the default), draw the reference
#'   line \eqn{y = x}.
#' @param line_color,line_linetype,line_linewidth Appearance of the identity
#'   line.
#' @param shape,size,stroke Optional fixed point appearance. Defaults to `NULL`
#'   so the corresponding [ggplot2::geom_point()] defaults are used.
#' @param color Optional fixed point colour. When `NULL`, PP and SP plots map
#'   `colour` to the sorted sample value and QQ plots map `colour` to the
#'   plotting position.
#'
#' @section Computed variables:
#' These are calculated by the `stat` part of the layer and can be accessed
#' with [ggplot2::after_stat()].
#' \describe{
#'   \item{`after_stat(x)`}{Theoretical probabilities for PP plots,
#'   stabilized theoretical probabilities for SP plots, or theoretical
#'   quantiles for QQ plots.}
#'   \item{`after_stat(y)`}{Observed probabilities for PP plots, stabilized
#'   observed probabilities for SP plots, or observed sample quantiles for QQ
#'   plots.}
#'   \item{`after_stat(p)`}{Plotting positions returned by [stats::ppoints()].}
#'   \item{`after_stat(theoretical)`}{Theoretical probabilities, stabilized
#'   theoretical probabilities, or quantiles.}
#'   \item{`after_stat(observed)`}{Observed probabilities, stabilized observed
#'   probabilities, or sample quantiles.}
#'   \item{`after_stat(sample)`}{Sorted sample values.}
#'   \item{`after_stat(n)`}{Sample size after removing non-finite values.}
#'   \item{`after_stat(ymin)` and `after_stat(ymax)`}{Lower and upper confidence
#'   band limits for PP and SP plots when `conf_int = TRUE`. For QQ plots the
#'   band limits are exposed as `after_stat(qq_ymin)` and `after_stat(qq_ymax)`.}
#' }
#'
#' @section Aesthetics:
#' The canonical input aesthetic is the non-positional `sample`, holding the
#' raw observations (as in [ggplot2::stat_qq()]); ggplot2 never transforms
#' it, so the null CDF or quantile function always receives raw values even
#' under transformed output scales. The legacy `aes(x = )` input remains
#' supported on identity x scales for one deprecation cycle (with a
#' warning); under a transformed x scale it aborts, because the raw
#' observations cannot be reconstructed after the position transform. See
#' `vignette("sample-aesthetic", package = "ggfunction")` for a full account
#' of the failure mode this design prevents.
#'
#' `geom_ppplot()`, `geom_spplot()`, and `geom_qqplot()` require the following
#' aesthetic:
#' \describe{
#'   \item{`x`}{Observed sample values.}
#' }
#' They also understand point aesthetics such as `alpha`, `colour`/`color`,
#' `fill`, `group`, `shape`, `size`, and `stroke`; confidence-band aesthetics
#' such as `fill` and `alpha`; and identity-line parameters supplied through
#' `line_color`, `line_linetype`, and `line_linewidth`.
#'
#' @return A list of ggplot2 layers.
#'
#' @references
#' Michael, J. R. (1983). The stabilized probability plot. *Biometrika*,
#' 70(1), 11--17. \doi{10.1093/biomet/70.1.11}.
#'
#' @examples
#' set.seed(1)
#' df <- data.frame(x = rnorm(50))
#'
#' ggplot(df, aes(sample = x)) +
#'   geom_ppplot(fun = pnorm, null_type = "continuous") +
#'   coord_equal()
#'
#' ggplot(df, aes(sample = x)) +
#'   geom_spplot(fun = pnorm, null_type = "continuous") +
#'   coord_equal()
#'
#' ggplot(df, aes(sample = x)) +
#'   geom_qqplot(fun = qnorm) +
#'   coord_equal()
#'
#' # Parameterized null distribution via `args`
#' df2 <- data.frame(x = rnorm(50, mean = 2, sd = 2))
#' ggplot(df2, aes(sample = x)) +
#'   geom_ppplot(fun = pnorm, args = list(mean = 2, sd = 2),
#'               null_type = "continuous") +
#'   coord_equal()
#'
#' # Use fixed black points by setting a fixed colour.
#' ggplot(df, aes(sample = x)) +
#'   geom_qqplot(fun = qnorm, colour = "black") +
#'   coord_equal()
#'
#' # Or add a spectral/rainbow colour scale explicitly.
#' ggplot(df, aes(sample = x)) +
#'   geom_qqplot(fun = qnorm) +
#'   scale_colour_gradientn(colors = grDevices::rainbow(10)) +
#'   coord_equal()
#'
#'
#' @name geom_ppplot
#' @aliases geom_spplot geom_qqplot StatPPPlot StatPPPlotBand StatSPPlot StatSPPlotBand StatQQPlot StatQQPlotBand
#' @importFrom ggplot2 GeomPoint GeomRibbon
#' @export
geom_ppplot <- function(
    mapping = NULL,
    data = NULL,
    stat = StatPPPlot,
    position = "identity",
    ...,
    na.rm = FALSE,
    show.legend = NA,
    inherit.aes = TRUE,
    fun = NULL,
    pdf_fun = NULL,
    survival_fun = NULL,
    qf_fun = NULL,
    hf_fun = NULL,
    hf_lower = -Inf,
    args = list(),
    null_type = NULL,
    conf_int = TRUE,
    level = 0.95,
    conf_alpha = 0.4,
    band_n = 501,
    a = 1 / 2,
    identity_line = TRUE,
    line_color = "red",
    line_linetype = "dashed",
    line_linewidth = 0.5,
    shape = NULL,
    size = NULL,
    stroke = NULL,
    color = NULL
) {
  if (isTRUE(conf_int)) {
    require_continuous_null(null_type)
  } else if (!is.null(null_type)) {
    match.arg(null_type, c("continuous", "discrete"))
  }

  diagnostic_plot_layers(
    mapping = mapping, data = data, stat = stat, position = position,
    dots = list(...), na.rm = na.rm, show.legend = show.legend,
    inherit.aes = inherit.aes,
    source = list(
      fun = fun, pdf_fun = pdf_fun, survival_fun = survival_fun,
      qf_fun = qf_fun, hf_fun = hf_fun, hf_lower = hf_lower, args = args
    ),
    conf_int = conf_int, level = level, conf_alpha = conf_alpha,
    band_n = band_n, a = a,
    identity_line = identity_line, line_color = line_color,
    line_linetype = line_linetype, line_linewidth = line_linewidth,
    shape = shape, size = size, stroke = stroke, color = color,
    colour_mapping = aes(colour = after_stat(sample)),
    band_stat = StatPPPlotBand,
    band_geom = GeomRibbon,
    band_mapping = NULL,
    band_source = FALSE,
    labels = c(
      x = "Theoretical probabilities",
      y = "Observed probabilities",
      colour = "x"
    )
  )
}

#' @rdname geom_ppplot
#' @export
geom_spplot <- function(
    mapping = NULL,
    data = NULL,
    stat = StatSPPlot,
    position = "identity",
    ...,
    na.rm = FALSE,
    show.legend = NA,
    inherit.aes = TRUE,
    fun = NULL,
    pdf_fun = NULL,
    survival_fun = NULL,
    qf_fun = NULL,
    hf_fun = NULL,
    hf_lower = -Inf,
    args = list(),
    null_type = NULL,
    conf_int = TRUE,
    level = 0.95,
    conf_alpha = 0.4,
    band_n = 501,
    a = 1 / 2,
    identity_line = TRUE,
    line_color = "red",
    line_linetype = "dashed",
    line_linewidth = 0.5,
    shape = NULL,
    size = NULL,
    stroke = NULL,
    color = NULL
) {
  if (isTRUE(conf_int)) {
    require_continuous_null(null_type)
  } else if (!is.null(null_type)) {
    match.arg(null_type, c("continuous", "discrete"))
  }

  diagnostic_plot_layers(
    mapping = mapping, data = data, stat = stat, position = position,
    dots = list(...), na.rm = na.rm, show.legend = show.legend,
    inherit.aes = inherit.aes,
    source = list(
      fun = fun, pdf_fun = pdf_fun, survival_fun = survival_fun,
      qf_fun = qf_fun, hf_fun = hf_fun, hf_lower = hf_lower, args = args
    ),
    conf_int = conf_int, level = level, conf_alpha = conf_alpha,
    band_n = band_n, a = a,
    identity_line = identity_line, line_color = line_color,
    line_linetype = line_linetype, line_linewidth = line_linewidth,
    shape = shape, size = size, stroke = stroke, color = color,
    colour_mapping = aes(colour = after_stat(sample)),
    band_stat = StatSPPlotBand,
    band_geom = GeomRibbon,
    band_mapping = NULL,
    band_source = FALSE,
    labels = c(
      x = "Stabilized theoretical probabilities",
      y = "Stabilized observed probabilities",
      colour = "x"
    )
  )
}

#' @rdname geom_ppplot
#' @export
geom_qqplot <- function(
    mapping = NULL,
    data = NULL,
    stat = StatQQPlot,
    position = "identity",
    ...,
    na.rm = FALSE,
    show.legend = NA,
    inherit.aes = TRUE,
    fun = NULL,
    cdf_fun = NULL,
    pdf_fun = NULL,
    survival_fun = NULL,
    hf_fun = NULL,
    hf_lower = -Inf,
    args = list(),
    conf_int = TRUE,
    level = 0.95,
    conf_alpha = 0.4,
    band_n = 501,
    a = 1 / 2,
    identity_line = TRUE,
    line_color = "red",
    line_linetype = "dashed",
    line_linewidth = 0.5,
    shape = NULL,
    size = NULL,
    stroke = NULL,
    color = NULL
) {
  diagnostic_plot_layers(
    mapping = mapping, data = data, stat = stat, position = position,
    dots = list(...), na.rm = na.rm, show.legend = show.legend,
    inherit.aes = inherit.aes,
    source = list(
      fun = fun, cdf_fun = cdf_fun, pdf_fun = pdf_fun,
      survival_fun = survival_fun, hf_fun = hf_fun, hf_lower = hf_lower,
      args = args
    ),
    conf_int = conf_int, level = level, conf_alpha = conf_alpha,
    band_n = band_n, a = a,
    identity_line = identity_line, line_color = line_color,
    line_linetype = line_linetype, line_linewidth = line_linewidth,
    shape = shape, size = size, stroke = stroke, color = color,
    colour_mapping = aes(colour = after_stat(p)),
    band_stat = StatQQPlotBandUnscaled,
    band_geom = GeomQQPlotRibbon,
    band_mapping = aes(
      qq_x = after_stat(qq_x),
      qq_ymin = after_stat(qq_ymin),
      qq_ymax = after_stat(qq_ymax)
    ),
    band_source = TRUE,
    labels = c(
      x = "Theoretical quantiles",
      y = "Observed quantiles",
      colour = "p"
    )
  )
}

#' Require a declared continuous null distribution for a PP or SP band.
#'
#' The band rests on the probability integral transform, which gives uniform
#' variables only when the null distribution is continuous.
#' @noRd
require_continuous_null <- function(null_type) {
  if (is.null(null_type)) {
    cli::cli_abort(c(
      "PP/SP confidence bands assume a continuous null distribution; declare {.arg null_type}.",
      "i" = 'Use {.code null_type = "continuous"} to keep the band, or {.code conf_int = FALSE} for the point diagnostic alone.'
    ))
  }
  null_type <- match.arg(null_type, c("continuous", "discrete"))
  if (null_type == "discrete") {
    cli::cli_abort(c(
      "PP/SP confidence bands are continuous-null procedures and are invalid for a discrete null.",
      "i" = "Use {.code conf_int = FALSE}; the point diagnostic remains interpretable for discrete nulls."
    ))
  }
  invisible(null_type)
}

#' Shared constructor of the PP, SP and QQ plots.
#'
#' The three plots have the same layers: a band, an identity line, and the
#' order-statistic points. They differ in their stats, in the calculated
#' variable that colours the points (`colour_mapping`), and in their labels.
#' `source` holds the arguments that define the null distribution. The points
#' always need it; the band needs it only on the quantile scale
#' (`band_source`), because PP and SP bands do not depend on the null.
#' `band_mapping` names the output of a band stat that is not in the standard
#' columns `ymin` and `ymax`.
#' @noRd
diagnostic_plot_layers <- function(
    mapping, data, stat, position, dots, na.rm, show.legend, inherit.aes,
    source, conf_int, level, conf_alpha, band_n, a,
    identity_line, line_color, line_linetype, line_linewidth,
    shape, size, stroke, color,
    colour_mapping, band_stat, band_geom, band_mapping, band_source, labels
) {
  validate_ppoints_offset(a)
  if (conf_int) validate_conf_level(level)

  point_aes_params <- normalise_colour_params(dots)
  has_fixed_colour <- "colour" %in% names(point_aes_params) || !is.null(color)

  default_mapping <- aes(y = after_stat(y))
  point_stat <- stat
  if (!has_fixed_colour) {
    if (inherits(stat, "ggproto")) {
      point_stat <- ggplot2::ggproto(NULL, stat, default_aes = colour_mapping)
    } else {
      default_mapping <- modifyList(default_mapping, colour_mapping)
    }
  }
  mapping <- if (is.null(mapping)) {
    default_mapping
  } else {
    modifyList(default_mapping, mapping)
  }

  point_params <- c(source, list(a = a, na.rm = na.rm))
  point_params$shape <- shape
  point_params$size <- size
  point_params$stroke <- stroke
  point_params <- c(point_params, point_aes_params)
  if (!is.null(color)) point_params$colour <- color

  layers <- list()

  if (conf_int) {
    layers <- c(layers, list(layer(
      data = data,
      mapping = if (is.null(band_mapping)) {
        band_input_mapping(mapping)
      } else {
        merge_input_mapping(mapping, band_mapping)
      },
      stat = band_stat,
      geom = band_geom,
      position = position,
      show.legend = FALSE,
      inherit.aes = inherit.aes,
      params = c(if (band_source) source, list(
        na.rm = na.rm,
        level = level,
        band_n = band_n,
        a = a,
        fill = "grey60",
        linewidth = 0,
        alpha = conf_alpha
      ))
    )))
  }

  if (identity_line) {
    layers <- c(layers, list(ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      colour = line_color,
      linetype = line_linetype,
      linewidth = line_linewidth,
      show.legend = FALSE
    )))
  }

  c(
    layers,
    list(diagnostic_layer(
      data = data,
      mapping = mapping,
      stat = point_stat,
      geom = GeomPoint,
      position = position,
      show.legend = show.legend,
      inherit.aes = inherit.aes,
      params = point_params
    )),
    list(default_labs_component(
      x = labels[["x"]],
      y = labels[["y"]],
      colour = if (has_fixed_colour) NULL else labels[["colour"]]
    ))
  )
}

#' @rdname geom_ppplot
#' @export
StatPPPlot <- ggproto("StatPPPlot", Stat,
  required_aes = "sample|x",

  compute_group = function(data, scales, fun = NULL, pdf_fun = NULL,
                           survival_fun = NULL, qf_fun = NULL, hf_fun = NULL,
                           hf_lower = -Inf, args = NULL, a = 1 / 2,
                           na.rm = FALSE) {
    check_cdf_sources(fun, pdf_fun, survival_fun, qf_fun, hf_fun)

    ord <- order_stat_sample(raw_sample(data, scales), na.rm = na.rm, a = a)
    if (nrow(ord) == 0L) return(data.frame())

    cdf_fun <- make_cdf_function(
      fun = fun,
      pdf_fun = pdf_fun,
      survival_fun = survival_fun,
      qf_fun = qf_fun,
      hf_fun = hf_fun,
      hf_lower = hf_lower,
      args = args,
      hint = ord$sample
    )
    observed <- cdf_fun(ord$sample)

    # The null CDF consumed raw observations; display positions are
    # transformed exactly once here.
    data.frame(
      x = scale_forward(scales$x, ord$p),
      y = scale_forward(scales$y, observed),
      p = ord$p,
      theoretical = ord$p,
      observed = observed,
      sample = ord$sample,
      n = ord$n
    )
  }
)

#' @rdname geom_ppplot
#' @export
StatPPPlotBand <- ggproto("StatPPPlotBand", Stat,
  required_aes = "sample|x",
  dropped_aes = "sample",

  compute_group = function(data, scales, na.rm = FALSE, level = 0.95,
                           band_n = 501, a = 1 / 2) {
    ord <- order_stat_sample(raw_sample(data, scales), na.rm = na.rm, a = a)
    if (nrow(ord) == 0L) return(data.frame())

    n <- ord$n[1L]
    eps <- dkw_halfwidth(n, level)
    p_grid <- seq(0, 1, length.out = validate_ppqq_band_n(band_n))

    data.frame(
      x = scale_forward(scales$x, p_grid),
      p = p_grid,
      ymin = scale_forward(scales$y, pmax(0, p_grid - eps)),
      ymax = scale_forward(scales$y, pmin(1, p_grid + eps)),
      n = n
    )
  }
)

#' @rdname geom_ppplot
#' @export
StatSPPlot <- ggproto("StatSPPlot", Stat,
  required_aes = "sample|x",

  compute_group = function(data, scales, fun = NULL, pdf_fun = NULL,
                           survival_fun = NULL, qf_fun = NULL, hf_fun = NULL,
                           hf_lower = -Inf, args = NULL, a = 1 / 2,
                           na.rm = FALSE) {
    check_cdf_sources(fun, pdf_fun, survival_fun, qf_fun, hf_fun)

    ord <- order_stat_sample(raw_sample(data, scales), na.rm = na.rm, a = a)
    if (nrow(ord) == 0L) return(data.frame())

    cdf_fun <- make_cdf_function(
      fun = fun,
      pdf_fun = pdf_fun,
      survival_fun = survival_fun,
      qf_fun = qf_fun,
      hf_fun = hf_fun,
      hf_lower = hf_lower,
      args = args,
      hint = ord$sample
    )
    observed_p <- cdf_fun(ord$sample)
    theoretical <- sp_transform(ord$p)
    observed <- sp_transform(observed_p)

    data.frame(
      x = scale_forward(scales$x, theoretical),
      y = scale_forward(scales$y, observed),
      p = ord$p,
      theoretical = theoretical,
      observed = observed,
      sample = ord$sample,
      n = ord$n
    )
  }
)

#' @rdname geom_ppplot
#' @export
StatSPPlotBand <- ggproto("StatSPPlotBand", Stat,
  required_aes = "sample|x",
  dropped_aes = "sample",

  compute_group = function(data, scales, na.rm = FALSE, level = 0.95,
                           band_n = 501, a = 1 / 2) {
    ord <- order_stat_sample(raw_sample(data, scales), na.rm = na.rm, a = a)
    if (nrow(ord) == 0L) return(data.frame())

    n <- ord$n[1L]
    eps <- dkw_halfwidth(n, level)
    p_grid <- seq(0, 1, length.out = validate_ppqq_band_n(band_n))

    data.frame(
      x = scale_forward(scales$x, sp_transform(p_grid)),
      p = p_grid,
      ymin = scale_forward(scales$y, sp_transform(pmax(0, p_grid - eps))),
      ymax = scale_forward(scales$y, sp_transform(pmin(1, p_grid + eps))),
      n = n
    )
  }
)

#' @rdname geom_ppplot
#' @export
StatQQPlot <- ggproto("StatQQPlot", Stat,
  required_aes = "sample|x",

  compute_group = function(data, scales, fun = NULL, cdf_fun = NULL,
                           pdf_fun = NULL, survival_fun = NULL, hf_fun = NULL,
                           hf_lower = -Inf, args = NULL, a = 1 / 2,
                           na.rm = FALSE) {
    ord <- order_stat_sample(raw_sample(data, scales), na.rm = na.rm, a = a)
    if (nrow(ord) == 0L) return(data.frame())

    qf_fun <- make_qf_function(
      fun = fun,
      cdf_fun = cdf_fun,
      pdf_fun = pdf_fun,
      survival_fun = survival_fun,
      hf_fun = hf_fun,
      hf_lower = hf_lower,
      args = args,
      hint = ord$sample
    )

    theoretical <- qf_fun(ord$p)

    # The null quantile function consumed raw probabilities; display
    # positions are transformed exactly once here.
    data.frame(
      x = scale_forward(scales$x, theoretical),
      y = scale_forward(scales$y, ord$sample),
      p = ord$p,
      theoretical = theoretical,
      observed = ord$sample,
      sample = ord$sample,
      n = ord$n
    )
  }
)

#' @rdname geom_ppplot
#' @export
StatQQPlotBand <- ggproto("StatQQPlotBand", Stat,
  required_aes = "sample|x",
  dropped_aes = "sample",

  compute_group = function(data, scales, fun = NULL, cdf_fun = NULL,
                           pdf_fun = NULL, survival_fun = NULL, hf_fun = NULL,
                           hf_lower = -Inf, args = NULL, na.rm = FALSE,
                           level = 0.95, band_n = 501, a = 1 / 2) {
    ord <- order_stat_sample(raw_sample(data, scales), na.rm = na.rm, a = a)
    if (nrow(ord) == 0L) return(data.frame())

    qf_fun <- make_qf_function(
      fun = fun,
      cdf_fun = cdf_fun,
      pdf_fun = pdf_fun,
      survival_fun = survival_fun,
      hf_fun = hf_fun,
      hf_lower = hf_lower,
      args = args,
      hint = ord$sample
    )

    band <- compute_qqplot_band(ord, qf_fun, level = level, band_n = band_n)

    data.frame(
      x = scale_forward(scales$x, band$qq_x),
      p = band$p,
      ymin = scale_forward(scales$y, band$qq_ymin),
      ymax = scale_forward(scales$y, band$qq_ymax),
      n = band$n
    )
  }
)

#' @noRd
StatQQPlotBandUnscaled <- ggproto("StatQQPlotBandUnscaled", Stat,
  required_aes = "sample|x",
  dropped_aes = c("x", "sample"),

  compute_group = function(data, scales, fun = NULL, cdf_fun = NULL,
                           pdf_fun = NULL, survival_fun = NULL, hf_fun = NULL,
                           hf_lower = -Inf, args = NULL, na.rm = FALSE,
                           level = 0.95, band_n = 501, a = 1 / 2) {
    ord <- order_stat_sample(raw_sample(data, scales), na.rm = na.rm, a = a)
    if (nrow(ord) == 0L) return(data.frame())

    qf_fun <- make_qf_function(
      fun = fun,
      cdf_fun = cdf_fun,
      pdf_fun = pdf_fun,
      survival_fun = survival_fun,
      hf_fun = hf_fun,
      hf_lower = hf_lower,
      args = args,
      hint = ord$sample
    )

    band <- compute_qqplot_band(ord, qf_fun, level = level, band_n = band_n, tails = TRUE)
    # qq_* are non-position aesthetics consumed directly by the ribbon at
    # draw time, so they carry panel-space coordinates.
    band$qq_x <- scale_forward(scales$x, band$qq_x)
    band$qq_ymin <- scale_forward(scales$y, band$qq_ymin)
    band$qq_ymax <- scale_forward(scales$y, band$qq_ymax)
    band
  }
)

#' @noRd
GeomQQPlotRibbon <- ggproto("GeomQQPlotRibbon", Geom,
  required_aes = c("qq_x", "qq_ymin", "qq_ymax"),

  default_aes = aes(
    colour = NA,
    fill = "grey60",
    linewidth = 0,
    linetype = 1,
    alpha = NA
  ),

  draw_key = ggplot2::draw_key_polygon,

  draw_group = function(data, panel_params, coord, lineend = "butt",
                        linejoin = "round", linemitre = 10, na.rm = FALSE,
                        outline.type = "both") {
    data$x <- data$qq_x
    data$ymin <- data$qq_ymin
    data$ymax <- data$qq_ymax
    data$y <- data$qq_ymin
    data$qq_x <- NULL
    data$qq_ymin <- NULL
    data$qq_ymax <- NULL

    # The band is computed out to probabilities 0 and 1, far beyond the panel.
    edges <- panel_extent(panel_params, coord)
    if (!is.null(edges)) {
      data <- cut_to_panel(data, edges, c("y", "ymin", "ymax"))
      if (nrow(data) == 0L) return(ggplot2::zeroGrob())
    }

    GeomRibbon$draw_group(
      data,
      panel_params,
      coord,
      lineend = lineend,
      linejoin = linejoin,
      linemitre = linemitre,
      na.rm = na.rm,
      flipped_aes = FALSE,
      outline.type = outline.type
    )
  }
)

#' The DKW band on the quantile scale.
#'
#' The band holds at every probability, not only near the plotted points. With
#' `tails = TRUE` it is continued down to 0 and up to 1, so that it reaches the
#' panel edge, or the end of the support if that comes first. This is only for
#' a layer that keeps the band from widening the axes.
#' @noRd
compute_qqplot_band <- function(ord, qf_fun, level = 0.95, band_n = 501,
                                tails = FALSE) {
  n <- ord$n[1L]
  eps <- dkw_halfwidth(n, level)
  band_n <- validate_ppqq_band_n(band_n)
  p_grid <- seq(
    min(ord$p) / 2,
    1 - (1 - max(ord$p)) / 2,
    length.out = band_n
  )
  if (tails) {
    shrink <- c(0, 10^-seq(8, 0.25, by = -0.25))
    p_grid <- c(
      p_grid[1L] * shrink, p_grid, 1 - (1 - p_grid[band_n]) * rev(shrink)
    )
  }

  band <- data.frame(
    qq_x = qf_fun(p_grid),
    p = p_grid,
    qq_ymin = qf_fun(pmax(0, p_grid - eps)),
    qq_ymax = qf_fun(pmin(1, p_grid + eps)),
    n = n
  )
  # A quantile function may have no value at 0, at 1, or very close to them.
  if (tails) band <- band[!is.na(band$qq_x), , drop = FALSE]
  band
}

#' @noRd
validate_ppqq_band_n <- function(band_n) {
  if (!is.numeric(band_n) || length(band_n) != 1L ||
      is.na(band_n) || band_n < 2) {
    cli::cli_abort("{.arg band_n} must be a single number greater than or equal to 2.")
  }
  as.integer(band_n)
}

#' @noRd
sp_transform <- function(p) {
  p <- pmax(0, pmin(1, p))
  2 / pi * asin(sqrt(p))
}
