#' @importFrom ggplot2 GeomRibbon
NULL

# ── Shared helpers ─────────────────────────────────────────────────────────────

# Tabulate a sample into unique values, empirical PMF, and empirical CDF.
# Returns data.frame(x, pmf, cdf, n) with one row per distinct value.
.tabulate_empirical <- function(x, na.rm) {
  keep <- is.finite(x)
  n_removed <- sum(!keep)
  if (n_removed > 0L && !na.rm) {
    cli::cli_warn(c(
      "Removed {n_removed} non-finite observation{?s}.",
      "i" = "Set {.arg na.rm = TRUE} to suppress this warning."
    ))
  }
  x <- x[keep]
  x <- sort(x)
  n <- length(x)
  if (n == 0L) return(data.frame(x = numeric(0), pmf = numeric(0), cdf = numeric(0), n = integer(0)))
  x_vals <- unique(x)
  counts <- tabulate(match(x, x_vals))
  # Counts are summed before dividing, so the CDF is exact and ends at 1.
  data.frame(x = x_vals, pmf = counts / n, cdf = cumsum(counts) / n, n = n)
}

# Expand (x, ymin, ymax) rows into a right-continuous step-ribbon shape.
# Each jump point is duplicated so the ribbon holds the previous level until
# the step, then jumps to the new level.
.expand_step_ribbon <- function(df) {
  m <- nrow(df)
  if (m <= 1L) return(df)
  x_out    <- c(df$x[1L], rep(df$x[-1L], each = 2L))
  ymin_out <- c(rep(df$ymin[-m], each = 2L), df$ymin[m])
  ymax_out <- c(rep(df$ymax[-m], each = 2L), df$ymax[m])
  data.frame(x = x_out, ymin = ymin_out, ymax = ymax_out)
}

# Place a step band, computed on oriented data with untransformed limits, in
# panel space. A reversed scale also reverses the rows, because the ribbon
# draws from left to right and each jump has two rows at the same x.
.place_step_band <- function(band, scales, orientation = 1) {
  band$x <- orientation * band$x
  band$ymin <- scale_forward_limit(scales$y, band$ymin)
  band$ymax <- scale_forward_limit(scales$y, band$ymax)
  if (orientation < 0) band <- band[rev(seq_len(nrow(band))), , drop = FALSE]
  band
}

# ── geom_ecdf ─────────────────────────────────────────────────────────────────

#' Plot an Empirical Cumulative Distribution Function
#'
#' `geom_ecdf()` computes the empirical CDF of a sample and renders it as a
#' right-continuous step function, using the same visual conventions as
#' [geom_cdf_discrete()]: horizontal segments, dashed vertical jumps, open
#' circles at the left limit of each jump, and closed circles at the achieved
#' value. An optional simultaneous confidence band (defaulting to 95%) is drawn
#' around the step function using the Dvoretzky--Kiefer--Wolfowitz (DKW)
#' inequality with Massart's sharp constant.
#'
#' The empirical distribution places mass \eqn{c_k / n} at each distinct
#' observed value \eqn{x_k}, where \eqn{c_k} is the count of occurrences and
#' \eqn{n} is the total sample size. Ties are handled correctly.
#'
#' The simultaneous confidence band is the DKW/Massart band.
#' The half-width is \eqn{\varepsilon = \sqrt{\log(2/\alpha) / (2n)}}, where
#' \eqn{\alpha = 1 - \texttt{level}}, giving the band
#' \eqn{[\hat{F}_n(x) - \varepsilon,\, \hat{F}_n(x) + \varepsilon]}, clipped to
#' \eqn{[0, 1]}, which covers \eqn{F} at every \eqn{x} at once with
#' probability at least \code{level}.
#'
#' @inheritParams ggplot2::geom_path
#' @param na.rm If `TRUE`, silently remove missing values. Defaults to `FALSE`.
#' @param open_fill Fill color for the open (hollow) endpoint circles. Defaults
#'   to `NULL`, which uses the active theme's panel background color.
#' @param vert_type Line type for the vertical jump segments. Defaults to
#'   `"dashed"`.
#' @param show_points Logical. If `FALSE`, suppresses all endpoint circles.
#'   If `NULL` (the default), circles are shown when there are 50 or fewer
#'   points and hidden otherwise.
#' @param show_vert Logical. If `FALSE`, suppresses the vertical jump segments.
#'   If `NULL` (the default), segments are shown when there are 50 or fewer
#'   points and hidden otherwise.
#' @param conf_int Logical. If `TRUE` (the default), draws a simultaneous DKW
#'   confidence band around the ECDF.
#' @param level Confidence level for the band. Defaults to `0.95`.
#' @param conf_alpha Alpha (transparency) of the confidence ribbon. Defaults
#'   to `0.4`.
#'
#' @section Computed variables:
#' These are calculated by the `stat` part of the layer and can be accessed
#' with [ggplot2::after_stat()].
#' \describe{
#'   \item{`after_stat(x)`}{Distinct observed sample values.}
#'   \item{`after_stat(y)`}{Empirical cumulative probabilities.}
#'   \item{`after_stat(ymin)` and `after_stat(ymax)`}{Lower and upper confidence
#'   band limits when `conf_int = TRUE`.}
#' }
#'
#' @section Aesthetics:
#' `geom_ecdf()` requires the following aesthetic:
#' \describe{
#'   \item{`x`}{Observed sample values.}
#' }
#' It also understands `alpha`, `colour`/`color`, `fill`, `group`, `linetype`,
#' `linewidth`, `shape`, `size`, and `stroke`.
#'
#' @return A ggplot2 layer, or a list of two layers when `conf_int = TRUE`.
#'
#' @seealso [geom_cdf()] for theoretical CDFs, [geom_eqf()] for empirical
#'   quantile functions, [geom_epmf()] for empirical probability masses, and
#'   [geom_ecdf_km()] for right-censored data.
#'
#' @examples
#' set.seed(1)
#'
#' df <- data.frame(x = rnorm(20))
#' ggplot(df, aes(x = x)) + geom_ecdf()
#'
#' df <- data.frame(x = rnorm(100))
#' ggplot(df, aes(x = x)) + geom_ecdf()
#'
#' # Overlaying multiple groups
#' df2 <- data.frame(
#'   x     = c(rnorm(40), rnorm(40, mean = 2)),
#'   group = rep(c("A", "B"), each = 40)
#' )
#' ggplot(df2, aes(x = x, colour = group)) + geom_ecdf()
#'
#' @name geom_ecdf
#' @aliases StatECDF StatECDFBand
#' @export
geom_ecdf <- function(
    mapping    = NULL,
    data       = NULL,
    stat       = StatECDF,
    position   = "identity",
    ...,
    na.rm      = FALSE,
    show.legend = NA,
    inherit.aes = TRUE,
    open_fill  = NULL,
    vert_type  = "dashed",
    show_points = NULL,
    show_vert  = NULL,
    conf_int   = TRUE,
    level      = 0.95,
    conf_alpha = 0.4
) {
  if (conf_int) validate_conf_level(level)
  default_mapping <- aes(y = after_stat(y))
  if (is.null(mapping)) {
    mapping <- default_mapping
  } else {
    mapping <- modifyList(default_mapping, mapping)
  }

  main_layer <- layer(
    data        = data,
    mapping     = mapping,
    stat        = stat,
    geom        = GeomCDFDiscrete,
    position    = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params      = list(
      na.rm       = na.rm,
      open_fill   = open_fill,
      vert_type   = vert_type,
      show_points = show_points,
      show_vert   = show_vert,
      ...
    )
  )

  if (!conf_int) return(list(main_layer, default_labs_component(y = "p")))

  ribbon_layer <- layer(
    data        = data,
    mapping     = band_input_mapping(mapping),
    stat        = StatECDFBand,
    geom        = GeomRibbon,
    position    = position,
    show.legend = FALSE,
    inherit.aes = inherit.aes,
    params      = list(
      na.rm     = na.rm,
      level     = level,
      fill      = "grey60",
      linewidth = 0,
      alpha     = conf_alpha
    )
  )

  list(ribbon_layer, main_layer, default_labs_component(y = "p"))
}

#' @rdname geom_ecdf
#' @export
StatECDF <- ggproto("StatECDF", Stat,
  required_aes = "x",

  compute_group = function(data, scales, na.rm = FALSE) {
    orientation <- scale_orientation(scales$x, data$x)
    df <- .tabulate_empirical(orientation * data$x, na.rm = na.rm)
    cdf <- df$cdf
    prev <- c(0, cdf[-length(cdf)])
    out <- data.frame(
      x = orientation * df$x,
      y = scale_forward(scales$y, cdf),
      cdf = cdf,
      y_prev = scale_forward(scales$y, prev)
    )
    # The mathematical endpoints 0 and 1 train the probability axis when
    # they are finite under the active transformation.
    out$baseline_panel <- resolve_stat_baseline(scales$y, 0)$panel
    out$top_panel <- resolve_stat_baseline(scales$y, 1)$panel
    out$x_reversed <- rep(orientation < 0, nrow(out))
    out
  }
)

#' @rdname geom_ecdf
#' @export
StatECDFBand <- ggproto("StatECDFBand", Stat,
  required_aes = "x",

  compute_group = function(data, scales, na.rm = FALSE, level = 0.95) {
    validate_conf_level(level)
    orientation <- scale_orientation(scales$x, data$x)
    tab <- .tabulate_empirical(orientation * data$x, na.rm = na.rm)
    if (nrow(tab) == 0L) return(data.frame())
    eps <- dkw_halfwidth(tab$n[1L], level)

    cdf <- c(0, tab$cdf)
    df  <- data.frame(
      x    = c(-Inf, tab$x),
      ymin = pmax(0, cdf - eps),
      ymax = pmin(1, cdf + eps)
    )
    band <- rbind(
      .expand_step_ribbon(df),
      data.frame(
        x = Inf,
        ymin = df$ymin[nrow(df)],
        ymax = df$ymax[nrow(df)]
      )
    )
    .place_step_band(band, scales, orientation)
  }
)

# ── geom_eqf ──────────────────────────────────────────────────────────────────

#' Plot an Empirical Quantile Function
#'
#' `geom_eqf()` computes the empirical quantile function of a sample and renders
#' it as a left-continuous step function on \eqn{[0, 1]}, using the same visual
#' conventions as [geom_qf_discrete()]: horizontal segments, dashed vertical
#' jumps, closed circles at the bottom of each jump (value achieved), and open
#' circles at the top (next value not yet reached). An optional simultaneous
#' confidence band is drawn by inverting the DKW/Massart ECDF band.
#'
#' The empirical quantile function is the left-continuous inverse of the
#' empirical CDF: \eqn{Q(p) = \inf\{x : F_n(x) \geq p\}}.
#'
#' The two-sided confidence band at probability level \eqn{p} is
#' \eqn{[Q_n(p - \varepsilon),\, Q_n(p + \varepsilon)]}, where
#' \eqn{\varepsilon = \sqrt{\log(2/\alpha) / (2n)}} is the DKW/Massart half-width
#' (\eqn{\alpha = 1 - \texttt{level}}). In the extreme tails, DKW gives only
#' one-sided bounds unless known support bounds are supplied; the ribbon displays
#' these as open-ended, panel-clipped tails. This follows directly from inverting
#' the simultaneous ECDF confidence band.
#'
#' @inheritParams geom_ecdf
#'
#' @section Computed variables:
#' These are calculated by the `stat` part of the layer and can be accessed
#' with [ggplot2::after_stat()].
#' \describe{
#'   \item{`after_stat(x)`}{Empirical cumulative probabilities.}
#'   \item{`after_stat(y)`}{Observed sample values.}
#'   \item{`after_stat(ymin)` and `after_stat(ymax)`}{Lower and upper confidence
#'   band limits when `conf_int = TRUE`.}
#' }
#'
#' @section Aesthetics:
#' `geom_eqf()` requires one of the following aesthetics:
#' \describe{
#'   \item{`sample`}{Observed sample values.}
#'   \item{`x`}{The same, as an alternative to `sample`.}
#' }
#' The x axis of the plot shows probabilities, not the data. Use `sample` when
#' that axis is transformed or has limits, because an `x` mapping is subject to both.
#' It also understands `alpha`, `colour`/`color`, `fill`, `group`, `linetype`,
#' `linewidth`, `shape`, `size`, and `stroke`.
#'
#' @return A ggplot2 layer, or a list of two layers when `conf_int = TRUE`.
#'
#' @seealso [geom_qf()] and [geom_qf_discrete()] for theoretical quantile
#'   functions, and [geom_ecdf()] for empirical CDFs.
#'
#' @examples
#' set.seed(1)
#' df <- data.frame(x = rnorm(50))
#'
#' ggplot(df, aes(x = x)) + geom_eqf()
#'
#' # Compare two groups
#' df2 <- data.frame(
#'   x     = c(rnorm(40), rnorm(40, mean = 2)),
#'   group = rep(c("A", "B"), each = 40)
#' )
#' ggplot(df2, aes(x = x, colour = group)) + geom_eqf()
#'
#' @name geom_eqf
#' @aliases StatEQF StatEQFBand
#' @export
geom_eqf <- function(
    mapping    = NULL,
    data       = NULL,
    stat       = StatEQF,
    position   = "identity",
    ...,
    na.rm      = FALSE,
    show.legend = NA,
    inherit.aes = TRUE,
    open_fill  = NULL,
    vert_type  = "dashed",
    show_points = NULL,
    show_vert  = NULL,
    conf_int   = TRUE,
    level      = 0.95,
    conf_alpha = 0.4
) {
  if (conf_int) validate_conf_level(level)
  default_mapping <- aes(y = after_stat(y))
  if (is.null(mapping)) {
    mapping <- default_mapping
  } else {
    mapping <- modifyList(default_mapping, mapping)
  }

  main_layer <- layer(
    data        = data,
    mapping     = mapping,
    stat        = stat,
    geom        = GeomQFDiscrete,
    position    = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params      = list(
      na.rm       = na.rm,
      open_fill   = open_fill,
      vert_type   = vert_type,
      show_points = show_points,
      show_vert   = show_vert,
      ...
    )
  )

  if (!conf_int) {
    return(list(
      main_layer,
      probability_axis_anchor(),
      default_labs_component(x = "p", y = "x")
    ))
  }

  ribbon_layer <- layer(
    data        = data,
    mapping     = band_input_mapping(mapping),
    stat        = StatEQFBand,
    geom        = GeomRibbon,
    position    = position,
    show.legend = FALSE,
    inherit.aes = inherit.aes,
    params      = list(
      na.rm     = na.rm,
      level     = level,
      fill      = "grey60",
      linewidth = 0,
      alpha     = conf_alpha
    )
  )

  list(
    ribbon_layer,
    main_layer,
    probability_axis_anchor(),
    default_labs_component(x = "p", y = "x")
  )
}

#' @rdname geom_eqf
#' @export
StatEQF <- ggproto("StatEQF", Stat,
  required_aes = "sample|x",
  dropped_aes = "sample",

  compute_group = function(data, scales, na.rm = FALSE) {
    df <- .tabulate_empirical(raw_sample(data, scales), na.rm = na.rm)
    # Swap axes: x = cumulative probability, y = observed value
    data.frame(
      x = scale_forward(scales$x, df$cdf),
      y = scale_forward(scales$y, df$x),
      p = df$cdf,
      q = df$x,
      p_left_panel = scale_forward(scales$x, c(0, df$cdf[-nrow(df)])[seq_len(nrow(df))])
    )
  }
)

#' @rdname geom_eqf
#' @export
StatEQFBand <- ggproto("StatEQFBand", Stat,
  required_aes = "sample|x",
  dropped_aes = "sample",

  compute_group = function(data, scales, na.rm = FALSE, level = 0.95) {
    validate_conf_level(level)
    tab <- .tabulate_empirical(raw_sample(data, scales), na.rm = na.rm)
    if (nrow(tab) == 0L) return(data.frame())
    eps    <- dkw_halfwidth(tab$n[1L], level)
    p_vals <- tab$cdf
    x_vals <- tab$x

    # Q_n(p), the smallest x_k with F_n(x_k) >= p. `left.open` counts the
    # values of F_n strictly below p.
    qn <- function(p) {
      k <- findInterval(p, p_vals, left.open = TRUE) + 1L
      x_vals[pmin(k, length(x_vals))]
    }

    # The limits Q_n(p - eps) and Q_n(p + eps) jump where p -/+ eps crosses a
    # value of F_n. Those values run from 0, where the lower limit leaves -Inf,
    # to 1.
    levels_n <- c(0, p_vals)
    p_breaks <- c(levels_n - eps, levels_n, levels_n + eps)
    p_breaks <- sort(unique(p_breaks[p_breaks >= 0 & p_breaks <= 1]))
    # Between two breaks the limits are constant, so the midpoint gives them.
    p_eval <- c(utils::head(p_breaks, -1L) + diff(p_breaks) / 2, 1)

    band <- .expand_step_ribbon(data.frame(
      x    = p_breaks,
      ymin = ifelse(p_eval - eps <= 0, -Inf, qn(p_eval - eps)),
      ymax = ifelse(p_eval + eps >= 1, Inf, qn(p_eval + eps))
    ))
    band$x <- scale_forward(scales$x, band$x)
    band$ymin <- scale_forward_limit(scales$y, band$ymin)
    band$ymax <- scale_forward_limit(scales$y, band$ymax)
    band
  }
)

# ── geom_epmf ─────────────────────────────────────────────────────────────────

#' Plot an Empirical Probability Mass Function
#'
#' `geom_epmf()` computes the empirical PMF of a sample and renders it as a
#' lollipop chart, using the same visual conventions as [geom_pmf()]: vertical
#' segments from zero to each probability value, capped with points.
#'
#' The empirical distribution places mass \eqn{c_k / n} at each distinct
#' observed value \eqn{x_k}, where \eqn{c_k} is the count of occurrences and
#' \eqn{n} is the total sample size. Ties are handled correctly.
#'
#' @inheritParams geom_ecdf
#' @param point_size Size of the points at the top of each lollipop. Defaults
#'   to `2.5`.
#' @param stick_linewidth Linewidth of the vertical segments. Defaults to
#'   `0.25`.
#' @param stick_linetype Linetype of the vertical segments. Defaults to
#'   `"dashed"`.
#'
#' @section Computed variables:
#' These are calculated by the `stat` part of the layer and can be accessed
#' with [ggplot2::after_stat()].
#' \describe{
#'   \item{`after_stat(x)`}{Distinct observed sample values.}
#'   \item{`after_stat(y)`}{Empirical probability mass at each value.}
#' }
#'
#' @section Aesthetics:
#' `geom_epmf()` requires the following aesthetic:
#' \describe{
#'   \item{`x`}{Observed sample values.}
#' }
#' It also understands `alpha`, `colour`/`color`, `fill`, `group`, `linetype`,
#' `linewidth`, `shape`, `size`, and `stroke`.
#'
#' @return A list of two ggplot2 layers: a blank layer that anchors the y-axis
#'   at 0 and the main lollipop layer.
#'
#' @seealso [geom_pmf()] for theoretical PMFs, [geom_ecdf()] for empirical CDFs,
#'   and [geom_eqf()] for empirical quantile functions.
#'
#' @examples
#' set.seed(1)
#' df <- data.frame(x = rnorm(50))
#'
#' ggplot(df, aes(x = x)) + geom_epmf()
#'
#' # Overlaying multiple groups
#' df2 <- data.frame(
#'   x     = c(rnorm(40), rnorm(40, mean = 2)),
#'   group = rep(c("A", "B"), each = 40)
#' )
#' ggplot(df2, aes(x = x, colour = group)) + geom_epmf()
#'
#' @name geom_epmf
#' @aliases StatEPMF
#' @export
geom_epmf <- function(
    mapping         = NULL,
    data            = NULL,
    stat            = StatEPMF,
    position        = "identity",
    ...,
    na.rm           = FALSE,
    show.legend     = NA,
    inherit.aes     = TRUE,
    point_size      = 2.5,
    stick_linewidth = 0.25,
    stick_linetype  = "dashed"
) {
  default_mapping <- aes(y = after_stat(y))
  if (is.null(mapping)) {
    mapping <- default_mapping
  } else {
    mapping <- modifyList(default_mapping, mapping)
  }

  main_layer <- layer(
    data        = data,
    mapping     = mapping,
    stat        = stat,
    geom        = GeomPMF,
    position    = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params      = list(
      na.rm           = na.rm,
      point_size      = point_size,
      stick_linewidth = stick_linewidth,
      stick_linetype  = stick_linetype,
      ...
    )
  )

  main_layer
}

#' @rdname geom_epmf
#' @export
StatEPMF <- ggproto("StatEPMF", Stat,
  required_aes = "x",

  compute_group = function(data, scales, na.rm = FALSE) {
    df <- .tabulate_empirical(data$x, na.rm = na.rm)
    out <- data.frame(
      x = df$x,
      y = scale_forward(scales$y, df$pmf),
      mass = df$pmf
    )
    # The mass baseline trains the y scale when it is finite under the
    # active transformation; lollipop sticks drop to it at draw time.
    out$baseline_panel <- resolve_stat_baseline(scales$y, 0)$panel
    out
  }
)

# ── geom_echf ─────────────────────────────────────────────────────────────────

#' Plot an Empirical Cumulative Hazard Function
#'
#' `geom_echf()` computes the empirical cumulative hazard function of a sample
#' and renders it as a right-continuous step function. The cumulative hazard is
#' obtained by transforming the empirical CDF:
#' \eqn{\hat{H}_n(x) = -\log(1 - \hat{F}_n(x))}. An optional simultaneous
#' confidence band (defaulting to 95%) is drawn using a monotone transformation
#' of the DKW inequality.
#'
#' At the largest observation \eqn{\hat{F}_n(x) = 1} and
#' \eqn{\hat{H}_n(x) = \infty}, so the curve jumps off the top of the panel and
#' ends there. The band goes on to the right panel edge: its lower limit is
#' finite, and it holds beyond the largest observation too.
#'
#' The simultaneous confidence band transforms the DKW bounds on the CDF to the
#' cumulative hazard scale. The half-width on the CDF scale is
#' \eqn{\varepsilon = \sqrt{\log(2/\alpha) / (2n)}}, where
#' \eqn{\alpha = 1 - \texttt{level}}. The CDF bounds
#' \eqn{[\hat{F}_n(x) - \varepsilon,\, \hat{F}_n(x) + \varepsilon]} are
#' clipped to \eqn{[0, 1]} and transformed via \eqn{H = -\log(1 - F)} to give
#' the band on the cumulative hazard scale. As for [geom_ecdf()], the band
#' covers the whole real line, so it runs to the left and right panel edges.
#'
#' Where \eqn{\hat{F}_n(x) + \varepsilon \ge 1} the upper limit is infinite.
#' Upper limits above `band_max`, which defaults to \eqn{\log(2n)}, are drawn
#' as open-ended, running to the top panel edge like the tails of
#' [geom_eqf()]. The default reflects the ECDF's resolution of \eqn{1/n}: CDF
#' values closer to 1 than \eqn{1/(2n)} are below the estimator's resolution.
#' Upper limits are never flattened at the cap, which would understate them.
#'
#' @inheritParams geom_ecdf
#' @param band_max Largest upper confidence limit, on the cumulative hazard
#'   scale, that is drawn exactly. Upper limits above it are drawn open-ended
#'   to the top panel edge, and the band is omitted where its lower limit
#'   exceeds it. Defaults to `NULL`, which uses \eqn{\log(2n)}. Set to `Inf` to
#'   draw every finite upper limit exactly.
#'
#' @section Computed variables:
#' These are calculated by the `stat` part of the layer and can be accessed
#' with [ggplot2::after_stat()].
#' \describe{
#'   \item{`after_stat(x)`}{Distinct observed sample values.}
#'   \item{`after_stat(y)`}{Empirical cumulative hazard values, infinite at the
#'   largest observation.}
#'   \item{`after_stat(ymin)` and `after_stat(ymax)`}{Lower and upper confidence
#'   band limits when `conf_int = TRUE`.}
#' }
#'
#' @section Aesthetics:
#' `geom_echf()` requires the following aesthetic:
#' \describe{
#'   \item{`x`}{Observed sample values.}
#' }
#' It also understands `alpha`, `colour`/`color`, `fill`, `group`, `linetype`,
#' `linewidth`, `shape`, `size`, and `stroke`.
#'
#' @return A ggplot2 layer, or a list of two layers when `conf_int = TRUE`.
#'
#' @seealso [geom_chf()] for theoretical cumulative hazard functions,
#'   [geom_ecdf()] for empirical CDFs, and [geom_echf_na()] for censored data.
#'
#' @examples
#' set.seed(1)
#'
#' df <- data.frame(x = rexp(20))
#' ggplot(df, aes(x = x)) + geom_echf()
#' ggplot(df, aes(x = x)) + geom_echf(band_max = Inf)
#'
#' df <- data.frame(x = rexp(100))
#' ggplot(df, aes(x = x)) + geom_echf()
#'
#' # Overlaying multiple groups
#' df2 <- data.frame(
#'   x     = c(rexp(40, rate = 1), rexp(40, rate = 0.5)),
#'   group = rep(c("A", "B"), each = 40)
#' )
#' ggplot(df2, aes(x = x, colour = group)) + geom_echf()
#'
#' @name geom_echf
#' @aliases StatECHF StatECHFBand
#' @export
geom_echf <- function(
    mapping    = NULL,
    data       = NULL,
    stat       = StatECHF,
    position   = "identity",
    ...,
    na.rm      = FALSE,
    show.legend = NA,
    inherit.aes = TRUE,
    open_fill  = NULL,
    vert_type  = "dashed",
    show_points = NULL,
    show_vert  = NULL,
    conf_int   = TRUE,
    level      = 0.95,
    conf_alpha = 0.4,
    band_max   = NULL
) {
  if (conf_int) validate_conf_level(level)
  default_mapping <- aes(y = after_stat(y))
  if (is.null(mapping)) {
    mapping <- default_mapping
  } else {
    mapping <- modifyList(default_mapping, mapping)
  }

  main_layer <- layer(
    data        = data,
    mapping     = mapping,
    stat        = stat,
    geom        = GeomCDFDiscrete,
    position    = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params      = list(
      na.rm       = na.rm,
      open_fill   = open_fill,
      vert_type   = vert_type,
      show_points = show_points,
      show_vert   = show_vert,
      ...
    )
  )

  if (!conf_int) return(main_layer)

  ribbon_layer <- layer(
    data        = data,
    mapping     = band_input_mapping(mapping),
    stat        = StatECHFBand,
    geom        = GeomECHFBandRibbon,
    position    = position,
    show.legend = FALSE,
    inherit.aes = inherit.aes,
    params      = list(
      na.rm     = na.rm,
      level     = level,
      band_max  = band_max,
      fill      = "grey60",
      linewidth = 0,
      alpha     = conf_alpha
    )
  )

  list(ribbon_layer, main_layer)
}

#' @rdname geom_echf
#' @export
StatECHF <- ggproto("StatECHF", Stat,
  required_aes = "x",

  compute_group = function(data, scales, na.rm = FALSE) {
    orientation <- scale_orientation(scales$x, data$x)
    df <- .tabulate_empirical(orientation * data$x, na.rm = na.rm)
    if (nrow(df) == 0L) return(data.frame(x = numeric(0), y = numeric(0)))
    # At the largest observation F_n = 1, so H = -log(0) = Inf: the curve jumps
    # off the panel there and has no value after it.
    h <- -log1p(-df$cdf)
    prev <- c(0, h[-length(h)])
    out <- data.frame(
      x = orientation * df$x,
      y = scale_forward_limit(scales$y, h),
      cumhazard = h,
      y_prev = scale_forward(scales$y, prev)
    )
    # The cumulative-hazard baseline trains on raw zero when the transform
    # allows it; no artificial upper endpoint is forced.
    out$baseline_panel <- resolve_stat_baseline(scales$y, 0)$panel
    out$x_reversed <- orientation < 0
    out
  }
)

#' Validate the ECHF band cap: NULL (default log(2n) cap), Inf (every finite
#' upper limit drawn exactly), or one finite non-negative scalar.
#' @noRd
validate_band_max <- function(band_max) {
  if (is.null(band_max)) return(NULL)
  if (!is.numeric(band_max) || length(band_max) != 1L || is.na(band_max) ||
      band_max < 0 || is.nan(band_max)) {
    cli::cli_abort("{.arg band_max} must be NULL, Inf, or a single finite non-negative number.")
  }
  band_max
}

#' @rdname geom_echf
#' @export
StatECHFBand <- ggproto("StatECHFBand", Stat,
  required_aes = "x",

  compute_group = function(data, scales, na.rm = FALSE, level = 0.95,
                           band_max = NULL) {
    validate_conf_level(level)
    validate_band_max(band_max)
    orientation <- scale_orientation(scales$x, data$x)
    tab <- .tabulate_empirical(orientation * data$x, na.rm = na.rm)
    if (nrow(tab) == 0L) return(data.frame())
    n   <- tab$n[1L]
    eps <- dkw_halfwidth(n, level)

    # As for the ECDF band, the band covers the whole line: F_n = 0 left of
    # the first observation and F_n = 1 from the last one onward.
    x   <- c(-Inf, tab$x)
    cdf <- c(0, tab$cdf)
    h_lower <- -log1p(-pmax(0, cdf - eps))
    # Where F_n + eps >= 1 the true upper bound is infinite. The log
    # branch is evaluated only where it is defined.
    cdf_upper <- cdf + eps
    h_upper <- rep(Inf, length(cdf_upper))
    defined <- cdf_upper < 1
    h_upper[defined] <- -log1p(-cdf_upper[defined])

    # Upper limits above the cap are open-ended: Inf, which the ribbon draws
    # at the panel edge. Flattening them at the cap would understate them.
    cap <- if (is.null(band_max)) log(2 * n) else band_max
    h_upper[h_upper > cap] <- Inf
    # A row whose lower limit exceeds the cap lies wholly above the displayed
    # range and is omitted. h_lower is nondecreasing, so the retained rows are
    # a prefix, and the first row (h_lower = 0) is always retained.
    m <- sum(h_lower <= cap)
    df <- data.frame(x = x[seq_len(m)], ymin = h_lower[seq_len(m)],
                     ymax = h_upper[seq_len(m)])
    # The last retained level holds until the first omitted row, or to the
    # right panel edge when every row is retained.
    x_end <- if (m < length(x)) x[m + 1L] else Inf
    band <- rbind(
      .expand_step_ribbon(df),
      data.frame(x = x_end, ymin = df$ymin[m], ymax = df$ymax[m])
    )
    .place_step_band(band, scales, orientation)
  }
)

#' Ribbon that renders infinite upper bounds at the visible panel edge
#' instead of passing non-finite coordinates to grid.
#' @rdname geom_echf
#' @export
GeomECHFBandRibbon <- ggproto("GeomECHFBandRibbon", GeomRibbon,
  draw_group = function(self, data, panel_params, coord, ...) {
    inf_upper <- is.infinite(data$ymax) & data$ymax > 0
    if (any(inf_upper)) {
      data$ymax[inf_upper] <- panel_extent(panel_params, coord, "y")[2]
    }
    ggproto_parent(GeomRibbon, self)$draw_group(data, panel_params, coord, ...)
  }
)
