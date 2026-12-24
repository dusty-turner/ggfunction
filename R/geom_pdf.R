#' Plot a Probability Density Function with a Filled Area
#'
#' `geom_pdf()` computes a probability density function and plots it as a filled area.
#' This function is similar to [geom_function()], but it shades the area corresponding to
#' a given proportion of the total density.
#'
#' @inheritParams ggplot2::geom_function
#' @importFrom stats integrate
#' @importFrom cli cli_alert
#' @param fun A function to compute the density (e.g. [dnorm]). The function must accept a
#'   numeric vector as its first argument and return density values that integrate (approximately)
#'   to 1. Exactly one of `fun`, `cdf_fun`, `survival_fun`, `qf_fun`, or `hf_fun`
#'   must be provided.
#' @param cdf_fun A CDF function (e.g. [pnorm]). When supplied, the PDF is derived
#'   numerically via central finite differences. Exactly one of `fun`, `cdf_fun`,
#'   `survival_fun`, `qf_fun`, or `hf_fun` must be provided.
#' @param survival_fun A survival function (e.g. `function(x) 1 - pnorm(x)`).
#'   When supplied, the CDF is computed as \eqn{F(x) = 1 - S(x)} and then
#'   differentiated to obtain the PDF. Exactly one of `fun`, `cdf_fun`,
#'   `survival_fun`, `qf_fun`, or `hf_fun` must be provided.
#' @param qf_fun A quantile function (e.g. [qnorm]). When supplied, the CDF is
#'   derived via interpolation and then differentiated to obtain the PDF. Exactly
#'   one of `fun`, `cdf_fun`, `survival_fun`, `qf_fun`, or `hf_fun` must be
#'   provided.
#' @param hf_fun A hazard function (e.g. a Weibull hazard). When supplied, the
#'   PDF is derived via numerical integration of the cumulative hazard. Exactly
#'   one of `fun`, `cdf_fun`, `survival_fun`, `qf_fun`, or `hf_fun` must be
#'   provided.
#' @param hf_lower Lower limit for integrating `hf_fun`. Defaults to `-Inf`;
#'   when `support` has a finite lower endpoint and `hf_lower` is left at
#'   `-Inf`, the lower support endpoint is used. For finite-support hazards,
#'   set `support` or `hf_lower` to the lower support point (for example, `0`
#'   for Weibull or exponential hazards); values below the hazard origin return
#'   density `0`.
#' @param n Number of points at which to evaluate the density. Defaults to 101.
#' @param args A named list of additional arguments to pass to `fun`.
#' @param xlim A numeric vector of length 2 giving the x-range over which to
#'   draw the PDF, in data coordinates. If the axis goes further, the curve
#'   stops at `xlim`. If `xlim` is the whole axis, or is not given, the curve
#'   fills the panel. See the section on how far the curve runs.
#'   Probability calculations use `support`, not the displayed interval.
#' @param support A numeric vector of length 2 giving the computational support
#'   of the distribution. Defaults to `c(-Inf, Inf)`. It is used for
#'   normalization checks, PDF-to-CDF integration, CDF-to-quantile inversion,
#'   and support-aware probability shading. Outside of it the density is 0.
#' @param fill Fill color for the shaded area.
#' @param color Line color for the outline of the density curve.
#' @param linewidth Line width for the outline of the density curve.
#' @param alpha Alpha transparency for the shaded area.
#' @param p (Optional) A numeric value between 0 and 1 specifying the cumulative probability
#'   threshold. The area will be shaded up until the point where the cumulative density reaches
#'   this value. The probability is distributional: it is computed over
#'   `support`, not renormalized over `xlim`. If the corresponding quantile
#'   lies outside `xlim`, the visible shading is simply clipped by the plotted
#'   window.
#' @param lower.tail Logical; if `TRUE` (the default) the shaded area extends from the left end
#'   of the density up to the threshold. If `FALSE`, the shading extends from the threshold to the
#'   right end.
#' @param p_lower (Optional) A numeric value between 0 and 1 specifying the lower cumulative
#'   probability bound. Used with `p_upper` for two-sided shading.
#' @param p_upper (Optional) A numeric value between 0 and 1 specifying the upper cumulative
#'   probability bound. Used with `p_lower` for two-sided shading.
#' @param shade_outside Logical; if `FALSE` (the default) shading is applied between `p_lower`
#'   and `p_upper`. If `TRUE`, shading is applied to the tails outside that range.
#' @param shade_hdr (Optional) A numeric value between 0 and 1 specifying the coverage of the
#'   [highest density region](https://en.wikipedia.org/wiki/Credible_interval#Highest_density_interval)
#'   (HDR) to shade. The HDR is the smallest region of the domain containing the specified
#'   probability mass; for multimodal densities it may be disconnected, producing multiple
#'   shaded intervals. The density threshold is computed numerically over
#'   `hdr_xlim` (or over `xlim` when `hdr_xlim = NULL`), and the end points of
#'   the region are then located by bisection, so neither depends on `n` or on
#'   the scales of the plot. Takes precedence over `p`, `p_lower`, and
#'   `p_upper` if specified.
#' @param hdr_xlim Optional numeric vector of length 2 giving the computational
#'   interval for the HDR threshold. When `NULL`, the visible
#'   `xlim` is used. Supplying a wider `hdr_xlim` lets the HDR threshold be
#'   computed over more of the distribution while only the portion intersecting
#'   `xlim` is displayed.
#' @param check Logical; if `TRUE`, issue a diagnostic when the density does not
#'   integrate to 1 over `support`, or when an HDR computation interval omits
#'   substantial probability mass. Use `FALSE` to suppress these checks.
#' @param check_tol Numeric tolerance used by the normalization check.
#'
#' @section How far the curve runs:
#' A curve is drawn to the edge of the panel, margins included, unless what it
#' shows ends before that:
#'
#' * It stops at `xlim` if the axis goes further.
#' * A density or hazard that jumps at the end of its support ends there, like
#'   the density of an exponential distribution at 0. A hazard or cumulative
#'   hazard that goes to infinity leaves through the top of the panel.
#'
#' For this the function is evaluated a little outside of `xlim`. If a formula
#' holds only on an interval, declare that interval as `support`. Outside of it
#' the layer uses the values that are known there, such as 0 for a density and 0
#' or 1 for a CDF. A formula for a hazard that is shown from time 0 on is taken
#' to describe lifetimes and is not used before time 0.
#'
#' @section Computed variables:
#' These are calculated by the `stat` part of the layer and can be accessed
#' with [ggplot2::after_stat()].
#' \describe{
#'   \item{`after_stat(x)`}{Points at which the density is evaluated.}
#'   \item{`after_stat(y)`}{Density values.}
#'   \item{`after_stat(in_shade)`}{Logical indicator for grid points inside
#'   the requested probability or HDR shading region.}
#'   \item{`after_stat(shade_lower)` and `after_stat(shade_upper)`}{The
#'   distributional shading boundaries for `p`/`p_lower`/`p_upper` requests,
#'   when applicable.}
#' }
#'
#' @section Aesthetics:
#' `geom_pdf()` does not require any input aesthetics when a function source is
#' supplied. It understands the following aesthetics:
#' \describe{
#'   \item{Computed position aesthetics}{`x` and `y`, mapped by default to
#'   `after_stat(x)` and `after_stat(y)`.}
#'   \item{Drawing aesthetics}{`alpha`, `colour`/`color`, `fill`, `group`,
#'   `linetype`, and `linewidth` for the area and outline.}
#' }
#'
#' @return A ggplot2 layer.
#'
#' @seealso [geom_cdf()], [geom_qf()], [geom_survival()], [geom_hf()],
#'   [geom_chf()], and [geom_pmf()] for related distribution-function layers.
#'
#' @examples
#' ggplot() +
#'   geom_pdf(fun = dnorm, xlim = c(-3, 3), p = .975, lower.tail = TRUE)
#'
#' ggplot() +
#'   geom_pdf(fun = dbeta, xlim = c(0, 1), support = c(0, 1),
#'     args = list(shape1 = 2, shape2 = 5))
#'
#' # Highest density region of a bimodal density
#' f_bim <- function(x) 0.5 * dnorm(x, -2, 0.5) + 0.5 * dnorm(x, 2, 0.5)
#' ggplot() +
#'   geom_pdf(fun = f_bim, xlim = c(-3, 3), hdr_xlim = c(-5, 5),
#'     shade_hdr = 0.9)
#'
#' @name geom_pdf
#' @aliases StatPDF GeomPDF
#' @export
geom_pdf <- function(
    mapping = NULL,
    data = NULL,
    stat = StatPDF,
    position = "identity",
    ...,
    na.rm = FALSE,
    show.legend = NA,
    inherit.aes = FALSE,
    fun = NULL,
    cdf_fun = NULL,
    survival_fun = NULL,
    qf_fun = NULL,
    hf_fun = NULL,
    hf_lower = -Inf,
    xlim = NULL,
    support = c(-Inf, Inf),
    n = 101,
    args = list(),
    fill = "grey20",
    color = "black",
    linewidth = NULL,
    alpha = 0.35,
    p = NULL,
    lower.tail = TRUE,
    p_lower = NULL,
    p_upper = NULL,
    shade_outside = FALSE,
    shade_hdr = NULL,
    hdr_xlim = NULL,
    check = TRUE,
    check_tol = 1e-2
    ) {

  if (is.null(data)) data <- ensure_nonempty_data(data)
  validate_data_limits(xlim)
  validate_probability_shading(p, p_lower, p_upper, shade_hdr, shade_outside)
  if (length(shade_hdr) > 1L) {
    cli::cli_abort("{.fn geom_pdf} shades one highest density region: {.arg shade_hdr} must be a single number.")
  }

  default_mapping <- aes(x = after_stat(x), y = after_stat(y))

  if (is.null(mapping)) {
    mapping <- default_mapping
  } else {
    mapping <- modifyList(default_mapping, mapping)
  }

  linewidth_params <- if (is.null(linewidth)) {
    list()
  } else if (utils::packageVersion("ggplot2") < "3.4.0") {
    list(size = linewidth)
  } else {
    list(linewidth = linewidth)
  }

  params <- c(
    list(
      fun = fun,
      cdf_fun = cdf_fun,
      survival_fun = survival_fun,
      qf_fun = qf_fun,
      hf_fun = hf_fun,
      hf_lower = hf_lower,
      n = n,
      xlim = xlim,
      support = support,
      args = args,
      na.rm = na.rm,
      fill = fill,
      color = color,
      alpha = alpha,
      p = p,
      lower.tail = lower.tail,
      p_lower = p_lower,
      p_upper = p_upper,
      shade_outside = shade_outside,
      shade_hdr = shade_hdr,
      hdr_xlim = hdr_xlim,
      check = check,
      check_tol = check_tol
    ),
    linewidth_params,
    list(...)
  )
  params <- drop_overridden_aes_defaults(params, mapping)

  layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = GeomPDF,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = params
  )
}

#' @noRd
check_pdf_sources <- function(fun, cdf_fun, survival_fun, qf_fun, hf_fun) {
  n_provided <- (!is.null(fun)) + (!is.null(cdf_fun)) +
    (!is.null(survival_fun)) + (!is.null(qf_fun)) + (!is.null(hf_fun))
  if (n_provided == 0L) {
    cli::cli_abort("One of {.arg fun}, {.arg cdf_fun}, {.arg survival_fun}, {.arg qf_fun}, or {.arg hf_fun} must be provided.")
  }
  if (n_provided > 1L) {
    cli::cli_abort("Supply only one of {.arg fun}, {.arg cdf_fun}, {.arg survival_fun}, {.arg qf_fun}, or {.arg hf_fun}.")
  }
}

#' @noRd
make_pdf_function <- function(fun = NULL, cdf_fun = NULL, survival_fun = NULL,
                              qf_fun = NULL, hf_fun = NULL, hf_lower = -Inf,
                              args = NULL, support = c(-Inf, Inf),
                              hint = NULL) {
  args <- args %||% list()
  as_pdf_1d(
    fun = fun,
    cdf_fun = cdf_fun,
    survival_fun = survival_fun,
    qf_fun = qf_fun,
    hf_fun = hf_fun,
    hf_lower = hf_lower,
    args = args,
    support = support,
    hint = hint
  )
}

#' @noRd
make_pdf_cdf_function <- function(fun = NULL, cdf_fun = NULL,
                                  survival_fun = NULL, qf_fun = NULL,
                                  hf_fun = NULL, hf_lower = -Inf,
                                  args = NULL, support = c(-Inf, Inf),
                                  hint = NULL) {
  args <- args %||% list()

  if (!is.null(cdf_fun)) {
    as_cdf_1d(fun = cdf_fun, args = args, support = support, hint = hint)
  } else {
    as_cdf_1d(
      pdf_fun = fun,
      survival_fun = survival_fun,
      qf_fun = qf_fun,
      hf_fun = hf_fun,
      hf_lower = hf_lower,
      args = args,
      support = support,
      hint = hint
    )
  }
}

#' @noRd
make_pdf_qf_function <- function(fun = NULL, cdf_fun = NULL,
                                 survival_fun = NULL, qf_fun = NULL,
                                 hf_fun = NULL, hf_lower = -Inf,
                                 args = NULL, support = c(-Inf, Inf),
                                 hint = NULL) {
  args <- args %||% list()

  as_qf_1d(
    fun = qf_fun,
    cdf_fun = cdf_fun,
    pdf_fun = fun,
    survival_fun = survival_fun,
    hf_fun = hf_fun,
    hf_lower = hf_lower,
    args = args,
    support = support,
    hint = hint
  )
}

#' Continue a density to the panel edges, shading included.
#'
#' The stat keeps the ends of the shaded region, or the cutoff of the highest
#' density region, so no probabilities are computed here.
#' @noRd
extend_pdf_curve <- function(data, panel_params, coord, fun, n = 101,
                             xlim = NULL, shade_outside = FALSE,
                             support = c(-Inf, Inf)) {
  cutoff <- data$hdr_cutoff[1L]
  bounds <- c(data$shade_lower[1L], data$shade_upper[1L])
  data <- extend_curve(
    data, panel_params, coord, fun, "density",
    plausible = "nonnegative", n = n, xlim = xlim, stop_at_jumps = TRUE,
    at = if (is.na(cutoff)) bounds else function(x, fun) {
      pdf_hdr_boundaries(x, fun, cutoff)
    }
  )
  if (!is.na(cutoff)) {
    data$in_shade <- pdf_in_hdr(data$density, cutoff)
  } else if (!all(is.na(bounds))) {
    data$in_shade <- pdf_mark_intervals(
      data$x_eval,
      pdf_reconstruct_intervals(bounds[1L], bounds[2L], shade_outside, support)
    )
  }
  data
}

#' Rebuild shading intervals from retained raw boundary metadata.
#' @noRd
pdf_reconstruct_intervals <- function(shade_lower, shade_upper,
                                      shade_outside = FALSE,
                                      support = c(-Inf, Inf)) {
  lower <- if (is.na(shade_lower)) support[1] else shade_lower
  upper <- if (is.na(shade_upper)) support[2] else shade_upper
  if (isTRUE(shade_outside)) {
    rbind(c(support[1], lower), c(upper, support[2]))
  } else {
    rbind(c(lower, upper))
  }
}

#' Insert exact shading-boundary evaluation rows. Boundaries are raw
#' distributional quantiles; a row is inserted only when the boundary lies
#' inside the evaluation window. Positions are transformed
#' exactly once; raw values are retained alongside.
#' @noRd
pdf_insert_boundary_rows <- function(data, boundaries, fun,
                                     x_scale = NULL, y_scale = NULL) {
  boundaries <- unique(boundaries[is.finite(boundaries)])
  if (length(boundaries) == 0L) return(data)

  display_range <- range(data$x_eval, na.rm = TRUE)
  boundaries <- boundaries[boundaries >= display_range[1] & boundaries <= display_range[2]]
  boundaries <- setdiff(boundaries, data$x_eval)
  if (length(boundaries) == 0L) return(data)

  rows <- data[rep(1L, length(boundaries)), , drop = FALSE]
  y_raw <- fun(boundaries)
  rows$x_eval <- boundaries
  rows$x <- scale_forward(x_scale, boundaries)
  rows$density <- y_raw
  rows$y <- scale_forward(y_scale, y_raw)
  if ("ymax" %in% names(rows)) rows$ymax <- rows$y

  out <- rbind(data, rows)
  out[order(out$x_eval), , drop = FALSE]
}

#' @noRd
pdf_probability_intervals <- function(qf, support = c(-Inf, Inf),
                                      p = NULL, lower.tail = TRUE,
                                      p_lower = NULL, p_upper = NULL,
                                      shade_outside = FALSE) {
  support <- validate_support_1d(support)
  if (!is.null(p_lower) && !is.null(p_upper)) {
    q_lower <- qf(p_lower)
    q_upper <- qf(p_upper)
    if (isTRUE(shade_outside)) {
      return(list(
        intervals = rbind(c(support[1], q_lower), c(q_upper, support[2])),
        boundaries = c(q_lower, q_upper),
        shade_lower = q_lower,
        shade_upper = q_upper
      ))
    }
    return(list(
      intervals = rbind(c(q_lower, q_upper)),
      boundaries = c(q_lower, q_upper),
      shade_lower = q_lower,
      shade_upper = q_upper
    ))
  }

  if (!is.null(p)) {
    if (isTRUE(lower.tail)) {
      q <- qf(p)
      return(list(
        intervals = rbind(c(support[1], q)),
        boundaries = q,
        shade_lower = support[1],
        shade_upper = q
      ))
    }
    q <- qf(1 - p)
    return(list(
      intervals = rbind(c(q, support[2])),
      boundaries = q,
      shade_lower = q,
      shade_upper = support[2]
    ))
  }

  list(
    intervals = rbind(support),
    boundaries = numeric(0),
    shade_lower = support[1],
    shade_upper = support[2]
  )
}

#' @noRd
pdf_mark_intervals <- function(x, intervals) {
  in_region <- rep(FALSE, length(x))
  for (i in seq_len(nrow(intervals))) {
    in_region <- in_region | (x >= intervals[i, 1] & x <= intervals[i, 2])
  }
  in_region
}

#' Density cutoff of a highest density region over `hdr_xlim`.
#'
#' The region is the set where the density is at least the cutoff, and the
#' cutoff is the largest one for which that set holds `coverage` of the mass
#' inside `hdr_xlim`. The mass is computed on cells that are fine around every
#' mode, with the density taken as linear between cell midpoints. The cells do
#' not depend on the display grid or on the scales of the plot.
#'
#' @param modes Locations of the local maxima of `fun`.
#' @noRd
pdf_hdr_cutoff <- function(fun, hdr_xlim, coverage, modes, cells = 20000L) {
  knots <- c(
    hdr_xlim[1], integration_knots(fun, hdr_xlim, modes = modes), hdr_xlim[2]
  )
  pieces <- length(knots) - 1L
  per_piece <- max(16L, cells %/% pieces)
  x <- rep(knots[-(pieces + 1L)], each = per_piece) +
    rep(diff(knots) / per_piece, each = per_piece) *
      (rep(seq_len(per_piece), times = pieces) - 0.5)
  # Cells a few doubles wide can have midpoints that round to an endpoint.
  x <- unique(x[x > hdr_xlim[1] & x < hdr_xlim[2]])
  y <- fun(x)
  if (any(!is.finite(y) | y < 0)) {
    cli::cli_abort("HDR shading requires finite, non-negative density values over {.arg hdr_xlim}.")
  }
  if (!any(y > 0)) {
    cli::cli_abort("HDR shading requires positive density somewhere over {.arg hdr_xlim}.")
  }

  m <- length(y)
  width <- diff(x)
  high <- pmax(y[-m], y[-1])
  low <- pmin(y[-m], y[-1])
  end_mass <- y[c(1, m)] * abs(hdr_xlim - x[c(1, m)])
  # Mass where the density is at least `cutoff`.
  mass_above <- function(cutoff) {
    part <- (high - cutoff) / (high - low)
    part[low >= cutoff] <- 1
    part[high < cutoff] <- 0
    sum(width * part * (high + pmax(low, cutoff)) / 2) +
      sum(end_mass[y[c(1, m)] >= cutoff])
  }

  # `mass_above` decreases from the total mass at a cutoff of 0. Search the
  # observed density values first, then between two of them.
  target <- coverage * mass_above(0)
  levels <- sort(unique(c(0, y)))
  from <- 1L
  to <- length(levels)
  if (mass_above(levels[to]) >= target) return(levels[to])
  while (to - from > 1L) {
    middle <- (from + to) %/% 2L
    if (mass_above(levels[middle]) >= target) from <- middle else to <- middle
  }
  ends <- levels[c(from, to)]
  for (step in seq_len(50L)) {
    middle <- mean(ends)
    ends[if (mass_above(middle) >= target) 1L else 2L] <- middle
  }
  ends[1]
}

#' Is a density value inside the HDR? The slack keeps symmetric points, whose
#' densities can differ in the last bit, on the same side.
#' @noRd
pdf_in_hdr <- function(density, cutoff) {
  !is.na(density) & density >= cutoff * (1 - 1e-9)
}

#' End points of the HDR between neighboring points of `x`, by bisection. Each
#' returned point is inside the region, so at a jump in the density the
#' boundary lands on the high side.
#' @noRd
pdf_hdr_boundaries <- function(x, fun, cutoff) {
  x <- sort(unique(x))
  inside <- pdf_in_hdr(fun(x), cutoff)
  i <- which(inside[-1] != inside[-length(inside)])
  if (!length(i)) return(numeric(0))
  within <- ifelse(inside[i], x[i], x[i + 1L])
  without <- ifelse(inside[i], x[i + 1L], x[i])
  for (step in seq_len(52L)) {
    middle <- (within + without) / 2
    hit <- pdf_in_hdr(fun(middle), cutoff)
    within[hit] <- middle[hit]
    without[!hit] <- middle[!hit]
  }
  within
}

#' Add the exact HDR end points to the drawn curve and mark its region.
#' `look_at` holds locations, such as the modes, at which to look for parts of
#' the region that are narrower than the display grid.
#' @noRd
pdf_shade_hdr <- function(data, fun, cutoff, look_at = NULL,
                          x_scale = NULL, y_scale = NULL) {
  shown <- range(data$x_eval)
  x <- c(data$x_eval, look_at[look_at > shown[1] & look_at < shown[2]])
  data <- pdf_insert_boundary_rows(
    data, pdf_hdr_boundaries(x, fun, cutoff), fun,
    x_scale = x_scale, y_scale = y_scale
  )
  data$in_shade <- pdf_in_hdr(data$density, cutoff)
  data
}

#' Resolve shading membership and raw boundary metadata in the Stat.
#' All probability logic happens here, on raw values; the Geom only consumes
#' the resulting columns.
#' @noRd
pdf_add_shading_columns <- function(data, scales, fun, cdf, qf,
                                    support = c(-Inf, Inf), xlim = NULL,
                                    p = NULL, lower.tail = TRUE,
                                    p_lower = NULL, p_upper = NULL,
                                    shade_outside = FALSE, shade_hdr = NULL,
                                    hdr_xlim = NULL,
                                    check = TRUE, check_tol = 1e-2) {
  validate_probability_shading(p, p_lower, p_upper, shade_hdr, shade_outside)
  support <- validate_support_1d(support)
  data$in_shade <- TRUE
  data$shade_lower <- NA_real_
  data$shade_upper <- NA_real_
  data$hdr_cutoff <- NA_real_

  if (!is.null(shade_hdr)) {
    hdr_xlim <- validate_support_1d(hdr_xlim %||% xlim %||% range(data$x_eval, na.rm = TRUE), "hdr_xlim")
    modes <- locate_modes(fun, hdr_xlim, hint = data$x_eval)
    cutoff <- pdf_hdr_cutoff(fun, hdr_xlim, coverage = shade_hdr, modes = modes)
    data <- pdf_shade_hdr(
      data, fun, cutoff, modes, x_scale = scales$x, y_scale = scales$y
    )
    data$hdr_cutoff <- cutoff

    if (ggfunction_check_enabled(check)) {
      mass_inside <- cdf(hdr_xlim[2]) - cdf(hdr_xlim[1])
      if (is.finite(mass_inside) && 1 - mass_inside > check_tol) {
        cli::cli_warn(c(
          "The HDR computation interval omits substantial probability mass.",
          "i" = "Estimated mass inside {.arg hdr_xlim} is {round(mass_inside, 4)}; set a wider {.arg hdr_xlim} or {.arg check = FALSE}."
        ))
      }
    }
    return(data)
  }

  if (!is.null(p) || (!is.null(p_lower) && !is.null(p_upper))) {
    region <- pdf_probability_intervals(
      qf = qf,
      support = support,
      p = p,
      lower.tail = lower.tail,
      p_lower = p_lower,
      p_upper = p_upper,
      shade_outside = shade_outside
    )
    data <- pdf_insert_boundary_rows(
      data, region$boundaries, fun,
      x_scale = scales$x, y_scale = scales$y
    )
    data$in_shade <- pdf_mark_intervals(data$x_eval, region$intervals)
    data$shade_lower <- region$shade_lower
    data$shade_upper <- region$shade_upper
  }

  data
}

#' @rdname geom_pdf
#' @export
StatPDF <- ggproto("StatPDF", Stat,
  default_aes = aes(x = NULL, y = after_stat(y)),

  compute_group = function(data, scales, fun = NULL, cdf_fun = NULL,
                           survival_fun = NULL, qf_fun = NULL,
                           hf_fun = NULL,
                           hf_lower = -Inf,
                           xlim = NULL, support = c(-Inf, Inf),
                           n = 101, args = NULL,
                           p = NULL, lower.tail = TRUE,
                           p_lower = NULL, p_upper = NULL,
                           shade_outside = FALSE, shade_hdr = NULL,
                           hdr_xlim = NULL,
                           check = TRUE, check_tol = 1e-2) {

    # Validate: exactly one source
    check_pdf_sources(fun, cdf_fun, survival_fun, qf_fun, hf_fun)
    support <- validate_support_1d(support)

    grid <- resolve_stat_grid_1d(scales$x, xlim, support = support, n = n)
    fun_injected <- make_pdf_function(
      fun, cdf_fun, survival_fun, qf_fun, hf_fun,
      hf_lower = hf_lower, args = args, support = support, hint = grid$eval
    )
    cdf_injected <- make_pdf_cdf_function(
      fun, cdf_fun, survival_fun, qf_fun, hf_fun,
      hf_lower = hf_lower, args = args, support = support, hint = grid$eval
    )
    qf_injected <- make_pdf_qf_function(
      fun, cdf_fun, survival_fun, qf_fun, hf_fun,
      hf_lower = hf_lower, args = args, support = support, hint = grid$eval
    )

    y_raw <- fun_injected(grid$eval)

    out <- data.frame(
      x = grid$panel,
      x_eval = grid$eval,
      y = scale_forward(scales$y, y_raw),
      density = y_raw
    )
    out <- pdf_insert_boundary_rows(
      out, support_edges(support), fun_injected,
      x_scale = scales$x, y_scale = scales$y
    )

    if (ggfunction_check_enabled(check)) {
      # A density derived from another source is normalized exactly when that
      # source's CDF runs from zero to one.
      if (!is.null(fun)) {
        check_pdf_normalization(
          fun_injected, support[1], support[2], tol = check_tol,
          hint = grid$eval
        )
      } else {
        check_cdf_normalization(
          cdf_injected, support[1], support[2], tol = check_tol
        )
      }
    }

    out <- pdf_add_shading_columns(
      out,
      scales = scales,
      fun = fun_injected,
      cdf = cdf_injected,
      qf = qf_injected,
      support = support,
      xlim = xlim %||% range(grid$eval, na.rm = TRUE),
      p = p,
      lower.tail = lower.tail,
      p_lower = p_lower,
      p_upper = p_upper,
      shade_outside = shade_outside,
      shade_hdr = shade_hdr,
      hdr_xlim = hdr_xlim,
      check = check,
      check_tol = check_tol
    )

    # Density baseline: raw zero, transformed once when finite in the
    # transformation domain; retained as metadata otherwise.
    baseline <- resolve_stat_baseline(scales$y, 0)
    out$baseline_panel <- baseline$panel
    out
  }
)

#' @rdname geom_pdf
#' @export
GeomPDF <- ggproto("GeomPDF", GeomArea,
  setup_data = function(data, params) {
    # The area baseline is the transformed raw-zero density, not panel zero.
    # When the transformation excludes zero, no finite training value exists;
    # draw_panel clips to the visible panel floor instead.
    base <- if ("baseline_panel" %in% names(data)) data$baseline_panel else 0
    transform(data, ymin = base, ymax = y)
  },

  draw_panel = function(self, data, panel_params, coord, arrow = NULL,
                        lineend = "butt", linejoin = "round", linemitre = 10,
                        na.rm = FALSE, p = NULL, lower.tail = TRUE,
                        p_lower = NULL, p_upper = NULL, shade_outside = FALSE,
                        shade_hdr = NULL, fun = NULL, cdf_fun = NULL,
                        survival_fun = NULL, qf_fun = NULL, hf_fun = NULL,
                        hf_lower = -Inf, xlim = NULL,
                        support = c(-Inf, Inf), n = 101,
                        args = NULL, hdr_xlim = NULL,
                        check = TRUE, check_tol = 1e-2
                        ) {

    support <- validate_support_1d(support)
    data <- extend_pdf_curve(
      data, panel_params, coord,
      make_pdf_function(
        fun, cdf_fun, survival_fun, qf_fun, hf_fun,
        hf_lower = hf_lower, args = args, support = support,
        hint = range(data$x_eval)
      ),
      n = n, xlim = xlim, shade_outside = shade_outside, support = support
    )

    baseline_panel <- if ("baseline_panel" %in% names(data)) {
      data$baseline_panel[1]
    } else {
      NA_real_
    }
    base_y <- baseline_draw_value(baseline_panel, panel_params, coord)

    # Closed polygon from a run of in-shade rows down to the baseline.
    build_poly <- function(clip_data, clip_range) {
      pd <- rbind(
        transform(clip_data[1, , drop = FALSE], x = clip_range[1], y = base_y),
        clip_data,
        transform(clip_data[nrow(clip_data), , drop = FALSE], x = clip_range[2], y = base_y)
      )
      pd$colour <- NA
      pd$ymin <- base_y
      pd$ymax <- pd$y
      pd
    }

    area_grobs <- list()

    for (g in split(data, data$group)) {
      g <- g[order(g$x), , drop = FALSE] # for a reversed scale
      in_shade <- if ("in_shade" %in% names(g)) g$in_shade else rep(TRUE, nrow(g))
      if (!any(in_shade, na.rm = TRUE)) next
      runs <- rle(in_shade)
      idx_end <- cumsum(runs$lengths)
      idx_start <- c(1L, utils::head(idx_end, -1L) + 1L)

      for (i in seq_along(runs$values)) {
        if (!runs$values[i]) next
        clip_data <- g[idx_start[i]:idx_end[i], , drop = FALSE]
        clip_range <- range(clip_data$x, na.rm = TRUE)
        area_grobs <- c(area_grobs, list(
          ggproto_parent(GeomArea, self)$draw_panel(
            build_poly(clip_data, clip_range), panel_params, coord, na.rm = na.rm
          )
        ))
      }
    }

    # Create the line grob for the entire function using GeomPath's draw_panel.
    line_grob <- ggproto_parent(GeomPath, self)$draw_panel(
      data, panel_params, coord,
      arrow = arrow,
      lineend = lineend, linejoin = linejoin, linemitre = linemitre,
      na.rm = na.rm
    )

    do.call(grid::grobTree, c(area_grobs, list(line_grob)))
  }
)
