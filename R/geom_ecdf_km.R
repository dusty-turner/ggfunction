#' @importFrom ggplot2 GeomRibbon GeomPoint GeomErrorbar
NULL

# ── Shared helpers for censored data ─────────────────────────────────────────

#' Tabulate Kaplan-Meier / Nelson-Aalen estimates from censored data.
#'
#' Sorts by time, counts events and censorings at each unique time, computes
#' the risk set, then returns KM survival, Nelson-Aalen cumulative hazard,
#' and their variances at every distinct event time.
#'
#' @param time Numeric vector of observed times.
#' @param status Integer/logical vector: 1 = event, 0 = censored.
#' @param na.rm Logical; if `TRUE`, remove NA pairs.
#' @return A `data.frame` with columns `time`, `n_risk`, `n_event`,
#'   `n_censor`, `surv`, `chf`, `var_surv`, `var_chf`, `n`.
#' @noRd
.tabulate_km <- function(time, status, na.rm) {
  if (length(time) != length(status)) {
    cli::cli_abort("{.arg time} and {.arg status} must have the same length.")
  }

  keep <- is.finite(time) & !is.na(status)
  n_removed <- sum(!keep)
  if (n_removed > 0L && !na.rm) {
    cli::cli_warn(c(
      "Removed {n_removed} observation{?s} with missing or non-finite time/status values.",
      "i" = "Set {.arg na.rm = TRUE} to suppress this warning."
    ))
  }
  time   <- time[keep]
  status <- status[keep]

  n <- length(time)
  if (n == 0L) {
    return(data.frame(
      time = numeric(0), n_risk = integer(0), n_event = integer(0),
      n_censor = integer(0), surv = numeric(0), chf = numeric(0),
      var_surv = numeric(0), var_chf = numeric(0), n = integer(0)
    ))
  }

  status <- normalize_status(status)

  # Sort by time
  ord    <- order(time)
  time   <- time[ord]
  status <- status[ord]

  # Tabulate events and censorings at each unique time
  u_times <- unique(time)
  k <- length(u_times)
  at <- match(time, u_times)
  d_i <- tabulate(at[status == 1L], nbins = k)
  c_i <- tabulate(at[status == 0L], nbins = k)

  # Risk set: n_i = n - cumulative (events + censorings) before time i
  cum_removed <- cumsum(d_i + c_i)
  n_i <- c(n, n - cum_removed[-k])

  # Keep only event times (d_i > 0)
  event_mask <- d_i > 0L
  if (!any(event_mask)) {
    return(data.frame(
      time = numeric(0), n_risk = integer(0), n_event = integer(0),
      n_censor = integer(0), surv = numeric(0), chf = numeric(0),
      var_surv = numeric(0), var_chf = numeric(0), n = integer(0)
    ))
  }

  t_evt <- u_times[event_mask]
  d_evt <- d_i[event_mask]
  n_evt <- n_i[event_mask]
  c_evt <- c_i[event_mask]

  # Kaplan-Meier survival: S(t) = prod(1 - d_j / n_j)
  surv <- cumprod(1 - d_evt / n_evt)

  # Nelson-Aalen cumulative hazard: H(t) = sum(d_j / n_j)
  chf <- cumsum(d_evt / n_evt)

  # Greenwood variance of S(t): Var(S) = S^2 * sum(d_j / (n_j * (n_j - d_j)))
  # A singular Greenwood contribution (n_j == d_j) leaves the variance
  # undefined from that time on; it is never replaced by zero.
  greenwood_term <- ifelse(
    n_evt == d_evt,
    NA_real_,
    d_evt / (n_evt * (n_evt - d_evt))
  )
  var_surv <- surv^2 * cumsum(greenwood_term)

  # Nelson variance of H(t): Var(H) = sum(d_j / n_j^2)
  var_chf <- cumsum(d_evt / n_evt^2)

  data.frame(
    time     = t_evt,
    n_risk   = n_evt,
    n_event  = d_evt,
    n_censor = c_evt,
    surv     = surv,
    chf      = chf,
    var_surv = var_surv,
    var_chf  = var_chf,
    n        = n
  )
}

#' Validate a prespecified equal-precision transformed-time domain.
#' @noRd
validate_ep_range <- function(ep_range) {
  if (is.null(ep_range)) return(NULL)
  if (!is.numeric(ep_range) || length(ep_range) != 2L ||
      any(!is.finite(ep_range)) || ep_range[1] <= 0 || ep_range[2] >= 1 ||
      ep_range[1] >= ep_range[2]) {
    cli::cli_abort("{.arg ep_range} must be two values with 0 < a_L < a_U < 1.")
  }
  ep_range
}

#' Observed follow-up range (event and censoring times alike), used for
#' non-inferential domain anchors.
#' @noRd
.observed_time_range <- function(time, status) {
  keep <- is.finite(time) & !is.na(status)
  if (!any(keep)) return(NULL)
  range(time[keep])
}

#' Equal-precision (EP) critical value for simultaneous confidence bands.
#'
#' Nair (1984) standardizes the Kaplan-Meier process so that its maximum over
#' a transformed-time interval `[a_L, a_U]` has a known limit. The critical
#' value solves `tail(x) = alpha`, where `tail(x)` is the Miller-Siegmund
#' approximation to the probability that the maximum exceeds `x`, as
#' documented for SAS LIFETEST.
#'
#' The approximation is for the tail: it rises to a peak near `x = 1` and only
#' then falls. The search therefore runs from large `x` downward and takes the
#' largest root. If `alpha` exceeds the peak, the location of the peak is
#' returned, which is conservative.
#'
#' @param a_L Lower endpoint of the EP time scale.
#' @param a_U Upper endpoint of the EP time scale.
#' @param alpha Significance level (1 - confidence level).
#' @return Scalar critical value.
#' @noRd
.ep_critical_value <- function(a_L, a_U, alpha) {
  if (!is.finite(a_L) || !is.finite(a_U) || a_L <= 0 || a_U >= 1 || a_U <= a_L) {
    # Never a pointwise-normal fallback: an invalid equal-precision domain
    # is a caller error.
    cli::cli_abort("Equal-precision endpoints must satisfy 0 < a_L < a_U < 1.")
  }

  log_term <- log((a_U * (1 - a_L)) / (a_L * (1 - a_U)))
  tail <- function(x) {
    phi <- stats::dnorm(x)
    4 * phi / x + phi * (x - 1 / x) * log_term
  }

  # A band for every time at once is at least as wide as a pointwise interval.
  lower <- stats::qnorm(1 - alpha / 2)
  upper <- max(2 * lower, 4)
  while (tail(upper) > alpha) upper <- 2 * upper

  x <- seq(upper, lower, length.out = 1001L)
  above <- which(tail(x) >= alpha)
  if (!length(above)) return(x[which.max(tail(x))])
  i <- above[1L]
  if (i == 1L) return(x[1L])
  stats::uniroot(
    function(x) tail(x) - alpha, lower = x[i], upper = x[i - 1L],
    tol = 1e-10
  )$root
}

#' Simultaneous equal-precision band for a Kaplan-Meier curve.
#'
#' `S(t)` is the Kaplan-Meier estimate and `G(t)` Greenwood's sum, so
#' `S(t) * sqrt(G(t))` is its standard error. The band covers the event times
#' whose transformed time `a(t) = n G(t) / (1 + n G(t))` lies in `ep_range`.
#' Without censoring `a(t)` is the proportion that has failed by `t`.
#'
#' The limits are computed for `asin(sqrt(S))` and transformed back:
#' `sin(asin(sqrt(S)) -/+ c/2 * sqrt(G S / (1 - S)))^2`, with `c` the
#' equal-precision critical value (Borgan and Liestol, 1990). They stay in
#' `[0, 1]`, and they are much closer to their nominal level than
#' `S -/+ c S sqrt(G)` in small samples and near 0 and 1.
#'
#' The band runs from the first to the last of these event times. It does not
#' continue to the next event: `S(t)` stays constant in that gap while the true
#' curve falls, and with few subjects at risk the gap can be long. Drawing the
#' band there lowered its coverage from 95% to 92.5% in simulations with 50
#' subjects, half of them censored.
#'
#' @param tab Output of `.tabulate_km()`.
#' @param level Confidence level.
#' @param ep_range `c(a_L, a_U)`, or `NULL` to use the first and last valid
#'   transformed event times.
#' @return Data frame with columns `x`, `ymin` and `ymax`: the limits hold from
#'   the `x` of their row to that of the next. The last row closes the last
#'   step. Zero rows when fewer than two event times are in the domain.
#' @noRd
.km_ep_band <- function(tab, level = 0.95, ep_range = c(0.05, 0.95)) {
  none <- data.frame(x = numeric(0), ymin = numeric(0), ymax = numeric(0))
  if (nrow(tab) == 0L) return(none)
  S <- tab$surv
  G <- tab$var_surv / S^2
  a <- tab$n[1L] * G / (1 + tab$n[1L] * G)

  # Greenwood's sum is undefined once everyone at risk fails. Such times are
  # never part of the band.
  valid <- is.finite(a) & a > 0 & a < 1
  if (!any(valid)) return(none)
  ends <- ep_range %||% range(a[valid])
  if (ends[1L] >= ends[2L]) return(none)
  keep <- which(valid & a >= ends[1L] - prob_slack & a <= ends[2L] + prob_slack)
  if (length(keep) < 2L) return(none)
  from <- keep[-length(keep)]

  crit <- .ep_critical_value(ends[1L], ends[2L], alpha = 1 - level)
  center <- asin(sqrt(S[from]))
  half <- crit / 2 * sqrt(G[from] * S[from] / (1 - S[from]))
  ymin <- sin(pmax(0, center - half))^2
  ymax <- sin(pmin(pi / 2, center + half))^2

  data.frame(
    x = tab$time[keep],
    ymin = c(ymin, ymin[length(ymin)]),
    ymax = c(ymax, ymax[length(ymax)])
  )
}

#' Return sorted censoring times for censor-mark rendering.
#'
#' @param time Numeric vector of observed times.
#' @param status Integer/logical vector: 1 = event, 0 = censored.
#' @param na.rm Logical; if `TRUE`, remove NA pairs.
#' @return Sorted numeric vector of times where `status == 0`.
#' @noRd
.censoring_times <- function(time, status, na.rm) {
  if (length(time) != length(status)) {
    cli::cli_abort("{.arg time} and {.arg status} must have the same length.")
  }

  keep <- is.finite(time) & !is.na(status)
  n_removed <- sum(!keep)
  if (n_removed > 0L && !na.rm) {
    cli::cli_warn(c(
      "Removed {n_removed} observation{?s} with missing or non-finite time/status values.",
      "i" = "Set {.arg na.rm = TRUE} to suppress this warning."
    ))
  }
  time   <- time[keep]
  status <- status[keep]
  status <- normalize_status(status)
  sort(time[status == 0L])
}


# ── geom_ecdf_km ────────────────────────────────────────────────────────────

#' Plot a Kaplan-Meier Survival Curve for Censored Data
#'
#' `geom_ecdf_km()` computes the Kaplan-Meier product-limit survival estimator
#' from right-censored data and renders it as a decreasing step function
#' starting at 1, using the same visual conventions as
#' [geom_survival_discrete()]. By default a simultaneous 95% confidence band is
#' drawn around the curve, and censoring times are marked with "+" symbols.
#'
#' The Kaplan-Meier estimator at event time \eqn{t_j} is
#' \deqn{\hat{S}(t) = \prod_{t_j \le t} \left(1 - \frac{d_j}{n_j}\right),}
#' where \eqn{d_j} is the number of events and \eqn{n_j} is the number at risk
#' just before \eqn{t_j}. The curve ends at the last follow-up time, because the
#' data say nothing about later times. If the last subject has the event, the
#' estimate is 0 from then on, and the curve runs to the panel edge.
#'
#' @section Confidence band:
#' The band is simultaneous: with probability of about `level`, it contains the
#' whole survival curve over the times it spans, not just the curve at one
#' chosen time. It is Nair's (1984) equal-precision (EP) band, computed on the
#' arcsine-square-root scale of Borgan and Liestøl (1990).
#'
#' Let \eqn{G(t) = \sum_{t_j \le t} d_j / \{n_j(n_j - d_j)\}} be Greenwood's sum,
#' so that \eqn{\hat{S}(t) \sqrt{G(t)}} is the standard error of
#' \eqn{\hat{S}(t)}. The limits are
#' \deqn{\sin^2\left\{\sin^{-1}\sqrt{\hat{S}(t)} \pm
#' \frac{c}{2} \sqrt{\frac{\hat{S}(t)\,G(t)}{1 - \hat{S}(t)}}\right\},}
#' with the angle kept in \eqn{[0, \pi/2]}. The limits therefore stay in
#' \eqn{[0, 1]} without clipping. Without censoring the angle has the constant
#' half-width \eqn{c / (2\sqrt{n})}.
#'
#' The band runs from the first to the last event time at which
#' \eqn{a(t) = n G(t) / \{1 + n G(t)\}} lies in `ep_range`. Without censoring,
#' \eqn{a(t)} is the proportion of the sample that has failed by \eqn{t}, so the
#' default `c(0.05, 0.95)` leaves out about the first and the last 5 percent of
#' the events. Nothing is claimed outside the band: near the two ends the
#' variance estimate rests on a handful of events or of subjects at risk. The
#' critical value \eqn{c} depends only on `level` and `ep_range`.
#'
#' The band is asymptotic: no finite sample size guarantees its level. Simulated
#' coverage, with and without censoring, is reported in
#' `vignette("coverage-simulation", package = "ggfunction")`.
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
#' @param conf_int Logical. If `TRUE` (the default), draws a simultaneous
#'   equal-precision confidence band around the KM curve.
#' @param level Confidence level for the band. Defaults to `0.95`.
#' @param conf_alpha Alpha (transparency) of the confidence ribbon. Defaults
#'   to `0.4`.
#' @param ep_range Numeric vector `c(a_L, a_U)` with `0 < a_L < a_U < 1`: the
#'   transformed times over which the band is simultaneous. Defaults to
#'   `c(0.05, 0.95)`; see the section on the confidence band. Use `NULL` to
#'   span every event time with a finite variance estimate. The endpoints then
#'   depend on the data, which the theory does not allow for.
#' @param censor_marks Logical. If `TRUE` (the default), draws "+" marks at
#'   censoring times on the survival curve.
#' @param censor_shape Shape for censoring marks. Defaults to `3` ("+").
#' @param censor_size Size for censoring marks. Defaults to `2`.
#'
#' @section Computed variables:
#' These are calculated by the `stat` part of the layer and can be accessed
#' with [ggplot2::after_stat()].
#' \describe{
#'   \item{`after_stat(x)`}{Event or censoring times used by the displayed
#'   layer.}
#'   \item{`after_stat(y)`}{Kaplan-Meier survival estimates for the main curve,
#'   or survival estimates at censoring times for censor marks.}
#'   \item{`after_stat(ymin)` and `after_stat(ymax)`}{Lower and upper simultaneous
#'   confidence-band limits when `conf_int = TRUE`.}
#' }
#'
#' @section Dropped variables:
#' `status` is used to compute event times, censoring times, and risk sets, but
#' is not available after statistical transformation.
#'
#' @section Aesthetics:
#' `geom_ecdf_km()` requires the following aesthetics:
#' \describe{
#'   \item{`x`}{Observed time (event or censoring time).}
#'   \item{`status`}{Event indicator: 1 = event occurred, 0 = censored.}
#' }
#' It also understands `alpha`, `colour`/`color`, `fill`, `group`, `linetype`,
#' `linewidth`, `shape`, `size`, and `stroke`.
#'
#' @return A ggplot2 layer, or a list of layers when `conf_int = TRUE` or
#'   `censor_marks = TRUE`.
#'
#' @references
#' Nair, V. N. (1984). Confidence bands for survival functions with censored
#' data: a comparative study. *Technometrics*, 26(3), 265--275.
#' \doi{10.1080/00401706.1984.10487964}.
#'
#' Borgan, Ø., and Liestøl, K. (1990). A note on confidence intervals and bands
#' for the survival function based on transformations. *Scandinavian Journal of
#' Statistics*, 17(1), 35--41.
#'
#' @examples
#' set.seed(42)
#' n <- 50
#' true_time <- rexp(n, rate = 0.5)
#' cens_time <- rexp(n, rate = 0.2)
#' df <- data.frame(
#'   time   = pmin(true_time, cens_time),
#'   status = as.integer(true_time <= cens_time)
#' )
#'
#' ggplot(df, aes(x = time, status = status)) +
#'   geom_ecdf_km()
#'
#' # Without confidence band or censor marks
#' ggplot(df, aes(x = time, status = status)) +
#'   geom_ecdf_km(conf_int = FALSE, censor_marks = FALSE)
#'
#' # Grouped data
#' df2 <- data.frame(
#'   time   = c(rexp(40, 0.5), rexp(40, 1)),
#'   status = sample(0:1, 80, replace = TRUE, prob = c(0.2, 0.8)),
#'   group  = rep(c("A", "B"), each = 40)
#' )
#' ggplot(df2, aes(x = time, status = status, colour = group)) +
#'   geom_ecdf_km()
#'
#' @seealso [geom_ecdf()] for complete (uncensored) data,
#'   [geom_survival()] and [geom_survival_discrete()] for theoretical survival
#'   functions, [geom_echf_na()] for the Nelson-Aalen cumulative hazard.
#'
#' @name geom_ecdf_km
#' @aliases StatECDFKM StatECDFKMBand StatCensorMarks
#' @export
geom_ecdf_km <- function(
    mapping      = NULL,
    data         = NULL,
    stat         = StatECDFKM,
    position     = "identity",
    ...,
    na.rm        = FALSE,
    show.legend  = NA,
    inherit.aes  = TRUE,
    open_fill    = NULL,
    vert_type    = "dashed",
    show_points  = NULL,
    show_vert    = NULL,
    conf_int     = TRUE,
    level        = 0.95,
    conf_alpha   = 0.4,
    ep_range     = c(0.05, 0.95),
    censor_marks = TRUE,
    censor_shape = 3,
    censor_size  = 2
) {
  validate_ep_range(ep_range)
  if (conf_int) validate_conf_level(level)
  default_mapping <- aes(y = after_stat(y))
  if (is.null(mapping)) {
    mapping <- default_mapping
  } else {
    mapping <- modifyList(default_mapping, mapping)
  }

  main_layer <- status_layer(
    data        = data,
    mapping     = mapping,
    stat        = stat,
    geom        = GeomSurvivalDiscrete,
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

  layers <- list()

  if (conf_int) {
    ribbon_layer <- status_layer(
      data        = data,
      mapping     = band_input_mapping(mapping),
      stat        = StatECDFKMBand,
      geom        = GeomRibbon,
      position    = position,
      show.legend = FALSE,
      inherit.aes = inherit.aes,
      params      = list(
        na.rm     = na.rm,
        level     = level,
        ep_range  = ep_range,
        fill      = "grey60",
        linewidth = 0,
        alpha     = conf_alpha
      )
    )
    layers <- c(layers, list(ribbon_layer))
  }

  layers <- c(layers, list(main_layer))

  if (censor_marks) {
    censor_layer <- status_layer(
      data        = data,
      mapping     = merge_input_mapping(mapping, aes(y = after_stat(y))),
      stat        = StatCensorMarks,
      geom        = GeomPoint,
      position    = position,
      show.legend = FALSE,
      inherit.aes = inherit.aes,
      params      = list(
        na.rm = na.rm,
        shape = censor_shape,
        size  = censor_size
      )
    )
    layers <- c(layers, list(censor_layer))
  }

  if (length(layers) == 1L) layers[[1L]] else layers
}


#' @rdname geom_ecdf_km
#' @export
StatECDFKM <- ggproto("StatECDFKM", Stat,
  required_aes = c("x", "status"),
  dropped_aes  = "status",

  compute_group = function(data, scales, na.rm = FALSE) {
    orientation <- scale_orientation(scales$x, data$x)
    time <- orientation * data$x
    tab <- .tabulate_km(time, data$status, na.rm = na.rm)
    rng <- .observed_time_range(time, data$status)
    if (is.null(rng)) return(data.frame(x = numeric(0), y = numeric(0)))

    if (nrow(tab) == 0L) {
      # All censored: S(t) = 1 over the observation domain, no jumps.
      times <- unique(rng)
      surv_vals <- rep(1, length(times))
      prev <- surv_vals
      jump <- rep(FALSE, length(times))
    } else {
      times <- tab$time
      surv_vals <- tab$surv
      prev <- c(1, surv_vals[-length(surv_vals)])
      jump <- rep(TRUE, length(times))
      if (rng[2] > max(times)) {
        # Trailing follow-up (a censoring after the last event) extends the
        # curve horizontally; the added row is not an event.
        s_last <- surv_vals[length(surv_vals)]
        times <- c(times, rng[2])
        surv_vals <- c(surv_vals, s_last)
        prev <- c(prev, s_last)
        jump <- c(jump, FALSE)
      }
    }

    # The data say nothing about survival after the last follow-up time, except
    # when everyone has had the event by then: the estimate stays at zero.
    ended <- surv_vals[length(surv_vals)] > 0
    out <- data.frame(
      x = orientation * times,
      y = scale_forward(scales$y, surv_vals),
      survival = surv_vals,
      y_prev = scale_forward(scales$y, prev),
      jump = jump,
      ends_here = ended,
      x_reversed = orientation < 0
    )
    out$baseline_panel <- resolve_stat_baseline(scales$y, 0)$panel
    out$top_panel <- resolve_stat_baseline(scales$y, 1)$panel
    out
  }
)


#' @rdname geom_ecdf_km
#' @export
StatECDFKMBand <- ggproto("StatECDFKMBand", Stat,
  required_aes = c("x", "status"),
  dropped_aes  = "status",

  compute_group = function(data, scales, na.rm = FALSE, level = 0.95,
                           ep_range = c(0.05, 0.95)) {
    validate_conf_level(level)
    ep_range <- validate_ep_range(ep_range)
    orientation <- scale_orientation(scales$x, data$x)
    time <- orientation * data$x
    tab <- .tabulate_km(time, data$status, na.rm = na.rm)
    if (nrow(tab) == 0L) return(data.frame())

    band <- .km_ep_band(tab, level = level, ep_range = ep_range)
    if (nrow(band) == 0L) {
      cli::cli_warn(c(
        "No valid domain exists for the equal-precision confidence band; the band is omitted.",
        "i" = "Fewer than two event times fall inside {.arg ep_range}, or Greenwood's variance is undefined or degenerate."
      ))
      return(data.frame())
    }
    .place_step_band(.expand_step_ribbon(band), scales, orientation)
  }
)


#' @rdname geom_ecdf_km
#' @export
StatCensorMarks <- ggproto("StatCensorMarks", Stat,
  required_aes = c("x", "status"),
  dropped_aes  = "status",

  compute_group = function(data, scales, na.rm = FALSE) {
    orientation <- scale_orientation(scales$x, data$x)
    time <- orientation * data$x
    ct <- .censoring_times(time, data$status, na.rm = na.rm)
    if (length(ct) == 0L) return(data.frame(x = numeric(0), y = numeric(0)))

    # S(t) is right-continuous: its value at a censoring time is the one set
    # by the latest event at or before it, or 1 before the first event.
    tab <- .tabulate_km(time, data$status, na.rm = na.rm)
    surv_at_censor <- c(1, tab$surv)[findInterval(ct, tab$time) + 1L]

    data.frame(
      x = orientation * ct,
      y = scale_forward(scales$y, surv_at_censor),
      survival = surv_at_censor
    )
  }
)


# ── geom_echf_na ─────────────────────────────────────────────────────────────

#' Plot a Nelson-Aalen Cumulative Hazard Estimate for Censored Data
#'
#' `geom_echf_na()` computes the Nelson-Aalen cumulative hazard estimator from
#' right-censored data and renders it as an increasing step function starting
#' at 0, using the same visual conventions as [geom_cdf_discrete()]. An
#' optional pointwise normal interval display (defaulting to 95%) is drawn at
#' event times using the Nelson variance estimator. These pointwise intervals
#' are drawn as gray error bars by default to distinguish them visually
#' from simultaneous confidence bands.
#'
#' The Nelson-Aalen estimator at event time \eqn{t_j} is
#' \deqn{\hat{H}(t) = \sum_{t_j \le t} \frac{d_j}{n_j},}
#' where \eqn{d_j} is the number of events and \eqn{n_j} is the number at risk
#' just before \eqn{t_j}. The curve ends at the last follow-up time.
#'
#' The pointwise confidence intervals use the Nelson variance estimator
#' \deqn{\widehat{\mathrm{Var}}[\hat{H}(t)] = \sum_{t_j \le t}
#' \frac{d_j}{n_j^2}}
#' with the normal critical value, giving pointwise bounds
#' \eqn{\hat{H}(t) \pm z_{1-\alpha/2}\,\mathrm{se}(t)} with lower bound
#' clipped to 0.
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
#' @param conf_int Logical. If `TRUE` (the default), draws pointwise normal
#'   confidence intervals for the Nelson-Aalen estimate.
#' @param level Confidence level for the intervals. Defaults to `0.95`.
#' @param conf_geom Confidence display to use when `conf_int = TRUE`.
#'   `"errorbar"` (the default) draws the pointwise intervals as bars at
#'   event times; `"none"` suppresses them. There is no ribbon option:
#'   throughout ggfunction, ribbons are reserved for simultaneous confidence
#'   bands, and the Nelson-Aalen intervals hold only one time at a time.
#' @param conf_colour Colour or fill for the confidence display. Defaults
#'   to `"grey60"`.
#' @param conf_linewidth Line width for `conf_geom = "errorbar"`. Defaults
#'   to `0.4`.
#' @param conf_alpha Alpha (transparency) of the confidence display. Defaults
#'   to `0.4`.
#' @param conf_width Width of the error-bar caps when `conf_geom = "errorbar"`.
#'   Defaults to `NULL`, which uses 2% of the event-time range. Use `0` for
#'   capless vertical interval bars.
#'
#' @section Computed variables:
#' These are calculated by the `stat` part of the layer and can be accessed
#' with [ggplot2::after_stat()].
#' \describe{
#'   \item{`after_stat(x)`}{Event times.}
#'   \item{`after_stat(y)`}{Nelson-Aalen cumulative hazard estimates.}
#'   \item{`after_stat(ymin)` and `after_stat(ymax)`}{Lower and upper confidence
#'   interval limits when `conf_int = TRUE`.}
#' }
#'
#' @section Dropped variables:
#' `status` is used to compute event times and risk sets, but is not available
#' after statistical transformation.
#'
#' @section Aesthetics:
#' `geom_echf_na()` requires the following aesthetics:
#' \describe{
#'   \item{`x`}{Observed time (event or censoring time).}
#'   \item{`status`}{Event indicator: 1 = event occurred, 0 = censored.}
#' }
#' It also understands `alpha`, `colour`/`color`, `fill`, `group`, `linetype`,
#' `linewidth`, `shape`, `size`, and `stroke`.
#'
#' @return A ggplot2 layer, or a list of two layers when a confidence display
#'   is drawn.
#'
#' @examples
#' set.seed(42)
#' n <- 50
#' true_time <- rexp(n, rate = 0.5)
#' cens_time <- rexp(n, rate = 0.2)
#' df <- data.frame(
#'   time   = pmin(true_time, cens_time),
#'   status = as.integer(true_time <= cens_time)
#' )
#'
#' ggplot(df, aes(x = time, status = status)) +
#'   geom_echf_na()
#'
#' # Without confidence intervals
#' ggplot(df, aes(x = time, status = status)) +
#'   geom_echf_na(conf_int = FALSE)
#'
#' # Grouped data
#' df2 <- data.frame(
#'   time   = c(rexp(40, 0.5), rexp(40, 1)),
#'   status = sample(0:1, 80, replace = TRUE, prob = c(0.2, 0.8)),
#'   group  = rep(c("A", "B"), each = 40)
#' )
#' ggplot(df2, aes(x = time, status = status, colour = group)) +
#'   geom_echf_na()
#'
#' @seealso [geom_echf()] for complete (uncensored) data,
#'   [geom_chf()] for theoretical cumulative hazard functions,
#'   [geom_ecdf_km()] for the Kaplan-Meier survival curve.
#'
#' @name geom_echf_na
#' @aliases StatECHFNA StatECHFNAInterval
#' @export
geom_echf_na <- function(
    mapping     = NULL,
    data        = NULL,
    stat        = StatECHFNA,
    position    = "identity",
    ...,
    na.rm       = FALSE,
    show.legend = NA,
    inherit.aes = TRUE,
    open_fill   = NULL,
    vert_type   = "dashed",
    show_points = NULL,
    show_vert   = NULL,
    conf_int    = TRUE,
    level       = 0.95,
    conf_alpha  = 0.4,
    conf_geom   = c("errorbar", "none"),
    conf_colour = "grey60",
    conf_linewidth = 0.4,
    conf_width  = NULL
) {
  if (identical(conf_geom, "ribbon")) {
    cli::cli_abort(c(
      "{.code conf_geom = \"ribbon\"} is not available in {.fn geom_echf_na}.",
      "i" = "Nelson-Aalen intervals are pointwise, so they are drawn as error bars.",
      "i" = "Ribbons are reserved for simultaneous confidence bands."
    ), call = NULL)
  }
  conf_geom <- match.arg(conf_geom)
  if (conf_int) validate_conf_level(level)

  default_mapping <- aes(y = after_stat(y))
  if (is.null(mapping)) {
    mapping <- default_mapping
  } else {
    mapping <- modifyList(default_mapping, mapping)
  }

  main_layer <- status_layer(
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

  if (!conf_int || identical(conf_geom, "none")) return(main_layer)

  conf_params <- list(
    na.rm     = na.rm,
    level     = level,
    colour    = conf_colour,
    linewidth = conf_linewidth,
    alpha     = conf_alpha
  )
  if (!is.null(conf_width)) conf_params$width <- conf_width

  conf_layer <- status_layer(
    data        = data,
    mapping     = band_input_mapping(mapping),
    stat        = StatECHFNAInterval,
    geom        = GeomECHFNAErrorbar,
    position    = position,
    show.legend = FALSE,
    inherit.aes = inherit.aes,
    params      = conf_params
  )

  list(conf_layer, main_layer)
}


# The caps are placed when they are drawn. As `xmin` and `xmax` columns they
# would widen the axis by a little on both sides, and a curve with
# `xlim = c(0, max(time))` would then stop just short of the panel edge.
GeomECHFNAErrorbar <- ggproto("GeomECHFNAErrorbar", GeomErrorbar,
  setup_data = function(self, data, params) {
    width <- params$width
    data$width <- if (is.null(width)) .echf_na_interval_width(data$x) else width
    data
  },

  draw_panel = function(self, data, panel_params, coord, lineend = "butt",
                        width = NULL, flipped_aes = FALSE) {
    if (is.null(data$xmin)) {
      data$xmin <- data$x - data$width / 2
      data$xmax <- data$x + data$width / 2
    }
    ggproto_parent(GeomErrorbar, self)$draw_panel(
      data, panel_params, coord, lineend = lineend, flipped_aes = flipped_aes
    )
  }
)


#' @rdname geom_echf_na
#' @export
StatECHFNA <- ggproto("StatECHFNA", Stat,
  required_aes = c("x", "status"),
  dropped_aes  = "status",

  compute_group = function(data, scales, na.rm = FALSE) {
    orientation <- scale_orientation(scales$x, data$x)
    time <- orientation * data$x
    tab <- .tabulate_km(time, data$status, na.rm = na.rm)
    rng <- .observed_time_range(time, data$status)
    if (is.null(rng)) return(data.frame(x = numeric(0), y = numeric(0)))

    if (nrow(tab) == 0L) {
      # All censored: H(t) = 0 over the observation domain, no jumps.
      times <- unique(rng)
      chf_vals <- rep(0, length(times))
      prev <- chf_vals
      jump <- rep(FALSE, length(times))
    } else {
      times <- tab$time
      chf_vals <- tab$chf
      prev <- c(0, chf_vals[-length(chf_vals)])
      jump <- rep(TRUE, length(times))
      if (rng[2] > max(times)) {
        h_last <- chf_vals[length(chf_vals)]
        times <- c(times, rng[2])
        chf_vals <- c(chf_vals, h_last)
        prev <- c(prev, h_last)
        jump <- c(jump, FALSE)
      }
    }

    # After the last follow-up time nobody is left to show the hazard.
    out <- data.frame(
      x = orientation * times,
      y = scale_forward(scales$y, chf_vals),
      cumhazard = chf_vals,
      y_prev = scale_forward(scales$y, prev),
      jump = jump,
      ends_here = TRUE,
      x_reversed = orientation < 0
    )
    # The cumulative-hazard baseline trains on raw zero when the transform
    # allows it; no artificial upper endpoint is forced.
    out$baseline_panel <- resolve_stat_baseline(scales$y, 0)$panel
    out
  }
)


#' @rdname geom_echf_na
#' @export
StatECHFNAInterval <- ggproto("StatECHFNAInterval", Stat,
  required_aes = c("x", "status"),
  dropped_aes  = "status",

  compute_group = function(data, scales, na.rm = FALSE, level = 0.95) {
    validate_conf_level(level)
    orientation <- scale_orientation(scales$x, data$x)
    out <- .echf_na_intervals(
      orientation * data$x, data$status, na.rm = na.rm, level = level
    )
    if (nrow(out) == 0L) return(out)
    out$x <- orientation * out$x
    out$ymin <- scale_forward(scales$y, out$ymin)
    out$ymax <- scale_forward(scales$y, out$ymax)
    out
  }
)


.echf_na_intervals <- function(time, status, na.rm = FALSE, level = 0.95) {
  tab <- .tabulate_km(time, status, na.rm = na.rm)
  if (nrow(tab) == 0L) return(data.frame())
  se <- sqrt(tab$var_chf)
  z <- stats::qnorm(1 - (1 - level) / 2)
  df <- data.frame(
    x    = tab$time,
    ymin = pmax(0, tab$chf - z * se),
    ymax = tab$chf + z * se
  )
  df[is.finite(df$x) & is.finite(df$ymin) & is.finite(df$ymax), , drop = FALSE]
}

.echf_na_interval_width <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) return(0)
  span <- diff(range(x))
  if (span > 0) {
    0.02 * span
  } else {
    0.02 * max(abs(x[1L]), 1)
  }
}
