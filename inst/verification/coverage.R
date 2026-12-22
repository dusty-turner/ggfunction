# Coverage of the confidence bands and intervals, measured by simulation.
#
# Every function here works on the output of the package's own stats. A
# simulation that recomputes a band from its formula can only show that the
# formula is right. This one also catches a wrong constant, a shifted step, a
# band that stops too early, or a limit on the wrong side of a jump.
#
# Used by `vignette("coverage-simulation")`, by the test suite (few
# replicates), and by `run-coverage.R` (many replicates, on a schedule).

#' Does a step band contain a monotone function everywhere it is drawn?
#'
#' A stat describes a step band by its corners. Two neighboring corners with
#' x1 < x2 bound the function on [x1, x2) by the limits at x1. A monotone
#' function is extreme at the ends of that interval, so checking `truth(x1)`
#' and the limit of `truth` from the left at x2 checks every point between.
#'
#' @param band Data frame with columns `x`, `ymin` and `ymax`.
#' @param truth The true function, increasing or decreasing.
#' @param truth_left Its left limit; the same function when it is continuous.
step_band_covers <- function(band, truth, truth_left = truth, tol = 1e-12) {
  m <- nrow(band)
  if (m < 2L) return(NA)
  steps <- which(band$x[-1L] > band$x[-m])
  at_start <- truth(band$x[steps])
  at_end <- truth_left(band$x[steps + 1L])
  all(
    pmin(at_start, at_end) >= band$ymin[steps] - tol,
    pmax(at_start, at_end) <= band$ymax[steps] + tol
  )
}

#' Do all points of a PP, SP or QQ plot lie inside its band?
#'
#' These bands are drawn through a grid of points, so the limits are
#' interpolated at the position of each plotted point.
points_in_band <- function(points, band, tol = 1e-9) {
  lower <- stats::approx(band$x, band$ymin, xout = points$x, rule = 2)$y
  upper <- stats::approx(band$x, band$ymax, xout = points$x, rule = 2)$y
  # Next to an open limit there is no finite value to interpolate.
  lower[is.nan(lower)] <- -Inf
  upper[is.nan(upper)] <- Inf
  all(points$y >= lower - tol, points$y <= upper + tol)
}

#' One simulated data set of right-censored exponential times.
#'
#' @param rate_c Rate of the censoring times; 0 means no censoring.
#' @param grid Round times up to multiples of `grid`, which creates ties.
draw_censored <- function(n, rate_c = 0, grid = NULL) {
  event <- stats::rexp(n)
  if (!is.null(grid)) event <- grid * ceiling(event / grid)
  censored <- if (rate_c > 0) stats::rexp(n, rate_c) else rep(Inf, n)
  data.frame(x = pmin(event, censored), status = as.integer(event <= censored))
}

#' Every confidence statement of the package, as a list of cases.
#'
#' Each case has a function `covers(n, level)`, which draws one sample and
#' reports whether the band or interval contained the truth, and a `claim`:
#'
#' * `"guaranteed"`: coverage is at least `level` for every sample size;
#' * `"asymptotic"`: coverage approaches `level` as the sample grows. The
#'   shortfall allowed from `n_min` on is `slack`.
coverage_cases <- function() {
  draw <- function(stat, data, ...) {
    suppressWarnings(stat$compute_group(data, list(x = NULL, y = NULL), ...))
  }
  no_scales <- list(x = NULL, y = NULL)
  surv <- function(t) exp(-pmax(t, 0))
  km <- function(rate_c, ...) {
    force(rate_c)
    function(n, level) {
      band <- draw(ggfunction::StatECDFKMBand, draw_censored(n, rate_c),
                   level = level, ...)
      step_band_covers(band, surv)
    }
  }
  pp_qq <- function(stat, band_stat, ...) {
    function(n, level) {
      d <- data.frame(sample = stats::rnorm(n))
      points <- stat$compute_group(d, no_scales, ...)
      band <- if (identical(band_stat, ggfunction::StatQQPlotBand)) {
        band_stat$compute_group(d, no_scales, level = level, ...)
      } else {
        band_stat$compute_group(d, no_scales, level = level)
      }
      points_in_band(points, band)
    }
  }
  # Nelson-Aalen intervals are pointwise: fix one time in advance and read the
  # interval in force there.
  na_at <- function(t0, rate_c) {
    force(t0)
    force(rate_c)
    function(n, level) {
      ci <- draw(ggfunction::StatECHFNAInterval, draw_censored(n, rate_c),
                 level = level)
      before <- which(ci$x <= t0)
      if (!length(before)) return(FALSE)
      row <- ci[before[which.max(ci$x[before])], ]
      row$ymin <= t0 && t0 <= row$ymax
    }
  }

  case <- function(band, setting, claim, covers, n_min = 1, slack = 0) {
    list(band = band, setting = setting, claim = claim, covers = covers,
         n_min = n_min, slack = slack)
  }

  list(
    case("geom_ecdf", "normal data", "guaranteed", function(n, level) {
      d <- data.frame(x = stats::rnorm(n))
      step_band_covers(draw(ggfunction::StatECDFBand, d, level = level), stats::pnorm)
    }),
    case("geom_ecdf", "Poisson(3) data, with ties", "guaranteed", function(n, level) {
      d <- data.frame(x = stats::rpois(n, 3))
      step_band_covers(
        draw(ggfunction::StatECDFBand, d, level = level),
        truth = function(x) stats::ppois(x, 3),
        truth_left = function(x) stats::ppois(ceiling(x) - 1, 3)
      )
    }),
    case("geom_eqf", "normal data", "guaranteed", function(n, level) {
      d <- data.frame(sample = stats::rnorm(n))
      step_band_covers(draw(ggfunction::StatEQFBand, d, level = level), stats::qnorm)
    }),
    case("geom_echf", "exponential data", "guaranteed", function(n, level) {
      d <- data.frame(x = stats::rexp(n))
      step_band_covers(
        draw(ggfunction::StatECHFBand, d, level = level, band_max = Inf),
        function(x) pmax(x, 0)
      )
    }),
    case("geom_ppplot", "normal null", "guaranteed",
         pp_qq(ggfunction::StatPPPlot, ggfunction::StatPPPlotBand, fun = stats::pnorm)),
    case("geom_spplot", "normal null", "guaranteed",
         pp_qq(ggfunction::StatSPPlot, ggfunction::StatSPPlotBand, fun = stats::pnorm)),
    case("geom_qqplot", "normal null", "guaranteed",
         pp_qq(ggfunction::StatQQPlot, ggfunction::StatQQPlotBand, fun = stats::qnorm)),
    case("geom_ecdf_km", "no censoring", "asymptotic", km(0), 50, 0.02),
    case("geom_ecdf_km", "one third censored", "asymptotic", km(0.5), 50, 0.02),
    case("geom_ecdf_km", "half censored", "asymptotic", km(1), 50, 0.02),
    case("geom_ecdf_km", "one third censored, ep_range = c(0.1, 0.9)", "asymptotic",
         km(0.5, ep_range = c(0.1, 0.9)), 50, 0.02),
    case("geom_ecdf_km", "one third censored, tied times", "asymptotic",
         function(n, level) {
           grid <- 0.25
           d <- draw_censored(n, 0.5, grid = grid)
           band <- draw(ggfunction::StatECDFKMBand, d, level = level)
           # Times are rounded up, so S drops only at multiples of the grid.
           step_band_covers(
             band,
             truth = function(t) surv(grid * floor(t / grid + 1e-9)),
             truth_left = function(t) surv(grid * (ceiling(t / grid - 1e-9) - 1))
           )
         }, 50, 0.02),
    case("geom_echf_na", "pointwise at t = 0.5, one third censored", "asymptotic",
         na_at(0.5, 0.5), 50, 0.03),
    case("geom_echf_na", "pointwise at t = 1, half censored", "asymptotic",
         na_at(1, 1), 50, 0.03)
  )
}

#' Simulate the coverage of every case.
#'
#' @return One row per case, sample size and level, with the coverage, its
#'   Monte Carlo standard error, and `ok`: whether the claim survives. A claim
#'   fails when the coverage is more than four standard errors below what it
#'   promises, so a correct band fails about once in 30,000 checks.
simulate_coverage <- function(n = c(50, 200), level = 0.95, reps = 1000,
                              cases = coverage_cases()) {
  rows <- list()
  for (case in cases) {
    for (n_i in n) {
      for (level_i in level) {
        hit <- vapply(
          seq_len(reps), function(r) case$covers(n_i, level_i), logical(1)
        )
        # A sample without an event in `ep_range` has no band to judge. That is
        # rare, so many such samples mean that the check itself is broken.
        hit <- hit[!is.na(hit)]
        coverage <- mean(hit)
        se <- sqrt(level_i * (1 - level_i) / length(hit))
        rows[[length(rows) + 1L]] <- data.frame(
          band = case$band, setting = case$setting, claim = case$claim,
          n = n_i, level = level_i, coverage = coverage, se = se,
          reps = length(hit),
          ok = length(hit) >= 0.9 * reps &&
            (n_i < case$n_min || coverage >= level_i - case$slack - 4 * se)
        )
      }
    }
  }
  do.call(rbind, rows)
}
