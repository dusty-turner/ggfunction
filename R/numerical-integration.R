# R/numerical-integration.R
#
# Cumulative integrals of densities and hazards.
#
# A single `integrate(f, -Inf, x)` call samples `f` at a few dozen fixed
# points. When the mass is narrow relative to the interval, or far from it,
# every sample can underflow to zero; `integrate()` then returns 0 and reports
# success. The functions here avoid that in two steps:
#
#   1. find where the mass is, by evaluating `f` on a grid that is fine at
#      every scale and climbing to each local maximum (`locate_modes()`);
#   2. split the support at points spaced geometrically around each maximum
#      and integrate piece by piece (`cumulative_integral()`).
#
# Whatever the width of a peak, some pieces next to it have about that width,
# so `integrate()` resolves each piece. The pieces are integrated once and
# reused, so evaluating the cumulative integral at a new point costs one
# short `integrate()` call.

#' Points at which to look for the mass of `f`.
#'
#' Spacing is proportional to the distance from the origin, or from a finite
#' endpoint, so the relative resolution is the same (about 1%) from 1e-10 to
#' 1e10. A normal density is positive in double precision out to 38 standard
#' deviations, so this finds one whose standard deviation is at least 1/6000
#' of its mean. `hint` adds points where the caller expects mass, usually the
#' display grid, and finds narrower ones there.
#' @noRd
mass_scan_points <- function(support, hint = NULL) {
  offsets <- exp(seq(log(1e-10), log(1e10), length.out = 4000))
  lower <- support[1]
  upper <- support[2]
  points <- if (is.finite(lower) && is.finite(upper)) {
    width <- upper - lower
    near <- width * offsets[offsets < 0.5]
    c(seq(lower, upper, length.out = 4001), lower + near, upper - near)
  } else if (is.finite(lower)) {
    c(lower, lower + offsets)
  } else if (is.finite(upper)) {
    c(upper - offsets, upper)
  } else {
    c(-offsets, 0, offsets)
  }
  points <- c(points, hint[is.finite(hint)])
  points <- sort(unique(points))
  points[points >= lower & points <= upper]
}

#' Local maxima of a non-negative function, located by zooming in on every
#' peak of a multiscale scan. Returns at most `max_modes` locations, highest
#' first.
#' @noRd
locate_modes <- function(f, support, hint = NULL, max_modes = 25L) {
  height <- function(x) {
    y <- tryCatch(suppressWarnings(f(x)), error = function(e) NULL)
    if (!is.numeric(y) || length(y) != length(x)) return(rep(-Inf, length(x)))
    y[is.nan(y) | is.na(y)] <- -Inf
    y
  }

  x <- mass_scan_points(support, hint)
  y <- height(x)
  m <- length(x)
  if (!any(y > 0)) return(numeric(0))

  # A peak is at least as high as both neighbors and higher than one of them;
  # that keeps both ends of a plateau and skips its interior.
  left <- c(-Inf, y[-m])
  right <- c(y[-1], -Inf)
  peak <- which(y > 0 & y >= left & y >= right & (y > left | y > right))
  # Round-off makes many tiny peaks where the function is flat, as at the top of
  # every smooth mode. A real one either drops at once, like the edge of a
  # plateau, or is separated from every higher one by lower ground.
  clearly_lower <- y * (1 - 1e-6)
  edge <- pmin(left, right) < clearly_lower
  modes <- integer(0)
  for (i in peak[order(y[peak], decreasing = TRUE)]) {
    if (length(modes) == max_modes) break
    dips <- vapply(modes, function(j) min(y[i:j]) < clearly_lower[i], logical(1))
    if (edge[i] || all(dips)) modes <- c(modes, i)
  }

  vapply(modes, function(i) {
    lo <- x[max(i - 1L, 1L)]
    hi <- x[min(i + 1L, m)]
    best <- x[i]
    for (round in seq_len(8L)) {
      z <- sort(unique(c(best, seq(lo, hi, length.out = 41L))))
      k <- which.max(height(z))
      best <- z[k]
      lo <- z[max(k - 1L, 1L)]
      hi <- z[min(k + 1L, length(z))]
    }
    best
  }, numeric(1))
}

#' Break points for piecewise integration: geometric offsets around every
#' mode and around every finite endpoint, strictly inside the support.
#'
#' A density can be infinite at an endpoint and hold real mass extremely close
#' to it, as a gamma density with a small shape does. The offsets around
#' endpoints therefore go down to about 1e-36.
#' @noRd
integration_knots <- function(f, support, hint = NULL,
                              modes = locate_modes(f, support, hint)) {
  ends <- support[is.finite(support)]
  if (!length(c(modes, ends))) modes <- 0

  finite_width <- all(is.finite(support))
  around <- function(center, offsets) {
    unit <- if (finite_width) diff(support) else max(abs(center), 1)
    center + unit * c(-offsets, 0, offsets)
  }
  knots <- c(
    unlist(lapply(modes, around, offsets = 4^(-20:15))),
    unlist(lapply(ends, around, offsets = c(16^(-30:-11), 4^(-20:15))))
  )
  knots <- sort(unique(knots))
  knots[knots > support[1] & knots < support[2]]
}

#' One integral, or `NA` when `integrate()` cannot vouch for it.
#'
#' `integrate()` reports round-off when it is asked for more accuracy than
#' double precision allows, although the result is good. The error estimate
#' decides: a result is kept if that estimate is small in absolute or in
#' relative terms.
#' @noRd
integrate_piece <- function(f, lower, upper) {
  if (lower >= upper) return(0)
  res <- tryCatch(
    stats::integrate(
      f, lower, upper,
      rel.tol = 1e-9, abs.tol = 0, stop.on.error = FALSE
    ),
    error = function(e) NULL
  )
  if (is.null(res) || !is.finite(res$value) || !is.finite(res$abs.error)) {
    return(NA_real_)
  }
  accurate <- identical(res$message, "OK") || res$abs.error <= 1e-7 ||
    res$abs.error <= 1e-6 * abs(res$value)
  if (accurate) res$value else NA_real_
}

#' Cumulative integrals of a non-negative function over a support.
#'
#' @return A list of functions, all vectorized over `x`:
#'   `lower(x)`, the integral from the lower end of the support to `x`;
#'   `upper(x)`, the integral from `x` to the upper end, accumulated from the
#'   top so that small tails keep their relative accuracy; and `total()`.
#'   Points whose integral does not converge give `NA`.
#' @noRd
cumulative_integral <- function(f, support = c(-Inf, Inf), hint = NULL) {
  force(hint)

  # A density may be infinite at an end of its support. That single point has
  # no mass, but quadrature nodes close to it round onto it.
  finite_at_ends <- function(x) {
    y <- f(x)
    y[is.infinite(y) & (x == support[1] | x == support[2])] <- 0
    y
  }

  # Built on first use: many callers never need the integral.
  ends <- NULL
  pieces <- NULL
  prepare <- function() {
    if (is.null(ends)) {
      ends <<- c(support[1], integration_knots(f, support, hint), support[2])
      pieces <<- rep(NaN, length(ends) - 1L)
    }
  }

  # `NaN` marks a piece not yet integrated; `NA` marks one that failed.
  piece <- function(i) {
    todo <- i[is.nan(pieces[i])]
    for (k in todo) {
      pieces[k] <<- integrate_piece(finite_at_ends, ends[k], ends[k + 1L])
    }
    pieces[i]
  }

  lower <- function(x) {
    prepare()
    out <- rep(NA_real_, length(x))
    ok <- !is.na(x)
    if (!any(ok)) return(out)
    at <- pmin(pmax(x[ok], support[1]), support[2])
    i <- findInterval(at, ends, rightmost.closed = TRUE)
    # Only whole pieces below `x` are needed, so a hazard that diverges at the
    # upper end is never integrated up to it.
    below <- c(0, cumsum(piece(seq_len(max(i) - 1L))))
    out[ok] <- below[i] + mapply(
      function(a, b) integrate_piece(finite_at_ends, a, b), ends[i], at
    )
    out
  }

  upper <- function(x) {
    prepare()
    out <- rep(NA_real_, length(x))
    ok <- !is.na(x)
    if (!any(ok)) return(out)
    at <- pmin(pmax(x[ok], support[1]), support[2])
    m <- length(pieces)
    i <- findInterval(at, ends, rightmost.closed = TRUE)
    above <- rep(0, m)
    if (min(i) < m) {
      k <- seq.int(min(i) + 1L, m)
      above[k - 1L] <- rev(cumsum(rev(piece(k))))
    }
    out[ok] <- above[i] + mapply(
      function(a, b) integrate_piece(finite_at_ends, a, b), at, ends[i + 1L]
    )
    out
  }

  total <- function() {
    prepare()
    sum(piece(seq_along(pieces)))
  }

  list(lower = lower, upper = upper, total = total)
}
