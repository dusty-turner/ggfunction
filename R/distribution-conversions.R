#' Validate a one-dimensional computational support interval.
#' @noRd
validate_support_1d <- function(support = c(-Inf, Inf), arg = "support") {
  if (is.null(support)) support <- c(-Inf, Inf)
  if (!is.numeric(support) || length(support) != 2L ||
      any(is.na(support)) || support[1] >= support[2]) {
    cli::cli_abort("{.arg {arg}} must be a numeric vector of length 2 with increasing endpoints.")
  }
  support
}

#' Validate a named argument list used for distribution functions.
#' @noRd
validate_named_args <- function(args = list(), arg = "args") {
  args <- args %||% list()
  if (!is.list(args)) {
    cli::cli_abort("{.arg {arg}} must be a list.")
  }
  if (length(args) > 0L) {
    nm <- names(args)
    if (is.null(nm) || any(!nzchar(nm))) {
      cli::cli_abort("{.arg {arg}} must be a named list.")
    }
  }
  args
}

#' Attach route metadata to a derived distribution function.
#' @noRd
tag_distribution_route <- function(f, route, approximate = FALSE) {
  attr(f, "ggfunction_route") <- route
  attr(f, "ggfunction_approximate") <- isTRUE(approximate)
  f
}

#' Wrap a user function with a named argument list.
#'
#' A function that returns one number for many points, such as the constant
#' hazard `function(x) 1`, is evaluated point by point. `integrate()` rejects
#' such a function, and repeating the number would be wrong for a function that
#' is not constant but was written for one point at a time.
#' @noRd
distribution_fun <- function(fun, args = list(), arg = "fun") {
  if (!is.function(fun)) {
    cli::cli_abort("{.arg {arg}} must be a function.")
  }
  args <- validate_named_args(args)
  force(fun)
  force(args)
  evaluate <- function(x) do.call(fun, c(list(x), args))
  function(x) {
    value <- evaluate(x)
    if (is.numeric(value) && length(value) == 1L && length(x) != 1L) {
      value <- vapply(x, function(xi) as.numeric(evaluate(xi)), numeric(1))
    }
    value
  }
}

#' Validate mutually exclusive distribution source arguments.
#' @noRd
validate_distribution_sources <- function(sources, allowed_bundles = list(),
                                          what = "distribution") {
  provided <- names(sources)[!vapply(sources, is.null, logical(1))]

  if (length(provided) == 0L) {
    cli::cli_abort("One of {.arg {names(sources)}} must be provided.")
  }

  if (length(provided) == 1L) {
    return(provided)
  }

  for (bundle in allowed_bundles) {
    if (setequal(provided, bundle)) {
      return(provided)
    }
  }

  cli::cli_abort(c(
    "Conflicting {what} sources: {.arg {provided}}.",
    "i" = "Supply exactly one source, except for documented source bundles such as {.arg pdf_fun} + {.arg cdf_fun} for hazards."
  ))
}

#' Resolve the lower endpoint for hazard integrations.
#' @noRd
resolve_hf_lower <- function(hf_lower = -Inf, support = c(-Inf, Inf)) {
  support <- validate_support_1d(support)
  if (!is.numeric(hf_lower) || length(hf_lower) != 1L ||
      is.na(hf_lower) || identical(hf_lower, Inf)) {
    cli::cli_abort("{.arg hf_lower} must be a single finite number or {.code -Inf}.")
  }
  if (identical(hf_lower, -Inf) && is.finite(support[1])) {
    support[1]
  } else {
    hf_lower
  }
}

#' Warn once per derived function when an integral does not converge.
#' @noRd
integration_failure_warner <- function(what, hint) {
  warned <- FALSE
  function(values, x) {
    if (!warned && any(is.na(values) & !is.na(x))) {
      warned <<- TRUE
      cli::cli_warn(c(
        paste0("Numerical integration failed while deriving ", what, "."),
        "i" = hint
      ))
    }
    values
  }
}

#' Convert a PDF function to a CDF function by numerical integration.
#'
#' At and above the upper end of the support the value is the total integral,
#' so a density that does not integrate to one shows up in the CDF checks. A
#' total within round-off of one is returned as exactly one.
#' @noRd
pdf_to_cdf <- function(pdf_fun, lower = -Inf, support = NULL, hint = NULL) {
  support <- validate_support_1d(support %||% c(lower, Inf))
  integral <- cumulative_integral(pdf_fun, support, hint)
  check <- integration_failure_warner(
    "a CDF from a PDF",
    "Check the supplied density and {.arg support}; returning {.code NA} at failed points."
  )

  out <- function(x) {
    values <- rep(NA_real_, length(x))
    values[!is.na(x) & x <= support[1]] <- 0
    top <- !is.na(x) & x >= support[2]
    if (any(top)) {
      total <- integral$total()
      values[top] <- if (isTRUE(abs(total - 1) < 1e-6)) 1 else total
    }
    inside <- !is.na(x) & x > support[1] & x < support[2]
    values[inside] <- integral$lower(x[inside])
    values <- check(values, x)
    # Summed pieces can pass one by round-off, never by more.
    ifelse(values > 1 & values < 1 + 1e-6, 1, values)
  }

  tag_distribution_route(out, "pdf->cdf", approximate = TRUE)
}

#' Step length for numerical differentiation.
#'
#' The step is a fixed fraction of the scale on which the function varies.
#' `hint` (the display grid) measures that scale: a window that shows a
#' distribution is a few standard deviations wide. Without it the scale is
#' the distance from zero, which is wrong for distributions that are narrow
#' relative to their location.
#' @noRd
difference_step <- function(x, h = 1e-5, hint = NULL) {
  hint <- hint[is.finite(hint)]
  width <- if (length(hint) > 1L) diff(range(hint)) else 0
  if (width > 0) {
    # Never below what the spacing of doubles around `x` can resolve.
    max(h * width, abs(x) * .Machine$double.eps^(2 / 3))
  } else {
    h * max(1, abs(x))
  }
}

#' Two evaluation points around `x`: central inside the support, one-sided at
#' a finite endpoint. `NULL` when there is no room for a difference.
#' @noRd
difference_bracket <- function(x, support, step) {
  lo <- x - step
  hi <- x + step
  if (lo < support[1]) {
    lo <- x
    hi <- min(support[2], x + step)
  } else if (hi > support[2]) {
    lo <- max(support[1], x - step)
    hi <- x
  }
  if (!is.finite(lo) || !is.finite(hi) || hi <= lo) return(NULL)
  c(lo, hi)
}

#' Values of `f` at both ends of a difference bracket around `x`.
#'
#' At the end of a support that was not declared, `f` is flat on one side of
#' `x`. A central difference would average that side in and return half of the
#' density, so the bracket is cut to the other side.
#' @return `list(at = <two points>, value = <f at these points>)`
#' @noRd
difference_values <- function(at, x, f) {
  value <- c(f(at[1]), f(at[2]))
  if (x > at[1] && x < at[2] && isTRUE(abs(diff(value)) > 1e-9)) {
    middle <- f(x)
    if (isTRUE(middle == value[1])) {
      return(list(at = c(x, at[2]), value = value))
    }
    if (isTRUE(middle == value[2])) {
      return(list(at = c(at[1], x), value = value))
    }
  }
  list(at = at, value = value)
}

#' Convert a CDF function to a PDF function by finite differences.
#' @noRd
cdf_to_pdf <- function(cdf_fun, h = 1e-5, support = c(-Inf, Inf),
                       negative_tol = 1e-8, hint = NULL) {
  support <- validate_support_1d(support)

  out <- function(x) {
    vapply(x, function(xi) {
      if (is.na(xi) || !is.finite(xi)) return(NA_real_)
      if (xi < support[1] || xi > support[2]) return(0)

      at <- difference_bracket(xi, support, difference_step(xi, h, hint))
      if (is.null(at)) return(NA_real_)
      d <- difference_values(at, xi, cdf_fun)
      val <- diff(d$value) / diff(d$at)
      if (is.finite(val) && val < 0 && abs(val) <= negative_tol) val <- 0
      val
    }, numeric(1))
  }

  tag_distribution_route(out, "cdf->pdf", approximate = TRUE)
}

#' Convert a CDF function to a quantile function by root-finding.
#' @noRd
cdf_to_qf <- function(cdf_fun, support = c(-Inf, Inf),
                      search_lower = NULL, search_upper = NULL,
                      max_expand = 60) {
  if (!is.null(search_lower) || !is.null(search_upper)) {
    support <- c(search_lower %||% support[1], search_upper %||% support[2])
  }
  support <- validate_support_1d(support)

  bracket_one <- function(p) {
    lo <- support[1]
    hi <- support[2]

    if (!is.finite(lo)) lo <- search_lower %||% -1
    if (!is.finite(hi)) hi <- search_upper %||% 1
    if (lo >= hi) {
      lo <- -1
      hi <- 1
    }

    for (i in seq_len(max_expand)) {
      f_lo <- suppressWarnings(cdf_fun(lo))
      if (is.finite(f_lo) && f_lo <= p) break
      if (is.finite(support[1])) return(NULL)
      lo <- if (lo < 0) lo * 2 else -max(1, abs(lo) * 2)
    }

    for (i in seq_len(max_expand)) {
      f_hi <- suppressWarnings(cdf_fun(hi))
      if (is.finite(f_hi) && f_hi >= p) break
      if (is.finite(support[2])) return(NULL)
      hi <- if (hi > 0) hi * 2 else max(1, abs(hi) * 2)
    }

    f_lo <- suppressWarnings(cdf_fun(lo))
    f_hi <- suppressWarnings(cdf_fun(hi))
    if (!is.finite(f_lo) || !is.finite(f_hi) || f_lo > p || f_hi < p) {
      return(NULL)
    }
    c(lo, hi)
  }

  out <- function(p) {
    vapply(p, function(pi) {
      if (is.na(pi)) return(NA_real_)
      if (pi < 0 || pi > 1) {
        cli::cli_abort("{.arg p} values must be between 0 and 1.")
      }
      if (pi == 0) return(support[1])
      if (pi == 1) return(support[2])

      br <- bracket_one(pi)
      if (is.null(br)) {
        cli::cli_abort(c(
          "Could not bracket quantile probability {.val {pi}}.",
          "i" = "Provide finite {.arg support} bounds for this distribution."
        ))
      }

      res <- try(
        stats::uniroot(
          function(xx) cdf_fun(xx) - pi,
          lower = br[1],
          upper = br[2],
          # Relative to the bracket, so narrow distributions stay accurate.
          tol = 1e-12 * max(abs(br))
        ),
        silent = TRUE
      )
      if (inherits(res, "try-error")) {
        cli::cli_abort("Root-finding failed while deriving a quantile function from a CDF.")
      }
      res$root
    }, numeric(1))
  }

  tag_distribution_route(out, "cdf->qf", approximate = TRUE)
}

#' Convert a survival function to a CDF function.
#' @noRd
survival_to_cdf <- function(survival_fun) {
  out <- function(x) 1 - survival_fun(x)
  tag_distribution_route(out, "survival->cdf", approximate = FALSE)
}

#' Convert a CDF function to a survival function.
#' @noRd
cdf_to_survival <- function(cdf_fun) {
  out <- function(x) pmax(0, 1 - cdf_fun(x))
  tag_distribution_route(out, "cdf->survival", approximate = FALSE)
}

#' Convert a quantile function to a CDF function by monotone interpolation.
#' @noRd
qf_to_cdf <- function(qf_fun, n = 10000, support = c(-Inf, Inf)) {
  support <- validate_support_1d(support)
  k <- seq_len(n)
  p_grid <- sort((1 - cos((2 * k - 1) * pi / (2 * n))) / 2)
  x_grid <- qf_fun(p_grid)

  ok <- is.finite(x_grid)
  x_grid <- x_grid[ok]
  p_grid <- p_grid[ok]

  # Decreases beyond round-off mean this is not a quantile function (an
  # upper-tail quantile, for example), and no CDF inverts it.
  slack <- 1e-8 * diff(range(x_grid))
  if (length(x_grid) < 2L || any(diff(x_grid) < -slack) ||
      x_grid[1] == x_grid[length(x_grid)]) {
    cli::cli_abort("The supplied quantile function does not increase with the probability, so it cannot be inverted to a CDF.")
  }
  x_grid <- cummax(x_grid)

  # A repeated quantile is an atom. F is right-continuous, so F at an atom is
  # the largest probability that maps to it.
  keep <- !duplicated(x_grid, fromLast = TRUE)
  x_grid <- x_grid[keep]
  p_grid <- p_grid[keep]

  interpolator <- stats::approxfun(x_grid, p_grid, rule = 2, ties = "ordered")
  out <- function(x) {
    vals <- interpolator(x)
    if (is.finite(support[1])) vals[x <= support[1]] <- 0
    if (is.finite(support[2])) vals[x >= support[2]] <- 1
    pmin(1, pmax(0, vals))
  }

  tag_distribution_route(out, "qf->cdf", approximate = TRUE)
}

#' Convert a hazard function to a cumulative hazard function.
#'
#' The effective hazard origin is `max(support[1], hf_lower)` (via
#' `resolve_hf_lower()`). Exact endpoint values are returned without
#' attempting numerical integration: `H(x) = 0` at/below the
#' origin and `H(x) = Inf` at/above the upper support endpoint, where the
#' cumulative hazard of a distribution reaching the end of its support
#' necessarily diverges.
#' @noRd
hf_to_chf <- function(hf_fun, lower = -Inf, support = NULL, hint = NULL) {
  support <- validate_support_1d(support %||% c(lower, Inf))
  origin <- resolve_hf_lower(lower, support)
  if (origin >= support[2]) {
    cli::cli_abort("The hazard origin ({.arg hf_lower}) must lie below the upper support endpoint.")
  }
  integral <- cumulative_integral(hf_fun, c(origin, support[2]), hint)
  check <- integration_failure_warner(
    "a cumulative hazard",
    "Provide finite {.arg hf_lower} or {.arg support} when the hazard origin is ambiguous."
  )

  out <- function(x) {
    values <- rep(NA_real_, length(x))
    values[!is.na(x) & x <= origin] <- 0
    values[!is.na(x) & x >= support[2]] <- Inf
    inside <- !is.na(x) & x > origin & x < support[2]
    values[inside] <- integral$lower(x[inside])
    check(values, x)
  }

  tag_distribution_route(out, "hf->chf", approximate = TRUE)
}

#' Convert a hazard function to a CDF function via `F(x) = -expm1(-H(x))`,
#' which is exact for small cumulative hazards and returns exactly 1 when
#' `H` is infinite.
#' @noRd
hf_to_cdf <- function(hf_fun, lower = -Inf, support = NULL, hint = NULL) {
  chf_fun <- hf_to_chf(hf_fun, lower = lower, support = support, hint = hint)
  out <- function(x) -expm1(-chf_fun(x))
  tag_distribution_route(out, "hf->cdf", approximate = TRUE)
}

#' Convert a hazard function to a PDF function. Where the cumulative hazard
#' is infinite (at/beyond the upper support endpoint) the density is exactly
#' zero, not `NA`.
#' @noRd
hf_to_pdf <- function(hf_fun, lower = -Inf, support = NULL, hint = NULL) {
  support <- validate_support_1d(support %||% c(lower, Inf))
  origin <- resolve_hf_lower(lower, support)
  chf_fun <- hf_to_chf(hf_fun, lower = origin, support = support, hint = hint)

  out <- function(x) {
    vapply(x, function(xi) {
      if (is.na(xi)) return(NA_real_)
      if (xi < origin) return(0)
      if (xi > support[2]) return(0)
      H_x <- chf_fun(xi)
      if (identical(H_x, Inf)) return(0)
      if (!is.finite(H_x)) return(NA_real_)
      hf_fun(xi) * exp(-H_x)
    }, numeric(1))
  }

  tag_distribution_route(out, "hf->pdf", approximate = TRUE)
}

#' Convert a PDF to a survival function by upper-tail integration,
#' `S(x) = integral of the density from x to the upper support endpoint`.
#' Numerically stable deep in the upper tail, where `1 - F(x)` suffers
#' catastrophic cancellation.
#' @noRd
pdf_to_survival <- function(pdf_fun, support = c(-Inf, Inf), hint = NULL) {
  support <- validate_support_1d(support)
  integral <- cumulative_integral(pdf_fun, support, hint)
  check <- integration_failure_warner(
    "a survival function from a PDF",
    "Check the supplied density and {.arg support}; returning {.code NA} at failed points."
  )

  out <- function(x) {
    values <- rep(NA_real_, length(x))
    bottom <- !is.na(x) & x <= support[1]
    if (any(bottom)) {
      total <- integral$total()
      values[bottom] <- if (isTRUE(abs(total - 1) < 1e-6)) 1 else total
    }
    values[!is.na(x) & x >= support[2]] <- 0
    inside <- !is.na(x) & x > support[1] & x < support[2]
    values[inside] <- integral$upper(x[inside])
    values <- check(values, x)
    ifelse(values > 1 & values < 1 + 1e-6, 1, values)
  }

  tag_distribution_route(out, "pdf->survival", approximate = TRUE)
}

#' Convert a survival function to a hazard via the logarithmic derivative
#' `h(x) = -d/dx log S(x)`, which stays exact deep in the tail where the
#' `f/S` ratio of reconstructed quantities collapses. Central
#' differences, one-sided at finite support boundaries.
#' @noRd
survival_to_hf <- function(survival_fun, support = c(-Inf, Inf), h = 1e-5,
                           negative_tol = 1e-8, hint = NULL) {
  support <- validate_support_1d(support)

  out <- function(x) {
    vapply(x, function(xi) {
      if (is.na(xi) || !is.finite(xi)) return(NA_real_)
      if (xi < support[1]) return(0)
      if (xi > support[2]) return(NaN)

      at <- difference_bracket(xi, support, difference_step(xi, h, hint))
      if (is.null(at)) return(NaN)
      d <- difference_values(at, xi, survival_fun)
      if (any(!is.finite(d$value) | d$value <= 0)) return(NaN)
      val <- -diff(log(d$value)) / diff(d$at)
      if (is.finite(val) && val < 0 && abs(val) <= negative_tol) val <- 0
      val
    }, numeric(1))
  }

  tag_distribution_route(out, "survival->hf", approximate = TRUE)
}

#' Convert a survival function to a cumulative hazard.
#' @noRd
survival_to_chf <- function(survival_fun) {
  warned <- FALSE
  out <- function(x) {
    s <- survival_fun(x)
    bad <- is.finite(s) & s > 1
    if (any(bad, na.rm = TRUE) && !warned) {
      warned <<- TRUE
      cli::cli_warn("Survival values greater than 1 were produced while deriving cumulative hazard.")
    }
    -log(pmax(s, 0)) # round-off can put a small survival value below zero
  }
  tag_distribution_route(out, "survival->chf", approximate = FALSE)
}

#' Convert a CDF function to a cumulative hazard.
#' @noRd
cdf_to_chf <- function(cdf_fun) {
  out <- function(x) {
    p <- cdf_fun(x)
    ifelse(p >= 1, Inf, -log1p(-p))
  }
  tag_distribution_route(out, "cdf->chf", approximate = FALSE)
}

#' Convert a cumulative hazard function to survival.
#' @noRd
chf_to_survival <- function(chf_fun) {
  out <- function(x) exp(-chf_fun(x))
  tag_distribution_route(
    out, "chf->survival",
    approximate = isTRUE(attr(chf_fun, "ggfunction_approximate"))
  )
}

#' Convert any supported source to a PDF.
#' @noRd
as_pdf_1d <- function(fun = NULL, cdf_fun = NULL, survival_fun = NULL,
                      qf_fun = NULL, hf_fun = NULL, args = list(),
                      support = c(-Inf, Inf), hf_lower = -Inf, hint = NULL) {
  support <- validate_support_1d(support)
  args <- validate_named_args(args)
  validate_distribution_sources(
    list(fun = fun, cdf_fun = cdf_fun, survival_fun = survival_fun,
         qf_fun = qf_fun, hf_fun = hf_fun),
    what = "PDF"
  )

  if (!is.null(fun)) {
    f <- tag_distribution_route(distribution_fun(fun, args), "pdf", FALSE)
    return(beyond_support(f, support, below = 0, above = 0))
  }
  if (!is.null(cdf_fun)) {
    return(cdf_to_pdf(
      distribution_fun(cdf_fun, args, "cdf_fun"), support = support, hint = hint
    ))
  }
  if (!is.null(survival_fun)) {
    cdf <- survival_to_cdf(distribution_fun(survival_fun, args, "survival_fun"))
    return(cdf_to_pdf(cdf, support = support, hint = hint))
  }
  if (!is.null(qf_fun)) {
    cdf <- qf_to_cdf(distribution_fun(qf_fun, args, "qf_fun"), support = support)
    return(cdf_to_pdf(cdf, support = support, hint = hint))
  }

  hf <- distribution_fun(hf_fun, args, "hf_fun")
  hf_to_pdf(hf, lower = hf_lower, support = support, hint = hint)
}

#' Convert any supported source to a CDF.
#' @noRd
as_cdf_1d <- function(fun = NULL, pdf_fun = NULL, survival_fun = NULL,
                      qf_fun = NULL, hf_fun = NULL, args = list(),
                      support = c(-Inf, Inf), hf_lower = -Inf, hint = NULL) {
  support <- validate_support_1d(support)
  args <- validate_named_args(args)
  validate_distribution_sources(
    list(fun = fun, pdf_fun = pdf_fun, survival_fun = survival_fun,
         qf_fun = qf_fun, hf_fun = hf_fun),
    what = "CDF"
  )

  if (!is.null(fun)) {
    f <- tag_distribution_route(distribution_fun(fun, args), "cdf", FALSE)
    return(beyond_support(f, support, below = 0, above = 1))
  }
  if (!is.null(pdf_fun)) {
    return(pdf_to_cdf(
      distribution_fun(pdf_fun, args, "pdf_fun"), support = support, hint = hint
    ))
  }
  if (!is.null(survival_fun)) {
    f <- survival_to_cdf(distribution_fun(survival_fun, args, "survival_fun"))
    return(beyond_support(f, support, below = 0, above = 1))
  }
  if (!is.null(qf_fun)) {
    return(qf_to_cdf(distribution_fun(qf_fun, args, "qf_fun"), support = support))
  }

  hf <- distribution_fun(hf_fun, args, "hf_fun")
  hf_to_cdf(hf, lower = hf_lower, support = support, hint = hint)
}

#' Convert any supported source to a quantile function.
#' @noRd
as_qf_1d <- function(fun = NULL, cdf_fun = NULL, pdf_fun = NULL,
                     survival_fun = NULL, hf_fun = NULL, args = list(),
                     support = c(-Inf, Inf), hf_lower = -Inf, hint = NULL) {
  support <- validate_support_1d(support)
  args <- validate_named_args(args)
  validate_distribution_sources(
    list(fun = fun, cdf_fun = cdf_fun, pdf_fun = pdf_fun,
         survival_fun = survival_fun, hf_fun = hf_fun),
    what = "quantile"
  )

  if (!is.null(fun)) {
    return(tag_distribution_route(distribution_fun(fun, args), "qf", FALSE))
  }
  cdf <- as_cdf_1d(
    fun = cdf_fun, pdf_fun = pdf_fun, survival_fun = survival_fun,
    qf_fun = NULL, hf_fun = hf_fun, args = args, support = support,
    hf_lower = hf_lower, hint = hint
  )
  cdf_to_qf(cdf, support = support)
}

#' Convert any supported source to a survival function.
#' @noRd
as_survival_1d <- function(fun = NULL, cdf_fun = NULL, pdf_fun = NULL,
                           qf_fun = NULL, hf_fun = NULL, args = list(),
                           support = c(-Inf, Inf), hf_lower = -Inf,
                           hint = NULL) {
  support <- validate_support_1d(support)
  args <- validate_named_args(args)
  validate_distribution_sources(
    list(fun = fun, cdf_fun = cdf_fun, pdf_fun = pdf_fun,
         qf_fun = qf_fun, hf_fun = hf_fun),
    what = "survival"
  )

  if (!is.null(fun)) {
    f <- tag_distribution_route(distribution_fun(fun, args), "survival", FALSE)
    return(beyond_support(f, support, below = 1, above = 0))
  }
  # Densities and hazards give the survival function directly. Going through
  # 1 - F would lose the upper tail to cancellation.
  if (!is.null(pdf_fun)) {
    return(pdf_to_survival(
      distribution_fun(pdf_fun, args, "pdf_fun"), support = support, hint = hint
    ))
  }
  if (!is.null(hf_fun)) {
    return(chf_to_survival(hf_to_chf(
      distribution_fun(hf_fun, args, "hf_fun"),
      lower = hf_lower, support = support, hint = hint
    )))
  }
  cdf <- as_cdf_1d(
    fun = cdf_fun, qf_fun = qf_fun, args = args, support = support
  )
  cdf_to_survival(cdf)
}

#' Convert any supported source to a hazard function.
#' @noRd
as_hf_1d <- function(fun = NULL, pdf_fun = NULL, cdf_fun = NULL,
                     survival_fun = NULL, qf_fun = NULL, args = list(),
                     pdf_args = NULL, cdf_args = NULL,
                     support = c(-Inf, Inf), hf_lower = -Inf, hint = NULL) {
  support <- validate_support_1d(support)
  args <- validate_named_args(args)
  pdf_args <- validate_named_args(pdf_args %||% list(), "pdf_args")
  cdf_args <- validate_named_args(cdf_args %||% list(), "cdf_args")

  validate_distribution_sources(
    list(fun = fun, pdf_fun = pdf_fun, cdf_fun = cdf_fun,
         survival_fun = survival_fun, qf_fun = qf_fun),
    allowed_bundles = list(c("pdf_fun", "cdf_fun")),
    what = "hazard"
  )

  if (!is.null(fun)) {
    h <- tag_distribution_route(distribution_fun(fun, args), "hf", FALSE)
    return(beyond_support(h, support, below = 0, above = NaN))
  }

  if (!is.null(survival_fun)) {
    # Logarithmic derivative: h(x) = -d/dx log S(x). Exact deep in the tail,
    # where reconstructing f and S separately cancels to zero.
    S <- distribution_fun(survival_fun, args, "survival_fun")
    return(survival_to_hf(S, support = support, hint = hint))
  }

  if (!is.null(pdf_fun) && !is.null(cdf_fun)) {
    f <- distribution_fun(pdf_fun, utils::modifyList(args, pdf_args), "pdf_fun")
    F <- distribution_fun(cdf_fun, utils::modifyList(args, cdf_args), "cdf_fun")
    # Use 1 - F while it is well-conditioned; fall back to stable upper-tail
    # integration of the density once cancellation sets in.
    S_tail <- pdf_to_survival(f, support = support, hint = hint)
    out <- function(x) {
      vapply(x, function(xi) {
        if (is.na(xi)) return(NA_real_)
        s <- 1 - F(xi)
        if (is.na(s)) return(NA_real_)
        if (s > 1e-10) return(f(xi) / s)
        s_stable <- S_tail(xi)
        if (!is.finite(s_stable) || s_stable <= 0) return(NaN)
        f(xi) / s_stable
      }, numeric(1))
    }
    out <- tag_distribution_route(out, "pdf,cdf->hf", TRUE)
    return(beyond_support(out, support, below = 0, above = NaN))
  }

  if (!is.null(pdf_fun)) {
    f <- distribution_fun(pdf_fun, utils::modifyList(args, pdf_args), "pdf_fun")
    S_tail <- pdf_to_survival(f, support = support, hint = hint)
    out <- function(x) {
      vapply(x, function(xi) {
        if (is.na(xi)) return(NA_real_)
        s <- S_tail(xi)
        if (is.na(s)) return(NA_real_)
        if (s <= 0) return(NaN)
        f(xi) / s
      }, numeric(1))
    }
    out <- tag_distribution_route(out, "pdf->hf", TRUE)
    return(beyond_support(out, support, below = 0, above = NaN))
  }

  if (!is.null(cdf_fun)) {
    # CDF-only route: the tail is unrecoverable once F(x) rounds to 1 in
    # double precision. Warn about the saturation rather than silently
    # returning zero.
    F <- distribution_fun(cdf_fun, utils::modifyList(args, cdf_args), "cdf_fun")
    f <- cdf_to_pdf(F, support = support, hint = hint)
    warned <- FALSE
    out <- function(x) {
      vapply(x, function(xi) {
        if (is.na(xi)) return(NA_real_)
        s <- 1 - F(xi)
        if (is.na(s)) return(NA_real_)
        if (s <= 0) {
          if (!warned) {
            warned <<- TRUE
            cli::cli_warn(c(
              "The CDF has rounded to 1, so the upper tail of the hazard is unrecoverable from a CDF alone (saturated survival).",
              "i" = "Supply {.arg pdf_fun} or {.arg survival_fun} for tail-stable hazards."
            ))
          }
          return(NA_real_)
        }
        f(xi) / s
      }, numeric(1))
    }
    out <- tag_distribution_route(out, "cdf->hf", TRUE)
    return(beyond_support(out, support, below = 0, above = NaN))
  }

  F <- qf_to_cdf(distribution_fun(qf_fun, args, "qf_fun"), support = support)
  f <- cdf_to_pdf(F, support = support, hint = hint)
  out <- function(x) {
    vapply(x, function(xi) {
      if (is.na(xi)) return(NA_real_)
      s <- 1 - F(xi)
      if (is.na(s) || s <= 0) return(NaN)
      f(xi) / s
    }, numeric(1))
  }
  tag_distribution_route(out, "qf->hf", TRUE)
}

#' Convert any supported source to a cumulative hazard function.
#' @noRd
as_chf_1d <- function(fun = NULL, hf_fun = NULL, cdf_fun = NULL,
                      pdf_fun = NULL, survival_fun = NULL, qf_fun = NULL,
                      args = list(), support = c(-Inf, Inf),
                      hf_lower = -Inf, hint = NULL) {
  support <- validate_support_1d(support)
  args <- validate_named_args(args)
  validate_distribution_sources(
    list(fun = fun, hf_fun = hf_fun, cdf_fun = cdf_fun, pdf_fun = pdf_fun,
         survival_fun = survival_fun, qf_fun = qf_fun),
    what = "cumulative hazard"
  )

  if (!is.null(fun)) {
    H <- tag_distribution_route(distribution_fun(fun, args), "chf", FALSE)
    return(beyond_support(H, support, below = 0, above = Inf))
  }
  if (!is.null(hf_fun)) {
    hf <- distribution_fun(hf_fun, args, "hf_fun")
    return(hf_to_chf(hf, lower = hf_lower, support = support, hint = hint))
  }
  if (!is.null(survival_fun)) {
    H <- survival_to_chf(distribution_fun(survival_fun, args, "survival_fun"))
    return(beyond_support(H, support, below = 0, above = Inf))
  }

  if (!is.null(pdf_fun)) {
    return(survival_to_chf(pdf_to_survival(
      distribution_fun(pdf_fun, args, "pdf_fun"), support = support, hint = hint
    )))
  }

  cdf <- as_cdf_1d(
    fun = cdf_fun, qf_fun = qf_fun, args = args, support = support
  )
  cdf_to_chf(cdf)
}
