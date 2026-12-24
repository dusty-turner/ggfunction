# R/complex-contours.R
#
# Level curves of the parts of a complex function.
#
# Each part is contoured as a real function of the plane by the backends of
# function2d-contours.R. Complex functions need more care than most:
#
#   - The argument jumps from pi to -pi, so its level curves cannot be read off
#     Arg(f). The curve Arg(f) = theta is part of the zero set of
#     sin(Arg(f) - theta), which has no jump. The rest of that set is the curve
#     for theta + pi.
#   - The modulus runs from 0 to infinity near zeros and poles, so it is
#     contoured on a log scale.
#   - Branch cuts and poles make a function change sign without passing through
#     zero, where a contour algorithm draws a line that is not a level curve.
#
# The last point is settled after tracing: every vertex is moved along its cell
# edge to the exact place where the function crosses the level (`refine` in
# isobandf, complex_refine() on the plain grid). At a real crossing the function
# then has the level; at a jump it does not, and the vertex is dropped.

# A finer search than for real fields: rings around zeros and poles are small.
#' @noRd
complex_contour_settings <- function(method = NULL, n = NULL,
                                     contour_args = list(),
                                     call = rlang::caller_env()) {
  settings <- function2d_contour_settings(
    method, n, contour_args, n_default = 129L, depths = c(6L, 8L), call = call
  )
  if (settings$backend == "isobandf") {
    settings$controls$refine <- settings$controls$refine %||% 30L
  }
  settings
}

#' @noRd
complex_check_breaks <- function(breaks, part, call = rlang::caller_env()) {
  if (is.null(breaks)) return(invisible())
  if (!is.numeric(breaks) || !length(breaks) || any(!is.finite(breaks))) {
    cli::cli_abort("{.arg breaks} must be a vector of finite numbers.", call = call)
  }
  if (part == "mod" && any(breaks <= 0)) {
    cli::cli_abort(c(
      "{.arg breaks} must be positive for {.code part = \"mod\"}.",
      "i" = "The modulus is 0 only at zeros of the function, which are points, not curves."
    ), call = call)
  }
  invisible()
}

#' Wrap angles to (-pi, pi].
#' @noRd
wrap_angle <- function(x) {
  out <- pi - (pi - x) %% (2 * pi)
  # Multiples of pi that round to just above -pi.
  ifelse(out + pi < 1e-12, pi, out)
}

#' Levels for one part of a function, from values on a coarse mesh.
#'
#' Zeros and poles make the range useless, so the levels cover the middle of the
#' values.
#' @noRd
complex_default_breaks <- function(f, domain, part) {
  if (part == "arg") {
    k <- complex_phase_steps
    return(wrap_angle(2 * pi * (seq_len(k) - k / 2) / k))
  }
  middle <- function(lim, n = 64L) lim[1] + (seq_len(n) - 0.5) * diff(lim) / n
  mesh <- expand.grid(x = middle(domain$x), y = middle(domain$y))
  w <- f(complex(real = domain$inv_x(mesh$x), imaginary = domain$inv_y(mesh$y)))
  central <- function(v, p) {
    v <- v[is.finite(v)]
    if (length(v)) stats::quantile(v, c(p, 1 - p), names = FALSE)
  }
  if (part == "mod") {
    q <- central(log2(Mod(w)), 0.01)
    if (is.null(q)) return(numeric())
    step <- max(1, ceiling(diff(q) / 12))
    return(2^(step * seq(floor(q[1] / step), ceiling(q[2] / step))))
  }
  q <- central(c(Re(w), Im(w)), 0.05)
  if (is.null(q)) numeric() else pretty(q, 10)
}

#' Trace the level curves of one part of `f`.
#' @return A data frame with `level`, `x`, `y` and `group`.
#' @noRd
complex_contours <- function(f, domain, part, breaks, settings) {
  at <- function(x, y) {
    f(complex(real = domain$inv_x(x), imaginary = domain$inv_y(y)))
  }
  breaks <- unique(breaks %||% complex_default_breaks(f, domain, part))
  pieces <- if (!length(breaks)) {
    list()
  } else if (part == "arg") {
    complex_arg_contours(at, domain, breaks, settings)
  } else {
    complex_part_contours(at, domain, part, breaks, settings)
  }
  pieces <- pieces[vapply(pieces, function(p) length(p$x) > 1L, logical(1))]
  if (!length(pieces)) {
    return(data.frame(
      level = numeric(), x = numeric(), y = numeric(), group = character()
    ))
  }
  size <- vapply(pieces, function(p) length(p$x), integer(1))
  data.frame(
    level = rep(vapply(pieces, `[[`, numeric(1), "level"), size),
    x = unlist(lapply(pieces, `[[`, "x")),
    y = unlist(lapply(pieces, `[[`, "y")),
    group = rep(sprintf("%04d", seq_along(pieces)), size)
  )
}

#' @noRd
complex_part_contours <- function(at, domain, part, breaks, settings) {
  # `unit` is the size of a step between levels, to judge what is close.
  if (part == "mod") {
    field <- function(x, y) pmin(pmax(log2(Mod(at(x, y))), -1100), 1100)
    levels <- log2(breaks)
    unit <- 1
  } else {
    pick <- if (part == "re") Re else Im
    field <- function(x, y) pick(at(x, y))
    levels <- breaks
    unit <- if (length(breaks) > 1L) min(diff(sort(breaks))) else max(1, abs(breaks))
  }
  traced <- complex_trace(field, domain, levels, settings)
  pieces <- lapply(seq_along(traced), function(i) {
    path <- traced[[i]]
    if (!length(path$x)) return(NULL)
    off <- abs(field(path$x, path$y) - levels[i])
    on <- as.integer(!is.na(off) & off < 1e-3 * unit)
    complex_split(path, on, breaks[i])
  })
  unlist(pieces, recursive = FALSE)
}

#' @noRd
complex_arg_contours <- function(at, domain, breaks, settings) {
  breaks <- unique(wrap_angle(breaks))
  # One trace gives a level and its opposite.
  half <- (breaks + 1e-9) %% pi - 1e-9
  half <- half[!duplicated(round(half, 9))]
  pieces <- lapply(half, function(theta) {
    field <- function(x, y) {
      w <- at(x, y)
      out <- sin(Arg(w) - theta)
      # Curves for every level meet at a zero or a pole.
      out[complex_is_end(w)] <- 0
      out
    }
    path <- complex_trace(field, domain, 0, settings)[[1]]
    if (!length(path$x)) return(NULL)

    off <- wrap_angle(Arg(at(path$x, path$y)) - theta)
    code <- rep(0L, length(off))
    code[!is.na(off) & abs(off) < 1e-3] <- 1L
    code[!is.na(off) & abs(off) > pi - 1e-3] <- 2L

    # A vertex next to a sampled zero or pole belongs to every level.
    lost <- which(code == 0L)
    if (length(lost)) {
      node <- complex_nearest_node(path$x[lost], path$y[lost], domain, settings)
      meets <- node$close & complex_is_end(at(node$x, node$y))
      code[lost[meets]] <- NA_integer_
      path$x[lost[meets]] <- node$x[meets]
      path$y[lost[meets]] <- node$y[meets]
    }

    wanted <- vapply(wrap_angle(theta + c(0, pi)), function(level) {
      hit <- which(abs(wrap_angle(breaks - level)) < 1e-9)
      if (length(hit)) breaks[hit[1]] else NA_real_
    }, numeric(1))
    complex_split(path, code, wanted)
  })
  unlist(pieces, recursive = FALSE)
}

#' Is a value a zero or a pole? Neither has an argument.
#' @noRd
complex_is_end <- function(w) {
  mod <- Mod(w)
  !is.na(mod) & (mod == 0 | is.infinite(mod))
}

#' The sampled location nearest to each vertex, and whether they coincide.
#' @noRd
complex_nearest_node <- function(x, y, domain, settings) {
  cells <- if (settings$adaptive) {
    rep(2^settings$controls$max_depth, 2)
  } else {
    settings$n - 1
  }
  nearest <- function(v, lim, cells) {
    step <- diff(lim) / cells
    node <- lim[1] + step * round((v - lim[1]) / step)
    list(at = node, close = abs(v - node) < 1e-3 * step)
  }
  nx <- nearest(x, domain$x, cells[1])
  ny <- nearest(y, domain$y, cells[2])
  list(x = nx$at, y = ny$at, close = nx$close & ny$close)
}

#' Cut a traced path into the pieces that are level curves.
#'
#' `code` says what each vertex is: 0 not on a level curve, 1 on the first
#' level, 2 on the second, `NA` on both. `levels` holds the levels, `NA` for one
#' that was not asked for. A step from one level to the other passes through a
#' zero or a pole and is kept only when both are drawn.
#' @noRd
complex_split <- function(path, code, levels) {
  m <- length(code)
  if (m < 2L) return(NULL)
  a <- code[-m]
  b <- code[-1]
  step <- ifelse(is.na(a), b, a)
  crosses <- !is.na(a) & !is.na(b) & a != b
  step[crosses] <- if (anyNA(levels)) 0L else 1L
  step[path$id[-m] != path$id[-1] | a %in% 0L | b %in% 0L | is.na(step)] <- 0L
  drawn <- step > 0L
  drawn[drawn] <- !is.na(levels[step[drawn]])
  step[!drawn] <- 0L

  runs <- rle(ifelse(drawn, paste(path$id[-m], step), ""))
  last <- cumsum(runs$lengths)
  first <- last - runs$lengths + 1L
  lapply(which(runs$values != ""), function(i) {
    v <- first[i]:(last[i] + 1L)
    list(level = levels[step[first[i]]], x = path$x[v], y = path$y[v])
  })
}

#' Trace levels of a real field, with every vertex at an exact crossing.
#' @noRd
complex_trace <- function(field, domain, levels, settings) {
  state <- list(domain = domain, sampler = list(evaluate = field))
  traced <- function2d_trace(state, levels, settings, bands = FALSE)
  if (settings$backend == "isoband") {
    axes <- function2d_grid_axes(domain, settings$n)
    traced <- Map(function(path, level) {
      complex_refine(path, function(x, y) field(x, y) - level, axes)
    }, traced, levels)
  }
  unname(traced)
}

#' Move the vertices of a grid contour to where the field crosses zero, by
#' bisection along the grid edge that each one lies on.
#' @noRd
complex_refine <- function(path, field, axes, steps = 30L) {
  if (!length(path$x)) return(path)
  # The ends of the edge along one axis; equal when the vertex is on a grid line.
  ends <- function(v, at) {
    step <- at[2] - at[1]
    i <- (v - at[1]) / step
    on_line <- abs(i - round(i)) < 1e-9
    low <- ifelse(on_line, round(i), floor(i)) + 1
    high <- ifelse(on_line, low, low + 1)
    list(low = at[low], high = at[pmin(high, length(at))])
  }
  x <- ends(path$x, axes$x)
  y <- ends(path$y, axes$y)
  above <- field(x$low, y$low) >= 0
  for (i in seq_len(steps)) {
    mx <- (x$low + x$high) / 2
    my <- (y$low + y$high) / 2
    same <- (field(mx, my) >= 0) == above
    same[is.na(same)] <- FALSE
    x$low <- ifelse(same, mx, x$low)
    y$low <- ifelse(same, my, y$low)
    x$high <- ifelse(same, x$high, mx)
    y$high <- ifelse(same, y$high, my)
  }
  path$x <- (x$low + x$high) / 2
  path$y <- (y$low + y$high) / 2
  path
}
