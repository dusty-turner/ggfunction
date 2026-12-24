# R/curve-extent.R
#
# How far a curve or band runs.
#
# The rule for every one-dimensional layer:
#
#   A curve or band is drawn to the edge of the panel, unless what it shows
#   ends before that.
#
# There are three ways for it to end:
#
#   1. The quantity is not defined further out. Probabilities end at 0 and 1
#      (quantile functions, PP and SP plots). A density or hazard that jumps at
#      the end of its support ends there. A curve that goes to infinity leaves
#      through the top or bottom of the panel.
#   2. The data say nothing further out. A Kaplan-Meier or Nelson-Aalen curve
#      ends at the last follow-up time. An empirical cumulative hazard ends at
#      the largest observation, where the estimate becomes infinite.
#   3. The user limited it to a part of the axis with `xlim`. When `xlim` covers
#      the whole axis there is nothing to tell the curve apart from any other,
#      and it runs through the margins as well. `geom_function_1d_1d()` is the
#      exception: it knows nothing about its function, and `xlim` is the only
#      way to say where that function is defined.
#
# A stat runs before the panel has its final range, so it computes a curve over
# `xlim` or the limits of the x scale. The panel is wider than that: by the
# expansion of the scale, by a zoom, or because another layer added to the
# range. The curve is therefore continued when it is drawn. The points that the
# stat computed are never changed, because they carry the user's mappings.

#' The range of the panel along one axis of the data, margins included.
#'
#' `panel_params$x.range` is not that range under `coord_flip()`, which swaps
#' the axes, or `coord_transform()`, which transforms them. ggplot2 uses
#' `backtransform_range()` for `geom_abline()` and `geom_hline()`, which have
#' to reach the panel edge too.
#'
#' @return An increasing vector of length two in panel coordinates (the
#'   coordinates in which stats return positions), or `NULL`.
#' @noRd
panel_extent <- function(panel_params, coord, axis = "x") {
  range <- coord$backtransform_range(panel_params)[[axis]]
  if (!is.numeric(range) || length(range) != 2L || any(!is.finite(range))) {
    return(NULL)
  }
  sort(range)
}

#' The scale of the panel for one axis of the data.
#' @noRd
panel_scale <- function(panel_params, coord, axis = "x") {
  if (inherits(coord, "CoordFlip")) axis <- c(x = "y", y = "x")[[axis]]
  panel_params[[axis]]
}

#' The limits of an axis: the range of the panel without its margins.
#' @noRd
axis_limits <- function(panel_params, coord, axis = "x") {
  scale <- panel_scale(panel_params, coord, axis)
  limits <- scale$limits
  zoom <- coord$limits[[axis]]
  if (!is.null(zoom)) {
    # One end of a zoom can be `NA`, which leaves that end as it was.
    zoom <- suppressWarnings(scale_forward(scale, zoom))
    limits <- ifelse(is.finite(zoom), zoom, limits)
  }
  range(limits)
}

#' Known values of a distribution function outside the declared support.
#'
#' The formula of a user, such as `function(x) 2 * x` for a density on (0, 1),
#' need not hold outside the support. The value there is known all the same:
#' a density is 0, a CDF is 0 below and 1 above, and so on.
#' @noRd
beyond_support <- function(f, support, below, above) {
  if (all(is.infinite(support))) return(f)
  force(f)
  out <- function(x) {
    value <- rep(NA_real_, length(x))
    value[!is.na(x) & x < support[1]] <- below
    value[!is.na(x) & x > support[2]] <- above
    inside <- is.na(x) | (x >= support[1] & x <= support[2])
    if (any(inside)) value[inside] <- f(x[inside])
    value
  }
  tag_distribution_route(
    out, attr(f, "ggfunction_route"),
    approximate = isTRUE(attr(f, "ggfunction_approximate"))
  )
}

#' Points that make a jump at the end of the support vertical.
#'
#' Evaluated at the end of the support and just outside of it, a density that
#' jumps there is drawn with a vertical edge, in a window that shows both sides.
#' Without these points the edge would slope over one step of the grid.
#' @noRd
support_edges <- function(support) {
  outside <- support + c(-1, 1) * 1e-9 * pmax(1, abs(support))
  edges <- c(outside[1], support, outside[2])
  edges[is.finite(edges)]
}

#' The support of a hazard given as a formula.
#'
#' A formula such as `function(t) 0.5` that is shown from time 0 on describes
#' lifetimes, whether or not the user said so with `support`. Nothing happens
#' before time 0, so it does not apply there.
#' @noRd
lifetime_support <- function(support, fun, x_eval) {
  support <- validate_support_1d(support)
  if (!is.null(fun) && min(x_eval) >= 0) support[1L] <- max(support[1L], 0)
  support
}

#' What does the user's y mapping make of values that the stat did not return?
#'
#' A mapping such as `aes(y = after_stat(density * 100))` is applied between the
#' stat and the geom. A geom that adds points has to apply it to them too. A
#' linear mapping can be recovered from the values before and after it.
#'
#' @param new Values, in data coordinates, to which to apply the mapping.
#' @param raw Values that the stat computed, in data coordinates.
#' @param y What became of them, in panel coordinates.
#' @return Mapped values in data coordinates, `NA` if the mapping is not linear.
#' @noRd
apply_y_mapping <- function(new, raw, y, y_scale) {
  drawn <- scale_inverse(y_scale, y)
  known <- is.finite(raw) & is.finite(drawn)
  raw <- raw[known]
  drawn <- drawn[known]
  slack <- 1e-6 * max(abs(drawn), 0)
  if (all(abs(raw - drawn) <= slack)) return(new)

  low <- which.min(raw)
  high <- which.max(raw)
  if (raw[low] < raw[high]) {
    slope <- (drawn[high] - drawn[low]) / (raw[high] - raw[low])
    intercept <- drawn[low] - slope * raw[low]
  } else {
    slope <- if (raw[low] == 0) NA_real_ else drawn[low] / raw[low]
    intercept <- 0
  }
  linear <- all(abs(intercept + slope * raw - drawn) <= slack)
  if (isTRUE(linear)) intercept + slope * new else rep(NA_real_, length(new))
}

#' Can these be values of the quantity that a layer draws?
#'
#' A formula can return numbers outside the range where it means anything. The
#' points added at the panel edge are ones that the user did not ask for, so
#' they are only drawn where the values make sense.
#'
#' @param value Values at successive points, starting next to the curve and
#'   going out from it.
#' @param from The value at the end of the curve.
#' @param before Do the points lie before the curve, along the data axis?
#' @noRd
plausible_values <- list(
  any = function(value, from, before) is.finite(value),
  # densities and hazards
  nonnegative = function(value, from, before) value >= 0,
  # CDFs
  increasing = function(value, from, before) {
    value >= 0 & value <= 1 + 1e-6 & plausible_steps(value, from, before)
  },
  # survival functions
  decreasing = function(value, from, before) {
    value >= 0 & value <= 1 + 1e-6 & plausible_steps(value, from, !before)
  },
  # cumulative hazards, which can be infinite
  cumulative = function(value, from, before) {
    value >= 0 & (value == Inf | plausible_steps(value, from, before))
  }
)

#' @noRd
plausible_steps <- function(value, from, down) {
  previous <- c(from, value)[seq_along(value)]
  if (down) value <= previous + 1e-6 else value >= previous - 1e-6
}

#' Has a curve reached a value that it keeps from there on?
#'
#' A CDF that is 0 somewhere is 0 everywhere before, whatever its formula says.
#' The same goes for one that is 1, for survival functions, and for a cumulative
#' hazard of 0.
#' @noRd
keeps_value <- function(plausible, from, before) {
  switch(plausible,
    increasing = if (before) from <= 0 else from >= 1,
    decreasing = if (before) from >= 1 else from <= 0,
    cumulative = before && from <= 0,
    FALSE
  )
}

#' Continue a curve to the edges of the panel.
#'
#' @param data Rows of a layer that evaluates a function on a grid, with the
#'   evaluation points in `x_eval` and the raw values in `value_col`.
#' @param fun The function. It is a promise: deriving it from another function
#'   can be slow, and is only done when there is something to add.
#' @param plausible One of the names of `plausible_values`.
#' @param xlim The interval that the user asked for, or `NULL`. If the axis goes
#'   on after it, the curve does not.
#' @param stop_at_jumps Does a jump end the curve? For a density or hazard it
#'   marks the end of the support.
#' @param at Data-space points to include, such as the ends of a shaded region.
#'   A function of the added points and the end of the curve, or a vector.
#' @return `data` with rows added on both sides, in the order of x.
#' @noRd
extend_curve <- function(data, panel_params, coord, fun, value_col,
                         plausible = "any", n = 101, xlim = NULL,
                         stop_at_jumps = FALSE, at = numeric(0)) {
  edges <- panel_extent(panel_params, coord)
  x_scale <- panel_scale(panel_params, coord)
  y_scale <- panel_scale(panel_params, coord, "y")
  if (is.null(edges) || is.null(x_scale) || nrow(data) == 0L) return(data)
  step <- diff(edges) / (n - 1)
  axis_ends <- axis_limits(panel_params, coord)

  groups <- lapply(split(data, data$group), function(rows) {
    rows <- rows[order(rows$x), , drop = FALSE]
    if (!isTRUE(all.equal(rows$x, scale_forward(x_scale, rows$x_eval)))) {
      return(rows) # moved by the user, so there is no telling what lies beyond
    }
    ends <- rows[c(1L, nrow(rows)), , drop = FALSE]
    added <- lapply(1:2, function(side) {
      stops_short <- abs(ends$x[side] - axis_ends[side]) > 1e-6 * step
      if (!is.null(xlim) && stops_short) return(NULL)
      extend_side(
        ends[side, , drop = FALSE], edges[side], outward = c(-1, 1)[side],
        rows, x_scale, y_scale, fun, value_col, plausible, step = step,
        stop_at_jumps = stop_at_jumps, at = at
      )
    })
    do.call(rbind, c(added[1], list(rows), added[2]))
  })
  out <- do.call(rbind, unname(groups))
  rownames(out) <- NULL
  out
}

#' The rows that continue a curve from its last row, `end`, to `edge`.
#' @noRd
extend_side <- function(end, edge, outward, rows, x_scale, y_scale, fun,
                        value_col, plausible, step, stop_at_jumps, at) {
  gap <- (edge - end$x) * outward
  from <- end[[value_col]]
  if (gap <= 1e-6 * step || !is.finite(from)) return(NULL)

  # The panel can extend past the domain of the scale, such as below 0 on a
  # square root axis. There are no data coordinates there.
  x <- seq(end$x, edge, length.out = ceiling(gap / step) + 1L)[-1L]
  x_eval <- scale_inverse(x_scale, x)
  returned <- suppressWarnings(scale_forward(x_scale, x_eval))
  x_eval <- x_eval[cumsum(!(abs(returned - x) <= 1e-6 * step) %in% TRUE) == 0L]
  if (length(x_eval) == 0L) return(NULL)
  before <- x_eval[1L] < end$x_eval

  value_at <- if (keeps_value(plausible, from, before)) {
    function(x) rep(from, length(x))
  } else {
    function(x) values_if_defined(fun, x)
  }

  if (stop_at_jumps) {
    jump <- last_before_jump(
      c(end$x_eval, x_eval), c(from, value_at(x_eval)), value_at
    )
    if (!is.null(jump)) {
      x_eval <- c(x_eval[abs(x_eval - end$x_eval) < abs(jump - end$x_eval)], jump)
      if (jump == end$x_eval) return(NULL)
    }
  }

  if (is.function(at)) at <- at(c(end$x_eval, x_eval), value_at)
  covered <- range(end$x_eval, x_eval)
  at <- at[!is.na(at) & at > covered[1L] & at < covered[2L]]
  x_eval <- unique(c(x_eval, at))
  x_eval <- x_eval[order(abs(x_eval - end$x_eval))]

  value <- value_at(x_eval)
  sensible <- plausible_values[[plausible]](value, from, before) %in% TRUE
  y <- scale_forward(
    y_scale, apply_y_mapping(value, rows[[value_col]], rows$y, y_scale)
  )
  keep <- cumsum(!sensible | is.na(y)) == 0L # up to the first gap
  if (!any(keep)) return(NULL)

  added <- end[rep(1L, sum(keep)), , drop = FALSE]
  added$x <- scale_forward(x_scale, x_eval[keep])
  added$x_eval <- x_eval[keep]
  added$y <- y[keep]
  added[[value_col]] <- value[keep]
  if ("p" %in% names(added)) added$p <- value[keep]
  added[order(added$x), , drop = FALSE]
}

#' Values of a function at points that the user did not ask for.
#'
#' Where the function warns or fails there is just no value, and the curve ends.
#' @noRd
values_if_defined <- function(fun, x) {
  value <- tryCatch(suppressWarnings(fun(x)), error = function(e) NULL)
  if (is.null(value) && length(x) > 1L) {
    return(vapply(x, values_if_defined, numeric(1), fun = fun))
  }
  if (!is.numeric(value)) value <- NA_real_
  rep_len(as.numeric(value), length(x))
}

#' The last point before the first jump of a function, or `NULL`.
#'
#' Each interval over which the function changes noticeably is halved seven
#' times, towards the side with the larger change. An interval is a step of the
#' grid, so what is left is a ten-thousandth of the width of the panel. If half
#' of the change happens in there, the function jumps, or is so steep that a
#' picture cannot tell the difference. Numerical derivatives spread a jump over
#' a short interval, so the result keeps some distance from it. At a pole the
#' result is the first point with an infinite value instead.
#'
#' @param x Points in order, going out from the end of the curve, `x[1]`.
#' @param value Values of `fun` at `x`.
#' @noRd
last_before_jump <- function(x, value, fun) {
  change <- abs(diff(value))
  notable <- which(change > 0.01 * max(abs(value[is.finite(value)]), 0))
  for (i in notable) {
    near <- x[i]
    far <- x[i + 1L]
    near_value <- value[i]
    far_value <- value[i + 1L]
    for (halving in seq_len(7L)) {
      middle <- (near + far) / 2
      middle_value <- fun(middle)
      if (is.na(middle_value)) break
      to_near <- abs(middle_value - near_value)
      to_far <- if (middle_value == far_value) 0 else abs(far_value - middle_value)
      if (to_near <= to_far) {
        near <- middle
        near_value <- middle_value
      } else {
        far <- middle
        far_value <- middle_value
      }
    }
    if (is.infinite(far_value)) return(far)
    if (abs(far_value - near_value) > change[i] / 2) {
      last <- near - 2 * (far - near)
      return(if ((last - x[1L]) * (far - near) > 0) last else x[1L])
    }
  }
  NULL
}

#' Rows that a line can be drawn through.
#'
#' A point at infinity is drawn at the top or bottom edge of the panel, so the
#' first one next to a finite value makes the curve leave the panel there. The
#' others would run along the edge, where there is no curve.
#'
#' @param round_off Raw values, in `value_col`, from which on an infinite value
#'   is a matter of round-off and not of the function.
#' @noRd
drop_undrawable <- function(data, value_col, round_off = Inf) {
  groups <- lapply(split(data, data$group), function(rows) {
    finite <- is.finite(rows$y)
    before_pole <- finite & rows[[value_col]] < round_off
    beside <- c(before_pole[-1L], FALSE) | c(FALSE, before_pole[-nrow(rows)])
    rows[finite | (is.infinite(rows$y) & beside), , drop = FALSE]
  })
  do.call(rbind, unname(groups))
}

#' Cut a curve or band that was computed beyond the panel at the panel edges.
#'
#' The points next to the panel are moved onto its edges, along the straight
#' lines that join them to the points inside.
#' @param edges Increasing vector of length two, from `panel_extent()`.
#' @param columns The columns that hold heights.
#' @noRd
cut_to_panel <- function(data, edges, columns) {
  data <- data[order(data$x, na.last = NA), , drop = FALSE]
  n <- nrow(data)
  moved <- data
  keep <- data$x >= edges[1L] & data$x <= edges[2L]

  move <- function(out, inn, edge) {
    if (data$x[inn] == edge) return(invisible())
    share <- (edge - data$x[inn]) / (data$x[out] - data$x[inn])
    moved$x[out] <<- edge
    for (column in columns) {
      from <- data[[column]][inn]
      value <- from + share * (data[[column]][out] - from)
      # An infinite point far out says nothing about the slope at the edge.
      moved[[column]][out] <<- if (is.finite(value)) value else from
    }
    keep[out] <<- TRUE
  }
  below <- sum(data$x < edges[1L])
  above <- n + 1L - sum(data$x > edges[2L])
  if (below >= 1L && below < n) move(below, below + 1L, edges[1L])
  if (above <= n && above > 1L) move(above, above - 1L, edges[2L])
  moved[keep, , drop = FALSE]
}

#' Where a step curve starts and stops, in the order of the data.
#'
#' Stats say where a curve ends with two kinds of columns:
#'
#' * `ends_here`: the data end at the last row, and so does the curve.
#' * `x_before` and `x_after`: the nearest atoms outside a display window. The
#'   curve is flat up to them and changes there, by an amount that the layer was
#'   not asked to show. It stops at the atom, unless `y_before` or `y_after`,
#'   the value that the curve ends up at, is too close to be told apart.
#'
#' Missing columns and values mean that the curve runs to the panel edge.
#'
#' @param y_start,y_stop Heights of the first and the last horizontal piece.
#' @param edges Panel edges, the one on the side of the first row first.
#' @param y_range Range of the panel along the y axis.
#' @noRd
step_curve_ends <- function(data, edges, y_start, y_stop, y_range) {
  value <- function(column, row) {
    if (column %in% names(data)) data[[column]][row] else NA
  }
  n <- nrow(data)
  nearer <- function(edge, x, from) {
    if (abs(x - from) < abs(edge - from)) x else edge
  }
  settled <- function(y, limit) {
    isTRUE(is.finite(limit) && abs(y - limit) <= 0.005 * diff(y_range))
  }

  x_before <- value("x_before", 1L)
  if (is.finite(x_before) && !settled(y_start, value("y_before", 1L))) {
    edges[1L] <- nearer(edges[1L], x_before, data$x[1L])
  }
  x_after <- value("x_after", n)
  if (is.finite(x_after) && !settled(y_stop, value("y_after", n))) {
    edges[2L] <- nearer(edges[2L], x_after, data$x[n])
  }
  if (isTRUE(value("ends_here", n))) edges[2L] <- data$x[n]
  edges
}

#' The atoms just outside a display window, in panel coordinates.
#'
#' `support` declares every atom. Without it the atoms are the integers.
#' `NA` means that there is no further atom.
#' @noRd
neighboring_atoms <- function(shown, atoms, support, x_scale) {
  if (length(shown) == 0L) return(list(before = numeric(0), after = numeric(0)))
  if (is.null(support)) {
    before <- min(shown) - 1
    after <- max(shown) + 1
  } else {
    before <- max(c(-Inf, atoms[atoms < min(shown)]))
    after <- min(c(Inf, atoms[atoms > max(shown)]))
  }
  panel <- function(atom) {
    if (is.infinite(atom)) return(NA_real_)
    position <- suppressWarnings(scale_forward(x_scale, atom))
    if (is.finite(position)) position else NA_real_
  }
  list(before = panel(before), after = panel(after))
}
