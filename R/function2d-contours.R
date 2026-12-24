# R/function2d-contours.R
#
# Function contours for geom_function_2d_1d().
#
# isobandf traces every method but the plain grid. It is a suggested package:
# without it, the default method falls back to the grid with a message, and a
# request that only isobandf can meet is an error. The plain grid is traced by
# isoband, which ggplot2 already needs, whether or not isobandf is installed, so
# `method = "grid"` gives the same contours everywhere. (isobandf's own grid
# method makes the same isoband call.)
#
# Pipeline (one call per layer, from the contour stats' compute_layer()):
#   1. resolve an increasing panel-space domain for every (PANEL, group) key;
#   2. wrap `fun` in a callback that samples in panel coordinates, evaluates
#      at the inverse-transformed data-space location and caches every value
#      by its exact panel location within the key;
#   3. choose one break vector for the whole layer, sampling each key's
#      initial mesh first when the breaks are not numeric;
#   4. trace every key with a single backend call that carries all levels,
#      widening automatic breaks once if refinement finds values outside them;
#   5. flatten the traced lists into ggplot2's contour data contract.

#' @noRd
function2d_contour_methods <- c(
  "quadtree", "trace", "grid", "triangles", "dual", "surface_nets", "project"
)

#' @noRd
function2d_adaptive_methods <- c(
  "quadtree", "trace", "dual", "surface_nets", "project"
)

#' @noRd
function2d_inputs <- c("point", "xy", "scalar", "data.frame")

# The methods that accept each control in `contour_args`.
#' @noRd
function2d_control_methods <- list(
  min_depth = function2d_adaptive_methods,
  max_depth = function2d_adaptive_methods,
  lipschitz = c("quadtree", "dual", "surface_nets", "project"),
  project_depth = "project",
  decider = setdiff(function2d_contour_methods, "triangles"),
  refine = function2d_contour_methods
)

# Interactive default for the finest adaptive depth (a 65 x 65 lattice).
#' @noRd
function2d_default_max_depth <- 6L

# Default number of grid points along each axis.
#' @noRd
function2d_default_n <- 50L

# ---------------------------------------------------------------------------
# The optional isobandf backend
# ---------------------------------------------------------------------------

#' @noRd
isobandf_installed <- function() requireNamespace("isobandf", quietly = TRUE)

#' Say once per session that the default method is the grid here.
#' @noRd
function2d_inform_grid <- function(n = function2d_default_n) {
  cli::cli_inform(
    c(
      "The {.pkg isobandf} package is not installed, so function contours are traced on a regular {n} x {n} grid.",
      "i" = "For adaptive contours, install it with {.code pak::pak(\"dkahle/isobandf\")}.",
      "i" = "To use the grid without this message, set {.code method = \"grid\"}."
    ),
    .frequency = "once",
    .frequency_id = "ggfunction_isobandf"
  )
}

#' Stop when a request that only isobandf can meet is made without it.
#' @noRd
function2d_require_isobandf <- function(what, call = rlang::caller_env()) {
  if (isobandf_installed()) return(invisible())
  cli::cli_abort(c(
    "{.code {what}} requires the {.pkg isobandf} package, which is not installed.",
    "i" = "Install it with {.code pak::pak(\"dkahle/isobandf\")}.",
    "i" = "Or use {.code method = \"grid\"} without {.arg contour_args}, which does not need it."
  ), call = call)
}

# ---------------------------------------------------------------------------
# Option validation (runs before `fun` is ever called)
# ---------------------------------------------------------------------------

#' Reject contour-only options on raster or precomputed layers. Defaults pass
#' through silently.
#' @noRd
function2d_reject_contour_options <- function(method = NULL, input = "point",
                                              contour_args = list(),
                                              reason = c("raster", "precomputed"),
                                              call = rlang::caller_env()) {
  reason <- match.arg(reason)
  set <- c(
    if (!is.null(method)) "method",
    if (!identical(input, "point")) "input",
    if (length(contour_args) > 0L) "contour_args"
  )
  if (!length(set)) return(invisible())
  why <- switch(reason,
    raster = "This layer draws a raster.",
    precomputed = "This layer contours precomputed {.field z} values, so no function is sampled."
  )
  cli::cli_abort(c(
    "{.arg {set}} only appl{?ies/y} to function contours.",
    "i" = why,
    "i" = "Supply {.arg fun} with {.code type = \"contour\"} or {.code type = \"contour_filled\"} to use {cli::qty(length(set))}{?this option/these options}."
  ), call = call)
}

#' @noRd
function2d_check_input <- function(input, call = rlang::caller_env()) {
  if (!is.character(input) || length(input) != 1L || is.na(input) ||
      !input %in% function2d_inputs) {
    cli::cli_abort(
      "{.arg input} must be one of {.or {.val {function2d_inputs}}}.",
      call = call
    )
  }
  input
}

#' Check the names in `contour_args` against the selected method.
#' @noRd
function2d_check_contour_args <- function(contour_args, method,
                                          call = rlang::caller_env()) {
  if (is.null(contour_args)) return(list())
  if (!is.list(contour_args) || is.data.frame(contour_args)) {
    cli::cli_abort(
      "{.arg contour_args} must be a list of named method controls.",
      call = call
    )
  }
  if (!length(contour_args)) return(list())

  nms <- names(contour_args)
  if (is.null(nms) || anyNA(nms) || any(nms == "")) {
    cli::cli_abort(
      "Every element of {.arg contour_args} must be named.",
      call = call
    )
  }
  dup <- unique(nms[duplicated(nms)])
  if (length(dup)) {
    cli::cli_abort(
      "{.arg contour_args} names {.field {dup}} more than once.",
      call = call
    )
  }

  redirect <- c(
    n = "Use the {.arg n} argument with {.code method = \"grid\"} or {.code method = \"triangles\"}.",
    method = "Use the {.arg method} argument.",
    input = "Use the {.arg input} argument.",
    levels = "Use {.arg breaks}, {.arg bins} or {.arg binwidth}.",
    levels_low = "Use {.arg breaks}, {.arg bins} or {.arg binwidth}.",
    levels_high = "Use {.arg breaks}, {.arg bins} or {.arg binwidth}.",
    xlim = "Use the {.arg xlim} argument.",
    ylim = "Use the {.arg ylim} argument.",
    f = "Use the {.arg fun} argument.",
    track = "Evaluation tracking is not available in a plot layer."
  )
  unknown <- setdiff(nms, names(function2d_control_methods))
  if (length(unknown)) {
    allowed <- names(function2d_control_methods)[vapply(
      function2d_control_methods, function(m) method %in% m, logical(1)
    )]
    hints <- unname(redirect[intersect(unknown, names(redirect))])
    names(hints) <- rep("i", length(hints))
    cli::cli_abort(c(
      "{.arg contour_args} has unknown control{?s} {.field {unknown}}.",
      hints,
      "i" = "With {.code method = \"{method}\"} it accepts {.field {allowed}}."
    ), call = call)
  }

  inapplicable <- nms[!vapply(
    nms, function(nm) method %in% function2d_control_methods[[nm]], logical(1)
  )]
  if (length(inapplicable)) {
    nm <- inapplicable[1]
    hint <- if (nm %in% c("min_depth", "max_depth")) {
      "Use {.field {nm}} in {.arg contour_args} with {.code method = \"quadtree\"}, or use {.code method = \"{method}\"} with {.arg n}."
    } else {
      ok <- function2d_control_methods[[nm]]
      "{.field {nm}} applies to {.code method} {.or {.val {ok}}}."
    }
    cli::cli_abort(c(
      "{.field {nm}} in {.arg contour_args} does not apply to {.code method = \"{method}\"}.",
      "i" = hint
    ), call = call)
  }
  contour_args
}

#' Resolve the method, backend, resolution and controls for a function contour,
#' and validate their values. isobandf validates every control before sampling
#' and never calls `f` when no levels are requested, so an empty-level call is
#' a dry run. `n_default` and `depths` are the defaults of the calling layer.
#'
#' @return `list(method, backend, adaptive, n, controls)`, where `controls`
#'   holds the depths (adaptive methods) and any user controls.
#' @noRd
function2d_contour_settings <- function(method = NULL, n = NULL,
                                        contour_args = list(),
                                        n_default = function2d_default_n,
                                        depths = c(4L, function2d_default_max_depth),
                                        call = rlang::caller_env()) {
  if (!is.null(method)) {
    if (!is.character(method) || length(method) != 1L || is.na(method) ||
        !method %in% function2d_contour_methods) {
      cli::cli_abort(
        "{.arg method} must be {.code NULL} or one of {.or {.val {function2d_contour_methods}}}.",
        call = call
      )
    }
  }
  # Only the bare default falls back to the grid. Naming a method or a control
  # is a request for isobandf, which must not be replaced silently.
  default <- is.null(method) && is.null(n) && !length(contour_args)
  if (is.null(method)) method <- if (is.null(n)) "quadtree" else "grid"
  if (default && !isobandf_installed()) {
    function2d_inform_grid(n_default)
    method <- "grid"
  }
  adaptive <- method %in% function2d_adaptive_methods

  if (adaptive && !is.null(n)) {
    cli::cli_abort(c(
      "{.arg n} sets a regular grid, so it can't be combined with {.code method = \"{method}\"}.",
      "i" = "Use {.field max_depth} in {.arg contour_args} with {.code method = \"{method}\"}, or use {.code method = \"grid\"} with {.arg n}."
    ), call = call)
  }

  controls <- function2d_check_contour_args(contour_args, method, call = call)
  if (adaptive) {
    max_depth <- controls$max_depth %||% depths[2]
    controls$max_depth <- max_depth
    if (is.null(controls$min_depth)) {
      controls$min_depth <- if (is.numeric(max_depth) && length(max_depth) == 1L &&
                                !is.na(max_depth)) {
        min(depths[1], max_depth)
      } else {
        depths[1]
      }
    }
  } else {
    n <- n %||% n_default
  }

  if (method == "grid" && !length(controls)) {
    return(list(
      method = method, backend = "isoband", adaptive = FALSE,
      n = function2d_check_n(n, call = call), controls = controls
    ))
  }

  function2d_require_isobandf(
    if (length(contour_args)) "contour_args" else paste0("method = \"", method, "\""),
    call = call
  )
  dry <- c(
    list(
      f = function(x, y) {
        cli::cli_abort("Internal error: the validation probe was evaluated.")
      },
      xlim = c(0, 1), ylim = c(0, 1), levels = numeric(0),
      method = method, input = "xy"
    ),
    if (!adaptive) list(n = n),
    controls
  )
  rlang::try_fetch(
    {
      do.call(isobandf::isolines_f, dry)
      # The backend matches `decider` lazily, only once it contours a level,
      # so check it the same way here.
      if (!is.null(controls$decider)) {
        controls$decider <- match.arg(controls$decider, c("mean", "asymptotic"))
      }
    },
    error = function(cnd) {
      cli::cli_abort(
        "Invalid contour settings for {.code method = \"{method}\"}.",
        parent = cnd, call = call
      )
    }
  )

  if (adaptive) {
    controls$max_depth <- as.integer(controls$max_depth)
    controls$min_depth <- as.integer(controls$min_depth)
  } else {
    n <- as.integer(rep_len(n, 2L))
  }
  list(
    method = method, backend = "isobandf", adaptive = adaptive,
    n = n, controls = controls
  )
}

#' Check the grid size as isobandf does, and return `c(nx, ny)`.
#' @noRd
function2d_check_n <- function(n, call = rlang::caller_env()) {
  if (!is.numeric(n) || !length(n) %in% 1:2 || any(!is.finite(n)) ||
      any(n < 2 | n != floor(n))) {
    cli::cli_abort(c(
      "Invalid contour settings for {.code method = \"grid\"}.",
      "x" = "{.arg n} must be one or two whole numbers of at least 2."
    ), call = call)
  }
  as.integer(rep_len(n, 2L))
}

#' Validate `bins`, `binwidth` and numeric `breaks` before sampling.
#' @noRd
function2d_check_break_controls <- function(bins = NULL, binwidth = NULL,
                                            breaks = NULL, bands = FALSE,
                                            call = rlang::caller_env()) {
  if (!is.null(bins) &&
      (!is.numeric(bins) || length(bins) != 1L || !is.finite(bins) ||
       bins < 1 || bins != floor(bins))) {
    cli::cli_abort("{.arg bins} must be a single whole number of at least 1.",
                   call = call)
  }
  if (!is.null(binwidth) &&
      (!is.numeric(binwidth) || length(binwidth) != 1L ||
       !is.finite(binwidth) || binwidth <= 0)) {
    cli::cli_abort("{.arg binwidth} must be a single positive number.",
                   call = call)
  }
  if (is.null(breaks) || is.function(breaks) || rlang::is_formula(breaks)) {
    return(invisible())
  }
  function2d_check_breaks(breaks, bands, what = "{.arg breaks}", call = call)
}

#' @noRd
function2d_check_breaks <- function(breaks, bands, what = "{.arg breaks}",
                                    call = rlang::caller_env()) {
  if (!is.numeric(breaks) || !is.null(dim(breaks))) {
    cli::cli_abort(
      paste(what, "must be a numeric vector, a function or a formula."),
      call = call
    )
  }
  if (anyNA(breaks)) {
    cli::cli_abort(paste(what, "must not contain missing values."), call = call)
  }
  if (!length(breaks)) {
    cli::cli_abort(paste(what, "must contain at least one value."), call = call)
  }
  if (bands && (length(breaks) < 2L || any(diff(breaks) <= 0))) {
    cli::cli_abort(c(
      paste(what, "must contain at least two strictly increasing values for filled contours."),
      "i" = "Each pair of adjacent breaks bounds one band; use {.code -Inf} or {.code Inf} for an unbounded outer band."
    ), call = call)
  }
  invisible(as.double(breaks))
}

# ---------------------------------------------------------------------------
# Breaks
# ---------------------------------------------------------------------------

#' Contour breaks for a nonconstant or constant range, following ggplot2's
#' contour rules with public functions only. A zero span is widened with
#' `pretty()` before any width is derived from it.
#' @noRd
function2d_contour_breaks <- function(range, bins = NULL, binwidth = NULL,
                                      breaks = NULL) {
  if (rlang::is_formula(breaks)) breaks <- rlang::as_function(breaks)
  if (is.numeric(breaks)) return(breaks)

  breaks_fun <- if (is.function(breaks)) breaks else scales::fullseq
  if (!is.function(breaks) && is.null(bins) && is.null(binwidth)) {
    return(pretty(range, n = 10))
  }

  if (!(diff(range) > 0)) range <- base::range(pretty(range, n = 10))

  if (!is.null(bins)) {
    # Round outward so the breaks span the range nicely.
    accuracy <- signif(diff(range), 1) / 10
    range[1] <- floor(range[1] / accuracy) * accuracy
    range[2] <- ceiling(range[2] / accuracy) * accuracy
    if (bins == 1) return(range)

    binwidth <- diff(range) / (bins - 1)
    out <- breaks_fun(range, binwidth)
    # The sequence above can be one bin short; if so, try again.
    if (length(out) < bins + 1) {
      binwidth <- diff(range) / bins
      out <- breaks_fun(range, binwidth)
    }
    return(out)
  }

  breaks_fun(range, binwidth %||% (diff(range) / 10))
}

#' Interval labels in ggplot2's `(lo, hi]` style: three significant digits,
#' increased until distinct breaks print distinctly across the layer.
#' @noRd
function2d_band_labels <- function(breaks) {
  low <- breaks[-length(breaks)]
  high <- breaks[-1]
  distinct <- unique(breaks)
  digits <- 3L
  while (digits < 22L &&
         anyDuplicated(format(distinct, digits = digits, trim = TRUE))) {
    digits <- digits + 1L
  }
  sprintf(
    "(%s, %s]",
    format(low, digits = digits, trim = TRUE),
    format(high, digits = digits, trim = TRUE)
  )
}

# ---------------------------------------------------------------------------
# Domain and sampling
# ---------------------------------------------------------------------------

#' @noRd
function2d_inverse <- function(scale) {
  if (!scale_is_transformable(scale)) return(identity)
  scale$get_transformation()$inverse
}

#' Increasing panel-space bounds for one (PANEL, group) key. Explicit limits
#' are data coordinates; omitted limits use the key's mapped positions
#' (already panel coordinates), then the scale window, then c(-1, 1).
#' @noRd
function2d_contour_domain <- function(sub, scales, xlim = NULL, ylim = NULL,
                                      call = rlang::caller_env()) {
  has_xy <- all(c("x", "y") %in% names(sub)) &&
    any(is.finite(sub$x)) && any(is.finite(sub$y))

  axis_bounds <- function(aes, scale, limits) {
    positions <- if (has_xy) sub[[aes]]
    panel_limits <- if (is.null(limits) && has_xy) {
      range(positions, na.rm = TRUE, finite = TRUE)
    }
    resolved <- resolve_stat_grid_axis(
      scale, limits, panel_limits, n = 2,
      default_panel_limits = c(-1, 1), arg = paste0(aes, "lim")
    )
    bounds <- range(resolved$panel)
    if (any(!is.finite(bounds)) || !(bounds[1] < bounds[2])) {
      cli::cli_abort(c(
        "The contour domain is empty on the {.field {aes}} axis.",
        "i" = "Supply {.arg {aes}lim} as two increasing values, or map {.field {aes}} positions that span an interval."
      ), call = call)
    }
    bounds
  }

  list(
    x = axis_bounds("x", scales$x, xlim),
    y = axis_bounds("y", scales$y, ylim),
    inv_x = function2d_inverse(scales$x),
    inv_y = function2d_inverse(scales$y)
  )
}

#' Check one batch of values returned by `fun`, as isobandf does: numeric or
#' logical, with one value per location or a single constant.
#' @noRd
function2d_check_values <- function(value, n) {
  if (!is.numeric(value) && !is.logical(value)) {
    cli::cli_abort("{.arg fun} must return numeric or logical values.",
                   call = NULL)
  }
  if (length(value) == n) return(as.double(value))
  if (length(value) == 1L) return(rep.int(as.double(value), n))
  expected <- if (n == 1L) "1 value" else paste("1 or", n, "values")
  cli::cli_abort(
    "{.arg fun} must return {expected}, got {length(value)}.",
    call = NULL
  )
}

#' A sampler for one key. `evaluate(px, py)` takes panel coordinates and
#' returns raw values, calling `fun` only for locations not yet cached.
#' `args` are bound here, so their names never reach the backend.
#' @noRd
function2d_sampler <- function(fun, args, input, inv_x, inv_y) {
  args <- args %||% list()
  cache <- new.env(hash = TRUE, parent = emptyenv())

  call1 <- if (length(args)) {
    function(...) rlang::inject(fun(..., !!!args))
  } else {
    fun
  }

  # A scalar `if` in a vectorized function fails on the first batch; point
  # the user to the one-point-at-a-time conventions, as isobandf does.
  vectorized_hint <- function(expr) {
    withCallingHandlers(expr, simpleError = function(cnd) {
      msg <- conditionMessage(cnd)
      if (identical(msg, gettext("the condition has length > 1", domain = "R")) ||
          grepl("length = [0-9]+.*logical\\(1\\)", msg)) {
        cli::cli_abort(c(
          "{.arg fun} could not be evaluated on vectors of locations.",
          "i" = "For one point at a time, use {.code input = \"point\"} or {.code input = \"scalar\"}."
        ), parent = cnd, call = NULL)
      }
    })
  }

  call_fun <- function(ex, ey) {
    n <- length(ex)
    switch(input,
      point = vapply(seq_len(n), function(i) {
        function2d_check_values(call1(c(x_eval = ex[i], y_eval = ey[i])), 1L)
      }, numeric(1)),
      scalar = vapply(seq_len(n), function(i) {
        function2d_check_values(call1(ex[i], ey[i]), 1L)
      }, numeric(1)),
      xy = function2d_check_values(vectorized_hint(call1(ex, ey)), n),
      data.frame = function2d_check_values(
        call1(data.frame(x = ex, y = ey)), n
      )
    )
  }

  evaluate <- function(px, py) {
    px <- as.double(px)
    py <- as.double(py)
    # Hexadecimal floats are exact, so a key matches only the same location.
    keys <- sprintf("%a %a", px, py)
    miss <- lengths(mget(keys, envir = cache, ifnotfound = list(NULL))) == 0L
    if (any(miss)) {
      todo <- which(miss)
      todo <- todo[!duplicated(keys[todo])]
      values <- call_fun(inv_x(px[todo]), inv_y(py[todo]))
      list2env(stats::setNames(as.list(values), keys[todo]), envir = cache)
    }
    unlist(mget(keys, envir = cache), use.names = FALSE)
  }

  values <- function() unlist(as.list(cache, all.names = TRUE), use.names = FALSE)

  list(evaluate = evaluate, values = values)
}

#' The initial mesh of a key, at the exact locations the backend requests:
#' the whole regular grid, or every `2^(max_depth - min_depth)`-th position
#' on each finest adaptive axis, endpoints included.
#' @noRd
function2d_initial_mesh <- function(domain, settings) {
  if (settings$adaptive) {
    fine <- 2^settings$controls$max_depth + 1
    step <- 2^(settings$controls$max_depth - settings$controls$min_depth)
    ax <- seq(domain$x[1], domain$x[2], length.out = fine)[seq(1, fine, by = step)]
    ay <- seq(domain$y[1], domain$y[2], length.out = fine)[seq(1, fine, by = step)]
  } else {
    axes <- function2d_grid_axes(domain, settings$n)
    ax <- axes$x
    ay <- axes$y
  }
  list(x = rep(ax, times = length(ay)), y = rep(ay, each = length(ax)))
}

#' @noRd
function2d_grid_axes <- function(domain, n) {
  list(
    x = seq(domain$x[1], domain$x[2], length.out = n[1]),
    y = seq(domain$y[1], domain$y[2], length.out = n[2])
  )
}

#' Trace all levels (or all adjacent break pairs) of one key in one call, so
#' every level shares the key's samples.
#' @noRd
function2d_trace <- function(state, breaks, settings, bands) {
  if (settings$backend == "isoband") {
    return(function2d_trace_grid(state, breaks, settings$n, bands))
  }
  callback <- function(x, y) state$sampler$evaluate(x, y)
  base <- c(
    list(
      f = callback, xlim = state$domain$x, ylim = state$domain$y,
      method = settings$method, input = "xy"
    ),
    if (!settings$adaptive) list(n = settings$n),
    settings$controls
  )
  if (bands) {
    levels <- list(levels_low = breaks[-length(breaks)], levels_high = breaks[-1])
    do.call(isobandf::isobands_f, c(base, levels))
  } else {
    do.call(isobandf::isolines_f, c(base, list(levels = breaks)))
  }
}

#' Trace the plain grid with isoband, sampling in isobandf's order.
#' @noRd
function2d_trace_grid <- function(state, breaks, n, bands) {
  axes <- function2d_grid_axes(state$domain, n)
  z <- state$sampler$evaluate(
    rep(axes$x, each = n[2]), rep(axes$y, times = n[1])
  )
  dim(z) <- c(n[2], n[1])
  if (bands) {
    isoband::isobands(axes$x, axes$y, z, breaks[-length(breaks)], breaks[-1])
  } else {
    isoband::isolines(axes$x, axes$y, z, breaks)
  }
}

# ---------------------------------------------------------------------------
# Conversion to ggplot2's contour data
# ---------------------------------------------------------------------------

#' Flatten one key's traced list by entry index, keeping vertex and ring
#' order and skipping empty entries without shifting later indices.
#' @noRd
function2d_iso_rows <- function(iso, breaks, group, bands, labels = NULL) {
  lengths <- vapply(iso, function(entry) length(entry$x), integer(1))
  keep <- which(lengths > 0L)
  if (!length(keep)) return(NULL)

  index <- rep(keep, lengths[keep])
  xs <- unlist(lapply(iso[keep], `[[`, "x"), use.names = FALSE)
  ys <- unlist(lapply(iso[keep], `[[`, "y"), use.names = FALSE)
  ids <- unlist(lapply(iso[keep], `[[`, "id"), use.names = FALSE)

  groups <- paste(group, sprintf("%03d", index), sep = "-")
  if (!bands) groups <- paste(groups, sprintf("%03d", ids), sep = "-")
  groups <- factor(groups)

  if (bands) {
    out <- data.frame(
      level = factor(labels[index], levels = labels, ordered = TRUE),
      x = xs, y = ys,
      piece = as.integer(groups), group = groups,
      subgroup = as.integer(ids)
    )
    out$level_low <- breaks[index]
    out$level_high <- breaks[index + 1L]
    out$level_mid <- 0.5 * (out$level_low + out$level_high)
    out$nlevel <- scales::rescale_max(out$level_high)
  } else {
    out <- data.frame(
      level = breaks[index],
      x = xs, y = ys,
      piece = as.integer(groups), group = groups
    )
    out$nlevel <- scales::rescale_max(out$level)
  }
  out
}

#' @noRd
function2d_format_number <- function(x) format(signif(x, 4), trim = TRUE)

#' Compute a whole function-contour layer.
#' @noRd
function2d_contour_layer <- function(data, params, layout, bands,
                                     dropped_aes = c("z", "weight")) {
  if (empty(data) || !all(c("PANEL", "group") %in% names(data))) {
    return(data.frame())
  }
  settings <- params[["contour_settings"]] %||% function2d_contour_settings(
    params[["method"]], params[["n"]], params[["contour_args"]]
  )
  input <- function2d_check_input(params[["input"]] %||% "point")
  breaks <- params[["breaks"]]
  if (rlang::is_formula(breaks)) breaks <- rlang::as_function(breaks)
  automatic <- is.null(breaks)
  kind <- if (bands) "bands" else "lines"

  # 1-2. Domains and samplers, one per (PANEL, group).
  keys <- unique(data[c("PANEL", "group")])
  states <- lapply(seq_len(nrow(keys)), function(k) {
    panel <- keys$PANEL[k]
    group <- keys$group[k]
    sub <- data[data$PANEL == panel & data$group == group, , drop = FALSE]
    domain <- function2d_contour_domain(
      sub, layout$get_scales(panel), params[["xlim"]], params[["ylim"]], call = NULL
    )
    list(
      panel = panel, group = group, data = sub, domain = domain,
      sampler = function2d_sampler(
        params[["fun"]], params[["args"]], input, domain$inv_x, domain$inv_y
      )
    )
  })

  sampled_values <- function() {
    v <- unlist(lapply(states, function(s) s$sampler$values()), use.names = FALSE)
    v[is.finite(v)]
  }

  # 3. One break vector for the layer.
  if (is.numeric(breaks)) {
    b <- as.double(breaks)
  } else {
    for (s in states) {
      mesh <- function2d_initial_mesh(s$domain, settings)
      s$sampler$evaluate(mesh$x, mesh$y)
    }
    values <- sampled_values()
    if (!length(values)) {
      cli::cli_warn(c(
        "{.arg fun} returned no finite values on the contour domain.",
        "i" = "No contour {kind} were drawn."
      ))
      return(data.frame())
    }
    initial_range <- range(values)
    resolve <- function(r) {
      out <- function2d_contour_breaks(r, params[["bins"]], params[["binwidth"]], breaks)
      function2d_check_breaks(
        out, bands,
        what = if (is.function(breaks)) "The breaks returned by {.arg breaks}" else "The contour breaks",
        call = NULL
      )
    }
    b <- resolve(initial_range)
  }

  # 4. Trace every key with the shared breaks.
  trace_all <- function(b) {
    lapply(states, function(s) function2d_trace(s, b, settings, bands))
  }
  outside <- function(r, b) r[1] < min(b) || r[2] > max(b)
  traces <- trace_all(b)

  if (automatic) {
    observed <- range(sampled_values())
    if (outside(observed, b)) {
      widened <- resolve(range(initial_range, observed))
      if (!identical(widened, b)) {
        b <- widened
        traces <- trace_all(b)
        observed <- range(sampled_values())
      }
      if (outside(observed, b)) {
        hint <- if (settings$adaptive) {
          "Supply explicit {.arg breaks}, or a larger {.field min_depth} in {.arg contour_args}."
        } else {
          "Supply explicit {.arg breaks}, or a larger {.arg n}."
        }
        cli::cli_warn(c(
          "The automatic contour breaks do not cover every sampled value of {.arg fun}.",
          "i" = "Sampled values run from {function2d_format_number(observed[1])} to {function2d_format_number(observed[2])}; the breaks run from {function2d_format_number(min(b))} to {function2d_format_number(max(b))}.",
          "i" = hint
        ))
      }
    }
  }

  # 5. Convert, carrying group-constant aesthetics from the source key.
  labels <- if (bands) function2d_band_labels(b)
  non_constant <- character(0)
  pieces <- lapply(seq_along(states), function(k) {
    s <- states[[k]]
    new <- function2d_iso_rows(traces[[k]], b, s$group, bands, labels)
    if (is.null(new)) return(NULL)
    old <- s$data[, setdiff(names(s$data), names(new)), drop = FALSE]
    varies <- vapply(old, function(col) length(unique(col)) > 1L, logical(1))
    non_constant <<- union(non_constant, names(old)[varies])
    for (nm in names(old)) new[[nm]] <- old[[nm]][rep(1L, nrow(new))]
    new
  })
  pieces <- pieces[!vapply(pieces, is.null, logical(1))]

  if (!length(pieces)) {
    values <- sampled_values()
    if (!length(values)) {
      cli::cli_warn(c(
        "{.arg fun} returned no finite values on the contour domain.",
        "i" = "No contour {kind} were drawn."
      ))
    } else {
      r <- range(values)
      sampled <- if (r[1] == r[2]) {
        "{.arg fun} is constant at {function2d_format_number(r[1])} where it was sampled"
      } else {
        "Sampled values of {.arg fun} run from {function2d_format_number(r[1])} to {function2d_format_number(r[2])}"
      }
      cli::cli_warn(c(
        "No contour {kind} were generated.",
        "i" = paste0(sampled, "; the breaks run from {function2d_format_number(min(b))} to {function2d_format_number(max(b))}.")
      ))
    }
    return(data.frame())
  }

  out <- do.call(rbind, pieces)
  rownames(out) <- NULL
  dropped <- setdiff(non_constant, dropped_aes)
  if (length(dropped)) {
    cli::cli_warn(c(
      "The following aesthetics were dropped during statistical transformation: {.field {dropped}}.",
      "i" = "This can happen when ggplot fails to infer the correct grouping structure in the data.",
      "i" = "Did you forget to specify a {.code group} aesthetic or to convert a numerical variable into a factor?"
    ))
  }
  out[, !names(out) %in% non_constant, drop = FALSE]
}
