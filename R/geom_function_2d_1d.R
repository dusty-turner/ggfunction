#' Visualize a Scalar Field z = f(x, y)
#'
#' `geom_function_2d_1d` adds a layer that visualizes a scalar-valued function
#' of two variables, \eqn{z = f(x, y)}, as a raster or contour plot. Rasters
#' are evaluated on a regular grid. Contours of a supplied function are traced
#' adaptively when the optional \pkg{isobandf} package is installed, and on a
#' regular grid otherwise.
#'
#' @param mapping Aesthetic mappings, created using `aes()`. If `NULL`, defaults are used.
#' @param data Optional data frame to override the default data source.
#' @param stat Statistical transformation to use. Defaults to `StatFunction2d`.
#' @param geom Geom used for rendering. Defaults to `GeomFunction2d`.
#' @param ... Other arguments passed to the layer, such as additional parameters.
#' @param position Position adjustment for the layer. Defaults to `"identity"`.
#' @param fun A function to evaluate. With the default `input = "point"` it
#'   takes a length-2 numeric vector `c(x_eval = x, y_eval = y)` and returns a
#'   single numeric value `z`. See `input` for the other calling conventions
#'   of function contours.
#' @param xlim Numeric vector of length 2 specifying the x-range of the domain
#'   in data coordinates. Defaults to `c(-1, 1)` for a function-only layer.
#' @param ylim Numeric vector of length 2 specifying the y-range of the domain
#'   in data coordinates. Defaults to `c(-1, 1)` for a function-only layer.
#' @param n Number of grid points along each axis: one number or `c(nx, ny)`.
#'   Rasters use 50 when it is omitted. For function contours, supplying `n`
#'   requests a regular grid (`method = "grid"`). Omit it to trace contours
#'   with the default `method`. Defaults to `50` in `stat_function_2d_1d`.
#' @param args A named list of additional arguments passed to `fun`. They are
#'   never passed to the contouring backend, so names such as `n`, `method`
#'   or `levels` are safe.
#' @param type Character. Type of visualization: `"raster"` (default), `"contour"`, or `"contour_filled"`.
#' @param raster_aes Character. Default raster aesthetic encoding. `"fill"`
#'   (default) maps `after_stat(z)` to `fill`, preserving the usual fill scale
#'   and legend. `"alpha"` uses a fixed dark gray fill and scales
#'   `after_stat(z)` to literal 0--1 alpha values.
#' @param bins Number of contour bins. Overrides `binwidth`. Only used when
#'   `type` is `"contour"` or `"contour_filled"`.
#' @param binwidth Width of contour bins. Only used when `type` is `"contour"` or `"contour_filled"`.
#' @param breaks Contour break values. Supply a numeric vector, or a function
#'   (or formula) that takes the range of the sampled values and a bin width
#'   and returns breaks. Only used when `type` is `"contour"` or
#'   `"contour_filled"`. Numeric breaks are used as given, so `breaks = 0`
#'   draws only the zero set. Filled contours need at least two increasing
#'   breaks, and accept `-Inf` and `Inf` as outer endpoints.
#' @param method For function contours, how `fun` is sampled: `"quadtree"`,
#'   `"trace"`, `"grid"`, `"triangles"`, `"dual"`, `"surface_nets"` or
#'   `"project"`. The default `NULL` selects `"grid"` when `n` is supplied.
#'   Otherwise it selects `"quadtree"` if \pkg{isobandf} is installed, and
#'   `"grid"`, with a message, if it is not. Every method except `"grid"`
#'   requires \pkg{isobandf}. See the "Function contours" section.
#' @param input For function contours, how `fun` is called. `"point"`
#'   (default) passes one length-2 vector `c(x_eval, y_eval)` per call.
#'   `"scalar"` passes two numbers, as in `fun(x, y)`. `"xy"` passes two
#'   vectors of locations, as in `fun(x, y)`, and expects one value per
#'   location. `"data.frame"` passes one data frame with columns `x` and `y`.
#'   `fun` is never called to guess its convention.
#' @param contour_args For function contours, a named list of method controls
#'   passed to \pkg{isobandf}, which must be installed. The controls are `min_depth` and `max_depth`
#'   (adaptive methods), `lipschitz` (`"quadtree"`, `"dual"`,
#'   `"surface_nets"` and `"project"`), `project_depth` (`"project"`),
#'   `decider` (all except `"triangles"`) and `refine` (all methods).
#'   Unknown, duplicated or inapplicable controls are rejected before `fun`
#'   is called.
#' @param na.rm Logical. Should missing values be removed? Defaults to `FALSE`.
#' @param show.legend Logical. Should this layer be included in the legends? `NA` includes if aesthetics are mapped.
#' @param inherit.aes If `FALSE`, overrides default aesthetics rather than combining them.
#'
#' @section Function contours:
#' With `fun` and `type = "contour"` or `"contour_filled"`, the field is
#' contoured directly by the functions `isolines_f()` and `isobands_f()` of
#' \pkg{isobandf}, or on a regular grid. ggplot2 still handles scales,
#' aesthetics, legends and drawing.
#'
#' * **With and without \pkg{isobandf}.** The package is optional and is
#'   available from <https://github.com/dkahle/isobandf>. Without it, the
#'   default method is a 50 by 50 grid, and a message says so once per
#'   session. The two can differ in detail, so set `method` or `n` when a
#'   plot must look the same on every computer. `method = "grid"` never uses
#'   \pkg{isobandf}; any other `method`, and `contour_args`, are an error
#'   when it is missing.
#' * **Sampling.** The quadtree searches a 17 by 17 discovery mesh
#'   (`min_depth = 4`). It then refines cells that straddle a level down to
#'   a 65 by 65 lattice (`max_depth = 6`), so evaluations concentrate near
#'   the requested contours. For a finer path, use
#'   `contour_args = list(max_depth = 8)`, which is \pkg{isobandf}'s
#'   default. Supplying `n`, or `method = "grid"`, evaluates a regular grid
#'   instead. The grid is 50 by 50 unless `n` says otherwise, as in earlier
#'   versions.
#' * **Discovery and resolution.** `min_depth` sets how fine the initial
#'   search is, and `max_depth` sets how finely a discovered contour is
#'   traced. A component smaller than the discovery mesh, such as a tiny
#'   loop, can be missed entirely. Increase `min_depth` (up to `max_depth`)
#'   to find small or closely spaced components. A Euclidean Lipschitz bound
#'   (`lipschitz`) also makes the quadtree explore cells whose corners all
#'   lie on one side of a level. The bound must hold for the function as it
#'   is sampled in panel coordinates, that is, after any scale
#'   transformation.
#' * **Breaks.** Numeric `breaks` go straight to the backend without a range
#'   estimate. Otherwise the initial mesh of every panel and group is
#'   sampled first, and the breaks are computed from the pooled range as in
#'   [ggplot2::geom_contour()]. Those samples are then reused. If
#'   refinement finds values outside automatic breaks, the breaks are
#'   recomputed once from the wider range.
#' * **Coordinates.** Sampling is uniform in panel coordinates. `fun` is
#'   evaluated at the inverse-transformed data-space location, so under a
#'   transformed scale the contours are traced where they are drawn.
#'
#' @section Computed variables:
#' These are calculated by the `stat` part of the layer and can be accessed
#' with [ggplot2::after_stat()].
#' \describe{
#'   \item{`after_stat(x)`}{Grid x coordinates.}
#'   \item{`after_stat(y)`}{Grid y coordinates.}
#'   \item{`after_stat(z)`}{Function values on the grid for raster and contour
#'   inputs. The raster display maps `fill = after_stat(z)` by default, or
#'   scales it to literal alpha values when `raster_aes = "alpha"`.}
#'   \item{`after_stat(level)`}{Contour level for `type = "contour"` or
#'   `type = "contour_filled"`.}
#'   \item{`after_stat(nlevel)`}{Contour level scaled to a maximum of 1.}
#'   \item{`after_stat(piece)`}{Contour piece identifier within each group.}
#'   \item{`after_stat(subgroup)`}{Ring identifier within each filled band,
#'   which keeps holes with their outer boundaries.}
#'   \item{`after_stat(level_low)`}{Lower boundary of each filled-contour band.}
#'   \item{`after_stat(level_high)`}{Upper boundary of each filled-contour band.}
#'   \item{`after_stat(level_mid)`}{Midpoint of each filled-contour band.}
#' }
#'
#' @section Dropped variables:
#' `z` is used to compute contour lines or filled contour bands and is not
#' available after contouring.
#'
#' @section Aesthetics:
#' `geom_function_2d_1d()` does not require input aesthetics when `fun` is
#' supplied. Raster layers understand `x`, `y`, `fill`, `alpha`, and `group`;
#' contour layers use ggplot2's contour aesthetics, including `colour`,
#' `linetype`, `linewidth`, `fill`, and `group` depending on `type`.
#'
#' @return A `ggplot2` layer.
#'
#' @seealso [ggplot2::geom_raster()] and [ggplot2::geom_contour()] for the
#'   underlying raster and contour drawing conventions.
#' @export
#'
#' @examples
#' # Function that calculates the norm
#' f <- function(v) {
#'   x <- v[1]; y <- v[2]
#'   c(sqrt(x^2 + y^2))
#' }
#'
#' ggplot() +
#'   geom_function_2d_1d(fun = f, xlim = c(-5, 5), ylim = c(-5, 5), n = 25)
#'
#' ggplot() +
#'   geom_function_2d_1d(fun = f, xlim = c(-5, 5), ylim = c(-5, 5), n = 25, raster_aes = "alpha")
#'
#' ggplot() +
#'   geom_function_2d_1d(fun = f, xlim = c(-5, 5), ylim = c(-5, 5), type = "contour")
#'
#' ggplot() +
#'   geom_function_2d_1d(fun = f, xlim = c(-5, 5), ylim = c(-5, 5), type = "contour_filled")
#'
#' # A single zero set
#' circle <- function(v) sum(v^2) - 0.5
#' ggplot() +
#'   geom_function_2d_1d(fun = circle, type = "contour", breaks = 0) +
#'   coord_equal()
#'
#' # A regular grid, with or without isobandf: supply n (or method = "grid")
#' ggplot() +
#'   geom_function_2d_1d(fun = circle, type = "contour", n = c(80, 60))
#'
#' # A vectorized field, and a filled annulus with a hole
#' ggplot() +
#'   geom_function_2d_1d(
#'     fun = function(x, y) x^2 + y^2, input = "xy",
#'     type = "contour_filled", breaks = c(0.25, 0.64)
#'   ) +
#'   coord_equal()
#'
#' @examplesIf requireNamespace("isobandf", quietly = TRUE)
#' # With isobandf, the same annulus traced more finely
#' ggplot() +
#'   geom_function_2d_1d(
#'     fun = function(x, y) x^2 + y^2, input = "xy",
#'     type = "contour_filled", breaks = c(0.25, 0.64),
#'     method = "quadtree", contour_args = list(max_depth = 8L)
#'   ) +
#'   coord_equal()
#'
#' # The default discovery mesh misses this small loop ...
#' blip <- function(v) sum((v - 1/16)^2) - 0.04^2
#' ggplot() +
#'   geom_function_2d_1d(fun = blip, type = "contour", breaks = 0)
#'
#' # ... and a finer initial search finds it
#' ggplot() +
#'   geom_function_2d_1d(
#'     fun = blip, type = "contour", breaks = 0,
#'     contour_args = list(min_depth = 5)
#'   ) +
#'   coord_equal()
#'
#' @examples
#' # Sinusoidal combination of sine and cosine
#' f_sin_cos <- function(v) {
#'   x <- v[1]
#'   y <- v[2]
#'   sin(x) * cos(y)
#' }
#'
#' ggplot() +
#'   geom_function_2d_1d(fun = f_sin_cos, xlim = c(-5, 5), ylim = c(-5, 5), n = 25)
#'
#' # Gaussian bump function
#' f_gaussian <- function(v) {
#'   x <- v[1]
#'   y <- v[2]
#'   exp(-(x^2 + y^2) / 2)
#' }
#'
#' ggplot() +
#'   geom_function_2d_1d(fun = f_gaussian, xlim = c(-5, 5), ylim = c(-5, 5), n = 25)
#'
#' # Radial sine wave function
#' f_radial_wave <- function(v) {
#'   x <- v[1]
#'   y <- v[2]
#'   r <- sqrt(x^2 + y^2)
#'   sin(r)
#' }
#'
#' # Some functions need more resolution for clarity
#' ggplot() +
#'   geom_function_2d_1d(fun = f_radial_wave, xlim = c(-12, 12), ylim = c(-12, 12), n = 40)
#'
#' # Complex combination of radial and angular components
#' f_complex <- function(v) {
#'   x <- v[1]
#'   y <- v[2]
#'   r <- sqrt(x^2 + y^2)
#'   theta <- atan2(y, x)
#'   sin(r) * cos(theta)
#' }
#'
#' ggplot() +
#'   geom_function_2d_1d(fun = f_complex, xlim = c(-12, 12), ylim = c(-12, 12), n = 40)
#'
#' # Spiral pattern function
#' f_spiral <- function(v) {
#'   x <- v[1]
#'   y <- v[2]
#'   r <- sqrt(x^2 + y^2)
#'   theta <- atan2(y, x)
#'   sin(r + theta)
#' }
#'
#' ggplot() +
#'   geom_function_2d_1d(fun = f_spiral, xlim = c(-12, 12), ylim = c(-12, 12), n = 40)
#'
#' # Parameterized scalar field via `args`
#' f <- function(v, a = 1, b = 1) {
#'   a * sin(v[1]) + b * cos(v[2])
#' }
#'
#' ggplot() +
#'   geom_function_2d_1d(
#'     fun = f,
#'     xlim = c(-5, 5),
#'     ylim = c(-5, 5),
#'     n = 25,
#'     args = list(a = 2, b = 0.5)
#'   )
#'
#' # Alpha raster with a fixed fill
#' ggplot() +
#'   geom_function_2d_1d(
#'     fun = f_gaussian,
#'     xlim = c(-5, 5),
#'     ylim = c(-5, 5),
#'     n = 25,
#'     raster_aes = "alpha"
#'   )

#' @rdname geom_function_2d_1d
#' @export
geom_function_2d_1d <- function(mapping = NULL, data = NULL,
                                stat = StatFunction2d, geom = GeomFunction2d,
                                ...,
                                position = "identity",
                                fun = NULL,
                                xlim = NULL,
                                ylim = NULL,
                                n = NULL,
                                args = list(),
                                type = "raster",
                                raster_aes = c("fill", "alpha"),
                                bins = NULL,
                                binwidth = NULL,
                                breaks = NULL,
                                method = NULL,
                                input = "point",
                                contour_args = list(),
                                show.legend = TRUE,
                                inherit.aes = TRUE) {

  validate_data_limits(xlim)
  validate_data_limits(ylim, arg = "ylim")

  type <- match.arg(type, c("raster", "contour", "contour_filled"))
  function_contour <- type != "raster" && !is.null(fun)
  if (function_contour) {
    # Validate everything that does not need `fun` now, before any sampling.
    input <- function2d_check_input(input)
    function2d_contour_settings(method, n, contour_args)
    function2d_check_break_controls(
      bins, binwidth, breaks, bands = type == "contour_filled"
    )
  } else {
    function2d_reject_contour_options(
      method, input, contour_args,
      reason = if (type == "raster") "raster" else "precomputed"
    )
  }

  # A function-only layer (no data to inherit positions from) gets dummy data
  # to trigger compute_group() and the documented default panel-space domain
  # c(-1, 1) on each axis. With layer/plot data present, omitted limits are
  # inferred from the mapped positions instead.
  if (is.null(data) && !is.null(fun)) {
    if (is.null(xlim)) xlim <- c(-1, 1)
    if (is.null(ylim)) ylim <- c(-1, 1)
    data <- data.frame(x = NA_real_, y = NA_real_)
  }

  raster_aes <- match.arg(raster_aes)
  dots <- list(...)

  if (type == "contour") {
    stat <- StatFunction2dContour
    geom <- ggplot2::GeomContour
    # Lines are coloured by level unless a colour is mapped or fixed.
    if (any(c("colour", "color") %in% names(dots))) {
      mapping <- mapping %||% aes()
    } else if (is.null(mapping)) {
      mapping <- aes(colour = after_stat(level))
    } else if (is.null(mapping$colour)) {
      mapping <- modifyList(mapping, aes(colour = after_stat(level)))
    }
  } else if (type == "contour_filled") {
    stat <- StatFunction2dContourFilled
    geom <- ggplot2::GeomContourFilled
    if (is.null(mapping)) {
      mapping <- aes()
    }
  } else {
    # raster (default)
    if (identical(raster_aes, "fill")) {
      # The scalar field is encoded through fill = after_stat(z) by default;
      # auxiliary mappings must not displace it, and an explicit user fill
      # mapping overrides it.
      if (is.null(mapping)) {
        mapping <- aes(fill = after_stat(z))
      } else if (!("fill" %in% names(mapping))) {
        mapping <- modifyList(mapping, aes(fill = after_stat(z)))
      }
    } else {
      # The alpha default yields to a user-supplied static alpha.
      if ("alpha" %in% names(dots)) {
        mapping <- mapping %||% aes()
      } else {
        default_mapping <- aes(alpha = after_stat(function2d_alpha_rescale(z)))
        if (is.null(mapping)) {
          mapping <- default_mapping
        } else {
          mapping <- modifyList(default_mapping, mapping)
        }
      }
      if (!"fill" %in% names(dots) && is.null(mapping$fill)) dots$fill <- "grey20"
    }
  }

  params <- list(
    fun = fun,
    xlim = xlim,
    ylim = ylim,
    n = n,
    args = args
  )
  params <- c(params, dots)

  if (function_contour) {
    if (!is.null(method)) params$method <- method
    params$input <- input
    params$contour_args <- contour_args
  }
  if (!is.null(bins)) params$bins <- bins
  if (!is.null(binwidth)) params$binwidth <- binwidth
  if (!is.null(breaks)) params$breaks <- breaks

  layer(
    stat = stat,
    geom = geom,
    mapping = mapping,
    data = data,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = params
  )
}


#' @noRd
function2d_alpha_rescale <- function(z) {
  out <- rep(NA_real_, length(z))
  finite <- is.finite(z)
  if (!any(finite)) return(I(out))

  z_min <- min(z[finite])
  z_max <- max(z[finite])
  if (z_max <= z_min) {
    out[finite] <- if (z_max == 0) 0 else 1
  } else {
    out[finite] <- (z[finite] - z_min) / (z_max - z_min)
  }

  I(out)
}


#' @rdname geom_function_2d_1d
#' @export
stat_function_2d_1d <- function(mapping = NULL, data = NULL,
                              geom = GeomFunction2d, position = "identity",
                              ...,
                              na.rm = FALSE,
                              show.legend = NA,
                              inherit.aes = TRUE,
                              fun = NULL,
                              xlim = c(-1, 1),
                              ylim = c(-1, 1),
                              n = 50,
                              args = list()) {

  validate_data_limits(xlim)
  validate_data_limits(ylim, arg = "ylim")

  if (is.null(data) && !is.null(fun)) {
    if (is.null(xlim)) xlim <- c(-1, 1)
    if (is.null(ylim)) ylim <- c(-1, 1)
    data <- data.frame(x = NA_real_, y = NA_real_)
  }

  # The scalar field is encoded through fill = after_stat(z) by default.
  if (is.null(mapping)) {
    mapping <- aes(fill = after_stat(z))
  } else if (!("fill" %in% names(mapping))) {
    mapping <- modifyList(mapping, aes(fill = after_stat(z)))
  }

  # Pass the parameters via `params` only
  layer(
    stat = StatFunction2d,
    geom = geom,
    mapping = mapping,
    data = data,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(
      na.rm = na.rm,
      fun = fun,
      xlim = xlim,
      ylim = ylim,
      n = n,
      args = args,
      ...
    )
  )
}


#' @rdname geom_function_2d_1d
#' @export
StatFunction2d <- ggproto(
  "StatFunction2d",
  Stat,
  # required_aes = character(0), # No required aesthetics to allow flexibility
  default_aes = aes(x = NA, y = NA, fill = "black", alpha = 1),

  setup_params = function(data, params) {
    # Domain requirement surfaces as a build error, not a swallowed
    # computation warning.
    if (!is.null(params$fun) &&
        (is.null(params$xlim) || is.null(params$ylim))) {
      has_xy <- all(c("x", "y") %in% names(data)) &&
        any(is.finite(data$x)) && any(is.finite(data$y))
      if (!has_xy) {
        cli::cli_abort(
          "A function-only scalar-field layer requires finite {.arg xlim} and {.arg ylim} (or mapped {.field x}/{.field y} data) to establish the evaluation domain."
        )
      }
    }
    params
  },

  compute_group = function(data, scales, fun, xlim = NULL, ylim = NULL, n = NULL,
                           args = NULL, ...) {

    if (is.null(fun)) {
      # Precomputed scalar field: pass the mapped data through unchanged so
      # every incoming aesthetic (alpha, colour, group, PANEL, ...) survives
      #.
      if (!all(c("x", "y") %in% names(data))) {
        cli::cli_abort("`stat_function_2d_1d()` requires `x` and `y` aesthetics or a `fun` with `xlim`/`ylim`.")
      }
      if (!any(c("z", "fill", "alpha") %in% names(data))) {
        cli::cli_abort("Precomputed scalar fields require a mapped `z` (or `fill`/`alpha`) aesthetic.")
      }
      return(data)
    }

    if (is.null(n)) n <- 50

    # Omitted limits fall back to the incoming mapped positions, which are
    # already panel-space; explicit limits are data-space.
    has_xy <- all(c("x", "y") %in% names(data)) &&
      any(is.finite(data$x)) && any(is.finite(data$y))
    panel_xlim <- if (is.null(xlim) && has_xy) range(data$x, na.rm = TRUE)
    panel_ylim <- if (is.null(ylim) && has_xy) range(data$y, na.rm = TRUE)

    grid <- resolve_stat_grid_2d(
      scales$x, scales$y, xlim, ylim, n,
      default_panel_limits = c(-1, 1),
      panel_xlim = panel_xlim, panel_ylim = panel_ylim
    )

    args <- args %||% list()
    fun_injected <- function(v) rlang::inject(fun(v, !!!args))
    grid$z <- vectorize(fun_injected)(as.matrix(grid[, c("x_eval", "y_eval")]))
    grid
  }
)

#' @rdname geom_function_2d_1d
#' @export
GeomFunction2d <- ggplot2::ggproto(
  "GeomFunction2d",
  ggplot2::GeomRaster,
  default_aes = ggplot2::aes(fill = "black", alpha = 1)
)

#' @noRd
contour_stat_setup_params <- function(parent, self, data, params, bands) {
  if (is.null(params[["fun"]])) {
    function2d_reject_contour_options(
      params[["method"]], params[["input"]] %||% "point", params[["contour_args"]],
      reason = "precomputed", call = NULL
    )
    # Precomputed x/y/z data delegate to the parent contour stat.
    if (!all(c("x", "y", "z") %in% names(data))) {
      cli::cli_abort(
        "Contour layers require {.arg fun} or mapped {.field x}, {.field y}, and {.field z} aesthetics."
      )
    }
    return(ggproto_parent(parent, self)$setup_params(data, params))
  }
  # Every setting is checked here, before `fun` is called.
  params$input <- function2d_check_input(params[["input"]] %||% "point", call = NULL)
  params$contour_settings <- function2d_contour_settings(
    params[["method"]], params[["n"]], params[["contour_args"]], call = NULL
  )
  function2d_check_break_controls(
    params[["bins"]], params[["binwidth"]], params[["breaks"]], bands = bands, call = NULL
  )
  params$z.range <- NULL
  params
}

#' @noRd
contour_stat_compute_layer <- function(parent, self, data, params, layout,
                                       bands) {
  if (is.null(params[["fun"]])) {
    return(ggproto_parent(parent, self)$compute_layer(data, params, layout))
  }
  # Function contours return finished vertex rows: a second pass through
  # the parent stat would require gridded z values again.
  function2d_contour_layer(
    data, params, layout, bands = bands, dropped_aes = self$dropped_aes
  )
}

#' @rdname geom_function_2d_1d
#' @export
StatFunction2dContour <- ggproto(
  "StatFunction2dContour",
  ggplot2::StatContour,

  required_aes = character(0),
  extra_params = c(
    "na.rm", "fun", "xlim", "ylim", "n", "args",
    "method", "input", "contour_args"
  ),

  setup_params = function(self, data, params) {
    contour_stat_setup_params(
      ggplot2::StatContour, self, data, params, bands = FALSE
    )
  },

  compute_layer = function(self, data, params, layout) {
    contour_stat_compute_layer(
      ggplot2::StatContour, self, data, params, layout, bands = FALSE
    )
  }
)

#' @rdname geom_function_2d_1d
#' @export
StatFunction2dContourFilled <- ggproto(
  "StatFunction2dContourFilled",
  ggplot2::StatContourFilled,

  required_aes = character(0),
  extra_params = c(
    "na.rm", "fun", "xlim", "ylim", "n", "args",
    "method", "input", "contour_args"
  ),

  setup_params = function(self, data, params) {
    contour_stat_setup_params(
      ggplot2::StatContourFilled, self, data, params, bands = TRUE
    )
  },

  compute_layer = function(self, data, params, layout) {
    contour_stat_compute_layer(
      ggplot2::StatContourFilled, self, data, params, layout, bands = TRUE
    )
  }
)
