#' Visualize a complex function
#'
#' `geom_function_complex()` draws a function \eqn{f: \mathbb{C} \to
#' \mathbb{C}} over a rectangle of the complex plane. The axes are the real and
#' imaginary parts of the input. A raster colors every point by the value of
#' the function there (*domain coloring*), and contours trace the curves on
#' which one part of the value is constant.
#'
#' @param mapping Aesthetic mappings, created using `aes()`. Rasters map
#'   `fill = after_stat(value)` by default.
#' @param data Optional data frame. It is only needed to facet, or to infer
#'   omitted limits from mapped positions.
#' @param ... Other arguments passed to the layer, such as `alpha` or
#'   `interpolate` for rasters, and `colour` or `linewidth` for contours.
#' @param position Position adjustment for the layer. Defaults to `"identity"`.
#' @param fun A function that takes a vector of complex numbers and returns one
#'   complex (or real) number for each. A function that only works on one number
#'   at a time is called point by point.
#' @param xlim,ylim Numeric vectors of length 2: the ranges of the real and the
#'   imaginary part. They default to `c(-1, 1)` for a function-only layer.
#' @param n Number of grid points along each axis: one number or `c(nx, ny)`.
#'   Rasters use 400 by default. For contours, supplying `n` requests a regular
#'   grid; see `method`.
#' @param args A named list of additional arguments passed to `fun`.
#' @param type `"raster"` (default) or `"contour"`.
#' @param part For contours, the part of the value whose level curves are
#'   traced: `"mod"` (modulus, the default), `"arg"` (argument), `"re"` (real
#'   part) or `"im"` (imaginary part).
#' @param breaks For contours, the levels to trace, as a numeric vector. By
#'   default `"mod"` uses powers of 2, or of 4, 8, ... for functions that vary a
#'   lot; `"arg"` uses the twelve multiples of \eqn{\pi/6}, in radians; and
#'   `"re"` and `"im"` share one set of evenly spaced levels.
#' @param method,contour_args For contours, how the function is sampled, as in
#'   [geom_function_2d_1d()]. By default the adaptive quadtree of the optional
#'   package \pkg{isobandf} is used if it is installed, with
#'   `contour_args = list(min_depth = 6, max_depth = 8)`, and a regular grid of
#'   129 by 129 points, with a message, if it is not.
#' @param show.legend Logical. Should this layer be included in the legends?
#'   `NA`, the default, includes it if any aesthetics are mapped.
#' @param inherit.aes If `FALSE`, overrides the default aesthetics rather than
#'   combining with them.
#'
#' @section Colors:
#' The fill of a raster is the complex value itself. [scale_fill_complex()]
#' turns it into a color and draws the legend. Add it to the plot to choose
#' another style, such as `scale_fill_complex(style = "phase")`.
#'
#' @section Contours:
#' A level curve is only drawn where the function takes that value. A function
#' with a branch cut, such as [sqrt()] or [log()], jumps there from one value to
#' another, and an ordinary contour algorithm draws a line along the cut for
#' every level in between. Here each point of a contour is first located to high
#' precision, and points at which the function does not have the level are
#' dropped.
#'
#' A curve or pair of curves smaller than the initial search mesh (65 by 65
#' points) can be missed. Increase `min_depth` in `contour_args`, or `n`, to find
#' it.
#'
#' @section Computed variables:
#' These are calculated by the `stat` part of the layer and can be accessed
#' with [ggplot2::after_stat()].
#' \describe{
#'   \item{`after_stat(x)`, `after_stat(y)`}{Position: the real and the
#'   imaginary part of the input.}
#'   \item{`after_stat(value)`}{Rasters: the value of the function, a complex
#'   number.}
#'   \item{`after_stat(mod)`, `after_stat(arg)`, `after_stat(re)`,
#'   `after_stat(im)`}{Rasters: its modulus, argument, real part and imaginary
#'   part.}
#'   \item{`after_stat(level)`}{Contours: the level, in the units of `part`.}
#' }
#'
#' @section Aesthetics:
#' `geom_function_complex()` does not require input aesthetics. Raster layers
#' understand `fill` and `alpha`. Contour layers understand `colour`,
#' `linewidth`, `linetype` and `alpha`.
#'
#' @return A list with a ggplot2 layer and default axis and legend titles.
#'
#' @seealso [scale_fill_complex()] for the colors,
#'   `vignette("complex-functions", package = "ggfunction")` for a tour,
#'   [geom_function_2d_1d()] and [geom_function_2d_2d()] for real functions of
#'   two variables.
#' @export
#'
#' @examples
#' f <- function(z) (z^2 + 1) / (z^2 - 1)
#'
#' # Zeros are black, poles are white, and the hue is the argument
#' ggplot() +
#'   geom_function_complex(fun = f, xlim = c(-2, 2), ylim = c(-2, 2)) +
#'   coord_equal()
#'
#' # Curves of constant modulus and argument cross at right angles
#' ggplot() +
#'   geom_function_complex(fun = f, xlim = c(-2, 2), ylim = c(-2, 2)) +
#'   geom_function_complex(
#'     fun = f, xlim = c(-2, 2), ylim = c(-2, 2),
#'     type = "contour", part = "mod", colour = "white"
#'   ) +
#'   geom_function_complex(
#'     fun = f, xlim = c(-2, 2), ylim = c(-2, 2),
#'     type = "contour", part = "arg"
#'   ) +
#'   coord_equal()
#'
#' # The branch cut of the square root shows in the colors, not as a contour
#' ggplot() +
#'   geom_function_complex(fun = sqrt) +
#'   geom_function_complex(fun = sqrt, type = "contour", part = "im") +
#'   coord_equal()
#'
#' # One part of the value, on an ordinary scale
#' ggplot() +
#'   geom_function_complex(aes(fill = after_stat(re)), fun = exp) +
#'   coord_equal()
#'
#' # Parameters
#' ggplot() +
#'   geom_function_complex(fun = function(z, k) z^k, args = list(k = 5)) +
#'   coord_equal()
geom_function_complex <- function(mapping = NULL, data = NULL,
                                  ...,
                                  position = "identity",
                                  fun,
                                  xlim = NULL,
                                  ylim = NULL,
                                  n = NULL,
                                  args = list(),
                                  type = c("raster", "contour"),
                                  part = c("mod", "arg", "re", "im"),
                                  breaks = NULL,
                                  method = NULL,
                                  contour_args = list(),
                                  show.legend = NA,
                                  inherit.aes = TRUE) {
  type <- rlang::arg_match(type)
  only_contours <- c("part", "breaks", "method", "contour_args")[
    !c(missing(part), is.null(breaks), is.null(method), !length(contour_args))
  ]
  part <- rlang::arg_match(part)
  if (type == "raster" && length(only_contours)) {
    cli::cli_abort(c(
      "{.arg {only_contours}} only appl{?ies/y} to contours.",
      "i" = "Use {.code type = \"contour\"}, or drop {cli::qty(length(only_contours))}{?it/them}."
    ))
  }
  if (!is.function(fun)) cli::cli_abort("{.arg fun} must be a function.")
  args <- validate_named_args(args)
  validate_data_limits(xlim)
  validate_data_limits(ylim, arg = "ylim")

  # A function-only layer gets dummy data to trigger the computation.
  if (is.null(data)) {
    xlim <- xlim %||% c(-1, 1)
    ylim <- ylim %||% c(-1, 1)
    data <- data.frame(x = NA_real_, y = NA_real_)
  }

  params <- list(fun = fun, xlim = xlim, ylim = ylim, n = n, args = args, ...)
  if (type == "raster") {
    if (!is.null(n)) function2d_check_n(n)
    stat <- StatFunctionComplex
    geom <- ggplot2::GeomRaster
  } else {
    complex_contour_settings(method, n, contour_args)
    complex_check_breaks(breaks, part)
    stat <- StatFunctionComplexContour
    geom <- GeomFunctionComplexContour
    params <- c(params, list(
      part = part, breaks = breaks, method = method, contour_args = contour_args
    ))
  }

  list(
    layer(
      stat = stat, geom = geom, mapping = mapping, data = data,
      position = position, show.legend = show.legend, inherit.aes = inherit.aes,
      params = params, layer_class = ComplexColourLayer
    ),
    default_labs_component(
      x = "Re(z)", y = "Im(z)", fill = if (type == "raster") "f(z)"
    )
  )
}

#' @rdname geom_function_complex
#' @format NULL
#' @usage NULL
#' @export
StatFunctionComplex <- ggproto(
  "StatFunctionComplex", Stat,
  required_aes = character(0),
  default_aes = aes(fill = after_stat(value)),

  compute_group = function(data, scales, fun, xlim = NULL, ylim = NULL,
                           n = NULL, args = list()) {
    domain <- function2d_contour_domain(data, scales, xlim, ylim)
    n <- function2d_check_n(n %||% 400L)
    # The middle of each pixel, so that the raster fills the rectangle exactly.
    middle <- function(lim, n) lim[1] + (seq_len(n) - 0.5) * diff(lim) / n
    out <- expand.grid(
      x = middle(domain$x, n[1]), y = middle(domain$y, n[2]),
      KEEP.OUT.ATTRS = FALSE
    )
    out$value <- complex_fun(fun, args)(
      complex(real = domain$inv_x(out$x), imaginary = domain$inv_y(out$y))
    )
    out$mod <- Mod(out$value)
    out$arg <- Arg(out$value)
    out$re <- Re(out$value)
    out$im <- Im(out$value)
    out
  }
)

#' @rdname geom_function_complex
#' @format NULL
#' @usage NULL
#' @export
StatFunctionComplexContour <- ggproto(
  "StatFunctionComplexContour", Stat,
  required_aes = character(0),

  compute_group = function(data, scales, fun, xlim = NULL, ylim = NULL,
                           n = NULL, args = list(), part = "mod", breaks = NULL,
                           method = NULL, contour_args = list()) {
    domain <- function2d_contour_domain(data, scales, xlim, ylim)
    settings <- complex_contour_settings(method, n, contour_args)
    out <- complex_contours(
      complex_fun(fun, args), domain, part, breaks, settings
    )
    if (!nrow(out)) {
      cli::cli_warn(c(
        "No contours were found for {.code part = \"{part}\"}.",
        "i" = "The function may not take the requested levels here."
      ))
      return(out)
    }
    out$group <- paste(data$group[1], out$group, sep = "-")
    out
  }
)

# Contours usually lie on top of a raster that already uses color.
#' @noRd
GeomFunctionComplexContour <- ggproto(
  "GeomFunctionComplexContour", GeomPath,
  default_aes = aes(
    colour = "black", linewidth = 0.3, linetype = 1, alpha = NA, weight = 1
  )
)

#' Make a function of complex vectors that returns one complex number for each.
#'
#' A function written for one number fails on a vector, or returns the wrong
#' number of values. It is then called once for every point, and any error it
#' gives there is its own.
#' @noRd
complex_fun <- function(fun, args = list()) {
  evaluate <- function(z) rlang::inject(fun(z, !!!args))
  function(z) {
    value <- tryCatch(evaluate(z), error = function(cnd) NULL)
    if (length(value) != length(z) || !is.atomic(value)) {
      value <- vapply(z, function(one) {
        out <- evaluate(one)
        if (length(out) != 1L || !(is.complex(out) || is.numeric(out) || is.logical(out))) {
          cli::cli_abort(c(
            "{.arg fun} must return one complex number for each input.",
            "x" = "For one input it returned {.obj_type_friendly {out}}.",
            "i" = "For a function that returns two real numbers, see {.fn geom_function_2d_2d}."
          ), call = NULL)
        }
        as.complex(out)
      }, complex(1))
    } else if (!is.complex(value) && !is.numeric(value) && !is.logical(value)) {
      cli::cli_abort(
        "{.arg fun} must return complex or real numbers, not {.obj_type_friendly {value}}.",
        call = NULL
      )
    }
    as.complex(value)
  }
}
