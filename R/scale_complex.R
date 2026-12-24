# R/scale_complex.R
#
# Colors, scale and legend for complex numbers.
#
# Every style shows the argument as hue. The styles differ in what lightness
# shows. Colors are built in OKLCH, where equal steps in lightness look equal
# whatever the hue. In HSL, the usual choice for domain coloring, yellow looks
# far lighter than blue, which suggests structure the function does not have.

# ---------------------------------------------------------------------------
# OKLCH to sRGB
# ---------------------------------------------------------------------------

#' sRGB channels of OKLCH colors (hue in radians). Outside [0, 1] a screen
#' cannot show the color.
#' @noRd
oklch_to_rgb <- function(L, C, h) {
  a <- C * cos(h)
  b <- C * sin(h)
  l <- (L + 0.3963377774 * a + 0.2158037573 * b)^3
  m <- (L - 0.1055613458 * a - 0.0638541728 * b)^3
  s <- (L - 0.0894841775 * a - 1.2914855480 * b)^3
  linear <- cbind(
    4.0767416621 * l - 3.3077115913 * m + 0.2309699292 * s,
    -1.2684380046 * l + 2.6097574011 * m - 0.3413193965 * s,
    -0.0041960863 * l - 0.7034186147 * m + 1.7076147010 * s
  )
  ifelse(
    linear <= 0.0031308, 12.92 * linear,
    1.055 * pmax(linear, 0)^(1 / 2.4) - 0.055
  )
}

#' The most chroma to use at each lightness.
#'
#' Screens can show vivid dark blues and vivid light yellows, but no vivid dark
#' cyans. Taking for every hue what it can show would make some hues fade before
#' others, and the edge between them would look like a feature of the function.
#' The two lines are what every hue can show in dark and in light colors; the
#' curve is a smooth one below both.
#' @noRd
complex_chroma <- function(L) {
  ((0.168 * L)^-6 + (0.47 * (1 - L))^-6)^(-1 / 6)
}

# ---------------------------------------------------------------------------
# Styles
# ---------------------------------------------------------------------------

# Positive real numbers are red, as is usual in domain coloring.
#' @noRd
complex_hue_origin <- 25 * pi / 180

# One turn of the argument is cut into this many tiles and default contours.
#' @noRd
complex_phase_steps <- 12L

#' Position within the current step, in [0, 1).
#' @noRd
fractional_part <- function(x) x - floor(x)

# Each style gives the lightness from the modulus and the argument. `wheel` says
# how the legend spreads the modulus from its center to its rim: over all of
# [0, Inf], over a few doublings, or not at all.
#' @noRd
complex_styles <- list(
  modulus = list(
    wheel = "all",
    lightness = function(mod, arg) {
      0.12 + 0.86 * sqrt(ifelse(is.infinite(mod), 1, mod / (1 + mod)))
    }
  ),
  phase = list(
    wheel = "none",
    lightness = function(mod, arg) rep(0.76, length(mod))
  ),
  bands = list(
    wheel = "doublings",
    lightness = function(mod, arg) 0.62 + 0.20 * fractional_part(log2(mod))
  ),
  tiles = list(
    wheel = "doublings",
    lightness = function(mod, arg) {
      turn <- arg / (2 * pi) * complex_phase_steps
      0.58 + 0.12 * fractional_part(log2(mod)) + 0.12 * fractional_part(turn)
    }
  )
)

#' Colors of complex numbers in one style; `NA` where the style says nothing.
#'
#' Zero and infinity have no argument. `"modulus"` still has a color for them,
#' its darkest and its lightest; the other styles do not.
#' @noRd
complex_colours <- function(value, style = "modulus") {
  spec <- complex_styles[[style]]
  mod <- Mod(value)
  arg <- Arg(value)
  end <- !is.na(mod) & (mod == 0 | is.infinite(mod))
  arg[end] <- 0
  known <- !is.na(mod) & !is.na(arg) & !(end & style != "modulus")
  out <- rep(NA_character_, length(value))
  if (any(known)) {
    light <- spec$lightness(mod[known], arg[known])
    rgb <- oklch_to_rgb(
      light, complex_chroma(light), arg[known] + complex_hue_origin
    )
    rgb <- pmin(pmax(rgb, 0), 1)
    out[known] <- grDevices::rgb(rgb[, 1], rgb[, 2], rgb[, 3])
  }
  out
}

# ---------------------------------------------------------------------------
# Scale
# ---------------------------------------------------------------------------

#' Color scales for complex numbers
#'
#' These scales turn complex numbers into colors. The hue always shows the
#' argument (phase): red for positive real numbers, then yellow, green, cyan
#' (negative real numbers), blue and magenta as the argument grows. `style` says
#' what the lightness shows. [geom_function_complex()] uses
#' `scale_fill_complex()` by default, and so does any layer with a complex
#' variable mapped to `fill` or `colour` once \pkg{ggfunction} is attached.
#'
#' @section Styles:
#' \describe{
#'   \item{`"modulus"`}{(default) Lightness grows with the modulus. Zeros are
#'   black and poles are white.}
#'   \item{`"phase"`}{Lightness is constant, so only the argument is shown.
#'   Zeros and poles are the points where all hues meet: counterclockwise the
#'   hues run in the order of the legend around a zero, and backwards around a
#'   pole.}
#'   \item{`"bands"`}{Lightness starts again at every doubling of the modulus,
#'   and grows with the modulus in between. The edges are curves of constant
#'   modulus.}
#'   \item{`"tiles"`}{Lightness starts again at every doubling of the modulus
#'   and at every twelfth of a turn of the argument. The edges cross at right
#'   angles wherever the function is analytic with a nonzero derivative.}
#' }
#'
#' Colors are chosen in the OKLCH color space, in which lightness means the
#' same for every hue, and all hues are equally vivid.
#'
#' @param name The title of the legend. By default it is taken from the plot's
#'   labels.
#' @param style What lightness shows: `"modulus"`, `"phase"`, `"bands"` or
#'   `"tiles"`. See Styles.
#' @param palette A function that takes a vector of complex numbers and returns
#'   a vector of colors. It replaces `style`. It is never given missing values,
#'   and it is given every infinite value as `complex(real = Inf, imaginary = 0)`.
#' @param na.value The color of missing values, and of zeros and infinite
#'   values in styles other than `"modulus"`, since these have no argument.
#' @param guide The legend, [guide_complex()] by default, or `"none"`.
#' @param ... Other arguments passed to [ggplot2::continuous_scale()].
#'
#' @return A ggplot2 scale.
#' @seealso [geom_function_complex()], and
#'   `vignette("complex-functions", package = "ggfunction")` for a comparison of
#'   the styles.
#' @export
#'
#' @examples
#' f <- function(z) (z^2 + 1) / (z^2 - 1)
#' p <- ggplot() +
#'   geom_function_complex(fun = f, xlim = c(-2, 2), ylim = c(-2, 2)) +
#'   coord_equal()
#'
#' p
#' p + scale_fill_complex(style = "phase")
#' p + scale_fill_complex(style = "bands")
#' p + scale_fill_complex(style = "tiles")
#'
#' # Any function from complex numbers to colors
#' p + scale_fill_complex(
#'   palette = function(z) ifelse(Im(z) > 0, "grey20", "grey90")
#' )
#'
#' # Complex data
#' roots <- data.frame(z = exp(2i * pi * (0:11) / 12))
#' ggplot(roots, aes(Re(z), Im(z), colour = z)) +
#'   geom_point(size = 6) +
#'   coord_equal()
scale_fill_complex <- function(name = ggplot2::waiver(),
                               style = c("modulus", "phase", "bands", "tiles"),
                               palette = NULL, na.value = "grey50",
                               guide = guide_complex(), ...) {
  complex_scale("fill", name, rlang::arg_match(style), palette, na.value, guide, ...)
}

#' @rdname scale_fill_complex
#' @export
scale_colour_complex <- function(name = ggplot2::waiver(),
                                 style = c("modulus", "phase", "bands", "tiles"),
                                 palette = NULL, na.value = "grey50",
                                 guide = guide_complex(), ...) {
  complex_scale("colour", name, rlang::arg_match(style), palette, na.value, guide, ...)
}

#' @rdname scale_fill_complex
#' @export
#' @usage NULL
scale_color_complex <- scale_colour_complex

#' @noRd
complex_scale <- function(aesthetic, name, style, palette, na.value, guide, ...,
                          call = rlang::caller_call()) {
  if (is.null(palette)) {
    force(style)
    palette <- function(value) complex_colours(value, style)
    wheel <- complex_styles[[style]]$wheel
  } else {
    if (!is.function(palette)) {
      cli::cli_abort("{.arg palette} must be a function.", call = call)
    }
    wheel <- "all"
  }
  scale <- ggplot2::continuous_scale(
    aesthetics = aesthetic, palette = palette, name = name,
    na.value = na.value, guide = guide, super = ScaleComplex, call = call, ...
  )
  scale$wheel <- wheel
  scale
}

# Complex numbers have no order, so there is no range to train and there are no
# breaks. The dummy range only tells ggplot2 that the scale has seen data.
#' @noRd
ScaleComplex <- ggproto(
  "ScaleComplex", ggplot2::ScaleContinuous,
  wheel = "all",
  train = function(self, x) {
    if (!length(x)) return()
    if (!is.complex(x) && !is.numeric(x) && !is.logical(x)) {
      cli::cli_abort(
        "A complex color scale needs complex or numeric values, not {.obj_type_friendly {x}}.",
        call = self$call
      )
    }
    self$range$train(c(0, 1))
  },
  transform = function(self, x) x,
  map = function(self, x, limits = NULL) {
    x <- as.complex(x)
    # 1 / 0i is Inf+NaNi or NaN+NaNi. Infinity is one number in the plane.
    x[is.infinite(Mod(x))] <- complex(real = Inf, imaginary = 0)
    known <- !is.na(x)
    colours <- rep(NA_character_, length(x))
    if (any(known)) colours[known] <- self$palette(x[known])
    colours[is.na(colours)] <- self$na.value
    colours
  },
  get_limits = function(self) c(0, 1),
  get_breaks = function(self, limits = NULL) NULL,
  get_labels = function(self, breaks = NULL) NULL
)

#' @exportS3Method ggplot2::scale_type
scale_type.complex <- function(x) "complex"

# ---------------------------------------------------------------------------
# Legend
# ---------------------------------------------------------------------------

#' Color wheel legend for complex numbers
#'
#' Draws the legend of [scale_fill_complex()] and [scale_colour_complex()]: a
#' disc of complex numbers. The angle is the argument and the distance from the
#' center is the modulus, with its scale below the disc. For styles that repeat
#' at every doubling of the modulus, the disc shows a few doublings.
#'
#' @param title The title of the legend. By default it is taken from the scale.
#' @param size The diameter of the disc, as a [grid::unit()]. The default is
#'   five times the theme's `legend.key.width`, the length of a color bar.
#' @param theme A [ggplot2::theme()] for this legend only.
#' @param position Where to put the legend: `"top"`, `"right"`, `"bottom"`,
#'   `"left"` or `"inside"`. By default the theme decides.
#' @param order A whole number less than 99 that orders several legends.
#'
#' @return A guide object, for the `guide` argument of a scale or for
#'   [ggplot2::guides()].
#' @export
#'
#' @examples
#' p <- ggplot() +
#'   geom_function_complex(fun = function(z) z^2) +
#'   coord_equal()
#'
#' p + guides(fill = guide_complex(title = "Square", size = grid::unit(4, "cm")))
guide_complex <- function(title = ggplot2::waiver(), size = NULL, theme = NULL,
                          position = NULL, order = 0) {
  if (!is.null(size) && !grid::is.unit(size)) {
    cli::cli_abort("{.arg size} must be a {.fn grid::unit}.")
  }
  ggplot2::new_guide(
    title = title, size = size, theme = theme, position = position,
    order = order, available_aes = c("fill", "colour"), name = "complex",
    super = GuideComplex
  )
}

# ggplot2's custom guide draws the frame, title and background around any
# drawing. It cannot belong to a scale, and `guides()` sets aside whatever
# inherits from it, so only its drawing is borrowed. `show.legend = FALSE` is
# handled as in the ordinary legend.
#' @noRd
GuideComplex <- ggproto(
  "GuideComplex", ggplot2::Guide,
  params = c(
    ggplot2::GuideCustom$params,
    list(size = NULL, key = NULL, decor = NULL)
  ),
  elements = ggplot2::GuideCustom$elements,
  available_aes = c("fill", "colour"),
  hashables = rlang::exprs(title, decor$image),

  extract_key = function(scale, aesthetic, ...) {
    if (scale$is_empty()) return(NULL)
    stats::setNames(data.frame(NA), aesthetic)
  },

  extract_decor = function(scale, ...) {
    complex_wheel(scale$wheel %||% "all", function(x) scale$map(x))
  },

  extract_params = function(scale, params, title = ggplot2::waiver(), ...) {
    params$title <- scale$make_title(params$title, scale$name, title)
    params
  },

  process_layers = function(self, params, layers, data = NULL, theme = NULL) {
    ggproto_parent(ggplot2::GuideLegend, self)$process_layers(
      params, layers, data, theme
    )
  },

  draw = function(self, theme, position = NULL, direction = NULL,
                  params = self$params) {
    full <- if (is.null(params$theme)) theme else theme + params$theme
    size <- params$size %||% (5 * ggplot2::calc_element("legend.key.width", full))
    text <- ggplot2::calc_element("legend.text", full)
    drawn <- complex_wheel_grob(params$decor, size, text)
    params[names(drawn)] <- drawn
    ggproto_parent(ggplot2::GuideCustom, self)$draw(
      theme, position = position, direction = direction, params = params
    )
  }
)

#' The disc as a color matrix, with its modulus ticks in units of the radius.
#' @noRd
complex_wheel <- function(wheel, map, n = 181L) {
  doublings <- 2
  at <- seq(-1, 1, length.out = n)
  grid <- expand.grid(x = at, y = rev(at))
  radius <- sqrt(grid$x^2 + grid$y^2)
  # A little past the rim, so that the outline covers the pixelated edge.
  inside <- radius <= 1 + 1.5 / n
  r <- pmin(radius, 1)
  mod <- switch(wheel,
    all = ifelse(r >= 1, Inf, r / (1 - r)),
    doublings = 2^(doublings * (2 * pmin(r, 1 - 1e-9) - 1)),
    none = rep(1, length(r))
  )
  value <- complex(modulus = mod, argument = atan2(grid$y, grid$x))
  value[is.infinite(mod)] <- complex(real = Inf, imaginary = 0)
  image <- rep(NA_character_, length(r))
  image[inside] <- map(value[inside])
  ticks <- switch(wheel,
    all = list(at = c(0, 0.5, 1), label = expression(0, 1, infinity)),
    doublings = list(at = c(0, 0.5, 1), label = expression(1/4, 1, 4)),
    none = NULL
  )
  list(image = matrix(image, n, n, byrow = TRUE), ticks = ticks)
}

#' Draw the disc, the argument around it and the modulus below it.
#' @return `list(grob, width, height)`, as ggplot2's custom guide needs.
#' @noRd
complex_wheel_grob <- function(decor, size, text) {
  cm <- function(x, convert = grid::convertWidth) {
    convert(x, "cm", valueOnly = TRUE)
  }
  gp <- grid::gpar(
    col = text$colour, fontsize = text$size, fontfamily = text$family,
    fontface = text$face, lineheight = text$lineheight
  )
  pen <- grid::gpar(col = text$colour, lwd = 0.5)
  d <- cm(size)
  line <- cm(grid::unit(text$size, "pt"))
  gap <- 0.35 * line
  measure <- function(label) cm(grid::grobWidth(grid::textGrob(label, gp = gp)))
  left <- measure(expression(pi))
  right <- measure("0")

  ticks <- decor$ticks
  below <- if (is.null(ticks)) 0 else 2.6 * line
  # The last tick label is centered on the rim.
  width <- left + right + 2 * gap + d
  height <- d + 2 * (1.35 * line + gap) + below
  cx <- left + gap + d / 2
  cy <- below + 1.35 * line + gap + d / 2
  u <- function(x) grid::unit(x, "cm")
  label <- function(text, x, y, just = "centre") {
    grid::textGrob(text, u(x), u(y), just = just, gp = gp)
  }

  out <- list(
    grid::rasterGrob(decor$image, u(cx), u(cy), u(d), u(d), interpolate = TRUE),
    grid::circleGrob(u(cx), u(cy), u(d / 2), gp = grid::gpar(
      col = text$colour, fill = NA, lwd = 1
    )),
    label("0", cx + d / 2 + gap, cy, "left"),
    label(expression(pi / 2), cx, cy + d / 2 + gap, "bottom"),
    label(expression(pi), cx - d / 2 - gap, cy, "right"),
    label(expression(-pi / 2), cx, cy - d / 2 - gap, "top")
  )
  if (!is.null(ticks)) {
    x <- cx + ticks$at * d / 2
    # The infinity sign of most fonts is hard to read at the size of digits.
    ticks_gp <- gp
    ticks_gp$cex <- ifelse(as.character(ticks$label) == "infinity", 1.4, 1)
    y <- below - 0.5 * line
    out <- c(out, list(
      grid::segmentsGrob(u(cx), u(y), u(cx + d / 2), u(y), gp = pen),
      grid::segmentsGrob(u(x), u(y), u(x), u(y - 0.25 * line), gp = pen),
      grid::textGrob(ticks$label, u(x), u(y - 0.5 * line), just = "top", gp = ticks_gp),
      label("modulus", cx - gap, y, "right")
    ))
  }
  list(
    grob = do.call(grid::grobTree, out),
    width = u(width), height = u(height)
  )
}
