# --- colors ----------------------------------------------------------------

oklch <- function(colours) farver::decode_colour(colours, to = "oklch")

angle_off <- function(degrees) abs((degrees + 180) %% 360 - 180)

test_that("hue is the argument in every style", {
  skip_if_not_installed("farver")
  arg <- seq(-3.1, 3.1, by = 0.1)
  for (style in names(complex_styles)) {
    for (mod in c(0.3, 1.1, 5)) {
      col <- oklch(complex_colours(complex(modulus = mod, argument = arg), style))
      expect_lt(max(angle_off(col[, 3] - (25 + arg * 180 / pi))), 3)
    }
  }
})

test_that("lightness says what each style promises", {
  skip_if_not_installed("farver")
  mod <- 2^seq(-6, 6, by = 0.25) * 1.001
  light <- function(mod, arg, style) {
    oklch(complex_colours(complex(modulus = mod, argument = arg), style))[, 1]
  }
  args <- c(-2.8, -1.2, 0.3, 1.9)

  modulus <- sapply(args, function(a) light(mod, a, "modulus"))
  # Colors have 256 steps, so very close ones may be equal.
  expect_true(all(diff(modulus) >= 0))
  expect_true(all(diff(modulus[seq(1, length(mod), by = 8), ]) > 0))
  expect_lt(max(apply(modulus, 1, function(x) diff(range(x)))), 0.01)

  phase <- sapply(args, function(a) light(mod, a, "phase"))
  expect_lt(diff(range(phase)), 0.01)

  # One doubling of the modulus: the same color again, and a rise in between.
  for (style in c("bands", "tiles")) {
    z <- complex(modulus = 1.3, argument = args)
    expect_equal(complex_colours(z, style), complex_colours(4 * z, style))
    expect_gt(light(1.99, 0.1, style), light(1.01, 0.1, style) + 0.1)
    expect_gt(light(1.99, 0.1, style), light(2.01, 0.1, style) + 0.1)
  }
  # Twelfths of a turn show only in the tiles.
  a <- pi / 6 + c(-0.01, 0.01)
  expect_lt(abs(diff(light(1.2, a, "bands"))), 0.01)
  expect_lt(diff(light(1.2, a, "tiles")), -0.1)
})

test_that("every color can be shown, so none is cut off", {
  for (style in names(complex_styles)) {
    z <- expand.grid(mod = 2^seq(-12, 12, by = 0.1), arg = seq(-pi, pi, length.out = 90))
    L <- complex_styles[[style]]$lightness(z$mod, z$arg)
    rgb <- oklch_to_rgb(L, complex_chroma(L), z$arg)
    expect_gt(min(rgb), -0.005)
    expect_lt(max(rgb), 1.005)
  }
})

test_that("zeros, poles and missing values have the documented colors", {
  z <- c(0i, complex(real = Inf, imaginary = 0), 1 / 0i, NA)
  modulus <- grDevices::col2rgb(complex_colours(z[1:3], "modulus"))
  expect_lt(max(modulus[, 1]), 25)
  expect_gt(min(modulus[, 2:3]), 240)
  expect_true(is.na(complex_colours(z[4], "modulus")))
  for (style in c("phase", "bands", "tiles")) {
    expect_true(all(is.na(complex_colours(z, style))))
  }
  expect_identical(complex_colours(complex()), character())
})

# --- scale ------------------------------------------------------------------

test_that("a complex variable finds its scale", {
  z <- data.frame(z = c(1, 1i, -1, -1i))
  p <- ggplot(z, aes(Re(z), Im(z), colour = z, fill = z)) + geom_point(shape = 21)
  expect_no_message(d <- ggplot_build(p)$data[[1]])
  expect_equal(d$colour, complex_colours(z$z))
  expect_equal(d$fill, complex_colours(z$z))
})

test_that("the scale takes a style, a palette, real numbers and a missing color", {
  z <- data.frame(x = 1:4, z = c(1, 1i, 0, NA))
  fill <- function(...) {
    ggplot_build(ggplot(z, aes(x, 1, fill = z)) + geom_tile() + scale_fill_complex(...))$data[[1]]$fill
  }
  expect_equal(fill(style = "phase")[1:2], complex_colours(z$z[1:2], "phase"))
  expect_equal(fill(style = "phase", na.value = "pink")[3:4], c("pink", "pink"))
  expect_equal(fill()[4], "grey50")
  expect_equal(
    fill(palette = function(v) ifelse(Im(v) > 0, "red", "blue"))[1:3],
    c("blue", "red", "blue")
  )
  # hsv() stops at missing values, so a palette must not be given any.
  seen <- NULL
  ScaleOnly <- scale_fill_complex(palette = function(v) {
    seen <<- v
    grDevices::hsv((Arg(v) / (2 * pi)) %% 1)
  }, na.value = "pink")
  expect_equal(ScaleOnly$map(c(1, NA, 1 / 0, -Inf))[c(1, 2)], c("#FF0000", "pink"))
  expect_equal(seen, complex(real = c(1, Inf, Inf), imaginary = 0))

  real <- data.frame(x = 1:3, v = c(-1, 0.5, 2))
  d <- ggplot_build(ggplot(real, aes(x, 1, colour = v)) + geom_point() + scale_color_complex())$data[[1]]
  expect_equal(d$colour, complex_colours(as.complex(real$v)))

  expect_error(scale_fill_complex(style = "rainbow"), "style")
  expect_error(scale_fill_complex(palette = "red"), "function")
  expect_error(
    ggplot_build(ggplot(real, aes(x, 1, colour = letters[x])) + geom_point() + scale_colour_complex()),
    "complex or numeric"
  )
})

# --- legend -----------------------------------------------------------------

legends <- function(plot) {
  gt <- ggplotGrob(plot)
  boxes <- gt$grobs[grepl("^guide-box", gt$layout$name)]
  boxes[!vapply(boxes, inherits, logical(1), "zeroGrob")]
}

labels_in <- function(grob) {
  out <- if (inherits(grob, "text")) as.character(grob$label)
  children <- c(grob$children, grob$grobs)
  c(out, unlist(lapply(children, labels_in)))
}

test_that("the legend is a wheel with the argument and the modulus", {
  p <- ggplot() + geom_function_complex(fun = function(z) z, n = 5)
  shown <- labels_in(legends(p)[[1]])
  expect_true(all(c("f(z)", "0", "pi/2", "pi", "-pi/2", "infinity", "modulus") %in% shown))

  phase <- labels_in(legends(p + scale_fill_complex("w", style = "phase"))[[1]])
  expect_true(all(c("w", "pi") %in% phase))
  expect_false("modulus" %in% phase)
  expect_true("1/4" %in% labels_in(legends(p + scale_fill_complex(style = "bands"))[[1]]))
  expect_true("Title" %in% labels_in(legends(
    p + guides(fill = guide_complex("Title", size = grid::unit(2, "cm")))
  )[[1]]))
})

test_that("the legend can be hidden, moved and resized", {
  f <- function(z) z
  p <- ggplot() + geom_function_complex(fun = f, n = 5)
  expect_length(legends(p), 1)
  expect_length(legends(p + scale_fill_complex(guide = "none")), 0)
  expect_length(legends(p + theme(legend.position = "none")), 0)
  expect_length(legends(p + theme(legend.position = "bottom")), 1)
  expect_length(legends(ggplot() + geom_function_complex(fun = f, n = 5, show.legend = FALSE)), 0)
  expect_error(guide_complex(size = 3), "unit")

  text <- calc_element("legend.text", theme_grey())
  decor <- complex_wheel("all", function(v) complex_colours(v))
  wide <- function(cm) {
    grob <- complex_wheel_grob(decor, grid::unit(cm, "cm"), text)
    grid::convertWidth(grob$width, "cm", valueOnly = TRUE)
  }
  expect_equal(wide(5) - wide(3), 2)
})

test_that("the wheel shows each number where the labels say it is", {
  seen <- NULL
  wheel <- complex_wheel("all", function(v) {
    seen <<- c(seen, v)
    sprintf("%.2f/%.2f", pmin(Mod(v), 99), Arg(v))
  }, n = 41L)
  at <- function(row, col) as.numeric(strsplit(wheel$image[row, col], "/")[[1]])
  # Halfway from the center: right, top, left, bottom.
  expect_equal(at(21, 31), c(1, 0))
  expect_equal(at(11, 21), c(1, 1.57))
  expect_equal(at(21, 11), c(1, 3.14))
  expect_equal(at(31, 21), c(1, -1.57))
  expect_equal(at(21, 21)[1], 0)
  expect_equal(at(21, 41)[1], 99)
  expect_true(is.na(wheel$image[1, 1]))

  doublings <- complex_wheel("doublings", function(v) sprintf("%.3f", Mod(v)), n = 41L)
  expect_equal(doublings$image[21, c(21, 31, 41)], c("0.250", "1.000", "4.000"))
})
