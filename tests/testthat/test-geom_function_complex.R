f_rational <- function(z) (z^2 + 1) / (z^2 - 1)

complex_data <- function(...) {
  suppressMessages(ggplot_build(ggplot() + geom_function_complex(...))$data[[1]])
}

# --- raster -----------------------------------------------------------------

test_that("the raster holds the value of the function at the middle of each pixel", {
  d <- complex_data(fun = f_rational, xlim = c(-2, 2), ylim = c(0, 1), n = c(8, 5))
  expect_equal(nrow(d), 40)
  expect_equal(sort(unique(d$x)), seq(-1.75, 1.75, by = 0.5))
  expect_equal(sort(unique(d$y)), seq(0.1, 0.9, by = 0.2))
  z <- complex(real = d$x, imaginary = d$y)
  expect_equal(d$value, f_rational(z))
  expect_equal(d$mod, Mod(d$value))
  expect_equal(d$arg, Arg(d$value))
  expect_equal(d$re, Re(d$value))
  expect_equal(d$im, Im(d$value))
  expect_equal(d$fill, complex_colours(f_rational(z)))
  # The pixels fill the rectangle and no more.
  expect_equal(c(min(d$xmin), max(d$xmax), min(d$ymin), max(d$ymax)), c(-2, 2, 0, 1))
})

test_that("functions of one number at a time, constants and parameters work", {
  vectorized <- complex_data(fun = function(z) z^2, n = 6)$value
  one <- function(z) if (Re(z) > 5) 0 else z^2
  expect_equal(complex_data(fun = one, n = 6)$value, vectorized)
  loop <- function(z, k) {
    out <- 1
    for (i in seq_len(k)) out <- out * z[1]
    out
  }
  expect_equal(complex_data(fun = loop, args = list(k = 2), n = 6)$value, vectorized)
  expect_equal(unique(complex_data(fun = function(z) 1, n = 6)$value), 1 + 0i)
  expect_equal(complex_data(fun = Re, n = 6)$value, as.complex(complex_data(fun = identity, n = 6)$x))
})

test_that("a function that does not return complex numbers says so", {
  expect_error(complex_fun(function(z) c(Re(z), Im(z)))(c(1i, 2, 3)), "one complex number")
  expect_error(complex_fun(function(z) "a")(1i), "complex")
  expect_error(complex_fun(function(z) stop("my own error"))(c(1i, 2)), "my own error")
  expect_error(geom_function_complex(fun = "sin"), "function")
})

test_that("limits default to the unit square, the data, or the arguments", {
  span <- function(d) c(min(d$xmin), max(d$xmax), min(d$ymin), max(d$ymax))
  expect_equal(span(complex_data(fun = identity, n = 4)), c(-1, 1, -1, 1))
  pts <- data.frame(a = c(0, 3), b = c(1, 5))
  expect_equal(span(complex_data(aes(a, b), pts, fun = identity, n = 4)), c(0, 3, 1, 5))
  expect_error(geom_function_complex(fun = identity, xlim = c(1, 0)), "xlim")
  expect_error(geom_function_complex(fun = identity, n = 1), "at least 2")
})

test_that("a transformed axis moves the picture, not the values", {
  p <- ggplot() + geom_function_complex(fun = identity, xlim = c(1, 100), ylim = c(-1, 1), n = 10)
  d <- ggplot_build(p + scale_x_log10())$data[[1]]
  expect_equal(range(d$x), c(0.1, 1.9))
  expect_equal(d$value, complex(real = 10^d$x, imaginary = d$y))
  d <- ggplot_build(p + scale_y_reverse())$data[[1]]
  expect_equal(Im(d$value), -d$y)
})

test_that("plots work without attaching the package, and take another scale quietly", {
  p <- ggplot(environment = new.env(parent = emptyenv())) +
    geom_function_complex(fun = identity, n = 4)
  expect_no_message(d <- ggplot_build(p)$data[[1]])
  expect_equal(d$fill, complex_colours(d$value))

  expect_no_message(q <- p + scale_fill_complex(style = "phase"))
  expect_equal(ggplot_build(q)$data[[1]]$fill, complex_colours(d$value, "phase"))
  expect_s3_class(ggplotGrob(q), "gtable")
})

test_that("one part of the value can be mapped to an ordinary scale", {
  d <- ggplot_build(
    ggplot() + geom_function_complex(aes(fill = after_stat(re)), fun = exp, n = 5) +
      scale_fill_gradient(low = "white", high = "black")
  )$data[[1]]
  expect_equal(d$fill[which.min(d$re)], "#FFFFFF")
  expect_equal(d$fill[which.max(d$re)], "#000000")
})

test_that("axis and legend titles are set and can be replaced", {
  p <- ggplot() + geom_function_complex(fun = identity, n = 4)
  expect_equal(unname(plot_axis_titles(p)), c("Re(z)", "Im(z)"))
  expect_equal(p$labels$fill, "f(z)")
  expect_equal(unname(plot_axis_titles(p + labs(x = "a", y = "b"))), c("a", "b"))
})

# --- contours ---------------------------------------------------------------

part_value <- list(mod = Mod, arg = Arg, re = Re, im = Im)

curve_length <- function(d) {
  same <- d$group[-1] == d$group[-nrow(d)]
  sum(sqrt(diff(d$x)^2 + diff(d$y)^2)[same])
}

contour_methods <- function() {
  c(if (isobandf_installed()) "quadtree", "grid")
}

contours <- function(..., method = NULL) {
  complex_data(..., type = "contour", method = method)
}

test_that("every point of a contour has its level", {
  # A window whose sampling points miss the zeros and poles, and one that has them.
  windows <- list(list(c(-1.83, 2.11), c(-1.57, 1.92)), list(c(-2, 2), c(-2, 2)))
  for (method in contour_methods()) for (w in windows) {
    for (f in list(f_rational, sqrt, log, function(z) z^(0.3 + 0.5i))) {
      for (part in names(part_value)) {
        d <- contours(fun = f, part = part, xlim = w[[1]], ylim = w[[2]], method = method)
        expect_gt(nrow(d), 0)
        value <- f(complex(real = d$x, imaginary = d$y))
        off <- part_value[[part]](value) - d$level
        if (part == "arg") {
          off <- wrap_angle(off)
          # Curves of every level meet at a zero or a pole, and a curve may end
          # one step beyond it, on the curve of the opposite level.
          off[complex_is_end(value)] <- 0
          end <- !duplicated(d$group) | !duplicated(d$group, fromLast = TRUE)
          beyond <- end & abs(off) > pi - 2e-3
          expect_lt(sum(beyond), 0.1 * nrow(d))
          off[beyond] <- 0
        }
        if (part == "mod") off <- off / d$level
        expect_lt(max(abs(off)), 2e-3, label = paste(method, part))
      }
    }
  }
})

test_that("contours are complete", {
  ray <- function(angle) 2 / pmax(abs(cos(angle)), abs(sin(angle)))
  square <- list(xlim = c(-2, 2), ylim = c(-2, 2))
  for (method in contour_methods()) {
    # arg(z^2) = theta on two opposite rays, for each of twelve angles.
    d <- do.call(contours, c(list(fun = function(z) z^2, part = "arg", method = method), square))
    expect_equal(curve_length(d), sum(ray((1:12) * pi / 12), ray((1:12) * pi / 12 + pi)), tolerance = 1e-3)
    d <- do.call(contours, c(list(fun = function(z) z^2, breaks = c(0.25, 1, 2.25), method = method), square))
    expect_equal(curve_length(d), 2 * pi * (0.5 + 1 + 1.5), tolerance = 1e-3)
    # Re(1/z) = c is a circle through the pole with diameter 1/c.
    d <- do.call(contours, c(list(fun = function(z) 1 / z, part = "re", breaks = c(-1, 1), method = method), square))
    expect_equal(curve_length(d), 2 * pi, tolerance = 0.03)
  }
})

test_that("no contour follows a branch cut", {
  on_cut <- function(d) sum(d$x < -0.05 & abs(d$y) < 1e-6)
  for (method in contour_methods()) {
    # sqrt() jumps from argument pi/2 to -pi/2 there; 0 lies in between.
    d <- contours(fun = sqrt, part = "arg", breaks = 0, method = method)
    expect_equal(on_cut(d), 0)
    expect_equal(curve_length(d), 1, tolerance = 0.02)
    d <- contours(fun = log, part = "im", breaks = c(-1, 0, 1), method = method)
    expect_equal(on_cut(d), 0)
  }
})

test_that("the argument gives the requested levels and no others", {
  for (method in contour_methods()) {
    d <- contours(fun = identity, part = "arg", breaks = pi / 4, method = method)
    expect_equal(unique(d$level), pi / 4)
    expect_true(all(d$x > -1e-3))
    # Angles are taken around the circle, and opposite ones are both found.
    d <- contours(fun = identity, part = "arg", breaks = c(pi, 0, 2 * pi), method = method)
    expect_setequal(round(unique(d$level), 6), round(c(0, pi), 6))
    expect_equal(range(d$x), c(-1, 1))
  }
  expect_equal(wrap_angle(c(0, pi, -pi, 3 * pi, 2 * pi, -0.5)), c(0, pi, pi, pi, 0, -0.5))
})

test_that("default levels suit the part", {
  domain <- list(x = c(-1, 1), y = c(-1, 1), inv_x = identity, inv_y = identity)
  auto <- function(f, part) complex_default_breaks(complex_fun(f), domain, part)
  expect_equal(sort(auto(identity, "arg")), (-5:6) * pi / 6)
  expect_true(all(log2(auto(f_rational, "mod")) %% 1 == 0))
  # A function that spans many doublings gets wider steps, not more lines.
  wide <- auto(function(z) exp(40 * z), "mod")
  expect_lt(length(wide), 16)
  expect_gt(log2(wide[2] / wide[1]), 5)
  expect_equal(auto(identity, "re"), auto(identity, "im"))
  # A pole does not stretch the levels.
  expect_lt(max(abs(auto(function(z) 1 / z, "re"))), 20)
})

test_that("contours are black lines that take aesthetics", {
  d <- contours(fun = identity)
  expect_equal(unique(d$colour), "black")
  d <- contours(fun = identity, colour = "white", linewidth = 1)
  expect_equal(unique(d$colour), "white")
  d <- contours(aes(colour = after_stat(level)), fun = identity, breaks = c(0.25, 0.5))
  expect_length(unique(d$colour), 2)
})

test_that("contours without isobandf use a finer grid than real fields", {
  local_mocked_bindings(isobandf_installed = function() FALSE)
  rlang::reset_message_verbosity("ggfunction_isobandf")
  expect_message(
    d <- ggplot_build(ggplot() + geom_function_complex(fun = f_rational, type = "contour"))$data[[1]],
    "129 x 129"
  )
  rlang::reset_message_verbosity("ggfunction_isobandf")
  expect_equal(d, contours(fun = f_rational, method = "grid"))
})

test_that("contour options are checked", {
  expect_error(geom_function_complex(fun = identity, part = "arg"), "only applies to contours")
  expect_error(geom_function_complex(fun = identity, breaks = 1, method = "grid"), "only apply to contours")
  contour <- function(...) geom_function_complex(fun = identity, type = "contour", ...)
  expect_error(contour(part = "phase"), "part")
  expect_error(contour(breaks = 0), "positive")
  expect_error(contour(breaks = NA_real_), "finite")
  expect_error(contour(method = "foo"), "method")
  expect_no_error(contour(part = "re", breaks = 0))
  expect_warning(contours(fun = identity, breaks = 100), "No contours were found")
  expect_warning(contours(fun = function(z) NA, part = "re"), "No contours were found")
})

# --- cutting paths ----------------------------------------------------------

test_that("paths are cut into level curves", {
  path <- list(x = 1:8, y = rep(0, 8), id = rep(1L, 8))
  xs <- function(code, levels, p = path) lapply(complex_split(p, code, levels), `[[`, "x")
  expect_equal(xs(rep(1L, 8), 5), list(1:8))
  # Off the curve in the middle.
  expect_equal(xs(c(1L, 1L, 1L, 0L, 1L, 1L, 0L, 1L), 5), list(1:3, 5:6))
  # Through a zero, from one level to its opposite: joined if both are drawn.
  through <- c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L)
  expect_equal(xs(through, c(0, pi)), list(1:5, 5:8))
  expect_equal(xs(through, c(0, NA)), list(1:4))
  # A sampled zero belongs to both.
  expect_equal(xs(c(1L, 1L, 1L, NA, 2L, 2L, 2L, 2L), c(0, pi)), list(1:4, 4:8))
  # Separate paths stay separate.
  two <- list(x = 1:8, y = rep(0, 8), id = rep(1:2, each = 4))
  expect_equal(xs(rep(1L, 8), 5, two), list(1:4, 5:8))
  expect_null(complex_split(list(x = 1, y = 1, id = 1L), 1L, 5))
})
