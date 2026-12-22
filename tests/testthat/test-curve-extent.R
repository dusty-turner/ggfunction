# How far curves and bands run. The rule is at the top of R/curve-extent.R.

set.seed(21)
extent_data <- data.frame(x = rexp(25), status = rep(c(1, 1, 0, 1, 1), 5))
extent_data$status[which.max(extent_data$x)] <- 0

# Edges of the panel, and where its axis limits are: 5% margins on both sides
full <- c(0, 1)
at_limits <- c(1 / 22, 21 / 22)

expect_extent <- function(p, stat, range, ...) {
  expect_equal(drawn_extent(p, stat, ...), range, tolerance = 1e-6, info = stat)
}

# One layer of each kind that is defined on the whole x axis
whole_line <- list(
  StatPDF = function(...) geom_pdf(fun = dnorm, ...),
  StatCDF = function(...) geom_cdf(fun = pnorm, ...),
  StatSurvival = function(...) geom_survival(cdf_fun = pnorm, ...),
  StatHF = function(...) geom_hf(pdf_fun = dnorm, cdf_fun = pnorm, ...),
  StatCHF = function(...) geom_chf(cdf_fun = pnorm, ...)
)
coords <- list(
  cartesian = coord_cartesian(), flip = coord_flip(),
  transform = coord_transform(x = scales::transform_asinh())
)

test_that("distribution functions fill the panel, with and without xlim", {
  for (stat in names(whole_line)) {
    for (coord in names(coords)) {
      along <- if (coord == "flip") "y" else "x"
      layer <- whole_line[[stat]]
      expect_extent(ggplot() + layer() + xlim(-3, 3) + coords[[coord]], stat, full, axis = along)
      expect_extent(ggplot() + layer(xlim = c(-3, 3)) + coords[[coord]], stat, full, axis = along)
    }
    for (x_scale in list(scale_x_reverse(), scale_x_continuous(expand = c(0.3, 0)))) {
      expect_extent(ggplot() + layer(xlim = c(-3, 3)) + x_scale, stat, full)
    }
    expect_extent(ggplot() + layer(xlim = c(0.1, 3)) + scale_x_log10(), stat, full)
    # Another layer or a zoom widens the panel
    expect_extent(ggplot(data.frame(x = c(-4, 7)), aes(x)) + geom_blank(aes(y = 0)) + layer(), stat, full)
    expect_extent(ggplot() + layer() + coord_cartesian(xlim = c(-4, 4)), stat, full)
  }
})

test_that("a curve stops at an xlim that is only a part of the axis", {
  for (stat in names(whole_line)) {
    layer <- whole_line[[stat]]
    part <- function(from, to) (c(from, to) + 3.3) / 6.6
    expect_extent(ggplot() + layer(xlim = c(-1, 2)) + xlim(-3, 3), stat, part(-1, 2))
    expect_extent(ggplot() + layer(xlim = c(-1, 3)) + xlim(-3, 3), stat, c(part(-1, 2)[1], 1))
    expect_extent(ggplot() + layer(xlim = c(-1, 2)) + coord_cartesian(xlim = c(-3, 3)),
                  stat, part(-1, 2))
    # A zoom to that very window
    expect_extent(ggplot() + geom_blank(aes(x = c(-9, 9), y = 0)) +
                    layer(xlim = c(-1, 2)) + coord_cartesian(xlim = c(-1, 2)), stat, full)
  }
})

test_that("a plain function stops at its xlim, the only domain that it has", {
  expect_extent(ggplot() + geom_function_1d_1d(fun = sin, xlim = c(0, 6)),
                "StatFunction1d", at_limits)
  expect_extent(ggplot() + geom_function_1d_1d(fun = sin) + xlim(0, 6),
                "StatFunction1d", full)
  # Without xlim it is drawn where it has values
  expect_silent(ggplotGrob(p <- ggplot() + geom_function_1d_1d(fun = sqrt) + xlim(0, 4)))
  expect_extent(p, "StatFunction1d", c(at_limits[1], 1))
})

test_that("empirical curves and bands run as far as the data allow", {
  p <- ggplot(extent_data, aes(x))
  s <- ggplot(extent_data, aes(x, status = status))
  for (coord in names(coords)[1:2]) {
    along <- if (coord == "flip") "y" else "x"
    add <- function(p, layer) p + layer + coords[[coord]]
    expect_extent(add(p, geom_ecdf()), "StatECDF", full, axis = along)
    expect_extent(add(p, geom_ecdf()), "StatECDFBand", full, axis = along)
    expect_extent(add(p, geom_echf()), "StatECHFBand", full, axis = along)
    # The largest observation and the end of the follow-up are the axis limit
    ends <- c(0, at_limits[2])
    expect_extent(add(p, geom_echf()), "StatECHF", ends, axis = along)
    expect_extent(add(s, geom_ecdf_km()), "StatECDFKM", ends, axis = along)
    expect_extent(add(s, geom_echf_na()), "StatECHFNA", ends, axis = along)
  }
})

test_that("layers on a probability axis run from 0 to 1", {
  q <- ggplot(extent_data, aes(sample = x))
  expect_extent(ggplot() + geom_qf(fun = qnorm), "StatQF", at_limits)
  expect_extent(ggplot() + geom_qf(fun = qnorm), "StatQF", full, axis = "y")
  expect_extent(q + geom_eqf(), "StatEQF", at_limits)
  expect_extent(q + geom_eqf(), "StatEQFBand", at_limits)
  # The plot-level `sample` belongs to the data, not to the theoretical curve
  expect_silent(ggplotGrob(q + geom_eqf() + geom_qf(fun = qexp)))
})

test_that("infinite values run off the panel, and the curve ends there", {
  hazard <- ggplot() + geom_hf(fun = function(x) 1 / (1 - x), xlim = c(0, 1))
  expect_extent(hazard, "StatHF", at_limits)
  expect_equal(drawn_extent(hazard, "StatHF", axis = "y")[2], 1)
  cumulative <- ggplot() + geom_chf(cdf_fun = punif, xlim = c(0, 2))
  expect_extent(cumulative, "StatCHF", c(0, (1 + 0.1) / 2.2))
  expect_equal(drawn_extent(cumulative, "StatCHF", axis = "y")[2], 1)
  # A pole inside the margin
  cumulative <- ggplot() + geom_chf(cdf_fun = punif, xlim = c(0, 0.98))
  expect_equal(drawn_extent(cumulative, "StatCHF"), c(0, (1 + 0.049) / 1.078), tolerance = 1e-3)

  # `1 - pnorm(x)` rounds to zero at 8.3. The hazard goes on, but there is
  # nothing left to compute it from.
  normal <- ggplot() + geom_chf(cdf_fun = pnorm, xlim = c(0, 12))
  line <- drawn_line(normal)
  expect_equal(max(line$x), 8.3, tolerance = 0.03)
  expect_equal(max(line$y), -log(1 - pnorm(max(line$x))), tolerance = 1e-6)

  observed <- ggplot(extent_data, aes(x)) + geom_echf(conf_int = FALSE)
  expect_equal(drawn_extent(observed, "StatECHF", axis = "y")[2], 1)
})

test_that("a density or hazard ends where it jumps, a CDF does not", {
  from_zero <- c(at_limits[1], 1)
  expect_extent(ggplot() + geom_pdf(fun = dexp, xlim = c(0, 5)), "StatPDF", from_zero)
  expect_extent(ggplot() + geom_pdf(fun = dunif, xlim = c(0, 1)), "StatPDF", at_limits)
  expect_extent(ggplot() + geom_pdf(cdf_fun = pexp, xlim = c(0, 5)), "StatPDF", from_zero)
  expect_extent(ggplot() + geom_hf(cdf_fun = pexp, xlim = c(0, 5)), "StatHF", from_zero)
  expect_extent(ggplot() + geom_cdf(fun = pexp, xlim = c(0, 5)), "StatCDF", full)
  expect_extent(ggplot() + geom_survival(cdf_fun = pexp, xlim = c(0, 5)), "StatSurvival", full)
  # A jump inside the margin, at x = 0
  from <- drawn_extent(ggplot() + geom_pdf(fun = dexp, xlim = c(0.1, 5)), "StatPDF")[1]
  expect_lt(abs(from - (0 - 0.1 + 0.245) / 5.39), 1e-3)
  # No jump: the density goes down to zero and stays there
  expect_extent(ggplot() + geom_pdf(fun = dgamma, args = list(shape = 3), xlim = c(0, 9)),
                "StatPDF", full)
})

test_that("a formula for a lifetime is not used before time 0", {
  constant <- function(t) rep(0.5, length(t))
  from_zero <- c(at_limits[1], 1)
  expect_extent(ggplot() + geom_hf(fun = constant, xlim = c(0, 10)), "StatHF", from_zero)
  expect_extent(ggplot() + geom_hf(fun = constant, xlim = c(-1, 10)), "StatHF", full)
  # The cumulative hazard is known there: it is 0
  square <- ggplot() + geom_chf(fun = function(t) t^2, xlim = c(0, 3))
  expect_extent(square, "StatCHF", full)
  line <- layer_grobs(square, 1, "polyline")[[1]]
  expect_equal(diff(unit_values(line$y)[1:3]), c(0, 0))
  # This one is not 0 at time 0, so it is not about lifetimes
  normal <- function(x) -log(1 - pnorm(x))
  line <- drawn_line(ggplot() + geom_chf(fun = normal, xlim = c(0, 3)))
  expect_equal(range(line$x), c(-0.15, 3.15))
  expect_equal(line$y, normal(line$x), tolerance = 1e-6)
})

test_that("a curve that has reached its limit keeps it, whatever the formula says", {
  p <- ggplot() + geom_survival(fun = function(x) exp(-x), xlim = c(0, 5), check = FALSE)
  line <- drawn_line(p)
  expect_equal(range(line$x), c(-0.25, 5.25))
  expect_equal(line$y, exp(-pmax(line$x, 0)))
  p <- ggplot() + geom_cdf(fun = function(x) x^2, xlim = c(0, 1), check = FALSE)
  line <- drawn_line(p)
  expect_equal(range(line$x), c(-0.05, 1.05))
  expect_equal(line$y, pmin(pmax(line$x, 0), 1)^2)
})

test_that("points are not added where the values cannot be right", {
  # Not a CDF below 0, where it decreases, nor above 0.95
  lifted <- function(x) x^2 + 0.1
  p <- ggplot() + geom_cdf(fun = lifted, xlim = c(0, 0.8), check = FALSE)
  expect_extent(p, "StatCDF", c(at_limits[1], 1))
  p <- ggplot() + geom_cdf(fun = lifted, xlim = c(0.1, 0.94), check = FALSE)
  expect_equal(drawn_extent(p, "StatCDF")[1], 0)
  expect_lt(drawn_extent(p, "StatCDF")[2], 1)
  # A negative density or hazard
  p <- ggplot() + geom_pdf(fun = function(x) 2 * x, xlim = c(0, 1), check = FALSE)
  expect_extent(p, "StatPDF", c(at_limits[1], 1))
  # A function that fails outside its domain
  picky <- function(x) if (any(x < 0)) stop("negative") else pexp(x)
  p <- ggplot() + geom_cdf(fun = picky, support = c(0, Inf), xlim = c(0, 5))
  expect_extent(p, "StatCDF", full)
  p <- ggplot() + geom_cdf(fun = picky, xlim = c(0.01, 5), check = FALSE)
  expect_silent(ggplotGrob(p))
  expect_extent(p, "StatCDF", c(at_limits[1], 1))
  # It is still used where it works
  p <- ggplot() + geom_cdf(fun = picky, xlim = c(0.2, 5), check = FALSE)
  expect_equal(min(drawn_line(p)$x), 0.0079, tolerance = 0.01)
})

test_that("the added points lie on the function, mapped like the others", {
  layers <- list(
    dnorm = geom_pdf(fun = dnorm, xlim = c(-2, 2)),
    pnorm = geom_cdf(fun = pnorm, xlim = c(-2, 2)),
    pnorm = geom_cdf(pdf_fun = dnorm, xlim = c(-2, 2))
  )
  for (i in seq_along(layers)) {
    line <- drawn_line(ggplot() + layers[[i]])
    expect_equal(line$y, get(names(layers)[i])(line$x), tolerance = 1e-6)
  }
  line <- drawn_line(ggplot() + geom_pdf(aes(y = after_stat(density * 50)), fun = dnorm, xlim = c(-2, 2)))
  expect_equal(range(line$x), c(-2.2, 2.2))
  expect_equal(line$y, 50 * dnorm(line$x))
  line <- drawn_line(ggplot() + geom_cdf(aes(y = after_stat(1 - cdf)), fun = pnorm) + xlim(-2, 2))
  expect_equal(range(line$x), c(-2.2, 2.2))
  expect_equal(line$y, 1 - pnorm(line$x))
  # Not linear, so there is no telling what it does to other values
  line <- drawn_line(ggplot() + geom_cdf(aes(y = after_stat(cdf^2)), fun = pnorm, xlim = c(-2, 2)))
  expect_equal(range(line$x), c(-2, 2))
  expect_equal(line$y, pnorm(line$x)^2)
})

test_that("every group and panel keeps its own curve", {
  d <- data.frame(g = c("a", "b"))
  p <- ggplot() + geom_cdf(data = d, aes(colour = g), fun = pnorm, color = NULL) + xlim(-3, 3)
  line <- layer_grobs(p, 1, "polyline")[[1]]
  expect_equal(length(unique(line$gp$col)), 2)
  p <- ggplot(data.frame(x = c(0, 1, 0, 50), g = c("a", "a", "b", "b")), aes(x)) +
    geom_blank(aes(y = 0)) + geom_cdf(fun = pexp) + facet_wrap(~g, scales = "free_x")
  for (g in ggplot2::layer_grob(p, 2)) {
    expect_equal(range(unit_values(find_grobs(g, "polyline")[[1]]$x)), full)
  }
})

test_that("shaded regions reach the panel edge or their exact end", {
  region <- function(p, axis = "x") drawn_extent(p, "StatPDF", axis, "polygon")
  at <- function(q) (q + 3.3) / 6.6
  base <- function(...) ggplot() + geom_pdf(fun = dnorm, xlim = c(-3, 3), ...)
  expect_equal(region(base()), full)
  expect_equal(region(base(p = 0.7)), c(0, at(qnorm(0.7))), tolerance = 1e-6)
  expect_equal(region(base(p = 0.7) + scale_x_reverse()), c(1 - at(qnorm(0.7)), 1), tolerance = 1e-6)
  expect_equal(region(base(shade_hdr = 0.5)), at(qnorm(c(0.25, 0.75))), tolerance = 1e-3)
  # An end that lies in the margin
  q <- pnorm(3.1)
  expect_equal(region(base(p = q)), c(0, at(3.1)), tolerance = 1e-6)
  p <- ggplot() + geom_cdf(fun = pnorm, xlim = c(-3, 3), p = q)
  expect_equal(drawn_extent(p, "StatCDF", "x", "polygon"), c(0, at(3.1)), tolerance = 1e-6)
  p <- ggplot() + geom_function_1d_1d(fun = dnorm, shade_from = 1, shade_to = 3.1) + xlim(-3, 3)
  expect_equal(drawn_extent(p, "StatFunction1d", "x", "polygon"), at(c(1, 3.1)), tolerance = 1e-6)
})

# Area of the shaded polygons, in data units. A polygon that crosses itself or
# rests on the wrong baseline has a different one.
shaded_area <- function(p) {
  params <- ggplot_build(p)$layout$panel_params[[1]]
  sum(vapply(layer_grobs(p, 1, "polygon"), function(g) {
    x <- unit_values(g$x)
    y <- unit_values(g$y)
    following <- c(seq_along(x)[-1], 1)
    abs(sum(x * y[following] - x[following] * y)) / 2
  }, 0)) * diff(params$x.range) * diff(params$y.range)
}

test_that("shaded regions have the right area on reversed and flipped axes", {
  shade <- list(
    geom_pdf(fun = dnorm, args = list(mean = 15), xlim = c(12, 18), p_lower = 0.1, p_upper = 0.8, n = 401),
    geom_function_1d_1d(fun = dnorm, args = list(mean = 15), xlim = c(12, 18), n = 401,
                        shade_from = qnorm(0.1, 15), shade_to = qnorm(0.8, 15))
  )
  for (layer in shade) {
    for (axes in list(NULL, scale_x_reverse(), coord_flip(), list(scale_x_reverse(), coord_flip()))) {
      expect_equal(shaded_area(ggplot() + layer + axes), 0.7, tolerance = 1e-3)
    }
  }
  areas <- vapply(list(NULL, scale_x_reverse(), coord_flip()), function(axes) {
    c(shaded_area(ggplot() + geom_cdf(fun = pnorm, args = list(mean = 15), xlim = c(12, 18), p_lower = 0.2, p_upper = 0.9) + axes),
      shaded_area(ggplot() + geom_survival(cdf_fun = pnorm, args = list(mean = 15), xlim = c(12, 18), p_lower = 0.2, p_upper = 0.9) + axes))
  }, numeric(2))
  exact <- integrate(pnorm, qnorm(0.2), qnorm(0.9))$value
  expect_equal(areas[1, ], rep(exact, 3), tolerance = 1e-3)
  expect_equal(areas[2, ], rep(qnorm(0.9) - qnorm(0.2) - exact, 3), tolerance = 1e-3)
})

test_that("sticks and bars rest on zero under coord_flip()", {
  for (type in c("lollipop", "bar")) {
    p <- ggplot() + geom_pmf(fun = dbinom, args = list(size = 30, prob = 0.5),
                             xlim = c(10, 20), type = type) + coord_flip()
    low <- drawn_extent(p, "StatPMF", "x", c("segments", "rect"))[1]
    if (type == "bar") {
      rects <- layer_grobs(p, 1, "rect")[[1]]
      low <- min(unit_values(rects$x))
    }
    expect_equal(low, at_limits[1], tolerance = 1e-6, info = type)
  }
})

test_that("a declared support decides what a formula means outside of it", {
  s <- c(0, 1)
  outside <- c(-1, 2)
  double <- function(x) 2 * x
  expect_equal(as_pdf_1d(fun = double, support = s)(c(outside, s)), c(0, 0, 0, 2))
  square <- function(x) x^2
  expect_equal(as_cdf_1d(fun = square, support = s)(c(outside, 0.5)), c(0, 1, 0.25))
  expect_equal(as_cdf_1d(survival_fun = function(x) 1 - x^2, support = s)(c(outside, 0.5)), c(0, 1, 0.25))
  expect_equal(as_survival_1d(fun = function(x) 1 - x^2, support = s)(c(outside, 0.5)), c(1, 0, 0.75))
  expect_equal(as_survival_1d(cdf_fun = square, support = s)(c(outside, 0.5)), c(1, 0, 0.75))
  h <- double(0.5) / (1 - square(0.5))
  hazards <- list(
    as_hf_1d(fun = function(x) 2 * x / (1 - x^2), support = s),
    as_hf_1d(pdf_fun = double, cdf_fun = square, support = s),
    as_hf_1d(pdf_fun = double, support = s),
    as_hf_1d(cdf_fun = square, support = s),
    as_hf_1d(survival_fun = function(x) 1 - x^2, support = s)
  )
  for (f in hazards) expect_equal(f(c(outside, 0.5)), c(0, NaN, h), tolerance = 1e-6)
  H <- -log(1 - 0.25)
  cumulative <- list(
    as_chf_1d(fun = function(x) -log(1 - x^2), support = s),
    as_chf_1d(cdf_fun = square, support = s),
    as_chf_1d(survival_fun = function(x) 1 - x^2, support = s)
  )
  for (f in cumulative) expect_equal(f(c(outside, 0.5)), c(0, Inf, H))

  # The density jumps straight down at 1 in a window that shows both sides.
  p <- ggplot() + geom_pdf(fun = double, support = s, xlim = c(-1, 2))
  line <- drawn_line(p)
  expect_equal(range(line$y), c(0, 2))
  expect_true(any(abs(line$x - 1) < 1e-6 & line$y < 1e-6))
})

test_that("a derived density is right at the end of an undeclared support", {
  expect_equal(as_pdf_1d(cdf_fun = pexp)(0), 1, tolerance = 1e-4)
  expect_equal(as_pdf_1d(cdf_fun = punif)(c(0, 0.5, 1)), c(1, 1, 1), tolerance = 1e-6)
  expect_equal(as_hf_1d(cdf_fun = pexp)(0), 1, tolerance = 1e-4)
  expect_equal(as_hf_1d(survival_fun = function(x) pexp(x, lower.tail = FALSE))(0), 1, tolerance = 1e-4)
})

test_that("the caps of the Nelson-Aalen intervals do not widen the axis", {
  df <- data.frame(time = c(1, 2, 3, 4, 6), status = 1)
  p <- ggplot(df, aes(x = time, status = status)) +
    geom_echf_na(conf_width = 0.4) +
    geom_chf(fun = function(x) 0.3 * x, xlim = c(0, 6))
  expect_equal(ggplot_build(p)$layout$panel_params[[1]]$x$limits, c(0, 6))
  # So `xlim` is the whole axis, and the curve fills the panel.
  expect_equal(drawn_extent(p, "StatCHF"), c(0, 1))
  # The caps are drawn all the same, 0.4 wide.
  caps <- unique(round(abs(diff(drawn_line(p, 1)$x)), 8))
  expect_true(0.4 %in% caps)
})

test_that("the band of a QQ plot runs to the panel edge or the end of the support", {
  skewed <- data.frame(s = qlnorm(ppoints(60), 1, 0.6))
  sources <- list(
    list(fun = qlnorm), list(cdf_fun = plnorm), list(pdf_fun = dlnorm),
    list(survival_fun = function(x, ...) plnorm(x, ..., lower.tail = FALSE))
  )
  for (source in sources) {
    p <- ggplot(skewed, aes(sample = s)) +
      do.call(geom_qqplot, c(source, list(args = list(meanlog = 1, sdlog = 0.6))))
    expect_no_warning(built <- ggplot_build(p))
    expect_equal(drawn_extent(p, "StatQQPlotBandUnscaled"), c(0, 1), tolerance = 1e-6)
  }
  # The axes still follow the points.
  points <- ggplot(skewed, aes(sample = s)) +
    geom_qqplot(fun = qlnorm, args = list(meanlog = 1, sdlog = 0.6), conf_int = FALSE)
  p <- points + geom_qqplot(fun = qlnorm, args = list(meanlog = 1, sdlog = 0.6))
  ranges <- function(p) ggplot_build(p)$layout$panel_params[[1]][c("x.range", "y.range")]
  expect_equal(ranges(p), ranges(points))

  # No exponential quantile lies below 0, so the band starts there.
  p <- ggplot(data.frame(s = qexp(ppoints(40))), aes(sample = s)) + geom_qqplot(fun = qexp)
  x_range <- ggplot_build(p)$layout$panel_params[[1]]$x.range
  expect_lt(x_range[1], 0)
  expect_equal(
    drawn_extent(p, "StatQQPlotBandUnscaled"),
    c(-x_range[1] / diff(x_range), 1)
  )
})

test_that("a band computed beyond the panel is cut exactly at its edges", {
  band <- data.frame(x = c(-Inf, 0, 2, 4, 10), ymin = c(-Inf, 0, 1, 3, 9), ymax = c(1, 2, 3, 5, Inf))
  cut <- function(edges, data = band) {
    out <- cut_to_panel(data, edges, c("ymin", "ymax"))
    rownames(out) <- NULL
    out
  }
  # On the straight lines between the points, or level with the last point
  # where the next one is infinitely far away.
  expect_equal(cut(c(-1, 3)), data.frame(x = c(-1, 0, 2, 3), ymin = c(0, 0, 1, 2), ymax = c(2, 2, 3, 4)))
  expect_equal(cut(c(1, 7)), data.frame(x = c(1, 2, 4, 7), ymin = c(0.5, 1, 3, 6), ymax = c(2.5, 3, 5, 5)))
  # A panel between two points, one that ends at points, and one without any.
  expect_equal(cut(c(2.5, 3.5)), data.frame(x = c(2.5, 3.5), ymin = c(1.5, 2.5), ymax = c(3.5, 4.5)))
  expect_equal(cut(c(0, 4)), band[2:4, ], ignore_attr = "row.names")
  expect_equal(nrow(cut(c(11, 12))), 0L)
  # Only the first point lies inside.
  expect_equal(cut(c(-1, 1), band[2:5, ]), data.frame(x = c(0, 1), ymin = c(0, 0.5), ymax = c(2, 2.5)))
  # Any order of the rows.
  expect_equal(cut(c(-1, 3), band[5:1, ]), cut(c(-1, 3)))
})

test_that("a zoom counts as the axis, also on a transformed scale", {
  fills <- function(zoom, xlim) {
    p <- ggplot() +
      geom_cdf(fun = plnorm, xlim = xlim) +
      scale_x_log10() + coord_cartesian(xlim = zoom)
    drawn_extent(p, "StatCDF")
  }
  expect_equal(fills(c(0.1, 10), c(0.1, 10)), c(0, 1))
  expect_equal(fills(c(NA, 10), c(0.1, 10)), c(0, 1))
  expect_equal(fills(c(0.1, NA), c(0.1, 10)), c(0, 1))
  # The zoom goes further than `xlim` on the right only.
  expect_equal(fills(c(0.1, 100), c(0.1, 10))[1], 0)
  expect_lt(fills(c(0.1, 100), c(0.1, 10))[2], 0.8)
})

test_that("a jump is found wherever it is and in either direction", {
  step_at <- function(at, before, after) function(x) ifelse(x < at, before, after)
  for (at in c(-3.2, 0.3, 12.3)) {
    x <- at + c(-0.3, -0.05, 0.2, 0.45)
    for (heights in list(c(0, 5), c(5, 0), c(1, 3), c(3, 1), c(100, 101.5))) {
      f <- step_at(at, heights[1], heights[2])
      last <- last_before_jump(x, f(x), f)
      expect_lte(last, at)
      expect_gt(last, at - 0.02)
      # Going out to the left the side before the jump is the right one.
      last <- last_before_jump(rev(x), f(rev(x)), f)
      expect_gte(last, at)
      expect_lt(last, at + 0.02)
    }
  }
  # Steep is not a jump, and a change nobody can see is not looked at.
  x <- seq(-1, 1, by = 0.05)
  expect_null(last_before_jump(x, plogis(10 * x), function(x) plogis(10 * x)))
  small <- step_at(0.3, 100, 100.5)
  expect_null(last_before_jump(x, small(x), small))
  # A jump right after the end of the curve leaves nothing to add.
  f <- step_at(2.001, 1, 0)
  expect_equal(last_before_jump(c(2, 3), f(c(2, 3)), f), 2)

  # In a picture: an exponential distribution that starts at 2.
  shifted <- function(x) dexp(x - 2)
  p <- ggplot() + geom_pdf(fun = shifted, xlim = c(2, 8))
  x_range <- ggplot_build(p)$layout$panel_params[[1]]$x.range
  expect_equal(drawn_extent(p, "StatPDF"), c((2 - x_range[1]) / diff(x_range), 1), tolerance = 1e-3)

  # The support ends within the margin of the panel, which goes on to 1.05.
  p <- ggplot() + geom_pdf(fun = function(x) dunif(x, 0, 1.03), xlim = c(0, 1))
  expect_equal(drawn_extent(p, "StatPDF")[2], 1.08 / 1.1, tolerance = 1e-3)
})

test_that("an added curve follows a transformed or mapped y axis", {
  # On a square root axis the added points lie on the curve as well.
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-1, 1)) + scale_y_sqrt()
  line <- drawn_line(p)
  expect_equal(line$y^2, dnorm(line$x), tolerance = 1e-6)
  expect_lt(min(line$x), -1)

  raw <- c(0.1, 0.2, 0.4)
  identity_scale <- scale_y_continuous()
  mapped <- function(raw, drawn, new = c(0.5, 3)) apply_y_mapping(new, raw, drawn, identity_scale)
  expect_equal(mapped(raw, raw), c(0.5, 3))
  expect_equal(mapped(raw, 5 - 100 * raw), 5 - 100 * c(0.5, 3))
  expect_equal(mapped(c(raw, Inf), c(100 * raw, Inf)), 100 * c(0.5, 3))
  expect_equal(mapped(raw, raw^2), c(NA_real_, NA_real_))
  # A constant curve gives away a factor, unless it is 0.
  expect_equal(mapped(c(2, 2), c(6, 6)), 3 * c(0.5, 3))
  expect_equal(mapped(c(0, 0), c(6, 6)), c(NA_real_, NA_real_))
})

test_that("added points make sense for the quantity that is drawn", {
  sensible <- function(quantity, value, from, before) {
    plausible_values[[quantity]](value, from, before)
  }
  expect_equal(sensible("nonnegative", c(0, 2, -1), 1, FALSE), c(TRUE, TRUE, FALSE))
  expect_equal(sensible("any", c(-1, Inf), 1, FALSE), c(TRUE, FALSE))
  expect_equal(sensible("increasing", c(0.6, 1, 1.2, 1.5), 0.5, FALSE), c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(sensible("increasing", c(0.6, 0.55), 0.5, FALSE), c(TRUE, FALSE))
  expect_equal(sensible("increasing", c(0.4, 0, -0.2), 0.5, TRUE), c(TRUE, TRUE, FALSE))
  expect_equal(sensible("decreasing", c(0.4, 0.45, 0), 0.5, FALSE), c(TRUE, FALSE, TRUE))
  expect_equal(sensible("decreasing", c(0.6, 1, 1.2), 0.5, TRUE), c(TRUE, TRUE, FALSE))
  expect_equal(sensible("decreasing", -0.1, 0.5, FALSE), FALSE)
  expect_equal(sensible("cumulative", c(3, 2.5, Inf), 2, FALSE), c(TRUE, FALSE, TRUE))
  expect_equal(sensible("cumulative", c(1, -0.5), 2, TRUE), c(TRUE, FALSE))

  # A curve does not resume after a gap in its values.
  gap <- function(x) ifelse(x > 1.015 & x < 1.045, NA, 1 + 0 * x)
  p <- ggplot() + geom_pdf(fun = gap, xlim = c(-1, 1))
  line <- suppressWarnings(drawn_line(p))
  expect_lte(max(line$x), 1.015)
  # An exact hazard formula from 0 on stops there, and one from 0.5 on does not.
  expect_equal(lifetime_support(NULL, identity, c(0, 3)), c(0, Inf))
  expect_equal(lifetime_support(NULL, identity, c(-1, 3)), c(-Inf, Inf))
  expect_equal(lifetime_support(c(2, 5), identity, c(0, 3)), c(2, 5))
  expect_equal(lifetime_support(NULL, NULL, c(0, 3)), c(-Inf, Inf))
})

test_that("a curve leaves the panel at a pole and does not run along its edge", {
  rows <- function(y) data.frame(x = seq_along(y), y = y, value = y, group = 1)
  kept <- function(y, ...) drop_undrawable(rows(y), "value", ...)$x
  expect_equal(kept(c(1, 2, Inf, Inf, Inf)), 1:3)
  expect_equal(kept(c(Inf, Inf, 2, 1)), 2:4)
  expect_equal(kept(c(1, Inf, 1)), 1:3)
  expect_equal(kept(c(1, NA, Inf)), 1L)
  # An infinite value after a very large one is round-off.
  expect_equal(kept(c(1, 36, Inf), round_off = 30), 1:2)
})

test_that("the ends of a step curve and of a support are exact", {
  rows <- data.frame(x = c(2, 3, 5), x_before = 1, x_after = 6, y_before = 0, y_after = 10)
  ends <- function(rows, start, stop, edges = c(0, 8)) {
    step_curve_ends(rows, edges, start, stop, y_range = c(0, 10))
  }
  expect_equal(ends(rows, 1, 9), c(1, 6))
  expect_equal(ends(rows, 0.04, 9.96), c(0, 8)) # within half a percent of the panel
  expect_equal(ends(rows, 0.06, 9.94), c(1, 6))
  expect_equal(ends(rows, 1, 9, edges = c(1.5, 5.5)), c(1.5, 5.5)) # the panel ends first
  expect_equal(ends(rows["x"], 1, 9), c(0, 8))
  expect_equal(ends(cbind(rows["x"], ends_here = TRUE), 1, 9), c(0, 5))

  x_scale <- scale_x_continuous()
  expect_equal(neighboring_atoms(4:6, NULL, NULL, x_scale), list(before = 3, after = 7))
  atoms <- c(-2, 0, 3, 7)
  expect_equal(neighboring_atoms(c(0, 3), atoms, range(atoms), x_scale), list(before = -2, after = 7))
  expect_equal(neighboring_atoms(atoms, atoms, range(atoms), x_scale), list(before = NA_real_, after = NA_real_))

  expect_equal(support_edges(c(0, 1)) - c(0, 0, 1, 1), c(-1e-9, 0, 0, 1e-9), tolerance = 1e-6)
  expect_equal(support_edges(c(-5000, Inf)) + 5000, c(-5e-6, 0), tolerance = 1e-6)
  expect_equal(support_edges(c(-Inf, Inf)), numeric(0))
})

test_that("the tails of a QQ band go down to 0 and up to 1 in order", {
  ord <- order_stat_sample(qnorm(ppoints(20)))
  band <- compute_qqplot_band(ord, qnorm, tails = TRUE)
  expect_false(is.unsorted(band$p, strictly = TRUE))
  expect_equal(range(band$p), c(0, 1))
  plain <- compute_qqplot_band(ord, qnorm)
  expect_equal(nrow(plain), 501L)
  expect_true(all(plain$p %in% band$p))
  eps <- dkw_halfwidth(20, 0.95)
  expect_equal(band$qq_ymin, qnorm(pmax(0, band$p - eps)))
  expect_equal(band$qq_ymax, qnorm(pmin(1, band$p + eps)))
})
