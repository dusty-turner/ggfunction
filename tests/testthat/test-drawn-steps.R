# Reads the steps back from the finished picture.
#
# The other tests check what the stats return. These check what reaches the
# page: every horizontal piece, closed circle and open circle must lie on the
# function that the layer claims to show, on any axis.

# The step grobs of the first layer with this stat, in data coordinates.
# `panel` keeps the left and right end of each horizontal piece as drawn.
drawn_steps <- function(p, stat) {
  b <- suppressWarnings(ggplot_build(p))
  i <- layers_with_stat(b, stat)[1]
  segments <- suppressWarnings(layer_grobs(p, i, "segments"))
  circles <- suppressWarnings(layer_grobs(p, i, "points"))
  open <- vapply(circles, function(g) all(g$pch == 21), NA)

  params <- b$layout$panel_params[[1]]
  to_panel <- function(v, range) range[1] + as.numeric(v) * diff(range)
  x_of <- function(v) to_panel(v, params$x.range)
  y_of <- function(v) {
    inverse <- b$layout$panel_scales_y[[1]]$get_transformation()$inverse
    inverse(to_panel(v, params$y.range))
  }
  x_scale <- b$layout$panel_scales_x[[1]]$get_transformation()
  points_of <- function(g) data.frame(x = x_scale$inverse(x_of(g$x)), y = y_of(g$y))
  hori <- segments[[1]]
  stopifnot(isTRUE(all.equal(as.numeric(hori$y0), as.numeric(hori$y1))))
  list(
    from = x_of(hori$x0), to = x_of(hori$x1), y = y_of(hori$y0),
    x_scale = x_scale, x_range = params$x.range,
    open = points_of(circles[[which(open)]]),
    closed = points_of(circles[[which(!open)]])
  )
}

# `f` is the function on the x axis of the plot, `atoms` are the places where
# it jumps, and `ends` are the first and last x where it should be drawn
# (NULL: the panel edges). `f` takes its value at an atom from the right, or
# from the left for quantile functions. Where it becomes infinite there is no
# closed circle.
expect_drawn <- function(steps, f, atoms, ends = NULL, info = NULL) {
  tr <- steps$x_scale
  # Just inside both ends of every piece. Expansion can push the panel edge out
  # of the domain of the scale; there is nothing to compare with there.
  for (w in c(0.02, 0.5, 0.98)) {
    at <- steps$from + w * (steps$to - steps$from)
    x <- tr$inverse(at)
    ok <- is.finite(x) & abs(suppressWarnings(tr$transform(x)) - at) < 1e-8
    expect_equal(steps$y[ok], f(x[ok]), tolerance = 1e-7, info = info)
  }

  # The pieces join up and cover the whole range.
  lo <- pmin(steps$from, steps$to)
  hi <- pmax(steps$from, steps$to)
  o <- order(lo)
  expect_equal(lo[o][-1], hi[o][-length(o)], tolerance = 1e-8, info = info)
  if (is.null(ends)) {
    expect_equal(c(min(lo), max(hi)), sort(steps$x_range), tolerance = 1e-8, info = info)
  } else {
    at <- ifelse(is.na(ends), NA, suppressWarnings(tr$transform(ends)))
    edge <- if (at[2] < tr$transform(atoms[1])) rev(steps$x_range) else steps$x_range
    at[is.na(at)] <- edge[is.na(at)]
    expect_equal(sort(c(min(lo), max(hi))), sort(at), tolerance = 1e-8, info = info)
  }

  # Each jump has a closed circle at the value and an open one at the limit.
  gap <- min(diff(sort(atoms))) / 20
  expect_circles <- function(circles, side) {
    atoms <- atoms[is.finite(f(atoms + side * gap))]
    k <- vapply(circles$x, function(x) which.min(abs(atoms - x)), 1L)
    expect_equal(sort(k), seq_along(atoms), info = info)
    expect_equal(circles$x, atoms[k], tolerance = 1e-8, info = info)
    expect_equal(circles$y, f(atoms[k] + side * gap), tolerance = 1e-7, info = info)
  }
  value_side <- if (isTRUE(attr(f, "left_continuous"))) -1 else 1
  expect_circles(steps$closed, value_side)
  expect_circles(steps$open, -value_side)
}

step_axes <- list(
  identity = list(),
  sqrt = list(scale_x_sqrt(), scale_y_sqrt()),
  reverse = list(scale_x_reverse(), scale_y_reverse())
)

test_that("empirical step curves are drawn where they should be", {
  set.seed(8)
  x <- c(round(rexp(14), 2) + 0.05, 0.5, 0.5)
  x <- c(x, max(x) + 0.4)
  status <- c(rep(c(1, 1, 0), 5), 1, 0)
  values <- sort(unique(x))
  n <- length(x)
  events <- sort(unique(x[status == 1]))
  deaths <- vapply(events, function(t) sum(x == t & status == 1), 0)
  at_risk <- vapply(events, function(t) sum(x >= t), 0)

  ecdf_x <- function(t) vapply(t, function(u) mean(x <= u), 0)
  echf_x <- function(t) -log(1 - ecdf_x(t))
  km <- function(t) vapply(t, function(u) prod((1 - deaths / at_risk)[events <= u]), 0)
  na <- function(t) vapply(t, function(u) sum((deaths / at_risk)[events <= u]), 0)

  d <- data.frame(x = x, status = status)
  whole <- ggplot(d, aes(x = x))
  censored <- ggplot(d, aes(x = x, status = status))
  last <- max(x)
  for (axis in names(step_axes)) {
    s <- step_axes[[axis]]
    expect_drawn(drawn_steps(whole + geom_ecdf(conf_int = FALSE) + s, "StatECDF"),
                 ecdf_x, values, info = paste("ecdf", axis))
    # Infinite from the last observation on.
    expect_drawn(drawn_steps(whole + geom_echf(conf_int = FALSE) + s, "StatECHF"),
                 echf_x, values, ends = c(NA, last), info = paste("echf", axis))
    # Estimates from censored data end with the follow-up.
    expect_drawn(
      drawn_steps(censored + geom_ecdf_km(conf_int = FALSE) + s, "StatECDFKM"),
      km, events, ends = c(NA, last), info = paste("km", axis)
    )
    expect_drawn(
      drawn_steps(censored + geom_echf_na(conf_int = FALSE) + s, "StatECHFNA"),
      na, events, ends = c(NA, last), info = paste("na", axis)
    )
  }
})

test_that("a survival curve that reaches zero stays there", {
  d <- data.frame(x = c(1, 2, 3, 5), status = c(1, 0, 1, 1))
  km <- function(t) vapply(t, function(u) prod(c(3 / 4, 1 / 2, 0)[c(1, 3, 5) <= u]), 0)
  for (axis in names(step_axes)) {
    p <- ggplot(d, aes(x = x, status = status)) +
      geom_ecdf_km(conf_int = FALSE) + step_axes[[axis]]
    expect_drawn(drawn_steps(p, "StatECDFKM"), km, c(1, 3, 5), info = axis)
  }
  # Without censoring this makes it the complement of the ECDF.
  d$status <- 1
  p <- ggplot(d, aes(x = x, status = status)) + geom_ecdf_km(conf_int = FALSE)
  sf <- function(t) vapply(t, function(u) mean(d$x > u), 0)
  expect_drawn(drawn_steps(p, "StatECDFKM"), sf, d$x)
})

test_that("a mapped y moves both ends of every jump", {
  f <- function(x) pbinom(floor(x + 1e-9), 5, 0.4)
  layer <- function(mapping) {
    ggplot() + geom_cdf_discrete(mapping, fun = pbinom,
      args = list(size = 5, prob = 0.4), xlim = c(1, 5))
  }
  expect_drawn(drawn_steps(layer(aes(y = after_stat(cdf * 100))), "StatCDFDiscrete"),
               function(x) 100 * f(x), 1:5)
  expect_drawn(drawn_steps(layer(aes(y = after_stat(1 - cdf))), "StatCDFDiscrete"),
               function(x) 1 - f(x), 1:5)
  # A mapping that is not linear cannot be applied to the value before the
  # first atom, so nothing is drawn there.
  steps <- drawn_steps(layer(aes(y = after_stat(cdf^2))), "StatCDFDiscrete")
  expect_equal(min(steps$from), 1)
  expect_equal(nrow(steps$open), 4)
})

test_that("theoretical step curves are drawn where they should be", {
  # The window 2:6 starts and ends inside the distribution.
  prob <- 0.45
  cdf <- function(x) pbinom(floor(x + 1e-9), 8, prob)
  sf <- function(x) 1 - cdf(x)
  atoms <- 2:6
  args <- list(size = 8, prob = prob)
  for (axis in names(step_axes)) {
    s <- step_axes[[axis]]
    expect_drawn(
      drawn_steps(ggplot() + geom_cdf_discrete(fun = pbinom, args = args, xlim = c(2, 6)) + s,
                  "StatCDFDiscrete"),
      cdf, atoms, info = paste("cdf", axis)
    )
    expect_drawn(
      drawn_steps(ggplot() + geom_survival_discrete(cdf_fun = pbinom, args = args,
                                                    xlim = c(2, 6)) + s,
                  "StatSurvivalDiscrete"),
      sf, atoms, info = paste("survival", axis)
    )
    # On a wider axis the curve stops at the next atom, where it changes.
    wide <- ggplot(data.frame(x = c(0.5, 8)), aes(x)) + geom_blank(aes(y = 0.5)) + s
    expect_drawn(
      drawn_steps(wide + geom_cdf_discrete(fun = pbinom, args = args, xlim = c(2, 6)),
                  "StatCDFDiscrete"),
      cdf, atoms, ends = c(1, 7), info = paste("wide cdf", axis)
    )
    expect_drawn(
      drawn_steps(wide + geom_survival_discrete(cdf_fun = pbinom, args = args,
                                                xlim = c(2, 6)),
                  "StatSurvivalDiscrete"),
      sf, atoms, ends = c(1, 7), info = paste("wide survival", axis)
    )
    # The next atom is the next value of `support`, not the next integer.
    expect_drawn(
      drawn_steps(wide + geom_cdf_discrete(
        fun = function(x) findInterval(x, c(1, 2, 4, 5, 7.5)) / 5,
        support = c(1, 2, 4, 5, 7.5), xlim = c(2, 5)), "StatCDFDiscrete"),
      function(x) findInterval(x + 1e-9, c(1, 2, 4, 5, 7.5)) / 5,
      c(2, 4, 5), ends = c(1, 7.5), info = paste("support", axis)
    )
  }
})

test_that("a windowed step curve runs on where it no longer changes", {
  wide <- ggplot(data.frame(x = c(-10, 40)), aes(x)) + geom_blank(aes(y = 0.5))
  # All of the distribution, up to a mass of 1e-9
  p <- wide + geom_cdf_discrete(fun = ppois, args = list(lambda = 5), xlim = c(0, 25))
  expect_equal(drawn_extent(p, "StatCDFDiscrete"), c(0, 1), tolerance = 1e-8)
  # On a log axis the tail keeps falling
  p <- wide + geom_survival_discrete(cdf_fun = ppois, args = list(lambda = 5),
                                     xlim = c(0, 25)) + scale_y_log10()
  steps <- suppressWarnings(drawn_steps(p, "StatSurvivalDiscrete"))
  expect_equal(max(steps$to), 26)
})

test_that("quantile step curves are drawn where they should be", {
  set.seed(9)
  x <- c(round(rexp(9), 2) + 0.05, 0.7, 0.7)
  q_sample <- function(p) {
    vapply(p, function(u) sort(x)[max(1, ceiling(u * length(x) - 1e-9))], 0)
  }
  q_binom <- function(p) qbinom(p, 5, 0.4)
  attr(q_sample, "left_continuous") <- attr(q_binom, "left_continuous") <- TRUE
  jumps <- cumsum(table(x))[-length(unique(x))] / length(x)
  for (axis in names(step_axes)) {
    s <- step_axes[[axis]]
    expect_drawn(
      drawn_steps(ggplot(data.frame(x = x), aes(sample = x)) +
                    geom_eqf(conf_int = FALSE) + s, "StatEQF"),
      q_sample, unname(jumps), ends = c(0, 1), info = paste("eqf", axis)
    )
    expect_drawn(
      drawn_steps(ggplot() + geom_qf_discrete(fun = qbinom, args = list(size = 5, prob = 0.4)) + s,
                  "StatQFDiscrete"),
      q_binom, pbinom(0:4, 5, 0.4), ends = c(0, 1), info = paste("qf", axis)
    )
  }
})
