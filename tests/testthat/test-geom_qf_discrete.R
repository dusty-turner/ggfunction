test_that("StatQFDiscrete computes correct quantile values", {
  scales <- list(x = NULL)
  result <- StatQFDiscrete$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    pmf_fun = dbinom,
    xlim = c(0, 10),
    args = list(size = 10, prob = 0.5)
  )
  expect_equal(nrow(result), 11)
  # p values should be CDF values: monotonically increasing, ending near 1
  expect_true(all(diff(result$p) >= 0))
  expect_true(abs(result$p[11] - 1) < 0.01)
  # x values should be the support: 0 through 10
  expect_equal(result$x, 0:10)
})

test_that("geom_qf_discrete builds without error", {
  p <- ggplot() + geom_qf_discrete(
    pmf_fun = dbinom, args = list(size = 10, prob = 0.5), xlim = c(0, 10)
  )
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_qf_discrete uses p and x as default axis labels", {
  p <- ggplot() + geom_qf_discrete(
    pmf_fun = dbinom, args = list(size = 10, prob = 0.5), xlim = c(0, 10)
  )
  expect_equal(plot_axis_titles(p), c(x = "p", y = "x"))
})

test_that("geom_qf_discrete x-axis range includes 0 and 1", {
  p <- ggplot() + geom_qf_discrete(
    pmf_fun = dbinom, args = list(size = 10, prob = 0.5), xlim = c(0, 10)
  )
  xrng <- plot_x_range(p)
  expect_lte(xrng[1], 0)
  expect_gte(xrng[2], 1)
})

test_that("geom_qf_discrete with Poisson builds without error", {
  p <- ggplot() + geom_qf_discrete(
    pmf_fun = dpois, args = list(lambda = 5), xlim = c(0, 15), support = 0:50
  )
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_qf_discrete with custom open_fill builds without error", {
  p <- ggplot() + geom_qf_discrete(
    pmf_fun = dbinom, args = list(size = 10, prob = 0.5), xlim = c(0, 10),
    open_fill = "blue"
  )
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_qf_discrete with show_points=FALSE show_vert=FALSE builds without error", {
  p <- ggplot() + geom_qf_discrete(
    pmf_fun = dbinom, args = list(size = 10, prob = 0.5), xlim = c(0, 10),
    show_points = FALSE, show_vert = FALSE
  )
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_qf_discrete with support parameter builds without error", {
  f_mean <- function(x, prob) dbinom(round(x * 10), size = 10, prob = prob)
  p <- ggplot() + geom_qf_discrete(
    pmf_fun = f_mean, support = seq(0, 1, by = 0.1), args = list(prob = 0.3)
  )
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("StatQFDiscrete computes over full support before xlim display filtering", {
  scales <- list(x = NULL)
  result <- StatQFDiscrete$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    pmf_fun = dbinom,
    support = 0:10,
    xlim = c(3, 7),
    args = list(size = 10, prob = 0.5)
  )
  expect_equal(result$x, 3:7)
  expect_equal(result$p, pbinom(3:7, size = 10, prob = 0.5), tolerance = 1e-10)
})

test_that("StatQFDiscrete alerts and proceeds for truncated PMF support", {
  scales <- list(x = NULL)
  expect_message(
    out <- StatQFDiscrete$compute_group(
      data = data.frame(group = 1),
      scales = scales,
      pmf_fun = dbinom,
      xlim = c(3, 7),
      args = list(size = 10, prob = 0.5)
    ),
    "full computational support"
  )
  # boundaries stop at the attained mass; no quantile is fabricated at p = 1
  expect_lt(max(out$p), 1)
  expect_equal(max(out$p), sum(dbinom(3:7, 10, 0.5)), tolerance = 1e-12)
})

test_that("StatQFDiscrete uses default xlim when NULL", {
  scales <- list(x = NULL)
  result <- StatQFDiscrete$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    pmf_fun = dbinom,
    xlim = NULL,
    args = list(size = 10, prob = 0.5)
  )
  expect_equal(nrow(result), 11)  # 0:10
})

# --- Alternate input: cdf_fun ---

test_that("StatQFDiscrete computes QF from cdf_fun (pbinom)", {
  scales <- list(x = NULL)
  result <- StatQFDiscrete$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    cdf_fun = pbinom,
    xlim = c(0, 10),
    args = list(size = 10, prob = 0.5)
  )
  expect_equal(nrow(result), 11)
  # x values should be support 0:10
  expect_equal(result$x, 0:10)
  expected_cdf <- pbinom(0:10, size = 10, prob = 0.5)
  expect_equal(result$p, expected_cdf, tolerance = 1e-6)
})

test_that("geom_qf_discrete with cdf_fun builds without error", {
  p <- ggplot() + geom_qf_discrete(
    cdf_fun = pbinom, xlim = c(0, 10), args = list(size = 10, prob = 0.5)
  )
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("StatQFDiscrete errors when multiple inputs provided", {
  scales <- list(x = NULL)
  expect_error(
    StatQFDiscrete$compute_group(
      data = data.frame(group = 1),
      scales = scales,
      pmf_fun = dbinom,
      cdf_fun = pbinom,
      xlim = c(0, 10),
      args = list(size = 10, prob = 0.5)
    ),
    "fun.*pmf_fun.*cdf_fun.*survival_fun"
  )
})

test_that("StatQFDiscrete errors when no input provided", {
  scales <- list(x = NULL)
  expect_error(
    StatQFDiscrete$compute_group(
      data = data.frame(group = 1),
      scales = scales,
      xlim = c(0, 10),
      args = list(size = 10, prob = 0.5)
    ),
    "fun.*pmf_fun.*cdf_fun.*survival_fun"
  )
})

# --- Alternate input: survival_fun ---

test_that("StatQFDiscrete computes QF from survival_fun", {
  s_binom <- function(x) 1 - pbinom(x, size = 10, prob = 0.5)
  scales <- list(x = NULL)
  result <- StatQFDiscrete$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    survival_fun = s_binom,
    xlim = c(0, 10),
    args = list()
  )
  expect_equal(nrow(result), 11)
  # x values should be the support: 0 through 10
  expect_equal(result$x, 0:10)
  # p values should be CDF values
  expected_cdf <- pbinom(0:10, size = 10, prob = 0.5)
  expect_equal(result$p, expected_cdf, tolerance = 1e-10)
})

test_that("geom_qf_discrete with survival_fun builds without error", {
  s_binom <- function(x, size, prob) 1 - pbinom(x, size = size, prob = prob)
  p <- ggplot() + geom_qf_discrete(
    survival_fun = s_binom, xlim = c(0, 10), args = list(size = 10, prob = 0.5)
  )
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("StatQFDiscrete errors when multiple inputs including survival_fun provided", {
  scales <- list(x = NULL)
  expect_error(
    StatQFDiscrete$compute_group(
      data = data.frame(group = 1),
      scales = scales,
      pmf_fun = dbinom,
      survival_fun = function(x) 1 - pbinom(x, size = 10, prob = 0.5),
      xlim = c(0, 10),
      args = list(size = 10, prob = 0.5)
    ),
    "fun.*pmf_fun.*cdf_fun.*survival_fun"
  )
})

# --- shading ---

test_that("geom_qf_discrete shades the lower tail with p", {
  built <- ggplot_build(ggplot() +
    geom_qf_discrete(pmf_fun = dbinom, xlim = c(0, 10),
                     args = list(size = 10, prob = 0.5), p = 0.5))
  in_shade <- built$data[[1]]$in_shade
  expect_true(any(in_shade))
  expect_true(any(!in_shade))
  expect_true(all(diff(in_shade) <= 0))
})

test_that("geom_qf_discrete shading membership matches across sources", {
  args <- list(size = 10, prob = 0.5)
  b_pmf <- ggplot_build(ggplot() +
    geom_qf_discrete(pmf_fun = dbinom, xlim = c(0, 10), args = args, p = 0.5))
  b_fun <- ggplot_build(ggplot() +
    geom_qf_discrete(fun = qbinom, xlim = c(0, 10), args = args, p = 0.5))
  expect_identical(b_pmf$data[[1]]$in_shade, b_fun$data[[1]]$in_shade)
})

test_that("geom_qf_discrete without shading args marks all atoms in_shade", {
  built <- ggplot_build(ggplot() +
    geom_qf_discrete(pmf_fun = dbinom, xlim = c(0, 10),
                     args = list(size = 10, prob = 0.5)))
  expect_true(all(built$data[[1]]$in_shade))
})

test_that("geom_qf_discrete draws with shading", {
  p <- ggplot() +
    geom_qf_discrete(pmf_fun = dbinom, xlim = c(0, 10),
                     args = list(size = 10, prob = 0.5), p = 0.5)
  expect_silent(ggplotGrob(p))
})


test_that("fun-path final boundary reaches 1 and matches the cdf path", {
  via_fun <- StatQFDiscrete$compute_group(
    data.frame(group = 1), scales = list(),
    fun = function(p) qbinom(p, 10, 0.5), args = list()
  )
  via_cdf <- StatQFDiscrete$compute_group(
    data.frame(group = 1), scales = list(),
    cdf_fun = function(x) pbinom(x, 10, 0.5), args = list()
  )
  expect_equal(max(via_fun$p), 1)
  expect_equal(max(via_cdf$p), 1)
  # Same distribution, same support, same final boundary regardless of path.
  expect_equal(tail(via_fun$p, 1), tail(via_cdf$p, 1))
})

test_that("a quantile function on an unusual support gets the right steps", {
  # Four atoms at 0.25, 0.75, 1.25 and 1.75, so integers cannot be assumed.
  q <- function(p) qbinom(p, 3, 0.5) / 2 + 0.25
  atoms <- c(0.25, 0.75, 1.25, 1.75)
  steps <- function(...) {
    StatQFDiscrete$compute_group(data.frame(group = 1), list(x = NULL, y = NULL),
                                 fun = q, ...)
  }
  # Without a declared support the steps are located on a grid.
  expect_warning(grid <- steps(), "grid approximation")
  expect_equal(grid$q, atoms)
  expect_equal(grid$p_right, pbinom(0:3, 3, 0.5), tolerance = 5e-4)
  # With one they are exact, in whatever order it is given.
  exact <- steps(support = c(1.25, 0.25, 1.75, 0.75, 0.25))
  expect_equal(exact$q, atoms)
  expect_equal(exact$p_right, pbinom(0:3, 3, 0.5), tolerance = 1e-9)
})
