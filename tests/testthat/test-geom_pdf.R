test_that("StatPDF computes correct density values", {
  scales <- list(x = NULL)
  result <- StatPDF$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    fun = dnorm,
    xlim = c(-3, 3),
    n = 101,
    args = list()
  )
  expect_equal(nrow(result), 101)
  expect_true(all(result$y >= 0))
  expect_equal(result$x[1], -3)
  expect_equal(result$x[101], 3)
  # Peak should be near x = 0
  peak_idx <- which.max(result$y)
  expect_true(abs(result$x[peak_idx]) < 0.1)
})

test_that("geom_pdf builds a ggplot without error", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-3, 3))
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_pdf exposes linewidth as an explicit argument", {
  expect_true("linewidth" %in% names(formals(geom_pdf)))
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-3, 3), linewidth = 3)
  expect_equal(p$layers[[1]]$aes_params$linewidth, 3)
})

test_that("geom_pdf defaults alpha to 0.35", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-3, 3))
  expect_equal(p$layers[[1]]$aes_params$alpha, 0.35)
})

test_that("geom_pdf with p shading builds without error", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-3, 3), p = 0.975)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_pdf p shading uses distribution support, not visible xlim", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-1, 1), p = 0.975, n = 201)
  b <- ggplot_build(p)$data[[1]]

  expect_equal(unique(stats::na.omit(b$shade_upper)), qnorm(0.975), tolerance = 1e-5)
  expect_true(all(b$in_shade))
})

test_that("geom_pdf with p_lower/p_upper builds without error", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-3, 3), p_lower = 0.025, p_upper = 0.975)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_pdf p_lower and p_upper use central distributional quantiles", {
  p <- ggplot() +
    geom_pdf(fun = dnorm, xlim = c(-3, 3), n = 201, p_lower = 0.025, p_upper = 0.975)
  b <- ggplot_build(p)$data[[1]]

  expect_equal(unique(stats::na.omit(b$shade_lower)), qnorm(0.025), tolerance = 1e-5)
  expect_equal(unique(stats::na.omit(b$shade_upper)), qnorm(0.975), tolerance = 1e-5)
  tol <- 1e-5
  expect_true(all(b$in_shade[b$x_eval >= qnorm(0.025) - tol & b$x_eval <= qnorm(0.975) + tol]))
  expect_false(any(b$in_shade[b$x_eval < qnorm(0.025) - tol | b$x_eval > qnorm(0.975) + tol]))
})

test_that("geom_pdf with args builds without error", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-5, 15), args = list(mean = 5, sd = 2))
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_pdf can suppress normalization diagnostics", {
  bad_fun <- function(x) rep(0.5, length(x))
  p_check <- ggplot() + geom_pdf(fun = bad_fun, xlim = c(0, 1))
  expect_message(ggplotGrob(p_check), "integrates to")

  p <- ggplot() + geom_pdf(fun = bad_fun, xlim = c(0, 1), check = FALSE)
  expect_silent(ggplotGrob(p))
})

test_that("geom_pdf checks normalization over final inherited x limits", {
  set.seed(1234)
  n <- 50
  df <- data.frame(x = rnorm(n))
  p <- ggplot(df, aes(x)) +
    geom_histogram(aes(y = after_stat(density)), bins = nclass.scott(df$x)) +
    geom_pdf(
      fun = dnorm,
      args = list(mean = mean(df$x), sd = sd(df$x)),
      fill = "firebrick"
    )

  expect_silent(ggplotGrob(p))

  build <- ggplot_build(p)
  f <- make_pdf_function(fun = dnorm, args = list(mean = mean(df$x), sd = sd(df$x)))
  panel_data <- pdf_panel_data(build$data[[2]], build$layout$panel_params[[1]], f, 101)
  hist_range <- range(build$data[[1]]$xmin, build$data[[1]]$xmax)
  expect_equal(range(panel_data$x), hist_range, tolerance = 1e-12)
})

test_that("geom_pdf with shade_outside builds without error", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-3, 3),
    p_lower = 0.025, p_upper = 0.975, shade_outside = TRUE)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_pdf shade_outside marks the complement of central interval", {
  p <- ggplot() +
    geom_pdf(fun = dnorm, xlim = c(-3, 3), n = 201,
      p_lower = 0.025, p_upper = 0.975, shade_outside = TRUE)
  b <- ggplot_build(p)$data[[1]]

  # The two boundary rows sit on the quantiles up to root-finding error.
  inside <- abs(b$x_eval) < qnorm(0.975) - 1e-8
  outside <- abs(b$x_eval) > qnorm(0.975) + 1e-8
  expect_equal(sum(!inside & !outside), 2)
  expect_true(all(b$in_shade[outside]))
  expect_false(any(b$in_shade[inside]))
})

test_that("geom_pdf with shade_hdr builds without error (unimodal)", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-3, 3), shade_hdr = 0.95)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_pdf with shade_hdr builds without error (bimodal, disconnected HDR)", {
  f_bim <- function(x) 0.5 * dnorm(x, -2, 0.5) + 0.5 * dnorm(x, 2, 0.5)
  p <- ggplot() + geom_pdf(fun = f_bim, xlim = c(-4, 4), shade_hdr = 0.9)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_pdf shade_hdr creates disconnected intervals for a bimodal density", {
  f_bim <- function(x) 0.5 * dnorm(x, -2, 0.3) + 0.5 * dnorm(x, 2, 0.3)
  p <- ggplot() + geom_pdf(fun = f_bim, xlim = c(-4, 4), n = 501, shade_hdr = 0.5)
  b <- ggplot_build(p)$data[[1]]
  runs <- rle(b$in_shade)

  expect_gte(sum(runs$values), 2)
})

test_that("geom_pdf warns when HDR computation window omits substantial mass", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-1, 1), n = 201, shade_hdr = 0.8)
  expect_warning(ggplot_build(p), "omits substantial probability mass")
})

test_that("shade_hdr takes precedence over p shading", {
  f_bim <- function(x) 0.5 * dnorm(x, -2, 0.3) + 0.5 * dnorm(x, 2, 0.3)
  p <- ggplot() +
    geom_pdf(fun = f_bim, xlim = c(-4, 4), n = 501, shade_hdr = 0.5, p = 0.5)
  grob <- grid::grid.force(ggplotGrob(p))
  names <- grid::grid.ls(grob, print = FALSE)$name
  expect_equal(sum(grepl("GRID[.]polygon", names)), 2)
})

test_that("geom_pdf with lower.tail=FALSE builds without error", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-3, 3), p = 0.975, lower.tail = FALSE)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_pdf with custom mapping builds without error", {
  p <- ggplot() + geom_pdf(fun = dnorm, xlim = c(-3, 3), mapping = aes(linetype = "solid"))
  expect_s3_class(p, "gg")
})

# --- Alternate input: cdf_fun ---

test_that("StatPDF computes PDF from cdf_fun (pnorm)", {
  scales <- list(x = NULL)
  result <- StatPDF$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    cdf_fun = pnorm,
    xlim = c(-3, 3),
    n = 101,
    args = list()
  )
  expect_equal(nrow(result), 101)
  expected <- dnorm(result$x)
  expect_equal(result$y, expected, tolerance = 1e-3)
})

test_that("geom_pdf with cdf_fun builds without error", {
  p <- ggplot() + geom_pdf(cdf_fun = pnorm, xlim = c(-3, 3))
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("StatPDF errors when both fun and cdf_fun provided", {
  scales <- list(x = NULL)
  expect_error(
    StatPDF$compute_group(
      data = data.frame(group = 1),
      scales = scales,
      fun = dnorm,
      cdf_fun = pnorm,
      xlim = c(-3, 3),
      n = 101,
      args = list()
    ),
    "fun.*cdf_fun.*survival_fun.*qf_fun.*hf_fun"
  )
})

test_that("StatPDF errors when neither fun nor cdf_fun provided", {
  scales <- list(x = NULL)
  expect_error(
    StatPDF$compute_group(
      data = data.frame(group = 1),
      scales = scales,
      xlim = c(-3, 3),
      n = 101,
      args = list()
    ),
    "fun.*cdf_fun.*survival_fun.*qf_fun.*hf_fun"
  )
})

# --- Alternate input: survival_fun ---

test_that("StatPDF computes PDF from survival_fun", {
  s_norm <- function(x) 1 - pnorm(x)
  scales <- list(x = NULL)
  result <- StatPDF$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    survival_fun = s_norm,
    xlim = c(-3, 3),
    n = 101,
    args = list()
  )
  expect_equal(nrow(result), 101)
  expected <- dnorm(result$x)
  expect_equal(result$y, expected, tolerance = 1e-3)
})

test_that("geom_pdf with survival_fun builds without error", {
  s_norm <- function(x) 1 - pnorm(x)
  p <- ggplot() + geom_pdf(survival_fun = s_norm, xlim = c(-3, 3))
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

# --- Alternate input: qf_fun ---

test_that("StatPDF computes PDF from qf_fun", {
  scales <- list(x = NULL)
  result <- StatPDF$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    qf_fun = qnorm,
    xlim = c(-3, 3),
    n = 101,
    args = list()
  )
  expect_equal(nrow(result), 101)
  expected <- dnorm(result$x)
  expect_equal(result$y, expected, tolerance = 1e-2)
})

test_that("geom_pdf with qf_fun builds without error", {
  p <- ggplot() + geom_pdf(qf_fun = qnorm, xlim = c(-3, 3))
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

# --- Alternate input: hf_fun ---

test_that("StatPDF computes PDF from hf_fun (exponential hazard)", {
  h_exp <- function(x) ifelse(x >= 0, 1, 0)  # rate = 1
  scales <- list(x = NULL)
  result <- StatPDF$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    hf_fun = h_exp,
    xlim = c(0, 5),
    n = 101,
    args = list()
  )
  expect_equal(nrow(result), 101)
  expected <- dexp(result$x)
  expect_equal(result$y, expected, tolerance = 1e-2)
})

test_that("StatPDF computes PDF from finite-support Weibull hazard", {
  h_weibull <- function(x, shape, scale) (shape / scale) * (x / scale)^(shape - 1)
  scales <- list(x = NULL)
  result <- StatPDF$compute_group(
    data = data.frame(group = 1),
    scales = scales,
    hf_fun = h_weibull,
    hf_lower = 0,
    xlim = c(0.01, 5),
    n = 101,
    args = list(shape = 2, scale = 1)
  )
  expect_equal(result$y, dweibull(result$x, shape = 2, scale = 1), tolerance = 1e-3)
})

test_that("geom_pdf with hf_fun builds without error", {
  h_exp <- function(x) ifelse(x >= 0, 1, 0)
  p <- ggplot() + geom_pdf(hf_fun = h_exp, xlim = c(0, 5))
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("StatPDF errors when multiple sources provided", {
  scales <- list(x = NULL)
  expect_error(
    StatPDF$compute_group(
      data = data.frame(group = 1),
      scales = scales,
      fun = dnorm,
      survival_fun = function(x) 1 - pnorm(x),
      xlim = c(-3, 3),
      n = 101,
      args = list()
    ),
    "fun.*cdf_fun.*survival_fun.*qf_fun.*hf_fun"
  )
})

# ── Highest density regions ───────────────────────────────────────────────────

hdr_edges <- function(...) {
  d <- ggplot_build(ggplot() + geom_pdf(...))$data[[1]]
  d <- d[order(d$x_eval), ]
  flips <- which(diff(d$in_shade) != 0)
  # The region's own end points are inside it.
  ifelse(d$in_shade[flips], d$x_eval[flips], d$x_eval[flips + 1])
}

test_that("HDRs hold the coverage they claim", {
  bimodal <- function(x) 0.4 * dnorm(x, -2, 0.4) + 0.6 * dnorm(x, 2, 0.8)
  cases <- list(
    list(dnorm, pnorm, c(-8, 8)),
    list(function(x) dgamma(x, 3), function(x) pgamma(x, 3), c(0, 40)),
    list(bimodal, function(x) 0.4 * pnorm(x, -2, 0.4) + 0.6 * pnorm(x, 2, 0.8), c(-8, 10))
  )
  for (case in cases) {
    for (coverage in c(0.1, 0.5, 0.8, 0.95, 0.999)) {
      e <- hdr_edges(fun = case[[1]], xlim = case[[3]], shade_hdr = coverage, n = 301)
      expect_equal(length(e) %% 2, 0)
      expect_equal(sum(case[[2]](e) * c(-1, 1)), coverage, tolerance = 5e-5)
      # All end points have the same density: that defines the region.
      expect_equal(case[[1]](e), rep(case[[1]](e[1]), length(e)), tolerance = 1e-8)
    }
  }
})

test_that("an HDR does not depend on the grid, the window or the axes", {
  exact <- c(-1, 1) * qnorm(0.95)
  for (n in c(20, 101, 500)) {
    expect_equal(hdr_edges(fun = dnorm, xlim = c(-6, 6), n = n, shade_hdr = 0.9),
                 exact, tolerance = 1e-4)
  }
  for (half in c(10, 1e3, 1e6)) {
    expect_equal(
      hdr_edges(fun = dnorm, xlim = c(-6, 6), hdr_xlim = c(-half, half),
                shade_hdr = 0.9),
      exact, tolerance = 1e-4
    )
  }
  d <- ggplot_build(
    ggplot() + geom_pdf(fun = dgamma, args = list(shape = 3), xlim = c(0.01, 30),
                        shade_hdr = 0.9) + scale_x_log10() + scale_y_sqrt()
  )$data[[1]]
  expect_equal(
    range(d$x_eval[d$in_shade]),
    hdr_edges(fun = dgamma, args = list(shape = 3), xlim = c(0.01, 30), shade_hdr = 0.9),
    tolerance = 1e-6
  )
})

test_that("a part of the HDR narrower than the display grid is found", {
  spike <- function(x) 0.5 * dnorm(x, 0.613, 0.001) + 0.5 * dnorm(x, 4, 1)
  e <- hdr_edges(fun = spike, xlim = c(-2, 9), n = 21, shade_hdr = 0.6)
  expect_length(e, 4)
  expect_equal(e[1:2], 0.613 + c(-1, 1) * (0.613 - e[1]), tolerance = 1e-6)
  mass <- function(x) 0.5 * pnorm(x, 0.613, 0.001) + 0.5 * pnorm(x, 4, 1)
  expect_equal(sum(mass(e) * c(-1, 1)), 0.6, tolerance = 1e-4)
})

test_that("a density that is infinite at its endpoints has an HDR", {
  e <- function(x) dbeta(x, 0.5, 0.5)
  d <- ggplot_build(
    ggplot() + geom_pdf(fun = e, xlim = c(0.001, 0.999), hdr_xlim = c(0, 1),
                        support = c(0, 1), shade_hdr = 0.5)
  )$data[[1]]
  # The region is the two ends, so the middle half of the mass is outside.
  outside <- range(d$x_eval[!d$in_shade])
  expect_equal(diff(pbeta(outside, 0.5, 0.5)), 0.5, tolerance = 0.02)
})

test_that("a flat density is one region, and one level is allowed", {
  d <- ggplot_build(
    ggplot() + geom_pdf(fun = dunif, xlim = c(0, 1), shade_hdr = 0.5)
  )$data[[1]]
  expect_true(all(d$in_shade))
  expect_error(geom_pdf(fun = dnorm, shade_hdr = c(0.5, 0.9)), "single number")
})
