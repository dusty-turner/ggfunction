# ── StatECHF ──────────────────────────────────────────────────────────────────

test_that("StatECHF computes correct values", {
  result <- StatECHF$compute_group(
    data = data.frame(x = c(1, 2, 3, 4)),
    scales = list(),
    na.rm = FALSE
  )
  # cdf = (0.25, 0.5, 0.75, 1.0)
  # H   = (-log(0.75), -log(0.5), -log(0.25), Inf)
  expect_equal(result$x, c(1, 2, 3, 4))
  expect_equal(result$y, -log(1 - c(0.25, 0.5, 0.75, 1)))
  expect_equal(result$y_prev, c(0, result$y[1:3]))
})

test_that("the infinite last value does not reach the y scale", {
  p <- ggplot(data.frame(x = 1:5), aes(x)) + geom_echf(conf_int = FALSE)
  limits <- ggplot_build(p)$layout$panel_scales_y[[1]]$get_limits()
  expect_equal(limits, c(0, -log(1 - 0.8)))
})

test_that("StatECHF returns empty for empty data", {
  result <- StatECHF$compute_group(
    data = data.frame(x = numeric(0)),
    scales = list(),
    na.rm = FALSE
  )
  expect_equal(nrow(result), 0)
})

test_that("StatECHF handles single observation", {
  result <- StatECHF$compute_group(
    data = data.frame(x = 5),
    scales = list(),
    na.rm = FALSE
  )
  # H is 0 before the observation and infinite from there on
  expect_equal(result$y, Inf)
  expect_equal(result$y_prev, 0)
  expect_silent(ggplotGrob(
    ggplot(data.frame(x = 5), aes(x)) + geom_echf(conf_int = FALSE)
  ))
})

test_that("StatECHF handles ties", {
  result <- StatECHF$compute_group(
    data = data.frame(x = c(1, 1, 2, 2, 3)),
    scales = list(),
    na.rm = FALSE
  )
  # 3 distinct values: cdf = (0.4, 0.8, 1.0)
  expect_equal(result$x, c(1, 2, 3))
  expect_equal(result$y, -log(1 - c(0.4, 0.8, 1)))
})

# ── StatECHFBand ──────────────────────────────────────────────────────────────

test_that("StatECHFBand structure is valid", {
  result <- StatECHFBand$compute_group(
    data = data.frame(x = c(1, 2, 3, 4, 5)),
    scales = list(),
    na.rm = FALSE,
    level = 0.95
  )
  expect_true(nrow(result) > 0)
  expect_true(all(result$ymin >= 0))
  expect_true(all(result$ymin <= result$ymax))
  expect_true(all(is.finite(result$ymin)))
  expect_false(anyNA(result$ymax))
})

test_that("StatECHFBand spans the whole line, like the ECDF band", {
  x <- c(0.3, 1.1, 1.7, 2.2, 3.4, 4.0, 5.2, 6.1)
  n <- length(x)
  eps <- sqrt(log(2 / 0.05) / (2 * n))
  result <- StatECHFBand$compute_group(
    data = data.frame(x = x), scales = list(), level = 0.95
  )
  expect_equal(result$x[1], -Inf)
  expect_equal(result$x[nrow(result)], Inf)
  # Left of the first observation F_n = 0: the band is [0, -log(1 - eps)].
  expect_equal(result$ymin[1], 0)
  expect_equal(result$ymax[1], -log1p(-eps))
  # From the last observation on F_n = 1: the band is [-log(eps), Inf].
  expect_equal(result$ymin[nrow(result)], -log(eps))
  expect_equal(result$ymax[nrow(result)], Inf)
})

test_that("StatECHFBand draws upper limits above log(2n) open-ended", {
  n <- 50
  result <- StatECHFBand$compute_group(
    data = data.frame(x = seq_len(n)),
    scales = list(),
    na.rm = FALSE,
    level = 0.95
  )
  finite <- is.finite(result$ymax)
  expect_true(any(!finite))
  expect_true(all(result$ymax[finite] <= log(2 * n)))
  expect_true(all(result$ymax[!finite] == Inf))
})

test_that("StatECHFBand is silent under the default cap", {
  expect_silent(
    StatECHFBand$compute_group(
      data = data.frame(x = c(1, 2, 3, 4, 5)),
      scales = list(),
      na.rm = FALSE,
      level = 0.95
    )
  )
})

test_that("the ECHF band reaches the panel edges on the right and top", {
  set.seed(1)
  df <- data.frame(x = rexp(80))
  g <- ggplotGrob(ggplot(df, aes(x = x)) + geom_echf())
  polys <- find_grobs(g, c("polygon", "ribbon"))
  expect_gt(length(polys), 0)
  xs <- unlist(lapply(polys, function(gr) as.numeric(gr$x)))
  ys <- unlist(lapply(polys, function(gr) as.numeric(gr$y)))
  expect_true(all(is.finite(c(xs, ys))))
  expect_lte(min(xs), 0.01)
  expect_gte(max(xs), 0.99)
  expect_gte(max(ys), 0.99)
})

test_that("StatECHFBand returns empty for empty data", {
  result <- StatECHFBand$compute_group(
    data = data.frame(x = numeric(0)),
    scales = list(),
    na.rm = FALSE,
    level = 0.95
  )
  expect_equal(nrow(result), 0)
})

# ── geom_echf smoke tests ────────────────────────────────────────────────────

test_that("geom_echf builds without error", {
  df <- data.frame(x = c(1, 2, 3, 4, 5))
  p <- ggplot(df, aes(x = x)) + geom_echf()
  expect_s3_class(p, "gg")
  suppressMessages(expect_no_warning(ggplot_build(p)))
})

test_that("geom_echf builds without conf_int", {
  df <- data.frame(x = c(1, 2, 3, 4, 5))
  p <- ggplot(df, aes(x = x)) + geom_echf(conf_int = FALSE)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_echf builds with custom level and conf_alpha", {
  df <- data.frame(x = rexp(30))
  p <- ggplot(df, aes(x = x)) + geom_echf(level = 0.99, conf_alpha = 0.15)
  expect_s3_class(p, "gg")
  suppressMessages(expect_no_warning(ggplot_build(p)))
})

test_that("geom_echf ribbon uses neutral geom_smooth-like defaults", {
  df <- data.frame(x = seq(0.2, 4, length.out = 20))
  band <- suppressMessages(
    ggplot_build(ggplot(df, aes(x = x)) + geom_echf(band_max = 5))$data[[1]]
  )

  expect_equal(unique(band$fill), "grey60")
  expect_equal(unique(band$alpha), 0.4)
})

test_that("geom_echf builds with grouped data", {
  df <- data.frame(
    x = c(rexp(20), rexp(20, rate = 0.5)),
    group = rep(c("A", "B"), each = 20)
  )
  p <- ggplot(df, aes(x = x, colour = group)) + geom_echf()
  expect_s3_class(p, "gg")
  suppressMessages(expect_no_warning(ggplot_build(p)))
})

test_that("geom_echf auto-suppresses points/vert for large n", {
  df <- data.frame(x = rexp(100))
  p <- ggplot(df, aes(x = x)) + geom_echf(conf_int = FALSE)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_echf with show_points=FALSE and show_vert=FALSE", {
  df <- data.frame(x = c(1, 2, 3, 4, 5))
  p <- ggplot(df, aes(x = x)) +
    geom_echf(show_points = FALSE, show_vert = FALSE, conf_int = FALSE)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_echf with na.rm = TRUE removes NAs", {
  df <- data.frame(x = c(1, NA, 2, 3))
  p <- ggplot(df, aes(x = x)) + geom_echf(na.rm = TRUE, conf_int = FALSE)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_echf with custom mapping", {
  df <- data.frame(x = c(1, 2, 3, 4, 5))
  p <- ggplot(df, aes(x = x)) + geom_echf(mapping = aes(linetype = "solid"), conf_int = FALSE)
  expect_s3_class(p, "gg")
})
