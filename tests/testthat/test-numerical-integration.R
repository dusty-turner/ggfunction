# The integration engine behind the density and hazard conversions.
#
# `stats::integrate()` over an unbounded interval can step over a narrow or
# distant peak and still report success. These tests cover cases in which it
# does.

families <- list(
  list("norm", list(mean = 100, sd = 1), c(-Inf, Inf)),
  list("norm", list(mean = -5000, sd = 20), c(-Inf, Inf)),
  list("norm", list(mean = 0, sd = 1e-8), c(-Inf, Inf)),
  list("norm", list(mean = 0, sd = 1e8), c(-Inf, Inf)),
  list("cauchy", list(), c(-Inf, Inf)),
  list("t", list(df = 1.5), c(-Inf, Inf)),
  list("exp", list(rate = 1e4), c(0, Inf)),
  list("exp", list(rate = 1e-4), c(0, Inf)),
  list("gamma", list(shape = 0.2), c(0, Inf)),
  list("lnorm", list(sdlog = 2), c(0, Inf)),
  list("beta", list(shape1 = 0.5, shape2 = 0.5), c(0, 1)),
  list("beta", list(shape1 = 3000, shape2 = 2), c(0, 1)),
  list("unif", list(min = 3, max = 5), c(-Inf, Inf))
)

test_that("mass is found wherever it lies", {
  for (fam in families) {
    make <- function(type) {
      f <- get(paste0(type, fam[[1]]), asNamespace("stats"))
      function(x, ...) do.call(f, c(list(x), fam[[2]], list(...)))
    }
    info <- paste(fam[[1]], paste(names(fam[[2]]), fam[[2]], collapse = " "))
    x <- make("q")(c(1e-4, 0.05, 0.3, 0.5, 0.9, 0.999))
    integral <- cumulative_integral(make("d"), fam[[3]])

    expect_equal(integral$total(), 1, tolerance = 1e-7, info = info)
    expect_equal(integral$lower(x), make("p")(x), tolerance = 1e-7, info = info)
    expect_equal(integral$upper(x), make("p")(x, lower.tail = FALSE),
                 tolerance = 1e-7, info = info)
  }
})

test_that("round-off at a flat top does not count as modes", {
  # Each extra mode adds about 70 pieces to every integral.
  expect_length(locate_modes(dnorm, c(-Inf, Inf)), 1)
  expect_length(locate_modes(function(x) dgamma(x, 3, 2), c(0, Inf)), 1)
  expect_equal(
    sort(locate_modes(function(x) dnorm(x, -2, 0.1) + dnorm(x, 40, 3), c(-Inf, Inf))),
    c(-2, 40), tolerance = 1e-6
  )
  # Broad peaks with little between them still count one by one.
  waves <- locate_modes(function(x) 1 + 0.1 * sin(4 * pi * x), c(0, 1))
  expect_equal(waves[1:2], c(0.125, 0.625), tolerance = 1e-6)
  # Both edges of a plateau do, to within the spacing of the scan.
  expect_equal(sort(locate_modes(function(x) dunif(x, 3, 5), c(-Inf, Inf))), c(3, 5),
               tolerance = 0.02)
})

test_that("small upper tails keep their relative accuracy", {
  integral <- cumulative_integral(dnorm)
  x <- c(5, 10, 20, 30)
  expect_equal(integral$upper(x) / pnorm(x, lower.tail = FALSE), rep(1, 4),
               tolerance = 1e-7)
  s <- as_survival_1d(pdf_fun = dnorm)
  expect_equal(s(x) / pnorm(x, lower.tail = FALSE), rep(1, 4), tolerance = 1e-7)
})

test_that("a separated mixture is integrated in full", {
  pdf <- function(x) 0.3 * dnorm(x, -400, 0.5) + 0.7 * dnorm(x, 900, 2)
  cdf <- as_cdf_1d(pdf_fun = pdf)
  expect_equal(cdf(c(-500, -400, 0, 900, 1000)), c(0, 0.15, 0.3, 0.65, 1),
               tolerance = 1e-8)
})

test_that("a peak too narrow to find is reported, and a hint finds it", {
  pdf <- function(x) dnorm(x, 20, 1e-6)
  expect_message(
    expect_message(
      total <- check_pdf_normalization(pdf, -Inf, Inf), "integrates to 0"
    ),
    "No probability mass"
  )
  expect_equal(total, 0)
  expect_equal(
    check_pdf_normalization(pdf, -Inf, Inf, hint = 20 + c(-1, 0, 1) * 1e-6), 1,
    tolerance = 1e-8
  )
})

test_that("an unnormalized density keeps its total", {
  integral <- cumulative_integral(function(x) 3 * dnorm(x, 50))
  expect_equal(integral$total(), 3, tolerance = 1e-8)
  expect_message(
    check_pdf_normalization(function(x) 3 * dnorm(x, 50), -Inf, Inf),
    "integrates to 3"
  )
})

test_that("a divergent or failing integral is NA, not a number", {
  expect_true(is.na(cumulative_integral(function(x) 1 / x, c(0, 1))$total()))
  broken <- cumulative_integral(function(x) stop("no"), c(0, 1))
  expect_true(is.na(broken$total()))
  expect_equal(cumulative_integral(dnorm)$lower(c(NA, 0)), c(NA, 0.5),
               tolerance = 1e-9)
})

test_that("a decreasing quantile function is rejected", {
  expect_error(qf_to_cdf(function(p) -qnorm(p))(0), "does not increase")
})
