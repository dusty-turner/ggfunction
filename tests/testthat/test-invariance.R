# Invariance tests
#
# These tests need no reference values. Each one states a relation that the
# mathematics guarantees, such as "changing units must not change the
# picture", and checks it over many cases. A relation catches errors that a
# comparison at a few familiar inputs (often the standard normal) cannot.

no_scales <- list(x = NULL, y = NULL)

# The first drawn layer whose stat has class `stat`, with `x`, `y`, `ymin` and
# `ymax` mapped back from panel space to data space.
built_in_data_space <- function(p, stat) {
  b <- suppressWarnings(ggplot_build(p))
  i <- layers_with_stat(b, stat)[1]
  d <- b$data[[i]]
  back <- function(scale, v) {
    inverse <- scale$get_transformation()$inverse
    ok <- is.finite(v)
    v[ok] <- inverse(v[ok])
    # An infinite limit means "open", on the side where the data values lie.
    v[!ok] <- v[!ok] * sign(diff(inverse(c(0.1, 0.2))))
    v
  }
  xs <- b$layout$panel_scales_x[[1]]
  ys <- b$layout$panel_scales_y[[1]]
  for (v in intersect(c("x", "qq_x"), names(d))) d[[v]] <- back(xs, d[[v]])
  for (v in intersect(c("y", "ymin", "ymax", "qq_ymin", "qq_ymax"), names(d))) {
    d[[v]] <- back(ys, d[[v]])
  }
  d
}

# ── Changing units ────────────────────────────────────────────────────────────

# x = shift + scale * z for a standard variable z.
units <- expand.grid(shift = c(0, -3, 40, 1e4), scale = c(1e-3, 0.2, 1, 50, 1e5))
# Leave out the pairs whose peak is too narrow to be located without a hint.
units <- units[units$scale > abs(units$shift) / 5000, ]

test_that("continuous shading follows a change of units", {
  z <- list(
    lower = c(-Inf, qnorm(0.975)), upper = c(qnorm(0.8), Inf),
    middle = qnorm(c(0.1, 0.7)), hdr = c(-1, 1) * qnorm(0.9)
  )
  for (i in seq_len(nrow(units))) {
    m <- units$shift[i]
    s <- units$scale[i]
    build <- function(...) {
      p <- ggplot() + geom_pdf(
        fun = dnorm, args = list(mean = m, sd = s), xlim = m + c(-4, 4) * s, ...
      )
      d <- ggplot_build(p)$data[[1]]
      d$z <- (d$x_eval - m) / s
      d
    }
    agrees <- function(d, shaded, ends) {
      near <- abs(d$z - ends[1]) < 1e-5 | abs(d$z - ends[2]) < 1e-5
      inside <- d$z > ends[1] & d$z < ends[2]
      expect_equal(shaded[!near], inside[!near], info = paste(m, s))
    }
    d <- build(p = 0.975)
    agrees(d, d$in_shade, z$lower)
    d <- build(p = 0.2, lower.tail = FALSE)
    agrees(d, d$in_shade, z$upper)
    d <- build(p_lower = 0.1, p_upper = 0.7)
    agrees(d, d$in_shade, z$middle)
    d <- build(shade_hdr = 0.8)
    agrees(d, d$in_shade, z$hdr)
  }
})

test_that("derived functions follow a change of units", {
  z <- c(-6, -2, -0.5, 0, 1, 3, 6)
  p <- c(1e-6, 0.01, 0.3, 0.5, 0.9, 1 - 1e-6)
  for (i in seq_len(nrow(units))) {
    m <- units$shift[i]
    s <- units$scale[i]
    x <- m + s * z
    pdf <- function(x) dnorm(x, m, s)
    cdf <- function(x) pnorm(x, m, s)
    hint <- range(x)
    info <- paste(m, s)
    expect_equal(as_cdf_1d(pdf_fun = pdf, hint = hint)(x), pnorm(z),
                 tolerance = 1e-8, info = info)
    expect_equal(as_survival_1d(pdf_fun = pdf, hint = hint)(x), pnorm(-z),
                 tolerance = 1e-8, info = info)
    expect_equal((as_qf_1d(cdf_fun = cdf, hint = hint)(p) - m) / s, qnorm(p),
                 tolerance = 1e-6, info = info)
    expect_equal((as_qf_1d(pdf_fun = pdf, hint = hint)(p) - m) / s, qnorm(p),
                 tolerance = 1e-6, info = info)
    expect_equal(s * as_pdf_1d(cdf_fun = cdf, hint = hint)(x), dnorm(z),
                 tolerance = 1e-4, info = info)
  }
})

test_that("empirical layers follow a change of units", {
  set.seed(11)
  z <- c(rnorm(15), rep(0.25, 3))
  status <- rep(c(1, 1, 0), 6)
  stats <- list(StatECDF, StatECDFBand, StatECHF, StatECHFBand, StatEPMF)
  surv_stats <- list(StatECDFKM, StatECDFKMBand, StatECHFNA, StatECHFNAInterval,
                     StatCensorMarks)
  compare <- function(stat, input) {
    base <- stat$compute_group(input(z), no_scales)
    for (s in c(1e-6, 3, 1e6)) {
      moved <- stat$compute_group(input(7 + s * z), no_scales)
      expect_equal((moved$x - 7) / s, base$x, tolerance = 1e-6)
      same <- setdiff(names(base), "x")
      expect_equal(moved[same], base[same], tolerance = 1e-10)
    }
  }
  for (stat in stats) compare(stat, function(x) data.frame(x = x))
  for (stat in surv_stats) {
    compare(stat, function(x) data.frame(x = x, status = status))
  }
})

# ── Transforming an axis ──────────────────────────────────────────────────────

axis_scales <- list(
  log = list(x = scale_x_log10, y = scale_y_log10),
  sqrt = list(x = scale_x_sqrt, y = scale_y_sqrt),
  reverse = list(x = scale_x_reverse, y = scale_y_reverse)
)

test_that("function layers show the same function on transformed axes", {
  shape <- 3
  rate <- 2
  g <- list(
    pdf = function(x) dgamma(x, shape, rate), cdf = function(x) pgamma(x, shape, rate),
    qf = function(p) qgamma(p, shape, rate),
    survival = function(x) pgamma(x, shape, rate, lower.tail = FALSE)
  )
  g$hf <- function(x) g$pdf(x) / g$survival(x)
  g$chf <- function(x) -log(g$survival(x))
  xlim <- c(0.2, 4)
  layers <- list(
    list(StatPDF, g$pdf, geom_pdf(fun = g$pdf, xlim = xlim, support = c(0, Inf))),
    list(StatCDF, g$cdf, geom_cdf(fun = g$cdf, xlim = xlim, support = c(0, Inf))),
    list(StatSurvival, g$survival,
         geom_survival(fun = g$survival, xlim = xlim, support = c(0, Inf))),
    list(StatHF, g$hf, geom_hf(fun = g$hf, xlim = xlim)),
    list(StatCHF, g$chf, geom_chf(fun = g$chf, xlim = xlim)),
    list(StatFunction1d, g$cdf, geom_function_1d_1d(fun = g$cdf, xlim = xlim))
  )
  for (tr in axis_scales) {
    for (l in layers) {
      p <- ggplot() + l[[3]] + tr$x() + tr$y()
      d <- built_in_data_space(p, class(l[[1]])[1])
      expect_gt(nrow(d), 10)
      expect_equal(range(d$x), xlim, tolerance = 1e-10)
      expect_equal(d$y, l[[2]](d$x), tolerance = 1e-8)
    }
    d <- built_in_data_space(
      ggplot() + geom_qf(fun = g$qf) + tr$x() + tr$y(), "StatQF"
    )
    keep <- d$x > 0 & d$x < 1
    expect_equal(d$y[keep], g$qf(d$x[keep]), tolerance = 1e-8)
  }
})

test_that("a highest density region is the same set on transformed axes", {
  # The points where the density crosses the cutoff, by definition of an HDR.
  f <- function(x) dgamma(x, 3, 2)
  cutoff <- stats::uniroot(function(k) {
    lo <- stats::uniroot(function(x) f(x) - k, c(0, 1), tol = 1e-12)$root
    hi <- stats::uniroot(function(x) f(x) - k, c(1, 20), tol = 1e-12)$root
    pgamma(hi, 3, 2) - pgamma(lo, 3, 2) - 0.8
  }, c(0.05, 0.5), tol = 1e-12)$root
  ends <- c(stats::uniroot(function(x) f(x) - cutoff, c(0, 1), tol = 1e-12)$root,
            stats::uniroot(function(x) f(x) - cutoff, c(1, 20), tol = 1e-12)$root)
  for (tr in c(list(list(x = function() NULL, y = function() NULL)), axis_scales)) {
    p <- ggplot() + tr$x() + tr$y() +
      geom_pdf(fun = f, xlim = c(0.1, 6), hdr_xlim = c(0, 40), shade_hdr = 0.8)
    d <- built_in_data_space(p, "StatPDF")
    expect_equal(range(d$x[d$in_shade]), ends, tolerance = 1e-4)
    expect_equal(d$y, f(d$x), tolerance = 1e-8)
    # The shading starts at the end point itself, not at the next grid point.
    step <- max(diff(sort(unique(d$x))))
    outside <- d$x[!d$in_shade]
    expect_lt(ends[1] - max(outside[outside < ends[1]]), step)
    expect_lt(min(outside[outside > ends[2]]) - ends[2], step)
  }
})

test_that("discrete function layers show the same steps on transformed axes", {
  # Shifted so that every atom is positive and fits every scale.
  pmf <- function(x) dbinom(x - 1, 5, 0.4)
  cdf <- function(x) pbinom(x - 1, 5, 0.4)
  sf <- function(x) pbinom(x - 1, 5, 0.4, lower.tail = FALSE)
  layers <- list(
    list("StatPMF", geom_pmf(fun = pmf, support = 1:6)),
    list("StatCDFDiscrete", geom_cdf_discrete(fun = cdf, support = 1:6, p = 0.5)),
    list("StatSurvivalDiscrete", geom_survival_discrete(fun = sf, support = 1:6, p = 0.5)),
    list("StatQFDiscrete", geom_qf_discrete(cdf_fun = cdf, support = 1:6, p = 0.5))
  )
  for (l in layers) {
    base <- built_in_data_space(ggplot() + l[[2]], l[[1]])
    for (tr in axis_scales) {
      d <- built_in_data_space(ggplot() + l[[2]] + tr$x() + tr$y(), l[[1]])
      d <- d[order(d$x), ]
      d$y[d$y == -Inf] <- 0 # the logarithm of zero
      expect_equal(d$x, base$x, tolerance = 1e-10)
      expect_equal(d$y, base$y, tolerance = 1e-10)
      expect_equal(d$in_shade, base$in_shade)
    }
  }
})

test_that("empirical layers show the same statistics on transformed axes", {
  set.seed(5)
  d <- data.frame(t = c(rexp(25) + 0.1, 1, 1), s = c(rbinom(25, 1, 0.7), 1, 0))
  x_plot <- ggplot(d, aes(x = t))
  s_plot <- ggplot(d, aes(x = t, status = s))
  q_plot <- ggplot(d, aes(sample = t))
  qq_band <- ggplot2::layer(stat = StatQQPlotBand, geom = "ribbon", position = "identity",
                            params = list(fun = qexp))
  cases <- list(
    list(x_plot, geom_ecdf(), c("StatECDFBand", "StatECDF")),
    list(x_plot, geom_echf(), c("StatECHFBand", "StatECHF")),
    list(x_plot, geom_epmf(), "StatEPMF"),
    list(q_plot, geom_eqf(), c("StatEQFBand", "StatEQF")),
    list(q_plot, geom_ppplot(fun = pexp, null_type = "continuous"),
         c("StatPPPlotBand", "StatPPPlot")),
    list(q_plot, geom_spplot(fun = pexp, null_type = "continuous"),
         c("StatSPPlotBand", "StatSPPlot")),
    list(q_plot, geom_qqplot(fun = qexp), c("StatQQPlotBandUnscaled", "StatQQPlot")),
    list(q_plot, qq_band, "StatQQPlotBand"),
    list(s_plot, geom_ecdf_km(),
         c("StatECDFKMBand", "StatECDFKM", "StatCensorMarks")),
    list(s_plot, geom_echf_na(), c("StatECHFNAInterval", "StatECHFNA"))
  )
  for (case in cases) {
    for (stat in case[[3]]) {
      base <- built_in_data_space(case[[1]] + case[[2]], stat)
      for (name in names(axis_scales)) {
        # Probabilities reach 0, which a log scale cannot show. Those cells
        # are compared on the other two scales.
        tr <- axis_scales[[name]]
        got <- built_in_data_space(case[[1]] + case[[2]] + tr$x() + tr$y(), stat)
        info <- paste(stat, name)
        expect_equal(nrow(got), nrow(base), info = info)
        cols <- intersect(c("x", "y", "ymin", "ymax", "qq_x", "qq_ymin", "qq_ymax"),
                          names(base))
        if (grepl("Band", stat)) cols <- setdiff(cols, "y") # filled in by the ribbon
        sorted <- function(df) {
          m <- as.matrix(df[cols])
          m[m == 0] <- 0
          m <- m[do.call(order, as.data.frame(round(m, 8))), , drop = FALSE]
          unname(m)
        }
        a <- sorted(got)
        b <- sorted(base)
        if (name == "log") {
          # Zero has no logarithm: the panel value is -Inf, or NA in the
          # columns that only record a baseline.
          b[b <= 0] <- -Inf
          a[is.na(a) | a <= 0] <- -Inf
        }
        expect_equal(a, b, tolerance = 1e-8, info = info)
      }
    }
  }
})

test_that("an increasing transformation of time leaves survival curves alone", {
  set.seed(8)
  time <- rexp(40)
  status <- rbinom(40, 1, 0.6)
  for (stat in list(StatECDFKM, StatECDFKMBand, StatECHFNA, StatECHFNAInterval,
                    StatCensorMarks)) {
    a <- stat$compute_group(data.frame(x = time, status = status), no_scales)
    b <- stat$compute_group(data.frame(x = log(time), status = status), no_scales)
    expect_equal(exp(b$x), a$x)
    expect_equal(b[names(b) != "x"], a[names(a) != "x"])
  }
})

# ── Routes to the same function ───────────────────────────────────────────────

test_that("every source gives the same distribution functions", {
  families <- list(
    normal = list(
      d = dnorm, p = pnorm, q = qnorm, support = c(-Inf, Inf), x = c(-3, -1, 0, 0.7, 2.5)
    ),
    exponential = list(
      d = function(x) dexp(x, 2), p = function(x) pexp(x, 2),
      q = function(p) qexp(p, 2), support = c(0, Inf), x = c(0.01, 0.2, 0.5, 1, 3)
    ),
    gamma = list(
      d = function(x) dgamma(x, 2.5), p = function(x) pgamma(x, 2.5),
      q = function(p) qgamma(p, 2.5), support = c(0, Inf), x = c(0.1, 1, 2.5, 6)
    ),
    beta = list(
      d = function(x) dbeta(x, 2, 3), p = function(x) pbeta(x, 2, 3),
      q = function(p) qbeta(p, 2, 3), support = c(0, 1), x = c(0.05, 0.3, 0.6, 0.9)
    )
  )
  for (name in names(families)) {
    f <- families[[name]]
    S <- function(x) 1 - f$p(x)
    h <- function(x) f$d(x) / S(x)
    x <- f$x
    p <- f$p(x)
    lower <- f$support[1]
    sources <- list(
      list(pdf_fun = f$d), list(cdf_fun = f$p), list(survival_fun = S),
      list(qf_fun = f$q), list(hf_fun = h)
    )
    names(sources) <- vapply(sources, names, "")
    for (src in names(sources)) {
      derive <- function(as_fun) {
        own <- c(as_pdf_1d = "pdf_fun", as_cdf_1d = "cdf_fun",
                 as_survival_1d = "survival_fun", as_qf_1d = "qf_fun",
                 as_hf_1d = "hf_fun")[[as_fun]]
        arg <- sources[[src]]
        if (src == own) names(arg) <- "fun"
        do.call(as_fun, c(arg, list(support = f$support),
                          if (src == "hf_fun" && src != own) list(hf_lower = lower)))
      }
      info <- paste(name, src)
      expect_equal(derive("as_cdf_1d")(x), p, tolerance = 1e-6, info = info)
      expect_equal(derive("as_survival_1d")(x), 1 - p, tolerance = 1e-6, info = info)
      expect_equal(derive("as_qf_1d")(p), x, tolerance = 1e-5, info = info)
      expect_equal(derive("as_pdf_1d")(x), f$d(x), tolerance = 1e-3, info = info)
      expect_equal(derive("as_hf_1d")(x), h(x), tolerance = 1e-3, info = info)
    }
  }
})

test_that("derived functions are right at and beyond the ends of the support", {
  a <- 2
  b <- 3
  s <- c(0, 1)
  pdf <- function(x) dbeta(x, a, b)
  cdf <- function(x) pbeta(x, a, b)
  qf <- function(p) qbeta(p, a, b)
  sf <- function(x) pbeta(x, a, b, lower.tail = FALSE)
  hf <- function(x) pdf(x) / sf(x)
  x <- c(-Inf, -1, 0, 0.3, 0.8, 1, 2, Inf, NA)

  for (f in list(pdf_to_cdf(pdf, support = s), qf_to_cdf(qf, support = s),
                 hf_to_cdf(hf, support = s), survival_to_cdf(sf))) {
    expect_equal(f(x), cdf(x), tolerance = 1e-6)
  }
  expect_equal(pdf_to_survival(pdf, support = s)(x), sf(x), tolerance = 1e-8)
  expect_equal(chf_to_survival(function(x) -log(sf(x)))(x), sf(x))
  for (f in list(hf_to_chf(hf, support = s), survival_to_chf(sf))) {
    expect_equal(f(x), -log(sf(x)), tolerance = 1e-8)
  }
  expect_equal(hf_to_pdf(hf, support = s)(x), pdf(x), tolerance = 1e-8)
  # One-sided differences at the end points are good to about 1e-4.
  finite <- is.finite(x)
  expect_equal(cdf_to_pdf(cdf, support = s)(x[finite]), pdf(x[finite]), tolerance = 1e-4)
  below_one <- c(-1, 0, 0.3, 0.8)
  expect_equal(survival_to_hf(sf, support = s)(below_one), hf(below_one), tolerance = 1e-4)
  expect_equal(cdf_to_qf(cdf, support = s)(c(0, 0.2, 0.5, 1, NA)), qf(c(0, 0.2, 0.5, 1, NA)),
               tolerance = 1e-8)
})

test_that("a CDF is inverted wherever its mass lies", {
  p <- c(1e-6, 0.01, 0.5, 0.99, 1 - 1e-6)
  for (mean in c(-1e6, -300, -5, 0, 5, 300, 1e6)) {
    for (sd in c(1, 40)) {
      q <- cdf_to_qf(function(x) pnorm(x, mean, sd))(p)
      expect_equal((q - mean) / sd, qnorm(p), tolerance = 1e-5)
    }
  }
  expect_equal(cdf_to_qf(pexp, support = c(0, Inf))(p), qexp(p), tolerance = 1e-6)
  expect_equal(cdf_to_qf(function(x) pexp(-x, lower.tail = FALSE), support = c(-Inf, 0))(p),
               -qexp(p, lower.tail = FALSE), tolerance = 1e-6)
})

test_that("every discrete source gives the same steps and shading", {
  n <- 6
  prob <- 0.35
  pmf <- function(x) dbinom(x, n, prob)
  cdf <- function(x) pbinom(x, n, prob)
  sf <- function(x) pbinom(x, n, prob, lower.tail = FALSE)
  shading <- list(
    list(), list(p = 0.3), list(p = 0.3, lower.tail = FALSE),
    list(p_lower = 0.2, p_upper = 0.8),
    list(p_lower = 0.2, p_upper = 0.8, shade_outside = TRUE)
  )
  run <- function(stat, src, extra) {
    do.call(stat$compute_group, c(
      list(data.frame(group = 1), no_scales, support = 0:n), src, extra
    ))
  }
  for (extra in shading) {
    shade <- StatPMF$compute_group
    reference <- do.call(shade, c(
      list(data.frame(group = 1), no_scales, fun = pmf, support = 0:n), extra
    ))$in_shade
    for (src in list(list(fun = cdf), list(pmf_fun = pmf), list(survival_fun = sf))) {
      out <- run(StatCDFDiscrete, src, extra)
      expect_equal(out$cdf, cdf(0:n))
      expect_equal(out$in_shade, reference)
    }
    for (src in list(list(fun = sf), list(pmf_fun = pmf), list(cdf_fun = cdf))) {
      out <- run(StatSurvivalDiscrete, src, extra)
      expect_equal(out$survival, sf(0:n))
      expect_equal(out$in_shade, reference)
    }
    for (src in list(list(fun = function(p) qbinom(p, n, prob)), list(pmf_fun = pmf),
                     list(cdf_fun = cdf), list(survival_fun = sf))) {
      out <- run(StatQFDiscrete, src, extra)
      expect_equal(out$p_right, cdf(0:n), tolerance = 1e-12)
      expect_equal(out$in_shade, reference)
    }
  }
})

test_that("a display window does not change what it shows", {
  cdf <- function(x) pbinom(x, 20, 0.5)
  sf <- function(x) pbinom(x, 20, 0.5, lower.tail = FALSE)
  g <- data.frame(group = 1)
  for (extra in list(list(), list(p = 0.4), list(p = 0.4, lower.tail = FALSE),
                     list(p_lower = 0.3, p_upper = 0.7))) {
    compare <- function(stat, src, cols, atom) {
      full <- do.call(stat$compute_group, c(list(g, no_scales, support = 0:20), src, extra))
      part <- suppressMessages(suppressWarnings(
        do.call(stat$compute_group, c(list(g, no_scales, xlim = c(8, 13)), src, extra))
      ))
      full <- full[full[[atom]] >= 8 & full[[atom]] <= 13, ]
      expect_equal(part[cols], full[cols], ignore_attr = TRUE)
    }
    for (src in list(list(fun = cdf), list(survival_fun = sf))) {
      compare(StatCDFDiscrete, src, c("x", "cdf", "cdf_prev", "in_shade"), "x_eval")
    }
    for (src in list(list(fun = sf), list(cdf_fun = cdf))) {
      compare(StatSurvivalDiscrete, src,
              c("x", "survival", "survival_prev", "in_shade"), "x_eval")
    }
    for (src in list(list(cdf_fun = cdf), list(survival_fun = sf))) {
      compare(StatQFDiscrete, src, c("q", "p_left", "p_right", "in_shade"), "q")
    }
  }
})

# ── Reflection ────────────────────────────────────────────────────────────────

test_that("the upper tail of X is the lower tail of -X", {
  set.seed(2)
  for (i in 1:40) {
    mass <- stats::rmultinom(1, 40, rep(1, 8))[, 1] / 40
    for (p in c(0.1, 0.25, 0.5, 0.9)) {
      upper <- pmf_shade_index(mass, p = p, lower.tail = FALSE)
      mirrored <- rev(pmf_shade_index(rev(mass), p = p))
      expect_equal(upper, mirrored)
    }
    expect_equal(as.character(discrete_hdr_probs(mass, c(0.5, 0.8))),
                 rev(as.character(discrete_hdr_probs(rev(mass), c(0.5, 0.8))))) |>
      suppressMessages()
  }
})

test_that("shaded sets have the probability they claim", {
  # Each tail is the smallest one with mass at least p, and masses in
  # fortieths make many targets attainable exactly.
  set.seed(4)
  for (i in 1:60) {
    mass <- stats::rmultinom(1, 40, rep(1, 9))[, 1] / 40
    p <- sample(1:39, 1) / 40
    shaded <- pmf_shade_index(mass, p = p)
    k <- sum(shaded)
    expect_equal(shaded, seq_along(mass) <= k)
    expect_gte(sum(mass[shaded]), p - 1e-9)
    expect_lt(sum(mass[seq_len(k - 1)]), p - 1e-9)
  }
})

# ── Relations between empirical estimators ────────────────────────────────────

test_that("without censoring, Kaplan-Meier is one minus the ECDF", {
  set.seed(6)
  x <- c(round(rexp(30), 2), 0.5, 0.5)
  km <- StatECDFKM$compute_group(data.frame(x = x, status = 1), no_scales)
  ec <- StatECDF$compute_group(data.frame(x = x), no_scales)
  km <- km[km$jump, ]
  expect_equal(km$x, ec$x)
  expect_equal(km$y, 1 - ec$y)
  expect_equal(km$y_prev, 1 - ec$y_prev)

  # Greenwood's variance is then the binomial one, S (1 - S) / n.
  tab <- .tabulate_km(x, rep(1, length(x)), na.rm = FALSE)
  keep <- tab$surv > 0
  expect_equal(tab$var_surv[keep], (tab$surv * (1 - tab$surv) / length(x))[keep])
})

test_that("splitting a tied time into close times moves the estimates little", {
  time <- c(1, 2, 2, 3, 4)
  apart <- c(1, 2, 2 + 1e-9, 3, 4)
  a <- .tabulate_km(time, rep(1, 5), na.rm = FALSE)
  b <- .tabulate_km(apart, rep(1, 5), na.rm = FALSE)[-2, ]
  expect_equal(a$surv, b$surv)
  # Nelson-Aalen treats ties as one jump d / n, so it is smaller with ties.
  expect_true(all(a$chf <= b$chf + 1e-12))
})

test_that("a censored observation after the last event changes no estimate", {
  time <- c(1, 2, 3, 5)
  status <- c(1, 0, 1, 0)
  a <- .tabulate_km(time, status, na.rm = FALSE)
  b <- .tabulate_km(c(1, 2, 3, 50), status, na.rm = FALSE)
  expect_equal(a, b)
})

test_that("bands of a sample with one distinct value are complete", {
  eps <- dkw_halfwidth(6, 0.95)
  d <- data.frame(x = rep(2, 6))
  ecdf_band <- StatECDFBand$compute_group(d, no_scales)
  expect_equal(unique(ecdf_band$ymin), c(0, 1 - eps))
  expect_equal(unique(ecdf_band$ymax), c(eps, 1))
  echf_band <- StatECHFBand$compute_group(d, no_scales)
  expect_equal(unique(echf_band$ymin), c(0, -log(eps)))
  expect_equal(unique(echf_band$ymax), c(-log(1 - eps), Inf))
  eqf_band <- StatEQFBand$compute_group(d, no_scales)
  expect_setequal(eqf_band$ymin, c(-Inf, 2))
  expect_setequal(eqf_band$ymax, c(2, Inf))
  expect_equal(range(eqf_band$x), c(0, 1))
})

test_that("diagnostic bands of a single observation use n = 1", {
  d <- data.frame(x = 0.3)
  eps <- dkw_halfwidth(1, 0.5)
  pp <- StatPPPlotBand$compute_group(d, no_scales, level = 0.5)
  expect_equal(pp$ymin, pmax(0, pp$x - eps))
  sp <- StatSPPlotBand$compute_group(d, no_scales, level = 0.5)
  expect_equal(sp$ymin, sp_transform(pmax(0, pp$x - eps)))
  qq <- StatQQPlotBand$compute_group(d, no_scales, level = 0.5, fun = qunif)
  expect_equal(unique(qq$n), 1)
  expect_false(anyNA(qq$ymin))
})

test_that("the EQF inverts the ECDF, and so do their bands", {
  set.seed(9)
  for (n in c(5, 23, 40)) {
    x <- round(rnorm(n), 1)
    d <- data.frame(x = x)
    ec <- StatECDF$compute_group(d, no_scales)
    eq <- StatEQF$compute_group(d, no_scales)
    expect_equal(eq$x, ec$y)
    expect_equal(eq$y, ec$x)

    # The value x lies in the EQF band at p exactly when p lies in the ECDF
    # band at x: Q_n(p - eps) <= x <= Q_n(p + eps).
    at <- function(band, v) {
      # The last row at or before v holds there (steps are right-continuous).
      band[max(which(band$x <= v)), ]
    }
    ec_band <- StatECDFBand$compute_group(d, no_scales)
    eq_band <- StatEQFBand$compute_group(d, no_scales)
    sorted <- sort(unique(x))
    gaps <- head(sorted, -1) + diff(sorted) / 2
    grid_p <- setdiff(seq(0.0137, 0.99, length.out = 41), c(ec_band$ymin, ec_band$ymax))
    for (p in grid_p) {
      q <- at(eq_band, p)
      in_eq <- q$ymin <= gaps & gaps <= q$ymax
      in_ec <- vapply(gaps, function(v) {
        b <- at(ec_band, v)
        b$ymin <= p && p <= b$ymax
      }, logical(1))
      expect_equal(in_eq, in_ec, info = paste(n, p))
    }
  }
})

test_that("the ECHF band is the ECDF band on the hazard scale", {
  set.seed(10)
  d <- data.frame(x = rexp(30))
  cdf <- StatECDFBand$compute_group(d, no_scales)
  chf <- StatECHFBand$compute_group(d, no_scales, band_max = Inf)
  cdf <- cdf[is.finite(cdf$x) & cdf$ymin < 1, ]
  chf <- chf[is.finite(chf$x), ]
  expect_equal(chf$x, cdf$x)
  expect_equal(chf$ymin, -log1p(-cdf$ymin))
  expect_equal(chf$ymax, -log1p(-cdf$ymax))
})

test_that("PP, SP and QQ bands accept the same samples as the ECDF band", {
  # The ECDF band contains F_0 at every point if and only if every PP point
  # lies in its band, up to the choice of plotting position. Here the bands
  # are compared with each other, which is exact.
  set.seed(12)
  d <- data.frame(sample = rnorm(25))
  pp <- StatPPPlotBand$compute_group(d, no_scales)
  sp <- StatSPPlotBand$compute_group(d, no_scales)
  qq <- StatQQPlotBand$compute_group(d, no_scales, fun = qnorm)
  expect_equal(sp$ymin, sp_transform(pp$ymin))
  expect_equal(sp$ymax, sp_transform(pp$ymax))
  eps <- dkw_halfwidth(25, 0.95)
  expect_equal(pnorm(qq$ymin), pmax(0, qq$p - eps))
  expect_equal(pnorm(qq$ymax), pmin(1, qq$p + eps))
})
