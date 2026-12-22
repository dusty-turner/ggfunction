# Empirical/KM/Nelson-Aalen and diagnostic correctness: confidence-band
# domains, observation-domain anchors, band caps, and raw diagnostic inputs.

test_that("the equal-precision KM band has no false terminal interval", {
  d <- data.frame(
    x = 1:5,
    status = rep(1L, 5),
    group = 1
  )

  band <- StatECDFKMBand$compute_group(
    d,
    scales = list(x = NULL, y = NULL),
    level = 0.95,
    ep_range = c(0.2, 0.8)
  )

  # Without censoring a(t) = 1 - S(t), so the events at 1, 2, 3 and 4 are in
  # the domain, and the half-width on the arcsine scale is c / (2 sqrt(n)).
  center <- asin(sqrt(c(0.8, 0.6, 0.4, 0.2)))
  half <- .ep_critical_value(0.2, 0.8, 0.05) / (2 * sqrt(5))
  reference <- band[!duplicated(band$x, fromLast = TRUE), ]
  expect_equal(reference$x, 1:4)
  expect_equal(reference$ymin[1:3], sin(pmax(0, center - half))[1:3]^2)
  expect_equal(reference$ymax[1:3], sin(pmin(pi / 2, center + half))[1:3]^2)

  # The band ends at the last event in the domain, with the limits that hold
  # until then. The event at 5 has no defined variance.
  expect_equal(reference$ymin[4], reference$ymin[3])
  expect_equal(reference$ymax[4], reference$ymax[3])
  expect_true(all(band$ymax > band$ymin))
})

test_that("the KM band covers only event times inside ep_range", {
  set.seed(3)
  d <- data.frame(x = rexp(60), status = rbinom(60, 1, 0.8), group = 1)
  tab <- .tabulate_km(d$x, d$status, na.rm = FALSE)
  G <- cumsum(tab$n_event / (tab$n_risk * (tab$n_risk - tab$n_event)))
  a <- 60 * G / (1 + 60 * G)

  for (range in list(c(0.05, 0.95), c(0.1, 0.5), c(0.3, 0.9))) {
    band <- StatECDFKMBand$compute_group(
      d, scales = list(x = NULL, y = NULL), ep_range = range
    )
    inside <- which(is.finite(a) & a >= range[1] & a <= range[2])
    expect_equal(min(band$x), tab$time[min(inside)])
    expect_equal(max(band$x), tab$time[max(inside)])
  }
})

test_that("the KM band needs two events in its domain", {
  # Without censoring the four events have a(t) = 0.25, 0.5, 0.75 and 1.
  tab <- .tabulate_km(1:4, rep(1L, 4), na.rm = FALSE)
  expect_equal(.km_ep_band(tab, ep_range = c(0.3, 0.8))$x, c(2, 3))
  # An event at an end point of the domain belongs to it.
  expect_equal(.km_ep_band(tab, ep_range = c(0.5, 0.75))$x, c(2, 3))
  expect_equal(nrow(.km_ep_band(tab, ep_range = c(0.3, 0.6))), 0)
})

test_that("Nelson-Aalen intervals are H -/+ z sqrt(sum d / n^2)", {
  time <- c(2, 2, 3, 5, 5, 5, 7, 8)
  status <- c(1, 0, 1, 1, 1, 0, 0, 1)
  # Events at 2, 3, 5 and 8, with 8, 6, 5 and 1 at risk.
  hazard <- cumsum(c(1 / 8, 1 / 6, 2 / 5, 1))
  se <- sqrt(cumsum(c(1 / 8^2, 1 / 6^2, 2 / 5^2, 1)))
  for (level in c(0.5, 0.95)) {
    z <- qnorm((1 + level) / 2)
    d <- StatECHFNAInterval$compute_group(
      data.frame(x = time, status = status), list(x = NULL, y = NULL), level = level
    )
    expect_equal(d$x, c(2, 3, 5, 8))
    expect_equal(d$ymin, pmax(0, hazard - z * se))
    expect_equal(d$ymax, hazard + z * se)
  }
})

test_that("curves without events are flat over the follow-up", {
  no_scales <- list(x = NULL, y = NULL)
  d <- data.frame(x = c(3, 1, 2), status = 0)
  km <- StatECDFKM$compute_group(d, no_scales)
  expect_equal(km$x, c(1, 3))
  expect_equal(km$survival, c(1, 1))
  na <- StatECHFNA$compute_group(d, no_scales)
  expect_equal(na$x, c(1, 3))
  expect_equal(na$y, c(0, 0))
  for (out in list(km, na)) {
    expect_false(any(out$jump))
    expect_equal(out$y_prev, out$y)
  }
  expect_equal(nrow(StatECDFKM$compute_group(d[1, ], no_scales)), 1)
  expect_equal(nrow(StatECHFNA$compute_group(d[1, ], no_scales)), 1)
  expect_equal(StatCensorMarks$compute_group(d, no_scales)$x, c(1, 2, 3))
})

test_that("unusable censored observations are dropped with one warning", {
  d <- data.frame(x = c(1, 2, NA, 4, Inf), status = c(1, NA, 0, 0, 0))
  expect_warning(marks <- .censoring_times(d$x, d$status, na.rm = FALSE), "Removed 3")
  expect_equal(marks, 4)
  expect_no_warning(.censoring_times(d$x, d$status, na.rm = TRUE))
  expect_no_warning(.censoring_times(c(1, 4), c(1, 0), na.rm = FALSE))
  expect_equal(.observed_time_range(d$x, d$status), c(1, 4))
  expect_null(.observed_time_range(c(NA, 1), c(1, NA)))
})

test_that("ep_range = NULL uses every event time with a finite variance", {
  d <- data.frame(x = 1:5, status = rep(1L, 5), group = 1)
  band <- StatECDFKMBand$compute_group(
    d, scales = list(x = NULL, y = NULL), ep_range = NULL
  )
  expect_equal(unique(band$x), 1:4)
  expect_true(all(band$ymax > band$ymin))
  half <- .ep_critical_value(0.2, 0.8, 0.05) / (2 * sqrt(5))
  expect_equal(band$ymin[1], sin(asin(sqrt(0.8)) - half)^2)
})

test_that("the EP critical value matches its reference and rejects bad domains", {
  expect_equal(.ep_critical_value(0.1, 0.8, 0.05), 2.98672415, tolerance = 1e-8)
  expect_equal(.ep_critical_value(0.2, 0.8, 0.05), 2.90292769, tolerance = 1e-8)
  expect_error(.ep_critical_value(0.8, 0.2, 0.05), "0 < a_L < a_U < 1")
  expect_error(.ep_critical_value(0.5, 0.5, 0.05), "0 < a_L < a_U < 1")
  for (bad in list(c(0.8, 0.2), c(0.5, 0.5), c(0, 0.5), c(0.5, 1), c(NA, 0.5),
                   c(0.5, Inf), 0.5, c(0.1, 0.5, 0.9), c("0.1", "0.9"))) {
    expect_error(validate_ep_range(bad), "ep_range")
  }
  expect_equal(validate_ep_range(c(0.1, 0.9)), c(0.1, 0.9))
  for (bad in list(c(0, 0.5), c(0.5, 1), c(NA, 0.5), c(0.5, Inf))) {
    expect_error(.ep_critical_value(bad[1], bad[2], 0.05), "0 < a_L < a_U < 1")
  }
  expect_error(geom_ecdf_km(ep_range = c(0.9, 0.1)), "ep_range")
})

test_that("the EP critical value is the largest root at every level", {
  tail_prob <- function(x, a_L, a_U) {
    L <- log(a_U * (1 - a_L) / (a_L * (1 - a_U)))
    4 * dnorm(x) / x + dnorm(x) * (x - 1 / x) * L
  }
  for (level in c(0.5, 0.8, 0.9, 0.99, 1 - 1e-6)) {
    crit <- .ep_critical_value(0.05, 0.95, 1 - level)
    expect_equal(tail_prob(crit, 0.05, 0.95), 1 - level, tolerance = 1e-6)
    beyond <- seq(crit + 1e-6, crit + 20, length.out = 500)
    expect_true(all(tail_prob(beyond, 0.05, 0.95) < 1 - level))
  }

  # A band is never narrower than a pointwise interval, and wider bands go
  # with higher levels, also where the approximation has no root.
  levels <- c(0.01, 0.1, 0.3, 0.5, 0.7, 0.9, 0.99)
  crit <- vapply(1 - levels, .ep_critical_value, numeric(1), a_L = 0.4, a_U = 0.6)
  expect_true(all(crit >= qnorm(1 - (1 - levels) / 2)))
  expect_false(is.unsorted(crit))
})

test_that("confidence levels are validated by every layer with a band", {
  ctors <- list(
    function(level) geom_ecdf(level = level),
    function(level) geom_eqf(level = level),
    function(level) geom_echf(level = level),
    function(level) geom_ecdf_km(level = level),
    function(level) geom_echf_na(level = level),
    function(level) geom_ppplot(fun = pnorm, null_type = "continuous", level = level),
    function(level) geom_spplot(fun = pnorm, null_type = "continuous", level = level),
    function(level) geom_qqplot(fun = qnorm, level = level)
  )
  for (ctor in ctors) {
    for (bad in list(0, 1, 95, -0.1, NA_real_, c(0.9, 0.95), "0.95")) {
      expect_error(ctor(bad), "level")
    }
    expect_no_error(ctor(0.5))
  }
})

test_that("degenerate data omit the band with a warning, never qnorm", {
  d <- data.frame(x = c(2, 2), status = c(1L, 1L), group = 1)
  expect_warning(
    band <- StatECDFKMBand$compute_group(
      d, scales = list(x = NULL, y = NULL), level = 0.95
    ),
    "No valid domain"
  )
  expect_equal(nrow(band), 0)
})

test_that("nonterminal Greenwood errors match survival::survfit", {
  skip_if_not_installed("survival")
  set.seed(7)
  time <- round(rexp(30, 0.4), 2)
  status <- rbinom(30, 1, 0.7)
  tab <- .tabulate_km(time, status, na.rm = FALSE)
  fit <- survival::survfit(
    survival::Surv(time, status) ~ 1, conf.type = "plain"
  )
  fit_events <- fit$n.event > 0
  nonterminal <- is.finite(tab$var_surv)
  expect_equal(tab$surv[nonterminal], fit$surv[fit_events][nonterminal],
               tolerance = 1e-10)
  expect_equal(
    sqrt(tab$var_surv[nonterminal]),
    fit$std.err[fit_events][nonterminal] * fit$surv[fit_events][nonterminal],
    tolerance = 1e-8
  )
})

test_that("curves extend through trailing follow-up without a jump", {
  d <- data.frame(time = c(1, 10), status = c(1L, 0L))

  b <- ggplot_build(
    ggplot(d, aes(time, status = status)) +
      geom_ecdf_km(conf_int = FALSE, censor_marks = FALSE)
  )$data[[1]]
  expect_equal(max(b$x), 10)
  expect_equal(tail(b$y, 1), 0.5)
  expect_false(tail(b$jump, 1))

  b_na <- ggplot_build(
    ggplot(d, aes(time, status = status)) +
      geom_echf_na(conf_int = FALSE)
  )$data[[1]]
  expect_equal(max(b_na$x), 10)
  expect_equal(tail(b_na$y, 1), 0.5)
  expect_false(tail(b_na$jump, 1))
})

test_that("all-censored data keep the observation domain", {
  d <- data.frame(time = 1:3, status = 0L)

  km <- ggplot_build(
    ggplot(d, aes(time, status = status)) +
      geom_ecdf_km(conf_int = FALSE, censor_marks = FALSE)
  )$data[[1]]
  expect_gt(nrow(km), 0)
  expect_true(all(km$y == 1))
  expect_equal(range(km$x), c(1, 3))
  expect_true(all(!km$jump))

  na <- ggplot_build(
    ggplot(d, aes(time, status = status)) +
      geom_echf_na(conf_int = FALSE)
  )$data[[1]]
  expect_true(all(na$y == 0))
  expect_true(all(!na$jump))
})

test_that("anchors draw no vertical segments or event points", {
  d <- data.frame(time = c(1, 10), status = c(1L, 0L))
  p <- ggplot(d, aes(time, status = status)) +
    geom_ecdf_km(conf_int = FALSE, censor_marks = FALSE)
  segs <- layer_grobs(p, 1, "segments")
  # Vertical jump segments: x == xend. Only the single event at t = 1 jumps.
  verticals <- 0L
  for (g in segs) {
    verticals <- verticals + sum(abs(as.numeric(g$x0) - as.numeric(g$x1)) < 1e-9)
  }
  expect_equal(verticals, 1L)

  # All-censored: no jumps at all.
  d2 <- data.frame(time = 1:3, status = 0L)
  p2 <- ggplot(d2, aes(time, status = status)) +
    geom_ecdf_km(conf_int = FALSE, censor_marks = FALSE)
  segs2 <- layer_grobs(p2, 1, "segments")
  verticals2 <- 0L
  for (g in segs2) {
    verticals2 <- verticals2 + sum(abs(as.numeric(g$x0) - as.numeric(g$x1)) < 1e-9)
  }
  expect_equal(verticals2, 0L)
})

test_that("the band stops at its last event, before late censoring", {
  d <- data.frame(
    time = c(1, 2, 3, 4, 10),
    status = c(1L, 1L, 1L, 1L, 0L)
  )
  b <- ggplot_build(
    ggplot(d, aes(time, status = status)) +
      geom_ecdf_km(censor_marks = FALSE, ep_range = c(0.2, 0.8))
  )
  # The curve reaches the end of follow-up; the band claims nothing there.
  expect_equal(max(b$data[[1]]$x), 4)
  expect_equal(max(b$data[[2]]$x), 10)
})

test_that("each grouped curve stops at its own follow-up", {
  d <- data.frame(
    g = rep(c("a", "b"), each = 3),
    time = c(1, 1.5, 2, 1, 5, 10),
    status = c(1L, 1L, 0L, 1L, 1L, 0L)
  )
  b <- ggplot_build(
    ggplot(d, aes(time, status = status, colour = g)) +
      geom_ecdf_km(conf_int = FALSE, censor_marks = FALSE)
  )$data[[1]]
  expect_equal(max(b$x[b$group == 1]), 2)
  expect_equal(max(b$x[b$group == 2]), 10)
})

test_that("censor marks do not change the trained x domain", {
  d <- data.frame(time = c(1, 2, 3, 10), status = c(1L, 1L, 1L, 0L))
  p_with <- ggplot(d, aes(time, status = status)) +
    geom_ecdf_km(conf_int = FALSE, censor_marks = TRUE)
  p_without <- ggplot(d, aes(time, status = status)) +
    geom_ecdf_km(conf_int = FALSE, censor_marks = FALSE)
  expect_equal(plot_x_range(p_with), plot_x_range(p_without))
})

# --- band_max semantics ---

test_that("band_max = Inf keeps genuinely unbounded upper ECHF bounds", {
  d <- data.frame(x = 1:10)

  unbounded <- StatECHFBand$compute_group(
    d, scales = list(x = NULL, y = NULL), band_max = Inf
  )
  expect_true(any(is.infinite(unbounded$ymax)))

  # The default cap log(2n) bounds the finite limits; limits above it are
  # open-ended rather than flattened at the cap.
  default <- StatECHFBand$compute_group(
    d, scales = list(x = NULL, y = NULL), band_max = NULL
  )
  default_finite <- is.finite(default$ymax)
  expect_true(any(!default_finite))
  expect_lte(max(default$ymax[default_finite]), log(20))

  finite <- StatECHFBand$compute_group(
    d, scales = list(x = NULL, y = NULL), band_max = 0.8
  )
  finite_ymax <- finite$ymax[is.finite(finite$ymax)]
  expect_gt(length(finite_ymax), 0)
  expect_lte(max(finite_ymax), 0.8)
  expect_true(all(finite$ymax[!is.finite(finite$ymax)] == Inf))
  expect_true(all(finite$ymin <= finite$ymax))
  expect_true(all(finite$ymin <= 0.8))
  # The band stops where its lower limit leaves [0, 0.8]: the last retained
  # level holds up to the first omitted observation, not past it.
  eps <- sqrt(log(2 / 0.05) / 20)
  first_omitted <- which(-log1p(-pmax(0, (1:10) / 10 - eps)) > 0.8)[1]
  expect_equal(max(finite$x), first_omitted)
})

test_that("band_max is validated", {
  d <- data.frame(x = 1:10)
  for (bad in list(-1, NA_real_, NaN, c(1, 2), "a")) {
    expect_error(
      StatECHFBand$compute_group(
        d, scales = list(x = NULL, y = NULL), band_max = bad
      ),
      "band_max"
    )
  }
})

test_that("infinite upper bounds render at the visible panel edge", {
  d <- data.frame(x = 1:10)
  p <- ggplot(d, aes(x = x)) + geom_echf(band_max = Inf)
  g <- ggplotGrob(p)
  polys <- find_grobs(g, c("polygon", "ribbon"))
  expect_gt(length(polys), 0)
  ys <- unlist(lapply(polys, function(gr) as.numeric(gr$y)))
  expect_true(all(is.finite(ys)))
  expect_gte(max(ys), 0.99)
})

# --- raw diagnostic samples under transformed output scales ---

test_that("QQ diagnostics keep raw samples under log output scales", {
  d <- data.frame(value = c(1, 10, 100))
  b <- ggplot_build(
    ggplot(d, aes(sample = value)) +
      geom_qqplot(
        fun = qlnorm,
        a = 0.5,
        conf_int = FALSE,
        identity_line = FALSE
      ) +
      scale_x_log10() +
      scale_y_log10()
  )$data[[1]]

  expect_equal(b$sample, c(1, 10, 100))
  expect_equal(b$p, c(1 / 6, 1 / 2, 5 / 6))
  expect_equal(b$y, c(0, 1, 2))
  expect_equal(
    b$x,
    qnorm(ppoints(3, a = 0.5)) / log(10),
    tolerance = 1e-12
  )
})

test_that("PP and SP raw computed columns are identical on identity and log scales", {
  d <- data.frame(value = qlnorm(seq(0.1, 0.9, length.out = 9)))
  raw_cols <- c("p", "theoretical", "observed", "sample")

  for (ctor in list(
    function(...) geom_ppplot(..., fun = plnorm, conf_int = FALSE, identity_line = FALSE),
    function(...) geom_spplot(..., fun = plnorm, conf_int = FALSE, identity_line = FALSE)
  )) {
    b_id <- ggplot_build(ggplot(d, aes(sample = value)) + ctor())
    b_log <- ggplot_build(
      ggplot(d, aes(sample = value)) + ctor() + scale_y_log10()
    )
    i <- which(vapply(b_id$data, function(df) "sample" %in% names(df), logical(1)))[1]
    expect_equal(b_id$data[[i]][raw_cols], b_log$data[[i]][raw_cols])
  }
})

test_that("legacy aes(x=) input warns on identity scales and aborts on transforms", {
  d <- data.frame(x = rlnorm(12))
  expect_warning(
    ggplot_build(
      ggplot(d, aes(x = x)) + geom_ppplot(fun = plnorm, conf_int = FALSE)
    ),
    "deprecated"
  )
  expect_error(
    ggplot_build(
      ggplot(d, aes(x = x)) +
        geom_ppplot(fun = plnorm, conf_int = FALSE) +
        scale_x_log10()
    ),
    "sample"
  )
})

test_that("discrete-null point diagnostics work without null_type", {
  d <- data.frame(x = rep(0:1, each = 50))
  expect_no_error(
    ggplot_build(
      ggplot(d, aes(sample = x)) +
        geom_ppplot(
          fun = function(x) pbinom(x, 1, 0.5),
          null_type = "discrete",
          conf_int = FALSE
        )
    )
  )
  expect_error(
    geom_ppplot(
      fun = function(x) pbinom(x, 1, 0.5),
      null_type = "discrete",
      conf_int = TRUE
    ),
    "continuous"
  )
  expect_error(geom_ppplot(fun = pnorm, conf_int = TRUE), "null_type")
  expect_error(geom_spplot(fun = pnorm, conf_int = TRUE), "null_type")
  expect_error(
    geom_spplot(fun = pnorm, null_type = "discrete", conf_int = TRUE),
    "continuous"
  )
})
