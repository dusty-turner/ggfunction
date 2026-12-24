# Helpers behind geom_function_2d_1d()'s function contours.

# --- break resolver ---------------------------------------------------------

test_that("the break resolver uses pretty() without controls", {
  expect_equal(function2d_contour_breaks(c(0.13, 1.87)), pretty(c(0.13, 1.87), n = 10))
  expect_equal(function2d_contour_breaks(c(-3, 7)), pretty(c(-3, 7), n = 10))
})

test_that("numeric breaks are returned unchanged", {
  expect_identical(function2d_contour_breaks(c(0, 1), bins = 3, breaks = c(5, 1, 2)), c(5, 1, 2))
  expect_identical(function2d_contour_breaks(c(0, 1), breaks = 0), 0)
})

test_that("binwidth uses scales::fullseq()", {
  expect_equal(
    function2d_contour_breaks(c(0.13, 1.87), binwidth = 0.25),
    scales::fullseq(c(0.13, 1.87), 0.25)
  )
})

test_that("bins round the range outward and override binwidth", {
  r <- c(0.13, 1.87)
  b <- function2d_contour_breaks(r, bins = 5)
  expect_equal(function2d_contour_breaks(r, bins = 5, binwidth = 0.01), b)
  expect_gte(length(b), 6)
  expect_lte(min(b), r[1])
  expect_gte(max(b), r[2])
  # One bin returns the rounded endpoints.
  expect_equal(function2d_contour_breaks(r, bins = 1), c(0, 2))
})

test_that("break functions and formulas receive the range and a width", {
  seen <- NULL
  brk <- function(range, width) {
    seen <<- list(range = range, width = width)
    seq(range[1], range[2], by = width)
  }
  b <- function2d_contour_breaks(c(0, 2), breaks = brk)
  expect_equal(seen$range, c(0, 2))
  expect_equal(seen$width, 0.2)
  expect_equal(b, seq(0, 2, by = 0.2))

  function2d_contour_breaks(c(0, 2), binwidth = 0.5, breaks = brk)
  expect_equal(seen$width, 0.5)

  expect_equal(
    function2d_contour_breaks(c(0, 2), breaks = ~ seq(.x[1], .x[2], length.out = 3)),
    c(0, 1, 2)
  )
})

test_that("a constant range never divides by zero", {
  for (args in list(list(), list(bins = 4), list(binwidth = 0.1), list(bins = 1))) {
    b <- do.call(function2d_contour_breaks, c(list(range = c(1, 1)), args))
    expect_true(all(is.finite(b)), label = paste(names(args), collapse = ","))
    expect_true(min(b) <= 1 && max(b) >= 1)
  }
  b <- function2d_contour_breaks(c(1, 1), breaks = function(r, w) {
    expect_gt(w, 0)
    seq(r[1], r[2], by = w)
  })
  expect_true(all(is.finite(b)))
})

test_that("the break resolver matches native ggplot2 contours", {
  g <- expand.grid(x = seq(-2, 1.5, length.out = 30), y = seq(-1, 2, length.out = 20))
  g$z <- sin(2 * g$x) + 0.5 * g$y^3
  r <- range(g$z)
  native_levels <- function(...) {
    d <- ggplot_build(ggplot(g, aes(x, y, z = z)) + geom_contour_filled(...))$data[[1]]
    unique(c(d$level_low, d$level_high))
  }
  in_native <- function(b, ...) expect_true(all(native_levels(...) %in% b))
  in_native(function2d_contour_breaks(r))
  in_native(function2d_contour_breaks(r, bins = 7), bins = 7)
  in_native(function2d_contour_breaks(r, binwidth = 0.3), binwidth = 0.3)
})

test_that("break checks reject missing values and invalid fill breaks", {
  expect_error(function2d_check_breaks(c(0, NA), bands = FALSE), "missing")
  expect_error(function2d_check_breaks(numeric(0), bands = FALSE), "at least one")
  expect_error(function2d_check_breaks(1, bands = TRUE), "two strictly increasing")
  expect_error(function2d_check_breaks(c(0, 2, 1), bands = TRUE), "strictly increasing")
  expect_error(function2d_check_breaks(c(0, 0, 1), bands = TRUE), "strictly increasing")
  expect_silent(function2d_check_breaks(c(-Inf, 0, Inf), bands = TRUE))
  expect_silent(function2d_check_breaks(c(2, 1), bands = FALSE))
  expect_error(function2d_check_break_controls(bins = 0), "bins")
  expect_error(function2d_check_break_controls(bins = 2.5), "bins")
  expect_error(function2d_check_break_controls(binwidth = -1), "binwidth")
})

# --- interval labels --------------------------------------------------------

test_that("band labels follow ggplot2's (lo, hi] convention", {
  expect_equal(
    function2d_band_labels(c(0, 0.25, 0.5)),
    c("(0.00, 0.25]", "(0.25, 0.50]")
  )
  expect_equal(function2d_band_labels(c(-Inf, 0, Inf)), c("(-Inf, 0]", "(0, Inf]"))
})

test_that("close breaks gain precision until they print distinctly", {
  labs <- function2d_band_labels(c(1, 1.0001, 1.0002))
  expect_equal(labs, c("(1.0000, 1.0001]", "(1.0001, 1.0002]"))
  expect_false(anyDuplicated(labs) > 0)
})

# --- settings ---------------------------------------------------------------

test_that("method defaults to the quadtree, and n selects the grid", {
  skip_if_not_installed("isobandf")
  s <- function2d_contour_settings()
  expect_equal(s$method, "quadtree")
  expect_true(s$adaptive)
  expect_equal(s$controls$max_depth, 6L)
  expect_equal(s$controls$min_depth, 4L)
  expect_null(s$n)

  s <- function2d_contour_settings(n = c(80, 60))
  expect_equal(s$method, "grid")
  expect_equal(s$n, c(80L, 60L))

  s <- function2d_contour_settings(method = "triangles")
  expect_equal(s$n, c(50L, 50L))

  s <- function2d_contour_settings(contour_args = list(max_depth = 3))
  expect_equal(s$controls$min_depth, 3L)
  s <- function2d_contour_settings(contour_args = list(max_depth = 8L))
  expect_equal(s$controls[c("max_depth", "min_depth")], list(max_depth = 8L, min_depth = 4L))
})

test_that("controls are validated before sampling", {
  skip_if_not_installed("isobandf")
  expect_error(function2d_contour_settings(method = "foo"), "method")
  expect_error(function2d_contour_settings(method = "quadtree", n = 20), "regular grid")
  expect_error(
    function2d_contour_settings(n = 20, contour_args = list(max_depth = 7)),
    class = "rlang_error"
  )
  cnd <- rlang::catch_cnd(
    function2d_contour_settings(n = 20, contour_args = list(max_depth = 7))
  )
  expect_match(cli::ansi_strip(conditionMessage(cnd)), "method = \"quadtree\"", fixed = TRUE)
  expect_match(cli::ansi_strip(conditionMessage(cnd)), "method = \"grid\"` with `n`", fixed = TRUE)

  expect_error(function2d_contour_settings(contour_args = list(foo = 1)), "unknown")
  expect_error(function2d_contour_settings(contour_args = list(n = 3)), "unknown")
  expect_error(function2d_contour_settings(contour_args = list(track = TRUE)), "unknown")
  expect_error(function2d_contour_settings(contour_args = list(refine = 1, refine = 2)), "more than once")
  expect_error(function2d_contour_settings(contour_args = list(1)), "named")
  expect_error(function2d_contour_settings(contour_args = "max_depth"), "list")
  expect_error(
    function2d_contour_settings(method = "trace", contour_args = list(lipschitz = 1)),
    "does not apply"
  )
  expect_error(
    function2d_contour_settings(method = "quadtree", contour_args = list(project_depth = 1)),
    "does not apply"
  )
  expect_error(
    function2d_contour_settings(method = "triangles", contour_args = list(decider = "mean")),
    "does not apply"
  )
  # Value constraints come from the backend.
  expect_error(function2d_contour_settings(contour_args = list(max_depth = 25)), "Invalid contour settings")
  expect_error(function2d_contour_settings(contour_args = list(min_depth = 7)), "Invalid contour settings")
  expect_error(function2d_contour_settings(contour_args = list(refine = -1)), "Invalid contour settings")
  expect_error(function2d_contour_settings(contour_args = list(lipschitz = -1)), "Invalid contour settings")
  expect_error(function2d_contour_settings(contour_args = list(decider = "foo")), "Invalid contour settings")
  expect_error(function2d_contour_settings(n = 1), "Invalid contour settings")
  expect_error(function2d_contour_settings(n = 10.5), "Invalid contour settings")

  ok <- list(
    quadtree = list(min_depth = 3, max_depth = 5, lipschitz = 2, decider = "asymptotic", refine = 2),
    trace = list(min_depth = 3, max_depth = 5, decider = "mean", refine = 1),
    grid = list(decider = "asymptotic", refine = 1),
    triangles = list(refine = 1),
    dual = list(lipschitz = 1, refine = 4),
    surface_nets = list(lipschitz = 1),
    project = list(project_depth = 1, lipschitz = 1)
  )
  for (m in names(ok)) {
    expect_no_error(function2d_contour_settings(method = m, contour_args = ok[[m]]))
  }
})

# --- without isobandf -------------------------------------------------------

without_isobandf <- function(env = parent.frame()) {
  local_mocked_bindings(isobandf_installed = function() FALSE, .env = env)
  rlang::reset_message_verbosity("ggfunction_isobandf")
  withr::defer(rlang::reset_message_verbosity("ggfunction_isobandf"), envir = env)
}

test_that("without isobandf the default is the grid, and says so once", {
  without_isobandf()
  expect_message(s <- function2d_contour_settings(), "regular 50 x 50 grid")
  expect_equal(s$method, "grid")
  expect_equal(s$backend, "isoband")
  expect_equal(s$n, c(50L, 50L))
  expect_no_message(function2d_contour_settings())
})

test_that("the grid needs no isobandf and gives no message", {
  without_isobandf()
  expect_no_message(s <- function2d_contour_settings(method = "grid"))
  expect_equal(s$n, c(50L, 50L))
  expect_no_message(s <- function2d_contour_settings(n = c(80, 60)))
  expect_equal(s$n, c(80L, 60L))
  for (n in list(1, 10.5, c(5, 5, 5), NA, "a", Inf)) {
    expect_error(function2d_contour_settings(n = n), "Invalid contour settings")
  }
})

test_that("a request only isobandf can meet is an error without it", {
  without_isobandf()
  for (m in setdiff(function2d_contour_methods, "grid")) {
    expect_error(function2d_contour_settings(method = m), "requires the isobandf package")
  }
  expect_error(function2d_contour_settings(contour_args = list(max_depth = 8)), "requires the isobandf package")
  expect_error(function2d_contour_settings(n = 20, contour_args = list(refine = 1)), "requires the isobandf package")
  # A mistake is still reported as one.
  expect_error(function2d_contour_settings(contour_args = list(foo = 1)), "unknown")
  expect_error(function2d_contour_settings(method = "foo"), "method")
})

test_that("the plain grid is what isobandf's grid method draws", {
  skip_if_not_installed("isobandf")
  # Infinite and missing values included.
  f <- function(x, y) ifelse(x > 0.8, Inf, ifelse(x < -0.9, NA, x^2 + y^2 - x * y))
  domain <- list(x = c(-1, 1), y = c(-1, 2))
  state <- list(domain = domain, sampler = function2d_sampler(f, list(), "xy", identity, identity))
  n <- c(31L, 22L)
  b <- c(-Inf, 0.2, 0.7, Inf)
  strip <- function(iso) lapply(iso, function(e) list(x = e$x, y = e$y, id = e$id))
  common <- list(f = f, xlim = domain$x, ylim = domain$y, method = "grid", n = n)
  expect_equal(
    strip(function2d_trace_grid(state, b[2:3], n, bands = FALSE)),
    strip(do.call(isobandf::isolines_f, c(common, list(levels = b[2:3])))),
    ignore_attr = TRUE
  )
  expect_equal(
    strip(function2d_trace_grid(state, b, n, bands = TRUE)),
    strip(do.call(isobandf::isobands_f, c(common, list(levels_low = b[-4], levels_high = b[-1])))),
    ignore_attr = TRUE
  )
})

# --- sampling ---------------------------------------------------------------

test_that("the sampler caches by exact panel location", {
  calls <- 0L
  f <- function(v) {
    calls <<- calls + 1L
    v[["x_eval"]] + 10 * v[["y_eval"]]
  }
  s <- function2d_sampler(f, list(), "point", identity, identity)
  expect_equal(s$evaluate(c(0, 1, 0), c(0, 0, 0)), c(0, 1, 0))
  expect_equal(calls, 2L)
  expect_equal(s$evaluate(c(1, 0, 0.5), c(0, 0, 1)), c(1, 0, 10.5))
  expect_equal(calls, 3L)
  # A location one ulp away is a different location.
  s$evaluate(1 + .Machine$double.eps, 0)
  expect_equal(calls, 4L)
  expect_setequal(s$values(), c(0, 1, 10.5, 1 + .Machine$double.eps))
})

test_that("the sampler evaluates at inverse-transformed locations", {
  seen <- NULL
  f <- function(x, y) {
    seen <<- cbind(x, y)
    x + y
  }
  s <- function2d_sampler(f, list(), "xy", function(p) 10^p, function(p) -p)
  expect_equal(s$evaluate(c(0, 1, 2), c(1, 1, 1)), c(0, 9, 99))
  expect_equal(unname(seen), cbind(c(1, 10, 100), -1))
})

test_that("the sampler mirrors isobandf's value checks", {
  s <- function2d_sampler(function(x, y) 3, list(), "xy", identity, identity)
  expect_equal(s$evaluate(1:3, 1:3), c(3, 3, 3))
  s <- function2d_sampler(function(x, y) x > 1, list(), "xy", identity, identity)
  expect_equal(s$evaluate(1:3, 1:3), c(0, 1, 1))
  s <- function2d_sampler(function(x, y) c(1, 2), list(), "xy", identity, identity)
  expect_error(s$evaluate(1:3, 1:3), "1 or 3 values, got 2")
  s <- function2d_sampler(function(v) v, list(), "point", identity, identity)
  expect_error(s$evaluate(1, 1), "1 value, got 2")
  s <- function2d_sampler(function(v) "a", list(), "point", identity, identity)
  expect_error(s$evaluate(1, 1), "numeric or logical")
  s <- function2d_sampler(function(x, y) if (x > 0) 1 else 0, list(), "xy", identity, identity)
  expect_error(s$evaluate(1:3, 1:3), "input = \"scalar\"", fixed = TRUE)
})

test_that("the initial mesh is the backend's discovery mesh", {
  skip_if_not_installed("isobandf")
  for (depths in list(c(4L, 6L), c(2L, 5L), c(3L, 3L))) {
    settings <- function2d_contour_settings(
      contour_args = list(min_depth = depths[1], max_depth = depths[2])
    )
    domain <- list(x = c(-1, 2), y = c(0, 0.75))
    mesh <- function2d_initial_mesh(domain, settings)
    ref <- isobandf::isolines_f(
      function(x, y) x * y, domain$x, domain$y, levels = 0.3,
      min_depth = depths[1], max_depth = depths[2], track = TRUE
    )
    ev <- isobandf::evaluations(ref)
    ev <- ev[ev$stage == "discover", ]
    expect_identical(mesh$x, ev$x)
    expect_identical(mesh$y, ev$y)
  }

  settings <- function2d_contour_settings(n = c(7, 4))
  mesh <- function2d_initial_mesh(list(x = c(0, 1), y = c(-1, 1)), settings)
  expect_equal(length(mesh$x), 28)
  expect_setequal(mesh$x, seq(0, 1, length.out = 7))
})
