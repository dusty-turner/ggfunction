test_that("StatFunction2d computes grid correctly", {
  f <- function(v) sqrt(v[1]^2 + v[2]^2)
  scales <- list(x = NULL, y = NULL)
  result <- StatFunction2d$compute_group(
    data = data.frame(x = NA_real_, y = NA_real_),
    scales = scales,
    fun = f,
    xlim = c(-1, 1),
    ylim = c(-1, 1),
    n = 10
  )
  expect_equal(nrow(result), 100)
  expect_true("z" %in% names(result))
  expect_true(all(result$z >= 0))
})

test_that("geom_function_2d_1d builds raster without error", {
  f <- function(v) sqrt(v[1]^2 + v[2]^2)
  p <- ggplot() + geom_function_2d_1d(fun = f, xlim = c(-1, 1), ylim = c(-1, 1))
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_function_2d_1d raster defaults to fill scale", {
  f <- function(v) exp(-(v[1]^2 + v[2]^2))
  l_raster <- geom_function_2d_1d(
    fun = f, xlim = c(-3, 3), ylim = c(-3, 3),
    n = 20, type = "raster"
  )
  expect_s3_class(l_raster$stat, "StatFunction2d")
  expect_s3_class(l_raster$geom, "GeomFunction2d")
  expect_equal(rlang::as_label(l_raster$mapping$fill), "after_stat(z)")
  expect_null(l_raster$mapping$alpha)

  built <- ggplot_build(ggplot() + l_raster)
  expect_equal(nrow(built$data[[1]]), 20^2)
  expect_true("z" %in% names(built$data[[1]]))
  expect_gt(length(unique(built$data[[1]]$fill)), 1)
  expect_equal(unique(built$data[[1]]$alpha), 1)
})

test_that("geom_function_2d_1d raster can use alpha with fixed fill", {
  f <- function(v) exp(-(v[1]^2 + v[2]^2))
  l_raster <- geom_function_2d_1d(
    fun = f, xlim = c(-3, 3), ylim = c(-3, 3),
    n = 20, type = "raster", raster_aes = "alpha"
  )
  expect_s3_class(l_raster$stat, "StatFunction2d")
  expect_s3_class(l_raster$geom, "GeomFunction2d")
  expect_equal(
    rlang::as_label(l_raster$mapping$alpha),
    "after_stat(function2d_alpha_rescale(z))"
  )

  built <- ggplot_build(ggplot() + l_raster)
  expect_equal(nrow(built$data[[1]]), 20^2)
  expect_true("z" %in% names(built$data[[1]]))
  expect_equal(unique(built$data[[1]]$fill), "grey20")
  expect_gt(length(unique(built$data[[1]]$alpha)), 1)
  expect_equal(range(built$data[[1]]$alpha), c(0, 1))
  expect_s3_class(built$data[[1]]$alpha, "AsIs")
})

test_that("geom_function_2d_1d alpha raster handles degenerate ranges", {
  p_zero <- ggplot() +
    geom_function_2d_1d(
      fun = function(v) 0,
      xlim = c(-1, 1), ylim = c(-1, 1), n = 5,
      raster_aes = "alpha"
    )
  b_zero <- ggplot_build(p_zero)
  expect_equal(unique(b_zero$data[[1]]$alpha), 0)

  p_const <- ggplot() +
    geom_function_2d_1d(
      fun = function(v) 1,
      xlim = c(-1, 1), ylim = c(-1, 1), n = 5,
      raster_aes = "alpha"
    )
  b_const <- ggplot_build(p_const)
  expect_equal(unique(b_const$data[[1]]$alpha), 1)
})

test_that("geom_function_2d_1d alpha raster allows mapping and aesthetic overrides", {
  f <- function(v) exp(-(v[1]^2 + v[2]^2))

  p_mapped <- ggplot() +
    geom_function_2d_1d(
      fun = f, xlim = c(-3, 3), ylim = c(-3, 3), n = 20,
      raster_aes = "alpha",
      mapping = aes(fill = after_stat(z), alpha = after_stat(sqrt(z)))
    )
  b_mapped <- ggplot_build(p_mapped)
  expect_gt(length(unique(b_mapped$data[[1]]$fill)), 1)
  expect_gt(length(unique(b_mapped$data[[1]]$alpha)), 1)
  expect_false(all(b_mapped$data[[1]]$fill == "grey20"))

  p_fixed <- ggplot() +
    geom_function_2d_1d(
      fun = f, xlim = c(-3, 3), ylim = c(-3, 3), n = 20,
      raster_aes = "alpha",
      fill = "steelblue"
    )
  b_fixed <- ggplot_build(p_fixed)
  expect_equal(unique(b_fixed$data[[1]]$fill), "steelblue")

  p_alpha <- ggplot() +
    geom_function_2d_1d(
      fun = f, xlim = c(-3, 3), ylim = c(-3, 3), n = 20,
      raster_aes = "alpha",
      alpha = 0.4
    )
  b_alpha <- ggplot_build(p_alpha)
  expect_equal(unique(b_alpha$data[[1]]$alpha), 0.4)
})

test_that("geom_function_2d_1d builds contour without error", {
  f <- function(v) sqrt(v[1]^2 + v[2]^2)
  p <- ggplot() + geom_function_2d_1d(fun = f, xlim = c(-1, 1), ylim = c(-1, 1), type = "contour")
  expect_s3_class(p, "gg")
  expect_no_error(ggplot_build(p))
})

test_that("geom_function_2d_1d builds contour_filled without error", {
  f <- function(v) sqrt(v[1]^2 + v[2]^2)
  p <- ggplot() + geom_function_2d_1d(fun = f, xlim = c(-1, 1), ylim = c(-1, 1), type = "contour_filled")
  expect_s3_class(p, "gg")
  expect_no_error(ggplot_build(p))
})

test_that("geom_function_2d_1d defaults xlim/ylim to c(-1,1)", {
  f <- function(v) sqrt(v[1]^2 + v[2]^2)
  p <- ggplot() + geom_function_2d_1d(fun = f)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("stat_function_2d_1d builds without error", {
  f <- function(v) sqrt(v[1]^2 + v[2]^2)
  p <- ggplot() + stat_function_2d_1d(fun = f, xlim = c(-1, 1), ylim = c(-1, 1), n = 10)
  expect_s3_class(p, "gg")
  expect_silent(ggplot_build(p))
})

test_that("geom_function_2d_1d with contour and custom mapping", {
  f <- function(v) sqrt(v[1]^2 + v[2]^2)
  p <- ggplot() + geom_function_2d_1d(
    fun = f, xlim = c(-1, 1), ylim = c(-1, 1), type = "contour",
    mapping = aes(colour = after_stat(level))
  )
  expect_s3_class(p, "gg")
  expect_no_error(ggplot_build(p))
})

test_that("StatFunction2d passes args to fun", {
  f <- function(v, a = 1, b = 1) a * v[1] + b * v[2]
  result <- StatFunction2d$compute_group(
    data = data.frame(x = NA_real_, y = NA_real_),
    scales = list(x = NULL, y = NULL),
    fun = f,
    xlim = c(0, 1),
    ylim = c(0, 1),
    n = 2,
    args = list(a = 2, b = 3)
  )
  expect_equal(result$z, c(0, 2, 3, 5))
})

test_that("geom_function_2d_1d accepts args without unknown-parameter warning", {
  f <- function(v, a = 1, b = 1) a * v[1] + b * v[2]
  expect_no_warning(
    p <- ggplot() +
      geom_function_2d_1d(
        fun = f, xlim = c(0, 1), ylim = c(0, 1), n = 5,
        args = list(a = 2, b = 3)
      )
  )
  expect_silent(ggplot_build(p))
})

test_that("stat_function_2d_1d accepts args without warnings", {
  f <- function(v, a = 1, b = 1) a * v[1] + b * v[2]
  expect_no_warning(
    p <- ggplot() +
      stat_function_2d_1d(
        fun = f, xlim = c(0, 1), ylim = c(0, 1), n = 5,
        args = list(a = 2, b = 3)
      )
  )
  expect_silent(ggplot_build(p))
})

test_that("raster, contour, and contour_filled all use args", {
  f_args <- function(v, a = 1, b = 1) a * sin(v[1]) + b * cos(v[2])
  f_fixed <- function(v) 2 * sin(v[1]) + 0.5 * cos(v[2])

  for (type in c("raster", "contour", "contour_filled")) {
    built_args <- ggplot_build(
      ggplot() +
        geom_function_2d_1d(
          fun = f_args, xlim = c(-3, 3), ylim = c(-3, 3), n = 20,
          args = list(a = 2, b = 0.5), type = type
        )
    )
    built_fixed <- ggplot_build(
      ggplot() +
        geom_function_2d_1d(
          fun = f_fixed, xlim = c(-3, 3), ylim = c(-3, 3), n = 20,
          type = type
        )
    )
    expect_equal(built_args$data[[1]], built_fixed$data[[1]], label = type)
  }
})

# --- panel-aware contours and precomputed data ---

test_that("contours populate every facet with equal grids", {
  d <- data.frame(facet = c("a", "b"))
  f <- function(v) v[1]^2 + v[2]^2

  for (type in c("contour", "contour_filled")) {
    b <- ggplot_build(
      ggplot(d) +
        facet_wrap(~facet) +
        geom_function_2d_1d(
          fun = f, n = 10, type = type,
          xlim = c(-2, 2), ylim = c(-2, 2)
        )
    )
    counts <- table(factor(b$data[[1]]$PANEL, levels = 1:2))
    expect_true(all(counts > 0))
    expect_identical(unname(counts[1]), unname(counts[2]))
  }
})

test_that("precomputed x/y/z contours match native geom_contour", {
  d <- expand.grid(x = seq(-2, 2, length.out = 15), y = seq(-2, 2, length.out = 15))
  d$z <- d$x^2 + d$y^2
  breaks <- c(1, 2, 3)

  b_ours <- ggplot_build(
    ggplot(d, aes(x, y, z = z)) +
      geom_function_2d_1d(fun = NULL, type = "contour", breaks = breaks)
  )$data[[1]]
  b_native <- ggplot_build(
    ggplot(d, aes(x, y, z = z)) + geom_contour(breaks = breaks)
  )$data[[1]]

  expect_equal(sort(unique(b_ours$level)), sort(unique(b_native$level)))
  ord <- function(df) df[order(df$level, df$piece, df$x, df$y), c("x", "y", "level")]
  expect_equal(ord(b_ours), ord(b_native), ignore_attr = TRUE)
})

test_that("function-only contour layers error without a domain source", {
  expect_error(
    ggplot_build(
      ggplot() +
        layer(
          stat = StatFunction2d, geom = GeomFunction2d,
          data = data.frame(x = NA_real_, y = NA_real_),
          mapping = aes(fill = after_stat(z)),
          position = "identity",
          params = list(fun = function(v) sum(v), xlim = NULL, ylim = NULL)
        )
    ),
    "xlim"
  )
})

# --- default scalar-field z encoding ---

test_that("stat_function_2d_1d maps fill to after_stat(z) by default", {
  l <- stat_function_2d_1d(fun = function(v) sum(v^2), n = 5)
  expect_equal(rlang::as_label(l$mapping$fill), "after_stat(z)")

  b <- ggplot_build(ggplot() + l)
  expect_gt(length(unique(b$data[[1]]$fill)), 1)
})

test_that("auxiliary mappings do not displace the z fill default", {
  l <- geom_function_2d_1d(
    fun = function(v) sum(v^2), n = 5,
    mapping = aes(alpha = 0.5)
  )
  expect_equal(rlang::as_label(l$mapping$fill), "after_stat(z)")
  expect_gt(
    length(unique(ggplot_build(ggplot() + l)$data[[1]]$fill)),
    1
  )
})

test_that("an explicit user fill mapping overrides the z default", {
  l <- geom_function_2d_1d(
    fun = function(v) sum(v^2), n = 5,
    mapping = aes(fill = after_stat(-z))
  )
  expect_equal(rlang::as_label(l$mapping$fill), "after_stat(-z)")
})

test_that("alpha-raster mode keeps fixed fill with z-scaled alpha", {
  l <- geom_function_2d_1d(
    fun = function(v) sum(v^2), n = 5, raster_aes = "alpha"
  )
  expect_false("fill" %in% names(l$mapping))
  b <- ggplot_build(ggplot() + l)$data[[1]]
  expect_identical(unique(b$fill), "grey20")
  expect_gt(length(unique(b$alpha)), 1)
})

# --- precomputed scalar-field aesthetics ---

test_that("precomputed scalar fields preserve mapped aesthetics", {
  d <- expand.grid(x = 1:3, y = 1:3)
  d$z <- d$x + d$y
  d$a <- seq(0.1, 0.9, length.out = nrow(d))

  expect_no_warning(
    b <- ggplot_build(
      ggplot(d, aes(x, y, z = z, alpha = I(a))) +
        stat_function_2d_1d(fun = NULL)
    )$data[[1]]
  )
  expect_equal(sort(unique(b$alpha)), sort(unique(d$a)))
})

test_that("grouped, faceted precomputed grids keep group and panel structure", {
  d <- rbind(
    transform(expand.grid(x = 1:3, y = 1:3), g = "a", facet = "f1"),
    transform(expand.grid(x = 1:3, y = 1:3), g = "b", facet = "f2")
  )
  d$z <- d$x * d$y

  b <- ggplot_build(
    ggplot(d, aes(x, y, z = z, group = g)) +
      facet_wrap(~facet) +
      stat_function_2d_1d(fun = NULL)
  )$data[[1]]

  counts <- table(factor(b$PANEL, levels = 1:2))
  expect_true(all(counts == 9))
  expect_equal(length(unique(b$group)), 2)
})

# --- transformed scales for 2D grids ---

test_that("2D grids are panel-uniform and evaluate in data coordinates", {
  f <- function(v) v[1] + v[2]
  b <- ggplot_build(
    ggplot() +
      geom_function_2d_1d(fun = f, xlim = c(1, 100), ylim = c(1, 100), n = 3) +
      scale_x_log10() +
      scale_y_log10()
  )$data[[1]]

  expect_equal(sort(unique(b$x)), c(0, 1, 2))
  expect_equal(sort(unique(b$y)), c(0, 1, 2))
  expect_equal(b$z, c(2, 11, 101, 11, 20, 110, 101, 110, 200))
})


test_that("the scalar field z = f(x, y) is evaluated at every grid point", {
  r <- StatFunction2d$compute_group(
    data.frame(group = 1), scales = list(),
    fun = function(v) v[1] + 2 * v[2],
    xlim = c(0, 2), ylim = c(0, 2), n = 3, args = list()
  )
  expect_equal(nrow(r), 9)
  expect_equal(r$z, r$x_eval + 2 * r$y_eval)
})

# --- function contours traced by isobandf -----------------------------------

contour_build <- function(...) ggplot_build(ggplot() + geom_function_2d_1d(...))$data[[1]]

iso_xy <- function(iso, what = "x") unlist(lapply(iso, `[[`, what), use.names = FALSE)

counting <- function(f) {
  env <- new.env()
  env$calls <- 0L
  env$x <- numeric(0)
  env$y <- numeric(0)
  env$f <- function(v) {
    env$calls <- env$calls + 1L
    env$x <- c(env$x, v[[1]])
    env$y <- c(env$y, v[[2]])
    f(v)
  }
  env
}

test_that("a single explicit level goes straight to the quadtree", {
  skip_if_not_installed("isobandf")
  lim <- c(-1, 1)
  ref <- isobandf::isolines_f(
    function(v) sum(v^2), lim, lim, levels = 0.5,
    input = "point", method = "quadtree", max_depth = 6L, track = TRUE
  )
  calls <- 0L
  f <- function(v) {
    calls <<- calls + 1L
    sum(v^2)
  }
  p <- ggplot() + geom_function_2d_1d(fun = f, type = "contour", breaks = 0.5)
  d <- ggplot_build(p)$data[[1]]
  expect_equal(calls, nrow(isobandf::evaluations(ref)))
  expect_equal(d$x, ref[[1]]$x)
  expect_equal(d$y, ref[[1]]$y)
})

test_that("numeric breaks sample exactly the backend's locations", {
  skip_if_not_installed("isobandf")
  lim <- c(-1, 1)
  b <- c(0.25, 0.64, 1.2)
  f <- function(v) sum(v^2) + 0.2 * v[1]
  for (bands in c(FALSE, TRUE)) {
    ref <- if (bands) {
      isobandf::isobands_f(f, lim, lim, b[-3], b[-1], input = "point",
                           max_depth = 6L, track = TRUE)
    } else {
      isobandf::isolines_f(f, lim, lim, b, input = "point", max_depth = 6L,
                           track = TRUE)
    }
    ev <- isobandf::evaluations(ref)
    rec <- counting(f)
    d <- contour_build(
      fun = rec$f, breaks = b,
      type = if (bands) "contour_filled" else "contour"
    )
    expect_equal(rec$calls, nrow(ev))
    expect_equal(rec$x, ev$x)
    expect_equal(rec$y, ev$y)
    expect_equal(d$x, iso_xy(ref, "x"))
  }
})

test_that("every method matches direct isobandf results for lines and bands", {
  skip_if_not_installed("isobandf")
  f <- function(v) sum(v^2) + 0.3 * v[1]
  b <- c(0.2, 0.5, 0.9)
  lim <- c(-1, 1)
  for (m in c("quadtree", "trace", "grid", "triangles", "dual", "surface_nets", "project")) {
    adaptive <- m %in% c("quadtree", "trace", "dual", "surface_nets", "project")
    ctrl <- if (adaptive) list(max_depth = 6L) else list(n = 50L)
    common <- c(list(f = f, xlim = lim, ylim = lim, method = m, input = "point"), ctrl)
    ref_l <- do.call(isobandf::isolines_f, c(common, list(levels = b)))
    ref_b <- do.call(
      isobandf::isobands_f, c(common, list(levels_low = b[-3], levels_high = b[-1]))
    )

    d_l <- contour_build(fun = f, type = "contour", breaks = b, method = m)
    d_b <- contour_build(fun = f, type = "contour_filled", breaks = b, method = m)

    expect_gt(nrow(d_l), 0)
    expect_equal(d_l$x, iso_xy(ref_l, "x"), label = m)
    expect_equal(d_l$y, iso_xy(ref_l, "y"), label = m)
    expect_equal(d_l$level, rep(b, lengths(lapply(ref_l, `[[`, "x"))), label = m)
    expect_equal(d_b$x, iso_xy(ref_b, "x"), label = m)
    expect_equal(d_b$y, iso_xy(ref_b, "y"), label = m)
    expect_equal(d_b$subgroup, iso_xy(ref_b, "id"), label = m)
  }
})

test_that("contour_args reach the backend", {
  skip_if_not_installed("isobandf")
  f <- function(v) sum(v^2)
  lim <- c(-1, 1)
  ref <- isobandf::isolines_f(
    f, lim, lim, 0.5, input = "point", method = "project",
    min_depth = 3L, max_depth = 5L, project_depth = 1L, refine = 3L,
    decider = "asymptotic", lipschitz = 3
  )
  d <- contour_build(
    fun = f, type = "contour", breaks = 0.5, method = "project",
    contour_args = list(min_depth = 3, max_depth = 5, project_depth = 1,
                        refine = 3, decider = "asymptotic", lipschitz = 3)
  )
  expect_equal(d$x, ref[[1]]$x)
  expect_equal(d$y, ref[[1]]$y)
})

test_that("the grid path matches native ggplot2 on a non-square grid", {
  f <- function(v) sin(2 * v[1]) + 0.5 * v[2]^3 + 0.3 * v[1] * v[2]
  xl <- c(-2, 1.5)
  yl <- c(-1, 2)
  g <- expand.grid(
    x = seq(xl[1], xl[2], length.out = 40),
    y = seq(yl[1], yl[2], length.out = 25)
  )
  g$z <- apply(g, 1, f)

  cols_l <- c("level", "x", "y", "piece", "group", "nlevel")
  cols_b <- c(cols_l, "subgroup", "level_low", "level_high", "level_mid", "fill")
  controls <- list(
    list(),
    list(breaks = c(-1, 0, 0.7, 1.4)),
    list(breaks = ~ seq(floor(.x[1]), ceiling(.x[2]), by = 0.5)),
    list(breaks = function(range, width) pretty(range, n = 4)),
    list(bins = 6),
    list(binwidth = 0.4),
    list(bins = 6, binwidth = 0.05)
  )
  for (ctrl in controls) {
    lab <- paste(names(ctrl), collapse = "+")
    ours_l <- do.call(contour_build, c(
      list(fun = f, xlim = xl, ylim = yl, n = c(40, 25), type = "contour"), ctrl
    ))
    native_l <- ggplot_build(
      ggplot(g, aes(x, y, z = z)) + do.call(geom_contour, ctrl)
    )$data[[1]]
    expect_equal(ours_l[cols_l], native_l[cols_l], ignore_attr = TRUE, label = lab)

    ours_b <- do.call(contour_build, c(
      list(fun = f, xlim = xl, ylim = yl, n = c(40, 25), type = "contour_filled"), ctrl
    ))
    native_b <- ggplot_build(
      ggplot(g, aes(x, y, z = z)) + do.call(geom_contour_filled, ctrl)
    )$data[[1]]
    expect_equal(ours_b[cols_b], native_b[cols_b], ignore_attr = TRUE, label = lab)
  }
})

test_that("an explicit n keeps the regular grid and the default is adaptive", {
  rec <- counting(function(v) sum(v^2))
  contour_build(fun = rec$f, type = "contour", n = c(80, 60), breaks = 0.5)
  expect_equal(rec$calls, 80 * 60)

  rec <- counting(function(v) sum(v^2))
  contour_build(fun = rec$f, type = "contour", method = "grid", breaks = 0.5)
  expect_equal(rec$calls, 2500)

  skip_if_not_installed("isobandf")
  rec <- counting(function(v) sum(v^2))
  contour_build(fun = rec$f, type = "contour", breaks = 0.5)
  expect_lt(rec$calls, 2500)
})

test_that("automatic breaks on a 50 x 50 grid call a point function 2500 times", {
  for (type in c("contour", "contour_filled")) {
    rec <- counting(function(v) sum(v^2) + v[1])
    d <- contour_build(fun = rec$f, type = type, n = 50)
    expect_equal(rec$calls, 2500, label = type)
    expect_gt(nrow(d), 0)
  }
})

test_that("automatic adaptive breaks reuse the discovery samples", {
  skip_if_not_installed("isobandf")
  lim <- c(-1, 1)
  f <- function(v) sum(v^2)
  rec <- counting(f)
  d <- contour_build(fun = rec$f, type = "contour")
  # The 17 x 17 discovery mesh of sum(v^2) spans 0 to 2.
  b <- pretty(c(0, 2), n = 10)
  expect_equal(sort(unique(d$level)), b[b > 0 & b < 2])
  ref <- isobandf::isolines_f(f, lim, lim, b, input = "point", max_depth = 6L, track = TRUE)
  expect_equal(rec$calls, nrow(isobandf::evaluations(ref)))
  expect_equal(d$x, iso_xy(ref, "x"))
})

test_that("automatic breaks widen once when refinement finds larger values", {
  skip_if_not_installed("isobandf")
  hill <- function(v) v[1] + 3 * exp(-((v[1] - 0.02)^2 + (v[2] - 0.03)^2) / 0.002)
  rec <- counting(hill)
  expect_no_warning(d <- contour_build(fun = rec$f, type = "contour_filled"))
  # The discovery mesh alone sees values in [-1, 1].
  expect_gt(max(d$level_high), 2)
  first <- rec$calls

  # A second build starts from an empty cache and reproduces the first.
  rec2 <- counting(hill)
  d2 <- contour_build(fun = rec2$f, type = "contour_filled")
  expect_equal(rec2$calls, first)
  expect_identical(d2, d)
})

test_that("explicit and user-function breaks are never widened", {
  hill <- function(v) v[1] + 3 * exp(-((v[1] - 0.02)^2 + (v[2] - 0.03)^2) / 0.002)
  d <- contour_build(fun = hill, type = "contour_filled", breaks = c(-1, 0, 1))
  expect_equal(levels(d$level), c("(-1, 0]", "(0, 1]"))
  d <- contour_build(
    fun = hill, type = "contour_filled",
    breaks = function(range, width) seq(-1, 1, by = 0.5)
  )
  expect_equal(max(d$level_high), 1)
})

test_that("incomplete coverage after widening warns once", {
  skip_if_not_installed("isobandf")
  steep <- function(v) v[1] + 12 * exp(-((v[1] - 0.0625)^2 + (v[2] - 0.0625)^2) / 0.002)
  w <- testthat::capture_warnings(contour_build(fun = steep, type = "contour_filled"))
  expect_length(w, 1)
  expect_match(w, "do not cover every sampled value")
  expect_match(w, "min_depth")
})

test_that("precomputed filled contours match native geom_contour_filled", {
  d <- expand.grid(x = seq(-2, 2, length.out = 15), y = seq(-2, 2, length.out = 12))
  d$z <- d$x^2 + d$y^2 + d$x
  cols <- c("level", "x", "y", "piece", "group", "subgroup", "level_mid", "fill")
  b_ours <- ggplot_build(
    ggplot(d, aes(x, y, z = z)) +
      geom_function_2d_1d(fun = NULL, type = "contour_filled", bins = 5)
  )$data[[1]]
  b_native <- ggplot_build(
    ggplot(d, aes(x, y, z = z)) + geom_contour_filled(bins = 5)
  )$data[[1]]
  expect_equal(b_ours[cols], b_native[cols], ignore_attr = TRUE)
})

# --- topology and the data contract ---

test_that("an annulus is one filled group with two rings and a visible hole", {
  p <- ggplot() +
    geom_function_2d_1d(
      fun = function(v) sum(v^2), type = "contour_filled",
      breaks = c(0.25, 0.64)
    )
  d <- ggplot_build(p)$data[[1]]
  expect_equal(length(unique(d$group)), 1)
  expect_setequal(unique(d$subgroup), 1:2)
  radii <- tapply(sqrt(d$x^2 + d$y^2), d$subgroup, mean)
  expect_equal(sort(as.vector(radii)), c(0.5, 0.8), tolerance = 0.01)

  # Even-odd containment: the centre is inside both rings, hence unfilled.
  inside <- function(px, py, ring) {
    x <- ring$x
    y <- ring$y
    j <- c(length(x), seq_len(length(x) - 1))
    cross <- ((y > py) != (y[j] > py)) &
      (px < (x[j] - x) * (py - y) / (y[j] - y) + x)
    sum(cross) %% 2 == 1
  }
  rings <- split(d[c("x", "y")], d$subgroup)
  depth <- function(px, py) sum(vapply(rings, function(r) inside(px, py, r), logical(1)))
  expect_equal(depth(0, 0) %% 2, 0)
  expect_equal(depth(0.65, 0) %% 2, 1)
  expect_equal(depth(0.95, 0.1) %% 2, 0)

  gt <- ggplotGrob(p)
  panel <- gt$grobs[[which(gt$layout$name == "panel")]]
  classes <- vapply(panel$children, function(g) class(g)[1], character(1))
  expect_true("pathgrob" %in% classes)
})

test_that("disjoint loops at one level get their own groups", {
  two <- function(v) min((v[1] - 0.5)^2 + v[2]^2, (v[1] + 0.5)^2 + v[2]^2)
  d <- contour_build(fun = two, type = "contour", breaks = 0.04)
  expect_equal(length(unique(d$group)), 2)
  expect_setequal(unique(d$piece), 1:2)
  centres <- sort(tapply(d$x, d$group, mean))
  # The mean of the vertices; the grid spaces them less evenly.
  expect_equal(as.vector(centres), c(-0.5, 0.5), tolerance = 0.02)
})

test_that("an empty middle interval and a masked region keep the factor levels", {
  gap <- function(v) {
    if (v[1] < -0.2) 0.05 else if (v[1] > 0.2) 0.95 else NA_real_
  }
  b <- c(0, 0.1, 0.9, 1)
  d <- contour_build(fun = gap, type = "contour_filled", breaks = b)
  expect_equal(levels(d$level), c("(0.0, 0.1]", "(0.1, 0.9]", "(0.9, 1.0]"))
  expect_true(is.ordered(d$level))
  counts <- table(d$level)
  expect_equal(unname(counts[["(0.1, 0.9]"]]), 0L)
  expect_true(all(counts[c(1, 3)] > 0))
  # Masked cells are not filled.
  expect_true(all(d$x[d$level == "(0.0, 0.1]"] < 0))
  expect_true(all(d$x[d$level == "(0.9, 1.0]"] > 0))
})

test_that("a constant field fills one band and draws no lines", {
  d <- contour_build(fun = function(v) 1, type = "contour_filled", breaks = c(0, 2))
  expect_equal(range(d$x), c(-1, 1))
  expect_equal(range(d$y), c(-1, 1))
  expect_equal(as.character(unique(d$level)), "(0, 2]")

  expect_no_error(d <- suppressWarnings(contour_build(fun = function(v) 1, type = "contour_filled")))
  expect_equal(length(unique(d$level)), 1)
  expect_true(all(is.finite(d$level_low)))

  w <- testthat::capture_warnings(d <- contour_build(fun = function(v) 1, type = "contour"))
  expect_equal(nrow(d), 0)
  expect_length(w, 1)
  expect_match(w, "constant")
})

test_that("non-finite layers and empty results return zero rows with one warning", {
  w <- testthat::capture_warnings(d <- contour_build(fun = function(v) NA_real_, type = "contour"))
  expect_equal(nrow(d), 0)
  expect_length(w, 1)
  expect_match(w, "no finite values")

  w <- testthat::capture_warnings(d <- contour_build(fun = function(v) Inf, type = "contour_filled", breaks = c(0, 1)))
  expect_equal(nrow(d), 0)
  expect_length(w, 1)

  w <- testthat::capture_warnings(d <- contour_build(fun = function(v) sum(v^2), type = "contour", breaks = 5))
  expect_equal(nrow(d), 0)
  expect_length(w, 1)
  expect_match(w, "No contour lines")
  empty <- ggplot() +
    geom_function_2d_1d(fun = function(v) sum(v^2), type = "contour", breaks = 5)
  expect_s3_class(suppressWarnings(ggplotGrob(empty)), "gtable")
})

test_that("close break values print distinctly", {
  d <- contour_build(
    fun = function(v) 1 + 0.0002 * (v[1] + 1) / 2, type = "contour_filled",
    breaks = c(1, 1.0001, 1.0002), n = 10
  )
  expect_equal(levels(d$level), c("(1.0000, 1.0001]", "(1.0001, 1.0002]"))
  expect_equal(sort(unique(d$level_low)), c(1, 1.0001))
})

test_that("computed columns follow ggplot2's contour contract", {
  d <- contour_build(fun = function(v) sum(v^2), type = "contour", breaks = c(0.3, 0.6))
  expect_named(d, c("level", "x", "y", "piece", "group", "nlevel", "PANEL",
                    "colour", "order", "weight", "linewidth", "linetype", "alpha"),
               ignore.order = TRUE)
  expect_type(d$level, "double")
  expect_s3_class(d$group, "factor")
  expect_type(d$piece, "integer")
  expect_equal(d$nlevel, d$level / 0.6)
  expect_false("z" %in% names(d))
  expect_false("subgroup" %in% names(d))

  d <- contour_build(fun = function(v) sum(v^2), type = "contour_filled", breaks = c(0, 0.3, 0.6, Inf))
  expect_true(all(c("level", "subgroup", "level_low", "level_high", "level_mid", "nlevel") %in% names(d)))
  expect_true(is.ordered(d$level))
  expect_equal(levels(d$level), c("(0.0, 0.3]", "(0.3, 0.6]", "(0.6, Inf]"))
  expect_equal(d$level_low, c(0, 0.3, 0.6)[as.integer(d$level)])
  expect_equal(d$level_high, c(0.3, 0.6, Inf)[as.integer(d$level)])
  expect_equal(d$level_mid, (d$level_low + d$level_high) / 2)
  expect_type(d$subgroup, "integer")
  expect_false("z" %in% names(d))
})

test_that("legends and aesthetic overrides work on function contours", {
  p <- ggplot() + geom_function_2d_1d(
    fun = function(v) sum(v^2), type = "contour_filled", breaks = c(0, 0.5, 1, 2)
  )
  guide <- get_guide_data(p, "fill")
  expect_equal(guide$.label, c("(0.0, 0.5]", "(0.5, 1.0]", "(1.0, 2.0]"))

  p_mid <- ggplot() + geom_function_2d_1d(
    fun = function(v) sum(v^2), type = "contour_filled", breaks = c(0, 0.5, 1, 2),
    mapping = aes(fill = after_stat(level_mid))
  )
  d <- ggplot_build(p_mid)$data[[1]]
  expect_equal(length(unique(d$fill)), 3)
  expect_s3_class(ggplotGrob(p_mid), "gtable")

  d <- contour_build(fun = function(v) sum(v^2), type = "contour", breaks = c(0.3, 0.6), colour = "red", linewidth = 2)
  expect_equal(unique(d$colour), "red")
  expect_equal(unique(d$linewidth), 2)

  p_lines <- ggplot() + geom_function_2d_1d(fun = function(v) sum(v^2), type = "contour", breaks = c(0.3, 0.6))
  expect_equal(length(unique(ggplot_build(p_lines)$data[[1]]$colour)), 2)
  expect_s3_class(ggplotGrob(p_lines), "gtable")

  p_hidden <- ggplot() + geom_function_2d_1d(
    fun = function(v) sum(v^2), type = "contour_filled", show.legend = FALSE
  )
  expect_null(get_guide_data(p_hidden, "fill"))
})

test_that("zero-only levels match native ggplot2, including NaN nlevel", {
  f <- function(v) v[1] * v[2]
  g <- expand.grid(x = seq(-1, 1, length.out = 50), y = seq(-1, 1, length.out = 50))
  g$z <- g$x * g$y

  ours <- contour_build(fun = f, type = "contour", breaks = 0, n = 50)
  native <- ggplot_build(ggplot(g, aes(x, y, z = z)) + geom_contour(breaks = 0))$data[[1]]
  cols <- c("level", "x", "y", "piece", "group", "nlevel")
  expect_equal(ours[cols], native[cols], ignore_attr = TRUE)
  expect_true(all(is.nan(ours$nlevel)))

  ours <- contour_build(fun = f, type = "contour_filled", breaks = c(-1, 0), n = 50)
  native <- ggplot_build(ggplot(g, aes(x, y, z = z)) + geom_contour_filled(breaks = c(-1, 0)))$data[[1]]
  cols <- c("level", "x", "y", "piece", "group", "subgroup", "nlevel", "level_mid")
  expect_equal(ours[cols], native[cols], ignore_attr = TRUE)
  expect_true(all(is.nan(ours$nlevel)))

  # The adaptive path gives the same zero-denominator behavior.
  expect_true(all(is.nan(contour_build(fun = f, type = "contour", breaks = 0)$nlevel)))
})

# --- coordinates and grouping ---

test_that("multiple groups get their own domains, groups and pieces", {
  gd <- data.frame(x = c(-1, 1, 2, 4), y = c(-1, 1, 2, 4), grp = c("p", "p", "q", "q"))
  d <- ggplot_build(
    ggplot() + geom_function_2d_1d(
      data = gd, mapping = aes(x, y, colour = grp),
      fun = function(v) sum(v^2), type = "contour", breaks = c(1, 9)
    )
  )$data[[1]]
  expect_equal(nlevels(droplevels(d$group)), 2)
  by_colour <- split(d, d$colour)
  expect_equal(sort(vapply(by_colour, function(s) unique(s$level), numeric(1)), decreasing = FALSE), c(1, 9), ignore_attr = TRUE)
  expect_true(all(d$x[d$level == 9] >= 2 & d$x[d$level == 9] <= 4))
  expect_true(all(d$piece == 1L))
})

test_that("free facets trace their own ranges with common break labels", {
  dd <- data.frame(x = c(-1, 1, 0, 3), y = c(-1, 1, 0, 2), g = c("a", "a", "b", "b"))
  p <- ggplot() +
    facet_wrap(~g, scales = "free") +
    geom_function_2d_1d(
      data = dd, mapping = aes(x, y),
      fun = function(v) v[1] + v[2], type = "contour_filled"
    )
  d <- ggplot_build(p)$data[[1]]
  expect_equal(as.vector(tapply(d$x, d$PANEL, min)), c(-1, 0))
  expect_equal(as.vector(tapply(d$x, d$PANEL, max)), c(1, 3))
  expect_equal(as.vector(tapply(d$y, d$PANEL, max)), c(1, 2))
  expect_equal(levels(d$level)[c(1, nlevels(d$level))], c("(-2.0, -1.5]", "(4.5, 5.0]"))
  expect_true(all(table(d$PANEL) > 0))
  expect_s3_class(ggplotGrob(p), "gtable")
})

test_that("contours under a log10 scale are traced in panel coordinates", {
  f <- function(v) log10(v[1]) + v[2]
  p <- ggplot() +
    geom_function_2d_1d(fun = f, xlim = c(1, 100), ylim = c(-1, 1),
                        type = "contour", breaks = 1) +
    scale_x_log10()
  d <- ggplot_build(p)$data[[1]]
  expect_gt(nrow(d), 2)
  expect_true(all(abs(d$x + d$y - 1) < 1e-8))
  expect_equal(range(d$x), c(0, 2))
  expect_s3_class(ggplotGrob(p), "gtable")

  d <- ggplot_build(
    ggplot() +
      geom_function_2d_1d(fun = f, xlim = c(1, 100), ylim = c(-1, 1),
                          type = "contour_filled", breaks = c(0, 1, 3)) +
      scale_x_log10()
  )$data[[1]]
  # The band 0 <= f < 1 is bounded by x + y = 0, x + y = 1 (panel
  # coordinates) and the window edge.
  low <- d[d$level_low == 0, ]
  on_low <- abs(low$x + low$y) < 1e-8
  on_high <- abs(low$x + low$y - 1) < 1e-8
  on_edge <- abs(low$x) < 1e-12 | abs(low$x - 2) < 1e-12 |
    abs(low$y + 1) < 1e-12 | abs(low$y - 1) < 1e-12
  expect_gt(sum(on_low & !on_edge), 10)
  expect_gt(sum(on_high & !on_edge), 10)
  expect_true(all(on_low | on_high | on_edge))
})

test_that("contours under a reversed scale are traced in panel coordinates", {
  d <- ggplot_build(
    ggplot() +
      geom_function_2d_1d(fun = function(v) v[1] - 0.5, xlim = c(-1, 2),
                          type = "contour", breaks = 0) +
      scale_x_reverse()
  )$data[[1]]
  expect_equal(unique(d$x), -0.5)
  expect_equal(range(d$y), c(-1, 1))
})

test_that("collapsed domains get an axis-specific error", {
  one_x <- data.frame(x = c(1, 1), y = c(0, 1))
  expect_error(
    ggplot_build(ggplot() + geom_function_2d_1d(
      data = one_x, mapping = aes(x, y), fun = function(v) sum(v), type = "contour"
    )),
    "empty on the x axis"
  )
})

# --- callbacks ---

test_that("all input conventions trace the same contours", {
  b <- c(0.3, 0.6)
  build <- function(input, fun, ...) {
    contour_build(fun = fun, input = input, type = "contour", breaks = b, ...)[c("x", "y", "level")]
  }
  ref <- build("point", function(v) sum(v^2))
  expect_equal(build("scalar", function(x, y) x^2 + y^2), ref)
  expect_equal(build("xy", function(x, y) x^2 + y^2), ref)
  expect_equal(build("data.frame", function(d) d$x^2 + d$y^2), ref)
  expect_equal(build("point", function(v) v[["x_eval"]]^2 + v[["y_eval"]]^2), ref)
  expect_equal(build("scalar", function(x, y) if (x > 5) 0 else x^2 + y^2), ref)
  expect_equal(build("point", function(v) if (v[1] > 5) 0 else sum(v^2)), ref)
  expect_equal(
    build("point", function(v, n, method, levels) n * sum(v^2) + method - levels,
          args = list(n = 1, method = 2, levels = 2)),
    ref
  )
  expect_equal(
    build("xy", function(x, y, input, breaks) x^2 + y^2 + input - breaks,
          args = list(input = 3, breaks = 3)),
    ref
  )
})

test_that("vectorized calls follow the backend's batches", {
  skip_if_not_installed("isobandf")
  batches <- 0L
  f <- function(x, y) {
    batches <<- batches + 1L
    x^2 + y^2
  }
  ref <- isobandf::isolines_f(function(x, y) x^2 + y^2, c(-1, 1), c(-1, 1), 0.5,
                              max_depth = 6L, track = TRUE)
  contour_build(fun = f, input = "xy", type = "contour", breaks = 0.5)
  expect_equal(batches, max(isobandf::evaluations(ref)$batch))
})

test_that("callback errors explain the calling convention", {
  expect_error(
    contour_build(fun = function(x, y) if (x > 0) 1 else 0, input = "xy", type = "contour"),
    "input = \"scalar\"", fixed = TRUE
  )
  expect_error(contour_build(fun = function(v) v, type = "contour"), "1 value, got 2")
  expect_error(
    contour_build(fun = function(x, y) c(1, 2, 3), input = "xy", type = "contour", breaks = 0),
    "got 3"
  )
})

test_that("difficult curves match the backend method by method", {
  skip_if_not_installed("isobandf")
  cases <- isobandf::singular_contours(c(0.03, -0.02))
  for (name in c("cusp", "crossing")) {
    case <- cases[[name]]
    for (m in c("quadtree", "trace", "dual", "surface_nets", "project")) {
      ref <- isobandf::isolines_f(case$f, case$xlim, case$ylim, case$level,
                                  method = m, max_depth = 6L)
      d <- contour_build(
        fun = case$f, input = "xy", xlim = case$xlim, ylim = case$ylim,
        type = "contour", breaks = case$level, method = m
      )
      expect_equal(d$x, iso_xy(ref, "x"), label = paste(name, m))
      expect_equal(d$y, iso_xy(ref, "y"), label = paste(name, m))
    }
    ref <- isobandf::isobands_f(case$f, case$xlim, case$ylim, -Inf, case$level,
                                max_depth = 6L)
    d <- contour_build(
      fun = case$f, input = "xy", xlim = case$xlim, ylim = case$ylim,
      type = "contour_filled", breaks = c(-Inf, case$level)
    )
    expect_equal(d$x, iso_xy(ref, "x"), label = name)
    expect_equal(d$subgroup, iso_xy(ref, "id"), label = name)
  }
})

test_that("a small loop missed at min_depth 4 reappears at min_depth 5", {
  skip_if_not_installed("isobandf")
  blip <- function(v) sum((v - 1/16)^2) - 0.04^2
  w <- testthat::capture_warnings(
    d4 <- contour_build(fun = blip, type = "contour", breaks = 0)
  )
  expect_equal(nrow(d4), 0)
  expect_length(w, 1)
  d5 <- contour_build(
    fun = blip, type = "contour", breaks = 0, contour_args = list(min_depth = 5)
  )
  expect_gt(nrow(d5), 0)
  r <- sqrt((d5$x - 1/16)^2 + (d5$y - 1/16)^2)
  expect_equal(mean(r), 0.04, tolerance = 0.05)
})

# --- without isobandf ---

test_that("without isobandf the default draws what method = \"grid\" draws", {
  f <- function(v) sin(2 * v[1]) + v[2]^2
  for (type in c("contour", "contour_filled")) {
    with <- contour_build(fun = f, type = type, method = "grid")
    without <- local({
      local_mocked_bindings(isobandf_installed = function() FALSE)
      rlang::reset_message_verbosity("ggfunction_isobandf")
      expect_message(d <- contour_build(fun = f, type = type), "isobandf")
      d
    })
    expect_gt(nrow(with), 0)
    expect_identical(without, with, label = type)
  }
  rlang::reset_message_verbosity("ggfunction_isobandf")
})

# --- option validation ---

test_that("contour options are rejected on raster and precomputed layers", {
  f <- function(v) sum(v)
  expect_error(geom_function_2d_1d(fun = f, method = "grid"), "only applies to function contours")
  expect_error(geom_function_2d_1d(fun = f, input = "xy"), "This layer draws a raster")
  expect_error(geom_function_2d_1d(fun = f, contour_args = list(max_depth = 7)), "contour_args")
  expect_error(geom_function_2d_1d(type = "contour", method = "quadtree"), "precomputed")

  d <- expand.grid(x = 1:3, y = 1:3)
  d$z <- d$x * d$y
  expect_error(
    ggplot_build(ggplot(d, aes(x, y, z = z)) + layer(
      stat = StatFunction2dContour, geom = "contour", position = "identity",
      params = list(fun = NULL, method = "quadtree")
    )),
    "precomputed"
  )

  # Defaults pass through silently.
  expect_silent(geom_function_2d_1d(fun = f))
  expect_silent(geom_function_2d_1d(fun = f, method = NULL, input = "point", contour_args = list()))
  expect_silent(
    ggplot_build(ggplot(d, aes(x, y, z = z)) +
                   geom_function_2d_1d(fun = NULL, type = "contour", breaks = 4))
  )
})

test_that("invalid contour settings fail before fun is called", {
  calls <- 0L
  f <- function(v) {
    calls <<- calls + 1L
    sum(v)
  }
  bad <- list(
    list(method = "quadtree", n = 30),
    list(n = 30, contour_args = list(max_depth = 7)),
    list(contour_args = list(foo = 1)),
    list(contour_args = list(max_depth = 25)),
    list(method = "trace", contour_args = list(lipschitz = 1)),
    list(method = "triangles", contour_args = list(decider = "mean")),
    list(input = "points"),
    list(breaks = c(0, NA)),
    list(bins = 0)
  )
  for (args in bad) {
    expect_error(do.call(geom_function_2d_1d, c(list(fun = f, type = "contour"), args)))
  }
  expect_error(geom_function_2d_1d(fun = f, type = "contour_filled", breaks = 1), "two strictly increasing")
  expect_equal(calls, 0L)

  # Layers built directly are validated at build time, still before sampling.
  skip_if_not_installed("isobandf")
  expect_error(
    ggplot_build(ggplot() + layer(
      stat = StatFunction2dContour, geom = "contour", position = "identity",
      data = data.frame(x = NA_real_, y = NA_real_),
      params = list(fun = f, xlim = c(-1, 1), ylim = c(-1, 1),
                    contour_args = list(max_depth = 25))
    )),
    "Invalid contour settings"
  )
  expect_equal(calls, 0L)
})

test_that("stat_function_2d_1d and raster layers are unchanged", {
  f <- function(v) v[1] + 2 * v[2]
  d <- ggplot_build(ggplot() + geom_function_2d_1d(fun = f, n = 4))$data[[1]]
  expect_equal(nrow(d), 16)
  expect_equal(d$z, d$x + 2 * d$y)
})
