# Manual benchmark of function contours in geom_function_2d_1d().
#
# Compares the regular grid (the previous default, `method = "grid"` or an
# explicit `n`) with isobandf's quadtree at the default `max_depth = 6` and
# at isobandf's own default `max_depth = 8`, for f(v) = sum(v^2) on
# [-1, 1]^2. Reports point evaluations, median ggplot_build() time and
# allocation, drawing time (separately), vertex counts, the maximum distance
# of contour vertices from the exact circles, and missed levels. It is not
# run by R CMD check and writes no files. Install the local package source
# first, then run from the repository root:
#
#   source("inst/benchmarks/benchmark-function-contours.R")

for (pkg in c("bench", "ggplot2", "ggfunction")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Package '", pkg, "' is required to run this benchmark.", call. = FALSE)
  }
}
suppressPackageStartupMessages({
  library(ggplot2)
  library(ggfunction)
})

calls <- 0L
f <- function(v) {
  calls <<- calls + 1L
  sum(v^2)
}

settings <- list(
  "grid 50"        = list(method = "grid"),
  "grid 65"        = list(n = 65),
  "quadtree d6"    = list(),
  "quadtree d8"    = list(contour_args = list(max_depth = 8L))
)

cases <- list(
  "one line at 0.5"      = list(type = "contour", breaks = 0.5),
  "ten lines 0.2..2"     = list(type = "contour", breaks = seq(0.2, 2, by = 0.2)),
  "ten bands 0..2"       = list(type = "contour_filled", breaks = seq(0, 2, by = 0.2)),
  "automatic lines"      = list(type = "contour"),
  "automatic bands"      = list(type = "contour_filled")
)

# Geometric error of vertices that lie on a level circle of sum(v^2).
geom_error <- function(d, type) {
  r <- sqrt(d$x^2 + d$y^2)
  if (type == "contour") {
    return(max(abs(r - sqrt(d$level))))
  }
  edge <- abs(abs(d$x) - 1) < 1e-12 | abs(abs(d$y) - 1) < 1e-12
  lv <- unique(c(d$level_low, d$level_high))
  lv <- lv[lv > 0 & is.finite(lv)]
  rr <- r[!edge]
  if (!length(rr)) return(NA_real_)
  max(vapply(rr, function(ri) min(abs(ri - sqrt(lv))), numeric(1)))
}

# Levels whose circle meets the window but produced no vertices.
missed <- function(d, type, breaks) {
  if (type == "contour") {
    lv <- breaks[breaks > 0 & breaks < 2]
    return(sum(!lv %in% unique(d$level)))
  }
  present <- unique(d$level_low)
  lows <- breaks[-length(breaks)]
  sum(!lows %in% present)
}

rows <- list()
for (cn in names(cases)) for (sn in names(settings)) {
  args <- c(list(fun = f), cases[[cn]], settings[[sn]])
  p <- ggplot() + do.call(geom_function_2d_1d, args)

  calls <- 0L
  built <- suppressWarnings(ggplot_build(p))
  n_calls <- calls
  d <- built$data[[1]]
  breaks <- cases[[cn]]$breaks
  if (is.null(breaks)) {
    breaks <- if (cases[[cn]]$type == "contour") sort(unique(d$level)) else
      sort(unique(c(d$level_low, d$level_high)))
  }

  bm <- bench::mark(suppressWarnings(ggplot_build(p)), check = FALSE,
                    min_iterations = 5, max_iterations = 30, time_unit = "ms")
  draw <- bench::mark({
    grDevices::pdf(NULL)
    grid::grid.draw(ggplot_gtable(built))
    grDevices::dev.off()
  }, check = FALSE, min_iterations = 3, max_iterations = 10, time_unit = "ms")

  rows[[length(rows) + 1L]] <- data.frame(
    request = cn, setting = sn,
    evaluations = n_calls,
    build_ms = round(as.numeric(bm$median), 1),
    build_mem_mb = round(as.numeric(bm$mem_alloc) / 2^20, 1),
    draw_ms = round(as.numeric(draw$median), 1),
    vertices = nrow(d),
    max_error = signif(geom_error(d, cases[[cn]]$type), 2),
    missed = missed(d, cases[[cn]]$type, breaks)
  )
}
res <- do.call(rbind, rows)
print(res, row.names = FALSE)
cat(
  "\n", R.version.string, "; ggplot2 ", format(packageVersion("ggplot2")),
  "; isobandf ", format(packageVersion("isobandf")),
  "; ggfunction ", format(packageVersion("ggfunction")), "\n", sep = ""
)
