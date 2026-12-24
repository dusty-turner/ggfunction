# A small, seeded version of the coverage simulation. It catches gross errors,
# such as a wrong constant or a shifted step. The full simulation is
# `inst/verification/run-coverage.R`, which runs on a schedule.

simulation <- new.env()
sys.source(
  system.file("verification", "coverage.R", package = "ggfunction", mustWork = TRUE),
  envir = simulation
)

test_that("every confidence statement keeps its claim", {
  skip_on_cran()
  withr::local_seed(20261222)
  res <- simulation$simulate_coverage(n = 60, level = c(0.8, 0.95), reps = 250)
  expect_equal(
    paste(res$band, res$setting, res$level)[!res$ok], character(0)
  )
  # Bands that are right are also not much too wide. Ties and plotting
  # positions make some of them conservative by design.
  continuous <- res$band %in% c("geom_ecdf", "geom_eqf", "geom_echf", "geom_ecdf_km") &
    !grepl("tie", res$setting)
  expect_true(all(res$coverage[continuous] < pmin(1, res$level + 0.12)))
})

test_that("the coverage check notices a band that is wrong", {
  withr::local_seed(1)
  too_narrow <- function(n, level) {
    band <- StatECDFBand$compute_group(
      data.frame(x = rnorm(n)), list(x = NULL, y = NULL), level = 0.6
    )
    simulation$step_band_covers(band, pnorm)
  }
  case <- list(band = "narrow", setting = "", claim = "guaranteed",
               covers = too_narrow, n_min = 1, slack = 0)
  res <- simulation$simulate_coverage(n = 60, level = 0.95, reps = 200, cases = list(case))
  expect_false(res$ok)
})

test_that("step_band_covers checks both ends of every step", {
  covers <- simulation$step_band_covers
  band <- data.frame(x = c(0, 1, 1, 2), ymin = c(0, 0, 0.4, 0.4), ymax = c(0.6, 0.6, 1, 1))
  line <- function(x) x / 2
  expect_true(covers(band, line))
  # Too high at the right end of the first step, too low at the left end of
  # the second.
  expect_false(covers(band, function(x) 0.7 * x))
  expect_false(covers(band, function(x) 0.3 * x))
  # A jump at 1 is judged by the limit from the left.
  jump <- function(x) ifelse(x < 1, 0.2, 0.9)
  expect_false(covers(band, jump))
  expect_true(covers(band, jump, truth_left = function(x) ifelse(x <= 1, 0.2, 0.9)))
  # Open limits.
  open <- data.frame(x = c(-Inf, Inf), ymin = -Inf, ymax = Inf)
  expect_true(covers(open, identity))
})
