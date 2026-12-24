# The package against an executable specification in Lean.
#
# `lean/Oracle.lean` states each statistic by its textbook definition and
# evaluates it in exact rational arithmetic. The file read here holds its
# answers; the header of `Oracle.lean` says how to regenerate it.

no_scales <- list(x = NULL, y = NULL)

oracle_cases <- function(kind) {
  lines <- readLines(test_path("fixtures", "lean-oracle.txt"))
  fields <- strsplit(lines, ";", fixed = TRUE)
  fields <- fields[vapply(fields, `[[`, "", 1L) == kind]
  lapply(fields, function(f) strsplit(f[-1L], " ", fixed = TRUE))
}

# "3/8" is 0.375, and "NA" means that the value is undefined.
exact <- function(x) {
  vapply(strsplit(x, "/", fixed = TRUE), function(q) {
    if (identical(q, "NA")) return(NA_real_)
    as.numeric(q[1L]) / as.numeric(q[2L])
  }, numeric(1))
}
flag <- function(x) x == "1"

test_that("risk sets and survival estimates match the specification", {
  cases <- oracle_cases("survival")
  expect_length(cases, 40)
  for (case in cases) {
    time <- exact(case[[1]])
    status <- as.integer(case[[2]])
    tab <- .tabulate_km(time, status, na.rm = FALSE)
    if (!any(status == 1L)) {
      expect_equal(nrow(tab), 0)
      next
    }
    expect_equal(tab$time, exact(case[[3]]))
    expect_equal(tab$n_risk, as.numeric(case[[4]]))
    expect_equal(tab$n_event, as.numeric(case[[5]]))
    expect_equal(tab$surv, exact(case[[6]]), tolerance = 1e-12)
    expect_equal(tab$chf, exact(case[[7]]), tolerance = 1e-12)
    expect_equal(tab$var_chf, exact(case[[8]]), tolerance = 1e-12)
    greenwood <- exact(case[[9]])
    defined <- !is.na(greenwood)
    expect_equal(is.finite(tab$var_surv), defined)
    expect_equal((tab$var_surv / tab$surv^2)[defined], greenwood[defined],
                 tolerance = 1e-12)

    # The band runs between the first and last event times whose transformed
    # time is in its range.
    a <- exact(case[[10]])
    inside <- which(!is.na(a) & a >= 0.05 & a <= 0.95)
    band <- .km_ep_band(tab)
    if (length(inside) < 2L) {
      expect_equal(nrow(band), 0)
    } else {
      expect_equal(band$x, tab$time[inside])
    }
  }
})

test_that("the ECDF, the EQF and the EQF band match the specification", {
  cases <- oracle_cases("sample")
  expect_length(cases, 30)
  for (case in cases) {
    x <- exact(case[[1]])
    eps <- exact(case[[2]])
    local_mocked_bindings(dkw_halfwidth = function(n, level) eps)

    ecdf <- StatECDF$compute_group(data.frame(x = x), no_scales)
    expect_equal(ecdf$x, exact(case[[3]]))
    expect_equal(ecdf$y, exact(case[[4]]), tolerance = 1e-12)

    p <- exact(case[[5]])
    eqf <- StatEQF$compute_group(data.frame(x = x), no_scales)
    at <- vapply(p, function(p) which(p <= eqf$x)[1L], integer(1))
    expect_equal(eqf$y[at], exact(case[[6]]))

    band <- StatEQFBand$compute_group(data.frame(x = x), no_scales)
    # `p` avoids the jumps, so the last corner before it gives the limits.
    row <- vapply(p, function(p) max(which(band$x <= p)), integer(1))
    lower <- exact(case[[7]])
    upper <- exact(case[[8]])
    lower[is.na(lower)] <- -Inf
    upper[is.na(upper)] <- Inf
    expect_equal(band$ymin[row], lower)
    expect_equal(band$ymax[row], upper)
  }
})

test_that("discrete shading and HDRs match the specification", {
  cases <- oracle_cases("discrete")
  expect_length(cases, 60)
  for (case in cases) {
    mass <- exact(case[[1]])
    p <- exact(case[[2]])
    q <- exact(case[[3]])
    expect_equal(pmf_shade_index(mass, p = p), flag(case[[4]]))
    expect_equal(pmf_shade_index(mass, p = p, lower.tail = FALSE), flag(case[[5]]))
    if (!identical(case[[6]], "NA")) {
      inside <- flag(case[[6]])
      expect_equal(pmf_shade_index(mass, p_lower = p, p_upper = q), inside)
      expect_equal(
        pmf_shade_index(mass, p_lower = p, p_upper = q, shade_outside = TRUE),
        !inside
      )
    }
    region <- suppressMessages(discrete_hdr_probs(mass, q))
    expect_equal(region != levels(region)[1L], flag(case[[7]]))
  }
})
