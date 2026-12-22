# Mutation testing of the statistical core. From the package root:
#
#   Rscript inst/verification/mutation-test.R [pattern] [output.csv]
#
# Coverage tools report which lines the tests run. This script reports which
# lines the tests check. It makes one small change at a time to a statistical
# function (`+` becomes `-`, `<` becomes `<=`, `pmin` becomes `pmax`, ...) and
# runs the tests. If they still pass, nothing checks that piece of code.
#
# Some survivors change nothing that matters, such as `<` for `<=` between
# numbers that are never equal. Each survivor needs a look; the score alone
# says little. `pattern` restricts the run to objects whose name matches.
#
# Needs pkgload, testthat and a Unix system (each mutant runs in a fork).

args <- commandArgs(trailingOnly = TRUE)
pattern <- if (length(args) >= 1L) args[1L] else "."
output <- if (length(args) >= 2L) args[2L] else NULL

# The statistical core, and the tests that are expected to guard it, fastest
# first. A mutant is run against each file in turn until one fails.
targets <- list(
  list(
    file = "R/numerical-integration.R",
    objects = c("mass_scan_points", "locate_modes", "integration_knots",
                "integrate_piece", "cumulative_integral"),
    tests = c("numerical-integration", "distribution-conversions",
              "helper-functions", "geom_pdf", "invariance")
  ),
  list(
    file = "R/distribution-conversions.R",
    objects = c("pdf_to_cdf", "difference_step", "difference_bracket", "cdf_to_pdf",
                "cdf_to_qf", "qf_to_cdf", "hf_to_chf", "hf_to_cdf", "hf_to_pdf",
                "pdf_to_survival", "survival_to_hf", "survival_to_chf",
                "chf_to_survival", "survival_to_cdf"),
    tests = c("distribution-conversions", "numerical-integration",
              "helper-functions", "geom_hf", "geom_chf", "invariance")
  ),
  list(
    file = "R/helper-functions.R",
    objects = c("discrete_support", "discrete_cdf_below", "filter_discrete_xlim",
                "discrete_hdr_probs", "pmf_shade_index", "validate_conf_level",
                "dkw_halfwidth", "validate_ppoints_offset", "order_stat_sample",
                "discrete_step_segments"),
    tests = c("helper-functions", "discrete-correctness", "geom_pmf",
              "geom_cdf_discrete", "geom_ppplot", "drawn-steps",
              "empirical-correctness", "lean-oracle", "invariance")
  ),
  list(
    file = "R/scale-helpers.R",
    objects = c("scale_forward", "scale_inverse", "scale_forward_limit",
                "scale_orientation", "raw_sample"),
    tests = c("transformed-scales", "drawn-steps", "empirical-correctness",
              "invariance")
  ),
  list(
    file = "R/curve-extent.R",
    objects = c("axis_limits", "beyond_support", "support_edges",
                "lifetime_support", "apply_y_mapping", "plausible_values",
                "keeps_value", "extend_curve", "extend_side", "last_before_jump",
                "drop_undrawable", "cut_to_panel", "step_curve_ends",
                "neighboring_atoms"),
    tests = c("curve-extent", "geom_pdf$", "geom_cdf$", "drawn-steps",
              "transformed-scales", "invariance")
  ),
  list(
    file = "R/geom_ecdf.R",
    objects = c(".tabulate_empirical", ".expand_step_ribbon", ".place_step_band",
                "StatECDF", "StatECDFBand", "StatEQF", "StatEQFBand", "StatEPMF",
                "StatECHF", "StatECHFBand"),
    tests = c("geom_ecdf$", "geom_echf", "drawn-steps", "transformed-scales",
              "empirical-correctness", "lean-oracle", "invariance", "coverage")
  ),
  list(
    file = "R/geom_ecdf_km.R",
    objects = c(".tabulate_km", ".observed_time_range", "validate_ep_range",
                ".ep_critical_value", ".km_ep_band", ".censoring_times",
                "StatECDFKM", "StatECDFKMBand", "StatCensorMarks", "StatECHFNA",
                ".echf_na_intervals", "StatECHFNAInterval"),
    tests = c("geom_ecdf_km", "drawn-steps", "transformed-scales",
              "empirical-correctness", "lean-oracle", "invariance", "coverage")
  ),
  list(
    file = "R/geom_ppplot.R",
    objects = c("StatPPPlot", "StatPPPlotBand", "StatSPPlot", "StatSPPlotBand",
                "StatQQPlot", "StatQQPlotBand", "compute_qqplot_band",
                "sp_transform"),
    tests = c("geom_ppplot", "empirical-correctness", "invariance", "coverage")
  ),
  list(
    file = "R/geom_pdf.R",
    objects = c("pdf_probability_intervals", "pdf_mark_intervals",
                "pdf_hdr_cutoff", "pdf_in_hdr", "pdf_hdr_boundaries",
                "pdf_shade_hdr", "pdf_insert_boundary_rows"),
    tests = c("geom_pdf$", "transformed-scales", "invariance")
  ),
  list(
    file = "R/geom_cdf_discrete.R", objects = "StatCDFDiscrete",
    tests = c("geom_cdf_discrete", "discrete-correctness", "drawn-steps",
              "transformed-scales", "invariance")
  ),
  list(
    file = "R/geom_survival_discrete.R", objects = "StatSurvivalDiscrete",
    tests = c("geom_survival_discrete", "discrete-correctness", "drawn-steps",
              "transformed-scales", "invariance")
  ),
  list(
    file = "R/geom_qf_discrete.R",
    objects = c("StatQFDiscrete", "qf_right_boundaries", "infer_qf_integer_support"),
    tests = c("geom_qf_discrete", "discrete-correctness", "drawn-steps", "invariance")
  )
)

# ── Mutations ─────────────────────────────────────────────────────────────────

swaps <- list(
  "+" = "-", "-" = "+", "*" = "/", "/" = "*",
  "<" = c("<=", ">"), "<=" = c("<", ">"), ">" = c(">=", "<"), ">=" = c(">", "<"),
  "==" = "!=", "!=" = "==", "&" = "|", "|" = "&", "&&" = "||", "||" = "&&",
  pmin = "pmax", pmax = "pmin", min = "max", max = "min",
  any = "all", all = "any", which.max = "which.min"
)
# These calls can be dropped, leaving their first argument.
droppable <- c("!", "rev", "sort", "unique", "cumsum", "sqrt", "scale_forward",
               "scale_forward_limit", "scale_inverse")
# Messages are not statistics.
skipped <- c("cli_abort", "cli_warn", "cli_inform", "cli_alert", "stop",
             "warning")

call_name <- function(e) {
  f <- e[[1L]]
  if (is.name(f)) return(as.character(f))
  if (is.call(f) && as.character(f[[1L]]) %in% c("::", "$")) {
    return(as.character(f[[3L]]))
  }
  ""
}

#' All single mutations of an expression, as a list of
#' `list(code = <mutated expression>, from = , to = )`.
mutate_expression <- function(e) {
  found <- list()
  add <- function(code, from, to) {
    found[[length(found) + 1L]] <<- list(code = code, from = from, to = to)
  }
  show <- function(x) substr(paste(deparse(x, width.cutoff = 500L), collapse = " "), 1, 100)

  # `rebuild` puts a mutated subexpression back into the whole.
  walk <- function(node, rebuild) {
    if (is.numeric(node) && length(node) == 1L && node %in% c(0, 0.5, 1, 2)) {
      new <- if (node == 0) 1 else if (node == 1) 2 else if (node == 2) 1 else 0.25
      if (is.integer(node)) new <- as.integer(new)
      add(rebuild(new), show(node), show(new))
    } else if (is.logical(node) && length(node) == 1L && !is.na(node)) {
      add(rebuild(!node), show(node), show(!node))
    } else if (is.call(node)) {
      name <- call_name(node)
      if (name %in% skipped) return(invisible())
      if (is.name(node[[1L]])) {
        unary <- name == "-" && length(node) == 2L
        for (to in if (!unary) swaps[[name]]) {
          new <- node
          new[[1L]] <- as.name(to)
          add(rebuild(new), show(node), show(new))
        }
        if (unary) add(rebuild(node[[2L]]), show(node), show(node[[2L]]))
        if (name %in% droppable && length(node) >= 2L) {
          kept <- node[[if (startsWith(name, "scale_")) 3L else 2L]]
          add(rebuild(kept), show(node), show(kept))
        }
      }
      # Leave argument defaults alone: they are interface, not computation.
      parts <- if (name == "function") 3L else seq_along(node)[-1L]
      for (i in parts) {
        child <- node[[i]]
        if (missing(child) || is.null(child)) next
        local({
          at <- i
          walk(child, function(new) {
            out <- node
            out[[at]] <- new
            rebuild(out)
          })
        })
      }
    }
    invisible()
  }
  walk(e, identity)
  found
}

# ── Running ───────────────────────────────────────────────────────────────────

suppressMessages(pkgload::load_all(".", quiet = TRUE))
ns <- asNamespace("ggfunction")
options(ggfunction.quiet = TRUE)

# Stopping at the first failure saves time. It is also needed for mutants that
# never end: R drops the time limit once it is reached, so the next test would
# run without one.
run_tests <- function(tests) {
  for (test in tests) {
    result <- tryCatch({
      setTimeLimit(elapsed = 120, transient = TRUE)
      utils::capture.output(suppressMessages(suppressWarnings(
        testthat::test_dir(
          "tests/testthat", filter = test, reporter = "stop", load_package = "none",
          env = new.env(parent = ns)
        )
      )))
      "passed"
    }, error = function(e) "failed")
    setTimeLimit()
    if (result == "failed") return(test)
  }
  NA_character_
}

mutants <- list()
for (target in targets) {
  code <- as.list(parse(target$file, keep.source = FALSE))
  names(code) <- vapply(code, function(e) {
    if (is.call(e) && as.character(e[[1L]])[1L] == "<-") as.character(e[[2L]])[1L] else ""
  }, "")
  absent <- setdiff(target$objects, names(code))
  if (length(absent)) stop("Not found in ", target$file, ": ", toString(absent))
  for (object in grep(pattern, target$objects, value = TRUE)) {
    for (m in mutate_expression(code[[object]])) {
      mutants[[length(mutants) + 1L]] <- c(m, object = object, tests = list(target$tests))
    }
  }
}

all_tests <- unique(unlist(lapply(mutants, `[[`, "tests")))
stopifnot("The tests fail without any mutation" = is.na(run_tests(all_tests)))

cat(length(mutants), "mutants\n")
killed_by <- parallel::mclapply(mutants, function(m) {
  grDevices::pdf(NULL)
  unlockBinding(m$object, ns)
  # A mutant that cannot even be built is noticed at once.
  built <- tryCatch({ eval(m$code, ns); TRUE }, error = function(e) FALSE)
  if (!built) return("does not build")
  run_tests(m$tests)
}, mc.cores = max(1L, parallel::detectCores() - 1L), mc.preschedule = FALSE)
killed_by <- vapply(killed_by, function(k) if (is.character(k)) k else "crashed", "")

results <- data.frame(
  object = vapply(mutants, `[[`, "", "object"),
  from = vapply(mutants, `[[`, "", "from"),
  to = vapply(mutants, `[[`, "", "to"),
  killed_by = killed_by
)
if (!is.null(output)) utils::write.csv(results, output, row.names = FALSE)

by_object <- split(is.na(results$killed_by), factor(results$object, unique(results$object)))
print(data.frame(
  object = names(by_object), mutants = lengths(by_object),
  survived = vapply(by_object, sum, 0L)
), row.names = FALSE, right = FALSE)
cat(sprintf("\nNoticed: %d of %d (%.0f%%)\n", sum(!is.na(results$killed_by)),
            nrow(results), 100 * mean(!is.na(results$killed_by))))
survivors <- results[is.na(results$killed_by), c("object", "from", "to")]
if (nrow(survivors)) {
  cat("\nSurvivors:\n")
  print(survivors, row.names = FALSE, right = FALSE)
}
