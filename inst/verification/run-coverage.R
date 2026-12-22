# Full coverage simulation. From the package root:
#
#   Rscript inst/verification/run-coverage.R [reps] [output.csv]
#
# Runs on the installed ggfunction, prints one row per setting, and exits with
# status 1 if any confidence statement falls short of its claim. The committed
# `coverage-results.csv` comes from this script with its default settings.

args <- commandArgs(trailingOnly = TRUE)
reps <- if (length(args) >= 1L) as.integer(args[1L]) else 10000L
output <- if (length(args) >= 2L) args[2L] else NULL

source(system.file("verification", "coverage.R", package = "ggfunction", mustWork = TRUE))

cases <- coverage_cases()
jobs <- expand.grid(
  level = c(0.80, 0.90, 0.95, 0.99), n = c(30, 50, 200, 500),
  case = seq_along(cases)
)

RNGkind("L'Ecuyer-CMRG")
set.seed(20261222)
cores <- if (.Platform$OS.type == "unix") max(1L, parallel::detectCores() - 1L) else 1L
results <- parallel::mclapply(
  seq_len(nrow(jobs)),
  function(j) {
    simulate_coverage(jobs$n[j], jobs$level[j], reps, cases[jobs$case[j]])
  },
  mc.cores = cores, mc.preschedule = FALSE
)
failed <- !vapply(results, is.data.frame, logical(1))
if (any(failed)) stop("Simulation error: ", results[[which(failed)[1L]]])
results <- do.call(rbind, results)

options(width = 160, max.print = 1e5)
print(results, row.names = FALSE, right = FALSE, digits = 4)
if (!is.null(output)) {
  results$se <- signif(results$se, 3)
  utils::write.csv(results, output, row.names = FALSE)
}

short <- results[!results$ok, ]
if (nrow(short)) {
  cat("\nBelow the claimed level:\n")
  print(short, row.names = FALSE, right = FALSE, digits = 4)
  quit(status = 1L)
}
cat("\nEvery claim holds.\n")
