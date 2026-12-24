# How the statistics in ggfunction are verified

A plot can look right and be wrong. These are the checks that the numbers behind
the plots go through. They are independent of each other, because a mistake
that one kind of check shares with the code is caught by another.

| Check | Question it answers | Where | When it runs |
|---|---|---|---|
| Unit tests | Does a known input give the known output? | `tests/testthat/` | every check |
| Invariance tests | Do relations that must hold between outputs hold? | `tests/testthat/test-invariance.R` | every check |
| Drawing tests | Does the finished picture show the function? | `tests/testthat/test-drawn-steps.R` | every check |
| Exact specification | Does the code agree with the textbook definition, evaluated in exact arithmetic? | `lean/Oracle.lean`, `tests/testthat/test-lean-oracle.R` | every check |
| Coverage simulation | Do the confidence bands hold their level? | `inst/verification/coverage.R` | small version every check; full version monthly |
| Mutation testing | Would the tests notice an error? | `inst/verification/mutation-test.R` | by hand, after changes to the statistics |

## Invariance tests

These state what must not change, or how it must change. Changing the units of
the data must not change the picture. Every route to the same distribution must
give the same curve. A log axis must show the same numbers as a linear one.
Without censoring, the Kaplan-Meier curve must equal one minus the empirical
CDF. No reference values are needed, so the tests can cover many cases.

## Drawing tests

The tests above look at the data behind a plot. These build the plot, read every
segment and circle of a step function back from the graphical objects, and
compare them with the function, on ordinary, square-root and reversed axes.

## Exact specification

`lean/Oracle.lean` defines each empirical and discrete statistic as its textbook
sum, product or count and evaluates it over the rational numbers. It writes test
cases with exact answers, which are stored in
`tests/testthat/fixtures/lean-oracle.txt`. Lean is needed only to regenerate
them:

```sh
lean --run lean/Oracle.lean > tests/testthat/fixtures/lean-oracle.txt
```

It covers risk sets, the Kaplan-Meier and Nelson-Aalen estimates, their variance
sums, the transformed time of the equal-precision band, the empirical CDF and
quantile function with its band, discrete tail shading, and discrete highest
density regions. It does not cover critical values or anything that needs
integration.

## Coverage simulation

Each simulated sample goes through the stat that draws the band, and the limits
are compared with the truth over their whole range. The full run covers 14
settings, 4 sample sizes and 4 levels with 10,000 samples each:

```sh
Rscript inst/verification/run-coverage.R 10000 inst/verification/coverage-results.csv
```

It uses the installed package and takes a few minutes on ten cores. The GitHub
workflow `coverage-simulation` runs it every month, on pull requests that touch
the bands, and on request. The results are shown in
`vignette("coverage-simulation")`.

## Mutation testing

The script makes one small change at a time to a statistical function, such as
`<=` for `<`, and runs the tests:

```sh
Rscript inst/verification/mutation-test.R                  # all
Rscript inst/verification/mutation-test.R "^.tabulate_km$" # one function
```

A change that no test notices is a gap in the tests, or a change without effect.
In December 2026 the tests noticed about three in four of 1,593 changes. The others
were read one by one, and tests were added where they showed a gap. What is left
is mostly without effect: `<` for `<=` between numbers that are never equal, or a
guard whose case is caught again later. The rest are tolerances, grid sizes and
search heuristics, which the tests hold to their accuracy but not to their exact
values. A complete run takes about half an hour on ten cores.
