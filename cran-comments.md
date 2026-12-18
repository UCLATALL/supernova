## Release summary

This patch addresses the CRAN check failures in supernova 3.0.2. The test for `str(number(1))` checks the `dbl` label with or without leading whitespace across R and vctrs versions.

Mixed-model tests use four local data frames verified against the original JMRData examples. This removes the GitHub installation during checks and addresses the NOTE about files left in the check directory.

## R CMD check results

The supernova 3.0.3 source archive passed `R CMD check --as-cran` on macOS 27.2.1 (arm64) with R 4.6.1 and vctrs 0.7.4, with 0 errors, 0 warnings and 0 notes.

Before the version bump, the same code passed GitHub Actions checks on macOS, Windows and Ubuntu with R-release and on Ubuntu with R-devel. The full test suite also passed locally on R 4.5.1 with both vctrs 0.7.3 and 0.7.4.

Win-builder on Windows R-devel reported one warning because the pre-release check used 3.0.2, the version already on CRAN. The tests passed. The 3.0.3 archive passed the incoming version check locally.

## Reverse dependencies

Local R CMD checks against supernova 3.0.3 passed for coursekata 0.21.0, eda4treeR 1.1.0 and gvcR 0.4.0. These checks excluded manuals and vignettes.
