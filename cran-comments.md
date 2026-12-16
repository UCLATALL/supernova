## Release summary

This patch addresses the CRAN check failures in supernova 3.0.2.
The test for `str(number(1))` now checks the `dbl` label with or without
leading whitespace. It runs on CRAN across supported R versions.

Mixed-model tests now use four local data frames verified against the
original JMRData examples. This removes the GitHub installation during
checks and addresses the NOTE about files left in the check directory.

There are no changes to statistical calculations or exported functions.

## Local checks

- macOS 27.2.1 (arm64), R 4.5.1 with vctrs 0.7.3 and 0.7.4
- macOS 27.2.1 (arm64), R 4.6.1 with vctrs 0.7.4

The full test suite passed on all three configurations.

## Reverse dependencies

Local R CMD checks against the updated package passed for coursekata
0.21.0, eda4treeR 1.1.0, and gvcR 0.4.0. These checks excluded manuals
and vignettes.
