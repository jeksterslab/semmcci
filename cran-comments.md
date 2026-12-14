## Release summary

This is a patch update (1.1.6 -> 1.1.7).

- `MC()`, `MCMI()`, `MCFunc()`, and `MCGeneric()` with `decomposition = "chol"` use the eigenvalue decomposition when `chol()` fails on a singular sampling variance-covariance matrix (for example, equality constraints).
- New internal `.MCApply()` makes `MC()` with defined parameters about 2.4 times faster; results are unchanged.
- Documentation and code style updates (named arguments, `pkg::fn()` calls, linked DOI in the README and vignette).
- The percentile confidence intervals use compiled quantiles (C++, `Rcpp` and `RcppArmadillo`), identical to `stats::quantile()`.
- `decomposition = "eigen"` (the default) uses the symmetric square root of the sampling variance-covariance matrix, so the draws
  no longer depend on the signs of the eigenvectors (they could change with the number of BLAS threads).
  Results for a fixed seed differ from 1.1.6 within Monte Carlo error.
- Examples that use data from psych run only when it is installed; bmemLavaan is removed from `Suggests`.

## Test environments

- Linux (x86_64-pc-linux-gnu, Apptainer image), R 4.6.2: `R CMD check --as-cran` of a local build of the source (2026-12-13), Status: 2 NOTEs (see below). Without the suggested packages (`_R_CHECK_DEPENDS_ONLY_=true`): Status OK.
- win-builder (2026-12-13): R-devel (2026-12-12 r91071), R 4.6.2, and R 4.5.3: Status OK.
- GitHub Actions (builds of 2026-12-13): Ubuntu (R-devel, R-release, and the four releases before it; R-devel and R-release on arm64 too), Windows (R-release, also on arm64, and the release before it), and macOS (R-devel and R-release): all pass, except macOS R-devel, where installing the dependencies from source failed before the check started (no binaries for R-devel yet; betaMC fails there the same way).
- R-hub containers (2026-12-13): ubuntu-release, ubuntu-next, ubuntu-gcc16, ubuntu-clang, nosuggests, donttest; rchk, gcc-asan, clang-asan, clang-ubsan, valgrind, m1-san; atlas, blis, mkl; clang23, lto, vnu, gcc16, nold, debian-clang: all pass, except clang23 and debian-clang, where the dependency quadprog does not compile with flang, so semmcci was not checked there.

## R CMD check results

Linux (above): 0 errors | 0 warnings | 2 notes.

- Compilation flags (`-Wdate-time`, `-Werror=format-security`, `-Wformat`): they come from the distribution's R build, not from the package's `Makevars`.
- HTML validation skipped: no `tidy` in the test environment.

win-builder: OK.

## Reverse dependencies

wsMed Imports semmcci (`tools::package_dependencies(reverse = TRUE)`, 2026-12-09; the only reverse dependency on CRAN).
I checked wsMed 1.2.2 (CRAN) with semmcci 1.1.7 installed (`R CMD check`, 2026-12-13): Status OK.
