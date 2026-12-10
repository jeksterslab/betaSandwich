## Release summary

This is a minor update (1.0.9 -> 1.1.0).

- New functions: `SCorSandwich()`, `PCorSandwich()`, `DeltaRSqSandwich()`, `FSqSandwich()`, and `SCorSqSandwich()`.
- Selective standardization through `std_y` and `std_x`.
- The standard error of R-squared in `RSqBetaSandwich()` was too small, by a factor that depends on R-squared (about 2 to 8 in three data sets); the fix is in `RSqSandwich()`.
- `RSqBetaSandwich()` is removed. Its replacement, `RSqSandwich()`, gives the same estimates and the corrected standard errors.
  The reverse dependencies that Suggest betaSandwich (betaDelta, betaMC, betaNB) do not use `RSqBetaSandwich()`.

## Test environments

- Linux (x86_64-pc-linux-gnu, Apptainer image), R 4.6.2: `R CMD check --as-cran` of the release tarball (2026-12-09), Status: 1 NOTE (see below).
- win-builder (R-devel): TODO (the maintainer runs this before submission).
- GitHub Actions (builds of 2026-12-08): Ubuntu (R-devel, R-release, and the four releases before it; R-devel and R-release on arm64 too), Windows (R-release, also on arm64, and the release before it), and macOS (R-devel and R-release): all pass (macOS R-release re-run on 2026-12-10 after a cancelled first attempt).
- R-hub containers (2026-12-08): ubuntu-release, ubuntu-next, ubuntu-gcc16, ubuntu-clang, nosuggests, donttest; atlas, blis, mkl; clang23, lto, vnu, gcc16, nold, debian-clang: all pass (the memory group does not run: no compiled code).

## R CMD check results

Linux (above): 0 errors | 0 warnings | 1 note.

- HTML validation skipped: no `tidy` in the test environment.

win-builder: TODO.

## Reverse dependencies

betaDelta, betaMC, and betaNB Suggest betaSandwich (`tools::package_dependencies(reverse = TRUE)`, 2026-12-09). None calls `RSqBetaSandwich()`.
I checked their CRAN versions betaDelta 1.0.7, betaMC 1.3.4, and betaNB 1.0.7 with betaSandwich 1.1.0 installed (`R CMD check`, 2026-12-09): Status OK for all three.
