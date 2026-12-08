## Release summary

This is a minor update (1.0.9 -> 1.1.0).

- New functions: `SCorSandwich()`, `PCorSandwich()`, `DeltaRSqSandwich()`, `FSqSandwich()`, and `SCorSqSandwich()`.
- Selective standardization through `std_y` and `std_x`.
- The standard error of R-squared in `RSqBetaSandwich()` was too small, by a factor that depends on R-squared (about 2 to 8 in three data sets); the fix is in `RSqSandwich()`.
- `RSqBetaSandwich()` is removed. Its replacement, `RSqSandwich()`, gives the same estimates and the corrected standard errors.
  The reverse dependencies that Suggest betaSandwich (betaDelta, betaMC, betaNB) do not use `RSqBetaSandwich()`.

## Test environments

- Linux (x86_64, Apptainer image), R 4.6.2: `R CMD check --as-cran`, Status: OK.
- win-builder (R-devel): TODO (the maintainer runs this before submission).
- GitHub Actions (2026-12-06), all pass: Ubuntu (R-devel, R-release, and the four releases before it; R-devel and R-release on arm64 too), Windows (R-release, also on arm64, and the release before it), and macOS (R-devel and R-release).
- R-hub containers (2026-12-06): ubuntu-clang, ubuntu-gcc16, ubuntu-next, ubuntu-release, nosuggests, donttest, atlas, blis, mkl, lto, nold, gcc16, vnu, clang23, and debian-clang; all pass.

## R CMD check results

0 errors | 0 warnings | 0 notes (Linux, R 4.6.2; test coverage 98.43%). TODO: the win-builder results.

## Reverse dependencies

betaDelta, betaMC, and betaNB Suggest betaSandwich. None calls `RSqBetaSandwich()`. TODO: the results of `R CMD check` of their CRAN versions with betaSandwich 1.1.0.
