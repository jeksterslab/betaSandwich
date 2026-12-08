# betaSandwich 1.1.0

## Major

- Added `SCorSandwich()`, `PCorSandwich()`, `DeltaRSqSandwich()`, and
  `FSqSandwich()`: delta-method intervals for semipartial correlations,
  squared partial correlations, the improvement in R-squared, and Cohen's
  f-squared (global and local), with normal-theory, ADF, or HC standard
  errors, as in betaMC and betaNB.
- `RSqBetaSandwich()` is removed. Use `RSqSandwich()`, which gives the same
  estimates. Its standard errors are larger, because those of
  `RSqBetaSandwich()` were too small (see "Patch"). Its intervals and tests
  use the normal distribution, as the other functions do, and its estimates
  are named `rsq` and `adj`.
- The new functions and `DiffBetaSandwich()` return objects of class
  `essandwich` with one set of methods. `DiffBetaSandwich()` objects also
  keep the class `diffbetasandwich`.

## Minor

- Selective standardization: the arguments `std_y` and `std_x` standardize
  only y or only the named regressors (for example, leave a dummy
  variable in its 0-1 units). The defaults give the same results as
  before.
- `DiffBetaSandwich()` stops when the slopes are not fully standardized.

## Patch

- `BetaHC()` and the HC-based functions are faster: the internal `.GammaHC()` builds the
  `vech(d_i d_i' - Sigma)` rows for all observations at once and uses `crossprod()`
  (n = 5000, 8 regressors: 0.88 s to 0.02-0.07 s); the results are unchanged.
- `BetaADF()` and the ADF-based functions are faster: the internal ADF
  covariance of the `vech(d_i d_i')` rows is built for all observations at
  once and uses `crossprod()`; the results are unchanged.

- Fixed the standard error of R-squared in `RSqBetaSandwich()`, which was
  too small for every covariance type, more so for a small R-squared (by a
  factor of about 2 for an R-squared of .80, 3 for .24, and 8 for .03 in
  three data sets). Intervals from earlier versions were too narrow. The
  corrected standard error is in `RSqSandwich()`. With R-squared
  as a parameter, the variance of y is beta' Sigma_X beta / R-squared, so
  its derivatives with respect to beta and Sigma_X are now divided by
  R-squared.
- The internal copies from linearAlgebra 0.0.5 (a faster duplication matrix
  and its inverse) and processLM 0.0.11 are current; the results are
  unchanged.

## Documentation

- Add `SCorSqSandwich()` for the image of a signed-semipartial interval under squaring.
- Add a package help page; the description, README, and vignettes list the current features.
- The definitions and formulas of the effect sizes are in the roxygen documentation and in the effect size vignette; the README no longer carries them.
- Add examples for `SCorSqSandwich()` and for the `coef()`, `vcov()`, and `confint()` methods to the effect size vignette.
- Replace roxygen links to betaDelta (not on CRAN) with code text, and wrap the roxygen lines at 80 characters.
- The examples name every argument (`stats::lm(formula = ..., data = ...)`,
  `BetaHC(object = object)`), as in the other beta packages.
- `DeltaRSqSandwich()` cites Algina et al. (2007, 2008a, 2008b, 2010), and
  `FSqSandwich()` cites Selya et al. (2012).

# betaSandwich 1.0.9

## Patch

- Minor edits to methods.

# betaSandwich 1.0.8

## Patch

- Minor edits to methods.

# betaSandwich 1.0.7

## Patch

- Minor documentation edits.

# betaSandwich 1.0.6

## Patch

- Minor documentation edits.

# betaSandwich 1.0.5

## Patch

- Added degrees of freedom to the table of results.

# betaSandwich 1.0.4

## Patch

- Added the `DiffBetaSandwich()` and the `RSqBetaSandwich()` functions.

# betaSandwich 1.0.3

## Patch

- Added the `BetaADF()` function.

# betaSandwich 1.0.2

## Patch

- Factor variables are dummy coded.

# betaSandwich 1.0.1

## Patch

- Added the `nas1982` data set.
- Minor edits to methods.

# betaSandwich 1.0.0

## Major

- And so it begins.
