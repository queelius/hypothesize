# hypothesize 1.0.1

## Corrections: please check past results

* **Bioequivalence.** The "Boolean Algebra" vignette recommended an intersection
  of two two-sided `wald_test()`s to show equivalence. That recipe is wrong. It
  also rejects when the effect is far outside the limits, so it can declare very
  different drugs equivalent: with limits 0.8 and 1.25 and a standard error of
  0.08, an estimate of 1.5 gave p = 0.002 where the correct value is 0.999. The
  vignette and `?intersection_test` now show two one-sided tests. The code of
  `intersection_test()` was correct and has not changed. **If you followed the
  old recipe, repeat the analysis.**
* **`complement_test()` is not an equivalence test**, as its documentation
  claimed. A small `1 - p` does not show that a parameter is close to the null
  value. If you used it that way, repeat the analysis with two one-sided tests.
* **The combinators do not form a Boolean algebra**, as the documentation
  claimed. De Morgan's laws hold, but a test and its complement can both fail to
  reject. The documentation now also says plainly that `union_test()` does not
  control the error rate unless you adjust the component tests first.

## Bug fixes

* `invert_test()` now warns when the confidence set reaches the edge of the
  grid. Before, `lower()` and `upper()` silently returned the edge of the grid as
  if it were a confidence limit. If a limit you reported equals the first or last
  value of your grid, recompute it with a wider grid.
* Printing a confidence set now lists its separate pieces when it has gaps, and
  no longer says that all null values were rejected when only the grid values
  were.
* `wald_test()` and `score_test()` now reject a `vcov` or `fisher_info` matrix
  that is not positive definite. Before, an indefinite matrix gave a meaningless
  and sometimes negative statistic. If your matrix may have a negative eigenvalue,
  recompute. Results for positive-definite matrices are the same up to rounding.
* `wald_test()` and `score_test()` no longer call a positive-definite matrix
  singular because its parameters have very different scales, such as a failure
  rate next to a shape parameter.
* `wald_test()` and `score_test()` now reject a matrix that is not symmetric.
  Before, the lower triangle was not checked, so a mistake in building the matrix
  gave a statistic without a warning. Differences from rounding are still
  accepted.
* `fisher_combine()` accepts a p-value of 0, which very significant tests
  produce by underflow. It used to stop with an error.
* The documentation of `confint()` and `adjust_pval()` now says that the interval
  of an adjusted test is not itself adjusted for multiple testing.

# hypothesize 1.0.0

## Improvements since 0.11.0

* `lrt()` now accepts standard R `logLik` objects (from `stats::logLik()`),
  deriving degrees of freedom automatically from their `df` attributes.
* `confint.z_test()` now returns one-sided confidence bounds for one-sided
  tests (`alternative = "less"` or `"greater"`).
* `adjust_pval()` preserves all original test fields (estimate, se, etc.),
  so `confint()` works on adjusted tests.
* `union_test()` computes `min(p)` directly instead of via De Morgan chain,
  avoiding floating-point cancellation at extreme p-values.
* `intersection_test()` and `union_test()` use `NA` for `stat` and `dof`
  (these operations have no natural test statistic).
* Input validation on all primitive constructors: `z_test()` rejects empty
  data and non-positive sigma; `wald_test()` rejects zero/negative se and
  singular vcov; `score_test()` rejects zero/negative fisher_info;
  `lrt()` validates positive dof and warns on negative LRT statistics.
* All `sapply()` replaced with `vapply()` for type safety.
* All examples use `set.seed()` for reproducibility.
* R source is ASCII-only.
* 227 tests, 100% line coverage.

# hypothesize 0.11.0

## New Features

* `score_test()`: Score (Lagrange multiplier) test, completing the
  Wald/LRT/Score trinity. Supports univariate and multivariate cases.
* `complement_test()`: NOT operation — negates a test (p → 1-p). Connects
  to equivalence testing.
* `intersection_test()`: AND combinator — rejects when all component tests
  reject. P-value = max(p_i).
* `union_test()`: OR combinator — rejects when any component test rejects.
  Implemented via De Morgan's law: NOT(AND(NOT(...))).
* `invert_test()`: Test-confidence duality — inverts any test constructor
  into a confidence set via grid search.
* `lower()` and `upper()`: Generic accessors for confidence set bounds.
* `wald_test()` now accepts a `vcov` matrix for multivariate testing.

## Boolean Algebra

The combination of `complement_test()`, `intersection_test()`, and
`union_test()` forms a Boolean algebra over hypothesis tests. De Morgan's
laws hold by construction: `union_test(a, b)` is literally defined as
`complement_test(intersection_test(complement_test(a), complement_test(b)))`.

# hypothesize 0.10.0

## New Features

* `z_test()`: One-sample z-test, the simplest hypothesis test primitive
* `fisher_combine()`: Combine independent p-values using Fisher's method (demonstrates closure property)
* `adjust_pval()`: Multiple testing correction as a higher-order function
* `confint()` methods for `wald_test` and `z_test` (test-CI duality)

## Bug Fixes

* Fixed `wald_test()` p-value calculation: now correctly uses chi-squared(1) distribution for the squared z-statistic

## Improvements

* All test constructors store their inputs for introspection
* Enhanced roxygen2 documentation with mathematical formulas and examples
* Added 83 testthat tests
* Added introductory vignette explaining SICP-inspired design principles
* Updated package description to reflect new functionality

# hypothesize 0.9

* Initial release with `hypothesis_test()`, `lrt()`, and `wald_test()`
