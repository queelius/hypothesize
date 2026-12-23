# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Package Overview

`hypothesize` is an R package providing a consistent API for hypothesis testing, designed around principles from *Structure and Interpretation of Computer Programs* (SICP):

1. **Data Abstraction**: Tests are S3 objects with accessor functions (`pval()`, `test_stat()`, `dof()`)
2. **Closure Property**: Combining tests yields tests (`fisher_combine()`)
3. **Higher-Order Functions**: Transform tests into new tests (`adjust_pval()`)

## Development Commands

```r
# Generate documentation from roxygen2 comments
devtools::document()

# Run tests
devtools::test()

# Run tests with coverage
covr::package_coverage()

# Check package (R CMD check)
devtools::check()

# Build vignettes
devtools::build_vignettes()

# Install from source
devtools::install()
```

## Architecture

### Core Design Pattern

```
hypothesis_test (base constructor)
       │
       ├── z_test (simplest primitive)
       ├── wald_test (general parameters)
       ├── lrt (model comparison)
       ├── score_test (null model only)
       ├── fisher_combined_test (from fisher_combine)
       ├── intersection_test, union_test (max p, min p)
       ├── complemented_test (from complement_test)
       └── adjusted_test (from adjust_pval)

confidence_set (from invert_test; accessors lower(), upper())
```

### Generic Methods (the API)

All hypothesis test objects implement:
- `pval(x)` — extract p-value
- `test_stat(x)` — extract test statistic
- `dof(x)` — extract degrees of freedom
- `is_significant_at(x, alpha)` — check significance

Additional methods for specific types:
- `confint(x)` — extract confidence interval (wald_test, z_test)

### Key Functions

| Function | Purpose | SICP Principle |
|----------|---------|----------------|
| `hypothesis_test()` | Base constructor | Data abstraction |
| `z_test()` | One-sample z-test | Primitive |
| `wald_test()` | Test parameter = value | Primitive |
| `lrt()` | Compare nested models | Primitive |
| `score_test()` | Test using the null model only | Primitive |
| `fisher_combine()` | Combine independent p-values | Closure property |
| `intersection_test()` | Reject if all reject (max p, a valid test) | Closure property |
| `union_test()` | Reject if any rejects (min p, screening only) | Closure property |
| `complement_test()` | `1 - p`: same null, opposite tail | Higher-order function |
| `adjust_pval()` | Multiple testing correction | Higher-order function |
| `confint()` | CI from test | Duality |
| `invert_test()` | Confidence set from any test, by grid search | Duality |

### Statistical claims to keep straight

- The combinators form a De Morgan algebra, not a Boolean algebra. Excluded
  middle fails: at `p = 0.5` neither a test nor its complement rejects.
- `complement_test()` is not an equivalence test. Equivalence needs two
  one-sided tests: `intersection_test()` of one-sided `z_test()`s.
  `wald_test()` is two-sided, so it is wrong for this.
- `union_test()` does not control the error rate without `adjust_pval()`.
- `lower()` and `upper()` return grid values. `invert_test()` warns when the set
  reaches the edge of the grid.

### Extension Pattern

To add a new hypothesis test:

```r
my_test <- function(data, null_value) {
  stat <- compute_statistic(data, null_value)
  p.value <- compute_pvalue(stat)
  hypothesis_test(
    stat = stat,
    p.value = p.value,
    dof = length(data) - 1,
    superclasses = "my_test",
    data = data,
    null_value = null_value
  )
}
```

The new test automatically inherits all generic methods.

## Key Files

- `R/hypothesize.R`: all package code
- `tests/testthat/test-hypothesis-tests.R`: all tests
- `vignettes/introduction.Rmd`: tutorial
- `vignettes/boolean-algebra.Rmd`: AND, OR and complement, equivalence, test inversion

## Package Dependencies

- **Imports**: `stats` (pchisq, pnorm, qnorm, p.adjust)
- **Suggests**: `testthat`, `knitr`, `rmarkdown`
