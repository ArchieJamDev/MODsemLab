# Validation

`tests/testthat/test-modsem.R` compares MODsemLab with modsem 1.0.24 in the
four methods: one interaction, several terms, quadratic effects, endogenous and
observed moderators, MLR, listwise deletion and FIML. Coefficients, standard
errors, fit, standardized values, simple slopes and Johnson-Neyman limits agree
within 1e-4 (1e-3 in one constrained model, where the optimizers stop at
slightly different points). modsem is installed only for the tests: listing it
in DESCRIPTION would bundle it into the module.

SAM is compared with direct calls to `lavaan::sam()` in `test-sam.R`.

## Two deliberate differences

`modsem_differences.R` simulates data with a known effect (24 samples of 1000
cases) and writes `modsem_differences_results.csv`.

| Case | True | MODsemLab: mean, coverage, χ² | modsem: mean, coverage, χ² |
| --- | --- | --- | --- |
| Constrained, quadratic effect (55 df) | .20 | .199, 96%, 60 | .180, 71%, 225 |
| Residual centering with FIML | .25 | .249, 96%, 58 | .020, 0%, 816 |

1. **Constrained method, squared indicator.** The residual variance of x² is
   4λ²φθ + 2θ². modsem uses the expression for the product of two different
   indicators, which is smaller.
2. **Residual centering with missing values.** MODsemLab residualizes every
   product that can be computed. modsem leaves the products of incomplete cases
   without residualizing, which mixes two scales in the same variable.

With 24 samples, the coverage figures are approximate (±8 points near 95%).
