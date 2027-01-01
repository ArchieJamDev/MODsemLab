# Architecture

One analysis, `latentmod`, that runs in this order:

| Step | File |
| --- | --- |
| Panel: constructs, rows, quadratic effects | `jamovi/latentmod.u.yaml`, `jamovi/js/latentmod.events.js` |
| Options to model, validation, data | `R/model.R` |
| Product indicators, lavaan syntax, estimation, slopes, Johnson-Neyman | `R/engine.R` |
| Test of each term, regions, curves, bootstrap, R code | `R/evidence.R` |
| Filling tables, notices and report | `R/latentmod.b.R` |
| Plots | `R/plots.R` |
| Path diagram | `R/diagram.R`, `R/diagram-layout.R` (layout from PLSsemLab) |
| Every report string | `R/texts.R`, translated in `jamovi/i18n/es.po` |
| Helpers shared with the suite | `R/shared-helpers.R` |

## Decisions

- **Own engine on lavaan, not modsem.** The module weighs about 0.3 MB instead
  of about 18 MB, contains no compiled code and works with the lavaan of each
  jamovi. modsem is the reference in the tests.
- **Internal names.** Constructs and variables become `C1`, `v1`, `F1`..., so
  any name the user writes is safe. Results always show the user's names.
- **One term, two roles.** In X × M, X is the predictor and M the moderator.
  The product is symmetric, so *Exchange predictor and moderator* only changes
  how it is probed.
- **SAM** (`lavaan::sam()`, local) has no product indicators, chi-square
  difference or FIML: the test of a term is a Wald test, the fit shown is the one
  of the measurement model, and incomplete cases are excluded. It needs three
  indicators per construct.
- **Two categories of problem.** An invalid model stops with a message that
  names the construct (`jmvcore::reject()`). Anything else keeps the results and
  adds a notice, or "not computable" in the affected row.
- **Long results are cached** in the state of their table (bootstrap in the path
  table, the comparison in its own), cleared by `clearWith`.
- **A new method** is a value of `.MO_METHODS` in `R/engine.R`, an option in
  `latentmod.a.yaml` and a label in `R/texts.R`; tables and plots follow.
