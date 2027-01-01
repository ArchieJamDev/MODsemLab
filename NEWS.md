# MODsemLab 1.0.0

First public version of the module, prepared for the jamovi Library.

- Latent Moderation analysis: interactions and quadratic effects with four
  product-indicator methods (double centering, residual centering,
  unconstrained, constrained) and SAM, all estimated with lavaan, and their
  comparison.
- Path diagram with the moderations and quadratic effects: three layouts, sizes,
  coefficients, and colors by significance from jamovi's palette.
- Chi-square difference test, ΔR² and f² of each term; simple slopes;
  Johnson-Neyman regions with the percentage of cases.
- MLR and ML, listwise deletion and FIML, bootstrap intervals.
- Key findings, guides, methods paragraph and equivalent R code, in English
  and Spanish.
- Simulated example data with a known population model.

## Since 0.9.1

- A size of the path diagram out of range gets a notice and the nearest possible
  value, instead of an error in place of the whole report.
- The equivalent R code breaks its long lines, so the PDF of jamovi does not cut
  them.
- jamovi is told that the analysis does not use case weights.
