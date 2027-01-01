# Developer guide

**Build.** `jmvtools::install()` or `jmvtools::create()`. The compiler writes
`R/latentmod.h.R` and `R/00jmv.R`; commit them after changing a `.yaml`. If the
compiled module lacks the menu icon, run `Rscript tools/add_menu_icons.R`.

**Test.**

```sh
node tests/js/latentmod.events.test.js   # the panel
R CMD INSTALL . && Rscript .github/scripts/run-tests.R
Rscript validation/modsem_differences.R  # needs modsem
```

Without modsem installed, `test-modsem.R` is skipped.

**Translate.** After changing a text, update `jamovi/i18n/es.po` with
`jmvtools::i18nUpdate("es")` and fill the new entries. `test-packaging.R` fails
if an entry is empty or its placeholders change order.

**Try the panel without a desktop jamovi.** `tests/ui/probe.py` builds a model in
the jamovi docker image with a headless browser and saves screenshots;
`tests/ui/probe_labels.py` opens every box and reports the texts that do not fit.
