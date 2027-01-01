# Code style

The conventions of the suite (PLSsemLab, MokkenLab):

- Every file starts with the license header and a description in English and
  Spanish. Comments explain why, English first and `# ES:` below.
- 4 spaces, lines of up to about 120 characters, `#` rules between sections.
- Internal functions start with `.mo_`, constants with `.MO_`.
- No user-facing string outside `R/texts.R` and the YAML files. Never use
  `paste()` or `sprintf()` inside `.()`; fill placeholders after translating.
- Report text is plain language: what happened, what it means, what to do.
- No `min`/`max` in `.a.yaml`; the module explains values out of range.
- Rows are created in `.init()`; `.run()` only fills them.
- Packages that only the tests need never go in DESCRIPTION, not even in
  Suggests: the compiler would bundle them.
