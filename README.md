<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/logo/modsemlab-logo-dark.svg">
    <img src="docs/logo/modsemlab-logo.svg" alt="MODsemLab" width="560">
  </picture>
</p>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/badge/License-GPLv3-blue.svg" alt="License: GPL v3"></a>
  <img src="https://img.shields.io/badge/jamovi-%E2%89%A5%2028.14-4A86E0" alt="jamovi ≥ 28.14">
  <a href="https://github.com/ArchieJamDev/MODsemLab/actions/workflows/jamovi-check.yml"><img src="https://github.com/ArchieJamDev/MODsemLab/actions/workflows/jamovi-check.yml/badge.svg" alt="CI"></a>
</p>

> **A jamovi module for latent moderation: does the effect of one construct on
> another depend on a third, and does the answer depend on the method?**

MODsemLab estimates interactions and quadratic effects between latent variables
in covariance-based structural equation models, without writing syntax.

## What it does

- **Models from boxes.** Name the constructs, drag their indicators, drag the
  predictors of each outcome. Two predictors moved together make an interaction.
- **Five methods,** compared in one run: four with product indicators (double
  centering, the default; residual centering, unconstrained, constrained) and
  the structural-after-measurement approach (SAM), which does not need them.
- **Quadratic effects,** several interactions, endogenous and observed moderators.
- **A path diagram** in SEM notation, with each moderation drawn as an arrow to
  the path it moderates.
- **A test of each interaction:** chi-square difference, ΔR² and f².
- **Probing:** simple slopes with intervals, and Johnson-Neyman regions with
  the percentage of cases inside them and the distribution of the moderator.
- **Robust estimation:** MLR, FIML for missing values, bootstrap that rebuilds
  the product indicators in every resample.
- **Explanations:** key findings in plain language, a guide to each result, a
  methods paragraph and R code that reproduces the model with lavaan alone.
- English and Spanish, following jamovi's language.

## Not available yet

Ordinal indicators (WLSMV), multigroup models, moderated mediation indices,
three-way interactions and distribution-analytic methods (LMS, QML).

## Installation

Needs jamovi 28.14 or newer.

**From a release file:** download the `.jmo` from the
[latest release](https://github.com/ArchieJamDev/MODsemLab/releases/latest) and,
in jamovi, open **⋮ › Modules › Install from file**. A `.jmo` only loads in the
jamovi (R version) it was built for.

**From source,** with jamovi installed, in R and from the folder of the
repository:

```r
install.packages("jmvtools", repos = c("https://repo.jamovi.org", "https://cloud.r-project.org"))
jmvtools::install()
```

Restart jamovi after updating: until then it keeps running the version it had
already loaded.

The module only uses packages that jamovi already includes, so the `.jmo` is
small and the same source works on Windows, macOS and Linux.

## Example data

☰ › Open › Data Library › MODsemLab › *Job demands, simulated (n=500)*. To see a
moderation: name three constructs, Demands (`dem1`-`dem3`), Support
(`sup1`-`sup3`) and Exhaustion (`exh1`-`exh3`); in the row of Exhaustion, drag
Demands and Support, and then both together. Support weakens the effect of
Demands. The population model is known, so the results can be checked against it
([data/README.md](data/README.md)).

## Validation

The estimates, standard errors, fit, simple slopes and Johnson-Neyman limits
agree with the [modsem](https://modsem.org) package wherever both apply. There
are two deliberate differences, with a simulation that supports them:
[validation/README.md](validation/README.md).

## Resumen en español

MODsemLab estima interacciones y efectos cuadráticos entre variables latentes
en modelos de ecuaciones estructurales basados en covarianzas, sin escribir
sintaxis. Compara cinco métodos en una sola ejecución (cuatro de indicadores
producto y SAM) y explora cada interacción con pendientes simples y regiones de Johnson-Neyman.
Los resultados incluyen interpretación en lenguaje claro, un párrafo de métodos
y código R equivalente. Se instala desde la
[última versión](https://github.com/ArchieJamDev/MODsemLab/releases/latest): en jamovi,
**⋮ › Módulos › Instalar desde archivo**, y reinícialo si ya tenías una anterior.

## License and author

GNU General Public License v3 or later. Arquímedes De León Chacón Chacón,
Universidad Católica Andrés Bello (UCAB), Caracas, Venezuela. To cite the
module, see [CITATION.cff](CITATION.cff); for the methods, see
[docs/Bibliography.md](docs/Bibliography.md).
