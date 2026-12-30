# ReSCIA

**An R-based evolution of SCIA for statistical data editing and imputation.**

Author and maintainer: **Pierpaolo Massoli**.

ReSCIA implements a classical Fellegi-Holt workflow: derive the relevant
complete edit set, localise fields to change, impute admissible values and
verify the corrected records. R provides the interface and C++17 implements
the computational engine.

The name combines *R evolved* with **SCIA**, the Italian *Sistema per il
Controllo e l'Imputazione Automatici*. This project develops the methods and
workflow of the original Istat system. See the [compatibility notes](docs/SCIA_COMPATIBILITY.md).

[Documentazione in italiano](README_IT.md)

## Explanatory vignettes

Four tutorials are available in **English and Italian**. They connect the
2004 CONCORD-SCIA manual to the implemented ReSCIA workflow, with executable
examples and explicit interpretation of local and global certificates.

| Topic | English | Italiano |
| --- | --- | --- |
| Methods and new features | [EN01](vignettes/b01-from-scia-to-rescia.Rmd) | [IT01](vignettes/a01-da-scia-a-rescia.Rmd) |
| Getting started and SCIA files | [EN02](vignettes/b02-getting-started-and-scia-files.Rmd) | [IT02](vignettes/a02-primi-passi-e-file-scia.Rmd) |
| Fixity, costs and imputation | [EN03](vignettes/b03-fixity-costs-and-imputation.Rmd) | [IT03](vignettes/a03-fissita-costi-e-imputazione.Rmd) |
| Partitions and certificates | [EN04](vignettes/b04-partitions-and-certificates.Rmd) | [IT04](vignettes/a04-partizioni-e-certificati.Rmd) |

R Markdown sources are in `vignettes/`; pre-rendered guides are in `inst/doc/`.
The combined [English user guide](docs/ReSCIA_User_Guide_EN.html) and
[Italian guide](docs/Guida_ReSCIA.html) can also be opened locally.

```r
vignette(package = "ReSCIA")
browseVignettes("ReSCIA")
```

## Installation

Source installation requires R >= 4.1 and a C++17 compiler. On Windows, install
the [Rtools version matching R](https://cran.r-project.org/bin/windows/Rtools/).

```r
install.packages("remotes")
remotes::install_github("pimassol/ReSCIA")
library(ReSCIA)
```

For a downloaded source checkout, run `source("tools/INSTALL_RESCIA.R")` in its
root directory, then `source("tools/VERIFICA_RESCIA.R")` to run the regression suite.

## First example

```r
library(ReSCIA)
example <- scia_example()
result <- scia_run_classic(
  example$model, example$data,
  algorithm = "exact_cover", workers = 1L,
  degenerate = "domain", verbose = FALSE
)
scia_report(result)$summary
result$data
stopifnot(result$after$n_invalid == 0L)
```

`scia_run_classic()` attempts global derivation first. If it cannot complete
within the configured resources, its default policy prepares verified
partitions. All required local derivations and backward separator supports
must finish before correction starts. Use `start="partition"` to explicitly
select direct partition preparation.

## Capabilities

- Finite categorical domains, incompatibility rules and legacy SCIA files.
- Global implicit-edit generation with optimised and reference derivators.
- Exact weighted field covering, with original-style `legacy_greedy`
  INSMIN/RANDU selection available as an explicit option.
- Restricted, enlarged and sequential donor imputation, with class-frequency forcing.
- Fixity priorities, immutable variables, donor strata and donation limits.
- Parallel record processing, checkpoints and reusable derivation caches.
- Full local closure or mutable-field derivation retaining all fixed-parameter
  values symbolically.

## Legacy SCIA input

```r
project <- scia_read_project("path/to/scia-input")
result <- scia_run_classic(
  project, workers = 6L, derivation_time_limit = 600,
  partition_control = list(
    target_size = 10L, closure_scope = "mutable",
    derivation_time_limit = 600, planning_time_limit = 1800
  )
)
scia_write_project(project$model, "path/to/output",
                   data = project$data, result = result)
```

The directory contains `VARDOM.dat`, `REGOLE.dat` and `DATI.dat`, plus optional
list, fixity and parameter files. Time limits are in **seconds**.

## Interpreting certificates

`exact_cover` can certify the optimum of the relevant completed local problem.
For dependent partitions, local optima are conditional on preceding choices;
their sum does not automatically certify a global minimum change cost.
`closure_scope="mutable"` is complete for mutable fields under symbolic
fixed parameters. It is distinguished from full closure over every field.

Inspect final validity, unresolved records and the diagnostic certificate
fields. A separate global audit can be requested. Donor availability and
user-imposed support restrictions remain distinct from logical feasibility.

## FL525: frozen-input comparison, 30 December 2026

The Windows run of 30 December 2026 uses **ReSCIA 0.7.3**, the same six
ordered partitions as CONCORD/SCIA, 75 modeled fields and 657 explicit edits.
Its frozen input contains 30,000 records: 19,500 initially valid and 10,500
initially inconsistent. A separate, fully valid synthetic reference is retained
for validation and is not supplied as a correction target or donor pool.

Both methods correct all 10,500 inconsistent records, with no unresolved
records or regressions and no changes to initially valid records. ReSCIA changes
41,409 original response cells and CONCORD/SCIA 41,891, counted over all 71
responses. Auxiliary changes are reported separately. All six required FH
derivations complete; P02 uses the same five metadata-admitted fixed contexts
as the native SCIA run. Exact localization uses six workers; one ordered
imputation per block retains the unsplit local donor pool.

The [complete reproducible experiment](https://github.com/pimassol/ReSCIA/tree/main/experiments/FL525_20261230) contains both frozen datasets,
the native input, package source, scripts, complete Windows outputs, SCIA
baseline and an independent Python audit. Local certificates concern the
completed block under fixed incoming values; they do not certify a global
minimum across dependent blocks. Earlier RSCIA 0.7.0 runs remain documented
in `docs/VALIDATION.md` as historical experiments with different input.

## Validation and development

Eight regression scripts cover the public API, derivation, exact and greedy
covering, imputation, parallelism and partition support, including 400
synthetic fixtures obtained from the original INSMIN/RANDU routines.

```sh
R CMD build --no-build-vignettes .
R CMD check --no-manual ReSCIA_0.7.3.tar.gz
```

GitHub Actions is configured for checks on Linux, Windows and macOS.
See [validation and provenance](docs/VALIDATION.md) for historical RSCIA 0.7.0
case-study results and checks of the renamed package.

## Citation and licence

Use `citation("ReSCIA")` for the software citation. The package is distributed
under **GPL version 3 or later**; see [COPYING](COPYING).

Fellegi, I. P. and Holt, D. (1976). *A systematic approach to automatic edit
and imputation*. JASA, 71(353), 17-35.
<https://doi.org/10.1080/01621459.1976.10481472>.

Buglielli, M. T., Filippini, R. and Rosati, S. (2022). *The SCIA system
implementing the Fellegi and Holt methodology compared to the recent R
packages*. UNECE Expert Meeting on Statistical Data Editing, 3-6 October 2022.
