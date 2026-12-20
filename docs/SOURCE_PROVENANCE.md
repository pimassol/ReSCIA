# Source provenance

Version 0.7.3 adds English editions alongside the four Italian vignettes
and updates the bilingual documentation and publication entry point.
The statistical editing implementation remains unchanged.

Version 0.7.2 adds explanatory vignettes, rendered guides and publication
helpers. It retains the R and C++ editing implementation of the initial
ReSCIA 0.7.1 naming migration described below.

ReSCIA 0.7.1 was prepared from the user-supplied archive
`RSCIA_evolution_20261219_141409.zip`, containing RSCIA 0.7.0.

Archive SHA-256: `d4a8364c1f13cdcafaa6df348eda682f144491f52bd6db9297c827b3479c6cb0`.

All 23 implementation and regression files under `R/`, `src/` and
`tests/` match that source after substituting the package name `RSCIA` with
`ReSCIA`. Internal native routine names and public `scia_*` functions are
retained. The synthetic Fortran fixture is byte-identical to the source.

Fixture SHA-256: `ffe12d2c1c0349d22c3805c483d01f419ebc9ca87801198a9c69c06591412c1b`.

The repository selects package code, documentation, tests, synthetic examples
and synthetic validation fixtures. New repository material includes bilingual
README files, citation metadata, installation/verification/publication helpers,
a GitHub Actions workflow and validation/provenance notes. The original
GPL-3.0-or-later licence is retained.

Operational survey files, corrected datasets, local input-discovery reports,
large RDS results and cached derivations belong to the original working
project. The public case-study documentation reports aggregate results.

This source comparison establishes the scope of the naming migration;
functional validation is documented in VALIDATION.md.
