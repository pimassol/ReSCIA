# Validation and provenance

## Current frozen-input Windows comparison: 30 December 2026

ReSCIA 0.7.3 and the archived CONCORD/SCIA output use the same frozen 30,000
records, 71 responses, 657 edits and six ordered partitions. The valid reference
contains no inconsistent record. The altered input has 19,500 valid and 10,500
invalid records. Both methods restore all 10,500, with no regressions or changes
to initially valid records. Response changes are 41,409 (ReSCIA) and 41,891
(SCIA); auxiliaries are counted separately.

The [complete experiment](../experiments/FL525_20261230) retains both inputs,
native metadata, the exact source package, outputs, per-stage certificates,
Windows timings and a standard-library Python audit of both complete exports.
The manuscript and teaching examples are in [paper](../paper). The historical
runs below retain their original provenance and use different input.

## Source and naming migration

ReSCIA 0.7.1 is based on the RSCIA 0.7.0 package in
`RSCIA_evolution_20261219_141409.zip`, supplied by Pierpaolo Massoli.
The migration changes package and DLL names, worker namespace references,
export branding and documentation. The public `scia_*` functions and the
editing/derivation algorithms are inherited from that source.

The repository includes eight existing regression scripts and a fixture of
400 synthetic covering problems with outputs from the original Fortran
INSMIN/RANDU routines. It includes no original Fortran source.

## Verified historical Windows run: RSCIA 0.7.0

Run `CLASSIC_20261219_083923991_25944`, 19 December 2026:
Windows 11, R 4.4.3, RSCIA 0.7.0.

| Measure | Result |
| --- | ---: |
| Records | 30,000 |
| Variables | 75 |
| Original explicit edits | 657 |
| Valid before | 16,226 |
| Invalid before | 13,774 |
| Valid after | 30,000 |
| Unresolved | 0 |
| Changed cells | 70,541 |
| Partitions | 9 |
| Maximum owned variables per partition | 10 |
| Maximum variables including separators | 34 |
| Runner time, excluding final export | 416 seconds |

An independent Python check of the fixed-width input and corrected output
reconstructed domains and all 657 original explicit edits, including SCIA
lists. It confirmed zero final domain violations or failed edits, unchanged
initially valid records, unchanged identifiers and complete agreement with
the per-record change counts. Archived input hashes matched the input-copy
register; this comparison does not inspect the current Windows filesystem.

Local mutable-field FH derivations and backward supports completed before
correction. The 13,774 corrected records have conditional local certificates,
without a global minimum-change certificate. The 16,226 already valid records
are globally optimal at zero cost.

These are results of the source RSCIA 0.7.0 execution. They are kept distinct
from checks of the renamed package. An earlier Linux run used 16 partitions
and changed 72,307 cells; it is a separate configuration.

## ReSCIA 0.7.3: bilingual documentation

19 December 2026: the source package passed `R CMD build --no-build-vignettes`
and `R CMD check --no-manual` on Debian 13, R 4.5.0 and g++ 14.2.0.
Final status: **OK**, zero errors, zero warnings and zero notes. The eight
regression scripts passed with 14,949 checks/cases. All eight vignette
outputs were rebuilt successfully: four English and four Italian guides.
The installed package lists all eight through `vignette(package="ReSCIA")`.

English examples translate object names and output labels while retaining
the same methodological claims and checks. Italian source text is preserved;
its language metadata is now explicit. The combined English and Italian
guides are self-contained HTML files. No editing or derivation algorithm
was changed. FL525 results remain the historical RSCIA 0.7.0 run.

The versioned PowerShell entry point was parsed and exercised with a mock
GitHub CLI and real Git against a local bare remote. Six scenarios passed,
including archive extraction with spaces, reruns, wrong accounts/remotes
and a failed push retaining private visibility. No live GitHub repository
was created by these checks.

## ReSCIA 0.7.2: documentation and publication update

19 December 2026: `R CMD build --no-build-vignettes` and
`R CMD check --no-manual` passed on Debian 13, R 4.5.0 and g++ 14.2.0.
Final status: **OK**, zero errors, zero warnings and zero notes.
The eight regression scripts passed with the same 14,949 checks/cases listed
below. All four new vignette outputs were rebuilt successfully by the checker.
The installed package lists all four guides through `vignette(package="ReSCIA")`.

Every executed R Markdown example completed, including explicit assertions
on routing correction, fixed fields, exact versus greedy costs, donor strata
and partition certificate interpretation. The aggregate FL525 results remain
historical RSCIA 0.7.0 results; that dataset was not rerun for this update.

## Initial ReSCIA 0.7.1 package checks

19 December 2026: Debian GNU/Linux 13, R 4.5.0, g++ 14.2.0, C++17.
`R CMD build` succeeded and `R CMD check --no-manual` finished with
**Status: OK**, zero errors, zero warnings and zero notes.

| Existing regression group | Checks/cases passed |
| --- | ---: |
| Adaptive FH and support | 1,564 |
| Classical FH | 2,918 |
| Conditional compatibility | 891 |
| Original Fortran fixtures | 400 |
| Hierarchy | 120 |
| Parallel processing | 237 |
| General release regression | 564 |
| Symbolic FH equivalence | 8,255 |
| Total | 14,949 |

The installed package version, software citation, native-library registration,
new classical example and R helper syntax were also checked. The example
corrected all three inconsistent records in an eight-record synthetic dataset.

Optional suggested packages `highs`, `lpSolve` and `Matrix` were unavailable
in this check environment; the checker records this as informational.
Backend-specific optional branches were not exercised. The native classical
workflow and the eight existing regression scripts passed.

These are Linux checks of ReSCIA 0.7.1. GitHub Actions is configured to repeat
package checks on Linux, Windows and macOS, with an additional R 4.4 job on
Linux. Remote CI results will be available after publication.

## Scope

Full closure, mutable-field completeness and final validity are different
properties. Conditional local optimality does not imply global optimality
for dependent partitions. The fixture establishes routine-level agreement
under the same coverage matrices; it is not a blanket certificate for every
historical SCIA executable or random imputation trajectory.
