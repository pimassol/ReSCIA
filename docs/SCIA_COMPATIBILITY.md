# SCIA evolution: correspondence and explicit changes

This document describes the methods inherited from RSCIA 0.7.0. ReSCIA 0.7.1
introduces the new package name and repository. The 16-partition FL525 result
below is historical; the later 9-partition Windows run and naming-migration
checks are documented separately in VALIDATION.md.

| Original stage | Implementation in 0.7.0 | Verification and scope |
| --- | --- | --- |
| CONTREG / GENREG | Legacy import, normal-form incompatibilities, domain classes and minset | Input counts and truth tables; internal matrix byte identity is not claimed |
| DERIVAZ | Full FH domain elimination, or exact mutable-variable saturation with symbolic fixed parameters; optimised and reference enumeration | Exhaustive completion/covering oracle and truth-table equivalence; not a literal port of every original pruning routine |
| GENCKF | Domain and explicit-edit checking | FL525: 30000 records, 16226 valid, 13774 invalid |
| INSMIN / RANDU | Original maximum-coverage greedy choice, ties, selection order and every intermediate fixity level | 400 synthetic matrices compared with the compiled original Fortran through the public R API |
| Evolved localisation | Exact weighted set covering of edits complete for every mutable field | Independent exhaustive subset oracle; no direct categorical completion in the correction path |
| RISTRET | Class matching on unchanged fields, circular donor scan | Targeted imputation tests |
| ALLARG | Original CNE compatibility region, circular donor scan | Targeted imputation tests; donor counter typo fixed |
| IMPSEQ | Admissible classes from complete edits, unique values, preferred match with fallback, class-frequency forcing | Targeted support, marginal, missing donor and final-admissibility tests |
| GENIMP recovery | Five greedy attempts, then progressive mutable prefixes | Targeted recovery test; immutable fields remain protected |
| Optional subsections | Verified full or mutable-complete FH derivation and exact symbolic backward support BEFORE all correction stages | Incomplete models stop without changing data; local certificates remain separate from global ones |

## Explicit differences retained as evolution

- Exact covering is the default improved localisation. Original greedy is a parameter.
- Optimised derivation uses dynamic storage, minimal domain covers and scope-indexed
  subsumption. The reference enumerator is deliberately independent and slow.
- The supplied GENIMP source reads SWMIN and then resets it to blank. The new
  `legacy_greedy` path therefore reproduces its default INSMIN selection rather
  than claiming that the source always executes INSNEW.
- Donation counters use correct increments and a strict cap. The supplied
  ALLARG assignment to the next donor counter and the GT limit off-by-one
  are not copied as intentional behaviour.
- A negative RANDU result from the supplied integer constant is reported,
  rather than used as an invalid array index.
- Out-of-domain immutable values, resource limits and unavailable imputation
  support have explicit outcomes. They are not conflated with an inconsistent
  global edit system.

## What has not been certified

There is no blanket identity certificate for the full historical Windows
executables, their generated-matrix ordering or every random imputation.
The original include files and full executable toolchain were not supplied
in this workspace. The original INSMIN/RANDU routines were tested separately
with a test COMMON and driver. No private original sources are redistributed.

The saved FL525 case was corrected through 16 symbolic FH sections: all
30000 records satisfy the original edits, with 72307 changed cells in the
measured run. Full global edit closure and global minimum change cost are
not claimed. Scope mutable computes the same exact local covering problem
under fixed separators; it is not a full closure over those fixed fields.

## Adaptive coordination and symbolic FH in 0.7.0

Adaptive boundaries, structural order proposals and exact backward separator
messages are an explicit evolution of subsection coordination. They are not
claimed as a literal translation of an original Fortran planner. Local
correction uses a full or explicitly mutable-complete symbolic FH closure,
covering and SCIA imputation. Messages retain all absolutely fixed and stratum fields.
The preparation never reads corrected record values.

Backward support guarantees logical extendibility of accepted prefixes under
in-domain immutable values; it does not prove a global minimum change cost or
donor availability. An incomplete local closure blocks all editing.
Exhaustive truth-table tests verify the support projection against the original
suffix constraints, independently of the FH derivator implementation.

The symbolic optimisation changes which fixed-variable eliminations are
materialised, not the admissible covers under those fixed values. Exhaustive
binary and ternary tests compare every mutable-field mask and parameter state
against full closure and an independent completion oracle. Nonzero greedy
results are never promoted to globally optimal results, and matrix-dependent
legacy trajectories are not asserted identical between the two scopes.
