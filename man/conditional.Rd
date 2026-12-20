\name{scia_run_hierarchical}
\alias{scia_run_hierarchical}
\title{Start Hierarchical Correction Without Repeating Global Derivation}
\description{Continue from an incomplete global model or start from its original
metadata using complete conditional local edit sets.}
\usage{
scia_run_hierarchical(model, data = NULL, workers = 2L,
  hierarchy_control = list(), checkpoint = NULL,
  chunk_size = 250L, method = "auto", verbose = TRUE, ...)
}
\arguments{
\item{model}{An incomplete global model, a project, or a project directory.
A saved checkpoint supplies its model field. Its original metadata are recovered
from parallel_derivation when present.}
\item{data}{Records using the original global schema.}
\item{workers}{Number of PSOCK workers registered with doParallel.}
\item{hierarchy_control}{Named hierarchy controls. This entry defaults to
derivation_mode = "conditional" and target_size = 5. Other controls are
documented in the details below and in scia_partition_hierarchy.}
\item{checkpoint}{New global-state checkpoint path. The earlier saved state is
not searched again. A separate hierarchy checkpoint records progress.}
\item{chunk_size}{Records per parallel localisation task.}
\item{method}{Localisation backend; native is the compiled exact backend.}
\item{verbose}{Print progress.}
\item{...}{Arguments to scia_impute, including weights, seed, time_limit and
max_donations.}
}
\details{
This entry does not call global derivation. It retains an earlier global
derivation's incomplete flag, elapsed time and original metadata.

Conditional mode fixes every immutable local field to its observed or inherited
value before deriving local edits. In each original incompatibility, a false
fixed condition makes that incompatibility inactive for the current context;
true fixed conditions are removed. A remaining empty incompatibility proves
that the current fixed context cannot be repaired through owned variables.
Out-of-domain immutable values are handled explicitly.

The reduced edit set is logically equivalent to the original local constraints
for those fixed values. Contexts with identical residual rule sets share a
derivation. The native engine derives a complete set for each residual model;
an incomplete residual set is never used for correction. Localisation proofs
are lifted back to the original local schema and rule set. Every returned
witness is checked against the original local edits. Imputation then retains
the original donor pool, distances, strata, matching and composite-record
validation. No special filtering or projection of donors is introduced.

Already valid local records need no derivation or correction and have the
trivial zero-cost local optimum. Completeness is conditional on the fixed
context; it is not a complete unconditional local or global edit set. These
flags are reported separately. Conditional local optima remain distinct from
a globally minimum-change correction.

Additional controls are conditional_stage_time_limit (default 120 seconds),
conditional_model_time_limit (15 seconds), max_conditional_groups (2000),
conditional_cache_max_edits (50000), and conditional_on_limit. Per-model
max_edits, max_created and derivation_time_limit also apply. All time limits
are cooperative. Count limits are not byte-level RAM limits.

conditional_on_limit = "unresolved" leaves affected records unresolved,
rolls back earlier partial changes and continues other groups. The value
"stop" aborts before the current partition's imputation. Cached partial
conditional models are not accepted as complete. Every committed full-record
proposal is verified against the original global edits, including the original
explicit set when available. Donor-use counters and record positions survive
empty donation/forcing events and rollback.
}
\value{A scia_hierarchical_result, or a scia_hierarchy_incomplete object if
the requested partition plan is unavailable. The result separately reports
global closure, unconditional local closure, conditional closure and local or
global cost certificates.}
\seealso{\code{scia_run_parallel}, \code{scia_partition_hierarchy}}
