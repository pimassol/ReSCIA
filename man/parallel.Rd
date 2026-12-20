\name{scia_derive_parallel}
\alias{scia_derive_parallel}
\alias{scia_localize_parallel}
\alias{scia_run_parallel}
\title{Bounded Parallel Derivation and Error Localisation}
\description{Derive implicit categorical edits using PSOCK processes and the
\pkg{doParallel} backend, then localise records in parallel.}
\usage{
scia_derive_parallel(model, workers = 2L, time_limit = 600,
  max_edits = 50000L, max_created = 50000L, checkpoint = NULL,
  max_new_per_worker = 1000L, verbose = TRUE, cluster = NULL)
scia_localize_parallel(model, data, workers = 2L, chunk_size = 250L,
  method = "auto", weights = NULL, time_limit = 30, max_nodes = Inf,
  seed = 1L, cluster = NULL)
scia_run_parallel(model, data = NULL, workers = 2L,
  derivation_time_limit = 600, max_edits = 50000L,
  max_created = 50000L, checkpoint = NULL,
  on_incomplete = c("stop", "direct", "hierarchical"), chunk_size = 250L,
  method = "auto", verbose = TRUE, hierarchy_control = list(), ...)
}
\arguments{
\item{model}{An ReSCIA model, or a project for the pipeline.}
\item{data}{Records using the model schema.}
\item{workers}{Positive number of PSOCK processes.}
\item{time_limit}{Derivation elapsed-time allowance in seconds; for localisation,
the allowance per record. These are cooperative limits. Cluster startup,
serialization, checkpoint writes and finite native operations can overrun them.}
\item{max_edits}{Maximum active edits. Inputs exceeding it are preserved and
reported incomplete, rather than truncated.}
\item{max_created}{Conservative global allowance including the initial active
rules and every worker/master rule insertion, even duplicates and rules later
subsumed. This also bounds candidate growth. It is not a byte or RAM limit.}
\item{checkpoint}{Optional path for an RDS state, saved after every merged batch
and at normal completion or a detected limit. The preceding state is retained
with suffix \code{.previous}. Resume by passing the saved model to a new call;
derivation sweeps restart from its sound partial rules.}
\item{max_new_per_worker}{Maximum insertions per worker slice. Reaching this
slice allowance does not imply completion; further global sweeps are required.}
\item{verbose}{Print progress.}
\item{cluster}{Optional existing PSOCK cluster, whose workers must load this
ReSCIA version. The caller owns its lifecycle. The cluster is registered with
\pkg{doParallel}. Internally created clusters are stopped on exit and the foreach
backend is reset to sequential.}
\item{chunk_size}{Records per parallel localisation task.}
\item{method}{Localisation backend; \code{native} avoids optional MILP packages.}
\item{weights}{Positive change costs used within the fixity priority threshold.}
\item{max_nodes}{Per-record native search limit.}
\item{seed}{Imputation seed; native localisation is deterministic.}
\item{derivation_time_limit}{Elapsed-time allowance for global derivation.}
\item{on_incomplete}{\code{stop} returns a saved incomplete state without starting
correction. \code{direct} explicitly allows exact direct localisation with the
equivalent partial set; its derivation status remains incomplete.
\code{hierarchical} automatically partitions the original edits, derives each
local complete set and proposes a sequential hierarchical correction.}
\item{hierarchy_control}{Named list of controls documented in
\code{scia_partition_hierarchy}: \code{target_size}, \code{max_bag_size},
\code{max_separator}, \code{prefer_single}, \code{single_only} and \code{order};
also \code{derivation_time_limit}, \code{max_edits}, \code{max_created} per local
model, \code{max_refinements}, \code{certify_global} and \code{derivation_mode}.
Conditional controls are documented in \code{scia_run_hierarchical}.}
\item{...}{Arguments to \code{scia_impute}, including donor caps, marginal
weights and the per-record localisation time limit.}
}
\details{
All workers receive global rule snapshots. They eliminate assigned variables;
their results are merged and reduced globally. These are computational tasks,
not questionnaire partitions. Complete is set only after every task completes
and a full global sweep leaves the canonical rule set unchanged. A restricted
worker closure is never treated as a complete global set.

Every accepted derivation remains equivalent to the original edits, including
on resource-limited exits. The pipeline also checks the corrected data against
the original input model. Its localiser is the existing exact direct solver,
now applied to the derived set; this is not a new set-covering implementation.

Imputation runs sequentially with one global donor pool and donation counters,
preserving strata, matching, caps and seeded order. Fixity and donor strata
are specified in \code{scia_schema} or the legacy VARFIX file. They are distinct
from computational grouping of variables or records.

A complete edit set and a proven minimum-change correction are reported
separately. Direct optimisation can prove an optimum without a materialised
complete set. Conversely, completing derivation does not establish a record's
optimum if its localisation search stops early.
}
\value{A model for derivation, a localisation for localisation, and an imputation
result for the pipeline. With incomplete derivation and \code{on_incomplete =
"stop"}, the pipeline returns a \code{scia_derivation_incomplete} object containing
the model, reason and checkpoint path; no corrected data are produced.}
