\name{scia_prepare_partitions}
\alias{scia_prepare_partitions}
\title{Adaptive Classical Partitions with Exact Backward Support}
\description{Propose questionnaire subsections, complete their relevant
Fellegi-Holt closures and propagate exact separator restrictions backwards before
any data editing. Structural scores rank proposals but cannot prove that a
tractable partition exists.}
\usage{
scia_prepare_partitions(model, control = list(), workers = 1L,
  derivation = c("optimized", "reference"),
  degenerate = c("stop", "domain"), checkpoint = NULL, verbose = TRUE)
}
\arguments{
\item{model}{An unconditional compiled SCIA model or project.}
\item{control}{A named list described below.}
\item{workers}{Workers for substantial extended local derivations. Small pilots
run in one process. Backward messages themselves have sequential dependencies.}
\item{derivation}{Optimised or independent reference full FH derivation.}
\item{degenerate}{Stop on unary edits, or explicitly retain domain restrictions.
Universal contradictions always stop preparation.}
\item{checkpoint}{Optional preparation checkpoint path.}
\item{verbose}{Print progress and actual reasons for rejection.}
}
\details{
Controls include \code{target_size=30L} (maximum owned fields, not section count),
\code{max_bag_size=75L}, \code{max_separator=Inf}, \code{prefer_single=TRUE},
\code{single_only=FALSE}, \code{order=NULL}, \code{allow_reorder=TRUE},
\code{adaptive=TRUE}, \code{max_candidates=24L}, \code{risk_slack=1},
\code{max_bag_log2=Inf}, and \code{max_separator_log2=Inf}.
Effective domain classes are the distinct membership signatures across original
edits; nonconsecutive codes can have the same logical signature. The heuristic
score uses the full bag, outgoing separator and original local edit count.
A first dynamic-programming pass minimises the maximum score. A second pass
minimises section count within \code{risk_slack} of that maximum. This score
is not an FH runtime or memory bound. Pilots, not scores, accept proposals.

Time controls are finite positive SECONDS: \code{probe_time_limit=5},
\code{derivation_time_limit=120} per identical local template in the current call, and
\code{planning_time_limit=900} for the whole preparation call. Limits are
cooperative and can be exceeded by input setup or indivisible operations.
\code{max_edits=100000L} and \code{max_created=200000L} are separate budgets.
\code{extension_quantum=20} bounds each extended visit cooperatively.
\code{derivation_workers=1L} selects the native local derivator, independently
of the workers for record covering. Lifetime time and cumulative created edits
remain recorded; local time allowance renews on a new preparation call.
Partial pilot closures resume their saved edit set and unfinished generator agenda.
Complete identical cached closures do not require renewed derivation.
\code{cache_dir=NULL} selects a directory beside the checkpoint, or temporary
storage without a checkpoint. \code{resume_from=NULL} optionally imports an
earlier classical partition checkpoint after metadata and fixity validation.
An adjacent partition checkpoint can be found from a global checkpoint path.
\code{certify_global=FALSE} is used by the editing workflow for a separate audit.

\code{closure_scope="full"} derives on every bag variable. The exact
alternative \code{"mutable"} saturates every mutable variable and retains
all fixed-parameter conditions symbolically, independently of observed data.
For every assignment of those parameters, its admissible covers and exact
weighted minimum coincide with full closure. Such models retain
\code{complete=FALSE}; \code{mutable_derivation_complete},
\code{derivation_variables} and \code{fixed_parameters} certify the narrower
scope explicitly. Changing the set of mutable variables invalidates that
certificate. Greedy coverage counts may differ between equivalent matrices.
\code{initial_plan="hierarchy"} adds a hierarchical starting proposal;
\code{"scored"} is the default. Neither bypasses verification.
\code{metadata_time_limit=30} bounds a metadata-only feasibility audit of
nonempty root parameter restrictions; impossible metadata stops editing and
an unknown audit prevents acceptance.


The original simplified edits are assigned exactly once in full. Overlaps obey
the running-intersection property. All absolute-fixity and stratum fields are
retained at every stage, including when their nominal position is later.
Starting from the last block, each block receives the exact separator edits
from the remaining suffix, computes a selected full or mutable-complete FH closure, then
projects that closure onto its incoming separator by retaining only edits
whose scopes lie inside that separator. This is symbolic and independent of
any observed record or imputed values. A proposal is accepted only if all
these closures and projections complete. Failed proposals are split, shifted
or merged; optional alternative orders use weighted min-fill, central-variable-first or reverse order.

Under in-domain immutable values, a prefix satisfying its augmented block has
a logical suffix completion with those immutable values. This does not
guarantee donor availability, positive user-specified marginal support, or a
global minimum of total changes. It also does not guarantee that any proposal
will fit finite resources. A failure returns a checkpoint without edited data.
}
\value{An object of class \code{scia_partition_preparation}, containing status,
reason, plan, complete or partial local models, separator messages, per-block
derivation reports, proposal attempts and an audit. It never edits records.}
\examples{
e <- scia_example()
p <- scia_prepare_partitions(e$model,
  control = list(target_size=2L, allow_reorder=FALSE),
  degenerate="domain", verbose=FALSE)
stopifnot(p$status == "ready", p$separator_guards_complete)
}
