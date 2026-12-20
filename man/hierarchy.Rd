\name{scia_partition_hierarchy}
\alias{scia_partition_hierarchy}
\title{Automatic Ordered Partitions for Hierarchical Editing}
\description{Construct an ordered decomposition of all original categorical
edits, preferring disjoint variable cores joined by a single variable.}
\usage{
scia_partition_hierarchy(model, target_size = 20L,
  max_bag_size = 40L, max_separator = Inf,
  prefer_single = TRUE, single_only = FALSE, order = NULL)
}
\arguments{
\item{model}{An ReSCIA model. Use the original model rather than a partial global
closure to avoid unnecessarily increasing the separator scopes.}
\item{target_size}{Maximum owned variables per partition.}
\item{max_bag_size}{Maximum local variables, including incoming separators,
stratum keys and matching context fields.}
\item{max_separator}{Maximum structural separator size; zero requires disjoint
logical groups. Context fields are reported separately.}
\item{prefer_single}{First seek a valid single-separator chain within all size
limits; if impossible, allow multiple separators within max_separator.}
\item{single_only}{Refuse multiple structural separator variables.}
\item{order}{Variable names in the desired hierarchical order; defaults to
the schema order. It must contain every variable exactly once.}
}
\details{
Each variable is owned by exactly one partition. A variable connected to a
future partition is carried in every intervening logical bag. Each original
edit is assigned exactly once to a bag that contains its entire scope. The
planner verifies full rule coverage and connected occurrences of every
logical variable. Stratum keys and required matching fields are also included
as read-only context; they can create additional overlap beyond the structural
start/end separators, which is reported separately.

With a single structural separator, the end of one partition is the start of
the next. Nonadjacent logical bags of a single-separator chain are disjoint.
A strict request that cannot preserve all edits returns an unavailable plan.
It never removes cross-partition edits to manufacture a chain.

In unconditional derivation mode the hierarchical fallback first derives a complete
set for every local model. Derivations run in parallel across partitions,
with separate per-partition time and edit budgets and without nested clusters.
If a local derivation remains incomplete, the planner can refine the groups
up to max_refinements times. If this fails, no correction starts.

Correction proceeds sequentially through partitions, with parallel record
localisation inside each partition. Incoming separator values are fixed to
the previously accepted values. One global donor reservoir, strata and
donation counters are used across all partitions. Failed records are restored
to their complete original values and their earlier donations are released.
Failure of a hierarchical path is not a proof of global infeasibility.
Every accepted full-record proposal is checked against every original edit.

Local minima do not imply a global minimum, even with one separator. By
default corrected hierarchical records are feasible proposals with no global
optimality certificate. The optional hierarchy control certify_global runs an
independent exact direct global localisation afterwards. A proposal receives
a global certificate only when its actual cost matches a proved global
optimum and its changes respect the proved global fixity threshold. This
audit does not replace the hierarchical proposal with the global solution.
It can consume additional time and leaves uncertified results when its own
search limit is reached.

Conditional mode fixes inherited values first and derives complete residual
models; see \code{scia_run_hierarchical}. Its conditional completion flags
never imply unconditional local closure.

The global closure remains marked incomplete even when every partition closure
is complete. The original global checkpoint is kept separately from a
hierarchy checkpoint, which stores the plan, local models and proposal state
for review. Passing the global checkpoint to a new run restarts the hierarchy;
the hierarchy checkpoint is not a mid-stage resume API.
}
\value{A scia_partition_hierarchy object with status, a table, disjoint owned
sets, bags, incoming and outgoing separators, context fields, rule assignments
and coverage counters. An unavailable plan contains a reason and controls.
The fallback returns a scia_hierarchical_result, or a
scia_hierarchy_incomplete object inheriting scia_derivation_incomplete when
planning or local derivation cannot finish.}
\seealso{\code{scia_run_parallel}, \code{scia_schema}, \code{scia_impute}}
