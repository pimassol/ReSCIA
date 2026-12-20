\name{scia_run_classic}
\alias{scia_run_classic}
\alias{scia_derive_classic}
\alias{scia_localize_classic}
\alias{scia_impute_classic}
\title{Classical Fellegi-Holt Editing with SCIA Imputation}
\description{Derive an unconditional complete edit set before variable covering
and SCIA restricted, enlarged and sequential imputation.}
\usage{
scia_run_classic(model, data = NULL,
  algorithm = c("exact_cover", "legacy_greedy"),
  derivation = c("optimized", "reference"), workers = 6L,
  derivation_time_limit = 600, max_edits = 100000L,
  max_created = 200000L, on_incomplete = c("partition", "stop"),
  partition_control = list(), degenerate = c("stop", "domain"),
  checkpoint = NULL, verbose = TRUE, start = c("auto", "partition"), ...)
scia_derive_classic(model, method = c("optimized", "reference"),
  workers = 1L, time_limit = 600, max_edits = 100000L,
  max_created = 200000L, checkpoint = NULL,
  degenerate = c("stop", "domain"), verbose = TRUE)
scia_localize_classic(model, data,
  algorithm = c("exact_cover", "legacy_greedy"),
  weights = NULL, time_limit = 60, max_nodes = Inf,
  legacy_seed = 15478327L, workers = 1L, chunk_size = 100L,
  verbose = TRUE)
scia_impute_classic(model, data, localization = NULL, donors = NULL,
  algorithm = c("exact_cover", "legacy_greedy"), weights = NULL,
  workers = 1L, time_limit = 60, max_nodes = Inf,
  imputation = c("all", "enlarged", "sequential"),
  reservoir_size = 2000L, max_donations = Inf,
  marginal_weights = NULL, pesi_adjustments = NULL,
  donor_usage = NULL, legacy_seed = 15478327L, verbose = TRUE,
  legacy_rescue = TRUE, frequency_data = NULL)
}
\arguments{
\item{model}{A compiled SCIA model; the workflow also accepts a project or path.}
\item{data}{Original records in schema order.}
\item{algorithm}{Exact weighted set covering or the original INSMIN greedy rule.}
\item{derivation, method}{Optimised domain-cover enumeration or a slow reference
enumerator implementing the same complete FH domain elimination.}
\item{workers}{PSOCK workers. Legacy INSMIN uses sequential record order to
preserve its random stream. Derivation and exact covering can run in parallel.}
\item{derivation_time_limit, time_limit}{Cooperative elapsed derivation allowance,
or the per-record cover allowance.}
\item{max_edits, max_created}{Active and created edit budgets.}
\item{on_incomplete}{Stop, or attempt questionnaire subsections.}
\item{start}{Try global derivation first, or prepare supported partitions directly.}
\item{partition_control}{Planner limits, local derivation limits and optional
separate global audit. All unconditional local closures must complete first.}
\item{degenerate}{Stop on unary edits as in classic SCIA, or explicitly retain
them as domain restrictions. Universal contradictions always stop correction.}
\item{checkpoint}{Global checkpoint path; subsection checkpoints use a suffix.}
\item{verbose}{Print progress.}
\item{weights}{Positive change costs. Original INSMIN requires unit costs.}
\item{max_nodes}{Native cover search limit per fixity level.}
\item{legacy_seed}{Original INSMIN/RANDU starting state.}
\item{chunk_size}{Records per parallel exact-cover job.}
\item{localization}{An optional classical localisation for the same records,
schema, complete edits and weights.}
\item{donors}{Coherent original donor records, possibly a global donor pool.}
\item{imputation}{Restricted then enlarged then sequential, or a later start.}
\item{reservoir_size}{Donor reservoir size.}
\item{max_donations}{Strict donor-use cap; the legacy off-by-one is not reproduced.}
\item{marginal_weights, pesi_adjustments}{Optional marginal supports and legacy
PESI range multipliers.}
\item{donor_usage}{Shared existing donor-use counters.}
\item{legacy_rescue}{After five failed greedy imputations, retry with progressively
larger prefixes of mutable fields, as in the supplied GENIMP recovery path.}
\item{frequency_data}{Optional original raw records for the marginal class
frequencies; subsections retain all original records for this calculation.}
\item{...}{Arguments to classical imputation.}
}
\details{
Both localisation algorithms operate on failed edits from a complete
unconditional set or a verified mutable-complete symbolic family, plus mandatory changes for out-of-domain fields. Fissity
priorities are handled before change costs, and level 9 is immutable.
Exact covering uses a greedy incumbent, a disjoint-edge lower bound and
branch and bound. It never substitutes direct categorical completion for
the classical covering problem. INSMIN keeps the original maximum-coverage
rule, its selection order, fixity escalation and supplied REAL*4/INTEGER*4
RANDU arithmetic. Nonzero greedy costs are not labelled optimal.

Imputation uses original domain classes, circular donor scans, the CNE
compatibility region for enlarged donation, sequential admissible classes,
soft sequential matching and SCIA class-frequency forcing. Forcing has no
extra uniform-domain fallback. All committed records are checked again.

If the global derivation is incomplete, adaptive proposals are tested by
\code{scia_prepare_partitions}. Every augmented subsection finishes its full
unconditional derivation before any correction starts. With closure_scope="mutable", every mutable field is saturated while fixed
parameter conditions remain symbolic for all their values. The exact covering
problem at fixed parameter values is unchanged; full bag closure is not claimed.
Exact support messages
from later subsections constrain the earlier separator choices. Absolute
fixity and stratum fields remain symbolic parameters throughout. Incoming
separators are fixed to earlier accepted values. Local optimum certificates
do not establish a global optimum. Record-conditional residual derivation is
not used. Donor limits or marginal supports can still prevent imputation.

This is an evolving implementation of classical methods, with unit tests and
routine-level comparisons. Identity with every historical executable,
including bugs, matrix ordering and all random imputations, is not asserted.
}
\value{A complete or incomplete model, a classical localisation, or a result
inheriting \code{scia_result}. Incomplete derivation returns without editing.}
\examples{
e <- scia_example()
z <- scia_run_classic(e$model, e$data, workers = 1L,
                      degenerate = "domain", verbose = FALSE)
stopifnot(z$after$n_invalid == 0L)
}
