\name{ReSCIA}
\alias{scia_schema}
\alias{scia_edit}
\alias{scia_compile}
\alias{scia_minset}
\alias{scia_derive}
\alias{scia_check}
\alias{scia_localize}
\alias{scia_feasible}
\alias{scia_impute}
\alias{scia_run}
\alias{scia_read_vardom}
\alias{scia_read_rules}
\alias{scia_read_lists}
\alias{scia_read_varfix}
\alias{scia_read_parameters}
\alias{scia_read_data}
\alias{scia_write_data}
\alias{scia_read_project}
\alias{scia_write_project}
\alias{scia_report}
\alias{scia_example}
\alias{ReSCIA-package}
\docType{package}
\title{Categorical Statistical Data Editing with SCIA Semantics}
\description{An independent implementation of SCIA domain handling, incompatibility rules, implicit-edit generation, error localisation, donor imputation and final verification.}
\usage{
scia_schema (domains, position = NULL, width = NULL, fixity = NULL, keys = character(), match = NULL, 
    marginal = character()) 
scia_edit (...) 
scia_compile (schema, edits, lists = list(), simplify = TRUE, strict = FALSE) 
scia_minset (model, time_limit = Inf) 
scia_derive (model, time_limit = 60, max_edits = Inf, max_nodes = Inf) 
scia_check (model, data) 
scia_localize (model, data, method = "auto", weights = NULL, time_limit = 30, max_nodes = Inf, seed = NULL) 
scia_feasible (model, record = NULL, fixed = NULL, allowed = NULL, method = "auto", time_limit = 30, 
    max_nodes = Inf) 
scia_impute (model, data, localization = NULL, donors = NULL, method = "auto", imputation = c("all", 
    "enlarged", "sequential"), reservoir_size = 2000L, max_donations = Inf, marginal_weights = NULL, 
    weights = NULL, seed = 1L, marginal_policy = c("scia", "empirical"), pesi_adjustments = NULL, 
    time_limit = 30, max_nodes = Inf, donor_usage = NULL) 
scia_run (model, data = NULL, derive = FALSE, derivation_time_limit = 60, method = "auto", 
    ...) 
scia_read_vardom (file) 
scia_read_rules (file, schema, lists = list()) 
scia_read_lists (strutt, liste = NULL) 
scia_read_varfix (file, schema) 
scia_read_parameters (file) 
scia_read_data (file, schema, pad = TRUE) 
scia_write_data (data, file, schema, template = NULL) 
scia_read_project (path, extension = "dat", data = TRUE, simplify = TRUE, strict = FALSE, pad = TRUE) 
scia_write_project (model, path, data = NULL, result = NULL, extension = "dat") 
scia_report (result) 
scia_example () 
}
\arguments{
\item{domains}{Named list of finite categorical domains. Blank is the empty string.}
\item{position}{Optional fixed-width field starting positions.}
\item{width}{Optional fixed-width field widths.}
\item{fixity}{SCIA priority codes from zero to nine; nine is immutable.}
\item{keys}{Names of donor-stratification fields, made immutable.}
\item{match}{Named vector mapping target fields to donor/recipient matching fields.}
\item{marginal}{Fields to impute sequentially from marginal weights.}
\item{...}{Arguments forwarded to scia_impute, or named variable conditions for scia_edit.}
\item{schema}{A schema created by scia_schema.}
\item{edits}{SCIA incompatibility text or a list of named categorical conditions.}
\item{lists}{Named list definitions returned by scia_read_lists.}
\item{simplify}{Whether to simplify and merge rules on compilation.}
\item{strict}{Reject degenerate input or simplified rules under the SCIA strict policy.}
\item{model}{A compiled model; scia_run also accepts a project or project directory.}
\item{time_limit}{Positive time budget in seconds, per record or derivation call. Inf is permitted.}
\item{max_edits}{Optional active-rule derivation budget. There is no fixed ten-thousand-edit capacity.}
\item{max_nodes}{Positive native search or derivation node budget; Inf is permitted. In hybrid mode this limits the native phase only; the combined search uses the time budget.}
\item{data}{A data frame containing all schema variables, plus optional untouched fields.}
\item{method}{One of auto, native, highs, lpSolve, hybrid or greedy. Auto uses the native compiled engine first and a MILP fallback when available. Feasibility excludes greedy.}
\item{weights}{Optional positive localisation change costs within the selected fixity threshold.}
\item{seed}{Optional reproducibility seed; the caller's RNG state is restored.}
\item{record}{A single named record, or NULL for global feasibility.}
\item{fixed}{Named values to hold fixed in a feasibility query.}
\item{allowed}{Named lists of allowed categorical values in a feasibility query.}
\item{localization}{Optional localisation result for these exact observations.}
\item{donors}{Optional data frame of consistent donors; defaults to initially valid input records.}
\item{imputation}{Start with all methods, enlarged joint imputation, or sequential imputation.}
\item{reservoir_size}{Maximum systematically selected donors per stratum.}
\item{donor_usage}{Optional initial nonnegative integer donation counters, one per supplied donor, for sharing a cap across hierarchical stages.}
\item{max_donations}{Maximum donor-use events per donor.}
\item{marginal_weights}{Named list of named nonnegative categorical forcing weights. User-specified support is respected.}
\item{marginal_policy}{SCIA-style contiguous-class frequencies with zero-count smoothing, or empirical code frequencies.}
\item{pesi_adjustments}{Legacy percentage adjustments, normally supplied by scia_read_project when PESI exists.}
\item{derive}{Whether to run implicit-edit derivation before direct editing.}
\item{derivation_time_limit}{Time budget for the optional derivation.}
\item{file}{Input or output file path.}
\item{pad}{Read missing trailing positions of short fixed-width records as blanks, as Fortran formatted input does. FALSE rejects short records.}
\item{strutt}{Path to the SCIA list-member file.}
\item{liste}{Optional file naming the AND lists.}
\item{template}{Optional raw records or a data frame carrying the original records.}
\item{path}{SCIA project directory or export directory.}
\item{extension}{Legacy filename suffix, normally dat.}
\item{result}{A completed ReSCIA result.}
}
\details{
See the installed README and example script for the complete workflow and compatibility boundaries. Direct localisation models both replacement values and the fields to change, so a complete implicit-edit set is not a precondition. Native and MILP results distinguish optimal, feasible, infeasible and unknown statuses. The native engine uses an absolute objective comparison tolerance of 1e-10.
Fixity priorities are searched from the lowest feasible threshold; fields above the threshold remain fixed. Code nine and key fields are immutable. Optional positive weights apply within that threshold. Imputation verifies every committed correction and every sequential completion. An unsupported empirical distribution can use a counted uniform fallback, while explicit user weights restrict their support.
The derivator enumerates inclusion-minimal domain covers, preserves logical equivalence and marks resource-limited results incomplete. Complete closure has no fixed edit-count cap. Degenerate unary rules are meaningful logical restrictions in the general engine. Strict input mode rejects them for compatibility with the documented original SCIA policy.
Short input records use implicit trailing blanks by default and produce a warning giving the number of short records and the required width. Fields retain the positions in VARDOM; no lines are discarded. The scia_short_records attribute identifies affected row numbers and scia_raw_records retains the original lines. Padding does not establish that DATI and VARDOM refer to the same questionnaire; domain and rule checks still apply.
The package implements the SCIA workflow and does not include CONCORD's other modules or GUI. Identical random draws, intermediate binary-file layouts and equivalence to every original executable are not claimed. Source installation requires a C++17 compiler; Windows requires the corresponding Rtools toolchain.
}
\value{Schemas and compiled models are lists with classes scia_schema and scia_model. Checking returns a scia_check. Localisation returns a scia_localization with per-record witnesses, bounds and statuses. Feasibility returns a status and optional witness. Editing returns a scia_result with corrected data, diagnostics, donor usage and a final check. File writers return the destination invisibly.}
\references{Fellegi, I. P. and Holt, D. (1976). A systematic approach to automatic edit and imputation. Journal of the American Statistical Association 71, 17--35. Chen, B.-C. (1998). Set Covering Algorithms in Edit Generation. U.S. Census Bureau RR98/06.}
\examples{
e <- scia_example()
complete <- scia_derive(e$model)
answer <- scia_run(complete, e$data, method = "native", seed = 1731)
print(answer)
stopifnot(all(answer$after$valid))
scia_report(answer)$variables
}
