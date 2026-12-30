
# EXAMPLE: filter_model
library(ReSCIA)
schema <- scia_schema(
  domains = list(FILTER = c("1", "2"),
                 ANSWER = c("1", "2", "")),
  position = c(FILTER = 1L, ANSWER = 2L),
  width = c(FILTER = 1L, ANSWER = 1L),
  fixity = c(FILTER = 9L)
)
rules <- c("FILTER(1) ANSWER()",
           "FILTER(2) ANSWER<)")
model <- scia_compile(schema, rules)
data <- data.frame(
  FILTER = c("1", "1", "2", "2", "1", "2"),
  ANSWER = c("1", "",  "",  "2", "2", ""),
  stringsAsFactors = FALSE
)



# EXAMPLE: initial_check
checked <- scia_check(model, data)
data.frame(record = seq_len(nrow(data)), data,
           valid = checked$valid)
stopifnot(checked$n_valid == 4L,
          checked$n_invalid == 2L)



# EXAMPLE: full_derivation
complete <- scia_derive_classic(
  model, method = "optimized", workers = 1L,
  time_limit = 60, verbose = FALSE
)
stopifnot(complete$complete)
stopifnot(identical(scia_check(complete, data)$valid,
                    checked$valid))



# EXAMPLE: implied_edit
imp_schema <- scia_schema(
  list(A = c("0", "1"), B = c("0", "1"),
       C = c("0", "1"))
)
imp_model <- scia_compile(
  imp_schema, c("A(1) B(1)", "A(0) C(1)")
)
imp_complete <- scia_derive_classic(imp_model,
                                    verbose = FALSE)
imp_complete$edits
imp_record <- data.frame(A = "1", B = "1", C = "1")
imp_loc <- scia_localize_classic(imp_complete, imp_record,
                                 verbose = FALSE)
stopifnot(imp_complete$complete,
          imp_loc$diagnostics$cost == 1)



# EXAMPLE: localization
localized <- scia_localize_classic(
  complete, data, algorithm = "exact_cover",
  workers = 1L, verbose = FALSE
)
localized$diagnostics[, c("record", "status", "cost",
                           "n_changed")]



# EXAMPLE: imputation
edited <- scia_impute_classic(
  complete, data, localization = localized,
  imputation = "all", verbose = FALSE
)
stopifnot(edited$after$n_invalid == 0L,
          identical(edited$data$FILTER, data$FILTER),
          scia_report(edited)$summary$changed_cells == 2L)
data.frame(record = seq_len(nrow(data)),
           answer_before = data$ANSWER,
           answer_after = edited$data$ANSWER,
           valid_after = edited$after$valid)



# EXAMPLE: complete_workflow
wrapped <- scia_run_classic(
  model, data, algorithm = "exact_cover", workers = 1L,
  on_incomplete = "stop", verbose = FALSE
)
scia_report(wrapped)$summary
stopifnot(wrapped$after$n_invalid == 0L,
          scia_report(wrapped)$summary$changed_cells == 2L)
wrapped$diagnostics[, c("record", "status", "actual_changes",
                        "actual_cost", "certified",
                        "imputation")]



# EXAMPLE: file_round_trip
input_directory <- tempfile("rescia_input_")
scia_write_project(model, input_directory, data = data)
project <- scia_read_project(input_directory)
stopifnot(identical(
  scia_check(project$model, project$data)$valid,
  checked$valid
))
output_directory <- tempfile("rescia_output_")
scia_write_project(model, output_directory,
                   data = data, result = edited)
sort(basename(list.files(output_directory)))



# EXAMPLE: exact_and_greedy
field_names <- c("A", "B", "C", "D", "E",
                 "U1", "U2", "U3", "U4")
cover_schema <- scia_schema(setNames(
  rep(list(c("0", "1")), length(field_names)), field_names
))
cover_model <- scia_compile(cover_schema, c(
  "A(1) B(1) U1(1)", "A(1) B(1) U2(1)",
  "A(1) C(1) U3(1)", "A(1) C(1) U4(1)",
  "B(1) D(1)", "C(1) E(1)"
))
cover_complete <- scia_derive_classic(cover_model,
                                      verbose = FALSE)
cover_record <- as.data.frame(setNames(
  rep(list("1"), length(field_names)), field_names
))
exact <- scia_localize_classic(cover_complete, cover_record,
                               algorithm = "exact_cover",
                               verbose = FALSE)
greedy <- scia_localize_classic(cover_complete, cover_record,
                                algorithm = "legacy_greedy",
                                verbose = FALSE)
stopifnot(exact$diagnostics$cost == 2,
          greedy$diagnostics$cost == 3)



# EXAMPLE: costs_and_priorities
cost_domains <- list(A = c("0", "1"), B = c("0", "1"))
cost_record <- data.frame(A = "1", B = "1")
cost_model <- scia_compile(scia_schema(cost_domains),
                            "A(1) B(1)")
cost_complete <- scia_derive_classic(cost_model,
                                     verbose = FALSE)
cost_loc <- scia_localize_classic(cost_complete, cost_record,
                                  weights = c(A = 10, B = 1),
                                  verbose = FALSE)
chosen <- function(x) x$variables[x$details[[1L]]$selected]
stopifnot(identical(chosen(cost_loc), "B"))
priority_schema <- scia_schema(cost_domains,
                               fixity = c(A = 0L, B = 1L))
priority_model <- scia_compile(priority_schema, "A(1) B(1)")
priority_complete <- scia_derive_classic(priority_model,
                                         verbose = FALSE)
priority_loc <- scia_localize_classic(
  priority_complete, cost_record, weights = c(A = 10, B = 1),
  verbose = FALSE
)
stopifnot(identical(chosen(priority_loc), "A"))



# EXAMPLE: donor_strata
stratum_schema <- scia_schema(
  list(GROUP = c("1", "2"), A = c("0", "1"),
       B = c("0", "1")), keys = "GROUP"
)
stratum_model <- scia_compile(stratum_schema, "A(1) B(1)")
stratum_data <- data.frame(
  GROUP = c("1", "1", "2", "2"),
  A = c("1", "0", "1", "0"),
  B = c("1", "1", "1", "0")
)
stratum_result <- scia_run_classic(
  stratum_model, stratum_data, weights = c(A = 1, B = 10),
  workers = 1L, verbose = FALSE
)
stopifnot(stratum_result$after$n_invalid == 0L,
          identical(stratum_result$data$GROUP,
                    stratum_data$GROUP))



# EXAMPLE: partition_preparation
chain_names <- LETTERS[1:6]
chain_schema <- scia_schema(setNames(
  rep(list(c("0", "1")), 6L), chain_names
))
chain_model <- scia_compile(chain_schema, c(
  "A(1) B(1)", "B(1) C(1)", "C(1) D(1)",
  "D(1) E(1)", "E(1) F(1)"
))
controls <- list(
  target_size = 2L, max_bag_size = 3L,
  single_only = TRUE, allow_reorder = FALSE,
  adaptive = FALSE, closure_scope = "mutable",
  derivation_time_limit = 20, planning_time_limit = 120
)
preparation <- scia_prepare_partitions(
  chain_model, control = controls, workers = 1L,
  verbose = FALSE
)
stopifnot(preparation$status == "ready",
          preparation$separator_guards_complete)
preparation$plan$table[, c("partition", "owned", "bag_size")]



# EXAMPLE: partition_correction
chain_data <- as.data.frame(setNames(
  rep(list(c("1", "0")), 6L), chain_names
))
chain_result <- scia_run_classic(
  chain_model, chain_data, start = "partition", workers = 1L,
  partition_control = controls, verbose = FALSE
)
stopifnot(chain_result$after$n_invalid == 0L,
          chain_result$all_partition_derivations_complete,
          !any(chain_result$diagnostics$certified[
            !chain_result$before$valid]))

cat("ALL MANUSCRIPT EXAMPLES PASSED\n")
