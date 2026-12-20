## ----setup, include=FALSE---------------------------------------------------------------
library(ReSCIA)
knitr::opts_chunk$set(collapse=TRUE, comment="#>")


## ----preparation------------------------------------------------------------------------
field_names <- LETTERS[1:6]
schema <- scia_schema(setNames(rep(list(c("0","1")),6L),field_names))
rules <- c("A(1) B(1)","B(1) C(1)","C(1) D(1)",
            "D(1) E(1)","E(1) F(1)")
model <- scia_compile(schema,rules)
controls <- list(
  target_size=2L,max_bag_size=3L,single_only=TRUE,
  allow_reorder=FALSE,adaptive=FALSE,closure_scope="mutable",
  derivation_time_limit=20,planning_time_limit=120
)
preparation <- scia_prepare_partitions(model,control=controls,
                                       workers=1L,verbose=FALSE)
stopifnot(preparation$status=="ready",preparation$separator_guards_complete)
knitr::kable(preparation$plan$table[,c("partition","owned","bag_size")])


## ----completeness-----------------------------------------------------------------------
knitr::kable(data.frame(
  partition=preparation$plan$table$partition,
  full_closure=vapply(preparation$models,function(x)isTRUE(x$complete),logical(1)),
  mutable_complete=vapply(preparation$models,
                          function(x)isTRUE(x$mutable_derivation_complete),logical(1))
))


## ----correction-------------------------------------------------------------------------
data <- as.data.frame(setNames(rep(list(c("1","0")),6L),field_names))
result <- scia_run_classic(model,data,start="partition",workers=1L,
                           partition_control=controls,verbose=FALSE)
stopifnot(result$after$n_invalid==0L,
          !result$derivation_complete,
          result$all_partition_derivations_complete)
scia_report(result)$summary
knitr::kable(result$diagnostics[,c("record","status","actual_changes",
                                 "local_cost_certified","certified")])
stopifnot(!any(result$diagnostics$certified[!result$before$valid]))

