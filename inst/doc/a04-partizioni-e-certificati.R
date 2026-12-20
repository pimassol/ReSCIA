## ----setup, include=FALSE---------------------------------------------------------------
library(ReSCIA)
knitr::opts_chunk$set(collapse=TRUE, comment="#>")


## ----preparazione-----------------------------------------------------------------------
nomi <- LETTERS[1:6]
schema <- scia_schema(setNames(rep(list(c("0","1")),6L),nomi))
regole <- c("A(1) B(1)","B(1) C(1)","C(1) D(1)",
             "D(1) E(1)","E(1) F(1)")
modello <- scia_compile(schema,regole)
controlli <- list(
  target_size=2L,max_bag_size=3L,single_only=TRUE,
  allow_reorder=FALSE,adaptive=FALSE,closure_scope="mutable",
  derivation_time_limit=20,planning_time_limit=120
)
preparazione <- scia_prepare_partitions(modello,control=controlli,
                                        workers=1L,verbose=FALSE)
stopifnot(preparazione$status=="ready",preparazione$separator_guards_complete)
knitr::kable(preparazione$plan$table[,c("partition","owned","bag_size")])


## ----completezza------------------------------------------------------------------------
knitr::kable(data.frame(
  partizione=preparazione$plan$table$partition,
  chiusura_full=vapply(preparazione$models,function(x)isTRUE(x$complete),logical(1)),
  completa_sui_modificabili=vapply(preparazione$models,
                                  function(x)isTRUE(x$mutable_derivation_complete),logical(1))
))


## ----correzione-------------------------------------------------------------------------
dati <- as.data.frame(setNames(rep(list(c("1","0")),6L),nomi))
risultato <- scia_run_classic(modello,dati,start="partition",workers=1L,
                             partition_control=controlli,verbose=FALSE)
stopifnot(risultato$after$n_invalid==0L,
          !risultato$derivation_complete,
          risultato$all_partition_derivations_complete)
scia_report(risultato)$summary
knitr::kable(risultato$diagnostics[,c("record","status","actual_changes",
                                    "local_cost_certified","certified")])
stopifnot(!any(risultato$diagnostics$certified[!risultato$before$valid]))

