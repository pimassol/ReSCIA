## ----setup, include=FALSE---------------------------------------------------------------
library(ReSCIA)
knitr::opts_chunk$set(collapse=TRUE, comment="#>")


## ----costs------------------------------------------------------------------------------
domains <- list(A=c("0","1"), B=c("0","1"))
observed <- data.frame(A="1", B="1")
schema <- scia_schema(domains)
model <- scia_compile(schema,"A(1) B(1)")
complete <- scia_derive_classic(model,verbose=FALSE)
localization <- scia_localize_classic(complete,observed,
                                      weights=c(A=10,B=1),verbose=FALSE)
selected_fields <- function(x) paste(x$variables[x$details[[1L]]$selected],collapse=", ")
stopifnot(selected_fields(localization)=="B")
localization$diagnostics[,c("status","cost","fixity_level")]


## ----priorities-------------------------------------------------------------------------
priority_schema <- scia_schema(domains,fixity=c(A=0L,B=1L))
priority_model <- scia_compile(priority_schema,"A(1) B(1)")
priority_complete <- scia_derive_classic(priority_model,verbose=FALSE)
protected <- scia_localize_classic(priority_complete,observed,
                                   weights=c(A=10,B=1),verbose=FALSE)
stopifnot(selected_fields(protected)=="A")
knitr::kable(data.frame(
  configuration=c("Change costs only", "Higher fixity for B"),
  field=c(selected_fields(localization),selected_fields(protected)),
  cost=c(localization$diagnostics$cost,protected$diagnostics$cost)
))


## ----exact-and-greedy-------------------------------------------------------------------
field_names <- c("A","B","C","D","E","U1","U2","U3","U4")
test_schema <- scia_schema(setNames(rep(list(c("0","1")),length(field_names)),field_names))
test_rules <- c(
  "A(1) B(1) U1(1)", "A(1) B(1) U2(1)",
  "A(1) C(1) U3(1)", "A(1) C(1) U4(1)",
  "B(1) D(1)", "C(1) E(1)"
)
test_model <- scia_compile(test_schema,test_rules)
test_complete <- scia_derive_classic(test_model,verbose=FALSE)
test_record <- as.data.frame(setNames(rep(list("1"),length(field_names)),field_names))
exact <- scia_localize_classic(test_complete,test_record,
                              algorithm="exact_cover",verbose=FALSE)
greedy <- scia_localize_classic(test_complete,test_record,
                               algorithm="legacy_greedy",verbose=FALSE)
knitr::kable(data.frame(
  algorithm=c("exact_cover","legacy_greedy"),
  fields=c(selected_fields(exact),selected_fields(greedy)),
  cost=c(exact$diagnostics$cost,greedy$diagnostics$cost),
  status=c(exact$diagnostics$status,greedy$diagnostics$status)
))
stopifnot(exact$diagnostics$cost==2,greedy$diagnostics$cost==3)


## ----strata-----------------------------------------------------------------------------
stratum_schema <- scia_schema(
  list(GROUP=c("1","2"),A=c("0","1"),B=c("0","1")),
  keys="GROUP"
)
stratum_model <- scia_compile(stratum_schema,"A(1) B(1)")
stratum_data <- data.frame(GROUP=c("1","1","2","2"),
                           A=c("1","0","1","0"),B=c("1","1","1","0"))
corrected <- scia_run_classic(stratum_model,stratum_data,
                              weights=c(A=1,B=10),workers=1L,verbose=FALSE)
stopifnot(corrected$after$n_invalid==0L,
          identical(corrected$data$GROUP,stratum_data$GROUP))
corrected$diagnostics[,c("record","imputation","forced","actual_changes")]

