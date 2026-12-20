## ----setup, include=FALSE---------------------------------------------------------------
library(ReSCIA)
knitr::opts_chunk$set(collapse=TRUE, comment="#>")


## ----costi------------------------------------------------------------------------------
domini <- list(A=c("0","1"), B=c("0","1"))
osservato <- data.frame(A="1", B="1")
schema <- scia_schema(domini)
modello <- scia_compile(schema,"A(1) B(1)")
completo <- scia_derive_classic(modello,verbose=FALSE)
localizzazione <- scia_localize_classic(completo,osservato,
                                        weights=c(A=10,B=1),verbose=FALSE)
scelti <- function(x) paste(x$variables[x$details[[1L]]$selected],collapse=", ")
stopifnot(scelti(localizzazione)=="B")
localizzazione$diagnostics[,c("status","cost","fixity_level")]


## ----priorita---------------------------------------------------------------------------
schema_priorita <- scia_schema(domini,fixity=c(A=0L,B=1L))
modello_priorita <- scia_compile(schema_priorita,"A(1) B(1)")
completo_priorita <- scia_derive_classic(modello_priorita,verbose=FALSE)
protetto <- scia_localize_classic(completo_priorita,osservato,
                                  weights=c(A=10,B=1),verbose=FALSE)
stopifnot(scelti(protetto)=="A")
knitr::kable(data.frame(
  configurazione=c("Soli costi", "B con fissita maggiore"),
  campo=c(scelti(localizzazione),scelti(protetto)),
  costo=c(localizzazione$diagnostics$cost,protetto$diagnostics$cost)
))


## ----greedy-ed-esatto-------------------------------------------------------------------
nomi <- c("A","B","C","D","E","U1","U2","U3","U4")
schema_test <- scia_schema(setNames(rep(list(c("0","1")),length(nomi)),nomi))
regole_test <- c(
  "A(1) B(1) U1(1)", "A(1) B(1) U2(1)",
  "A(1) C(1) U3(1)", "A(1) C(1) U4(1)",
  "B(1) D(1)", "C(1) E(1)"
)
modello_test <- scia_compile(schema_test,regole_test)
completo_test <- scia_derive_classic(modello_test,verbose=FALSE)
record_test <- as.data.frame(setNames(rep(list("1"),length(nomi)),nomi))
esatto <- scia_localize_classic(completo_test,record_test,
                               algorithm="exact_cover",verbose=FALSE)
greedy <- scia_localize_classic(completo_test,record_test,
                               algorithm="legacy_greedy",verbose=FALSE)
knitr::kable(data.frame(
  algoritmo=c("exact_cover","legacy_greedy"),
  campi=c(scelti(esatto),scelti(greedy)),
  costo=c(esatto$diagnostics$cost,greedy$diagnostics$cost),
  stato=c(esatto$diagnostics$status,greedy$diagnostics$status)
))
stopifnot(esatto$diagnostics$cost==2,greedy$diagnostics$cost==3)


## ----strati-----------------------------------------------------------------------------
schema_strati <- scia_schema(
  list(GRUPPO=c("1","2"),A=c("0","1"),B=c("0","1")),
  keys="GRUPPO"
)
modello_strati <- scia_compile(schema_strati,"A(1) B(1)")
dati_strati <- data.frame(GRUPPO=c("1","1","2","2"),
                          A=c("1","0","1","0"),B=c("1","1","1","0"))
corretto <- scia_run_classic(modello_strati,dati_strati,
                             weights=c(A=1,B=10),workers=1L,verbose=FALSE)
stopifnot(corretto$after$n_invalid==0L,
          identical(corretto$data$GRUPPO,dati_strati$GRUPPO))
corretto$diagnostics[,c("record","imputation","forced","actual_changes")]

