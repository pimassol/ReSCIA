## ----setup, include=FALSE---------------------------------------------------------------
library(ReSCIA)
knitr::opts_chunk$set(collapse=TRUE, comment="#>")
options(width=90)


## ----incompatibilita--------------------------------------------------------------------
schema <- scia_schema(list(A=c("0","1"), B=c("0","1"), C=c("0","1")))
modello <- scia_compile(schema, c("A(1) B(1)", "A(0) C(1)"))
dati <- data.frame(A=c("1","0","1"), B=c("1","0","0"), C=c("1","0","1"))
scia_check(modello, dati)$valid


## ----derivazione------------------------------------------------------------------------
completo <- scia_derive_classic(modello, workers=1L, verbose=FALSE)
stopifnot(completo$complete)
completo$edits
stopifnot(identical(scia_check(modello, dati)$valid,
                    scia_check(completo, dati)$valid))
localizzazione <- scia_localize_classic(completo, dati,
                                       algorithm="exact_cover", verbose=FALSE)
localizzazione$diagnostics[,c("record","status","cost","n_changed")]

