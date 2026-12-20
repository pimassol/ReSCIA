## ----setup, include=FALSE---------------------------------------------------------------
library(ReSCIA)
knitr::opts_chunk$set(collapse=TRUE, comment="#>")
options(width=90)


## ----incompatibilities------------------------------------------------------------------
schema <- scia_schema(list(A=c("0","1"), B=c("0","1"), C=c("0","1")))
model <- scia_compile(schema, c("A(1) B(1)", "A(0) C(1)"))
data <- data.frame(A=c("1","0","1"), B=c("1","0","0"), C=c("1","0","1"))
scia_check(model, data)$valid


## ----derivation-------------------------------------------------------------------------
complete <- scia_derive_classic(model, workers=1L, verbose=FALSE)
stopifnot(complete$complete)
complete$edits
stopifnot(identical(scia_check(model, data)$valid,
                    scia_check(complete, data)$valid))
localization <- scia_localize_classic(complete, data,
                                      algorithm="exact_cover", verbose=FALSE)
localization$diagnostics[,c("record","status","cost","n_changed")]

