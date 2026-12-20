## ----setup, include=FALSE---------------------------------------------------------------
library(ReSCIA)
knitr::opts_chunk$set(collapse=TRUE, comment="#>")


## ----modello----------------------------------------------------------------------------
schema <- scia_schema(
  domains=list(FILTRO=c("1","2"), RISP=c("1","2","")),
  position=c(FILTRO=1L, RISP=2L),
  width=c(FILTRO=1L, RISP=1L),
  fixity=c(FILTRO=9L)
)
regole <- c("FILTRO(1) RISP()", "FILTRO(2) RISP<)")
modello <- scia_compile(schema, regole)
dati <- data.frame(
  FILTRO=c("1","1","2","2","1","2"),
  RISP=c("1","","","2","2",""),
  stringsAsFactors=FALSE
)


## ----controllo--------------------------------------------------------------------------
prima <- scia_check(modello, dati)
knitr::kable(data.frame(record=seq_len(nrow(dati)), dati, valido=prima$valid))
stopifnot(prima$n_valid==4L, prima$n_invalid==2L)


## ----correzione-------------------------------------------------------------------------
risultato <- scia_run_classic(
  modello, dati, algorithm="exact_cover", workers=1L, verbose=FALSE
)
scia_report(risultato)$summary
knitr::kable(data.frame(
  record=seq_len(nrow(dati)), FILTRO=dati$FILTRO,
  risposta_prima=dati$RISP, risposta_dopo=risultato$data$RISP,
  valido_dopo=risultato$after$valid
))
stopifnot(risultato$after$n_invalid==0L,
          identical(risultato$data$FILTRO,dati$FILTRO),
          scia_report(risultato)$summary$changed_cells==2L)


## ----diagnostica------------------------------------------------------------------------
risultato$diagnostics[,c("record","status","n_changed","actual_changes",
                       "actual_cost","certified","imputation")]


## ----file-legacy------------------------------------------------------------------------
cartella_input <- tempfile("rescia_input_")
scia_write_project(modello, cartella_input, data=dati)
sort(basename(list.files(cartella_input)))
progetto <- scia_read_project(cartella_input)
stopifnot(identical(scia_check(progetto$model,progetto$data)$valid,prima$valid))

cartella_output <- tempfile("rescia_output_")
scia_write_project(modello, cartella_output, data=dati, result=risultato)
sort(basename(list.files(cartella_output)))

