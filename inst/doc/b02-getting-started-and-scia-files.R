## ----setup, include=FALSE---------------------------------------------------------------
library(ReSCIA)
knitr::opts_chunk$set(collapse=TRUE, comment="#>")


## ----model------------------------------------------------------------------------------
schema <- scia_schema(
  domains=list(FILTER=c("1","2"), ANSWER=c("1","2","")),
  position=c(FILTER=1L, ANSWER=2L),
  width=c(FILTER=1L, ANSWER=1L),
  fixity=c(FILTER=9L)
)
rules <- c("FILTER(1) ANSWER()", "FILTER(2) ANSWER<)")
model <- scia_compile(schema, rules)
data <- data.frame(
  FILTER=c("1","1","2","2","1","2"),
  ANSWER=c("1","","","2","2",""),
  stringsAsFactors=FALSE
)


## ----checking---------------------------------------------------------------------------
before <- scia_check(model, data)
knitr::kable(data.frame(record=seq_len(nrow(data)), data, valid=before$valid))
stopifnot(before$n_valid==4L, before$n_invalid==2L)


## ----correction-------------------------------------------------------------------------
result <- scia_run_classic(
  model, data, algorithm="exact_cover", workers=1L, verbose=FALSE
)
scia_report(result)$summary
knitr::kable(data.frame(
  record=seq_len(nrow(data)), FILTER=data$FILTER,
  answer_before=data$ANSWER, answer_after=result$data$ANSWER,
  valid_after=result$after$valid
))
stopifnot(result$after$n_invalid==0L,
          identical(result$data$FILTER,data$FILTER),
          scia_report(result)$summary$changed_cells==2L)


## ----diagnostics------------------------------------------------------------------------
result$diagnostics[,c("record","status","n_changed","actual_changes",
                     "actual_cost","certified","imputation")]


## ----legacy-files-----------------------------------------------------------------------
input_directory <- tempfile("rescia_input_")
scia_write_project(model, input_directory, data=data)
sort(basename(list.files(input_directory)))
project <- scia_read_project(input_directory)
stopifnot(identical(scia_check(project$model,project$data)$valid,before$valid))

output_directory <- tempfile("rescia_output_")
scia_write_project(model, output_directory, data=data, result=result)
sort(basename(list.files(output_directory)))

