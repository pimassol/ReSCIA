library(ReSCIA)
example <- scia_example()
result <- scia_run_classic(
  example$model, example$data,
  algorithm = "exact_cover", workers = 1L,
  degenerate = "domain", verbose = FALSE
)
print(scia_report(result)$summary)
print(result$data)
stopifnot(result$after$n_invalid == 0L)
