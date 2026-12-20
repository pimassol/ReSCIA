library(ReSCIA)
run_legacy_example <- function(input_directory, output_directory, workers = 6L) {
  project <- scia_read_project(input_directory)
  result <- scia_run_classic(
    project, workers = workers, derivation_time_limit = 600,
    partition_control = list(
      target_size = 10L, closure_scope = "mutable",
      derivation_time_limit = 600, planning_time_limit = 1800
    )
  )
  scia_write_project(project$model, output_directory,
                     data = project$data, result = result)
  print(scia_report(result)$summary)
  invisible(result)
}
