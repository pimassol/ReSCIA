args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Expected the extracted project path.")
root <- normalizePath(args[1L], winslash = "/", mustWork = TRUE)
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1")
Sys.setenv(TZ = "Europe/Rome")
stamp <- paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_", Sys.getpid())
output <- file.path(root, "runs", paste0("RESTART_", stamp))
dir.create(output, recursive = TRUE)
writeLines(output, file.path(root, "ULTIMO_RUN.txt"))
logfile <- file(file.path(output, "RUN.log"), "wt", encoding = "UTF-8")
sink(logfile, split = TRUE)
failed <- NULL
tryCatch(withCallingHandlers({
  for (f in c("independent_check.R", "models.R", "exact_equivalence.R", "workflow.R", "finalize.R"))
    source(file.path(root, "R", f), local = .GlobalEnv, encoding = "UTF-8")
  rr_log("ReSCIA: controlli preliminari; log: ", file.path(output, "RUN.log"))
  rr_hashes(root)
  isolated <- file.path(root, ".Rlib", paste0(R.version$major, ".", R.version$minor), R.version$platform)
  dir.create(isolated, recursive = TRUE, showWarnings = FALSE)
  .libPaths(c(isolated, .libPaths()))
  missing <- c("foreach", "doParallel")[!vapply(c("foreach", "doParallel"),
    requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    rr_log("Installazione dipendenze R mancanti: ", paste(missing, collapse = ", "))
    utils::install.packages(missing, lib = isolated, repos = "https://cloud.r-project.org")
  }
  source_package <- file.path(root, "package", "ReSCIA_0.7.3.tar.gz")
  signature <- list(package_md5 = unname(tools::md5sum(source_package)),
    R = R.version.string, platform = R.version$platform)
  receipt <- file.path(isolated, "EXPERIMENT_SOURCE.rds")
  ready <- file.exists(receipt) && identical(readRDS(receipt), signature) &&
    dir.exists(file.path(isolated, "ReSCIA"))
  if (!ready) {
    rr_log("Installazione isolata dei sorgenti ReSCIA 0.7.3. Su Windows occorre Rtools per questa versione R.")
    utils::install.packages(source_package, lib = isolated, repos = NULL, type = "source",
      INSTALL_opts = c("--no-multiarch"))
    rr_assert(dir.exists(file.path(isolated, "ReSCIA")) &&
      as.character(utils::packageVersion("ReSCIA", lib.loc = isolated)) == "0.7.3",
      "Installazione ReSCIA non completata.")
    saveRDS(signature, receipt)
  }
  rr_assert(requireNamespace("ReSCIA", quietly = TRUE) &&
    as.character(utils::packageVersion("ReSCIA")) == "0.7.3",
    "ReSCIA 0.7.3 non disponibile nella libreria isolata.")
  rr_log("Pacchetto caricato da: ", find.package("ReSCIA"))
  cfg <- list(algorithm = "exact_cover", workers = 6L, chunk_size = 20L,
    progress_records = 600L, legacy_seed = 15478327L,
    derivation_time_limit = 300, max_edits = 100000L, max_created = 200000L,
    cover_time_limit = 120, imputation = "all", reservoir_size = 50000L,
    max_donations = 99999L, source = signature)
  rr_run(root, output, cfg)
}, message = function(m) {
  cat(conditionMessage(m)); flush.console(); invokeRestart("muffleMessage")
}), error = function(e) {
  failed <<- conditionMessage(e)
  cat("\nARRESTO: ", failed, "\nRisultati conservati: ", output, "\n", sep = "")
  writeLines(failed, file.path(output, "ERRORE.txt"))
  utils::write.csv(data.frame(stato = "INTERROTTO", motivo = failed),
    file.path(output, "STATO_RUN.csv"), row.names = FALSE)
})
while (sink.number() > 0L) sink()
close(logfile)
source(file.path(root, "R", "zip_results.R"), local = .GlobalEnv)
tryCatch(rr_zip(root, output), error = function(e)
  cat("ZIP non creato: ", conditionMessage(e), "\nRisultati disponibili: ", output, "\n", sep = ""))
quit(status = if (is.null(failed)) 0L else 1L, save = "no")
