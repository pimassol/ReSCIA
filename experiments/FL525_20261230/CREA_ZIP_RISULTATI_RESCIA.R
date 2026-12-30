# Optional: recreate a diagnostic ZIP without rerunning the experiment.
local({
  paths <- Filter(function(x) is.character(x) && length(x) == 1L,
                  lapply(sys.frames(), function(x) x$ofile))
  paths <- unlist(paths, use.names = FALSE)
  paths <- paths[basename(paths) == "CREA_ZIP_RISULTATI_RESCIA.R"]
  root <- if (length(paths)) dirname(normalizePath(tail(paths, 1L), winslash = "/")) else getwd()
  latest <- file.path(root, "ULTIMO_RUN.txt")
  if (!file.exists(latest)) stop("Nessun nuovo run trovato.", call. = FALSE)
  output <- readLines(latest, warn = FALSE)[1L]
  source(file.path(root, "R", "zip_results.R"), local = environment())
  rr_zip(root, output)
})
