# In R: source(file.choose()), then select this file in the extracted project.
local({
  paths <- Filter(function(x) is.character(x) && length(x) == 1L,
                  lapply(sys.frames(), function(x) x$ofile))
  paths <- unlist(paths, use.names = FALSE)
  paths <- paths[basename(paths) == "AVVIA_RESCIA_CONFRONTO.R"]
  root <- if (length(paths)) dirname(normalizePath(tail(paths, 1L), winslash = "/")) else getwd()
  main <- file.path(root, "R", "main.R")
  if (!file.exists(main)) stop("Estrarre lo ZIP completo prima del lancio.", call. = FALSE)
  binary <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  cat("Nuovo confronto ReSCIA - CONCORD/SCIA\nProgetto: ", root,
      "\nAvvio in un processo R separato; 6 worker per la localizzazione.\n", sep = "")
  status <- system2(binary, c("--vanilla", shQuote(main), shQuote(root)),
                    stdout = "", stderr = "", wait = TRUE)
  if (!identical(as.integer(status), 0L))
    stop("Run interrotto. Risultati parziali, log e ZIP diagnostico conservati nel progetto.", call. = FALSE)
})
