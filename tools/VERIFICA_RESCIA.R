# Run the existing regression suite against the installed package.
local({
  files <- unlist(lapply(sys.frames(), function(x) x$ofile), use.names = FALSE)
  path <- if (length(files)) normalizePath(tail(files, 1L), mustWork = TRUE) else NULL
  root <- if (is.null(path)) getwd() else dirname(dirname(path))
  if (!requireNamespace("ReSCIA", quietly = TRUE)) stop("Install ReSCIA first.")
  expected <- read.dcf(file.path(root, "DESCRIPTION"), fields = "Version")[1L]
  if (as.character(utils::packageVersion("ReSCIA")) != expected)
    stop("Install the package version in this checkout first.")
  tests <- list.files(file.path(root, "tests"), pattern = "[.]R$", full.names = TRUE)
  if (length(tests) != 8L) stop("The eight regression scripts were not found.")
  for (test in tests) {
    cat("\nRunning", basename(test), "\n")
    sys.source(test, envir = new.env(parent = globalenv()))
  }
  cat("\nAll eight ReSCIA regression scripts passed.\n")
})
