# Run source("tools/INSTALL_RESCIA.R") from the downloaded project.
local({
  files <- unlist(lapply(sys.frames(), function(x) x$ofile), use.names = FALSE)
  path <- if (length(files)) normalizePath(tail(files, 1L), mustWork = TRUE) else NULL
  root <- if (is.null(path)) getwd() else dirname(dirname(path))
  if (!file.exists(file.path(root, "DESCRIPTION")))
    stop("Open the ReSCIA project directory first.")
  if ("ReSCIA" %in% loadedNamespaces()) stop("Restart R before reinstalling ReSCIA.")
  dependencies <- c("foreach", "doParallel", "knitr", "rmarkdown")
  missing <- dependencies[!vapply(dependencies, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
  utils::install.packages(root, repos = NULL, type = "source")
  if (!requireNamespace("ReSCIA", quietly = TRUE)) stop("ReSCIA installation failed.")
  expected <- read.dcf(file.path(root, "DESCRIPTION"), fields = "Version")[1L]
  if (as.character(utils::packageVersion("ReSCIA")) != expected)
    stop("Installed version differs from this source checkout.")
  cat("ReSCIA", expected, "installed. Next: source(\"tools/VERIFICA_RESCIA.R\")\n")
})
