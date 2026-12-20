# Rebuild the readable guides from the R Markdown sources.
local({
  files <- unlist(lapply(sys.frames(),function(x)x$ofile),use.names=FALSE)
  root <- if(length(files)) dirname(dirname(normalizePath(tail(files,1L),mustWork=TRUE))) else getwd()
  if(!requireNamespace("ReSCIA",quietly=TRUE)) stop("Install ReSCIA first.")
  for(package in c("rmarkdown","knitr"))
    if(!requireNamespace(package,quietly=TRUE)) stop("Install ",package," first.")
  output <- file.path(root,"inst","doc")
  dir.create(output,recursive=TRUE,showWarnings=FALSE)
  sources <- list.files(file.path(root,"vignettes"),pattern="[.]Rmd$",full.names=TRUE)
  for(source in sources) {
    rmarkdown::render(source,output_dir=output,quiet=TRUE,
                      envir=new.env(parent=globalenv()))
    file.copy(source,file.path(output,basename(source)),overwrite=TRUE)
    knitr::purl(source,output=file.path(output,sub("[.]Rmd$",".R",basename(source))),quiet=TRUE)
  }
  cat("Built",length(sources),"ReSCIA vignettes.\n")
})
