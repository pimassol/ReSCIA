library(ReSCIA)
fixture<-readRDS(system.file("validation","INSMIN_FORTRAN_FIXTURE.rds",package="ReSCIA"))
state<-15478327L
for(i in seq_along(fixture$cases)) {
  x<-fixture$cases[[i]]
  variables<-paste0("V",seq_len(x$p))
  schema<-scia_schema(setNames(rep(list(c("0","1")),x$p),variables),fixity=x$fix)
  edits<-lapply(x$edges,function(e)setNames(rep(list("1"),length(e)),variables[e]))
  model<-scia_compile(schema,edits,simplify=FALSE)
  # Every term uses category 1. No generating domain is covered, so the
  # explicit set is already closed; duplicate rows are deliberately retained.
  model$complete<-TRUE
  record<-as.data.frame(setNames(rep(list("1"),x$p),variables),stringsAsFactors=FALSE)
  z<-scia_localize_classic(model,record,algorithm="legacy_greedy",legacy_seed=state,verbose=FALSE)
  state<-z$rng_state;a<-z$details[[1L]]
  actual<-if(a$status=="feasible")c(i,1L,length(a$selected),a$selected) else c(i,3L,0L)
  if(!identical(as.double(actual),as.double(fixture$expected[[i]])))
    stop("Original Fortran INSMIN/RANDU mismatch at case ",i,call.=FALSE)
}
cat("Original Fortran/public ReSCIA differential:",length(fixture$cases),"cases passed.\n")
