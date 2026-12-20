library(ReSCIA)
parallel_checks <- 0L
assert_parallel <- function(value,label) {
  parallel_checks <<- parallel_checks+1L
  if(!isTRUE(value))stop("Parallel regression failed: ",label,call.=FALSE)
}

# Independent oracle: every partial record passes all unchangeable complete
# edits if and only if a globally admissible completion exists. This tests the
# property needed for Fellegi-Holt covering, rather than only equivalence of
# full-record checks, which any subset of implied rules would satisfy.
check_projection <- function(model,original_edits) {
  domains <- model$schema$domains;vars <- names(domains)
  grid <- expand.grid(domains,stringsAsFactors=FALSE)
  valid <- rep(TRUE,nrow(grid))
  for(e in original_edits) {
    failure <- rep(TRUE,nrow(grid))
    for(v in names(e))failure <- failure & grid[[v]]%in%e[[v]]
    valid <- valid & !failure
  }
  for(mask in 0:(2^length(vars)-1L)) {
    retained <- vars[as.logical(intToBits(mask)[seq_along(vars)])]
    relevant <- Filter(function(e)all(names(e)%in%retained),model$edits)
    predicted <- rep(TRUE,nrow(grid))
    for(e in relevant) {
      failure <- rep(TRUE,nrow(grid))
      for(v in names(e))failure <- failure & grid[[v]]%in%e[[v]]
      predicted <- predicted & !failure
    }
    actual <- vapply(seq_len(nrow(grid)),function(i) {
      good <- valid
      for(v in retained)good <- good & grid[[v]]==grid[[v]][i]
      any(good)
    },logical(1))
    assert_parallel(identical(predicted,actual),"complete edits match every exact projection")
  }
}

exercise_parallel <- function() {
  cl <- ReSCIA:::.parallel_cluster(2L)
  on.exit(ReSCIA:::.parallel_close(cl),add=TRUE)
  pids <- unlist(parallel::clusterCall(cl,Sys.getpid))
  assert_parallel(length(unique(pids))==2L,"two separate PSOCK workers run")
  s <- scia_schema(list(A=c("0","1"),B=c("0","1"),C=c("0","1")))
  m <- scia_compile(s,c("A(0) B(0)","A(1) C(0)"))
  path <- tempfile(fileext=".rds")
  d <- scia_derive_parallel(m,workers=2L,checkpoint=path,cluster=cl,verbose=FALSE)
  assert_parallel(d$complete,"known closure completes")
  assert_parallel(any(vapply(d$edits,function(e)identical(names(e),c("B","C"))&&
    identical(e$B,"0")&&identical(e$C,"0"),logical(1))),"known implicit incompatibility is present")
  check_projection(d,m$edits)
  state <- readRDS(path)
  assert_parallel(state$complete&&state$model$complete,"checkpoint stores complete status")
  assert_parallel(file.exists(paste0(path,".previous")),"previous checkpoint retained")

  limited <- scia_derive_parallel(m,max_edits=2L,max_created=100L,
    checkpoint=path,cluster=cl,verbose=FALSE)
  assert_parallel(!limited$complete&&limited$parallel_derivation$reason=="edit_limit",
    "active-rule capacity never becomes a false complete flag")
  assert_parallel(length(limited$rules)<=2L,"active-rule capacity respected")
  grid <- expand.grid(s$domains,stringsAsFactors=FALSE)
  assert_parallel(identical(scia_check(limited,grid)$valid,scia_check(m,grid)$valid),
    "resource limits preserve all original constraints")
  limited_created <- scia_derive_parallel(m,max_edits=100L,max_created=2L,
    cluster=cl,verbose=FALSE)
  assert_parallel(!limited_created$complete&&limited_created$parallel_derivation$reason=="created_limit",
    "historical insertion capacity distinguished from active capacity")
  resumed <- scia_derive_parallel(limited,cluster=cl,verbose=FALSE)
  assert_parallel(resumed$complete,"saved partial model can be resumed")
  check_projection(resumed,m$edits)
  timed <- scia_derive_parallel(m,time_limit=1e-12,checkpoint=path,cluster=cl,verbose=FALSE)
  assert_parallel(!timed$complete&&timed$parallel_derivation$reason=="time_limit",
    "time limit is explicit")
  assert_parallel(!readRDS(path)$complete,"time-limited checkpoint is incomplete")
  over <- scia_derive_parallel(m,max_edits=1L,cluster=cl,verbose=FALSE)
  assert_parallel(!over$complete&&length(over$rules)==length(m$rules),
    "initial rules are preserved even when input exceeds capacity")

  set.seed(1731)
  for(k in seq_len(10L)) {
    dom <- list(A=c("0","1",""),B=c("0","1","2"),C=c("0","1"),D=c("0","1"))
    schema <- scia_schema(dom)
    edits <- lapply(seq_len(7L),function(i) {
      names <- sample(names(dom),sample(2:3,1L))
      stats::setNames(lapply(names,function(v)sample(dom[[v]],sample(seq_along(dom[[v]]),1L))),names)
    })
    model <- scia_compile(schema,edits)
    complete <- scia_derive_parallel(model,cluster=cl,verbose=FALSE,max_new_per_worker=2L)
    assert_parallel(complete$complete,"random categorical closure completes across bounded slices")
    check_projection(complete,edits)
    full <- expand.grid(dom,stringsAsFactors=FALSE)
    seq <- scia_localize(complete,full,method="native",weights=c(1,2,3,4))
    par <- scia_localize_parallel(complete,full,cluster=cl,chunk_size=5L,
      method="native",weights=c(1,2,3,4))
    assert_parallel(identical(seq$diagnostics$cost,par$diagnostics$cost),
      "parallel weighted optima equal sequential optima")
    assert_parallel(identical(seq$diagnostics$status,par$diagnostics$status),
      "parallel statuses equal sequential statuses")
    assert_parallel(identical(par$diagnostics$record,seq_len(nrow(full))),
      "record order is retained across chunks")
  }
  schema <- scia_schema(list(K=c("0","1"),A=c("0","1"),B=c("0","1")),keys="K")
  model <- scia_compile(schema,"A(1) B(1)")
  data <- data.frame(K=c("0","0","1","1","0","1"),
    A=c("0","1","0","1","1","1"),B=c("0","1","0","1","1","1"),
    ID=1:6)
  loc <- scia_localize_parallel(model,data,cluster=cl,chunk_size=2L,method="native")
  a <- scia_impute(model,data,localization=loc,method="native",seed=1731L,max_donations=1)
  b <- scia_impute(model,data,method="native",seed=1731L,max_donations=1)
  assert_parallel(identical(a$data,b$data),"one global seeded donor pool reproduces sequential imputation")
  assert_parallel(max(a$donor_usage)<=1L,"donation cap applies globally")
  assert_parallel(identical(a$data$K,data$K)&&identical(a$data$ID,data$ID),
    "strata and fields outside schema stay intact")
}
exercise_parallel()

# Public pipeline owns and closes its workers on either outcome.
s <- scia_schema(list(A=c("0","1"),B=c("0","1"),C=c("0","1")))
m <- scia_compile(s,c("A(0) B(0)","A(1) C(0)"))
data <- expand.grid(s$domains,stringsAsFactors=FALSE)
blocked <- scia_run_parallel(m,data,workers=2L,max_edits=2L,verbose=FALSE)
assert_parallel(inherits(blocked,"scia_derivation_incomplete")&&is.null(blocked$data),
  "default pipeline stops before correction on incomplete derivation")
allowed <- scia_run_parallel(m,data,workers=2L,max_edits=2L,on_incomplete="direct",
  method="native",verbose=FALSE)
assert_parallel(!allowed$derivation_complete&&allowed$after$n_invalid==0L,
  "explicit direct fallback retains incomplete derivation status")
full <- scia_run_parallel(m,data,workers=2L,method="native",verbose=FALSE)
assert_parallel(full$derivation_complete&&full$after$n_invalid==0L,
  "complete pipeline derives before correcting")
assert_parallel(all(full$diagnostics$certified),"exact small optima survive imputation")
assert_parallel(foreach::getDoParWorkers()==1L,"owned backend reset on exit")
cat("Parallel regression:",parallel_checks,"checks passed.\n")
