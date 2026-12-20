library(ReSCIA)
conditional_checks <- 0L
assert_conditional <- function(x,label) {
  conditional_checks <<- conditional_checks+1L
  if(!isTRUE(x))stop("Conditional regression failed: ",label,call.=FALSE)
}
test_conditional_models <- function() {
  cl <- ReSCIA:::.parallel_cluster(2L)
  on.exit(ReSCIA:::.parallel_close(cl),add=TRUE)
  control <- ReSCIA:::.hierarchy_controls(list(derivation_mode="conditional"),120,50000L,50000L)
  set.seed(1731)
  for(repetition in seq_len(8L)) {
    domains <- list(F=c("0","1",""),G=c("0","1",""),A=c("0","1",""),B=c("0","1"),C=c("0","1"))
    schema <- scia_schema(domains,fixity=c(F=9L,G=9L))
    edits <- lapply(seq_len(8L),function(k) {
      vars <- sample(names(domains),sample(2:4,1L))
      stats::setNames(lapply(vars,function(v)sample(domains[[v]],sample(seq_along(domains[[v]]),1L))),vars)
    })
    model <- scia_compile(schema,edits,simplify=FALSE)
    grid <- expand.grid(domains,stringsAsFactors=FALSE)
    weights <- c(F=1,G=1,A=2,B=3,C=1)
    conditioned <- ReSCIA:::.conditional_localize(model,grid,rep(TRUE,nrow(grid)),weights,
      cl,control,20L,"native",1731L,list(time_limit=5),FALSE,"test")
    assert_conditional(conditioned$summary$complete,"all finite residual models derive completely")
    feasible <- rep(TRUE,nrow(grid))
    for(e in edits) {
      failure <- rep(TRUE,nrow(grid))
      for(v in names(e))failure <- failure & grid[[v]]%in%e[[v]]
      feasible <- feasible & !failure
    }
    # Independent exhaustive enumeration of the original explicit constraints,
    # fixing the observed parent values and minimising weighted changes.
    for(i in seq_len(nrow(grid))) {
      allowed <- feasible & grid$F==grid$F[i] & grid$G==grid$G[i]
      d <- conditioned$localization$diagnostics[i,]
      if(any(allowed)) {
        delta <- vapply(names(domains),function(v)grid[[v]][allowed]!=grid[[v]][i],logical(sum(allowed)))
        if(is.null(dim(delta)))delta <- matrix(delta,nrow=sum(allowed))
        expected <- min(as.vector(delta%*%weights))
        assert_conditional(d$status=="optimal"&&abs(d$cost-expected)<1e-8,
          "lifted conditional optimum agrees with exhaustive original-model optimisation")
      } else assert_conditional(d$status=="infeasible","conditional infeasibility agrees with enumeration")
    }
  }
  schema <- scia_schema(list(F=as.character(0:3),A=c("0","1")),fixity=c(F=9L))
  model <- scia_compile(schema,c("F(0,1) A(1)","F(3)"),simplify=FALSE)
  data <- data.frame(F=as.character(0:3),A="1")
  reduced <- .Call("rscia_condition",model$rules,as.integer(schema$sizes),
    ReSCIA:::.encode_data(data,schema),1L,100,100,PACKAGE="ReSCIA")
  assert_conditional(length(reduced$rules)==3L&&reduced$group[1L]==reduced$group[2L],
    "different parent codes reuse the same residual rule set")
  assert_conditional(reduced$group[3L]!=reduced$group[4L]&&
    length(reduced$rules[[reduced$group[3L]]])==0L&&
    length(reduced$rules[[reduced$group[4L]]][[1L]]$vars)==0L,
    "empty rules and a universal incompatibility have distinct signatures")
  limited <- .Call("rscia_condition",model$rules,as.integer(schema$sizes),
    ReSCIA:::.encode_data(data,schema),1L,1,100,PACKAGE="ReSCIA")
  assert_conditional(any(limited$group<0L)&&length(limited$rules)==1L,"conditional group capacity is enforced")
  bad <- data;bad$F[1L] <- "bad"
  check <- ReSCIA:::.conditional_localize(model,bad,rep(TRUE,4L),c(F=1,A=1),
    cl,control,20L,"native",1L,list(time_limit=5),FALSE,"invalid")
  assert_conditional(check$localization$diagnostics$status[1L]=="infeasible"&&
    check$localization$diagnostics$reason[1L]=="immutable_out_of_domain", "invalid immutable context is explicit")
  timed_control <- control;timed_control$conditional_stage_time_limit <- 1e-12
  timed <- ReSCIA:::.conditional_localize(model,data,rep(TRUE,4L),c(F=1,A=1),
    cl,timed_control,20L,"native",1L,list(time_limit=5),FALSE,"limited")
  assert_conditional(!timed$summary$complete&&all(timed$localization$diagnostics$status[c(1L,2L,4L)]=="unknown"),
    "incomplete conditional derivation cannot produce a correction witness")
  small <- scia_schema(list(A=c("0","1"),B=c("0","1"),C=c("0","1")))
  two_rules <- scia_compile(small,c("A(1) B(1)","A(0) C(0)"),simplify=FALSE)
  small_data <- data.frame(A="1",B="1",C="0")
  no_cache <- control;no_cache$conditional_cache_max_edits <- 1L
  excluded <- ReSCIA:::.conditional_localize(two_rules,small_data,TRUE,c(A=1,B=1,C=1),
    cl,no_cache,20L,"native",1L,list(time_limit=5),FALSE,"empty_cache")
  assert_conditional(excluded$summary$groups==0L&&excluded$summary$limited_rows==1L&&
    excluded$localization$diagnostics$status=="unknown","a fully capacity-limited cache remains safe and unresolved")
}
test_conditional_models()

schema <- scia_schema(stats::setNames(rep(list(c("0","1")),4L),c("A","B","C","D")))
model <- scia_compile(schema,c("A(1) B(1)","B(1) C(1)","C(1) D(1)"))
data <- expand.grid(schema$domains,stringsAsFactors=FALSE);data$ID <- seq_len(nrow(data))
result <- scia_run_hierarchical(model,data,workers=2L,method="native",verbose=FALSE,
  hierarchy_control=list(target_size=2L,max_bag_size=3L),seed=1731L,max_donations=2)
assert_conditional(result$after$n_invalid==0L,"conditional hierarchy completes a finite chain")
assert_conditional(!result$derivation_complete&&!result$all_partition_derivations_complete&&
  result$all_accepted_conditional_derivations_complete,"conditional and unconditional closure flags remain separate")
assert_conditional(all(result$diagnostics$conditional_derivation_complete[result$after$valid]),
  "every accepted proposal has complete conditional derivations")
assert_conditional(length(result$donor_ids)==nrow(data)&&length(result$forced_variables)==nrow(data),
  "empty donation or forcing lists never remove record positions")
assert_conditional(max(result$donor_usage)<=2L&&identical(result$data$ID,data$ID),
  "shared donation limits and external fields survive conditional editing")
assert_conditional(result$global_derivation_model$parallel_derivation$reason=="not_requested"&&
  result$global_derivation_model$parallel_derivation$elapsed==0,"direct hierarchical entry skips global derivation")

partial <- suppressWarnings(scia_derive(model,time_limit=1e-12))
previous <- partial$generation$elapsed
partial$parallel_derivation <- list(original_model=model,reason="time_limit",elapsed=619.3,
  complete=FALSE,created=49420,audit=data.frame())
resumed <- scia_run_hierarchical(partial,data,workers=2L,method="native",verbose=FALSE,
  hierarchy_control=list(target_size=2L,max_bag_size=3L))
assert_conditional(resumed$global_derivation_model$parallel_derivation$elapsed==619.3,
  "resumption keeps the previous global state without repeating its search")
assert_conditional(resumed$after$n_invalid==0L,"hierarchy can start from an incomplete saved global model")
audited <- scia_run_hierarchical(model,data,workers=2L,method="native",verbose=FALSE,
  hierarchy_control=list(target_size=2L,max_bag_size=3L,certify_global=TRUE))
assert_conditional(all(audited$diagnostics$certified),"a separate global audit can certify a conditional proposal")
limited <- scia_run_hierarchical(model,data,workers=2L,method="native",verbose=FALSE,
  hierarchy_control=list(target_size=2L,max_bag_size=3L,conditional_stage_time_limit=1e-12))
assert_conditional(identical(limited$data,data)&&limited$after$n_valid==limited$before$n_valid,
  "conditional limits preserve original records rather than committing unproved partial repairs")
assert_conditional(!limited$all_required_conditional_derivations_complete,
  "limited conditional groups remain explicitly incomplete")
unconditional <- scia_run_hierarchical(model,data,workers=2L,method="native",verbose=FALSE,
  hierarchy_control=list(derivation_mode="unconditional",target_size=2L,max_bag_size=3L))
assert_conditional(unconditional$after$n_invalid==0L&&length(unconditional$forced_variables)==nrow(data),
  "unconditional hierarchy also preserves empty per-record event lists")
assert_conditional(foreach::getDoParWorkers()==1L,"conditional pipeline closes its workers")
cat("Conditional regression:",conditional_checks,"checks passed.\n")
