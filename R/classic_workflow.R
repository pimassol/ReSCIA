scia_run_classic <- function(model,data=NULL,algorithm=c("exact_cover","legacy_greedy"),
                              derivation=c("optimized","reference"),workers=6L,
                              derivation_time_limit=600,max_edits=100000L,
                              max_created=200000L,on_incomplete=c("partition","stop"),
                              partition_control=list(),degenerate=c("stop","domain"),
                              checkpoint=NULL,verbose=TRUE,
                              start=c("auto","partition"),...) {
  algorithm<-match.arg(algorithm);derivation<-match.arg(derivation)
  start<-match.arg(start)
  on_incomplete<-match.arg(on_incomplete);degenerate<-match.arg(degenerate)
  params<-list()
  if(is.character(model)&&length(model)==1L)model<-scia_read_project(model)
  if(inherits(model,"scia_project")) {
    if(is.null(data))data<-model$data
    params<-model$parameters;params$statistics<-NULL;model<-model$model
  }
  .assert_model(model);if(is.null(data)||!nrow(data))stop("Supply nonempty input data.")
  origin<-model
  if(!is.null(model$parallel_derivation$original_model))origin<-model$parallel_derivation$original_model
  args<-utils::modifyList(params,list(...))
  if(any(names(args)%in%c("model","data","localization","algorithm","workers","verbose")))stop("Reserved workflow argument.")
  if(start=="partition") {
    complete<-model;complete$complete<-FALSE
    complete$parallel_derivation<-list(original_model=origin,complete=FALSE,
      reason="global_derivation_explicitly_skipped",elapsed=0,created=length(model$rules))
    if(verbose)message("Global derivation skipped: preparing supported classical partitions directly.")
    .save_derivation_checkpoint(list(format="ReSCIA-classic-1",model=complete,
      original_model=origin,complete=FALSE,method=derivation),checkpoint)
  } else complete<-if(isTRUE(model$complete))model else scia_derive_classic(model,
      method=derivation,workers=workers,time_limit=derivation_time_limit,max_edits=max_edits,
      max_created=max_created,checkpoint=checkpoint,degenerate=degenerate,verbose=verbose)
  if(!complete$complete) {
    if(on_incomplete=="stop")return(structure(list(status="derivation_incomplete",model=complete,
      reason=complete$parallel_derivation$reason,checkpoint=checkpoint,editing_started=FALSE),class="scia_derivation_incomplete"))
    return(.fh_partition_run(origin,data,complete,algorithm,derivation,workers,
      partition_control,degenerate,checkpoint,verbose,args))
  }
  .fh_require_complete(complete)
  if(verbose)message("CLASSICAL FH: complete edits -> variable covering -> SCIA imputation")
  result<-do.call(scia_impute_classic,c(list(model=complete,data=data,
    algorithm=algorithm,workers=workers,verbose=verbose),args))
  check<-scia_check(origin,result$data)
  if(!identical(check$valid,result$after$valid))stop("Original and complete edits disagree.")
  if(!is.null(origin$explicit_edits)) {
    explicit<-scia_compile(origin$schema,origin$explicit_edits,simplify=FALSE)
    if(!identical(scia_check(explicit,result$data)$valid,check$valid))stop("Original explicit edits disagree.")
  }
  result$original_check<-check;result$parameters$workers<-workers
  result$global_derivation_model<-complete
  result
}
.fh_partition_run <- function(origin,data,global,algorithm,derivation,workers,
                              control,degenerate,checkpoint,verbose,args) {
  state<-scia_prepare_partitions(origin,control=control,workers=workers,
    derivation=derivation,degenerate=degenerate,
    checkpoint=if(is.null(checkpoint))NULL else paste0(checkpoint,".partitions.rds"),
    verbose=verbose)
  state$global_model<-global
  control<-state$controls;plan<-state$plan;models<-state$models
  if(!is.null(checkpoint)).save_derivation_checkpoint(state,paste0(checkpoint,".partitions.rds"))
  if(state$status!="ready")return(structure(list(model=global,
    reason=state$reason,checkpoint=checkpoint,
    editing_started=FALSE,hierarchy=state),class="scia_derivation_incomplete"))
  if(verbose) {
    print(plan)
    message("All local FH closures and symbolic backward supports are verified. Scope: ",
      control$closure_scope,". Editing may start.")
  }
  s<-origin$schema;vars<-s$variables;input<-.data_codes(data,s);out<-input
  before<-scia_check(origin,input);active<-!before$valid;n<-nrow(input)
  donors<-args$donors;if(is.null(donors))donors<-input[before$valid,,drop=FALSE]
  donors<-.data_codes(donors,s)
  if(nrow(donors)&&!all(scia_check(origin,donors)$valid))stop("Global donors violate original edits.")
  used<-if(is.null(args$donor_usage))numeric(nrow(donors)) else args$donor_usage
  initial_used<-used;events<-forced_variables<-vector("list",n)
  local_certified<-rep(TRUE,n);forced<-integer(n);failed_partition<-rep(NA_character_,n)
  local_reports<-vector("list",length(models));weights<-.named_parameter(args$weights,vars,1,"weights")
  for(k in seq_along(models)) {
    rows<-which(active);if(!length(rows))break
    m<-models[[k]];bagvars<-m$schema$variables
    if(verbose)message("CLASSICAL FH partition ",plan$table$partition[k],": ",length(rows)," records")
    a<-args;a$weights<-weights[bagvars];a$donors<-donors[,bagvars,drop=FALSE];a$donor_usage<-used
    a$frequency_data<-input[,bagvars,drop=FALSE]
    if(length(a$marginal_weights))a$marginal_weights<-a$marginal_weights[intersect(names(a$marginal_weights),bagvars)]
    if(length(a$pesi_adjustments))a$pesi_adjustments<-Filter(function(x)x$variable%in%bagvars,a$pesi_adjustments)
    block<-do.call(scia_impute_classic,c(list(model=m,data=out[rows,bagvars,drop=FALSE],
      algorithm=algorithm,workers=workers,verbose=FALSE),a))
    used<-block$donor_usage;good<-which(block$after$valid);bad<-which(!block$after$valid)
    owned<-vars[plan$owned[[k]]]
    for(v in owned)out[[v]][rows[good]]<-block$data[[v]][good]
    for(j in good) {
      row<-rows[j];events[row]<-list(c(events[[row]],block$donor_ids[[j]]))
      forced_variables[row]<-list(c(forced_variables[[row]],block$forced_variables[[j]]))
      forced[row]<-forced[row]+block$diagnostics$forced[j]
      local_certified[row]<-local_certified[row]&&block$diagnostics$certified[j]
    }
    if(length(bad)) {
      rr<-rows[bad];ids<-unlist(events[rr],use.names=FALSE)
      if(length(ids))used<-used-tabulate(ids,nbins=nrow(donors))
      for(v in vars)out[[v]][rr]<-input[[v]][rr]
      events[rr]<-vector("list",length(rr));forced_variables[rr]<-vector("list",length(rr))
      forced[rr]<-0L;local_certified[rr]<-FALSE;active[rr]<-FALSE
      failed_partition[rr]<-plan$table$partition[k]
    }
    local_reports[[k]]<-block$diagnostics
    if(!is.null(checkpoint)).save_derivation_checkpoint(c(state,list(last_partition=k,
      candidate=out,active=active,donor_usage=used)),paste0(checkpoint,".partitions.rds"))
  }
  if(any(used<initial_used))stop("Internal error: donor rollback underflow.")
  after<-scia_check(origin,out)
  if(any(active & !after$valid))stop("Internal error: final partition proposal violates original edits.")
  if(!is.null(origin$explicit_edits)) {
    explicit<-scia_compile(s,origin$explicit_edits,simplify=FALSE)
    if(!identical(scia_check(explicit,out)$valid,after$valid))stop("Original explicit edits disagree.")
  }
  delta<-vapply(vars,function(v)input[[v]]!=out[[v]],logical(n));if(is.null(dim(delta)))delta<-matrix(delta,nrow=n)
  changes<-as.integer(rowSums(delta));cost<-as.vector(delta%*%weights)
  level<-vapply(seq_len(n),function(i)as.integer(max(c(0L,s$fixity[delta[i,]]))),integer(1))
  diagnostics<-data.frame(record=seq_len(n),status=ifelse(before$valid,"optimal",ifelse(after$valid,"feasible","unknown")),
    reason=ifelse(before$valid,"already_valid",ifelse(after$valid,"classical_partition_proposal","partition_failed")),
    cost=ifelse(after$valid,cost,NA_real_),lower_bound=0,n_changed=changes,fixity_level=level,
    elapsed=0,cached=FALSE,imputation=ifelse(before$valid,"unchanged",ifelse(after$valid,"classical_partitioned","unresolved")),
    corrected=after$valid,forced=forced,uniform_fallback=0L,actual_changes=changes,
    actual_cost=ifelse(after$valid,cost,NA_real_),certified=before$valid,
    local_cost_certified=after$valid & local_certified,failed_partition=failed_partition,
    global_optimal_cost=ifelse(before$valid,0,NA_real_),stringsAsFactors=FALSE)
  global_audit<-NULL
  if(isTRUE(control$certify_global)) {
    if(verbose)message("Separate global completion audit; this does not change the partition correction.")
    audit_args<-args[intersect(names(args),c("time_limit","max_nodes"))]
    global_audit<-do.call(scia_localize_parallel,c(list(model=origin,data=input,
      workers=workers,method="native",weights=weights),audit_args))
    g<-global_audit$diagnostics;proven<-g$status=="optimal"
    diagnostics$certified<-after$valid & proven & is.finite(g$cost) & abs(cost-g$cost)<=1e-8 & level<=g$fixity_level
    diagnostics$global_optimal_cost[proven]<-g$cost[proven]
    diagnostics$lower_bound<-g$lower_bound
  }
  result_data<-data;for(v in vars)result_data[[v]]<-out[[v]]
  structure(list(data=result_data,original=data,model=origin,before=before,after=after,
    original_check=after,diagnostics=diagnostics,donor_usage=used,donor_ids=events,
    forced_variables=forced_variables,derivation_complete=FALSE,global_derivation_model=global,
    all_partition_derivations_complete=TRUE,
    all_full_partition_derivations_complete=isTRUE(state$full_local_closures_complete),
    partition_closure_scope=control$closure_scope,separator_guards_complete=TRUE,
    hierarchy=c(state,list(local_diagnostics=local_reports)),
    workflow="fellegi_holt_supported_unconditional_partitions",global_audit=global_audit,
    parameters=c(args,list(algorithm=algorithm,workers=workers,derivation=derivation))),
    class=c("scia_classic_partition_result","scia_result"))
}
print.scia_classic_partition_result <- function(x,...) {
  cat("SCIA classical FH correction in partitions\n")
  cat("Global edit closure: FALSE\nLocal FH derivations complete for all mutable fields: TRUE\n")
  cat("Full local closures including fixed-parameter elimination:",
    isTRUE(x$all_full_partition_derivations_complete),"\n")
  cat("Backward separator support complete:",isTRUE(x$separator_guards_complete),"\n")
  cat("Localisation:",x$parameters$algorithm,"\n")
  cat("Locally cost-certified records:",sum(x$diagnostics$local_cost_certified),"\n")
  print(scia_report(x)$summary,row.names=FALSE);invisible(x)
}
