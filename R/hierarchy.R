# Owned variable sets are disjoint. Separator variables are carried in every
# intervening bag; every original edit is assigned exactly once, in full.
scia_partition_hierarchy <- function(model, target_size = 20L,
                                      max_bag_size = 40L, max_separator = Inf,
                                      prefer_single = TRUE, single_only = FALSE,
                                      order = NULL) {
  .assert_model(model);s <- model$schema;p <- length(s$variables)
  sizes <- c(target_size,max_bag_size,max_separator)
  if(length(sizes)!=3L||anyNA(sizes)||any(sizes[1:2]<1)||max_separator<0||
     any(!is.finite(sizes[1:2]))||any(sizes!=floor(sizes)))stop("Invalid partition sizes.")
  if(is.null(order))order <- s$variables
  if(!is.character(order)||length(order)!=p||anyDuplicated(order)||!setequal(order,s$variables))
    stop("order must contain every schema variable exactly once.")
  ordered <- match(order,s$variables)
  adjacency <- matrix(FALSE,p,p)
  for(r in model$rules)adjacency[r$vars,r$vars] <- TRUE
  diag(adjacency) <- FALSE
  frontier <- vector("list",p+1L)
  frontier[[1L]] <- frontier[[p+1L]] <- integer()
  if(p>1L)for(cut in seq_len(p-1L)) {
    past <- ordered[seq_len(cut)];future <- ordered[(cut+1L):p]
    frontier[[cut+1L]] <- past[rowSums(adjacency[past,future,drop=FALSE])>0L]
  }
  context_for <- function(logical_bag) {
    refs <- unname(s$match[logical_bag]);refs <- refs[nzchar(refs)]
    setdiff(match(unique(c(s$keys,refs)),s$variables),logical_bag)
  }
  choose_cuts <- function(limit) {
    best <- rep(Inf,p+1L);previous <- rep(NA_integer_,p+1L);best[1L] <- 0
    for(start in 0:(p-1L)) {
      if(!is.finite(best[start+1L]))next
      incoming <- frontier[[start+1L]]
      for(end in seq.int(start+1L,min(p,start+target_size,start+max_bag_size))) {
        outgoing <- frontier[[end+1L]]
        if(length(outgoing)>limit)next
        if(limit==1&&length(incoming)&&identical(incoming,outgoing))next
        owned <- ordered[seq.int(start+1L,end)]
        bag <- unique(c(incoming,owned));context <- context_for(bag)
        if(length(bag)+length(context)>max_bag_size)next
        cost <- best[start+1L]+1+((length(owned)-target_size)/target_size)^2+
          0.02*length(outgoing)^2+0.01*sum(log1p(s$sizes[outgoing]))
        if(cost<best[end+1L]){best[end+1L]<-cost;previous[end+1L]<-start}
      }
    }
    if(!is.finite(best[p+1L]))return(NULL)
    cuts <- integer();at <- p
    while(at>0L){cuts<-c(at,cuts);at<-previous[at+1L]}
    cuts
  }
  cuts <- if(isTRUE(prefer_single)||isTRUE(single_only))choose_cuts(min(1L,max_separator)) else NULL
  if(is.null(cuts)&&!isTRUE(single_only))cuts <- choose_cuts(max_separator)
  if(is.null(cuts))return(structure(list(status="unavailable",
    reason=if(single_only)"no_single_separator_chain_within_limits" else "no_partition_within_limits",
    controls=list(target_size=target_size,max_bag_size=max_bag_size,max_separator=max_separator,
      prefer_single=prefer_single,single_only=single_only,order=order)),class="scia_partition_hierarchy"))
  starts <- c(0L,utils::head(cuts,-1L));k <- length(cuts)
  owned <- lapply(seq_len(k),function(i)ordered[seq.int(starts[i]+1L,cuts[i])])
  incoming <- lapply(starts,function(cut)frontier[[cut+1L]])
  outgoing <- lapply(cuts,function(cut)frontier[[cut+1L]])
  logical_bags <- Map(function(a,b)unique(c(a,b)),incoming,owned)
  contexts <- lapply(logical_bags,context_for)
  bags <- Map(function(a,b)unique(c(a,b)),logical_bags,contexts)
  owner <- integer(p);for(i in seq_len(k))owner[owned[[i]]] <- i
  rule_partition <- vapply(model$rules,function(r)if(length(r$vars))max(owner[r$vars]) else 1L,integer(1))
  covered <- vapply(seq_along(model$rules),function(j)
    all(model$rules[[j]]$vars%in%bags[[rule_partition[j]]]),logical(1))
  if(!all(covered)||any(owner==0L)||anyDuplicated(unlist(owned)))
    stop("Internal error: invalid partition coverage.")
  # Verify the running-intersection property on logical variables independently
  # of the planner; nonlocal context fields are read-only donor metadata.
  for(v in seq_len(p)) {
    at <- which(vapply(logical_bags,function(b)v%in%b,logical(1)))
    if(length(at)>1L&&any(diff(at)!=1L))stop("Internal error: disconnected variable occurrences.")
  }
  label <- function(ids)paste(s$variables[ids],collapse=" ")
  counts <- tabulate(rule_partition,nbins=k)
  table <- data.frame(partition=sprintf("P%02d",seq_len(k)),owned=lengths(owned),
    bag_size=lengths(bags),edits=counts,
    start=vapply(incoming,label,character(1)),end=vapply(outgoing,label,character(1)),
    owned_variables=vapply(owned,label,character(1)),
    context_variables=vapply(contexts,label,character(1)),stringsAsFactors=FALSE)
  repeats <- vapply(seq_len(p),function(v)sum(vapply(logical_bags,function(b)v%in%b,logical(1))),integer(1))
  single <- all(lengths(incoming)<=1L)&&all(repeats<=2L)
  structure(list(status="ready",reason="complete_rule_coverage",table=table,
    owned=owned,bags=bags,logical_bags=logical_bags,incoming=incoming,outgoing=outgoing,
    contexts=contexts,owner=owner,rule_partition=rule_partition,
    single_separator_chain=single,context_overlap=any(lengths(contexts)>0L),
    rules_covered=sum(covered),rules_total=length(covered),
    controls=list(target_size=target_size,max_bag_size=max_bag_size,max_separator=max_separator,
      prefer_single=prefer_single,single_only=single_only,order=order)),class="scia_partition_hierarchy")
}
print.scia_partition_hierarchy <- function(x,...) {
  cat("ReSCIA hierarchy:",if(isFALSE(x$validated))"structural proposal, not accepted" else x$status,"\n")
  if(x$status=="ready") {
    cat("Single-separator chain:",x$single_separator_chain,
      "; original edits covered:",x$rules_covered,"/",x$rules_total,"\n")
    if(isTRUE(x$context_overlap))cat("Additional read-only donor context is shared across blocks.\n")
    shown <- x$table[,c("partition","owned","bag_size","edits")]
    shown$incoming <- lengths(x$incoming);shown$outgoing <- lengths(x$outgoing)
    print(shown,row.names=FALSE)
  } else cat("Reason:",x$reason,"\n")
  invisible(x)
}
.hierarchy_model <- function(model,plan,i) {
  s <- model$schema;bag <- plan$bags[[i]];vars <- s$variables[bag]
  fixity <- s$fixity[bag];fixity[!bag%in%plan$owned[[i]]] <- 9L
  mt <- s$match[bag];mt[!mt%in%c("",vars)] <- ""
  schema <- scia_schema(s$domains[bag],position=if(is.null(s$position))NULL else s$position[bag],
    width=if(is.null(s$width))NULL else s$width[bag],fixity=fixity,
    keys=intersect(s$keys,vars),match=mt,marginal=intersect(s$marginal,vars))
  rules <- model$rules[plan$rule_partition==i]
  edits <- lapply(rules,.decode_edit,schema=s)
  scia_compile(schema,edits,simplify=FALSE)
}
.derive_hierarchy_job <- function(job) {
  m <- job$model;start <- proc.time()[[3]]
  if(length(m$rules)>min(job$max_edits,job$max_created)) {
    m$complete <- FALSE
    m$generation <- list(reason="input_exceeds_limit",created=length(m$rules),elapsed=0)
    return(m)
  }
  z <- .Call("rscia_derive_subset",m$rules,as.integer(m$schema$sizes),
    as.integer(seq_along(m$schema$variables)),as.double(job$max_edits),Inf,
    as.double(job$seconds),as.double(job$max_created),PACKAGE="ReSCIA")
  m <- .update_parallel_model(m,z);m$complete <- isTRUE(z$complete)
  m$generation$elapsed <- proc.time()[[3]]-start
  m
}
.hierarchy_controls <- function(control,seconds,max_edits,max_created) {
  defaults <- list(target_size=20L,max_bag_size=40L,max_separator=Inf,
    prefer_single=TRUE,single_only=FALSE,order=NULL,
    derivation_time_limit=min(120,seconds),max_edits=max_edits,max_created=max_created,
    max_refinements=2L,certify_global=FALSE,derivation_mode="unconditional",
    conditional_stage_time_limit=120,conditional_model_time_limit=15,
    max_conditional_groups=2000L,conditional_cache_max_edits=50000L,
    conditional_on_limit="unresolved")
  if(!is.list(control)||(length(control)&&(is.null(names(control))||any(!nzchar(names(control)))||
     anyDuplicated(names(control))))||any(!names(control)%in%names(defaults)))stop("Unknown hierarchy control.")
  out <- utils::modifyList(defaults,control,keep.null=TRUE)
  numbers <- unlist(out[c("derivation_time_limit","max_edits","max_created")])
  if(length(numbers)!=3L||anyNA(numbers)||any(numbers<=0))stop("Invalid hierarchy derivation limits.")
  if(length(out$max_refinements)!=1L||is.na(out$max_refinements)||out$max_refinements<0||
     out$max_refinements!=floor(out$max_refinements))stop("Invalid max_refinements.")
  for(v in c("prefer_single","single_only","certify_global"))if(length(out[[v]])!=1L||
    !is.logical(out[[v]])||is.na(out[[v]]))stop("Hierarchy flags must be TRUE or FALSE.")
  out$derivation_mode <- match.arg(out$derivation_mode,c("unconditional","conditional"))
  out$conditional_on_limit <- match.arg(out$conditional_on_limit,c("unresolved","stop"))
  for(v in c("conditional_stage_time_limit","conditional_model_time_limit",
             "max_conditional_groups","conditional_cache_max_edits"))
    if(length(out[[v]])!=1L||is.na(out[[v]])||!is.finite(out[[v]])||out[[v]]<=0)
      stop("Conditional resource limits must be finite positive scalars.")
  for(v in c("max_conditional_groups","conditional_cache_max_edits"))
    if(out[[v]]!=floor(out[[v]]))stop("Conditional count limits must be integers.")
  out
}
.hierarchy_block_args <- function(args,model,weights,donors,usage,seed) {
  vars <- model$schema$variables
  out <- args
  out$weights <- weights[vars];out$donors <- donors[,vars,drop=FALSE]
  out$donor_usage <- usage;out$seed <- seed
  if(!is.null(out$marginal_weights))out$marginal_weights <- out$marginal_weights[
    intersect(names(out$marginal_weights),vars)]
  if(!is.null(out$pesi_adjustments))out$pesi_adjustments <- Filter(
    function(a)a$variable%in%vars,out$pesi_adjustments)
  out
}

.run_hierarchy <- function(origin,data,global_model,cluster,args,control,chunk_size,
                           method,verbose,checkpoint,seconds,max_edits,max_created) {
  control <- .hierarchy_controls(control,seconds,max_edits,max_created)
  job <- NULL
  hierarchy_file <- if(is.null(checkpoint))NULL else paste0(checkpoint,".hierarchy.rds")
  attempts <- list();plan <- NULL;models <- list();derivation <- data.frame()
  conditional <- identical(control$derivation_mode,"conditional")
  conditional_audits <- conditional_models <- list()
  save_state <- function(phase,extra=list()) {
    state <- c(list(format="ReSCIA-hierarchy-2",phase=phase,global_complete=FALSE,
      global_model=global_model,plan=plan,models=models,derivation=derivation,
      attempts=attempts,controls=control,conditional_audits=conditional_audits,
      conditional_models=conditional_models),extra)
    .save_derivation_checkpoint(state,hierarchy_file)
  }
  incomplete <- function(reason) {
    save_state(reason)
    structure(list(status="hierarchy_incomplete",reason=reason,model=global_model,
      checkpoint=checkpoint,hierarchy=list(plan=plan,models=models,derivation=derivation,
        attempts=attempts,checkpoint=hierarchy_file,controls=control)),
      class=c("scia_hierarchy_incomplete","scia_derivation_incomplete"))
  }
  for(attempt in if(conditional)0L else 0:control$max_refinements) {
    target <- max(1L,min(as.integer(floor(control$target_size/2^attempt)),floor(length(origin$schema$variables)/2)))
    plan <- scia_partition_hierarchy(origin,target_size=target,
      max_bag_size=control$max_bag_size,
      max_separator=control$max_separator,prefer_single=control$prefer_single,
      single_only=control$single_only,order=control$order)
    if(plan$status!="ready") {
      models <- list();derivation <- data.frame()
      return(incomplete(plan$reason))
    }
    if(length(plan$bags)<2L)return(incomplete("no_nontrivial_partition_within_limits"))
    if(verbose)print(plan)
    if(conditional) {
      models <- lapply(seq_along(plan$bags),function(i).hierarchy_model(origin,plan,i))
      derivation <- data.frame(partition=plan$table$partition,complete=FALSE,
        reason="conditional_derivation_pending",active_edits=lengths(lapply(models,`[[`,"rules")),
        created=0,seconds=0,conditional_groups=0L,conditional_groups_complete=0L,
        conditional_complete=FALSE,conditional_limited_rows=0L,raw_contexts=0L,
        conditional_max_active_edits=0L,conditional_total_created=0,stringsAsFactors=FALSE)
      attempts[[1L]] <- list(target_size=target,plan=plan,derivation=derivation)
      save_state("conditional_plan")
      break
    }
    jobs <- lapply(seq_along(plan$bags),function(i)list(model=.hierarchy_model(origin,plan,i),
      max_edits=control$max_edits,max_created=control$max_created,seconds=control$derivation_time_limit))
    models <- foreach(job=jobs,.packages="ReSCIA",.inorder=TRUE,
      .options.snow=list(preschedule=FALSE)) %dopar% {
        utils::getFromNamespace(".derive_hierarchy_job","ReSCIA")(job)
      }
    derivation <- data.frame(partition=plan$table$partition,
      complete=vapply(models,function(m)isTRUE(m$complete),logical(1)),
      reason=vapply(models,function(m)m$generation$reason,character(1)),
      active_edits=lengths(lapply(models,`[[`,"rules")),
      created=vapply(models,function(m)as.double(m$generation$created),numeric(1)),
      seconds=vapply(models,function(m)as.double(m$generation$elapsed),numeric(1)),stringsAsFactors=FALSE)
    attempts[[length(attempts)+1L]] <- list(target_size=target,plan=plan,derivation=derivation)
    save_state("local_derivation")
    if(all(derivation$complete))break
    if(verbose)message("Local derivation incomplete; refining the variable groups.")
  }
  if(!conditional&&!all(derivation$complete))return(incomplete("partition_derivation_incomplete"))
  s <- origin$schema;vars <- s$variables
  input <- .data_codes(data,s);if(!is.data.frame(data))data <- input
  candidate <- data;for(v in vars)candidate[[v]] <- input[[v]]
  before <- scia_check(origin,input);active <- !before$valid;n <- nrow(input)
  weights <- as.double(.named_parameter(args$weights,vars,1,"weights"));names(weights) <- vars
  if(anyNA(weights)||any(!is.finite(weights)|weights<=0))stop("Invalid change weights.")
  donors <- args$donors
  if(is.null(donors))donors <- input[before$valid,,drop=FALSE]
  donors <- .data_codes(donors,s)
  if(nrow(donors)&&!all(scia_check(origin,donors)$valid))stop("Hierarchical donors must satisfy all original edits.")
  used <- if(is.null(args$donor_usage))integer(nrow(donors)) else args$donor_usage
  initial_used <- used
  donation_events <- vector("list",n);forced <- uniform <- integer(n)
  forced_variables <- vector("list",n);local_diagnostics <- vector("list",length(models))
  failure_partition <- rep(NA_character_,n);elapsed <- numeric(n)
  failure_reason <- rep(NA_character_,n);local_certified <- rep(TRUE,n)
  base_seed <- if(is.null(args$seed))1L else args$seed
  for(i in seq_along(models)) {
    m <- models[[i]];bagvars <- m$schema$variables
    if(verbose)message("Hierarchical correction: ",plan$table$partition[i],"; active records ",sum(active))
    loc_args <- args[intersect(names(args),c("time_limit","max_nodes"))]
    if(conditional) {
      conditioned <- .conditional_localize(m,candidate[,bagvars,drop=FALSE],active,
        weights[bagvars],cluster,control,chunk_size,method,base_seed,loc_args,
        verbose,plan$table$partition[i])
      loc <- conditioned$localization
      conditional_audits[[i]] <- conditioned$audit;conditional_models[[i]] <- conditioned$models
      derivation$reason[i] <- if(conditioned$summary$complete)"conditional_complete" else "conditional_limits"
      derivation$conditional_groups[i] <- conditioned$summary$groups
      derivation$conditional_groups_complete[i] <- sum(conditioned$audit$complete)
      derivation$conditional_complete[i] <- conditioned$summary$complete
      derivation$conditional_limited_rows[i] <- conditioned$summary$limited_rows
      derivation$raw_contexts[i] <- conditioned$summary$contexts
      derivation$conditional_max_active_edits[i] <- max(c(0L,conditioned$audit$active_edits))
      derivation$conditional_total_created[i] <- sum(conditioned$audit$created)
      derivation$seconds[i] <- conditioned$summary$seconds
    } else loc <- do.call(scia_localize_parallel,c(list(model=m,data=candidate[,bagvars,drop=FALSE],
      weights=weights[bagvars],workers=length(cluster),chunk_size=chunk_size,
      method=method,cluster=cluster,seed=base_seed),loc_args))
    # Previously failed records are not repaired independently in later blocks.
    for(row in which(!active & !before$valid)) {
      loc$details[[row]]$status <- "unknown";loc$details[[row]]$witness <- NULL
      loc$diagnostics$status[row] <- "unknown";loc$diagnostics$reason[row] <- "earlier_partition_failed"
    }
    impute_args <- .hierarchy_block_args(args,m,weights,donors,used,base_seed)
    block <- do.call(scia_impute,c(list(model=m,data=candidate[,bagvars,drop=FALSE],
      localization=loc,method=method),impute_args))
    used <- block$donor_usage
    success <- which(active & block$after$valid);failed <- which(active & !block$after$valid)
    local_certified[success] <- local_certified[success] & block$diagnostics$certified[success]
    ownedvars <- vars[plan$owned[[i]]]
    for(v in ownedvars)candidate[[v]][success] <- block$data[[v]][success]
    for(row in success) {
      donation_events[row] <- list(c(donation_events[[row]],block$donor_ids[[row]]))
      forced_variables[row] <- list(c(forced_variables[[row]],block$forced_variables[[row]]))
    }
    forced[success] <- forced[success]+block$diagnostics$forced[success]
    uniform[success] <- uniform[success]+block$diagnostics$uniform_fallback[success]
    elapsed <- elapsed+block$diagnostics$elapsed
    if(length(failed)) {
      ids <- unlist(donation_events[failed],use.names=FALSE)
      if(length(ids))used <- used-tabulate(ids,nbins=nrow(donors))
      donation_events[failed] <- vector("list",length(failed))
      forced_variables[failed] <- vector("list",length(failed))
      forced[failed] <- uniform[failed] <- 0L
      for(v in vars)candidate[[v]][failed] <- input[[v]][failed]
      active[failed] <- FALSE;failure_partition[failed] <- plan$table$partition[i]
      failure_reason[failed] <- block$diagnostics$reason[failed];local_certified[failed] <- FALSE
    }
    local_diagnostics[[i]] <- block$diagnostics
    save_state("correction",list(last_partition=i,candidate=candidate,active=active,
      donor_usage=used,diagnostics=local_diagnostics))
  }
  out <- data;for(v in vars)out[[v]] <- input[[v]]
  for(v in vars)out[[v]][active] <- candidate[[v]][active]
  after <- scia_check(origin,out)
  if(any(active & !after$valid))stop("Internal error: hierarchical proposal fails an original edit.")
  explicit_after <- NULL
  if(!is.null(origin$explicit_edits)) {
    explicit_model <- scia_compile(s,origin$explicit_edits,simplify=FALSE)
    explicit_after <- scia_check(explicit_model,out)
    if(!identical(explicit_after$valid,after$valid))
      stop("Internal error: final validation disagrees with the original explicit edits.")
  }
  delta <- vapply(vars,function(v)input[[v]]!=out[[v]],logical(n))
  if(is.null(dim(delta)))delta <- matrix(delta,nrow=n)
  actual_cost <- as.vector(delta%*%weights);changes <- as.integer(rowSums(delta))
  levels <- vapply(seq_len(n),function(row)as.integer(max(c(0L,s$fixity[delta[row,]]))),integer(1))
  diagnostics <- data.frame(record=seq_len(n),status=ifelse(before$valid,"optimal",ifelse(active,"feasible","unknown")),
    reason=ifelse(before$valid,"already_valid",ifelse(active,"hierarchical_proposal","hierarchical_path_failed")),
    cost=ifelse(after$valid,actual_cost,NA_real_),lower_bound=0,n_changed=changes,
    fixity_level=levels,elapsed=elapsed,cached=FALSE,
    imputation=ifelse(before$valid,"unchanged",ifelse(active,"hierarchical","hierarchical_unresolved")),
    corrected=after$valid,forced=forced,uniform_fallback=uniform,actual_changes=changes,
    actual_cost=ifelse(after$valid,actual_cost,NA_real_),certified=before$valid,
    failed_partition=failure_partition,global_optimal_cost=ifelse(before$valid,0,NA_real_),
    failed_reason=failure_reason,local_cost_certified=after$valid & local_certified,
    conditional_derivation_complete=if(conditional)after$valid else NA,
    stringsAsFactors=FALSE)
  if(isTRUE(control$certify_global)) {
    if(verbose)message("Optional global optimality audit of the hierarchical proposal.")
    check_args <- args[intersect(names(args),c("time_limit","max_nodes","seed"))]
    global_loc <- do.call(scia_localize_parallel,c(list(model=origin,data=input,
      workers=length(cluster),chunk_size=chunk_size,method=method,weights=weights,cluster=cluster),check_args))
    proven <- global_loc$diagnostics$status=="optimal"
    optimal_cost <- global_loc$diagnostics$cost
    certified <- after$valid & proven & is.finite(optimal_cost) &
      abs(actual_cost-optimal_cost)<=1e-8 & levels<=global_loc$diagnostics$fixity_level
    diagnostics$certified <- certified
    diagnostics$global_optimal_cost[proven] <- optimal_cost[proven]
    diagnostics$lower_bound <- global_loc$diagnostics$lower_bound
    diagnostics$status[certified] <- "optimal"
    diagnostics$reason[active & certified] <- "globally_proved_hierarchical_optimum"
  }
  encoded_out <- .encode_data(out,s)
  details <- lapply(seq_len(n),function(row)list(status=diagnostics$status[row],
    objective=diagnostics$cost[row],lower_bound=diagnostics$lower_bound[row],
    solution=if(after$valid[row])as.integer(encoded_out[row,]) else integer(),
    changed=which(delta[row,]),level=levels[row],elapsed=elapsed[row],nodes=NA_real_,
    witness=if(after$valid[row])as.list(out[row,vars,drop=FALSE]) else NULL))
  localization <- structure(list(details=details,diagnostics=diagnostics,
    method="hierarchical",weights=weights,variables=vars,observed=.encode_data(input,s),
    schema=s,model_rules=origin$rules),class="scia_localization")
  result_model <- origin;result_model$complete <- FALSE
  result_model$parallel_derivation <- global_model$parallel_derivation
  save_state("finished",list(data=out,diagnostics=diagnostics,donor_usage=used))
  if(any(used<initial_used))stop("Internal error: invalid donor counter rollback.")
  structure(list(data=out,original=data,model=result_model,before=before,after=after,
    localization=localization,diagnostics=diagnostics,donor_usage=used,
    donor_ids=donation_events,forced_variables=forced_variables,original_check=after,
    original_explicit_check=explicit_after,
    derivation_complete=FALSE,global_derivation_model=global_model,
    all_partition_derivations_complete=all(derivation$complete),
    all_required_conditional_derivations_complete=if(conditional)all(derivation$conditional_complete) else NA,
    all_accepted_conditional_derivations_complete=if(conditional)all(diagnostics$conditional_derivation_complete[active]) else NA,
    hierarchy=list(plan=plan,models=models,derivation=derivation,attempts=attempts,
      local_diagnostics=local_diagnostics,conditional_audits=conditional_audits,
      conditional_models=conditional_models,checkpoint=hierarchy_file,controls=control),
    parameters=c(args,list(workers=length(cluster),method=method,on_incomplete="hierarchical",
      global_optimality_checked=isTRUE(control$certify_global)))),
    class=c("scia_hierarchical_result","scia_result"))
}
print.scia_hierarchical_result <- function(x,...) {
  cat("ReSCIA hierarchical proposal\nGlobal edit closure: FALSE\n")
  cat("Local derivation mode:",x$hierarchy$controls$derivation_mode,"\n")
  cat("Unconditional local closures complete:",x$all_partition_derivations_complete,"\n")
  if(identical(x$hierarchy$controls$derivation_mode,"conditional"))
    cat("Conditional closures for accepted corrections complete:",x$all_accepted_conditional_derivations_complete,"\n")
  cat("Locally cost-certified records:",sum(x$diagnostics$local_cost_certified),"\n")
  cat("Global optimality audit:",isTRUE(x$parameters$global_optimality_checked),"\n")
  print(scia_report(x)$summary,row.names=FALSE)
  invisible(x)
}
