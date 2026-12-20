.conditional_template <- function(model,rules) {
  model$rules <- rules
  model$edits <- lapply(rules,.decode_edit,schema=model$schema)
  model$explicit_edits <- model$edits;model$original <- model$edits
  model$generation <- NULL;model$complete <- FALSE
  model$conditioned_variables <- names(model$schema$fixity)[model$schema$fixity==9L]
  model
}
.conditional_empty_localization <- function(model,input,observed,valid) {
  n <- nrow(input)
  details <- lapply(seq_len(n),function(i)list(status=if(valid[i])"optimal" else "unknown",
    objective=if(valid[i])0 else NA_real_,lower_bound=0,solution=integer(),
    changed=integer(),level=0L,witness=NULL,elapsed=0,nodes=0,reason=if(valid[i])"already_valid" else "not_attempted"))
  diagnostics <- data.frame(record=seq_len(n),status=ifelse(valid,"optimal","unknown"),
    reason=ifelse(valid,"already_valid","not_attempted"),cost=ifelse(valid,0,NA_real_),
    lower_bound=0,n_changed=0L,fixity_level=0L,elapsed=0,cached=FALSE,
    conditional_group=NA_integer_,conditional_complete=valid,stringsAsFactors=FALSE)
  structure(list(details=details,diagnostics=diagnostics,method="conditional",
    variables=model$schema$variables,observed=observed,schema=model$schema,
    model_rules=model$rules),class="scia_localization")
}
.derive_conditional_job <- function(job) {
  m <- job$model
  if(!length(m$rules)) {
    m$complete <- TRUE
    m$generation <- list(reason="complete",created=0L,elapsed=0)
    return(m)
  }
  .derive_hierarchy_job(job)
}

.conditional_localize <- function(model,data,active,weights,cluster,control,
                                  chunk_size,method,seed,limits,verbose,label) {
  start <- proc.time()[[3]];job <- NULL
  input <- .data_codes(data,model$schema);observed <- .encode_data(input,model$schema)
  valid <- scia_check(model,input)$valid
  loc <- .conditional_empty_localization(model,input,observed,valid)
  loc$weights <- as.double(weights)
  rows <- which(active & !valid)
  empty_audit <- data.frame(group=integer(),records=integer(),complete=logical(),
    reason=character(),active_edits=integer(),created=double(),seconds=double())
  if(!length(rows))return(list(localization=loc,audit=empty_audit,models=list(),
    summary=list(contexts=0L,groups=0L,complete=TRUE,limited_rows=0L,
      invalid_fixed_rows=0L,seconds=proc.time()[[3]]-start)))
  reduced <- .Call("rscia_condition",model$rules,as.integer(model$schema$sizes),
    observed[rows,,drop=FALSE],as.integer(which(model$schema$fixity==9L)),
    as.double(control$max_conditional_groups),as.double(control$conditional_cache_max_edits),PACKAGE="ReSCIA")
  group <- reduced$group;k <- length(reduced$rules)
  loc$diagnostics$conditional_group[rows] <- group
  for(row in rows[group==0L]) {
    loc$details[[row]]$status <- "infeasible"
    loc$details[[row]]$reason <- "immutable_out_of_domain"
    loc$diagnostics$status[row] <- "infeasible"
    loc$diagnostics$reason[row] <- "immutable_out_of_domain"
  }
  loc$diagnostics$reason[rows[group<0L]] <- "conditional_group_limit"
  models <- vector("list",k)
  audit <- data.frame(group=seq_len(k),records=tabulate(group[group>0L],nbins=k),
    complete=rep(FALSE,k),reason=rep("conditional_stage_time_limit",k),active_edits=integer(k),
    created=numeric(k),seconds=numeric(k),stringsAsFactors=FALSE)
  used_edits <- 0L
  left <- function()control$conditional_stage_time_limit-(proc.time()[[3]]-start)
  batches <- split(seq_len(k),ceiling(seq_len(k)/length(cluster)))
  for(batch in batches) {
    if(left()<=0)break
    jobs <- lapply(batch,function(g)list(model=.conditional_template(model,reduced$rules[[g]]),
      max_edits=control$max_edits,max_created=control$max_created,
      seconds=min(control$conditional_model_time_limit,control$derivation_time_limit,left())))
    answers <- foreach(job=jobs,.packages="ReSCIA",.inorder=TRUE,
      .options.snow=list(preschedule=FALSE)) %dopar% {
        utils::getFromNamespace(".derive_conditional_job","ReSCIA")(job)
      }
    for(j in seq_along(batch)) {
      g <- batch[j];m <- answers[[j]]
      audit$reason[g] <- m$generation$reason
      audit$active_edits[g] <- length(m$rules)
      audit$created[g] <- m$generation$created;audit$seconds[g] <- m$generation$elapsed
      if(isTRUE(m$complete)&&used_edits+length(m$rules)<=control$conditional_cache_max_edits) {
        models[g] <- list(m);audit$complete[g] <- TRUE
        used_edits <- used_edits+length(m$rules)
      } else if(isTRUE(m$complete))audit$reason[g] <- "conditional_cache_limit"
    }
    if(verbose)message("  ",label,": conditional models ",max(batch),"/",k,
      "; complete ",sum(audit$complete),"; seconds ",round(proc.time()[[3]]-start,2))
  }
  if(control$conditional_on_limit=="stop"&&(any(!audit$complete)||any(group<0L)))
    stop("Conditional derivation reached a resource limit; correction stopped before this partition.")
  jobs <- list()
  for(g in which(audit$complete)) {
    selected <- rows[group==g]
    chunks <- split(selected,ceiling(seq_along(selected)/chunk_size))
    for(chunk in chunks)jobs[[length(jobs)+1L]] <- list(model=models[[g]],
      data=input[chunk,,drop=FALSE],rows=chunk,group=g)
  }
  if(length(jobs)) {
    answers <- foreach(job=jobs,.packages="ReSCIA",.inorder=TRUE,
      .options.snow=list(preschedule=FALSE)) %dopar% {
        z <- do.call(ReSCIA::scia_localize,c(list(model=job$model,data=job$data,
          method=method,weights=weights,seed=seed),limits))
        list(rows=job$rows,group=job$group,details=z$details,diagnostics=z$diagnostics)
      }
    for(answer in answers) {
      at <- answer$rows
      loc$details[at] <- answer$details
      for(nm in names(answer$diagnostics))loc$diagnostics[at,nm] <- answer$diagnostics[[nm]]
      loc$diagnostics$record[at] <- at
      loc$diagnostics$conditional_group[at] <- answer$group
      loc$diagnostics$conditional_complete[at] <- TRUE
    }
  }
  for(g in which(!audit$complete))loc$diagnostics$reason[rows[group==g]] <- audit$reason[g]
  found <- rows[loc$diagnostics$status[rows]%in%c("optimal","feasible")]
  if(length(found)) {
    solutions <- do.call(rbind,lapply(loc$details[found],`[[`,"solution"))
    if(!all(.Call("rscia_check",solutions,model$rules,
      as.integer(model$schema$sizes),PACKAGE="ReSCIA")$valid))
      stop("Internal error: a conditional witness violates the original local edits.")
  }
  # Lift the conditional proof back to the original local model. Its feasible
  # set is identical for each record's immutable values. This retains the
  # original donor pool, distances, matching, strata and composite-record checks.
  list(localization=loc,audit=audit,models=models,
    summary=list(contexts=reduced$context_count,groups=k,
      complete=all(audit$complete)&&!any(group<0L),limited_rows=sum(group<0L)+
        sum(audit$records[!audit$complete]),invalid_fixed_rows=sum(group==0L),
      seconds=proc.time()[[3]]-start))
}

scia_run_hierarchical <- function(model, data = NULL, workers = 2L,
                                  hierarchy_control = list(), checkpoint = NULL,
                                  chunk_size = 250L, method = "auto", verbose = TRUE, ...) {
  params <- list()
  if(is.character(model)&&length(model)==1L)model <- scia_read_project(model)
  if(inherits(model,"scia_project")) {
    if(is.null(data))data <- model$data
    params <- model$parameters;params$statistics <- NULL;model <- model$model
  }
  .assert_model(model);if(is.null(data))stop("Supply data, or a project with data.")
  origin <- model
  if(!is.null(model$parallel_derivation$original_model))origin <- model$parallel_derivation$original_model
  if(!nrow(.data_codes(data,origin$schema)))stop("Hierarchical correction requires at least one record.")
  if(length(chunk_size)!=1L||is.na(chunk_size)||chunk_size<1L||chunk_size!=floor(chunk_size))
    stop("chunk_size must be a positive integer.")
  if(is.null(model$parallel_derivation))model$parallel_derivation <- list(
    complete=isTRUE(model$complete),reason="not_requested",elapsed=0,created=length(model$rules),
    audit=data.frame(),original_model=origin)
  if(isTRUE(model$complete))stop("Use the global workflow when the supplied global edit set is complete.")
  defaults <- list(derivation_mode="conditional",target_size=5L)
  control <- utils::modifyList(defaults,hierarchy_control)
  args <- utils::modifyList(params,list(...))
  if(any(names(args)%in%c("model","data","localization","method")))
    stop("model, data, localization and method cannot be additional arguments.")
  .save_derivation_checkpoint(list(format="ReSCIA-parallel-derivation-1",model=model,
    complete=FALSE,reason=model$parallel_derivation$reason,
    audit=model$parallel_derivation$audit,original_model=origin),checkpoint)
  cl <- .parallel_cluster(workers);on.exit(.parallel_close(cl),add=TRUE)
  .run_hierarchy(origin,data,model,cl,args,control,chunk_size,method,verbose,checkpoint,
    120,50000L,50000L)
}
