# Parallel derivation uses shared snapshots, never independent questionnaire
# partitions. A global fixed point is required before complete can become TRUE.
.parallel_workers <- function(workers) {
  if(length(workers)!=1L||is.na(workers)||!is.finite(workers)||
     workers<1||workers!=as.integer(workers))stop("workers must be a positive integer.")
  as.integer(workers)
}
.parallel_cluster <- function(workers) {
  cl <- parallel::makePSOCKcluster(.parallel_workers(workers))
  ready <- FALSE
  on.exit(if(!ready)parallel::stopCluster(cl),add=TRUE)
  initialize <- function(paths) {
    .libPaths(paths)
    Sys.setenv(OMP_NUM_THREADS="1",OPENBLAS_NUM_THREADS="1",MKL_NUM_THREADS="1")
    loadNamespace("ReSCIA")
    as.character(utils::packageVersion("ReSCIA"))
  }
  environment(initialize) <- baseenv()
  versions <- parallel::clusterCall(cl,initialize,.libPaths())
  if(any(vapply(versions,`!=`,logical(1),as.character(utils::packageVersion("ReSCIA")))))
    stop("ReSCIA versions differ between master and workers.")
  doParallel::registerDoParallel(cl)
  ready <- TRUE
  cl
}
.parallel_close <- function(cl) {
  try(parallel::stopCluster(cl),silent=TRUE)
  foreach::registerDoSEQ()
}
.rule_keys <- function(rules) vapply(rules,function(r)
  paste(vapply(seq_along(r$vars),function(j)
    paste0(r$vars[j],"=",paste(r$values[[j]],collapse=",")),character(1)),collapse=";"),character(1))
.update_parallel_model <- function(model,z) {
  model$rules <- z$rules
  model$edits <- lapply(z$rules,.decode_edit,schema=model$schema)
  model$generation <- z[setdiff(names(z),"rules")]
  model$complete <- FALSE
  model
}
.save_derivation_checkpoint <- function(state,file) {
  if(is.null(file))return(invisible(NULL))
  dir.create(dirname(file),recursive=TRUE,showWarnings=FALSE)
  tmp <- tempfile("derivation_",tmpdir=dirname(file),fileext=".rds")
  on.exit(unlink(tmp),add=TRUE)
  saveRDS(state,tmp,compress=FALSE,version=3)
  previous <- paste0(file,".previous")
  if(file.exists(previous)&&unlink(previous)!=0L)stop("Cannot rotate checkpoint backup.")
  moved <- file.exists(file)
  if(moved&&!file.rename(file,previous))stop("Cannot preserve the previous checkpoint.")
  if(!file.rename(tmp,file)) {
    if(moved)file.rename(previous,file)
    stop("Cannot commit the derivation checkpoint.")
  }
  invisible(file)
}
.derive_parallel_job <- function(job,sizes) {
  z <- .Call("rscia_derive_subset",job$rules,as.integer(sizes),as.integer(job$variables),
    as.double(job$max_edits),Inf,as.double(job$seconds),as.double(job$max_created),PACKAGE="ReSCIA")
  keys <- .rule_keys(z$rules)
  list(rules=z$rules[!keys%in%job$keys],finished=z$complete,reason=z$reason,
    generated=sum(z$operations!="explicit"),nodes=z$nodes)
}

scia_derive_parallel <- function(model, workers = 2L, time_limit = 600,
                                 max_edits = 50000L, max_created = 50000L,
                                 checkpoint = NULL, max_new_per_worker = 1000L,
                                 verbose = TRUE, cluster = NULL) {
  .assert_model(model);workers <- .parallel_workers(workers)
  job <- NULL
  limits <- c(time_limit,max_edits,max_created,max_new_per_worker)
  if(anyNA(limits)||any(limits<=0)||any(!is.finite(limits[-1L]))||
     any(limits[-1L]!=floor(limits[-1L])))stop("Invalid derivation limits.")
  if(length(time_limit)!=1L||length(max_edits)!=1L||length(max_created)!=1L||
     length(max_new_per_worker)!=1L)stop("Derivation limits must be scalars.")
  if(!is.null(checkpoint)&&(length(checkpoint)!=1L||is.na(checkpoint)))stop("Invalid checkpoint path.")
  origin <- model
  if(!is.null(model$parallel_derivation$original_model))origin <- model$parallel_derivation$original_model
  origin$parallel_derivation <- NULL
  start <- proc.time()[[3]];left <- function()time_limit-(proc.time()[[3]]-start)
  generated <- length(model$rules);nodes <- 0;pass <- 0L
  audit <- data.frame(pass=integer(),phase=character(),variables=character(),
    edits=integer(),created=double(),nodes=double(),seconds=double(),unfinished=integer())
  reason <- "not_started";model$complete <- FALSE
  record <- function(phase,variables="",unfinished=0L) {
    audit[nrow(audit)+1L,] <<- list(pass,phase,variables,length(model$rules),generated,
      nodes,proc.time()[[3]]-start,as.integer(unfinished))
  }
  finish <- function(complete,why) {
    model$complete <- complete
    if(is.null(model$generation))model$generation <- list()
    model$generation$complete <- complete;model$generation$reason <- why
    controls <- list(workers=workers,time_limit=time_limit,max_edits=max_edits,
      max_created=max_created,max_new_per_worker=max_new_per_worker)
    model$parallel_derivation <- list(complete=complete,reason=why,
      elapsed=proc.time()[[3]]-start,created=generated,nodes=nodes,audit=audit,
      controls=controls,original_model=origin)
    .save_derivation_checkpoint(list(format="ReSCIA-parallel-derivation-1",
      model=model,complete=complete,reason=why,audit=audit,controls=controls),checkpoint)
    if(verbose)message("Derivation: ",why,"; complete=",complete,
      "; edits=",length(model$rules),"; created=",generated,
      "; seconds=",round(proc.time()[[3]]-start,2))
    model
  }
  save_progress <- function() {
    .save_derivation_checkpoint(list(format="ReSCIA-parallel-derivation-1",model=model,
      complete=FALSE,reason="in_progress",audit=audit,
      original_model=origin),checkpoint)
  }
  if(generated>max_edits||generated>max_created) {
    record("input_exceeds_limit")
    return(finish(FALSE,"input_exceeds_limit"))
  }
  if(is.null(cluster)) {
    cluster <- .parallel_cluster(workers)
    on.exit(.parallel_close(cluster),add=TRUE)
  } else doParallel::registerDoParallel(cluster)
  workers <- length(cluster)
  # Initial reduction is bounded, and it retains all input constraints even when
  # its budget expires. Redundant inputs are never dropped to meet a capacity.
  if(left()<=0)return(finish(FALSE,"time_limit"))
  z <- .Call("rscia_derive_subset",model$rules,as.integer(model$schema$sizes),integer(),
    as.double(max_edits),Inf,as.double(left()),as.double(max_created),PACKAGE="ReSCIA")
  generated <- generated+sum(z$operations!="explicit");nodes <- nodes+z$nodes
  model <- .update_parallel_model(model,z);record("reduce")
  if(!z$complete)return(finish(FALSE,z$reason))
  save_progress()
  variables <- seq_along(model$schema$variables)
  repeat {
    pass <- pass+1L;before <- sort(.rule_keys(model$rules));all_finished <- TRUE
    batches <- split(variables,ceiling(seq_along(variables)/workers))
    for(batch in batches) {
      if(left()<=0)return(finish(FALSE,"time_limit"))
      nbase <- length(model$rules);keys <- .rule_keys(model$rules)
      capacity <- max(0,min(max_created-generated,max_edits-nbase))
      # Divide the allowance across concurrent tasks, so worker buffers cannot
      # independently grow to the full global capacity.
      allowance <- min(capacity,length(batch)*max_new_per_worker)
      quotas <- rep(floor(allowance/length(batch)),length(batch))
      extra <- as.integer(allowance-sum(quotas))
      if(extra)quotas[seq_len(extra)] <- quotas[seq_len(extra)]+1
      seconds <- left();sizes <- model$schema$sizes
      jobs <- lapply(seq_along(batch),function(k)list(rules=model$rules,keys=keys,
        variables=batch[k],max_edits=min(max_edits,nbase+quotas[k]),
        max_created=nbase+quotas[k],seconds=seconds))
      results <- foreach(job=jobs,.packages="ReSCIA",.inorder=TRUE,
        .options.snow=list(preschedule=FALSE)) %dopar% {
          utils::getFromNamespace(".derive_parallel_job","ReSCIA")(job,sizes)
        }
      generated <- generated+sum(vapply(results,`[[`,numeric(1),"generated"))
      nodes <- nodes+sum(vapply(results,`[[`,numeric(1),"nodes"))
      finished <- vapply(results,`[[`,logical(1),"finished")
      all_finished <- all_finished&&all(finished)
      combined <- c(model$rules,unlist(lapply(results,`[[`,"rules"),recursive=FALSE))
      combined <- combined[!duplicated(.rule_keys(combined))]
      if(length(combined)>max_edits)stop("Internal error: global edit capacity exceeded.")
      # A limit in a worker only ends that slice. Its sound partial rules are
      # merged, then the global sweep continues while capacity remains.
      if(left()<=0) {
        model$rules <- combined;model$edits <- lapply(combined,.decode_edit,schema=model$schema)
        record("worker_time_limit",paste(batch,collapse=","),sum(!finished))
        return(finish(FALSE,"time_limit"))
      }
      remaining <- max(0,max_created-generated)
      z <- .Call("rscia_derive_subset",combined,as.integer(sizes),integer(),
        as.double(max_edits),Inf,as.double(left()),as.double(length(combined)+remaining),PACKAGE="ReSCIA")
      generated <- generated+sum(z$operations!="explicit");nodes <- nodes+z$nodes
      model <- .update_parallel_model(model,z)
      record("derive",paste(model$schema$variables[batch],collapse=","),sum(!finished))
      if(verbose)message("  pass ",pass,"; variables ",paste(batch,collapse=","),
        "; edits ",length(model$rules),"; created ",generated)
      save_progress()
      if(!z$complete)return(finish(FALSE,z$reason))
      if(!all(finished)) {
        why <- vapply(results[!finished],`[[`,character(1),"reason")
        if(any(why=="time_limit")||left()<=0)return(finish(FALSE,"time_limit"))
        if(generated>=max_created)return(finish(FALSE,"created_limit"))
        if(length(model$rules)>=max_edits)return(finish(FALSE,"edit_limit"))
      }
    }
    after <- sort(.rule_keys(model$rules))
    if(all_finished&&identical(before,after))return(finish(TRUE,"complete"))
    if(left()<=0)return(finish(FALSE,"time_limit"))
  }
}

scia_localize_parallel <- function(model, data, workers = 2L, chunk_size = 250L,
                                   method = "auto", weights = NULL,
                                   time_limit = 30, max_nodes = Inf,
                                   seed = 1L, cluster = NULL) {
  .assert_model(model);workers <- .parallel_workers(workers)
  job <- NULL
  if(length(chunk_size)!=1L||is.na(chunk_size)||chunk_size<1||chunk_size!=as.integer(chunk_size))
    stop("chunk_size must be a positive integer.")
  input <- .data_codes(data,model$schema)
  if(!nrow(input))return(scia_localize(model,input,method,weights,time_limit,max_nodes,seed))
  if(is.null(cluster)) {
    cluster <- .parallel_cluster(workers)
    on.exit(.parallel_close(cluster),add=TRUE)
  } else doParallel::registerDoParallel(cluster)
  batches <- split(seq_len(nrow(input)),ceiling(seq_len(nrow(input))/chunk_size))
  jobs <- lapply(batches,function(rows)list(rows=rows,data=input[rows,,drop=FALSE]))
  results <- foreach(job=jobs,.packages="ReSCIA",.inorder=TRUE,
    .options.snow=list(preschedule=FALSE)) %dopar% {
      loc <- ReSCIA::scia_localize(model,job$data,method=method,weights=weights,
        time_limit=time_limit,max_nodes=max_nodes,seed=seed)
      loc$diagnostics$record <- job$rows
      list(details=loc$details,diagnostics=loc$diagnostics,method=loc$method,weights=loc$weights)
    }
  details <- unlist(lapply(results,`[[`,"details"),recursive=FALSE)
  diagnostics <- do.call(rbind,lapply(results,`[[`,"diagnostics"));rownames(diagnostics) <- NULL
  structure(list(details=details,diagnostics=diagnostics,method=results[[1L]]$method,
    weights=results[[1L]]$weights,variables=model$schema$variables,
    observed=.encode_data(input,model$schema),schema=model$schema,model_rules=model$rules),class="scia_localization")
}

scia_run_parallel <- function(model, data = NULL, workers = 2L,
                               derivation_time_limit = 600, max_edits = 50000L,
                               max_created = 50000L, checkpoint = NULL,
                               on_incomplete = c("stop","direct","hierarchical"),
                               chunk_size = 250L, method = "auto", verbose = TRUE,
                               hierarchy_control = list(), ...) {
  on_incomplete <- match.arg(on_incomplete);params <- list()
  if(is.character(model)&&length(model)==1L)model <- scia_read_project(model)
  if(inherits(model,"scia_project")) {
    if(is.null(data))data <- model$data
    params <- model$parameters;params$statistics <- NULL;model <- model$model
  }
  .assert_model(model);if(is.null(data))stop("Supply data, or a project with data.")
  workers <- .parallel_workers(workers);origin <- model
  if(!is.null(model$parallel_derivation$original_model))origin <- model$parallel_derivation$original_model
  cl <- .parallel_cluster(workers);on.exit(.parallel_close(cl),add=TRUE)
  derived <- scia_derive_parallel(model,workers=workers,time_limit=derivation_time_limit,
    max_edits=max_edits,max_created=max_created,checkpoint=checkpoint,verbose=verbose,cluster=cl)
  if(!derived$complete&&on_incomplete=="stop")return(structure(list(
    status="derivation_incomplete",model=derived,checkpoint=checkpoint,
    reason=derived$parallel_derivation$reason),class="scia_derivation_incomplete"))
  args <- utils::modifyList(params,list(...))
  if(any(names(args)%in%c("model","data","localization","method")))
    stop("model, data, localization and method cannot be supplied through additional arguments.")
  if(!derived$complete&&on_incomplete=="hierarchical")return(.run_hierarchy(
    origin,data,derived,cl,args,hierarchy_control,chunk_size,method,verbose,checkpoint,
    derivation_time_limit,max_edits,max_created))
  local_args <- args[intersect(names(args),c("weights","time_limit","max_nodes","seed"))]
  if(verbose)message("Localisation with ",workers," workers; closure complete=",derived$complete)
  localization <- do.call(scia_localize_parallel,c(list(model=derived,data=data,
    workers=workers,chunk_size=chunk_size,method=method,cluster=cl),local_args))
  # Imputation uses one global donor pool and donation counters. It remains
  # sequential to retain strata, donor caps, record order and seeded choices.
  if(verbose)message("Imputation with the global donor pool, then validation against original rules.")
  result <- do.call(scia_impute,c(list(model=derived,data=data,localization=localization,method=method),args))
  original_check <- scia_check(origin,result$data)
  if(!identical(original_check$valid,result$after$valid))
    stop("Original and derived rules disagree in final verification.")
  result$original_check <- original_check
  result$derivation_complete <- derived$complete
  result$parameters$workers <- workers
  result$parameters$on_incomplete <- on_incomplete
  result
}
print.scia_derivation_incomplete <- function(x,...) {
  cat("ReSCIA: derivation incomplete; correction has not started.\n")
  cat("Reason:",x$reason,"; active edits:",length(x$model$rules),"\n")
  if(!is.null(x$hierarchy$derivation)&&nrow(x$hierarchy$derivation)) {
    d<-x$hierarchy$derivation
    at<-which(!d$complete & !d$reason%in%c("pending","not_started"))
    if(length(at)) {
      i<-utils::tail(at,1L)
      cat("Last unfinished local block:",d$partition[i],"; reason:",d$reason[i],
        "; local edits:",d$edits[i],"\n")
    }
  }
  if(!is.null(x$checkpoint))cat("Checkpoint:",x$checkpoint,"\n")
  invisible(x)
}
