.backend <- function(method) {
  method <- match.arg(method,c("auto","native","highs","lpSolve","greedy","hybrid"))
  if(method=="auto") {
    if((requireNamespace("highs",quietly=TRUE)&&requireNamespace("Matrix",quietly=TRUE))||requireNamespace("lpSolve",quietly=TRUE)) return("hybrid")
    return("native")
  }
  if(method=="hybrid"&&!((requireNamespace("highs",quietly=TRUE)&&requireNamespace("Matrix",quietly=TRUE))||requireNamespace("lpSolve",quietly=TRUE)))
    stop("Hybrid localisation requires highs with Matrix, or lpSolve. The native backend has no optional dependency.")
  if(method%in%c("highs","lpSolve")&&!requireNamespace(method,quietly=TRUE))
    stop("Install the optional '",method,"' package, or select method = 'native'.")
  method
}
.milp_template <- function(model) {
  sizes <- model$schema$sizes; offsets <- c(0L,utils::head(cumsum(sizes),-1L)); p <- length(sizes)
  ii <- jj <- integer(); rhs <- c(rep(1,p),lengths(lapply(model$rules,`[[`,"vars"))-1L)
  lhs <- c(rep(1,p),rep(-Inf,length(model$rules)))
  for(j in seq_len(p)) { col <- offsets[j]+seq_len(sizes[j]); ii <- c(ii,rep(j,length(col))); jj <- c(jj,col) }
  for(k in seq_along(model$rules)) {
    r <- model$rules[[k]]
    for(t in seq_along(r$vars)) { col <- offsets[r$vars[t]]+r$values[[t]]; ii <- c(ii,rep(p+k,length(col))); jj <- c(jj,col) }
  }
  out <- list(i=ii,j=jj,lhs=lhs,rhs=rhs,ncol=sum(sizes),nrow=length(rhs),offsets=offsets)
  if(requireNamespace("Matrix",quietly=TRUE))out$A <- Matrix::sparseMatrix(i=ii,j=jj,x=rep(1,length(ii)),dims=c(out$nrow,out$ncol))
  out
}
.milp_solve <- function(model,obs,allowed,cost,time_limit,method,template=NULL,start_solution=NULL) {
  if(any(lengths(allowed)==0L)||any(vapply(model$rules,function(r)!length(r$vars),logical(1))))
    return(list(status="infeasible",solution=integer(),objective=NA_real_,lower_bound=NA_real_,nodes=0,elapsed=0))
  start <- proc.time()[[3]]; if(is.null(template))template <- .milp_template(model)
  p <- length(obs); n <- template$ncol; objective <- numeric(n); upper <- numeric(n)
  for(j in seq_len(p)) {
    upper[template$offsets[j]+allowed[[j]]] <- 1
    if(obs[j]>0) objective[template$offsets[j]+obs[j]] <- -cost[j]
  }
  status <- "unknown"; solution <- integer(); bound <- 0; objective_value <- NA_real_
  if(method=="highs") {
    if(!requireNamespace("Matrix",quietly=TRUE))stop("The highs backend requires the suggested Matrix package.")
    A <- template$A
    if(is.null(A))A <- Matrix::sparseMatrix(i=template$i,j=template$j,x=rep(1,length(template$i)),dims=c(template$nrow,n))
    control <- highs::highs_control(time_limit=time_limit,log_to_console=FALSE,mip_rel_gap=0,mip_abs_gap=0)
    initial <- NULL
    if(length(start_solution)==p) {
      initial <- numeric(n)
      initial[template$offsets+start_solution] <- 1
    }
    arguments <- list(L=objective,lower=rep(0,n),upper=upper,A=A,
      lhs=template$lhs,rhs=template$rhs,types=rep(2L,n),control=control)
    if("start"%in%names(formals(highs::highs_solve)))arguments$start <- initial
    z <- do.call(highs::highs_solve,arguments)
    label <- tolower(paste(z$status_message,z$message,z$status,collapse=" "))
    if(grepl("optimal",label)||identical(as.integer(z$status),7L))status <- "optimal"
    else if(grepl("infeasible",label)||identical(as.integer(z$status),8L))status <- "infeasible"
    values <- z$primal_solution
    if(is.null(values))values <- z$solution
    if(is.list(values))values <- values$col_value
    integral <- is.numeric(values)&&length(values)==n&&all(is.finite(values))&&
      all(values>=-1e-6 & values<=upper+1e-6)&&all(abs(values-round(values))<1e-5)
    if(integral)integral <- all(vapply(seq_len(p),function(j)
      abs(sum(values[template$offsets[j]+seq_len(model$schema$sizes[j])])-1)<1e-6,logical(1)))
    if(integral) {
      candidate <- vapply(seq_len(p),function(j) {
        idx <- template$offsets[j]+seq_len(model$schema$sizes[j]); which.max(values[idx])
      },integer(1))
      # An interrupted solver may return an LP vector. Never accept it solely
      # because it exists; verify the categorical assignment and all bounds.
      if(all(vapply(seq_len(p),function(j)candidate[j]%in%allowed[[j]],logical(1)))&&.valid_indices(model,candidate)) {
        solution <- candidate
        if(status!="optimal")status <- "feasible"
      }
    }
    if(is.list(z$info)&&is.numeric(z$info$mip_dual_bound))bound <- max(0,sum(cost)+z$info$mip_dual_bound)
  } else {
    blocked <- which(upper==0)
    i <- c(template$i,template$nrow+seq_along(blocked)); j <- c(template$j,blocked)
    direction <- c(ifelse(is.finite(template$lhs),"=","<="),rep("<=",length(blocked)))
    z <- lpSolve::lp(direction="min",objective.in=objective,const.dir=direction,
      const.rhs=c(template$rhs,rep(0,length(blocked))),all.bin=TRUE,
      dense.const=cbind(i,j,rep(1,length(i))),timeout=if(is.finite(time_limit))max(1L,as.integer(ceiling(time_limit))) else 0L)
    if(z$status==0L)status <- "optimal" else if(z$status==2L)status <- "infeasible"
    if(z$status==0L&&length(z$solution)==n) {
      solution <- vapply(seq_len(p),function(j)which.max(z$solution[template$offsets[j]+seq_len(model$schema$sizes[j])]),integer(1))
      if(!.valid_indices(model,solution))stop("MILP backend returned an invalid assignment.")
    }
    # lpSolve does not expose a reliable interrupted incumbent/dual bound here.
    # Nonoptimal returns are deliberately reported as unknown, not infeasible.
  }
  if(length(solution))objective_value <- sum(cost[solution!=obs])
  if(status=="optimal"&&!length(solution))status <- "unknown"
  if(status=="optimal")bound <- objective_value
  list(status=status,solution=solution,objective=objective_value,lower_bound=bound,
    nodes=NA_real_,elapsed=proc.time()[[3]]-start)
}
.valid_indices <- function(model,indices) {
  x <- matrix(as.integer(indices),nrow=1L)
  .Call("rscia_check",x,model$rules,as.integer(model$schema$sizes),PACKAGE="ReSCIA")$valid[1]
}
.solve <- function(model,obs,allowed,cost,time_limit,max_nodes,method,feasibility=FALSE,template=NULL) {
  if(feasibility)cost <- rep(0,length(obs))
  if(method=="hybrid") {
    start <- proc.time()[[3]]
    first <- .solve(model,obs,allowed,cost,min(0.02,time_limit/4),max_nodes,"native",feasibility)
    if(first$status%in%c("optimal","infeasible"))return(first)
    left <- time_limit-(proc.time()[[3]]-start)
    if(left<=0)return(first)
    mip <- if(requireNamespace("highs",quietly=TRUE)&&requireNamespace("Matrix",quietly=TRUE))"highs" else "lpSolve"
    second <- .milp_solve(model,obs,allowed,cost,left,mip,template,first$solution)
    if(second$status=="infeasible"&&length(first$solution))stop("Inconsistent backend results: a verified native witness contradicts MILP infeasibility.")
    if(second$status%in%c("optimal","infeasible"))return(second)
    bounds <- c(first$lower_bound,second$lower_bound);lower <- max(c(0,bounds[is.finite(bounds)]))
    candidates <- Filter(function(x)length(x$solution)>0,list(first,second))
    if(length(candidates)) {
      answer <- candidates[[which.min(vapply(candidates,`[[`,numeric(1),"objective"))]]
      answer$lower_bound <- lower
      if(answer$objective<=lower+1e-10)answer$status <- "optimal" else answer$status <- "feasible"
    }else {answer<-second;answer$lower_bound<-lower}
    answer$elapsed <- proc.time()[[3]]-start
    return(answer)
  }
  if(method=="native")return(.Call("rscia_solve",model$rules,as.integer(model$schema$sizes),
    as.integer(obs),lapply(allowed,as.integer),as.double(cost),as.double(time_limit),
    as.double(max_nodes),feasibility,PACKAGE="ReSCIA"))
  .milp_solve(model,obs,allowed,cost,time_limit,method,template)
}
.allowed <- function(schema) lapply(schema$sizes,seq_len)
.decode_solution <- function(model,solution) {
  if(!length(solution))return(NULL)
  z <- vapply(seq_along(solution),function(j)model$schema$domains[[j]][solution[j]],character(1))
  names(z) <- model$schema$variables; z
}
scia_feasible <- function(model, record = NULL, fixed = NULL, allowed = NULL,
                          method = "auto", time_limit = 30, max_nodes = Inf) {
  .assert_model(model); method <- .backend(method)
  if(length(time_limit)!=1L||is.na(time_limit)||time_limit<=0||length(max_nodes)!=1L||is.na(max_nodes)||max_nodes<=0)
    stop("Feasibility limits must be strictly positive scalars.")
  if(method%in%c("lpSolve","highs")&&is.finite(max_nodes))stop("max_nodes is supported by the native backend; MILP backends use time_limit.")
  if(method=="greedy")stop("Use an exact backend for feasibility checks.")
  for(x in list(fixed,allowed))if(!is.null(x)&&length(x)&&
    (is.null(names(x))||any(!nzchar(names(x)))||anyDuplicated(names(x))))
      stop("fixed and allowed must use unique variable names.")
  p <- length(model$schema$variables)
  obs <- if(is.null(record))rep(1L,p) else {
    d <- .encode_data(record,model$schema);if(nrow(d)!=1L)stop("Supply one record.");as.integer(d[1,])
  }
  a <- .allowed(model$schema)
  if(!is.null(allowed))for(v in names(allowed)) {
    j <- match(v,model$schema$variables);if(is.na(j))stop("Unknown allowed variable.")
    idx <- match(.codes(allowed[[v]]),model$schema$domains[[j]])
    if(anyNA(idx))stop("allowed contains an out-of-domain code.")
    a[[j]] <- intersect(a[[j]],as.integer(idx))
  }
  if(!is.null(record))for(j in which(model$schema$fixity==9L))a[[j]] <- intersect(a[[j]],obs[j])
  if(!is.null(fixed))for(v in names(fixed)) {
    j <- match(v,model$schema$variables);if(is.na(j))stop("Unknown fixed variable.")
    idx <- match(.codes(fixed[[v]]),model$schema$domains[[j]])
    a[[j]] <- if(length(idx)==1L&&!is.na(idx))intersect(a[[j]],idx) else integer()
  }
  z <- .solve(model,obs,a,rep(0,p),time_limit,max_nodes,method,TRUE)
  z$witness <- .decode_solution(model,z$solution); z$method <- method; z
}
.greedy_record <- function(model,obs,allowed,fixity,cost,time_limit,max_nodes,template=NULL) {
  p <- length(obs);levels <- sort(unique(c(0L,fixity[fixity<9L])));start <- proc.time()[[3]]
  for(level in levels) {
    available <- fixity<=level
    changed <- which(obs==0L)
    if(any(!available[changed]))next
    failed <- integer()
    for(k in seq_along(model$rules)) {
      r <- model$rules[[k]]
      if(all(vapply(seq_along(r$vars),function(t)obs[r$vars[t]]%in%r$values[[t]],logical(1))))failed <- c(failed,k)
    }
    uncovered <- failed
    if(length(changed))uncovered <- uncovered[!vapply(uncovered,function(k)any(model$rules[[k]]$vars%in%changed),logical(1))]
    impossible <- FALSE
    while(length(uncovered)) {
      gain <- numeric(p)
      for(k in uncovered)gain[model$rules[[k]]$vars] <- gain[model$rules[[k]]$vars]+1
      gain[!available|seq_len(p)%in%changed] <- 0
      score <- gain/cost; best <- which(score==max(score))
      if(!length(best)||max(score)<=0){impossible<-TRUE;break}
      v <- best[sample.int(length(best),1L)];changed <- c(changed,v)
      uncovered <- uncovered[!vapply(uncovered,function(k)v%in%model$rules[[k]]$vars,logical(1))]
    }
    if(impossible)next
    check <- function(vars) {
      a <- allowed
      for(j in setdiff(seq_len(p),vars))a[[j]] <- intersect(a[[j]],obs[j])
      .solve(model,obs,a,cost,max(0,time_limit-(proc.time()[[3]]-start)),max_nodes,"native",TRUE)
    }
    z <- check(changed)
    # A cover of explicit edit failures need not be completable. Enlarge it only
    # after checking actual feasibility; no unchecked greedy repair is returned.
    if(z$status=="infeasible") {
      for(v in setdiff(which(available),changed)) {
        changed <- c(changed,v);z <- check(changed)
        if(z$status%in%c("optimal","feasible","unknown"))break
      }
    }
    if(z$status=="infeasible")next
    if(z$status=="unknown")return(c(z,list(level=level,changed=integer())))
    for(v in rev(changed[obs[changed]>0])) {
      trial <- check(setdiff(changed,v))
      if(trial$status%in%c("optimal","feasible")){changed<-setdiff(changed,v);z<-trial}
    }
    changed <- which(z$solution!=obs);z$objective <- sum(cost[changed]);z$lower_bound <- 0
    z$status <- if(!length(changed))"optimal" else "feasible"
    z$changed <- changed;z$level <- level;return(z)
  }
  list(status="infeasible",solution=integer(),objective=NA_real_,lower_bound=NA_real_,
    nodes=NA_real_,elapsed=proc.time()[[3]]-start,changed=integer(),level=NA_integer_)
}
scia_localize <- function(model, data, method = "auto", weights = NULL,
                          time_limit = 30, max_nodes = Inf, seed = NULL) {
  .assert_model(model);method <- .backend(method)
  if(method%in%c("lpSolve","highs")&&is.finite(max_nodes))stop("max_nodes is supported by the native backend; MILP backends use time_limit.")
  if(length(time_limit)!=1L||is.na(time_limit)||time_limit<=0||is.na(max_nodes)||max_nodes<=0)
    stop("Localisation limits must be strictly positive.")
  if(!is.null(seed)){old <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv) else NULL
    on.exit(if(is.null(old)){if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)}else assign(".Random.seed",old,.GlobalEnv),add=TRUE);set.seed(seed)}
  schema <- model$schema;obs <- .encode_data(data,schema);p <- ncol(obs)
  cost <- as.double(.named_parameter(weights,schema$variables,1,"weights"))
  if(anyNA(cost)||any(!is.finite(cost)|cost<=0))stop("weights must be finite and positive.")
  template <- if(method%in%c("highs","lpSolve","hybrid")) .milp_template(model) else NULL
  levels <- sort(unique(c(0L,schema$fixity[schema$fixity<9L])))
  details <- vector("list",nrow(obs));cache <- new.env(parent=emptyenv());global_status <- NULL
  initially_valid <- .Call("rscia_check",obs,model$rules,as.integer(schema$sizes),PACKAGE="ReSCIA")$valid
  for(i in seq_len(nrow(obs))) {
    key <- paste(obs[i,],collapse=",")
    if(method!="greedy"&&exists(key,cache,inherits=FALSE)){details[[i]]<-get(key,cache);details[[i]]$cached<-TRUE;next}
    if(initially_valid[i]) {
      z <- list(status="optimal",solution=as.integer(obs[i,]),objective=0,lower_bound=0,
        nodes=0,elapsed=0,level=0L,changed=integer(),witness=.decode_solution(model,obs[i,]),cached=FALSE,reason="already_valid")
      details[[i]] <- z
      if(method!="greedy")assign(key,z,cache)
      next
    }
    start <- proc.time()[[3]];a <- .allowed(schema)
    if(method=="greedy")z <- .greedy_record(model,obs[i,],a,schema$fixity,cost,time_limit,max_nodes)
    else {
      for(level in levels) {
        allowed <- a
        for(j in which(schema$fixity>level))allowed[[j]] <- intersect(allowed[[j]],obs[i,j])
        left <- time_limit-(proc.time()[[3]]-start)
        if(left<=0){z<-list(status="unknown",solution=integer(),objective=NA_real_,lower_bound=0,nodes=NA_real_,elapsed=time_limit);break}
        z <- .solve(model,obs[i,],allowed,cost,left,max_nodes,method,FALSE,template)
        if(z$status!="infeasible")break
      }
      z$level <- level
      z$changed <- if(length(z$solution))which(z$solution!=obs[i,]) else integer()
    }
    z$reason <- switch(z$status,optimal="proved_optimum",feasible="optimality_not_proved",unknown="search_limit",infeasible="infeasible_with_record_constraints")
    if(z$status=="infeasible") {
      if(is.null(global_status))global_status <- scia_feasible(model,method="native",time_limit=min(5,time_limit))$status
      if(global_status=="infeasible")z$reason <- "globally_inconsistent_edits"
      else if(any(schema$fixity==9L & obs[i,]==0L))z$reason <- "immutable_out_of_domain"
      else if(global_status%in%c("optimal","feasible"))z$reason <- "incompatible_fixed_values"
    }
    z$witness <- .decode_solution(model,z$solution);z$elapsed <- proc.time()[[3]]-start;z$cached <- FALSE
    details[[i]] <- z
    # An interrupted answer may depend on its search budget. Cache only proved
    # optima and proved infeasibility, never time-limited results.
    if(method!="greedy"&&z$status%in%c("optimal","infeasible"))assign(key,z,cache)
  }
  diagnostics <- data.frame(record=seq_len(nrow(obs)),status=vapply(details,`[[`,character(1),"status"),
    reason=vapply(details,`[[`,character(1),"reason"),
    cost=vapply(details,`[[`,numeric(1),"objective"),lower_bound=vapply(details,`[[`,numeric(1),"lower_bound"),
    n_changed=vapply(details,function(z)length(z$changed),integer(1)),
    fixity_level=vapply(details,function(z)as.integer(z$level),integer(1)),
    elapsed=vapply(details,`[[`,numeric(1),"elapsed"),cached=vapply(details,`[[`,logical(1),"cached"),stringsAsFactors=FALSE)
  structure(list(details=details,diagnostics=diagnostics,method=method,weights=cost,
    variables=schema$variables,observed=obs,schema=schema,model_rules=model$rules),class="scia_localization")
}
print.scia_localization <- function(x,...) {
  cat("ReSCIA localisation (",x$method,")\n",sep="");print(table(x$diagnostics$status));invisible(x)
}
