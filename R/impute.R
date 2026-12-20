.pick <- function(x,prob=NULL) x[sample.int(length(x),1L,prob=prob)]
.preserve_seed <- function(seed) {
  if(is.null(seed))return(NULL)
  old <- if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))get(".Random.seed",.GlobalEnv) else NULL
  set.seed(seed)
  function(){if(is.null(old)){if(exists(".Random.seed",.GlobalEnv,inherits=FALSE))rm(".Random.seed",envir=.GlobalEnv)}else assign(".Random.seed",old,.GlobalEnv)}
}
.marginal_frequency <- function(model,input,policy) {
  s <- model$schema
  lapply(seq_along(s$variables),function(j) {
    raw <- tabulate(match(input[[j]],s$domains[[j]]),nbins=s$sizes[j])
    if(policy=="empirical")return(as.double(raw))
    pattern <- rep("",s$sizes[j])
    for(r in model$rules) {
      t <- match(j,r$vars)
      if(!is.na(t))pattern <- paste0(pattern,as.integer(seq_len(s$sizes[j])%in%r$values[[t]]))
    }
    codes <- s$domains[[j]]; numeric <- grepl("^[0-9]+$",codes)
    order <- order(!numeric,suppressWarnings(as.numeric(codes)),codes,na.last=TRUE)
    group <- integer(length(codes));g <- 0L;previous <- NA_integer_
    for(k in order) {
      adjacent <- !is.na(previous)&&numeric[k]&&numeric[previous]&&
        as.numeric(codes[k])==as.numeric(codes[previous])+1&&pattern[k]==pattern[previous]
      if(!adjacent)g <- g+1L
      group[k] <- g;previous <- k
    }
    result <- numeric(length(codes))
    for(ids in split(seq_along(codes),group))result[ids] <- max(1,sum(raw[ids]))/length(ids)
    result
  })
}
scia_impute <- function(model, data, localization = NULL, donors = NULL,
                        method = "auto", imputation = c("all","enlarged","sequential"),
                        reservoir_size = 2000L, max_donations = Inf,
                        marginal_weights = NULL, weights = NULL, seed = 1L,
                        marginal_policy = c("scia","empirical"), pesi_adjustments = NULL,
                        time_limit = 30, max_nodes = Inf, donor_usage = NULL) {
  .assert_model(model);imputation <- match.arg(imputation);backend <- .backend(method)
  marginal_policy <- match.arg(marginal_policy)
  restore <- .preserve_seed(seed);if(!is.null(restore))on.exit(restore(),add=TRUE)
  if(length(reservoir_size)!=1L||is.na(reservoir_size)||reservoir_size<1||
     length(max_donations)!=1L||is.na(max_donations)||max_donations<=0)stop("Invalid donor limits.")
  s <- model$schema;vars <- s$variables;p <- length(vars)
  input <- .data_codes(data,s)
  if(!is.data.frame(data))data <- input
  out <- data
  for(v in vars)out[[v]] <- input[[v]]
  before <- scia_check(model,input)
  if(is.null(localization))localization <- scia_localize(model,input,method,weights,time_limit,max_nodes)
  if(!inherits(localization,"scia_localization")||!identical(localization$observed,.encode_data(input,s)))
    stop("Localisation does not refer to these records and schema.")
  if(!identical(localization$schema,s)||!identical(localization$model_rules,model$rules))
    stop("Localisation was computed under a different model or fixity policy.")
  if(!is.null(weights)&&!isTRUE(all.equal(as.double(.named_parameter(weights,vars,1,"weights")),localization$weights)))
    stop("Localisation was computed using different change weights.")
  if(is.null(donors))donors <- input[before$valid,,drop=FALSE]
  donors <- .data_codes(donors,s)
  if(nrow(donors)&&!all(scia_check(model,donors)$valid))stop("Every supplied donor must pass all domains and edits.")
  donor_codes <- .encode_data(donors,s)
  used <- if(is.null(donor_usage))integer(nrow(donors)) else as.double(donor_usage)
  if(length(used)!=nrow(donors)||anyNA(used)||any(!is.finite(used)|used<0|used!=floor(used))||
     any(used>max_donations))stop("Invalid initial donor_usage counters.")
  pool_cache <- new.env(parent=emptyenv())
  freq <- .marginal_frequency(model,input,marginal_policy)
  names(freq) <- vars
  if(length(pesi_adjustments))for(adjustment in pesi_adjustments) {
    j <- match(adjustment$variable,vars)
    if(is.na(j)||any(!adjustment$codes%in%s$domains[[j]])||!is.finite(adjustment$factor)||adjustment$factor<0)
      stop("Invalid PESI adjustment.")
    ids <- match(adjustment$codes,s$domains[[j]])
    freq[[j]][ids] <- freq[[j]][ids]*adjustment$factor
  }
  if(!is.null(marginal_weights))for(v in names(marginal_weights)) {
    j <- match(v,vars);if(is.na(j))stop("Unknown marginal-weight variable.")
    w <- marginal_weights[[v]]
    if(is.null(names(w))||anyNA(w)||any(!is.finite(w)|w<0))stop("Marginal weights require named, finite nonnegative numbers.")
    idx <- match(.codes(names(w)),s$domains[[j]]);if(anyNA(idx)||anyDuplicated(idx))stop("Invalid marginal-weight codes.")
    a <- numeric(s$sizes[j]);a[idx] <- w;freq[[j]] <- a
  }
  diag <- localization$diagnostics
  diag$imputation <- ifelse(before$valid,"unchanged","not_attempted")
  diag$corrected <- before$valid;diag$forced <- 0L;diag$uniform_fallback <- 0L
  diag$actual_changes <- 0L;diag$actual_cost <- ifelse(before$valid,0,NA_real_)
  diag$certified <- before$valid
  donor_ids <- forced_variables <- vector("list",nrow(input))
  commit_vars <- commit_values <- vector("list",nrow(input))
  feasibility_backend <- if(backend=="greedy")"native" else backend
  template <- if(feasibility_backend%in%c("highs","lpSolve","hybrid")) .milp_template(model) else NULL
  candidate_pool <- function(original) {
    key <- if(length(s$keys))paste(vapply(s$keys,function(v)original[[v]],character(1)),collapse="\034") else "all"
    if(exists(key,pool_cache,inherits=FALSE))return(get(key,pool_cache))
    ids <- seq_len(nrow(donors))
    for(v in s$keys)ids <- ids[donors[[v]][ids]==original[[v]]]
    if(length(ids)>reservoir_size)ids <- ids[unique(round(seq(1,length(ids),length.out=as.integer(reservoir_size))))]
    assign(key,ids,pool_cache);ids
  }
  for(i in which(!before$valid)) {
    z <- localization$details[[i]]
    if(!z$status%in%c("optimal","feasible")||is.null(z$witness))next
    original <- as.list(input[i,,drop=FALSE]);S <- z$changed;unselected <- setdiff(seq_len(p),S)
    if(anyNA(S)||any(!S%in%seq_len(p))||any(s$fixity[S]==9L))stop("Invalid localisation variable set.")
    pool <- candidate_pool(original);old_used <- used;events <- integer();forced <- character();uniform <- 0L
    donor_check <- .Call("rscia_donors",model$rules,as.integer(s$sizes),
      as.integer(localization$observed[i,]),donor_codes,as.integer(S),as.integer(pool),PACKAGE="ReSCIA")
    start <- proc.time()[[3]];failure <- "no_supported_imputation";solution <- NULL;kind <- ""
    eligible <- function(changed) {
      ids <- pool[used[pool]<max_donations]
      for(j in changed) {
        mv <- s$match[j]
        if(nzchar(mv))ids <- ids[donors[[mv]][ids]==original[[mv]]]
      }
      ids
    }
    rank_ids <- function(ids) {
      if(!length(ids))return(ids)
      distance <- donor_check$distance[match(ids,pool)]
      ids[order(distance,stats::runif(length(ids)))]
    }
    allowed_final <- function(values) all(scia_check(model,as.data.frame(values,stringsAsFactors=FALSE))$valid)
    joint <- function(restricted) {
      ids <- eligible(S)
      at <- match(ids,pool);good <- donor_check$valid[at]
      if(restricted)good <- good & donor_check$distance[at]==0L
      ids <- ids[good]
      if(!length(ids))return(NULL)
      distance <- donor_check$distance[match(ids,pool)]
      id <- .pick(ids[distance==min(distance)])
      value <- original
      for(j in S)value[[j]] <- donors[[j]][id]
      list(value=value,id=id)
    }
    any_marginal <- any(vars[S]%in%s$marginal)
    if(imputation=="all"&&!any_marginal) {
      j <- joint(TRUE)
      if(!is.null(j)){solution<-j$value;used[j$id]<-used[j$id]+1L;events<-j$id;kind<-"restricted"}
    }
    if(is.null(solution)&&imputation!="sequential"&&!any_marginal) {
      j <- joint(FALSE)
      if(!is.null(j)){solution<-j$value;used[j$id]<-used[j$id]+1L;events<-j$id;kind<-"enlarged"}
    }
    if(is.null(solution)) {
      value <- original;ok <- TRUE;current_allowed <- .allowed(s)
      for(j in unselected)current_allowed[[j]] <- as.integer(localization$observed[i,j])
      feasible_code <- function(j,code) {
        left <- time_limit-(proc.time()[[3]]-start)
        if(left<=0)return("unknown")
        trial <- current_allowed;trial[[j]] <- as.integer(match(code,s$domains[[j]]))
        ans <- .solve(model,localization$observed[i,],trial,rep(0,p),left,max_nodes,
          feasibility_backend,TRUE,template)
        ans$status
      }
      for(j in S) {
        found <- FALSE
        if(!vars[j]%in%s$marginal) {
          ids <- rank_ids(eligible(j));ids <- ids[!duplicated(donors[[j]][ids])]
          for(id in ids) {
            code <- donors[[j]][id];status <- feasible_code(j,code)
            if(status=="unknown"){failure<-"imputation_timeout";break}
            if(status%in%c("optimal","feasible")) {
              value[[j]]<-code;current_allowed[[j]]<-as.integer(match(code,s$domains[[j]]));used[id]<-used[id]+1L;events<-c(events,id);found<-TRUE;break
            }
          }
        }
        if(!found&&failure!="imputation_timeout") {
          support <- which(freq[[j]]>0)
          if(length(support))support <- support[sample.int(length(support),length(support),prob=freq[[j]][support])]
          # Empirical support may contain no admissible code. SCIA-style forcing
          # is extended to uniform domain support, unless user weights explicitly
          # prescribe a restricted support. Every such extension is counted.
          adjusted <- any(vapply(pesi_adjustments,function(a)identical(a$variable,vars[j]),logical(1)))
          extra <- if(is.null(marginal_weights[[vars[j]]])&&!adjusted)setdiff(seq_len(s$sizes[j]),support) else integer()
          if(length(extra))extra <- extra[sample.int(length(extra),length(extra))]
          for(k in c(support,extra)) {
            code <- s$domains[[j]][k];status <- feasible_code(j,code)
            if(status=="unknown"){failure<-"imputation_timeout";break}
            if(status%in%c("optimal","feasible")) {
              value[[j]]<-code;current_allowed[[j]]<-as.integer(k);found<-TRUE;forced<-c(forced,vars[j]);uniform<-uniform+as.integer(k%in%extra);break
            }
          }
        }
        if(!found){ok<-FALSE;break}
      }
      if(ok&&allowed_final(value)){solution<-value;kind<-if(length(forced))"sequential_forced" else "sequential"}
    }
    if(is.null(solution)) { used<-old_used;diag$imputation[i]<-failure;next }
    # Commit only a fully verified record. Data outside the schema remain intact.
    changed <- vapply(seq_len(p),function(j)solution[[j]]!=original[[j]],logical(1))
    commit_vars[[i]] <- which(changed);commit_values[[i]] <- unlist(solution[changed],use.names=FALSE)
    actual <- sum(localization$weights[changed])
    diag$imputation[i]<-kind;diag$corrected[i]<-TRUE;diag$forced[i]<-length(forced)
    diag$uniform_fallback[i]<-uniform;diag$actual_changes[i]<-sum(changed);diag$actual_cost[i]<-actual
    diag$certified[i]<-z$status=="optimal"&&isTRUE(all.equal(actual,z$objective,tolerance=1e-8))
    donor_ids[[i]]<-events;forced_variables[[i]]<-forced
  }
  rows <- rep(seq_len(nrow(input)),lengths(commit_vars))
  columns <- unlist(commit_vars,use.names=FALSE);values <- unlist(commit_values,use.names=FALSE)
  if(length(columns))for(j in unique(columns)) {
    at <- which(columns==j);out[[vars[j]]][rows[at]] <- values[at]
  }
  after <- scia_check(model,out)
  if(any(diag$corrected & !after$valid))stop("Internal error: a committed correction fails final validation.")
  structure(list(data=out,original=data,model=model,before=before,after=after,
    localization=localization,diagnostics=diag,donor_usage=used,donor_ids=donor_ids,
    forced_variables=forced_variables,parameters=list(imputation=imputation,reservoir_size=reservoir_size,
      max_donations=max_donations,seed=seed,method=backend,marginal_policy=marginal_policy,
      marginal_weights=marginal_weights,pesi_adjustments=pesi_adjustments)),class="scia_result")
}
scia_run <- function(model, data = NULL, derive = FALSE, derivation_time_limit = 60,
                     method = "auto", ...) {
  params <- list()
  if(is.character(model)&&length(model)==1L)model <- scia_read_project(model)
  if(inherits(model,"scia_project")) {
    if(is.null(data))data <- model$data
    params <- model$parameters;params$statistics <- NULL;model <- model$model
  }
  .assert_model(model);if(is.null(data))stop("Supply data, or a project with a DATI file.")
  if(isTRUE(derive))model <- scia_derive(model,time_limit=derivation_time_limit)
  args <- utils::modifyList(params,list(...))
  do.call(scia_impute,c(list(model=model,data=data,method=method),args))
}
scia_report <- function(result) {
  if(!inherits(result,"scia_result"))stop("A scia_result is required.")
  s <- result$model$schema;a <- .data_codes(result$original,s);b <- .data_codes(result$data,s)
  changed <- vapply(seq_along(a),function(j)sum(a[[j]]!=b[[j]]),integer(1))
  list(summary=data.frame(records=nrow(a),valid_before=result$before$n_valid,valid_after=result$after$n_valid,
    unresolved=result$after$n_invalid,changed_cells=sum(changed),certified_records=sum(result$diagnostics$certified)),
    variables=data.frame(variable=s$variables,changed=changed,rate=if(nrow(a))changed/nrow(a) else 0),
    edits=data.frame(edit=seq_along(result$model$rules),before=result$before$rule_counts,after=result$after$rule_counts),
    methods=as.data.frame(table(result$diagnostics$imputation),stringsAsFactors=FALSE))
}
print.scia_result <- function(x,...) {
  cat("ReSCIA result\n");print(scia_report(x)$summary,row.names=FALSE)
  print(table(x$diagnostics$imputation));invisible(x)
}
scia_example <- function() {
  schema <- scia_schema(list(AGE=as.character(0:99),STACIV=as.character(1:3),WORK=c("1","2",""),
    INCOME=c("0","1","2","")),position=c(1,3,4,5),width=c(2,1,1,1))
  model <- scia_compile(schema,c("AGE(0-13) STACIV<1)","WORK(1) INCOME()",
    "WORK(2) INCOME(1,2)","WORK() INCOME<)"))
  data <- data.frame(AGE=c("12","40","60","35","12","40","35","60"),
    STACIV=c("1","2","2","1","2","2","1","2"),
    WORK=c("2","1","2","1","2","1","1","2"),
    INCOME=c("0","2","0","1","0","","1","2"),stringsAsFactors=FALSE)
  list(model=model,data=data)
}
