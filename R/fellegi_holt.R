# Classical Fellegi-Holt workflow. Covering is used only after an
# unconditional complete edit derivation; direct completion is a separate API.
.fh_complete_for_mutable <- function(model) {
  if (identical(model$derivation_scope,"conditional") || length(model$conditioned_variables)) return(FALSE)
  if (isTRUE(model$complete)) return(TRUE)
  s <- model$schema
  identical(model$derivation_scope,"symbolic_fixed_parameters") &&
    isTRUE(model$mutable_derivation_complete) &&
    identical(model$derivation_variables, s$variables[s$fixity < 9L]) &&
    identical(model$fixed_parameters, s$variables[s$fixity == 9L])
}
.fh_require_complete <- function(model) {
  .assert_model(model)
  if(!.fh_complete_for_mutable(model))
    stop("Fellegi-Holt requires complete derivation, globally or for every mutable field with all fixed parameters retained symbolically. No correction started.")
  if(any(lengths(lapply(model$rules,`[[`,"vars"))==0L))
    stop("The edit system is inconsistent: an empty incompatibility was derived.")
  invisible(model)
}
scia_derive_classic <- function(model, method=c("optimized","reference"),
                                workers=1L, time_limit=600,
                                max_edits=100000L, max_created=200000L,
                                checkpoint=NULL, degenerate=c("stop","domain"),
                                verbose=TRUE) {
  .assert_model(model);method<-match.arg(method);degenerate<-match.arg(degenerate)
  if(identical(model$derivation_scope,"conditional")||length(model$conditioned_variables))
    stop("A conditional residual model cannot replace the original unconditional edits in the classical workflow.")
  if(anyNA(c(time_limit,max_edits,max_created))||any(c(time_limit,max_edits,max_created)<=0))stop("Invalid derivation limits.")
  original <- model
  if(!is.null(model$parallel_derivation$original_model))original<-model$parallel_derivation$original_model
  if(method=="optimized"&&workers>1L) {
    out<-scia_derive_parallel(model,workers,time_limit,max_edits,max_created,checkpoint,verbose=verbose)
  } else {
    if(verbose)message("Complete FH derivation: ",method,"; variables ",length(model$schema$variables))
    z<-.Call("rscia_fh_derive",model$rules,as.integer(model$schema$sizes),
      as.double(time_limit),as.double(max_edits),as.double(max_created),method,PACKAGE="ReSCIA")
    out<-.update_parallel_model(model,z);out$complete<-isTRUE(z$complete)
    out$parallel_derivation<-list(original_model=original,complete=out$complete,
      reason=z$reason,elapsed=z$elapsed,created=z$created,audit=data.frame())
  }
  out$derivation_scope<-"unconditional";out$derivation_method<-method
  arity<-lengths(lapply(out$rules,`[[`,"vars"))
  if(any(arity==0L))stop("FH derivation found contradictory edits. No correction started.")
  if(degenerate=="stop"&&any(arity==1L))
    stop("A unary (degenerate) edit was derived, as rejected by classic SCIA. Review domains, or explicitly select degenerate='domain'.")
  if(!is.null(checkpoint)).save_derivation_checkpoint(list(format="ReSCIA-classic-1",
    model=out,original_model=original,complete=out$complete,method=method),checkpoint)
  if(verbose)message("FH derivation: complete=",out$complete,"; edits=",length(out$rules),
    "; reason=",out$parallel_derivation$reason)
  out
}
.fh_classes <- function(model) {
  s<-model$schema
  explicit<-if(!is.null(model$explicit_edits))model$explicit_edits else model$edits
  rules<-lapply(explicit,.encode_edit,schema=s)
  lapply(seq_along(s$variables),function(j) {
    codes<-s$domains[[j]];pattern<-rep("",length(codes))
    for(r in rules){at<-match(j,r$vars);if(!is.na(at))pattern<-paste0(pattern,as.integer(seq_along(codes)%in%r$values[[at]]))}
    number<-grepl("^[0-9]+$",codes);value<-suppressWarnings(as.double(codes))
    ord<-order(!number,value,codes,na.last=TRUE);group<-integer(length(codes));g<-0L;previous<-NA_integer_
    for(k in ord) {
      adjacent<-!is.na(previous)&&number[k]&&number[previous]&&
        value[k]==value[previous]+1&&pattern[k]==pattern[previous]
      if(!adjacent)g<-g+1L
      group[k]<-g;previous<-k
    }
    list(map=group,groups=unname(split(seq_along(codes),group)))
  })
}
.fh_encoded_classes <- function(encoded,classes) {
  out<-encoded
  for(j in seq_along(classes)){ok<-encoded[,j]>0L;out[ok,j]<-classes[[j]]$map[encoded[ok,j]]}
  out
}
.fh_one_cover <- function(model,observed,weights,algorithm,time_limit,max_nodes,rng_state) {
  z<-.Call("rscia_fh_record",model$rules,as.integer(model$schema$sizes),
    as.integer(observed),as.integer(model$schema$fixity),as.double(weights),algorithm,
    as.double(time_limit),as.double(max_nodes),as.integer(rng_state),PACKAGE="ReSCIA")
  if(!length(z$selected)&&z$status=="optimal") {
    z$reason<-"already_valid";return(z)
  }
  z$reason<-switch(z$status,optimal="proved_minimum_cover",feasible=if(algorithm=="legacy_greedy")"legacy_INSMIN" else "cover_search_limit",
    unknown="cover_search_limit",infeasible="no_cover_under_fixity",randu_out_of_range="legacy_RANDU_out_of_range")
  z
}
.fh_localization <- function(model,input,details,weights,algorithm,rng_state) {
  obs<-.encode_data(input,model$schema)
  diagnostics<-data.frame(record=seq_len(nrow(input)),
    status=vapply(details,`[[`,character(1),"status"),reason=vapply(details,`[[`,character(1),"reason"),
    cost=vapply(details,`[[`,numeric(1),"objective"),lower_bound=vapply(details,`[[`,numeric(1),"lower_bound"),
    n_changed=vapply(details,function(z)length(z$selected),integer(1)),
    fixity_level=vapply(details,function(z)as.integer(z$level),integer(1)),
    elapsed=vapply(details,`[[`,numeric(1),"elapsed"),cached=FALSE,stringsAsFactors=FALSE)
  for(i in seq_along(details)){details[[i]]$changed<-details[[i]]$selected;details[[i]]$witness<-NULL}
  structure(list(details=details,diagnostics=diagnostics,method=paste0("fh_",algorithm),
    weights=weights,variables=model$schema$variables,observed=obs,schema=model$schema,
    model_rules=model$rules,complete_edit_set=isTRUE(model$complete),
    complete_for_mutable=TRUE,fixed_parameters=model$fixed_parameters,
    rng_state=rng_state),class=c("scia_fh_localization","scia_localization"))
}
scia_localize_classic <- function(model,data,algorithm=c("exact_cover","legacy_greedy"),
                                  weights=NULL,time_limit=60,max_nodes=Inf,
                                  legacy_seed=15478327L,workers=1L,chunk_size=100L,
                                  verbose=TRUE) {
  .fh_require_complete(model);algorithm<-match.arg(algorithm);input<-.data_codes(data,model$schema)
  weights<-.named_parameter(weights,model$schema$variables,1,"weights")
  if(anyNA(weights)||any(!is.finite(weights)|weights<=0))stop("Change weights must be positive finite values.")
  if(algorithm=="legacy_greedy"&&any(weights!=1))stop("Original INSMIN uses unit change costs; use exact_cover for weighted covering.")
  if(length(time_limit)!=1L||is.na(time_limit)||time_limit<=0||is.na(max_nodes)||max_nodes<1)stop("Invalid cover search limits.")
  if(algorithm=="exact_cover"&&workers>1L&&nrow(input)>chunk_size) {
    cl<-.parallel_cluster(workers);on.exit(.parallel_close(cl),add=TRUE)
    chunks<-split(seq_len(nrow(input)),ceiling(seq_len(nrow(input))/chunk_size))
    ans<-parallel::parLapply(cl,chunks,function(rows,m,record_data,w,t,n,seed){
      ReSCIA::scia_localize_classic(m,record_data[rows,,drop=FALSE],algorithm="exact_cover",weights=w,
        time_limit=t,max_nodes=n,legacy_seed=seed,workers=1L,verbose=FALSE)$details
    },m=model,record_data=input,w=weights,t=time_limit,n=max_nodes,seed=legacy_seed)
    return(.fh_localization(model,input,unlist(ans,recursive=FALSE),weights,algorithm,legacy_seed))
  }
  observed<-.encode_data(input,model$schema);details<-vector("list",nrow(input));state<-legacy_seed
  for(i in seq_len(nrow(input))) {
    details[[i]]<-.fh_one_cover(model,observed[i,],weights,algorithm,time_limit,max_nodes,state)
    state<-details[[i]]$rng_state
    if(verbose&&i%%1000L==0L)message("FH localisation: ",i,"/",nrow(input))
  }
  .fh_localization(model,input,details,weights,algorithm,state)
}
.fh_uniform <- function(state,stream) {
  z<-.Call("rscia_fh_randu",as.integer(state[[stream]]),PACKAGE="ReSCIA")
  state[[stream]]<-z$state
  if(!is.finite(z$uniform)||z$uniform<0)stop("The original RANDU produced an out-of-range value; no replacement RNG was silently used.")
  min(z$uniform,1)
}
scia_impute_classic <- function(model,data,localization=NULL,donors=NULL,
                                 algorithm=c("exact_cover","legacy_greedy"),weights=NULL,
                                 workers=1L,time_limit=60,max_nodes=Inf,
                                 imputation=c("all","enlarged","sequential"),
                                 reservoir_size=2000L,max_donations=Inf,
                                 marginal_weights=NULL,pesi_adjustments=NULL,
                                 donor_usage=NULL,legacy_seed=15478327L,
                                 verbose=TRUE,legacy_rescue=TRUE,frequency_data=NULL) {
  .fh_require_complete(model);algorithm<-match.arg(algorithm);imputation<-match.arg(imputation)
  s<-model$schema;vars<-s$variables;p<-length(vars);input<-.data_codes(data,s);out<-input
  if(length(reservoir_size)!=1L||is.na(reservoir_size)||reservoir_size<1||reservoir_size!=floor(reservoir_size)||
     length(max_donations)!=1L||is.na(max_donations)||max_donations<=0)stop("Invalid donor parameters.")
  weights<-.named_parameter(weights,vars,1,"weights")
  if(anyNA(weights)||any(!is.finite(weights)|weights<=0))stop("Invalid change costs.")
  if(algorithm=="legacy_greedy"&&any(weights!=1))stop("Original INSMIN requires unit change costs.")
  before<-scia_check(model,input);observed<-.encode_data(input,s)
  if(is.null(donors))donors<-input[before$valid,,drop=FALSE]
  donors<-.data_codes(donors,s)
  if(nrow(donors)&&!all(scia_check(model,donors)$valid))stop("Supplied donors must satisfy the complete edits.")
  classes<-.fh_classes(model);donor_codes<-.encode_data(donors,s)
  donor_classes<-.fh_encoded_classes(donor_codes,classes)
  observed_classes<-.fh_encoded_classes(observed,classes)
  used<-if(is.null(donor_usage))numeric(nrow(donors)) else as.double(donor_usage)
  if(length(used)!=nrow(donors)||anyNA(used)||any(used<0|used>max_donations))stop("Invalid donor counters.")
  state<-new.env(parent=emptyenv());state$cover<-as.integer(legacy_seed)
  state$force<-15478327L;state$interval<-98543218L;state$cursor<-0L
  details<-if(is.null(localization))vector("list",nrow(input)) else localization$details
  if(!is.null(localization)&&(!inherits(localization,"scia_fh_localization")||
    !identical(localization$observed,observed)||!identical(localization$schema,s)||
    !identical(localization$model_rules,model$rules)||
    !isTRUE(all.equal(as.double(localization$weights),as.double(weights)))))stop("Localisation belongs to different data, edits, fixity or costs.")
  if(is.null(localization)&&algorithm=="exact_cover") {
    localization<-scia_localize_classic(model,input,algorithm,weights,time_limit,max_nodes,
      legacy_seed,workers,verbose=verbose);details<-localization$details
  }
  frequency_codes<-if(is.null(frequency_data))observed else .encode_data(frequency_data,s)
  frequencies<-lapply(seq_len(p),function(j) {
    raw<-tabulate(frequency_codes[,j],nbins=s$sizes[j]);f<-numeric(s$sizes[j])
    for(ids in classes[[j]]$groups)f[ids]<-max(1,sum(raw[ids]))/length(ids)
    f
  })
  if(length(pesi_adjustments))for(a in pesi_adjustments) {
    j<-match(a$variable,vars);if(is.na(j)||!is.finite(a$factor)||a$factor<0)stop("Invalid PESI adjustment.")
    ids<-match(a$codes,s$domains[[j]]);if(anyNA(ids))stop("PESI code outside domain.")
    frequencies[[j]][ids]<-frequencies[[j]][ids]*a$factor
  }
  if(length(marginal_weights))for(v in names(marginal_weights)) {
    j<-match(v,vars);a<-marginal_weights[[v]]
    if(is.na(j)||is.null(names(a))||anyNA(a)||any(!is.finite(a)|a<0))stop("Invalid marginal weights.")
    ids<-match(.codes(names(a)),s$domains[[j]]);if(anyNA(ids)||anyDuplicated(ids))stop("Invalid marginal codes.")
    frequencies[[j]][]<-0;frequencies[[j]][ids]<-a
  }
  pools<-new.env(parent=emptyenv())
  pool_for<-function(i) {
    key<-if(length(s$keys))paste(input[i,s$keys,drop=TRUE],collapse="\034") else "all"
    if(exists(key,pools,inherits=FALSE))return(get(key,pools))
    ids<-seq_len(nrow(donors));for(v in s$keys)ids<-ids[donors[[v]][ids]==input[[v]][i]]
    if(length(s$keys))ids<-utils::head(ids,reservoir_size)
    else if(length(ids)>reservoir_size)ids<-ids[1L+(seq_len(reservoir_size)-1L)*floor(length(ids)/reservoir_size)]
    assign(key,ids,pools);ids
  }
  cycle<-function(pool,constraints,match_j=0L,match_codes=integer()) {
    z<-.Call("rscia_fh_donor",donor_codes,as.integer(pool),constraints,as.double(used),
      as.double(max_donations),as.integer(state$cursor),as.integer(match_j),as.integer(match_codes),PACKAGE="ReSCIA")
    state$cursor<-z[2L];z[1L]
  }
  donation_events<-forced_variables<-vector("list",nrow(input));unique_values<-integer(nrow(input))
  imputed<-rep("unchanged",nrow(input));forced_count<-integer(nrow(input));attempts<-integer(nrow(input))
  for(i in seq_len(nrow(input))) {
    if(is.null(localization)) {
      details[[i]]<-.fh_one_cover(model,observed[i,],weights,algorithm,time_limit,max_nodes,state$cover)
      state$cover<-details[[i]]$rng_state
    }
    if(before$valid[i])next
    imputed[i]<-"not_attempted";pool<-pool_for(i)
    mutable<-which(s$fixity<9L)
    legacy_attempts<-algorithm=="legacy_greedy"&&is.null(localization)
    limit<-if(legacy_attempts)5L*(1L+if(isTRUE(legacy_rescue))length(mutable) else 0L) else 1L
    for(attempt in seq_len(limit)) {
      if(attempt>1L&&legacy_attempts) {
        trial<-observed[i,];prefix<-(attempt-1L)%/%5L
        if(prefix>0L)trial[mutable[seq_len(prefix)]]<-0L
        details[[i]]<-.fh_one_cover(model,trial,weights,algorithm,time_limit,max_nodes,state$cover)
        state$cover<-details[[i]]$rng_state
      }
      attempts[i]<-attempt;z<-details[[i]]
      if(!z$status%in%c("optimal","feasible"))break
      selected<-z$selected;remain<-selected;fixed<-setdiff(seq_len(p),selected)
      if(any(s$fixity[selected]==9L))stop("Internal error: a fixed variable entered the cover.")
      original<-observed[i,];value<-original;events<-integer();forced<-character();old_used<-used
      success<-FALSE;kind<-"no_supported_imputation";n_unique<-0L
      # Only edits whose unchanged conditions hold constrain the selected fields.
      context<-.Call("rscia_fh_context",model$rules,as.integer(s$sizes),
        as.integer(original),as.integer(selected),PACKAGE="ReSCIA")
      active<-context$active
      no_marginal<-!any(vars[selected]%in%s$marginal)
      if(imputation=="all"&&no_marginal) {
        compatible<-rep(list(NULL),p)
        for(j in fixed)compatible[[j]]<-as.integer(classes[[j]]$groups[[observed_classes[i,j]]])
        id<-cycle(pool,compatible)
        if(!is.na(id)){value[selected]<-donor_codes[id,selected];used[id]<-used[id]+1;events<-id;success<-TRUE;kind<-"restricted"}
      }
      if(!success&&imputation!="sequential"&&no_marginal) {
        compatible<-context$compatible
        compatible[selected]<-rep(list(NULL),length(selected))
        id<-cycle(pool,compatible)
        if(!is.na(id)){value[selected]<-donor_codes[id,selected];used[id]<-used[id]+1;events<-id;success<-TRUE;kind<-"enlarged"}
      }
      if(!success) {
        success<-TRUE;kind<-"sequential"
        for(j in selected) {
          admissible<-.Call("rscia_fh_allowed",model$rules,as.integer(s$sizes),active,
            as.integer(remain),as.integer(j),PACKAGE="ReSCIA")
          if(!length(admissible)){success<-FALSE;kind<-"no_admissible_class";break}
          id<-NA_integer_
          if(length(admissible)==1L){code<-admissible;n_unique<-n_unique+1L}
          else {
            if(!vars[j]%in%s$marginal) {
              mv<-s$match[j];match_j<-match(mv,vars)
              matching<-nzchar(mv)&&!match_j%in%selected
              compatible<-rep(list(NULL),p);compatible[[j]]<-as.integer(admissible)
              match_codes<-if(matching)classes[[match_j]]$groups[[observed_classes[i,match_j]]] else integer()
              id<-cycle(pool,compatible,if(matching)match_j else 0L,match_codes)
            }
            if(!is.na(id)){code<-donor_codes[id,j];used[id]<-used[id]+1;events<-c(events,id)}
            else {
              masses<-vapply(classes[[j]]$groups,function(ids)sum(frequencies[[j]][intersect(ids,admissible)]),numeric(1))
              if(!is.finite(sum(masses))||sum(masses)<=0){success<-FALSE;kind<-"no_supported_imputation";break}
              u<-.fh_uniform(state,"force");g<-which(cumsum(masses)>=sum(masses)*u & masses>0)[1L]
              ids<-intersect(classes[[j]]$groups[[g]],admissible)
              code<-if(length(ids)==1L)ids else ids[min(length(ids),floor(length(ids)*.fh_uniform(state,"interval"))+1L)]
              forced<-c(forced,vars[j])
            }
          }
          value[j]<-code;remain<-setdiff(remain,j)
          for(k in which(active)) {
            r<-model$rules[[k]];at<-match(j,r$vars)
            if(!is.na(at)&&!code%in%r$values[[at]])active[k]<-FALSE
          }
        }
        if(length(forced)&&success)kind<-"sequential_forced"
      }
      if(success) {
        decoded<-as.data.frame(as.list(.decode_solution(model,value)),stringsAsFactors=FALSE)
        if(!isTRUE(scia_check(model,decoded)$valid[1L]))stop("Internal error: classical imputation failed the complete edits.")
        for(j in seq_len(p))out[[j]][i]<-s$domains[[j]][value[j]]
        donation_events[[i]]<-events;forced_variables[[i]]<-forced;forced_count[i]<-length(forced)
        unique_values[i]<-n_unique;imputed[i]<-kind;break
      }
      used<-old_used;imputed[i]<-kind
    }
    if(verbose&&i%%1000L==0L)message("Classical SCIA imputation: ",i,"/",nrow(input))
  }
  localization<-.fh_localization(model,input,details,weights,algorithm,state$cover)
  after<-scia_check(model,out);diag<-localization$diagnostics
  delta<-vapply(seq_len(p),function(j)input[[j]]!=out[[j]],logical(nrow(input)))
  if(is.null(dim(delta)))delta<-matrix(delta,nrow=nrow(input))
  actual<-as.vector(delta%*%weights);changes<-as.integer(rowSums(delta))
  diag$imputation<-imputed;diag$corrected<-after$valid;diag$actual_changes<-changes
  diag$actual_cost<-ifelse(after$valid,actual,NA_real_);diag$forced<-forced_count
  diag$uniform_fallback<-0L;diag$unique_value<-unique_values;diag$attempts<-attempts
  diag$certified<-after$valid & diag$status=="optimal" & abs(actual-diag$cost)<=1e-8
  original_out<-if(is.data.frame(data))data else input
  for(v in vars)original_out[[v]]<-out[[v]]
  structure(list(data=original_out,original=data,model=model,before=before,after=after,
    localization=localization,diagnostics=diag,donor_usage=used,donor_ids=donation_events,
    forced_variables=forced_variables,derivation_complete=isTRUE(model$complete),
    mutable_derivation_complete=TRUE,
    workflow="fellegi_holt_complete_then_cover",parameters=list(algorithm=algorithm,
      derivation_method=model$derivation_method,imputation=imputation,reservoir_size=reservoir_size,
      max_donations=max_donations,weights=weights,legacy_seed=legacy_seed)),class="scia_result")
}
