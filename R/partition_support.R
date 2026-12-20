# Exact backward support messages are unconditional edits on separator fields.
# No record values, imputed values or fitted probabilities enter preparation.
.fh_partition_controls <- function(control) {
  defaults <- list(target_size=30L, max_bag_size=75L, max_separator=Inf,
    prefer_single=TRUE, single_only=FALSE, order=NULL,
    max_bag_log2=Inf, max_separator_log2=Inf, risk_slack=1,
    adaptive=TRUE, allow_reorder=TRUE, max_candidates=24L,
    probe_time_limit=5, planning_time_limit=900, derivation_time_limit=120,
    extension_quantum=20, derivation_workers=1L,
    closure_scope="full",
    initial_plan="scored",
    metadata_time_limit=30,
    max_edits=100000L, max_created=200000L,
    cache_dir=NULL, resume_from=NULL, certify_global=FALSE)
  if (!is.list(control) || (length(control) &&
      (is.null(names(control)) || any(!nzchar(names(control))) || anyDuplicated(names(control)))) ||
      any(!names(control) %in% names(defaults)))
    stop("Unknown classical partition control; record-conditional derivation is not used.")
  out <- utils::modifyList(defaults, control, keep.null=TRUE)
  out$closure_scope <- match.arg(out$closure_scope,c("full","mutable"))
  out$initial_plan <- match.arg(out$initial_plan,c("scored","hierarchy"))
  for (v in c("target_size", "max_bag_size", "max_candidates", "max_edits", "max_created", "derivation_workers")) {
    x <- out[[v]]
    if (length(x) != 1L || is.na(x) || !is.finite(x) || x < 1 || x != floor(x))
      stop("Invalid partition control: ", v)
  }
  for (v in c("probe_time_limit", "planning_time_limit", "derivation_time_limit", "extension_quantum", "metadata_time_limit")) {
    x <- out[[v]]
    if (length(x) != 1L || is.na(x) || !is.finite(x) || x <= 0)
      stop("Partition time limits must be finite positive seconds: ", v)
  }
  for (v in c("max_separator", "max_bag_log2", "max_separator_log2", "risk_slack")) {
    x <- out[[v]]
    if (length(x) != 1L || is.na(x) || x < 0 ||
        (v == "max_separator" && x != floor(x))) stop("Invalid partition limit: ", v)
  }
  for (v in c("adaptive", "allow_reorder", "prefer_single", "single_only", "certify_global"))
    if (length(out[[v]]) != 1L || !is.logical(out[[v]]) || is.na(out[[v]]))
      stop("Partition flags must be TRUE or FALSE: ", v)
  for (v in c("cache_dir", "resume_from"))
    if (!is.null(out[[v]]) && (length(out[[v]]) != 1L || !is.character(out[[v]]) ||
        is.na(out[[v]]) || !nzchar(out[[v]]))) stop("Invalid partition path: ", v)
  out
}
.fh_fingerprint <- function(x) {
  file <- tempfile("rscia_signature_")
  on.exit(unlink(file), add=TRUE)
  saveRDS(x, file, compress=FALSE, version=3)
  unname(tools::md5sum(file))
}
.fh_template_signature <- function(model, method, scope="full") {
  result <- list(format="ReSCIA-FH-unconditional-0.6", schema=model$schema,
    rules=sort(.rule_keys(model$rules)), method=method)
  if(scope=="mutable")result$symbolic_generators <- model$schema$variables[model$schema$fixity<9L]
  result
}
.fh_cache_store <- function(entry, cache) {
  file <- file.path(cache, paste0(.fh_fingerprint(entry$signature), ".rds"))
  .save_derivation_checkpoint(entry, file)
  invisible(entry)
}
.fh_check_degenerate <- function(model, degenerate) {
  arity <- lengths(lapply(model$rules, `[[`, "vars"))
  if (any(arity == 0L)) stop("Contradictory edits: no record editing started.")
  if (degenerate == "stop" && any(arity == 1L))
    stop("A unary edit was derived. Classic SCIA rejects it; review domains or explicitly set degenerate='domain'.")
}
.fh_resume_classic <- function(model, template, method, seconds, max_edits,
                               max_created, degenerate) {
  pending <- if (identical(model$generation$derivation_strategy, "agenda"))
    as.integer(model$generation$pending_variables) else NULL
  z <- .Call("rscia_fh_derive_resume", model$rules,
    as.integer(model$schema$sizes), as.double(seconds), as.double(max_edits),
    as.double(max_created), method, pending, PACKAGE="ReSCIA")
  out <- .update_parallel_model(model, z)
  out$complete <- isTRUE(z$complete)
  out$derivation_scope <- "unconditional"; out$derivation_method <- method
  out$parallel_derivation <- list(original_model=template, complete=out$complete,
    reason=z$reason, elapsed=z$elapsed, created=z$created, audit=data.frame())
  .fh_check_degenerate(out, degenerate)
  out
}
.fh_derive_mutable <- function(model, template, method, seconds, max_edits,
                               max_created, degenerate, trusted=FALSE) {
  variables <- which(model$schema$fixity<9L)
  pending <- if (trusted && identical(model$generation$derivation_strategy,"agenda_scope"))
    as.integer(model$generation$pending_variables) else NULL
  z <- .Call("rscia_fh_derive_scope",model$rules,as.integer(model$schema$sizes),
    as.double(seconds),as.double(max_edits),as.double(max_created),method,
    as.integer(variables),isTRUE(trusted),pending,PACKAGE="ReSCIA")
  out <- .update_parallel_model(model,z)
  # This is NOT a full closure over fixed parameters. Covering is complete for
  # every mutable field, simultaneously for every assignment of the parameters.
  out$complete <- FALSE
  out$mutable_derivation_complete <- isTRUE(z$complete)
  out$derivation_scope <- "symbolic_fixed_parameters"
  out$derivation_variables <- out$schema$variables[variables]
  out$fixed_parameters <- out$schema$variables[out$schema$fixity==9L]
  out$derivation_method <- method
  out$parallel_derivation <- list(original_model=template,complete=z$complete,
    reason=z$reason,elapsed=z$elapsed,created=z$created,audit=data.frame())
  .fh_check_degenerate(out,degenerate)
  out
}
.fh_cached_closure <- function(template, method, control, total_seconds,
                               remaining_seconds, workers, degenerate,
                               quantum=Inf, budget_origin=NULL) {
  signature <- .fh_template_signature(template, method, control$closure_scope)
  file <- file.path(control$cache_dir, paste0(.fh_fingerprint(signature), ".rds"))
  hit <- file.exists(file)
  if (hit) {
    entry <- readRDS(file)
    if (!identical(entry$format, "ReSCIA-closure-cache-1") ||
        !identical(entry$signature, signature)) stop("Invalid partition cache entry: ", file)
    .fh_check_degenerate(entry$model, degenerate)
  } else {
    entry <- list(format="ReSCIA-closure-cache-1", signature=signature,
      template=template, model=template, seconds=0,
      created=length(template$rules), calls=0L)
  }
  key <- basename(file)
  baseline <- 0
  if (!is.null(budget_origin)) {
    if (!exists(key, budget_origin, inherits=FALSE)) assign(key, entry$seconds, budget_origin)
    baseline <- get(key, budget_origin, inherits=FALSE)
  }
  with_meta <- function(entry, used_seconds=0, run_workers=0L) c(entry,
    list(cache_hit=hit, session_seconds=max(0, entry$seconds-baseline),
      call_seconds=used_seconds, run_workers=run_workers))
  if (.fh_complete_for_mutable(entry$model)) {
    if (length(entry$model$rules) > control$max_edits || entry$created > control$max_created) {
      entry$model$complete <- FALSE
      entry$model$mutable_derivation_complete <- FALSE
      entry$model$parallel_derivation$reason <- "cached_closure_exceeds_limits"
    }
    return(with_meta(entry))
  }
  seconds <- min(baseline + total_seconds - entry$seconds, remaining_seconds, quantum)
  capacity <- control$max_created - entry$created
  if (seconds <= 0 || capacity <= 0 || length(entry$model$rules) > control$max_edits) {
    entry$model$complete <- FALSE
    entry$model$mutable_derivation_complete <- FALSE
    entry$model$parallel_derivation$reason <- if (remaining_seconds <= 0)
      "planning_time_limit" else if (seconds <= 0) "time_limit" else
        if (capacity <= 0) "created_limit" else "edit_limit"
    return(with_meta(entry))
  }
  seed <- entry$model
  count <- length(seed$rules)
  active_workers <- if (seconds >= 30 && count >= 100L)
    min(workers, control$derivation_workers) else 1L
  begin <- proc.time()[[3L]]
  trusted <- entry$calls > 0L && !is.null(seed$generation$ids)
  if (control$closure_scope=="mutable") {
    active_workers <- 1L
    out <- .fh_derive_mutable(seed,template,method,seconds,
      control$max_edits,count+capacity,degenerate,trusted)
  } else if (active_workers == 1L && trusted) out <- .fh_resume_classic(seed,
    template, method, seconds, control$max_edits, count + capacity, degenerate) else
    out <- scia_derive_classic(seed, method=method, workers=active_workers,
      time_limit=seconds, max_edits=control$max_edits,
      max_created=count + capacity, degenerate=degenerate, verbose=FALSE)
  spent <- proc.time()[[3L]] - begin
  entry$seconds <- entry$seconds + spent
  entry$created <- entry$created + max(0, out$parallel_derivation$created - count)
  entry$calls <- entry$calls + 1L
  entry$model <- out
  .fh_cache_store(entry, control$cache_dir)
  with_meta(entry, spent, active_workers)
}
.fh_support_template <- function(origin, plan, i, support) {
  base <- .hierarchy_model(origin, plan, i)
  if (length(support) && any(!unique(unlist(lapply(support, names))) %in% base$schema$variables))
    stop("Backward support escaped the separator bag.")
  scia_compile(base$schema, c(base$edits, support), simplify=FALSE)
}
.fh_project_complete <- function(model, keep) {
  .fh_require_complete(model)
  # For a full FH closure the edits mentioning only keep are an exact
  # representation of the complement of the existential projection onto keep.
  at <- which(model$schema$variables %in% keep)
  select <- vapply(model$rules, function(r) all(r$vars %in% at), logical(1))
  model$edits[select]
}
.fh_root_consistency <- function(origin, message, seconds) {
  if(!length(message))return(list(status="optimal",method="empty_exact_root_projection",witness=list()))
  if(seconds<=0)return(list(status="unknown",method="metadata_only_feasibility"))
  variables <- unique(unlist(lapply(message,names),use.names=FALSE))
  root <- scia_compile(scia_schema(origin$schema$domains[variables]),message,simplify=FALSE)
  # This is solely a consistency audit of metadata parameters, never a repair
  # of an observed record or an alternative correction algorithm.
  z <- scia_feasible(root,method="native",time_limit=seconds)
  list(status=z$status,method="metadata_only_feasibility",witness=z$witness,elapsed=z$elapsed)
}
.fh_import_partition_cache <- function(path, origin, control, method) {
  if (is.null(path)) return(invisible(NULL))
  if (!file.exists(path)) stop("Partition checkpoint not found: ", path)
  old <- readRDS(path)
  if (!old$format %in% c("ReSCIA-classic-partitions-1", "ReSCIA-classic-partitions-2")) {
    adjacent <- paste0(path, ".partitions.rds")
    if (!file.exists(adjacent)) stop("Supply a partition checkpoint or its global checkpoint.")
    old <- readRDS(adjacent)
  }
  previous <- old$original_model
  if (is.null(previous) || !identical(previous$schema, origin$schema) ||
      !identical(sort(.rule_keys(previous$rules)), sort(.rule_keys(origin$rules))))
    stop("Partition checkpoint metadata, strata or fixity differ from the selected project.")
  if (!is.null(old$controls$cache_dir) && dir.exists(old$controls$cache_dir)) {
    source_files <- list.files(old$controls$cache_dir, pattern="^[a-f0-9]{32}\\.rds$", full.names=TRUE)
    for (file in source_files) {
      target <- file.path(control$cache_dir, basename(file))
      if (!file.exists(target) && normalizePath(file, winslash="/") !=
          normalizePath(target, winslash="/", mustWork=FALSE)) file.copy(file, target)
    }
  }
  # Old complete base closures can be reused if the new augmented template is
  # identical. They never substitute for a closure containing new support edits.
  if (identical(old$format, "ReSCIA-classic-partitions-1")) {
    for (i in seq_along(old$models)) {
      m <- old$models[[i]]
      if (is.null(m) || !isTRUE(m$complete)) next
      template <- .hierarchy_model(origin, old$plan, i)
      if (!identical(m$schema, template$schema)) next
      entry <- list(format="ReSCIA-closure-cache-1",
        signature=.fh_template_signature(template, method), template=template,
        model=m, seconds=m$parallel_derivation$elapsed,
        created=m$parallel_derivation$created, calls=1L)
      if (!file.exists(file.path(control$cache_dir,
          paste0(.fh_fingerprint(entry$signature), ".rds")))) .fh_cache_store(entry, control$cache_dir)
    }
  }
  invisible(NULL)
}

scia_prepare_partitions <- function(model, control=list(), workers=1L,
                                    derivation=c("optimized", "reference"),
                                    degenerate=c("stop", "domain"),
                                    checkpoint=NULL, verbose=TRUE) {
  if (inherits(model, "scia_project")) model <- model$model
  .assert_model(model)
  if (identical(model$derivation_scope, "conditional") || length(model$conditioned_variables))
    stop("Adaptive classical preparation requires unconditional original edits.")
  if (!is.null(model$parallel_derivation$original_model)) model <- model$parallel_derivation$original_model
  method <- match.arg(derivation); degenerate <- match.arg(degenerate)
  workers <- .parallel_workers(workers); control <- .fh_partition_controls(control)
  if (is.null(control$cache_dir)) control$cache_dir <- if (is.null(checkpoint))
    tempfile("ReSCIA_partition_cache_") else file.path(dirname(checkpoint), "PARTITION_CACHE")
  dir.create(control$cache_dir, recursive=TRUE, showWarnings=FALSE)
  control$cache_dir <- normalizePath(control$cache_dir, winslash="/", mustWork=TRUE)
  .fh_import_partition_cache(control$resume_from, model, control, method)
  begin <- proc.time()[[3L]]
  left <- function() max(0, control$planning_time_limit - (proc.time()[[3L]] - begin))
  state <- list(format="ReSCIA-classic-partitions-2", original_model=model,
    controls=control, plan=NULL, models=list(), messages=list(),
    derivation=data.frame(), attempts=list(), audit=data.frame(),
    separator_guards_complete=FALSE, editing_started=FALSE,
    status="incomplete", reason="not_started", seconds=0)
  save <- function() {
    state$seconds <<- proc.time()[[3L]] - begin
    .save_derivation_checkpoint(state, checkpoint)
  }
  finish <- function(reason, ready=FALSE) {
    if(ready) {
      audit <- .fh_root_consistency(model,state$messages[[1L]],
        min(left(),control$metadata_time_limit))
      state$root_consistency <<- audit
      if(audit$status=="infeasible")stop("Contradictory edits: the fixed-parameter metadata admits no state. No correction started.")
      if(!audit$status%in%c("optimal","feasible")) {
        ready <- FALSE;reason <- "root_parameter_consistency_unverified"
      }
    }
    state$status <<- if (ready) "ready" else "incomplete"
    state$reason <<- reason
    if (ready) {
      state$separator_guards_complete <<- TRUE
      state$full_local_closures_complete <<- all(vapply(state$models,
        function(m)isTRUE(m$complete),logical(1)))
      state$plan$validated <<- TRUE
      state$plan$reason <<- if(state$full_local_closures_complete)
        "complete_unconditional_closures_and_backward_support" else
        "complete_mutable_FH_closures_and_symbolic_backward_support"
    }
    if (!is.null(state$plan) && nrow(state$derivation)) {
      state$plan$table$unconditional_complete <<- vapply(state$models,
        function(m)isTRUE(m$complete),logical(1))
      state$plan$table$mutable_FH_complete <<- state$derivation$complete
      state$plan$table$plan_accepted <<- ready
    }
    save()
    structure(state, class="scia_partition_preparation")
  }
  effective <- .fh_effective_domains(model)
  n <- length(effective)
  natural <- seq_len(n)
  if (!is.null(control$order)) {
    if (!is.character(control$order) || length(control$order) != n ||
        anyDuplicated(control$order) || !setequal(control$order, model$schema$variables))
      stop("partition$order must list every original variable exactly once.")
    orders <- list(specified=match(control$order, model$schema$variables))
  } else {
    orders <- list(questionnaire=natural)
    if (control$allow_reorder && control$adaptive) {
      orders$minfill <- .fh_minfill_order(model, effective)
      adjacency <- .fh_adjacency(model)
      connectivity <- as.vector(adjacency %*% log2(pmax(2, effective)))
      orders$hub_first <- order(-connectivity, seq_len(n))
      orders$reverse <- rev(natural)
    }
  }
  queue <- list(); seen <- character(); tested <- list()
  budget_origin <- new.env(parent=emptyenv())
  identity_plan <- function(plan) paste(paste(plan$order, collapse=","),
    paste(plan$cuts, collapse=","), sep="|")
  enqueue <- function(plans) {
    for (p in plans) {
      if (is.null(p) || length(p$bags) < 2L) next
      key <- identity_plan(p)
      queued <- vapply(queue, identity_plan, character(1))
      if (!key %in% c(seen, queued)) queue[[length(queue) + 1L]] <<- p
    }
  }
  for (name in names(orders)) {
    if (left() <= 0) break
    st <- .fh_partition_structure(model, orders[[name]], effective)
    if(control$initial_plan=="hierarchy"&&identical(orders[[name]],orders[[1L]])) {
      seed <- scia_partition_hierarchy(model,target_size=control$target_size,
        max_bag_size=control$max_bag_size,max_separator=control$max_separator,
        prefer_single=control$prefer_single,single_only=control$single_only,
        order=model$schema$variables[orders[[name]]])
      if(seed$status=="ready") {
        proposal <- .fh_plan_from_cuts(model,st,as.integer(cumsum(lengths(seed$owned))),name)
        limits_ok <- all(vapply(seq_along(proposal$cuts),function(i) {
          start <- if(i==1L)0L else proposal$cuts[i-1L]
          .fh_interval_allowed(.fh_interval(model,st,start,proposal$cuts[i]),control)
        },logical(1)))
        if(limits_ok){proposal$initial_seed<-TRUE;enqueue(list(proposal))}
      }
    }
    targets <- control$target_size
    if (control$adaptive) targets <- unique(pmax(1L,
      as.integer(floor(control$target_size / 2^(0:ceiling(log2(control$target_size)))))))
    for (target in targets) {
      if (left() <= 0) break
      c <- control; c$target_size <- target
      proposal <- .fh_choose_plan(model, st, c, name)
      if (!is.null(proposal)) proposal$target <- target
      enqueue(list(proposal))
    }
    if (verbose) message("Adaptive structural proposals: ", name, "; queued ", length(queue))
  }
  if (!length(queue)) return(finish(if (left() <= 0) "partition_planning_time_limit" else
    "no_structural_partition_within_limits"))
  walk <- function(plan, phase, allowance, quantum=Inf, round=0L) {
    state$plan <<- plan
    k <- length(plan$bags)
    state$models <<- vector("list", k); state$messages <<- vector("list", k)
    report <- data.frame(partition=plan$table$partition,
      complete=FALSE, reason="pending", edits=NA_integer_,
      input_edits=NA_integer_, support_edits=NA_integer_,
      seconds=0, session_seconds=0, call_seconds=0, created=0,
      cache_hit=FALSE, run_workers=0L, stringsAsFactors=FALSE)
    support <- list(); failed <- NA_integer_
    visit_begin <- proc.time()[[3L]]
    visit_left <- function() max(0, quantum-(proc.time()[[3L]]-visit_begin))
    if (verbose) message("FH partition verification ", length(state$attempts) + 1L,
      " (", phase, if(round>0L)paste0(" round ",round) else "",
      "): ", k, " sections; order=", plan$order_label)
    for (i in rev(seq_len(k))) {
      if (left() <= 0) { failed <- i; report$reason[i] <- "planning_time_limit"; break }
      if (visit_left() <= 0) { failed <- i; report$reason[i] <- "visit_time_limit"; break }
      template <- .fh_support_template(model, plan, i, support)
      entry <- .fh_cached_closure(template, method, control, allowance,
        min(left(), visit_left()), workers, degenerate,
        quantum=visit_left(), budget_origin=budget_origin)
      m <- entry$model
      state$models[[i]] <<- m
      why <- if (.fh_complete_for_mutable(m)) "complete" else m$parallel_derivation$reason
      if (is.null(why)) why <- "not_started"
      report[i, ] <- list(plan$table$partition[i], .fh_complete_for_mutable(m), why,
        length(m$rules), length(template$rules), length(support),
        entry$seconds, entry$session_seconds, entry$call_seconds, entry$created,
        entry$cache_hit, entry$run_workers)
      event <- cbind(data.frame(attempt=length(state$attempts) + 1L, phase=phase,
        round=round, owned=length(plan$owned[[i]]), bag_size=length(plan$bags[[i]])), report[i, , drop=FALSE])
      state$audit <<- rbind(state$audit, event)
      state$derivation <<- report
      if (!.fh_complete_for_mutable(m)) { failed <- i; save(); break }
      support <- .fh_project_complete(m, model$schema$variables[plan$incoming[[i]]])
      state$messages[[i]] <<- support
      if (verbose) message("  ", plan$table$partition[i], ": complete; edits=", length(m$rules),
        "; support to previous=", length(support), "; seconds=", round(entry$seconds, 3),
        if (entry$cache_hit) "; cache reused" else "")
      save()
    }
    state$derivation <<- report
    result <- list(plan=plan, phase=phase, round=round, failed=failed, report=report,
      visit_seconds=proc.time()[[3L]]-visit_begin,
      complete=is.na(failed) && all(report$complete))
    state$attempts[[length(state$attempts) + 1L]] <<- result
    save()
    result
  }
  probe <- if (control$adaptive) min(control$probe_time_limit, control$derivation_time_limit) else
    control$derivation_time_limit
  run_pilot <- function() {
    tried_orders <- vapply(tested, function(x) x$plan$order_label, character(1))
    family <- function(p) paste(p$order_label, ceiling(log2(length(p$bags))), sep="|")
    tried_families <- vapply(tested, function(x) family(x$plan), character(1))
    fresh <- !vapply(queue, function(x) x$order_label, character(1)) %in% tried_orders
    fresh_family <- !vapply(queue, family, character(1)) %in% tried_families
    initial_seed <- vapply(queue,function(x)isTRUE(x$initial_seed),logical(1))
    ranks <- order(!initial_seed, if (any(fresh)) !fresh else rep(FALSE, length(queue)),
      if (any(fresh_family)) !fresh_family else rep(FALSE, length(queue)),
      vapply(queue, function(x)
      x$structural_score + log2(1 + length(x$bags)), numeric(1)),
      vapply(queue, function(x) length(x$bags), integer(1)),
      vapply(queue, `[[`, numeric(1), "total_score"))
    plan <- queue[[ranks[1L]]]; queue <<- queue[-ranks[1L]]
    seen <<- c(seen, identity_plan(plan))
    result <- walk(plan, "pilot", probe)
    tested[[length(tested) + 1L]] <<- result
    if (result$complete) return(TRUE)
    if (verbose) message("  Proposal rejected: ", plan$table$partition[result$failed],
      "; ", result$report$reason[result$failed], "; searching different boundaries.")
    if (control$adaptive && left()>0)
      enqueue(.fh_refine_plans(model, plan, result$failed, control))
    FALSE
  }
  initial <- if (control$adaptive) max(1L, ceiling(control$max_candidates/2)) else 1L
  while (length(queue) && length(tested)<initial && left()>0) {
    if (run_pilot()) return(finish("ready", TRUE))
  }
  eligible <- function(x) {
    if (is.na(x$failed)) return(FALSE)
    r <- x$report[x$failed, , drop=FALSE]
    r$reason %in% c("time_limit","not_started","visit_time_limit","planning_time_limit") &&
      r$session_seconds < control$derivation_time_limit && r$created < control$max_created
  }
  round <- 0L
  while (control$adaptive && left()>0) {
    round <- round+1L
    live <- which(vapply(tested, eligible, logical(1)))
    ranks <- live[order(vapply(tested[live], function(x)
      length(x$plan$bags[[x$failed]]), integer(1)),
      vapply(tested[live], function(x) {
        n <- x$report$input_edits[x$failed]
        if (is.na(n)) Inf else n
      }, numeric(1)))]
    progress <- FALSE
    for (j in ranks) {
      old <- tested[[j]]
      result <- walk(old$plan, "extended", control$derivation_time_limit,
        quantum=control$extension_quantum, round=round)
      tested[[j]] <- result
      if (result$complete) return(finish("ready", TRUE))
      progress <- progress || result$visit_seconds>0
      if (verbose) message("  Yielded: ", result$plan$table$partition[result$failed],
        "; ",result$report$reason[result$failed],"; giving other plans a turn.")
      if (left()<=0) break
      if (result$failed!=old$failed || round==1L)
        enqueue(.fh_refine_plans(model, result$plan, result$failed, control))
    }
    # Leave room for genuinely new boundaries after extended feedback. The
    # initial pilots cannot consume every distinct-candidate slot.
    new_probes <- if (length(live)) 2L else control$max_candidates
    for (i in seq_len(new_probes)) {
      if (!length(queue)||length(tested)>=control$max_candidates||left()<=0) break
      if (run_pilot()) return(finish("ready", TRUE))
      progress <- TRUE
    }
    if (!progress || (!any(vapply(tested,eligible,logical(1))) &&
        (!length(queue)||length(tested)>=control$max_candidates))) break
  }
  finish(if (left() <= 0) "partition_planning_time_limit" else "no_completed_supported_partition")
}
print.scia_partition_preparation <- function(x, ...) {
  cat("Adaptive classical partition preparation:", x$status, "\nReason:", x$reason, "\n")
  cat("FH derivation scope:",x$controls$closure_scope,
    "; full bag closures complete:",isTRUE(x$full_local_closures_complete),"\n")
  cat("Backward separator support complete:", isTRUE(x$separator_guards_complete), "\n")
  if (!is.null(x$plan)) print(x$plan)
  if (nrow(x$derivation)) print(x$derivation, row.names=FALSE)
  invisible(x)
}
