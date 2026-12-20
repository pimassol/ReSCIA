# Structural scores rank proposals. Only completed derivations accept a plan.
# No score below is a bound on the running time of FH edit generation.
.fh_effective_domains <- function(model) {
  s <- model$schema
  vapply(seq_along(s$variables), function(v) {
    signatures <- rep("", s$sizes[v])
    for (r in model$rules) {
      at <- match(v, r$vars)
      if (!is.na(at)) signatures <- paste0(signatures,
        as.integer(seq_len(s$sizes[v]) %in% r$values[[at]]))
    }
    length(unique(signatures))
  }, integer(1))
}
.fh_adjacency <- function(model) {
  n <- length(model$schema$variables)
  a <- matrix(FALSE, n, n)
  for (r in model$rules) a[r$vars, r$vars] <- TRUE
  diag(a) <- FALSE
  a
}
.fh_minfill_order <- function(model, effective) {
  a <- .fh_adjacency(model)
  remaining <- seq_along(effective)
  eliminated <- integer()
  weight <- log2(pmax(2, effective))
  while (length(remaining)) {
    score <- vapply(remaining, function(v) {
      neighbours <- setdiff(remaining[a[v, remaining]], v)
      if (length(neighbours) < 2L) return(0)
      absent <- !a[neighbours, neighbours, drop=FALSE]
      sum((outer(weight[neighbours], weight[neighbours]) * absent)[upper.tri(absent)])
    }, numeric(1))
    volume <- vapply(remaining, function(v)
      sum(weight[c(v, remaining[a[v, remaining]])]), numeric(1))
    v <- remaining[order(score, volume, remaining)[1L]]
    neighbours <- setdiff(remaining[a[v, remaining]], v)
    a[neighbours, neighbours] <- TRUE
    diag(a) <- FALSE
    eliminated <- c(eliminated, v)
    remaining <- setdiff(remaining, v)
  }
  # Correction starts with the variables retained longest by elimination.
  rev(eliminated)
}
.fh_partition_structure <- function(model, order, effective) {
  n <- length(order)
  a <- .fh_adjacency(model)
  pinned <- which(model$schema$fixity == 9L)
  frontier <- vector("list", n + 1L)
  for (cut in 0:n) {
    past <- utils::head(order, cut)
    future <- utils::tail(order, n - cut)
    cross <- if (length(past) && length(future))
      past[rowSums(a[past, future, drop=FALSE]) > 0L] else integer()
    # Absolute fixity and stratum fields remain symbolic parameters throughout.
    frontier[[cut + 1L]] <- sort(unique(c(cross, pinned)))
  }
  position <- match(seq_len(n), order)
  last <- vapply(model$rules, function(r)
    if (length(r$vars)) max(position[r$vars]) else 1L, integer(1))
  list(order=order, frontier=frontier, last=last, effective=effective)
}
.fh_interval <- function(model, structure, start, end) {
  s <- model$schema
  owned <- structure$order[seq.int(start + 1L, end)]
  incoming <- structure$frontier[[start + 1L]]
  outgoing <- structure$frontier[[end + 1L]]
  logical <- sort(unique(c(incoming, owned)))
  refs <- unname(s$match[logical]); refs <- refs[nzchar(refs)]
  context <- setdiff(match(unique(c(s$keys, refs)), s$variables), logical)
  bag <- sort(unique(c(logical, context)))
  ids <- which(structure$last > start & structure$last <= end)
  log_bag <- sum(log2(structure$effective[bag]))
  log_separator <- sum(log2(structure$effective[outgoing]))
  # Weighted state volume is a risk proxy, not a time prediction. A small
  # tie-break on edit count distinguishes equally wide candidate intervals.
  risk <- log_bag + 0.25 * log_separator + 0.25 * log2(1 + length(ids))
  list(owned=owned, incoming=incoming, outgoing=outgoing,
    logical=logical, context=context, bag=bag, ids=ids,
    log_bag=log_bag, log_separator=log_separator, risk=risk)
}
.fh_interval_allowed <- function(x, control, separator=control$max_separator) {
  length(x$owned) <= control$target_size &&
    length(x$bag) <= control$max_bag_size &&
    length(x$incoming) <= separator && length(x$outgoing) <= separator &&
    x$log_bag <= control$max_bag_log2 &&
    x$log_separator <= control$max_separator_log2 &&
    !(isTRUE(control$single_only) && length(x$incoming) &&
      identical(x$incoming, x$outgoing))
}
.fh_plan_from_cuts <- function(model, structure, cuts, label) {
  n <- length(structure$order)
  if (!length(cuts) || utils::tail(cuts, 1L) != n || any(diff(c(0L, cuts)) <= 0L))
    stop("Invalid adaptive partition boundaries.")
  starts <- c(0L, utils::head(cuts, -1L))
  parts <- Map(function(a, b) .fh_interval(model, structure, a, b), starts, cuts)
  owned <- lapply(parts, `[[`, "owned")
  owner <- integer(n)
  for (i in seq_along(owned)) owner[owned[[i]]] <- i
  rule_partition <- vapply(model$rules, function(r)
    if (length(r$vars)) max(owner[r$vars]) else 1L, integer(1))
  bags <- lapply(parts, `[[`, "bag")
  covered <- vapply(seq_along(model$rules), function(j)
    all(model$rules[[j]]$vars %in% bags[[rule_partition[j]]]), logical(1))
  if (!all(covered) || any(owner == 0L)) stop("Invalid adaptive rule coverage.")
  logical <- lapply(parts, `[[`, "logical")
  for (v in seq_len(n)) {
    at <- which(vapply(logical, function(b) v %in% b, logical(1)))
    if (length(at) > 1L && any(diff(at) != 1L))
      stop("Disconnected variable occurrences in adaptive plan.")
  }
  s <- model$schema
  labels <- function(v) paste(s$variables[v], collapse=" ")
  table <- data.frame(partition=sprintf("P%02d", seq_along(parts)),
    owned=lengths(owned), bag_size=lengths(bags),
    edits=tabulate(rule_partition, nbins=length(parts)),
    bag_log2_states=vapply(parts, `[[`, numeric(1), "log_bag"),
    separator_log2_states=vapply(parts, `[[`, numeric(1), "log_separator"),
    start=vapply(parts, function(x) labels(x$incoming), character(1)),
    end=vapply(parts, function(x) labels(x$outgoing), character(1)),
    owned_variables=vapply(owned, labels, character(1)),
    context_variables=vapply(parts, function(x) labels(x$context), character(1)),
    stringsAsFactors=FALSE)
  incoming <- lapply(parts, `[[`, "incoming")
  outgoing <- lapply(parts, `[[`, "outgoing")
  repeats <- vapply(seq_len(n), function(v)
    sum(vapply(logical, function(b) v %in% b, logical(1))), integer(1))
  structure(list(status="ready", validated=FALSE, reason="structural_proposal_not_yet_derived",
    table=table, owned=owned, bags=bags, logical_bags=logical,
    incoming=incoming, outgoing=outgoing, contexts=lapply(parts, `[[`, "context"),
    owner=owner, rule_partition=rule_partition,
    single_separator_chain=all(lengths(incoming) <= 1L) && all(repeats <= 2L),
    context_overlap=any(lengths(lapply(parts, `[[`, "context")) > 0L),
    rules_covered=sum(covered), rules_total=length(covered),
    cuts=cuts, order=structure$order, order_label=label,
    structural_score=max(vapply(parts, `[[`, numeric(1), "risk")),
    total_score=sum(vapply(parts, `[[`, numeric(1), "risk")),
    effective_domains=structure$effective,
    controls=list(order=s$variables[structure$order])), class="scia_partition_hierarchy")
}
.fh_choose_plan <- function(model, structure, control, label) {
  n <- length(structure$order)
  choose <- function(separator) {
    width <- rep(Inf, n + 1L); width[1L] <- 0
    intervals <- vector("list", n)
    for (start in 0:(n - 1L)) {
      intervals[[start + 1L]] <- list()
      for (end in seq.int(start + 1L, min(n, start + control$target_size))) {
        x <- .fh_interval(model, structure, start, end)
        if (!.fh_interval_allowed(x, control, separator)) next
        intervals[[start + 1L]][[as.character(end)]] <- x$risk
        width[end + 1L] <- min(width[end + 1L], max(width[start + 1L], x$risk))
      }
    }
    if (!is.finite(width[n + 1L])) return(NULL)
    # First minimise the bottleneck, then minimise section count within a
    # configurable score slack. A single lexicographic pass would discard
    # useful prefixes when a later, unavoidable wide edit dominates the score.
    ceiling <- width[n + 1L] + control$risk_slack
    total <- rep(Inf, n + 1L); total[1L] <- 0
    previous <- rep(NA_integer_, n + 1L)
    for (start in 0:(n - 1L)) {
      if (!is.finite(total[start + 1L])) next
      for (end_name in names(intervals[[start + 1L]])) {
        end <- as.integer(end_name); risk <- intervals[[start + 1L]][[end_name]]
        if (risk > ceiling + 1e-10) next
        cost <- total[start + 1L] + 1 + 0.001 * risk
        if (cost < total[end + 1L]) {
          total[end + 1L] <- cost; previous[end + 1L] <- start
        }
      }
    }
    cuts <- integer(); at <- n
    while (at > 0L) { cuts <- c(at, cuts); at <- previous[at + 1L] }
    .fh_plan_from_cuts(model, structure, cuts, label)
  }
  plan <- if (control$prefer_single || control$single_only)
    choose(min(1L, control$max_separator)) else NULL
  if (is.null(plan) && !control$single_only) plan <- choose(control$max_separator)
  plan
}
.fh_refine_plans <- function(model, plan, failed, control) {
  n <- length(plan$order)
  structure <- .fh_partition_structure(model, plan$order, plan$effective_domains)
  cuts <- plan$cuts; start <- if (failed == 1L) 0L else cuts[failed - 1L]
  end <- cuts[failed]; alternatives <- list()
  # Explore a split of the actual failed interval, and movement/removal of its
  # boundaries. Merging can REDUCE carried separators, so it is considered too.
  proposed <- list()
  if (end - start > 1L) for (cut in seq.int(start + 1L, end - 1L))
    proposed[[length(proposed) + 1L]] <- sort(c(cuts, cut))
  for (boundary in unique(c(failed - 1L, failed))) {
    if (boundary < 1L || boundary >= length(cuts)) next
    low <- if (boundary == 1L) 0L else cuts[boundary - 1L]
    high <- cuts[boundary + 1L]
    for (cut in seq.int(low + 1L, high - 1L)) {
      z <- cuts; z[boundary] <- cut
      proposed[[length(proposed) + 1L]] <- z
    }
    proposed[[length(proposed) + 1L]] <- cuts[-boundary]
  }
  for (z in proposed) {
    if (length(z) < 2L) next
    starts <- c(0L, utils::head(z, -1L))
    allowed <- vapply(seq_along(z), function(i)
      .fh_interval_allowed(.fh_interval(model, structure, starts[i], z[i]), control), logical(1))
    if (!all(allowed)) next
    candidate <- .fh_plan_from_cuts(model, structure, z, plan$order_label)
    alternatives[[length(alternatives) + 1L]] <- candidate
  }
  if (!length(alternatives)) return(alternatives)
  failed_rules <- which(plan$rule_partition == failed)
  signature <- function(x) paste(paste(x$order, collapse=","), paste(x$cuts, collapse=","), sep="|")
  keep <- !duplicated(vapply(alternatives, signature, character(1)))
  alternatives <- alternatives[keep]
  # Feedback concerns the block that really failed. In addition to low-width
  # proposals, try cuts that distribute its original edit load and isolate its
  # last generator. Otherwise ties can repeatedly split an unrelated prefix.
  burden <- vapply(alternatives, function(x) {
    counts <- tabulate(x$rule_partition[failed_rules], nbins=length(x$bags))
    max(counts)
  }, integer(1))
  scores <- vapply(alternatives, `[[`, numeric(1), "structural_score")
  sections <- vapply(alternatives, function(x) length(x$bags), integer(1))
  ord <- order(scores, sections,
    vapply(alternatives, `[[`, numeric(1), "total_score"))
  distributed <- order(burden, scores, sections)
  # A split just before the last owned variable is often useful when that
  # variable closes a wide questionnaire edit. It is still only a proposal.
  isolated <- if (end - start > 1L) which(vapply(alternatives,
    function(x) (end - 1L) %in% x$cuts && end %in% x$cuts, logical(1))) else integer()
  chosen <- unique(c(utils::head(ord, 1L), utils::head(distributed, 1L),
    utils::head(isolated, 1L), utils::head(ord, 3L)))
  alternatives[utils::head(chosen, 4L)]
}
