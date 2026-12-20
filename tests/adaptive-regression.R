library(ReSCIA)
checks <- 0L
assert <- function(x, label) {
  checks <<- checks + 1L
  if (!isTRUE(x)) stop("Adaptive FH regression: ", label, call.=FALSE)
}
internal <- function(name) getFromNamespace(name, "ReSCIA")
binary <- function(names, ...) scia_schema(setNames(rep(list(c("0", "1")), length(names)), names), ...)
fails <- function(code) inherits(tryCatch(force(code), error=identity), "error")
cache <- tempfile("adaptive_tests_"); dir.create(cache)

# A locally cheapest prefix would set B=0 and make the suffix impossible.
# No unary original/global restriction is needed in this counterexample.
s <- binary(c("X", "A", "B", "C", "D"))
m <- scia_compile(s, c("X(1) B(1)", "A(1) B(0) C(0)", "A(1) B(0) C(1)"), simplify=FALSE)
effective <- internal(".fh_effective_domains")(m)
st <- internal(".fh_partition_structure")(m, 1:5, effective)
plan <- internal(".fh_plan_from_cuts")(m, st, c(3L, 5L), "specified")
suffix <- internal(".fh_support_template")(m, plan, 2L, list())
suffix <- scia_derive_classic(suffix, verbose=FALSE)
support <- internal(".fh_project_complete")(suffix, s$variables[plan$incoming[[2L]]])
assert(length(support) == 1L && setequal(names(support[[1L]]), c("A", "B")), "binary backward support")
prefix <- internal(".fh_support_template")(m, plan, 1L, list())
prefix <- scia_derive_classic(prefix, verbose=FALSE)
guarded <- internal(".fh_support_template")(m, plan, 1L, support)
guarded <- scia_derive_classic(guarded, verbose=FALSE)
x <- data.frame(X="1", A="1", B="1", C="0", D="0")
w <- c(X=2, A=10, B=1)
naive <- scia_localize_classic(prefix, x, weights=w, verbose=FALSE)
safe <- scia_localize_classic(guarded, x, weights=w, verbose=FALSE)
assert(identical(prefix$schema$variables[naive$details[[1L]]$selected], "B"), "unguarded cheap choice blocks suffix")
assert(identical(guarded$schema$variables[safe$details[[1L]]$selected], "X"), "support prevents prefix dead end")
assert(fails(internal(".fh_project_complete")(m, c("A", "B"))), "incomplete closure cannot emit an exact support")

# Exhaustive truth-table oracle: each augmented block and each separator
# message must equal the corresponding existential projection of ALL suffix
# constraints, not just detect a few records from the current input.
set.seed(61218)
validated <- 0L
for (trial in seq_len(12L)) {
  s <- binary(LETTERS[1:5])
  edits <- lapply(seq_len(7L), function(k) {
    vars <- sample(s$variables, sample(2:3, 1L))
    setNames(lapply(vars, function(v) sample(c("0", "1"), 1L)), vars)
  })
  m <- scia_compile(s, edits, simplify=FALSE)
  grid <- expand.grid(s$domains, stringsAsFactors=FALSE)
  valid <- scia_check(m, grid)$valid
  if (!any(valid)) next
  ctl <- list(target_size=2L, max_bag_size=5L, order=s$variables,
    allow_reorder=FALSE, cache_dir=cache, planning_time_limit=30, max_candidates=3L)
  z <- scia_prepare_partitions(m, control=ctl, degenerate="domain", verbose=FALSE)
  assert(z$status == "ready" && z$separator_guards_complete, "random preparation completes")
  assert(all(vapply(z$models, function(a) a$complete &&
    identical(a$derivation_scope, "unconditional") && is.null(a$conditioned_variables), logical(1))),
    "all accepted models are complete and unconditional")
  for (i in seq_along(z$models)) {
    rules <- m$rules[z$plan$rule_partition >= i]
    suffix <- scia_compile(s, lapply(rules, internal(".decode_edit"), schema=s), simplify=FALSE)
    suffix_valid <- scia_check(suffix, grid)$valid
    b <- z$models[[i]]
    logical_vars <- s$variables[z$plan$logical_bags[[i]]]
    local_grid <- expand.grid(b$schema$domains, stringsAsFactors=FALSE)
    actual <- scia_check(b, local_grid)$valid
    for (row in seq_len(nrow(local_grid))) {
      matching <- rep(TRUE, nrow(grid))
      for (v in logical_vars) matching <- matching & grid[[v]] == local_grid[[v]][row]
      expected <- any(suffix_valid & matching)
      assert(identical(actual[row], expected), "augmented unconditional block equals suffix projection")
    }
    incoming <- s$variables[z$plan$incoming[[i]]]
    if (length(incoming)) {
      q <- scia_compile(s, z$messages[[i]], simplify=FALSE)
      actual <- scia_check(q, grid)$valid
      for (row in seq_len(nrow(grid))) {
        matching <- rep(TRUE, nrow(grid))
        for (v in incoming) matching <- matching & grid[[v]] == grid[[v]][row]
        assert(identical(actual[row], any(suffix_valid & matching)), "separator support is exact on every state")
      }
    } else assert(length(z$messages[[i]]) == 0L, "satisfiable root emits no contradiction")
  }
  out <- scia_run_classic(m, grid, workers=1L, start="partition", partition_control=ctl,
    degenerate="domain", verbose=FALSE)
  assert(out$after$n_invalid == 0L && out$separator_guards_complete, "all binary test records corrected through supported sections")
  assert(!any(out$diagnostics$certified[!out$before$valid]), "supported local optima are not labelled global optima")
  validated <- validated + 1L
}
assert(validated >= 8L, "enough independent satisfiable systems tested")

# Future immutable/stratum fields must be retained as symbolic parameters at
# every stage. Projection is not allowed to existentially change them.
s <- binary(LETTERS[1:5], keys="E")
m <- scia_compile(s, c("A(1) B(1)", "B(0) D(1) E(0)", "B(0) D(0) E(0)"), simplify=FALSE)
grid <- expand.grid(s$domains, stringsAsFactors=FALSE)
ctl <- list(target_size=2L, max_bag_size=5L, order=s$variables,
  allow_reorder=FALSE, planning_time_limit=30, cache_dir=cache)
z <- scia_prepare_partitions(m, control=ctl, degenerate="domain", verbose=FALSE)
assert(z$status == "ready" && all(vapply(z$plan$incoming, function(ids) 5L %in% ids, logical(1))), "future absolute fixity retained in every separator")
out <- scia_run_classic(m, grid, workers=1L, start="partition", partition_control=ctl,
  degenerate="domain", verbose=FALSE)
assert(out$after$n_invalid == 0L && identical(out$data$E, grid$E), "strata preserved while corrections remain extendible")
again <- scia_prepare_partitions(m, control=ctl, degenerate="domain", verbose=FALSE)
assert(all(again$derivation$cache_hit), "identical complete closures reused")

# Pilots resume their partial unconditional edit set with cumulative budgets.
template <- scia_compile(binary(LETTERS[1:4]), c("A(0) B(1)", "A(1) C(0)"), simplify=FALSE)
limits <- internal(".fh_partition_controls")(list(cache_dir=cache))
partial <- internal(".fh_cached_closure")(template, "optimized", limits, 1e-12, 30, 1L, "domain")
assert(!partial$model$complete, "deterministic pilot limit")
resumed <- internal(".fh_cached_closure")(template, "optimized", limits, 10, 30, 1L, "domain")
assert(resumed$model$complete && resumed$cache_hit && resumed$calls == 2L, "partial closure resumed")
changed <- scia_compile(template$schema, c(template$edits, list(list(D="1"))), simplify=FALSE)
new <- internal(".fh_cached_closure")(changed, "optimized", limits, 10, 30, 1L, "domain")
assert(!new$cache_hit && new$model$complete, "new support constraints invalidate template cache")
small <- limits; small$max_edits <- 1L
limited <- internal(".fh_cached_closure")(template, "optimized", small, 10, 30, 1L, "domain")
assert(!limited$model$complete && limited$model$parallel_derivation$reason ==
  "cached_closure_exceeds_limits", "cached proofs still respect requested resource caps")

# The full adaptive path rejects pilots, tries alternatives, then resumes a
# candidate with its extended allowance rather than silently accepting it.
ctl_pilot <- list(target_size=2L, allow_reorder=FALSE, max_candidates=2L,
  probe_time_limit=1e-12, derivation_time_limit=10, planning_time_limit=30,
  cache_dir=file.path(cache, "pilot_only"))
piloted <- scia_prepare_partitions(template, control=ctl_pilot,
  degenerate="domain", verbose=FALSE)
assert(piloted$status == "ready" && length(piloted$attempts) >= 2L &&
  any(vapply(piloted$attempts, function(a) a$phase == "extended", logical(1))),
  "rejected pilots lead to adaptive proposals and extended verification")
assert(all(piloted$derivation$complete), "extended verification completes every section")

# Persisted preparation imports only matching metadata and cache signatures.
checkpoint <- file.path(cache, "preparation.rds")
z <- scia_prepare_partitions(m, control=ctl, degenerate="domain", checkpoint=checkpoint, verbose=FALSE)
other <- tempfile("imported_cache_")
ctl2 <- ctl; ctl2$cache_dir <- other; ctl2$resume_from <- checkpoint
resumed <- scia_prepare_partitions(m, control=ctl2, degenerate="domain", verbose=FALSE)
assert(resumed$status == "ready" && all(resumed$derivation$cache_hit), "checkpoint resumes without re-deriving completed templates")
bad <- m; bad$schema$fixity[1L] <- 9L
assert(fails(scia_prepare_partitions(bad, control=ctl2, degenerate="domain", verbose=FALSE)), "changed fixity rejects checkpoint")

# Hard resource limits never drop rules or start editing with a partial model.
ctl3 <- list(target_size=1L, max_bag_size=1L, planning_time_limit=5, allow_reorder=FALSE)
z <- scia_prepare_partitions(m, control=ctl3, degenerate="domain", verbose=FALSE)
assert(z$status == "incomplete" && !z$editing_started, "impossible structural limits")
ctl3 <- list(planning_time_limit=1e-12, cache_dir=tempfile("limited_cache_"))
z <- scia_run_classic(m, grid, start="partition", workers=1L, partition_control=ctl3,
  degenerate="domain", verbose=FALSE)
assert(inherits(z, "scia_derivation_incomplete") && !z$editing_started && is.null(z$data), "planning deadline leaves all records untouched")
contradictory <- scia_compile(binary(c("A", "B")), list(list()), simplify=FALSE)
assert(fails(scia_prepare_partitions(contradictory,
  control=list(target_size=1L, allow_reorder=FALSE), verbose=FALSE)), "contradictory edits stop preparation")
assert(fails(scia_prepare_partitions(m, control=list(derivation_mode="conditional"), verbose=FALSE)), "conditional correction cannot be silently enabled")
unlink(c(cache, other), recursive=TRUE)
cat("Adaptive FH/support regression:", checks, "checks passed.\n")
