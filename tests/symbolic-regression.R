library(ReSCIA)
checks <- 0L
assert <- function(x,label) {
  checks <<- checks+1L
  if(!isTRUE(x))stop("Symbolic FH regression: ",label,call.=FALSE)
}
internal <- function(name)getFromNamespace(name,"ReSCIA")
fails <- function(code)inherits(tryCatch(force(code),error=identity),"error")
set.seed(701218)
systems <- 0L
for(trial in seq_len(14L)) {
  domain <- if(trial%%2L) c("0","1") else c("0","1","2")
  s <- scia_schema(setNames(rep(list(domain),4L),LETTERS[1:4]),fixity=c(C=9L,D=9L))
  edits <- lapply(seq_len(7L),function(k) {
    vars <- sample(s$variables,sample(2:3,1L))
    setNames(lapply(vars,function(v)sample(domain,sample(seq_len(length(domain)-1L),1L))),vars)
  })
  m <- scia_compile(s,edits,simplify=FALSE)
  grid <- expand.grid(s$domains,stringsAsFactors=FALSE)
  valid <- scia_check(m,grid)$valid
  if(!any(valid))next
  full <- scia_derive_classic(m,time_limit=30,degenerate="domain",verbose=FALSE)
  scoped <- internal(".fh_derive_mutable")(m,m,"optimized",30,100000,200000,"domain")
  reference <- internal(".fh_derive_mutable")(m,m,"reference",30,100000,200000,"domain")
  assert(!scoped$complete && scoped$mutable_derivation_complete,
    "symbolic completeness is not mislabelled as full completeness")
  assert(internal(".fh_complete_for_mutable")(scoped),"all mutable generators covered")
  assert(identical(scia_check(scoped,grid)$valid,valid),"original truth table preserved")
  assert(identical(scia_check(reference,grid)$valid,valid),"reference scope truth table preserved")
  masks <- list(integer(),1L,2L,1:2)
  failed <- function(model,obs)Filter(function(r)all(vapply(seq_along(r$vars),
    function(k)obs[r$vars[k]]%in%r$values[[k]],logical(1))),model$rules)
  for(row in seq_len(nrow(grid))) {
    obs <- match(unlist(grid[row,],use.names=FALSE),domain)
    sf <- failed(scoped,obs);ff <- failed(full,obs);rf <- failed(reference,obs)
    for(selected in masks) {
      fixed <- setdiff(1:4,selected)
      match_fixed <- rep(TRUE,nrow(grid))
      for(j in fixed)match_fixed <- match_fixed & grid[[j]]==grid[[j]][row]
      expected <- any(valid & match_fixed)
      cover <- function(rules)all(vapply(rules,function(r)any(r$vars%in%selected),logical(1)))
      assert(identical(cover(sf),expected),"symbolic cover iff completion for every separator state and change mask")
      assert(identical(cover(sf),cover(ff)),"same FH covering problem as full unconditional closure")
      assert(identical(cover(rf),expected),"independent reference symbolic covering")
    }
  }
  # Weighted optimum, including infeasible fixed parameter states.
  a <- scia_localize_classic(full,grid,weights=c(A=2,B=5),verbose=FALSE)
  b <- scia_localize_classic(scoped,grid,weights=c(A=2,B=5),verbose=FALSE)
  assert(identical(a$diagnostics$status,b$diagnostics$status) &&
    isTRUE(all.equal(a$diagnostics$cost,b$diagnostics$cost)),"same exact weighted minima for all observed states")
  # Changing a parameter into a mutable variable invalidates the certificate.
  changed <- scoped;changed$schema$fixity["C"] <- 0L
  assert(fails(scia_localize_classic(changed,grid,verbose=FALSE)),"incomplete mutable scope is rejected")
  partial <- internal(".fh_derive_mutable")(m,m,"optimized",1e-12,100000,200000,"domain")
  resumed <- internal(".fh_derive_mutable")(partial,m,"optimized",30,100000,200000,"domain",TRUE)
  assert(internal(".fh_complete_for_mutable")(resumed) &&
    identical(scia_check(resumed,grid)$valid,valid),"saved symbolic agenda resumes safely")
  systems <- systems+1L
}
assert(systems>=10L,"enough independent satisfiable systems")

# End-to-end support and imputation, retaining a future absolute-fixity field.
s <- scia_schema(setNames(rep(list(c("0","1")),6L),LETTERS[1:6]),keys="F")
m <- scia_compile(s,c("A(1) B(1)","B(0) D(0) F(0)","B(0) D(1) F(0)","C(1) E(1)"),simplify=FALSE)
x <- expand.grid(s$domains,stringsAsFactors=FALSE)
ctl <- list(closure_scope="mutable",target_size=2L,initial_plan="hierarchy",
  allow_reorder=FALSE,max_bag_size=6L,planning_time_limit=30)
z <- scia_run_classic(m,x,start="partition",workers=1L,partition_control=ctl,
  degenerate="domain",verbose=FALSE)
assert(z$after$n_invalid==0L && identical(z$data$F,x$F),"symbolic support and classical imputation correct every feasible stratum")
assert(!z$all_full_partition_derivations_complete && z$all_partition_derivations_complete &&
  z$separator_guards_complete,"scope and projection certificates remain distinct")
assert(!any(z$diagnostics$certified[!z$before$valid]),"local certificates do not become global optimum claims")
assert(all(vapply(z$hierarchy$models,internal(".fh_complete_for_mutable"),logical(1))),"every accepted scoped model is valid for all its mutable fields")

# Exercise the real PSOCK branch (> chunk_size rows), including named-argument
# forwarding through clusterApply. Small examples never entered this branch.
large <- x[rep(seq_len(nrow(x)),3L),,drop=FALSE]
local <- z$hierarchy$models[[1L]]
one <- scia_localize_classic(local,large,workers=1L,verbose=FALSE)
many <- scia_localize_classic(local,large,workers=2L,chunk_size=20L,verbose=FALSE)
assert(identical(one$diagnostics$cost,many$diagnostics$cost) &&
  identical(one$diagnostics$status,many$diagnostics$status),"parallel classical FH matches serial localisation above the chunk threshold")

# A preparation-call budget is new on the next call; the saved lifetime time
# remains visible and the created-edit counter remains cumulative.
directory <- tempfile("symbolic_cache_");dir.create(directory)
limits <- internal(".fh_partition_controls")(list(closure_scope="mutable",cache_dir=directory))
template <- internal(".fh_support_template")(m,z$hierarchy$plan,1L,list())
origin <- new.env(parent=emptyenv())
first <- internal(".fh_cached_closure")(template,"optimized",limits,1e-12,30,1L,"domain",
  quantum=1e-12,budget_origin=origin)
assert(!internal(".fh_complete_for_mutable")(first$model),"tiny preparation budget yields")
next_call <- new.env(parent=emptyenv())
second <- internal(".fh_cached_closure")(template,"optimized",limits,10,30,1L,"domain",
  quantum=10,budget_origin=next_call)
assert(internal(".fh_complete_for_mutable")(second$model) && second$cache_hit &&
  second$session_seconds<=second$seconds,"new call resumes cached work with distinct session and lifetime times")
# An impossible parameter-only system must stop even though there are no
# mutable generators. Exact root metadata auditing cannot be omitted.
s_fixed <- scia_schema(list(A=c("0","1"),B=c("0","1"),C=c("0","1")),fixity=c(A=9L,B=9L,C=9L))
impossible <- scia_compile(s_fixed,c("A(0) B(0)","A(1) B(1)",
  "B(0) C(0)","B(1) C(1)","A(0) C(0)","A(1) C(1)"),simplify=FALSE)
assert(fails(scia_prepare_partitions(impossible,control=list(closure_scope="mutable",
  initial_plan="hierarchy",target_size=1L,allow_reorder=FALSE),
  degenerate="domain",verbose=FALSE)),"contradictory fixed-parameter metadata stops before editing")
unlink(directory,recursive=TRUE)
cat("Symbolic FH equivalence regression:",checks,"checks passed.\n")
