library(ReSCIA)
checks<-0L
assert<-function(x,label){checks<<-checks+1L;if(!isTRUE(x))stop("Classical regression: ",label,call.=FALSE)}
binary<-function(vars,...)scia_schema(setNames(rep(list(c("0","1")),length(vars)),vars),...)
complete<-function(m,method="optimized")scia_derive_classic(m,method=method,workers=1L,
  time_limit=20,degenerate="domain",verbose=FALSE)
fails<-function(code)inherits(tryCatch(force(code),error=identity),"error")

# Cover solver versus independent exhaustive subset enumeration.
set.seed(1731)
for(rep in seq_len(180L)) {
  p<-sample(3:8,1L);n<-sample(1:12,1L)
  edges<-lapply(seq_len(n),function(k)sort(sample.int(p,sample.int(p,1L))))
  allowed<-runif(p)>.2;weights<-sample(1:4,p,replace=TRUE)
  masks<-as.matrix(expand.grid(rep(list(c(FALSE,TRUE)),p)))
  valid<-apply(masks,1,function(mask)all(!mask|allowed)&&all(vapply(edges,function(e)any(mask[e]),logical(1))))
  oracle<-if(any(valid))min(as.vector(masks[valid,,drop=FALSE]%*%weights)) else Inf
  z<-.Call("rscia_fh_cover",lapply(edges,as.integer),as.integer(p),allowed,as.double(weights),
    "exact_cover",10,Inf,15478327L,PACKAGE="ReSCIA")
  assert(if(is.finite(oracle))z$status=="optimal"&&z$objective==oracle else z$status=="infeasible","exact covering oracle")
  if(is.finite(oracle))assert(all(vapply(edges,function(e)any(e%in%z$selected),logical(1))),"returned cover hits every edge")
}

# An exact cover can be smaller than the original greedy cover.
edges<-list(c(1L,2L),c(1L,2L),c(1L,3L),c(1L,3L),c(2L,4L),c(3L,5L))
greedy<-.Call("rscia_fh_cover",edges,5L,rep(TRUE,5),rep(1,5),"legacy_greedy",10,Inf,15478327L,PACKAGE="ReSCIA")
exact<-.Call("rscia_fh_cover",edges,5L,rep(TRUE,5),rep(1,5),"exact_cover",10,Inf,15478327L,PACKAGE="ReSCIA")
assert(greedy$status=="feasible"&&greedy$objective==3,"INSMIN is not promoted to an optimum")
assert(exact$status=="optimal"&&exact$objective==2,"exact FH improvement")

# Literal Fortran case: a missing intermediate fixity level still consumes RNG.
gap_edges<-list(c(2L,4L),2L,c(1L,2L,4L),c(1L,2L,3L),c(1L,4L),1:4,4L,3L,
  1:4,c(1L,2L,3L),c(1L,3L),c(1L,2L,4L),c(1L,3L,4L),c(3L,4L),c(1L,2L),4L,c(1L,3L),4L)
s<-binary(paste0("V",1:4),fixity=c(0L,2L,0L,0L))
m<-scia_compile(s,lapply(gap_edges,function(e)setNames(rep(list("1"),length(e)),s$variables[e])),simplify=FALSE)
m$complete<-TRUE # All conditions use category 1, so no domain can be eliminated.
x<-as.data.frame(setNames(rep(list("1"),4),s$variables))
z<-scia_localize_classic(m,x,algorithm="legacy_greedy",verbose=FALSE)
assert(identical(z$details[[1]]$selected,c(4L,1L,2L,3L)),"INSMIN continuous fixity escalation and RNG")

# Full closure, not just sound implications: covering iff a completion exists.
for(rep in seq_len(10L)) {
  s<-binary(LETTERS[1:4])
  edits<-lapply(seq_len(6L),function(k){vs<-sample(s$variables,sample(2:3,1L));setNames(lapply(vs,function(v)sample(c("0","1"),1L)),vs)})
  m<-scia_compile(s,edits,simplify=FALSE)
  grid<-expand.grid(s$domains,stringsAsFactors=FALSE);valid<-scia_check(m,grid)$valid
  if(!any(valid))next
  a<-complete(m);b<-complete(m,"reference")
  assert(a$complete&&b$complete,"both derivators finish")
  assert(identical(scia_check(a,grid)$valid,valid)&&identical(scia_check(b,grid)$valid,valid),"derivation preserves original truth table")
  masks<-as.matrix(expand.grid(rep(list(c(FALSE,TRUE)),4)))
  for(row in seq_len(nrow(grid))) {
    obs<-as.integer(unlist(grid[row,]))+1L
    failed<-function(model)Filter(function(r)all(vapply(seq_along(r$vars),function(k)obs[r$vars[k]]%in%r$values[[k]],logical(1))),model$rules)
    for(k in seq_len(nrow(masks))) {
      selected<-which(masks[k,]);fixed<-which(!masks[k,])
      feasible<-any(valid & apply(grid,1,function(x)all(x[fixed]==unlist(grid[row,fixed,drop=FALSE]))))
      cover_a<-all(vapply(failed(a),function(r)any(r$vars%in%selected),logical(1)))
      cover_b<-all(vapply(failed(b),function(r)any(r$vars%in%selected),logical(1)))
      assert(identical(feasible,cover_a)&&identical(feasible,cover_b),"FH covering/completion theorem on exhaustive grid")
    }
  }
}

e<-scia_example()
assert(fails(scia_localize_classic(e$model,e$data)),"incomplete edits block covering")
m<-complete(e$model)
conditional<-m;conditional$conditioned_variables<-"AGE"
assert(fails(scia_localize_classic(conditional,e$data)),"conditional closure cannot pass as unconditional")
assert(fails(scia_derive_classic(conditional,verbose=FALSE)),"conditional inputs cannot be silently re-labelled")
z<-scia_run_classic(m,e$data,workers=1L,degenerate="domain",verbose=FALSE)
assert(z$after$n_invalid==0L&&all(z$diagnostics$certified),"classic example exact correction")
g<-scia_run_classic(m,e$data,algorithm="legacy_greedy",workers=1L,degenerate="domain",verbose=FALSE)
assert(g$after$n_invalid==0L&&!any(g$diagnostics$certified[!g$before$valid]),"greedy corrections remain uncertified")
assert(fails(scia_localize_classic(m,e$data,algorithm="legacy_greedy",weights=c(AGE=2))),"legacy greedy does not invent weighted semantics")

# Restricted matching uses the original domain classes, not literal codes.
s<-scia_schema(list(A=c("0","1"),B=as.character(1:4)))
m<-complete(scia_compile(s,c("A(1) B(1-2)")))
x<-data.frame(A=c("1","0"),B=c("1","2"))
z<-scia_impute_classic(m,x,weights=c(A=1,B=10),verbose=FALSE)
assert(z$diagnostics$imputation[1]=="restricted"&&z$data$B[1]=="1","restricted class matching preserves unchanged literal value")

# Enlarged imputation follows CNE classes and a circular donor scan.
s<-scia_schema(list(A=c("0","1"),B=as.character(1:4),C=c("0","1")))
m<-complete(scia_compile(s,c("A(1) B(1-3)","B(1) C(1)")))
x<-data.frame(A=c("1","0"),B=c("1","2"),C=c("0","0"))
z<-scia_impute_classic(m,x,weights=c(A=1,B=10,C=10),verbose=FALSE)
assert(z$diagnostics$imputation[1]=="enlarged"&&z$after$n_invalid==0L,"enlarged CNE imputation")

# Sequential matching is a preference with the original fallback.
s<-scia_schema(list(A=c("0","1","2"),B=c("0","1")),match=c(A="B"))
m<-complete(scia_compile(s,c("A(2) B(1)")))
x<-data.frame(A=c("2","0"),B=c("1","0"))
z<-scia_impute_classic(m,x,weights=c(A=1,B=10),imputation="sequential",verbose=FALSE)
assert(z$after$n_invalid==0L&&length(z$donor_ids[[1]])==1L,"soft sequential match fallback")

# Marginals and absence of donors use SCIA class masses, with no added uniform fallback.
s<-scia_schema(list(A=c("0","1","2"),B=c("0","1")),fixity=c(B=9L),marginal="A")
m<-complete(scia_compile(s,c("A(2) B(1)")))
x<-data.frame(A="2",B="1")
z<-scia_impute_classic(m,x,verbose=FALSE)
assert(z$after$n_invalid==0L&&z$diagnostics$forced[1]==1L&&z$diagnostics$uniform_fallback[1]==0L,"class forcing without donors")
z<-scia_impute_classic(m,x,marginal_weights=list(A=c("2"=1)),verbose=FALSE)
assert(z$after$n_invalid==1L&&identical(z$data,x)&&sum(z$donor_usage)==0,"unsupported weights keep original row")

# GENIMP recovery after five failures: release prefixes of mutable fields,
# while fields with fixity 9 remain protected.
s<-scia_schema(list(A=c("0","1","2"),B=c("0","1")),fixity=c(B=2L),marginal="A")
m<-complete(scia_compile(s,c("A(2) B(1)")))
x<-data.frame(A="2",B="1")
z<-scia_impute_classic(m,x,algorithm="legacy_greedy",marginal_weights=list(A=c("2"=1)),
  legacy_rescue=FALSE,verbose=FALSE)
assert(z$after$n_invalid==1L&&z$diagnostics$attempts[1]==5L,"five original greedy attempts")
z<-scia_impute_classic(m,x,algorithm="legacy_greedy",marginal_weights=list(A=c("2"=1)),verbose=FALSE)
assert(z$after$n_invalid==0L&&z$data$A[1]=="2"&&z$data$B[1]=="0","original mutable-prefix recovery")
assert(!z$diagnostics$certified[1],"recovery is not labelled globally optimal")

# Hierarchical fallback still derives ALL unconditional local models first.
s<-binary(LETTERS[1:6]);rules<-c("A(1) B(1)","B(1) C(1)","C(1) D(1)","D(1) E(1)","E(1) F(1)")
m<-scia_compile(s,rules);x<-as.data.frame(setNames(rep(list(c("1","0")),6),s$variables))
control<-list(target_size=2L,max_bag_size=3L,single_only=TRUE,derivation_time_limit=20)
z<-scia_run_classic(m,x,workers=1L,derivation_time_limit=1e-12,partition_control=control,
  degenerate="domain",verbose=FALSE)
assert(inherits(z,"scia_classic_partition_result")&&z$all_partition_derivations_complete,"unconditional partition fallback")
assert(!z$derivation_complete&&z$after$n_invalid==0L,"local and global closure remain distinct")
assert(!any(z$diagnostics$certified[!z$before$valid]),"partition correction is not globally certified")
control$derivation_time_limit<-1e-12
z<-scia_run_classic(m,x,workers=1L,derivation_time_limit=1e-12,partition_control=control,
  degenerate="domain",verbose=FALSE)
assert(inherits(z,"scia_derivation_incomplete")&&!z$editing_started&&is.null(z$data),"partial local closure never starts editing")

cat("Classical FH regression:",checks,"checks passed.\n")
