library(ReSCIA)
checks <- 0L
ok <- function(x, label="") {
  checks <<- checks+1L
  if(!isTRUE(x))stop("Regression failed: ",label,call.=FALSE)
}
fails <- function(expr) inherits(tryCatch({force(expr);NULL},error=identity),"error")
binary <- function(names)scia_schema(stats::setNames(rep(list(c("0","1")),length(names)),names))

# Independent finite enumeration is the oracle for both compilation and solving.
admissible <- function(grid,edits) {
  ans <- rep(TRUE,nrow(grid))
  for(e in edits) {
    failure <- rep(TRUE,nrow(grid))
    for(v in names(e))failure <- failure & grid[[v]]%in%e[[v]]
    ans <- ans & !failure
  }
  ans
}
set.seed(1731)
for(repetition in seq_len(24)) {
  dom <- list(A=c("0","1",""),B=c("0","1","2"),C=c("0","1"),D=c("0","1"))
  fix <- sample(c(0L,0L,1L,9L),4,replace=TRUE)
  schema <- scia_schema(dom,fixity=fix)
  edits <- lapply(seq_len(7),function(i){
    vars <- sample(names(dom),sample(2:3,1));z <- lapply(vars,function(v)sample(dom[[v]],sample(seq_along(dom[[v]]),1)))
    stats::setNames(z,vars)
  })
  model <- scia_compile(schema,edits)
  grid <- expand.grid(dom,stringsAsFactors=FALSE); valid <- admissible(grid,edits)
  ok(identical(scia_check(model,grid)$valid,valid),"simplification preserves the exact feasible set")
  derived <- scia_derive(model,time_limit=10)
  ok(derived$complete,"small closure completes")
  ok(identical(scia_check(derived,grid)$valid,valid),"derivation preserves the exact feasible set")
  for(k in seq_len(5)) {
    obs <- grid[sample.int(nrow(grid),1),,drop=FALSE]
    if(k==5)obs$A <- "bad"
    weights <- sample(1:5,4,replace=TRUE)
    expected <- Inf
    for(level in sort(unique(c(0L,fix[fix<9L])))) {
      allow <- valid
      for(j in which(fix>level))allow <- allow & grid[[j]]==obs[[j]]
      if(any(allow)) {
        delta <- vapply(seq_len(4),function(j)grid[[j]][allow]!=obs[[j]],logical(sum(allow)))
        if(is.null(dim(delta)))delta <- matrix(delta,nrow=sum(allow))
        expected <- min(as.vector(delta%*%weights));break
      }
    }
    z <- scia_localize(model,obs,method="native",weights=weights,time_limit=5)
    if(is.finite(expected)) {
      ok(z$diagnostics$status=="optimal","native solver proves a small optimum")
      ok(abs(z$diagnostics$cost-expected)<1e-8,"native optimum agrees with exhaustive enumeration")
      ok(scia_check(model,z$details[[1]]$witness)$valid,"native witness satisfies all original edits")
    }else ok(z$diagnostics$status=="infeasible","native infeasibility agrees with enumeration")
    if(k==1&&requireNamespace("lpSolve",quietly=TRUE)) {
      lp <- scia_localize(model,obs,method="lpSolve",weights=weights,time_limit=5)
      if(is.finite(expected))ok(lp$diagnostics$status=="optimal"&&abs(lp$diagnostics$cost-expected)<1e-8,"MILP agrees with enumeration")
      else ok(lp$diagnostics$status=="infeasible","MILP proves infeasibility")
    }
  }
}

s <- binary(c("A","B","C"))
m <- scia_compile(s,c("A(0) B(0)","A(1) C(0)"))
d <- scia_derive(m)
ok(any(vapply(d$edits,function(e)identical(names(e),c("B","C"))&&identical(e$B,"0")&&identical(e$C,"0"),logical(1))),"known implicit edit is generated")
small <- suppressWarnings(scia_derive(m,max_edits=1))
ok(!small$complete,"limited closure is marked incomplete")
grid <- expand.grid(s$domains,stringsAsFactors=FALSE)
ok(identical(scia_check(small,grid)$valid,scia_check(m,grid)$valid),"budgets never discard explicit constraints")
tiny <- scia_localize(m,data.frame(A="0",B="0",C="0"),method="native",max_nodes=1)
ok(tiny$diagnostics$status%in%c("unknown","optimal"),"node limit is never reported as infeasibility")
for(seed in 1:8) {
  g <- scia_localize(m,data.frame(A="0",B="0",C="0"),method="greedy",seed=seed)
  ok(g$diagnostics$status%in%c("optimal","feasible")&&scia_check(m,g$details[[1]]$witness)$valid,"greedy covers require a consistent completion")
}

# SCIA fixity is a priority threshold, rather than an additive numeric weight.
s <- binary(c("H",paste0("L",1:5)));s$fixity["H"] <- 1L
m <- scia_compile(s,lapply(paste0("L",1:5),function(v)stats::setNames(list("1","1"),c("H",v))))
obs <- as.data.frame(stats::setNames(rep(list("1"),6),s$variables))
z <- scia_localize(m,obs,method="native")
ok(z$diagnostics$cost==5&&z$diagnostics$fixity_level==0,"fixity priority precedes cardinality")

td <- tempfile("rscia_io_");dir.create(td)
s <- scia_schema(list(A=c("0","1",""),B=c("0","1",""),C=c("0","1","")),position=c(3,4,5),width=rep(1,3))
writeLines(c("ORLISTA     B     ","ANDLSTA     B     "),file.path(td,"STRUTT.dat"))
writeLines("ANDLST",file.path(td,"LISTE.dat"))
lists <- scia_read_lists(file.path(td,"STRUTT.dat"),file.path(td,"LISTE.dat"))
or <- scia_compile(s,"C(1) ORLIST<)",lists=lists)
and <- scia_compile(s,"C(1) ANDLST<)",lists=lists)
ok(length(or$rules)==2&&length(and$rules)==1,"OR and AND lists have different expansion semantics")
continued <- scia_compile(s,c("A(1) %"," B(0)"))
ok(length(continued$rules)==1,"percent continuation records")
ok(fails(scia_compile(s,"A(1) B(7)")),"out-of-domain rule values are rejected")
ok(fails(scia_compile(s,"A(1) garbage")),"unrecognised syntax is rejected")
ok(fails(scia_schema(list(A=c("0","00")))),"canonical code collisions are rejected")
writeLines(c("ID110TAIL","ID 01TAIL"),file.path(td,"DATI.dat"))
data <- scia_read_data(file.path(td,"DATI.dat"),s)
scia_write_project(or,file.path(td,"project"),data=data)
back <- scia_read_project(file.path(td,"project"))
ok(identical(lapply(back$data,as.character),lapply(data,as.character)),"legacy data and domain round trip")
ok(identical(readLines(file.path(td,"DATI.dat")),readLines(file.path(td,"project","DATI.dat"))),"fields outside the schema are preserved byte for byte")
# Formatted sequential Fortran input supplies blanks past the physical record.
short_schema <- scia_schema(list(A=c("1",""),B=c("23",""),C=c("","1")),
  position=c(A=1,B=3,C=6),width=c(A=1,B=2,C=2))
short_lines <- c("1 23", "1 23  1", "", "1 ")
short_file <- file.path(td,"SHORT.dat");writeLines(short_lines,short_file)
pad_warning <- NULL
padded <- withCallingHandlers(scia_read_data(short_file,short_schema),warning=function(w) {
  pad_warning <<- conditionMessage(w);invokeRestart("muffleWarning")
})
ok(nrow(padded)==4L&&identical(padded$C,c("","1","","")),"short and partially present trailing fields use blank padding")
ok(identical(padded$A,c("1","1","","1"))&&identical(padded$B,c("23","23","","")),"padding preserves positions and retains empty records")
ok(identical(attr(padded,"scia_raw_records"),short_lines)&&identical(attr(padded,"scia_short_records"),c(1L,3L,4L)),"short-record diagnostics retain source row numbers and raw lines")
ok(grepl("3 short data record",pad_warning),"short-record padding is reported")
ok(fails(scia_read_data(short_file,short_schema,pad=FALSE)),"strict fixed-width input rejects short records")
ok(fails(scia_read_data(short_file,short_schema,pad=NA)),"invalid padding policy is rejected")
full_file <- file.path(td,"FULL.dat")
writeLines(paste0(short_lines,strrep(" ",pmax(0L,7L-nchar(short_lines)))),full_file)
full <- scia_read_data(full_file,short_schema,pad=FALSE)
ok(identical(lapply(padded,as.character),lapply(full,as.character)),"implicit padding matches explicit trailing spaces for every field")
short_model <- scia_compile(short_schema,"B() C()",simplify=FALSE)
check_pad <- scia_check(short_model,padded);check_full <- scia_check(short_model,full)
ok(identical(check_pad,check_full),"implicit padding preserves domain and incompatibility checks")
short_project <- file.path(td,"short_project")
scia_write_project(short_model,short_project)
file.copy(short_file,file.path(short_project,"DATI.dat"))
short_back <- suppressWarnings(scia_read_project(short_project))
ok(nrow(short_back$data)==4L&&identical(short_back$data$C,padded$C),"project import forwards default Fortran padding")
ok(fails(scia_read_project(short_project,pad=FALSE)),"project import can request strict physical record lengths")
unlink(td,recursive=TRUE)

e <- scia_example()
for(kind in c("all","enlarged","sequential")) {
  out <- scia_impute(e$model,e$data,method="native",imputation=kind,seed=12)
  ok(all(out$after$valid),paste("complete imputation",kind))
  ok(all(out$diagnostics$certified),"final costs retain the localisation certificates")
  ok(identical(out$data,scia_impute(e$model,e$data,method="native",imputation=kind,seed=12)$data),"fixed seed reproduces imputation")
}
set.seed(14);expected_rng <- .Random.seed
invisible(scia_impute(e$model,e$data,method="native",seed=20))
ok(identical(expected_rng,.Random.seed),"explicit seeds restore the caller's RNG state")
s <- binary(c("A","B"));m <- scia_compile(s,"A(1) B(1)")
out <- scia_impute(m,data.frame(A="1",B="1"),method="native",seed=3)
ok(all(out$after$valid)&&out$diagnostics$forced>0,"no-donor domain forcing is explicit and verified")
out <- scia_impute(m,data.frame(A="1",B="1"),method="native",marginal_weights=list(A=c("1"=1),B=c("1"=1)))
ok(!out$after$valid&&!out$diagnostics$certified,"unsupported user marginal weights cannot create a false success")
s$fixity[] <- 9L;m <- scia_compile(s,"A(1) B(1)")
out <- scia_impute(m,data.frame(A="1",B="1"),method="native")
ok(!out$after$valid&&out$diagnostics$status=="infeasible","immutable contradictory observations remain unresolved")
m <- scia_compile(binary("A"),c("A(0)","A(1)"))
ok(scia_feasible(m,method="native")$status=="infeasible","global inconsistency is detected")
if(requireNamespace("lpSolve",quietly=TRUE))ok(scia_feasible(m,method="lpSolve")$status=="infeasible","MILP detects an empty feasible region")

cat("ReSCIA regression checks passed:",checks,"\n")

# Additional satisfiable models exercise all assignments, not just mostly
# inconsistent random edit systems.
set.seed(716)
for(repetition in seq_len(10)) {
  s <- binary(LETTERS[1:5])
  edits <- lapply(1:7,function(k){v<-sample(s$variables,sample(2:4,1));stats::setNames(rep(list("1"),length(v)),v)})
  m <- scia_compile(s,edits);grid <- expand.grid(s$domains,stringsAsFactors=FALSE)
  good <- admissible(grid,edits);w <- sample(1:5,5,replace=TRUE)
  z <- scia_localize(m,grid,method="native",weights=w)
  for(i in seq_len(nrow(grid))) {
    distance <- vapply(which(good),function(k)sum(w[grid[k,]!=grid[i,]]),numeric(1))
    ok(z$diagnostics$cost[i]==min(distance)&&z$diagnostics$status[i]=="optimal","all-assignment weighted oracle")
  }
}
e <- scia_example();r <- scia_run(e$model,e$data,method="native",seed=19,max_donations=1)
ok(all(r$donor_usage<=1L),"donor quotas hold across joint and sequential attempts")
td <- tempfile("rscia_export_");dir.create(td)
scia_write_project(e$model,td,data=e$data,result=r)
ok(length(readLines(file.path(td,"CORRETTI.dat")))==sum(!r$before$valid&r$after$valid),"CORRETTI contains only corrected erroneous records")
ok(length(readLines(file.path(td,"DATI_CORRETTI.dat")))==nrow(e$data),"complete output retains input ordering")
unlink(td,recursive=TRUE)
d <- scia_derive(scia_compile(binary(c("A","B","C")),c("A(0) B(0)","A(1) C(0)")))
ok(all(vapply(seq_along(d$generation$parents),function(i)all(d$generation$parents[[i]]<i),logical(1))),"derivation provenance is an acyclic history")
cat("ReSCIA total regression checks passed:",checks,"\n")
ok(fails(scia_feasible(e$model,fixed="1")),"unnamed fixed constraints are rejected")
wrong <- scia_compile(e$model$schema,list())
loc <- scia_localize(wrong,e$data,method="native")
ok(fails(scia_impute(e$model,e$data,localization=loc)),"certificates cannot be reused under different rules")
cat("ReSCIA final regression checks passed:",checks,"\n")
td <- tempfile("rscia_pesi_");dir.create(td)
e <- scia_example();scia_write_project(e$model,td,data=e$data)
writeLines(sprintf("%-6s%04d%04d%4d%4d","INCOME",0,0,50,25),file.path(td,"PESI.dat"))
p <- scia_read_project(td)
ok(length(p$parameters$pesi_adjustments)==1L&&p$parameters$pesi_adjustments[[1]]$factor==0.5,"PESI percentages are imported as relative adjustments")
r <- scia_run(p,method="native",imputation="sequential")
ok(all(r$after$valid),"legacy PESI integrates with the complete pipeline")
unlink(td,recursive=TRUE)
cat("ReSCIA completed regression checks passed:",checks,"\n")
if(requireNamespace("lpSolve",quietly=TRUE)||
   (requireNamespace("highs",quietly=TRUE)&&requireNamespace("Matrix",quietly=TRUE))) {
  e <- scia_example()
  a <- scia_localize(e$model,e$data,method="native")
  h <- scia_localize(e$model,e$data,method="hybrid",max_nodes=1)
  ok(identical(a$diagnostics$cost,h$diagnostics$cost)&&all(h$diagnostics$status=="optimal"),"hybrid fallback preserves exact objective values")
  r <- scia_run(e$model,e$data,method="auto",max_nodes=1)
  ok(all(r$after$valid)&&all(r$diagnostics$certified),"hybrid localisation and sequential completion retain certificates")
  triangle <- scia_compile(binary(c("A","B","C")),c("A(1) B(1)","B(1) C(1)","A(1) C(1)"))
  observation <- data.frame(A="1",B="1",C="1")
  incumbent <- scia_localize(triangle,observation,method="native",max_nodes=2)
  ok(incumbent$diagnostics$status=="feasible"&&incumbent$diagnostics$cost==2,"triangle supplies a verified incumbent without a proof")
  proved <- scia_localize(triangle,observation,method="hybrid",max_nodes=2)
  ok(proved$diagnostics$status=="optimal"&&proved$diagnostics$cost==2,"hybrid warm start retains the incumbent and proves the optimum")
}
cat("ReSCIA release regression checks passed:",checks,"\n")
