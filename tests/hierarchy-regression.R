library(ReSCIA)
hierarchy_checks <- 0L
assert_hierarchy <- function(x,label) {
  hierarchy_checks <<- hierarchy_checks+1L
  if(!isTRUE(x))stop("Hierarchy regression failed: ",label,call.=FALSE)
}
binary_hierarchy <- function(vars,...)scia_schema(stats::setNames(rep(list(c("0","1")),length(vars)),vars),...)
base_control <- list(target_size=2L,max_bag_size=4L,max_refinements=0L,
  max_edits=200L,max_created=1000L,derivation_time_limit=10)
run_hierarchy_test <- function(model,data,control=base_control,...) {
  scia_run_parallel(model,data,workers=2L,max_edits=1L,max_created=1L,
    derivation_time_limit=1e-12,
    on_incomplete="hierarchical",hierarchy_control=control,
    method="native",verbose=FALSE,...)
}

s <- binary_hierarchy(c("A","B","C","D","E","F"))
m <- scia_compile(s,c("A(1) B(1)","B(1) C(1)","C(1) D(1)","D(1) E(1)","E(1) F(1)"))
plan <- scia_partition_hierarchy(m,target_size=2L,max_bag_size=3L,single_only=TRUE)
assert_hierarchy(plan$status=="ready"&&plan$single_separator_chain,"single-separator chain detected")
assert_hierarchy(length(plan$owned)==3L,"three disjoint cores produced")
assert_hierarchy(!anyDuplicated(unlist(plan$owned))&&length(unlist(plan$owned))==6L,"owned variables form an exact partition")
for(i in seq_len(length(plan$bags)-1L)) {
  assert_hierarchy(identical(intersect(plan$logical_bags[[i]],plan$logical_bags[[i+1L]]),plan$outgoing[[i]]),
    "adjacent logical bags meet only on the declared end/start variable")
  assert_hierarchy(identical(plan$outgoing[[i]],plan$incoming[[i+1L]]),"end(Pi) equals start(Pi+1)")
}
assert_hierarchy(!length(intersect(plan$logical_bags[[1L]],plan$logical_bags[[3L]])),
  "nonadjacent blocks in a single-separator chain are disjoint")

# Independent full-record oracle checks that decomposition drops no hyperedge.
set.seed(1731)
for(rep in seq_len(12L)) {
  schema <- binary_hierarchy(c("A","B","C","D","E"))
  edits <- lapply(seq_len(7L),function(k) {
    vars <- sample(schema$variables,sample(2:4,1L))
    stats::setNames(lapply(vars,function(v)sample(c("0","1"),1L)),vars)
  })
  model <- scia_compile(schema,edits)
  p <- scia_partition_hierarchy(model,target_size=2L,max_bag_size=5L)
  assert_hierarchy(p$status=="ready"&&p$rules_covered==length(model$rules),"all original hyperedges covered")
  grid <- expand.grid(schema$domains,stringsAsFactors=FALSE)
  conjunction <- rep(TRUE,nrow(grid))
  for(i in seq_along(p$bags)) {
    local <- ReSCIA:::.hierarchy_model(model,p,i)
    conjunction <- conjunction & scia_check(local,grid[,local$schema$variables,drop=FALSE])$valid
  }
  assert_hierarchy(identical(conjunction,scia_check(model,grid)$valid),
    "conjunction of local constraints equals original constraints on every record")
  for(v in seq_along(schema$variables)) {
    at <- which(vapply(p$logical_bags,function(b)v%in%b,logical(1)))
    assert_hierarchy(length(at)<2L||all(diff(at)==1L),"running intersection holds")
  }
}

s <- binary_hierarchy(c("A","B","C","D"))
complete_graph <- scia_compile(s,c("A(1) B(1)","A(1) C(1)","A(1) D(1)",
  "B(1) C(1)","B(1) D(1)","C(1) D(1)"))
strict <- scia_partition_hierarchy(complete_graph,target_size=2L,max_bag_size=4L,single_only=TRUE)
assert_hierarchy(strict$status=="unavailable","single-separator request is refused when it cannot preserve all rules")
relaxed <- scia_partition_hierarchy(complete_graph,target_size=2L,max_bag_size=4L)
assert_hierarchy(relaxed$status=="ready"&&!relaxed$single_separator_chain,"multiple separator variables are explicit")

# Local minima can add to a globally suboptimal correction. Global audit must
# detect this rather than promoting local certificates to a global certificate.
m <- scia_compile(s,c("A(1) B(1)","B(1) C(1)","B(1) D(1)"))
data <- data.frame(A=c("1","0","1"),B=c("1","1","0"),
  C=c("1","0","1"),D=c("1","0","1"),ID=1:3)
control <- base_control;control$certify_global <- TRUE
z <- run_hierarchy_test(m,data,control,weights=c(A=1,B=2,C=1,D=1),seed=1731L)
assert_hierarchy(inherits(z,"scia_hierarchical_result"),"hierarchical fallback runs after global limit")
assert_hierarchy(!z$derivation_complete&&z$all_partition_derivations_complete,"global and local completeness remain distinct")
assert_hierarchy(z$after$n_invalid==0L,"hierarchical proposal passes all original edits")
assert_hierarchy(z$diagnostics$actual_cost[1L]==3&&z$diagnostics$global_optimal_cost[1L]==2,
  "global audit finds a better globally feasible correction")
assert_hierarchy(!z$diagnostics$certified[1L],"suboptimal hierarchical proposal is not certified")
assert_hierarchy(identical(z$data$ID,data$ID),"fields outside schema retained")
assert_hierarchy(identical(scia_report(z)$summary$changed_cells,sum(z$diagnostics$actual_changes)),
  "summary counts each changed global cell once")
z_opt <- run_hierarchy_test(m,data,control,weights=c(A=2,B=1,C=1,D=1),seed=1731L,max_donations=1)
assert_hierarchy(z_opt$diagnostics$actual_cost[1L]==1&&z_opt$diagnostics$certified[1L],
  "an actually optimal hierarchical proposal can receive a separate global certificate")
assert_hierarchy(max(z_opt$donor_usage)<=1L,"donation cap is shared across partitions")

# A locally coherent first block can leave a later block no admissible path.
# No globally infeasible diagnosis is inferred; partial edits and donations roll back.
schema <- binary_hierarchy(c("A","B","C"),fixity=c(C=9L))
model <- scia_compile(schema,c("A(0) B(0)","B(1) C(0)"))
data <- data.frame(A=c("0","0","1"),B=c("0","1","0"),C=c("0","1","0"))
rollback <- run_hierarchy_test(model,data,seed=1731L,max_donations=1)
assert_hierarchy(!rollback$after$valid[1L]&&rollback$diagnostics$status[1L]=="unknown",
  "failed hierarchical path is not a proof of global infeasibility")
assert_hierarchy(identical(rollback$data[1L,],data[1L,]),"all earlier changes rolled back for a failed record")
assert_hierarchy(sum(rollback$donor_usage)==0L,"donations for discarded partial proposals are released")
assert_hierarchy(identical(rollback$data$C,data$C),"immutable variable preserved")

# Equal cardinality does not establish optimality under different fixity levels.
schema <- binary_hierarchy(c("A","B","C","D"),fixity=c(C=1L))
model <- scia_compile(schema,"B(1) C(1)")
data <- data.frame(A=c("0","0"),B=c("1","0"),C=c("1","1"),D=c("0","0"))
priority <- run_hierarchy_test(model,data,control,seed=1731L)
assert_hierarchy(priority$after$n_invalid==0L,"fixity example produces an admissible proposal")
assert_hierarchy(!priority$diagnostics$certified[1L],"global audit respects fixity threshold as well as cost")

# Strata must also be carried when they are not structural separators.
schema <- binary_hierarchy(c("K","A","B","C"),keys="K")
model <- scia_compile(schema,c("A(1) B(1)","B(1) C(1)"))
data <- data.frame(K=c("1","0"),A=c("1","0"),B=c("1","0"),C=c("1","0"))
strata <- run_hierarchy_test(model,data,seed=1731L)
assert_hierarchy(identical(strata$data$K,data$K),"stratum remains immutable")
assert_hierarchy(sum(strata$donor_usage)==0L,"donors from another stratum are not used in any partition")
assert_hierarchy(all(vapply(strata$hierarchy$models,function(m)"K"%in%m$schema$keys,logical(1))),
  "global stratum keys present in every local donor model")

control <- base_control;control$derivation_time_limit <- 1e-12
checkpoint <- tempfile(fileext=".rds")
limited <- scia_run_parallel(complete_graph,expand.grid(s$domains,stringsAsFactors=FALSE),workers=2L,
  max_edits=1L,max_created=1L,on_incomplete="hierarchical",hierarchy_control=control,
  checkpoint=checkpoint,verbose=FALSE,method="native")
assert_hierarchy(inherits(limited,"scia_hierarchy_incomplete")&&is.null(limited$data),
  "local derivation limits stop before any correction")
assert_hierarchy(file.exists(paste0(checkpoint,".hierarchy.rds")),"hierarchy state saved separately from global checkpoint")
assert_hierarchy(!readRDS(paste0(checkpoint,".hierarchy.rds"))$global_complete,"local state never claims global closure")
wide_schema <- binary_hierarchy(c("A","B","C","D","E"))
wide <- scia_compile(wide_schema,"A(1) B(1) C(1) D(1) E(1)")
refinement_control <- base_control
refinement_control$max_bag_size <- 5L
refinement_control$max_refinements <- 1L
refinement_control$derivation_time_limit <- 1e-12
refined <- run_hierarchy_test(wide,expand.grid(wide_schema$domains,stringsAsFactors=FALSE),refinement_control)
assert_hierarchy(length(refined$hierarchy$attempts)==2L&&refined$hierarchy$plan$status=="ready",
  "refinement retains enough room for indispensable separator variables")
assert_hierarchy(max(lengths(refined$hierarchy$plan$owned))==1L&&
  max(lengths(refined$hierarchy$plan$bags))==5L,"refinement reduces ownership without truncating cross-block edits")
assert_hierarchy(foreach::getDoParWorkers()==1L,"pipeline closes its parallel workers")
english_schema <- scia_schema(list(A=c("0","1"),B=c("0","1")),position=c(1L,2L),width=c(1L,1L))
english_model <- scia_compile(english_schema,"A(1) B(1)")
english_data <- data.frame(A=c("1","0"),B=c("1","0"))
english_result <- scia_run(english_model,english_data,method="native")
english_path <- tempfile("english_reports_")
scia_write_project(english_model,english_path,data=english_data,result=english_result)
assert_hierarchy(all(file.exists(file.path(english_path,c("ReSCIA_DIAGNOSTICS.csv","ReSCIA_VARIABLES.csv")))),
  "exported report filenames are English")
assert_hierarchy(all(c("record","actual_cost","certified")%in%
  names(read.csv(file.path(english_path,"ReSCIA_DIAGNOSTICS.csv"))))&&
  all(c("variable","changed","rate")%in%names(read.csv(file.path(english_path,"ReSCIA_VARIABLES.csv")))),
  "exported report columns are English")
cat("Hierarchy regression:",hierarchy_checks,"checks passed.\n")
