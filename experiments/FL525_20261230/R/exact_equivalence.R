scia_cover_prepare_exact <- function(cover,universe,max_states=250000L,max_seconds=30) {
  vars<-names(universe);sizes<-lengths(universe)
  if(any(sizes<1L|sizes>30L)) stop('Dominio non supportato dalla verifica esatta P02.',call.=FALSE)
  bits<-lapply(sizes,function(n)bitwShiftL(1L,0:(n-1L)))
  full<-vapply(bits,sum,integer(1))
  encode<-function(cube) {
    out<-full
    if(length(setdiff(names(cube),vars))) stop('Variabile estranea alla verifica.',call.=FALSE)
    for(v in names(cube)) {
      j<-match(v,vars);ix<-match(cube[[v]],universe[[j]])
      if(anyNA(ix)) stop('Valore estraneo al dominio della verifica.',call.=FALSE)
      out[j]<-sum(bits[[j]][unique(ix)])
    }
    as.integer(out)
  }
  matrix<-if(length(cover)) do.call(rbind,lapply(cover,encode)) else
    base::matrix(integer(),nrow=0L,ncol=length(vars))
  matrix<-unique(matrix)
  memo<-new.env(hash=TRUE,parent=emptyenv())
  stats<-new.env(parent=emptyenv());stats$nodes<-0L;stats$hits<-0L
  stats$start<-unname(proc.time()[3]);stats$witness<-NULL
  # Standard finite-domain case splitting with unit propagation. Search for
  # an assignment in the target rectangle outside every covering rectangle.
  search<-function(domain) {
    if(any(domain==0L)) return(list(sat=FALSE,witness=NULL))
    key<-paste(domain,collapse=',')
    if(exists(key,memo,inherits=FALSE)) {
      stats$hits<-stats$hits+1L;return(get(key,memo,inherits=FALSE))
    }
    stats$nodes<-stats$nodes+1L
    if(stats$nodes>max_states||
       (stats$nodes%%128L==1L&&unname(proc.time()[3])-stats$start>max_seconds))
      stop('Verifica esatta: limite di risorse raggiunto; nessun certificato emesso.',call.=FALSE)
    initial_key<-key
    repeat {
      if(!nrow(matrix)) {
        witness<-vapply(seq_along(domain),function(j)
          bits[[j]][which(bitwAnd(bits[[j]],domain[j])!=0L)[1L]],integer(1))
        answer<-list(sat=TRUE,witness=witness);break
      }
      intersection<-base::matrix(bitwAnd(as.integer(matrix),
        rep(domain,each=nrow(matrix))),nrow=nrow(matrix),ncol=length(vars))
      keep<-rowSums(intersection==0L)==0L
      intersection<-intersection[keep,,drop=FALSE]
      if(!nrow(intersection)) {
        witness<-vapply(seq_along(domain),function(j)
          bits[[j]][which(bitwAnd(bits[[j]],domain[j])!=0L)[1L]],integer(1))
        answer<-list(sat=TRUE,witness=witness);break
      }
      active<-intersection!=rep(domain,each=nrow(intersection))
      arity<-rowSums(active)
      if(any(arity==0L)) {answer<-list(sat=FALSE,witness=NULL);break}
      units<-which(arity==1L)
      if(length(units)) {
        for(r in units) {
          j<-which(active[r,])[1L]
          domain[j]<-bitwAnd(domain[j],bitwNot(intersection[r,j]))
        }
        if(any(domain==0L)) {answer<-list(sat=FALSE,witness=NULL);break}
        next
      }
      weights<-1/pmax(arity-1,1L)
      score<-colSums(active*weights)
      j<-which.max(score)
      choices<-bits[[j]][bitwAnd(bits[[j]],domain[j])!=0L]
      if(length(choices)<2L) stop('Errore interno nella scelta del dominio.',call.=FALSE)
      answer<-list(sat=FALSE,witness=NULL)
      for(value in choices) {
        branch<-domain;branch[j]<-value
        candidate<-search(branch)
        if(candidate$sat) {answer<-candidate;break}
      }
      break
    }
    assign(initial_key,answer,memo);answer
  }
  test<-function(target) {
    t<-encode(target)
    answer<-search(t)
    if(answer$sat) {
      values<-setNames(vapply(seq_along(vars),function(j)
        universe[[j]][match(answer$witness[j],bits[[j]])],numeric(1)),vars)
      # Independently validate a negative result in the original value sets.
      inside<-function(cube) all(vapply(names(cube),function(v)
        values[[v]] %in% cube[[v]],logical(1)))
      if(!inside(target)||any(vapply(cover,inside,logical(1))))
        stop('Controesempio non valido nella verifica esatta.',call.=FALSE)
      stats$witness<-values
    }
    !answer$sat
  }
  list(test=test,stats=stats)
}

