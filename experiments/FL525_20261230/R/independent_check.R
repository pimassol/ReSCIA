# SCIA / CONCORDJava 2.2 - FL525 - pipeline completa, base R, Windows.
# Eseguire il file intero con source(); non cancella l'ambiente globale.
# Input: sottocartella SCIA prodotta da 03_CONVERTI_HORN_IN_SCIA.R.
# Eseguibili e relative DLL: sottocartella binaries del progetto.
# Fonti: manuale CONCORDJava 2.2, sezioni 3.2-3.3; sorgenti ufficiali
# Menu1.java, genckf.f, Derivaz.f, genimp.f, SciaParametri.java.
# https://www.istat.it/wp-content/uploads/2023/12/Manuale-utente-CONCORDJava.pdf
# https://www.istat.it/wp-content/uploads/2023/12/CONCORDJAVA_2.2.zip
# Opzioni facoltative: options(SCIA_FL525=list(project_dir=..., timeout=...)).
# Diagnostica: in caso di errore conserva runtime e copia gli artefatti disponibili.

scia_fail <- function(...) stop(..., call.=FALSE)
scia_read <- function(p) {
  if (!file.exists(p)) scia_fail('File mancante: ', p)
  readLines(p, warn=FALSE)
}
scia_csv <- function(p) read.csv(p, colClasses='character', check.names=FALSE,
                                na.strings=NULL, stringsAsFactors=FALSE)
scia_write <- function(x,p) {
  if (anyNA(x) || any(is.na(iconv(x,to='ASCII',sub=NA))))
    scia_fail('Testo non ASCII per ',p)
  con <- file(p,'wb'); on.exit(close(con))
  if (length(x)) writeBin(charToRaw(paste0(paste(x,collapse='\r\n'),'\r\n')),con)
  invisible(p)
}
scia_savecsv <- function(x,p) write.csv(x,p,row.names=FALSE,na='',fileEncoding='UTF-8')
scia_copy <- function(a,b) {
  if (!isTRUE(file.copy(a,b,overwrite=FALSE,copy.date=TRUE))) scia_fail('Copia fallita: ',a,' -> ',b)
}
scia_ids <- function(lines) {
  s <- trimws(substr(lines,1,8)); n <- suppressWarnings(as.numeric(s))
  if (anyNA(n) || any(n<1 | n!=floor(n))) scia_fail('Prefisso ID non valido.')
  as.character(n)
}
scia_decode <- function(lines, model) {
  if (any(nchar(lines,type='bytes')!=model$record_length))
    scia_fail('Lunghezza record diversa dal tracciato: ',model$record_length)
  x <- lapply(seq_len(nrow(model$map)),function(i) {
    r <- model$map[i,]; v <- trimws(substr(lines,r$position,r$position+r$width-1L))
    a <- suppressWarnings(as.numeric(v)); blank <- v==''
    if(any(!blank & (is.na(a)|!is.finite(a)|a!=floor(a))))
      scia_fail('Campo SCIA non numerico: ',r$original)
    a[blank] <- -9; a
  })
  names(x) <- model$map$original
  as.data.frame(x,check.names=FALSE,stringsAsFactors=FALSE)
}
scia_encode <- function(d,model) {
  x <- lapply(seq_len(nrow(model$map)),function(i) {
    r<-model$map[i,]; v<-d[[r$original]]; blank<-is.na(v)|trimws(v)==''
    if(r$encoding=='nonblank_to_1') return(ifelse(blank,-9,1))
    a<-suppressWarnings(as.numeric(v))
    if(any(!blank & (is.na(a)|!is.finite(a)|a!=floor(a)))) scia_fail('Valore non intero: ',r$original)
    a[blank]<- -9; a
  });names(x)<-model$map$original
  as.data.frame(x,check.names=FALSE)
}
scia_check <- function(d,model) {
  n<-nrow(d); nd<-integer(n); nr<-integer(n)
  for(v in names(model$domains)) nd<-nd+as.integer(!d[[v]] %in% model$domains[[v]])
  for(cube in model$cubes) {
    bad<-rep(TRUE,n)
    for(v in names(cube)) bad<-bad & d[[v]] %in% cube[[v]]
    nr<-nr+as.integer(bad)
  }
  data.frame(ammissibile=nd+nr==0L,violazioni_domini=nd,violazioni_regole=nr)
}
scia_horn <- function(d,model) {
  # Verifica indipendente delle 785 implicazioni sui predicati originari.
  sm<-model$source_model; n<-nrow(d); a<-vector('list',length(sm$atoms))
  names(a)<-vapply(sm$atoms,`[[`,'','id')
  for(t in sm$atoms) {
    v<-d[[t$variable]]; blank<-is.na(v)|trimws(v)==''
    z<-suppressWarnings(as.numeric(v)); dom<-sm$domains[[t$variable]]
    valid<-if(dom$type=='STRING_PRESENCE') !blank else if(length(dom$codes)) z %in% dom$codes else
      !is.na(z)&is.finite(z)&z==floor(z)&z>=dom$minimum&z<=dom$maximum
    valid[blank]<-isTRUE(dom$blank)
    ans<-switch(t$kind,BLANK=blank,PRESENT=!blank,OUT_DOMAIN=!valid,
      EQ=!blank & !is.na(z) & z==t$value,
      RANGE=!blank & !is.na(z) & z>=t$value & z<=t$upper,
      NOT_ONE=blank | (!is.na(z)&z==0),
      BAD_BINARY=!blank & (is.na(z)|!z %in% c(0,1)),
      scia_fail('Predicato Horn sconosciuto: ',t$kind))
    a[[t$id]]<-ans
  }
  violations<-integer(n)
  for(r in sm$rules) {
    bad<-rep(TRUE,n)
    for(id in r$premises) bad<-bad & a[[id]]
    if(r$head!='FALSE') bad<-bad & !a[[r$head]]
    violations<-violations+as.integer(bad)
  }
  data.frame(ammissibile=violations==0,violazioni_Horn=violations)
}
scia_recalc_aux_fl525 <- function(d) {
  # Definizioni dei metadati FL525: solo per il confronto con CSV senza VAUX.
  eq<-function(v,z) !is.na(d[[v]]) & d[[v]]==as.character(z)
  age<-suppressWarnings(as.numeric(d$D1)); d$VAUX_AGE<-rep('',nrow(d))
  d$VAUX_AGE[!is.na(age)&age>=15&age<=120]<-'1'
  d$VAUX_AGE[!is.na(age)&age>=0&age<=14]<-'2'
  d$VAUX_D3B<-rep('',nrow(d))
  d$VAUX_D3B[eq('D3A_REF',0)&eq('D3A_OTHER',1)]<-'1'
  d$VAUX_D3B[eq('D3A_REF',0)&eq('D3A_OTHER',0)]<-'2'
  bs<-paste0('D3B_',c(1:14,31:42,46))
  one<-Reduce(`|`,lapply(bs,function(v)eq(v,1)))
  zero<-Reduce(`&`,lapply(bs,function(v)eq(v,0)))
  d$VAUX_NAT<-rep('',nrow(d))
  d$VAUX_NAT[eq('D3A_HOME',1)]<-'1'
  d$VAUX_NAT[eq('D3A_HOME',0)&one]<-'2'
  d$VAUX_NAT[eq('D3A_HOME',0)&zero]<-'3'
  d
}
scia_validate_metadata <- function(input,m) {
  # Controlla layout, liste AND e testo fisico delle regole contro il modello.
  vd<-scia_read(file.path(input,'VARDOM.dat'))
  if(length(vd)!=nrow(m$map)) scia_fail('Numero variabili VARDOM errato.')
  for(i in seq_along(vd)) {
    r<-m$map[i,]
    if(substr(vd[i],1,6)!=r$SCIA || as.integer(substr(vd[i],7,10))!=r$position ||
       as.integer(substr(vd[i],11,11))!=r$width) scia_fail('VARDOM discordante: ',r$original)
  }
  st<-scia_read(file.path(input,'STRUTT.dat')); li<-scia_read(file.path(input,'LISTE.dat'))
  exp<-vapply(names(m$lists_AND),function(k)
    paste0(k,paste0(m$aliases[m$lists_AND[[k]]],collapse='')),character(1))
  if(!identical(unname(st),unname(exp))) scia_fail('STRUTT diverso dalle liste del modello.')
  if(!identical(unname(li),names(m$lists_AND))) scia_fail('LISTE non corrisponde alle liste AND.')
  joined<-character(); pending<-''
  for(s in scia_read(file.path(input,'REGOLE.dat'))) {
    more<-grepl('%[ ]*$',s); pending<-trimws(paste(pending,trimws(sub('%[ ]*$','',s))))
    if(!more){joined<-c(joined,pending); pending<-''}
  }
  leg<-scia_csv(file.path(input,'REGOLE_LEGGIBILI.csv'))
  if(nzchar(pending)||!identical(joined,leg$regola)||length(joined)!=length(m$cubes))
    scia_fail('REGOLE fisiche discordanti dal prospetto di conversione.')
  if(as.integer(scia_read(file.path(input,'INFODATI.dat'))[1])!=m$record_length)
    scia_fail('INFODATI discordante dal modello.')
  invisible(TRUE)
}
scia_partition <- function(a,b,source,what) {
  # Partizione esatta per ID e contenuto: niente righe perse, duplicate o estranee.
  ia<-scia_ids(a); ib<-scia_ids(b); ids<-scia_ids(source)
  if(anyDuplicated(c(ia,ib))||length(c(ia,ib))!=length(ids)||!setequal(c(ia,ib),ids))
    scia_fail(what,': partizione ID non valida.')
  list(a=match(ia,ids),b=match(ib,ids))
}
scia_restore <- function(lines,raw,model,donor_ids) {
  ids<-scia_ids(lines)
  if(anyDuplicated(ids)||!setequal(ids,raw$ID_RECORD)) scia_fail('ID del dataset ricostruito non validi.')
  lines<-lines[match(raw$ID_RECORD,ids)]; enc<-scia_decode(lines,model)
  out<-raw; textlog<-list(); q<-0L
  for(i in seq_len(nrow(model$map))) {
    r<-model$map[i,]; v<-r$original; z<-enc[[v]]; blank<-z== -9
    if(r$encoding=='numeric_original') out[[v]]<-ifelse(blank,'',as.character(z)) else {
      # Preserva il testo quando presenza/blank non cambia. Per blank -> presente
      # dona un testo originale: NON e' l'identita del donatore interno GENIMP.
      old<-raw[[v]]; old[is.na(old)]<-''; x<-old; x[blank]<-''
      need<-which(!blank & trimws(old)=='')
      donor<-which(raw$ID_RECORD %in% donor_ids & !is.na(old) & trimws(old)!='')
      donor<-donor[order(as.numeric(raw$ID_RECORD[donor]))]
      if(length(need)&&!length(donor)) scia_fail('Nessun testo originale disponibile per ',v)
      if(length(need)) for(k in need) {
        j<-donor[1L]; x[k]<-old[j]; q<-q+1L
        textlog[[q]]<-data.frame(ID_RECORD=raw$ID_RECORD[k],variabile=v,
          ID_donatore_testo=raw$ID_RECORD[j],valore=old[j],
          metodo='primo_ID_coerente_con_testo; donazione_supplementare_non_GENIMP')
      }
      out[[v]]<-x
    }
  }
  if(!identical(scia_encode(out,model),enc)) scia_fail('Ricostruzione CSV non equivalente ai dati SCIA.')
  log<-if(length(textlog)) do.call(rbind,textlog) else data.frame(ID_RECORD=character(),
    variabile=character(),ID_donatore_testo=character(),valore=character(),metodo=character())
  list(data=out,encoded=enc,text_log=log,lines=lines)
}

