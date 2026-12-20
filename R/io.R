.file_lines <- function(file) readLines(file, warn = FALSE, encoding = "UTF-8")
scia_read_vardom <- function(file) {
  lines <- .file_lines(file); domains <- list(); pos <- wid <- fix <- numeric()
  for (i in seq_along(lines)) {
    x <- lines[i]
    if (!nzchar(trimws(x)) || startsWith(trimws(x), "*")) next
    name <- trimws(substr(x, 1, 6)); position <- suppressWarnings(as.integer(substr(x, 7, 10)))
    width <- suppressWarnings(as.integer(substr(x, 11, 11)))
    if (!nzchar(name) || is.na(position) || is.na(width)) stop("Invalid VARDOM record ", i)
    tail <- substr(x, 12, nchar(x)); n <- ceiling(nchar(tail)/8)
    values <- character()
    if (n > 0) for (j in seq_len(n)) {
      lo <- trimws(substr(tail, (j-1)*8+1, (j-1)*8+4))
      hi <- trimws(substr(tail, (j-1)*8+5, j*8))
      if (!nzchar(lo) && !nzchar(hi)) next
      if (toupper(lo) == "B" && toupper(hi) == "B") values <- c(values, "")
      else {
        a <- suppressWarnings(as.integer(lo)); b <- suppressWarnings(as.integer(hi))
        if (is.na(a) || is.na(b) || a < 0 || b < a || b > 9999) stop("Invalid VARDOM interval on record ", i)
        values <- c(values, as.character(seq.int(a,b)))
      }
    }
    if (name %in% names(domains)) {
      if (pos[name] != position || wid[name] != width) stop("Inconsistent repeated VARDOM variable ", name)
      domains[[name]] <- unique(c(domains[[name]], values))
    } else { domains[[name]] <- unique(values); pos[name] <- position; wid[name] <- width }
  }
  scia_schema(domains, position = pos, width = wid)
}
scia_read_lists <- function(strutt, liste = NULL) {
  and <- if (!is.null(liste) && file.exists(liste)) trimws(substr(.file_lines(liste),1,6)) else character()
  out <- list()
  for (x in .file_lines(strutt)) {
    if (!nzchar(trimws(x)) || startsWith(trimws(x), "*")) next
    n <- ceiling(nchar(x)/6); a <- trimws(substring(x,seq.int(1,by=6,length.out=n),seq.int(6,by=6,length.out=n)))
    a <- a[nzchar(a)]
    if (length(a) < 2) stop("A STRUTT list has no members.")
    nm <- a[1]
    if (nm %in% names(out)) out[[nm]]$variables <- unique(c(out[[nm]]$variables,a[-1]))
    else out[[nm]] <- list(type=if(nm %in% and) "AND" else "OR",variables=a[-1])
  }
  out
}
scia_read_rules <- function(file, schema, lists = list()) .parse_rules(.file_lines(file),schema,lists)
scia_read_varfix <- function(file, schema) {
  keys <- schema$keys; marginal <- schema$marginal; mt <- schema$match; fix <- schema$fixity
  for (x in .file_lines(file)) {
    if (!nzchar(trimws(x)) || startsWith(trimws(x),"*")) next
    nm <- trimws(substr(x,1,6)); if (!nm %in% schema$variables) stop("Unknown VARFIX variable: ",nm)
    f <- suppressWarnings(as.integer(substr(x,7,7))); if(is.na(f)||!f %in% 0:9) stop("Invalid VARFIX fixity.")
    fix[nm] <- f
    if(toupper(substr(x,8,8))=="K") keys <- union(keys,nm)
    if(toupper(substr(x,9,9))=="M") marginal <- union(marginal,nm)
    mt[nm] <- trimws(substr(x,10,15))
  }
  scia_schema(schema$domains,schema$position,schema$width,fix,keys,mt,marginal)
}
scia_read_parameters <- function(file) {
  x <- .file_lines(file); x <- x[nzchar(trimws(x))]
  if (!length(x)) stop("Empty PARM file.")
  x <- x[1]; a <- suppressWarnings(as.integer(substr(x,5,9))); b <- suppressWarnings(as.integer(substr(x,11,15)))
  type <- substr(x,1,1)
  list(imputation = switch(type,"1"="all","2"="enlarged","3"="sequential","all"),
    statistics = substr(x,3,3) != "0", reservoir_size = if(is.na(a)||a<=0) 50000L else a,
    max_donations = if(is.na(b)||b<=0) Inf else b)
}
.read_pesi <- function(file,schema) {
  out <- list()
  for(x in .file_lines(file)) {
    if(!nzchar(trimws(x))||startsWith(trimws(x),"*"))next
    variable <- trimws(substr(x,1,6))
    if(!variable%in%schema$variables)stop("Unknown PESI variable: ",variable)
    lo <- trimws(substr(x,7,10));hi <- trimws(substr(x,11,14))
    old <- suppressWarnings(as.numeric(substr(x,15,18)));new <- suppressWarnings(as.numeric(substr(x,19,22)))
    if(anyNA(c(old,new))||old<0||new<0||old==0&&new>0)
      stop("Invalid PESI old/new percentages; a positive new weight requires a positive old percentage.")
    text <- if(toupper(lo)=="B"&&toupper(hi)=="B")"B" else paste0(lo,"-",hi)
    codes <- .parse_values(text,schema$domains[[variable]])
    out[[length(out)+1L]] <- list(variable=variable,codes=codes,factor=if(old==0)0 else new/old)
  }
  out
}
scia_read_data <- function(file, schema, pad = TRUE) {
  if (is.null(schema$position)) stop("A fixed-width schema layout is required.")
  if (!is.logical(pad) || length(pad) != 1L || is.na(pad)) stop("pad must be TRUE or FALSE.")
  lines <- .file_lines(file); needed <- max(schema$position+schema$width-1L)
  widths <- nchar(lines,type="chars"); short <- which(widths < needed)
  if (length(short)) {
    if (!pad) stop("Data record ", short[1L], " has ", widths[short[1L]],
      " characters; its declared layout requires ", needed,
      ". Use pad = TRUE for Fortran-style trailing blanks.")
    warning("Reading ", length(short), " short data record(s) with trailing blanks, as in Fortran formatted input; required width: ",
      needed, ".", call. = FALSE)
  }
  # substr returns an empty string beyond the record, which .codes treats as
  # blank. A partially present field also has the same code after right-padding.
  # Keep the original raw records, including empty lines and unrelated fields.
  out <- lapply(seq_along(schema$variables),function(j) .codes(substr(lines,schema$position[j],schema$position[j]+schema$width[j]-1L)))
  names(out) <- schema$variables
  out <- as.data.frame(out,stringsAsFactors=FALSE,optional=TRUE)
  attr(out,"scia_raw_records") <- lines
  if (length(short)) attr(out,"scia_short_records") <- short
  out
}
scia_write_data <- function(data, file, schema, template = NULL) {
  if(is.null(schema$position)) stop("A fixed-width schema layout is required.")
  x <- .data_codes(data,schema); nr <- nrow(x); need <- max(schema$position+schema$width-1L)
  if(is.null(template)) template <- attr(data,"scia_raw_records")
  if(is.data.frame(template)) template <- attr(template,"scia_raw_records")
  if(is.null(template)) template <- rep(strrep(" ",need),nr)
  if(length(template)!=nr) stop("template must have one record per data row.")
  lines <- template
  for(i in seq_len(nr)) {
    if(nchar(lines[i])<need) lines[i] <- paste0(lines[i],strrep(" ",need-nchar(lines[i])))
    for(j in seq_along(x)) {
      val <- x[[j]][i]; w <- schema$width[j]
      if(nchar(val)>w) stop("Value exceeds field width in row ",i,", variable ",schema$variables[j])
      val <- if(!nzchar(val)) strrep(" ",w) else if(grepl("^[0-9]+$",val)) paste0(strrep("0",w-nchar(val)),val) else sprintf(paste0("%-",w,"s"),val)
      substr(lines[i],schema$position[j],schema$position[j]+w-1L) <- val
    }
  }
  writeLines(lines,file,useBytes=TRUE); invisible(file)
}
scia_read_project <- function(path, extension = "dat", data = TRUE, simplify = TRUE, strict = FALSE, pad = TRUE) {
  file <- function(stem) file.path(path,paste0(stem,".",extension))
  schema <- scia_read_vardom(file("VARDOM"))
  if(file.exists(file("VARFIX"))) schema <- scia_read_varfix(file("VARFIX"),schema)
  lists <- if(file.exists(file("STRUTT"))) scia_read_lists(file("STRUTT"),file("LISTE")) else list()
  model <- scia_compile(schema,scia_read_rules(file("REGOLE"),schema,lists),lists,simplify,strict)
  values <- if(isTRUE(data)&&file.exists(file("DATI"))) scia_read_data(file("DATI"),schema,pad=pad) else NULL
  parameters <- if(file.exists(file("PARM"))) scia_read_parameters(file("PARM")) else list()
  if(file.exists(file("PESI"))) {
    parameters$pesi_adjustments <- .read_pesi(file("PESI"),schema)
    model$legacy_pesi <- .file_lines(file("PESI"))
  }
  structure(list(model=model,data=values,parameters=parameters,path=normalizePath(path)),class="scia_project")
}
.legacy_condition <- function(values) {
  if(!length(values)) stop("Cannot export an empty condition.")
  if(any(nzchar(values)&!grepl("^[0-9]+$",values))) stop("Legacy SCIA export supports numeric codes and blank only.")
  a <- sort(unique(as.integer(values[nzchar(values)]))); pieces <- character()
  if(length(a)) {
    starts <- c(1L,which(diff(a)!=1L)+1L); ends <- c(starts[-1L]-1L,length(a))
    pieces <- vapply(seq_along(starts),function(i) if(a[starts[i]]==a[ends[i]]) as.character(a[starts[i]]) else paste0(a[starts[i]],"-",a[ends[i]]),character(1))
  }
  if("" %in% values) pieces <- c(pieces,"B")
  paste(pieces,collapse=",")
}
.rule_text <- function(model) vapply(model$edits,function(e) {
  if(!length(e)) return("* ReSCIA: universal incompatibility; no record is admissible")
  paste(vapply(names(e),function(v)paste0(v,"(",.legacy_condition(e[[v]]),")"),character(1)),collapse=" ")
},character(1))
scia_write_project <- function(model, path, data = NULL, result = NULL, extension = "dat") {
  .assert_model(model); s <- model$schema
  if(any(nchar(s$variables)>6)||is.null(s$position)||any(s$width>4)||any(s$position>9999))
    stop("Legacy export requires names <= 6 characters and a compatible fixed-width layout.")
  if(any(vapply(model$edits,function(e)!length(e),logical(1)))) stop("A universal incompatibility cannot be exported as legacy REGOLE.")
  dir.create(path,recursive=TRUE,showWarnings=FALSE); file <- function(stem)file.path(path,paste0(stem,".",extension))
  vardom <- vapply(seq_along(s$variables),function(j) {
    a <- sort(as.integer(s$domains[[j]][nzchar(s$domains[[j]])])); ranges <- character()
    if(anyNA(a)||any(a>9999)||any(a<0))stop("Legacy export requires codes from 0 to 9999.")
    if(length(a)) {
      starts <- c(1L,which(diff(a)!=1L)+1L); ends <- c(starts[-1L]-1L,length(a))
      ranges <- vapply(seq_along(starts),function(k)sprintf("%04d%04d",a[starts[k]],a[ends[k]]),character(1))
    }
    if(""%in%s$domains[[j]]) ranges <- c(ranges,"B   B   ")
    paste0(sprintf("%-6s%04d%d",s$variables[j],s$position[j],s$width[j]),paste(ranges,collapse=""))
  },character(1))
  export_model <- model
  if(!is.null(model$explicit_edits))export_model$edits <- model$explicit_edits
  writeLines(vardom,file("VARDOM")); writeLines(.rule_text(export_model),file("REGOLE"))
  writeLines(.rule_text(model),file(if(model$complete)"COMPLETO" else "MINSET"))
  writeLines(character(),file("STRUTT"));writeLines(character(),file("LISTE"))
  fix <- vapply(s$variables,function(v)sprintf("%-6s%d%s%s%-6s",v,s$fixity[v],if(v%in%s$keys)"K" else " ",if(v%in%s$marginal)"M" else " ",s$match[v]),character(1))
  writeLines(fix,file("VARFIX"))
  if(!is.null(model$legacy_pesi))writeLines(model$legacy_pesi,file("PESI"))
  if(!is.null(data)) scia_write_data(data,file("DATI"),s)
  if(!is.null(result)) {
    if(!inherits(result,"scia_result"))stop("result must be a scia_result.")
    subset_write <- function(values,indices,stem) {
      raw <- attr(values,"scia_raw_records")
      scia_write_data(values[indices,,drop=FALSE],file(stem),s,template=if(is.null(raw))NULL else raw[indices])
    }
    subset_write(result$original,which(result$before$valid),"ESATTI")
    subset_write(result$original,which(!result$before$valid),"ERRATI")
    subset_write(result$data,which(!result$before$valid & result$after$valid),"CORRETTI")
    subset_write(result$data,which(!result$after$valid),"INCORRETTI")
    scia_write_data(result$data,file("DATI_CORRETTI"),s)
    utils::write.csv(result$diagnostics,file.path(path,"ReSCIA_DIAGNOSTICS.csv"),row.names=FALSE)
    utils::write.csv(scia_report(result)$variables,file.path(path,"ReSCIA_VARIABLES.csv"),row.names=FALSE)
    saveRDS(result,file.path(path,"ReSCIA_RESULT.rds"))
  }
  saveRDS(model,file.path(path,"ReSCIA_MODEL.rds")); invisible(normalizePath(path))
}
