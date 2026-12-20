.codes <- function(x) {
  x <- trimws(as.character(x)); x[is.na(x)] <- ""
  numeric_code <- grepl("^[0-9]+$", x)
  x[numeric_code] <- sub("^0+(?=[0-9])", "", x[numeric_code], perl = TRUE)
  x
}
.assert_model <- function(x) {
  if (!inherits(x, "scia_model")) stop("A compiled scia_model is required.", call. = FALSE)
}
.named_parameter <- function(x, vars, default, label) {
  ans <- rep(default, length(vars)); names(ans) <- vars
  if (is.null(x)) return(ans)
  if (is.null(names(x))) {
    if (length(x) != length(vars)) stop(label, " must have one entry per variable.")
    ans[] <- x
  } else {
    if (any(!names(x) %in% vars)) stop("Unknown variable in ", label, ".")
    ans[names(x)] <- x
  }
  ans
}
scia_schema <- function(domains, position = NULL, width = NULL, fixity = NULL,
                        keys = character(), match = NULL, marginal = character()) {
  if (!is.list(domains) || !length(domains) || is.null(names(domains)) ||
      any(!nzchar(names(domains))) || anyDuplicated(names(domains)))
    stop("domains must be a nonempty named list with unique variable names.")
  domains <- lapply(domains, function(x) {
    y <- .codes(x)
    if (!length(y) || anyDuplicated(y)) stop("Every domain must be nonempty and contain unique canonical codes.")
    y
  })
  vars <- names(domains)
  fixity <- .named_parameter(fixity, vars, 0L, "fixity")
  if (anyNA(fixity) || any(fixity != as.integer(fixity)) || any(!fixity %in% 0:9))
    stop("fixity must contain integers from 0 to 9.")
  fixity <- as.integer(fixity); names(fixity) <- vars
  if (any(!keys %in% vars) || any(!marginal %in% vars)) stop("Unknown key or marginal variable.")
  fixity[keys] <- 9L
  mt <- .named_parameter(match, vars, "", "match")
  if (any(!mt %in% c("", vars))) stop("Unknown matching variable.")
  if (!is.null(position) || !is.null(width)) {
    if (is.null(position) || is.null(width)) stop("Supply both position and width.")
    position <- .named_parameter(position, vars, NA_integer_, "position")
    width <- .named_parameter(width, vars, NA_integer_, "width")
    if (anyNA(position) || anyNA(width) || any(position < 1 | width < 1) ||
        any(position != as.integer(position)) || any(width != as.integer(width))) stop("Invalid fixed-width layout.")
    ord <- order(position)
    if (length(vars) > 1L && any(position[ord][-1L] <= (position + width - 1L)[ord][-length(vars)]))
      stop("Variable fields overlap.")
  }
  structure(list(domains = domains, variables = vars, sizes = lengths(domains),
    position = position, width = width, fixity = fixity, keys = keys,
    match = mt, marginal = marginal), class = "scia_schema")
}
scia_edit <- function(...) {
  x <- list(...)
  if (is.null(names(x)) || any(!nzchar(names(x))) || anyDuplicated(names(x)))
    stop("An edit requires unique named variable conditions.")
  lapply(x, .codes)
}
.parse_values <- function(text, domain) {
  text <- trimws(text)
  if (!nzchar(text)) return("")
  parts <- trimws(strsplit(text, ",", fixed = TRUE)[[1]])
  out <- character()
  for (a in parts) {
    if (toupper(a) == "B") { out <- c(out, ""); next }
    if (grepl("^[0-9]+[[:space:]]*-[[:space:]]*[0-9]+$", a)) {
      b <- as.integer(strsplit(gsub("[[:space:]]", "", a), "-", fixed = TRUE)[[1]])
      if (b[2] < b[1] || b[2] - b[1] > 1e6) stop("Invalid or excessively large domain interval: ", a)
      out <- c(out, as.character(seq.int(b[1], b[2])))
    } else out <- c(out, .codes(a))
  }
  out <- unique(out)
  if (any(!out %in% domain)) stop("Rule code outside its declared domain: ", paste(setdiff(out, domain), collapse = ","))
  out
}
.parse_rules <- function(lines, schema, lists = list()) {
  logical_lines <- character(); logical_sources <- integer(); pending <- ""; first <- 0L
  for (i in seq_along(lines)) {
    text <- trimws(lines[i])
    if (!nzchar(text) || startsWith(text, "*") || startsWith(text, "#")) next
    if (!nzchar(pending)) first <- i
    continuation <- grepl("%[[:space:]]*$", text)
    text <- sub("%[[:space:]]*$", "", text)
    pending <- trimws(paste(pending, text))
    if (!continuation) { logical_lines <- c(logical_lines, pending); logical_sources <- c(logical_sources, first); pending <- "" }
  }
  if (nzchar(pending)) stop("Unterminated continuation on rule line ", first)
  lines <- logical_lines
  pattern <- "([A-Za-z][A-Za-z0-9_.]*)[[:space:]]*([(<])([^)]*)\\)"
  out <- list(); source_line <- integer()
  for (line in seq_along(lines)) {
    text <- trimws(lines[line])
    if (!nzchar(text) || startsWith(text, "*") || startsWith(text, "#")) next
    at <- gregexpr(pattern, text, perl = TRUE)
    tokens <- regmatches(text, at)[[1]]
    if (!length(tokens) || nzchar(gsub("[[:space:]]", "", gsub(pattern, "", text, perl = TRUE))))
      stop("Invalid edit syntax on line ", line, ": ", text)
    expanded <- list(list())
    for (token in tokens) {
      m <- regmatches(token, regexec(pattern, token, perl = TRUE))[[1]]
      v <- m[2]; negative <- m[3] == "<"; content <- m[4]
      members <- if (v %in% schema$variables) v else lists[[v]]$variables
      if (!length(members)) stop("Unknown variable/list '", v, "' on line ", line)
      conditions <- lapply(members, function(nm) {
        val <- .parse_values(content, schema$domains[[nm]])
        if (negative) val <- setdiff(schema$domains[[nm]], val)
        val
      }); names(conditions) <- members
      is_or <- length(members) > 1L && identical(lists[[v]]$type, "OR")
      next_expanded <- list()
      for (e in expanded) {
        if (any(names(conditions) %in% names(e))) stop("Repeated variable in edit on line ", line)
        if (is_or) for (nm in members) next_expanded[[length(next_expanded) + 1L]] <- c(e, conditions[nm])
        else next_expanded[[length(next_expanded) + 1L]] <- c(e, conditions)
      }
      expanded <- next_expanded
    }
    for (e in expanded) { out[[length(out) + 1L]] <- e; source_line <- c(source_line, logical_sources[line]) }
  }
  attr(out, "source_line") <- source_line
  out
}
.encode_edit <- function(e, schema) {
  if (!is.list(e) || (length(e) && (is.null(names(e)) || anyDuplicated(names(e))))) stop("Invalid edit list.")
  if (any(!names(e) %in% schema$variables)) stop("Unknown variable in edit.")
  e <- e[order(match(names(e), schema$variables))]
  vars <- as.integer(match(names(e), schema$variables))
  values <- lapply(seq_along(e), function(k) {
    z <- match(.codes(e[[k]]), schema$domains[[vars[k]]])
    if (anyNA(z)) stop("An edit contains an out-of-domain code.")
    as.integer(sort(unique(z)))
  })
  list(vars = vars, values = values)
}
.decode_edit <- function(r, schema) {
  out <- lapply(seq_along(r$vars), function(k) schema$domains[[r$vars[k]]][r$values[[k]]])
  names(out) <- schema$variables[r$vars]; out
}
scia_compile <- function(schema, edits, lists = list(), simplify = TRUE, strict = FALSE) {
  if (!inherits(schema, "scia_schema")) stop("schema must be created with scia_schema().")
  original <- edits
  if (is.character(edits)) edits <- .parse_rules(edits, schema, lists)
  if (!is.list(edits)) stop("edits must be SCIA rule text or a list of edit lists.")
  rules <- lapply(edits, .encode_edit, schema = schema)
  # Empty conditions are impossible incompatibilities, and can be removed.
  keep <- !vapply(rules, function(r) any(lengths(r$values) == 0L), logical(1))
  rules <- rules[keep]
  model <- structure(list(schema = schema, rules = rules, edits = edits[keep],
    original = original, explicit_edits = edits[keep], complete = FALSE, generation = NULL, strict = strict,
    source_lines = attr(edits, "source_line")[keep], lists = lists), class = "scia_model")
  if (simplify) model <- scia_minset(model)
  if (strict && any(vapply(model$rules, function(r) length(r$vars) < 2L, logical(1))))
    stop("SCIA strict mode rejects degenerate edits with fewer than two variables.")
  model
}
.derive_call <- function(model, closure, time_limit, max_edits, max_nodes) {
  .assert_model(model)
  if (anyNA(c(time_limit, max_edits, max_nodes)) || any(c(time_limit, max_edits, max_nodes) <= 0))
    stop("Derivation limits must be strictly positive.")
  result <- .Call("rscia_derive", model$rules, as.integer(model$schema$sizes),
    closure, as.double(max_edits), as.double(max_nodes), as.double(time_limit), PACKAGE = "ReSCIA")
  previous <- model$generation
  if (!is.null(previous)) {
    offset <- previous$created
    result$parents <- lapply(seq_along(result$parents), function(i) {
      input <- result$input_indices[i]
      if (input > 0L) previous$ids[input] else result$parents[[i]] + offset
    })
    result$operations[result$input_indices > 0L] <- "carry"
    result$ids <- result$ids + offset
    result$parents <- c(previous$parents, result$parents)
    result$generators <- c(previous$generators, result$generators)
    result$operations <- c(previous$operations, result$operations)
    result$input_indices <- c(previous$input_indices, rep(0L, result$created))
    result$created <- offset + result$created
  }
  model$rules <- result$rules
  model$edits <- lapply(result$rules, .decode_edit, schema = model$schema)
  model$complete <- result$complete
  model$generation <- result[setdiff(names(result), "rules")]
  model
}
scia_minset <- function(model, time_limit = Inf) .derive_call(model, FALSE, time_limit, Inf, Inf)
scia_derive <- function(model, time_limit = 60, max_edits = Inf, max_nodes = Inf) {
  result <- .derive_call(model, TRUE, time_limit, max_edits, max_nodes)
  if (!result$complete) warning("Derivation is incomplete: ", result$generation$reason,
    ". Direct localisation remains available; this is not a complete edit set.", call. = FALSE)
  result
}
.data_codes <- function(data, schema) {
  if (is.vector(data) && !is.list(data)) {
    if (is.null(names(data))) names(data) <- schema$variables
    data <- as.data.frame(as.list(data), stringsAsFactors = FALSE)
  }
  if (!is.data.frame(data) || any(!schema$variables %in% names(data)))
    stop("data must contain all schema variables.")
  out <- lapply(data[schema$variables], .codes)
  result <- as.data.frame(out, stringsAsFactors = FALSE, optional = TRUE)
  names(result) <- schema$variables; result
}
.encode_data <- function(data, schema) {
  x <- .data_codes(data, schema)
  ans <- matrix(0L, nrow(x), length(schema$variables), dimnames = list(NULL, schema$variables))
  for (j in seq_along(x)) { z <- match(x[[j]], schema$domains[[j]]); z[is.na(z)] <- 0L; ans[, j] <- as.integer(z) }
  ans
}
scia_check <- function(model, data) {
  .assert_model(model)
  x <- .encode_data(data, model$schema)
  out <- .Call("rscia_check", x, model$rules, as.integer(model$schema$sizes), PACKAGE = "ReSCIA")
  out$n_records <- nrow(x); out$n_valid <- sum(out$valid); out$n_invalid <- sum(!out$valid)
  names(out$domain_counts) <- model$schema$variables
  class(out) <- "scia_check"; out
}
print.scia_model <- function(x, ...) {
  cat("ReSCIA model:", length(x$schema$variables), "variables;", length(x$rules), "edits\n")
  cat("Complete implicit-edit closure:", x$complete, "\n")
  if (!is.null(x$generation)) cat("Rule processing:", x$generation$reason, "\n")
  invisible(x)
}
print.scia_check <- function(x, ...) {
  cat("ReSCIA check:", x$n_records, "records;", x$n_valid, "valid;", x$n_invalid, "invalid\n")
  invisible(x)
}
