paper6_build_models <- function(root) {
  input_dir <- file.path(root, "input_SCIA")
  project <- ReSCIA::scia_read_project(input_dir, simplify = FALSE, pad = FALSE)
  global <- project$model
  s <- global$schema
  expected_variables <- sprintf("V%05d", 1:75)
  if (!identical(s$variables, expected_variables) || length(global$edits) != 657L) {
    stop("This launcher requires the documented 75-field, 657-edit FL525 model.")
  }
  global$schema <- ReSCIA::scia_schema(s$domains, s$position, s$width,
                                       fixity = c(V00075 = 9L))
  s <- global$schema
  spec <- utils::read.csv(file.path(root, "PARTIZIONI_PAPER.csv"),
                          stringsAsFactors = FALSE)
  mapping <- utils::read.csv(file.path(input_dir, "MAPPA_VARIABILI.csv"),
                             stringsAsFactors = FALSE)
  if (!identical(mapping$SCIA, s$variables) ||
      any(spec$original != mapping$original[match(spec$SCIA, mapping$SCIA)])) {
    stop("The variable dictionary and partition names disagree.")
  }
  labels <- sprintf("P%02d", 1:6)
  if (!setequal(unique(spec$partition), labels) || anyNA(spec$fixity)) {
    stop("Exactly P01 through P06 are required.")
  }
  # Exact membership and incoming contexts from the paper; END is fixed in each bag.
  expected_owned <- list(1:7, 8:37, 38:49, 50:66, 67:72, 73:74)
  expected_context <- list(integer(), c(2L, 4L, 6L, 7L), c(2L, 6L, 37L),
                           c(2L, 6L, 37L, 38L, 49L),
                           c(2L, 6L, 37L, 38L, 66L),
                           c(2L, 6L, 37L, 38L, 72L))
  owned <- lapply(expected_owned, function(v) s$variables[v])
  contexts <- lapply(expected_context, function(v) s$variables[v])
  owner <- setNames(integer(length(s$variables)), s$variables)
  for (k in seq_along(labels)) {
    a <- spec[spec$partition == labels[k], , drop = FALSE]
    if (anyDuplicated(a$SCIA) ||
        !setequal(a$SCIA[a$role == "owned"], owned[[k]]) ||
        !setequal(a$SCIA[a$role == "context"], contexts[[k]]) ||
        !identical(a$SCIA[a$role == "technical"], "V00075") ||
        any(a$fixity != ifelse(a$role == "owned", 0L, 9L))) {
      stop("Partition ", labels[k], " differs from the paper.")
    }
    owner[owned[[k]]] <- k
  }
  if (any(owner[1:74] == 0L) || owner[75] != 0L) stop("Invalid ownership.")
  assigned <- vapply(global$edits, function(e) max(owner[names(e)]), integer(1))
  expected_counts <- c(29L, 266L, 93L, 142L, 115L, 12L)
  if (!identical(tabulate(assigned, nbins = 6L), expected_counts)) {
    stop("The original edits do not reproduce the six rule counts in the paper.")
  }
  models <- vector("list", 6L)
  for (k in seq_along(labels)) {
    a <- spec[spec$partition == labels[k], , drop = FALSE]
    vars <- s$variables[s$variables %in% a$SCIA]
    fx <- setNames(a$fixity, a$SCIA)[vars]
    schema <- ReSCIA::scia_schema(s$domains[vars], s$position[vars], s$width[vars], fx)
    edits <- global$edits[assigned == k]
    if (any(!unique(unlist(lapply(edits, names))) %in% vars)) {
      stop("An original edit extends outside its assigned paper partition.")
    }
    models[[k]] <- ReSCIA::scia_compile(schema, edits, simplify = TRUE)
  }
  names(models) <- labels
  table <- data.frame(partition = labels, owned = lengths(owned),
                       fixed_context = lengths(contexts),
                       bag_size = vapply(models, function(m) length(m$schema$variables), integer(1)),
                       explicit_edits = expected_counts,
                       minset_edits = lengths(lapply(models, `[[`, "rules")))
  if (!identical(table$bag_size, c(8L, 35L, 16L, 23L, 12L, 8L))) {
    stop("The domain sizes differ from the paper.")
  }
  assignment <- data.frame(edit = seq_along(assigned), partition = labels[assigned],
                           variables = vapply(global$edits, function(e)
                             paste(names(e), collapse = " "), character(1)))
  list(project = project, global = global, models = models, owned = owned,
       contexts = contexts, table = table, assignment = assignment, assigned = assigned,
       mapping = mapping, spec = spec)
}

