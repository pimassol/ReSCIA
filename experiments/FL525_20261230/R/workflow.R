rr_csv <- function(x, file) utils::write.csv(x, file, row.names = FALSE,
                                           na = "", fileEncoding = "UTF-8")
rr_time <- function() unname(proc.time()[3L])
rr_log <- function(...) { cat(..., "\n", sep = ""); flush.console() }
rr_assert <- function(ok, text) if (!isTRUE(ok)) stop(text, call. = FALSE)

rr_hashes <- function(root) {
  h <- utils::read.csv(file.path(root, "INPUT_HASHES.csv"), stringsAsFactors = FALSE)
  p <- file.path(root, h$file)
  rr_assert(all(file.exists(p)), "Pacchetto incompleto: manca un input congelato.")
  rr_assert(identical(unname(tools::md5sum(p)), h$md5) &&
              all(file.info(p)$size == h$bytes),
            "Un file congelato e' cambiato: nessuna correzione avviata.")
  common <- scia_csv(file.path(root, "data/input_manifest.csv"))
  rr_assert(identical(unname(tools::md5sum(file.path(root, common$path))), common$md5),
            "Dati o metadati diversi dai confronti SSPICE gia' eseguiti.")
  rr_assert(h$md5[h$file == "data/FL525_30000.csv"] ==
              "3b75b5c695ad68a5eeb3ad957c072509" &&
              h$md5[h$file == "data/FL525_30000_riferimento_SSPICE.csv"] ==
              "ab34824854cdc6f82dd2915c159f3b2e",
            "Identita' dell'esperimento congelato non riconosciuta.")
  h
}

rr_codes <- function(raw, conversion, mapping) {
  a <- scia_encode(scia_recalc_aux_fl525(raw), conversion)
  names(a) <- mapping$SCIA[match(names(a), mapping$original)]
  for (v in names(a)) a[[v]] <- ifelse(a[[v]] == -9, "", as.character(a[[v]]))
  a
}

rr_common_metadata <- function(root, e, conversion, output) {
  # Direct, ordered equality of the 657 source incompatibilities, before minset.
  key <- function(cube) {
    cube <- cube[order(names(cube))]
    paste(vapply(names(cube), function(v) paste(v,
      paste(sort(as.character(cube[[v]])), collapse = ","), sep = "="),
      character(1)), collapse = ";")
  }
  source <- lapply(conversion$cubes, function(cube) {
    for (v in names(cube)) cube[[v]] <- ifelse(cube[[v]] == -9, "", as.character(cube[[v]]))
    names(cube) <- e$mapping$SCIA[match(names(cube), e$mapping$original)]
    cube
  })
  equality <- vapply(e$global$explicit_edits, key, character(1)) ==
    vapply(source, key, character(1))
  rr_assert(length(equality) == 657L && all(equality),
            "Le regole lette da ReSCIA differiscono dai cubi originali usati nel confronto SCIA.")
  domain_equal <- vapply(names(conversion$domains), function(v) {
    alias <- e$mapping$SCIA[match(v, e$mapping$original)]
    values <- ifelse(conversion$domains[[v]] == -9, "", as.character(conversion$domains[[v]]))
    setequal(values, e$global$schema$domains[[alias]])
  }, logical(1))
  rr_assert(length(domain_equal) == 75L && all(domain_equal), "Domini ReSCIA e SCIA discordanti.")
  native <- scia_csv(file.path(root, "baseline_SCIA/APPARTENENZA_VARIABILI.csv"))
  spec <- e$spec
  for (k in seq_len(6L)) {
    label <- sprintf("P%02d", k)
    a <- native[native$partizione == as.character(k), , drop = FALSE]
    b <- spec[spec$partition == label, , drop = FALSE]
    rr_assert(setequal(a$alias_SCIA, b$SCIA) &&
      identical(as.integer(a$fissita[match(b$SCIA, a$alias_SCIA)]), b$fixity),
      paste(label, "variabili o fissita' diverse dalla baseline nativa."))
  }
  rr_csv(data.frame(regola = seq_len(657L), identica_al_modello_originale_SCIA = equality),
         file.path(output, "EQUIVALENZA_657_REGOLE.csv"))
  rr_csv(data.frame(variabile = names(domain_equal), dominio_identico = domain_equal),
         file.path(output, "EQUIVALENZA_75_DOMINI.csv"))
  rr_log("Metadati verificati: 657 regole identiche; 75 domini identici; stesse sei partizioni e fissita'.")
}

rr_preflight <- function(root, e, output) {
  rr_log("Preverifica dei dati originali, corrotti e del risultato SCIA archiviato...")
  original <- e$project$data
  raw <- scia_csv(file.path(root, "data/FL525_30000.csv"))
  reference <- scia_csv(file.path(root, "data/FL525_30000_riferimento_SSPICE.csv"))
  native <- scia_csv(file.path(root, "baseline_SCIA/FL525_SCIA_RICOSTRUITO.csv"))
  m <- readRDS(file.path(root, "input_SCIA/MODELLO_CONVERSIONE.rds"))
  rr_common_metadata(root, e, m, output)
  ids <- raw$ID_RECORD
  rr_assert(nrow(raw) == 30000L && ncol(raw) == 73L && !anyDuplicated(ids) &&
              identical(ids, reference$ID_RECORD) && identical(ids, native$ID_RECORD) &&
              identical(names(raw), names(reference)) && identical(names(raw), names(native)),
            "ID, ordine o colonne dei tre dataset non coincidono.")
  rr_assert(identical(ids, scia_ids(attr(original, "scia_raw_records"))),
            "Gli ID di DATI.dat non coincidono con il CSV congelato.")
  encoded <- rr_codes(raw, m, e$mapping)
  rr_assert(all(vapply(names(original), function(v)
    identical(original[[v]], encoded[[v]]), logical(1))),
    "DATI.dat non e' la ricodifica esatta del nuovo CSV corrotto.")
  before <- ReSCIA::scia_check(e$global, original)
  rr_assert(before$n_valid == 19500L && before$n_invalid == 10500L,
            "Attesi 19500 record coerenti e 10500 incoerenti nel nuovo input.")
  verify <- function(d) {
    coded <- rr_codes(d, m, e$mapping)
    a <- ReSCIA::scia_check(e$global, coded)$valid
    b <- scia_check(scia_encode(scia_recalc_aux_fl525(d), m), m)$ammissibile
    c <- scia_horn(scia_recalc_aux_fl525(d), m)$ammissibile
    rr_assert(identical(a, b) && identical(a, c), "I tre verificatori indipendenti discordano.")
    a
  }
  rr_log("Controllo indipendente dell'input corrotto...")
  rr_assert(identical(before$valid, verify(raw)), "Controllo iniziale discordante.")
  rr_log("Controllo indipendente del riferimento originale...")
  rr_assert(all(verify(reference)), "Il riferimento originale contiene record incoerenti.")
  rr_log("Controllo indipendente del risultato CONCORD/SCIA archiviato...")
  rr_assert(all(verify(native)), "Il risultato CONCORD/SCIA archiviato non supera la verifica.")
  response <- e$mapping$original[e$mapping$role == "response"]
  rr_assert(length(response) == 71L, "Servono tutte le 71 risposte.")
  normal <- function(d) {
    enc <- scia_encode(scia_recalc_aux_fl525(d), m)
    for (v in m$map$original[m$map$encoding == "numeric_original"])
      d[[v]] <- ifelse(enc[[v]] == -9, "", as.character(enc[[v]]))
    d
  }
  changes <- function(a, b) vapply(response, function(v) a[[v]] != b[[v]], logical(nrow(a)))
  native_delta <- changes(normal(raw), normal(native))
  rr_assert(sum(native_delta) == 41891L &&
              !any(native_delta[before$valid, , drop = FALSE]) &&
              identical(raw$END_INTERVIEW, native$END_INTERVIEW),
            "La baseline SCIA non riproduce le 41891 modifiche e la conservazione dei record validi.")
  corruption <- changes(normal(reference), normal(raw))
  rr_assert(sum(rowSums(corruption) > 0) == 10500L && sum(corruption) == 44176L &&
              identical(rowSums(corruption) > 0, !before$valid) &&
              identical(raw$END_INTERVIEW, reference$END_INTERVIEW),
            "Le violazioni introdotte non riproducono il nuovo esperimento.")
  rr_csv(data.frame(ID_RECORD = ids, coerente_prima = before$valid,
                    celle_corrotte = rowSums(corruption)),
         file.path(output, "VALIDAZIONE_INPUT.csv"))
  rr_csv(data.frame(dataset = c("riferimento_originale", "input_corrotto", "SCIA_archiviato"),
                    record = 30000L, coerenti = c(30000L, 19500L, 30000L),
                    incoerenti = c(0L, 10500L, 0L), verificatori_concordi = TRUE),
         file.path(output, "PREFLIGHT.csv"))
  rr_log("Input verificato: 30000 record; 19500 coerenti; 10500 incoerenti; 71 risposte.")
  rr_log("Riferimento originale: 30000 coerenti. Baseline SCIA: 10500 risolti, 41891 celle.")
  list(raw = raw, reference = reference, native = native, conversion = m, ids = ids,
       before = before, response = response, normal = normal, changes = changes,
       native_changes = rowSums(native_delta), verify = verify)
}

rr_context_key <- function(d) apply(d, 1L, paste, collapse = "|")

rr_p02_source <- function(root, e, destination) {
  # Enumerate ALL domain states of P01, not the observed records.
  first <- e$models$P01
  grid <- do.call(expand.grid, c(first$schema$domains,
                                 list(KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)))
  valid <- ReSCIA::scia_check(first, grid)$valid
  model <- e$models$P02
  fixed <- model$schema$variables[model$schema$fixity == 9L]
  contexts <- unique(grid[valid, fixed, drop = FALSE])
  rownames(contexts) <- NULL
  archived <- readRDS(file.path(root, "baseline_SCIA/CERTIFICATO_UNIONE_P02.rds"))
  native_contexts <- archived$exhaustive_previous_contexts
  for (v in names(native_contexts))
    native_contexts[[v]] <- ifelse(native_contexts[[v]] == -9, "", as.character(native_contexts[[v]]))
  names(native_contexts) <- e$mapping$SCIA[match(names(native_contexts), e$mapping$original)]
  native_contexts <- native_contexts[, fixed, drop = FALSE]
  rr_assert(nrow(grid) == 98010L && sum(valid) == 1711L && nrow(contexts) == 5L &&
              setequal(rr_context_key(contexts), rr_context_key(native_contexts)),
            "I contesti ammessi da P01 differiscono dai cinque contesti nativi SCIA.")
  # Keep the native context order. Retain every fixed literal and the FULL domains.
  contexts <- native_contexts
  guarded <- list()
  counts <- integer(5L)
  for (g in seq_len(nrow(contexts))) {
    for (edit in model$explicit_edits) {
      compatible <- TRUE
      for (v in fixed) {
        value <- if (v %in% names(edit)) intersect(edit[[v]], contexts[[v]][g]) else contexts[[v]][g]
        if (!length(value)) { compatible <- FALSE; break }
        edit[[v]] <- value
      }
      if (compatible) {
        guarded[[length(guarded) + 1L]] <- edit
        counts[g] <- counts[g] + 1L
      }
    }
  }
  out <- ReSCIA::scia_compile(model$schema, guarded, simplify = TRUE)
  classes <- getFromNamespace(".fh_classes", "ReSCIA")
  rr_assert(identical(classes(model), classes(out)),
            "Le classi per l'imputazione cambierebbero: nessuna correzione avviata.")
  cert <- list(method = "full_FH_on_union_of_five_metadata_guarded_contexts",
    previous_domain_states = nrow(grid), previous_admitted_states = sum(valid),
    contexts = contexts, fixed_fields = fixed, original_explicit_edits = length(model$explicit_edits),
    guarded_source_edits = counts, guarded_minset = length(out$rules),
    fixed_domains_preserved = identical(out$schema, model$schema),
    same_imputation_classes = TRUE, same_six_partitions = TRUE,
    donor_pool_split = FALSE, imputation_calls = 1L)
  saveRDS(cert, file.path(destination, "P02_CONTESTI_METADATA.rds"))
  rr_csv(cbind(contesto = sprintf("C%03d", 1:5), contexts, edit_sorgente_intersecati = counts),
         file.path(destination, "P02_CONTESTI_METADATA.csv"))
  list(model = out, certificate = cert)
}

rr_prove_p02 <- function(source, closure, destination) {
  began <- rr_time()
  raw <- ReSCIA::scia_compile(source$schema, source$explicit_edits, simplify = FALSE)
  convert <- function(rules) lapply(rules, function(r)
    setNames(r$values, source$schema$variables[r$vars]))
  a <- convert(raw$rules); b <- convert(closure$rules)
  universe <- setNames(lapply(source$schema$sizes, seq_len), source$schema$variables)
  ca <- scia_cover_prepare_exact(a, universe)
  cb <- scia_cover_prepare_exact(b, universe)
  one <- vapply(a, cb$test, logical(1)); two <- vapply(b, ca$test, logical(1))
  rr_assert(all(one) && all(two), "La chiusura P02 non e' equivalente alle regole dei cinque contesti.")
  proof <- list(method = "exact_mutual_inclusion_finite_domain_search",
    source_in_closure = all(one), closure_in_source = all(two),
    original_guarded_cubes = length(a), complete_closure_cubes = length(b),
    source_search_nodes = ca$stats$nodes, closure_search_nodes = cb$stats$nodes,
    seconds = rr_time() - began)
  saveRDS(proof, file.path(destination, "P02_EQUIVALENZA_ESATTA.rds"))
  rr_csv(as.data.frame(proof), file.path(destination, "P02_EQUIVALENZA_ESATTA.csv"))
  rr_log("P02: doppia inclusione esatta superata; unica imputazione sul serbatoio originale.")
  proof$seconds
}

rr_localize <- function(model, records, cfg, destination) {
  n <- nrow(records)
  rr_log("Localizzazione exact_cover: ", n, " record; ", cfg$workers, " worker PSOCK/doParallel.")
  cluster <- getFromNamespace(".parallel_cluster", "ReSCIA")(cfg$workers)
  on.exit(getFromNamespace(".parallel_close", "ReSCIA")(cluster), add = TRUE)
  rr_csv(data.frame(worker = seq_len(cfg$workers),
    pid = unlist(parallel::clusterCall(cluster, Sys.getpid))),
    file.path(destination, "WORKERS.csv"))
  `%dopar%` <- foreach::`%dopar%`
  details <- vector("list", n)
  started <- rr_time()
  waves <- split(seq_len(n), ceiling(seq_len(n) / cfg$progress_records))
  for (wave in seq_along(waves)) {
    rows <- waves[[wave]]
    chunks <- split(rows, ceiling(seq_along(rows) / cfg$chunk_size))
    began <- rr_time()
    answers <- foreach::foreach(at = chunks, .inorder = TRUE, .packages = "ReSCIA",
                                .options.snow = list(preschedule = FALSE)) %dopar% {
      ReSCIA::scia_localize_classic(model, records[at, , drop = FALSE],
        algorithm = "exact_cover", weights = NULL,
        time_limit = cfg$cover_time_limit, max_nodes = Inf,
        legacy_seed = cfg$legacy_seed, workers = 1L, verbose = FALSE)$details
    }
    details[rows] <- unlist(answers, recursive = FALSE)
    done <- max(rows); elapsed <- rr_time() - started
    rr_log("  Batch ", wave, "/", length(waves), ": ", done, "/", n,
      " localizzati; ", round(rr_time() - began, 2), " s; residuo stimato ",
      round(elapsed / done * (n - done) / 60, 1), " min.")
  }
  loc <- getFromNamespace(".fh_localization", "ReSCIA")(model, records, details,
    setNames(rep(1, ncol(records)), names(records)), "exact_cover", cfg$legacy_seed)
  saveRDS(loc, file.path(destination, "LOCALIZATION.rds"))
  rr_csv(loc$diagnostics, file.path(destination, "LOCALIZATION_DIAGNOSTICS.csv"))
  rr_assert(all(loc$diagnostics$status == "optimal"),
            "Una localizzazione non ha raggiunto l'ottimo esatto; diagnostica conservata.")
  loc
}

rr_run <- function(root, output, cfg) {
  started <- rr_time()
  manifest <- rr_hashes(root)
  e <- paper6_build_models(root)
  rr_csv(manifest, file.path(output, "INPUT_HASHES.csv"))
  rr_csv(e$table, file.path(output, "PARTITIONS.csv"))
  rr_csv(e$spec, file.path(output, "PARTITION_VARIABLES.csv"))
  rr_csv(e$assignment, file.path(output, "RULE_ASSIGNMENT.csv"))
  saveRDS(cfg, file.path(output, "CONFIGURATION.rds"))
  writeLines(capture.output(dput(cfg)), file.path(output, "CONFIGURATION.txt"))
  writeLines(capture.output(sessionInfo()), file.path(output, "R_SESSION.txt"))
  p <- rr_preflight(root, e, output)
  original <- current <- e$project$data
  before <- p$before; ids <- p$ids; n <- nrow(current)
  rr_log("\nReSCIA ", as.character(utils::packageVersion("ReSCIA")), "; sei partizioni originali.")
  rr_log("Derivazione FH completa prima della localizzazione; imputazione ordinata per partizione.")
  print(e$table, row.names = FALSE)
  preflight_seconds <- rr_time() - started
  eligible <- rep(TRUE, n)
  failed <- rep(NA_character_, n)
  certified <- rep(TRUE, n)
  reports <- list()
  for (k in seq_len(6L)) {
    label <- sprintf("P%02d", k)
    destination <- file.path(output, "partitions", label)
    dir.create(destination, recursive = TRUE)
    source <- e$models[[k]]
    vars <- source$schema$variables; owned <- e$owned[[k]]
    fixed <- setdiff(vars, owned)
    rows <- which(eligible)
    stage_data <- current[rows, vars, drop = FALSE]
    local_before <- ReSCIA::scia_check(source, stage_data)
    donor_at <- which(local_before$valid)
    recipient_at <- which(!local_before$valid)
    donors <- stage_data[donor_at, , drop = FALSE]
    recipients <- stage_data[recipient_at, , drop = FALSE]
    rr_csv(data.frame(ID_RECORD = ids[rows[donor_at]]), file.path(destination, "DONOR_RECORD_IDS.csv"))
    ReSCIA::scia_write_project(source, file.path(destination, "model"))
    rr_log("\n========== ", label, " ==========")
    rr_log("Ammessi: ", length(rows), "; donatori locali: ", nrow(donors),
           "; da correggere: ", nrow(recipients), ".")
    derivation_seconds <- equivalence_seconds <- localization_seconds <- imputation_seconds <- 0
    closure_complete <- NA; closure_edits <- NA_integer_
    resolved <- local_certificates <- 0L
    if (length(recipient_at) && nrow(donors)) {
      began <- rr_time()
      if (k == 2L) {
        prepared <- rr_p02_source(root, e, destination)
        theory <- prepared$model
        actual_keys <- unique(rr_context_key(stage_data[, fixed, drop = FALSE]))
        rr_assert(all(actual_keys %in% rr_context_key(prepared$certificate$contexts)),
                  "Un record in ingresso a P02 non appartiene ai cinque contesti ammessi.")
      } else theory <- source
      complete <- ReSCIA::scia_derive_classic(theory, method = "optimized", workers = 1L,
        time_limit = cfg$derivation_time_limit, max_edits = cfg$max_edits,
        max_created = cfg$max_created, degenerate = "stop", verbose = TRUE)
      derivation_seconds <- rr_time() - began
      saveRDS(complete, file.path(destination, "FULL_FH_MODEL.rds"))
      rr_assert(isTRUE(complete$complete), paste(label,
        "derivazione incompleta: nessuna correzione di questa partizione."))
      closure_complete <- complete$complete; closure_edits <- length(complete$rules)
      if (k == 2L) equivalence_seconds <- rr_prove_p02(theory, complete, destination)
      rr_assert(identical(ReSCIA::scia_check(complete, stage_data)$valid, local_before$valid),
                paste(label, "le regole complete discordano dal modello originale."))
      began <- rr_time()
      localization <- rr_localize(complete, recipients, cfg, destination)
      localization_seconds <- rr_time() - began
      began <- rr_time()
      rr_log(label, ": imputazione unica, serbatoio e frequenze dell'intero blocco.")
      result <- ReSCIA::scia_impute_classic(complete, recipients,
        localization = localization, donors = donors, algorithm = "exact_cover",
        workers = 1L, time_limit = cfg$cover_time_limit, max_nodes = Inf,
        imputation = "all", reservoir_size = 50000L, max_donations = 99999L,
        legacy_seed = cfg$legacy_seed, frequency_data = stage_data, verbose = TRUE)
      imputation_seconds <- rr_time() - began
      rr_assert(!any(vapply(fixed, function(v)
        any(result$data[[v]] != recipients[[v]]), logical(1))),
        paste(label, "un contesto fisso e' cambiato."))
      source_after <- ReSCIA::scia_check(source, result$data)$valid
      rr_assert(identical(source_after, result$after$valid),
                paste(label, "la verifica finale discorderebbe dalle regole originali."))
      good <- which(source_after); bad <- which(!source_after)
      for (v in owned) current[[v]][rows[recipient_at[good]]] <- result$data[[v]][good]
      resolved <- length(good)
      if (length(bad)) {
        failed[rows[recipient_at[bad]]] <- label
        eligible[rows[recipient_at[bad]]] <- FALSE
      }
      certified[rows[recipient_at]] <- certified[rows[recipient_at]] & result$diagnostics$certified
      local_certificates <- sum(result$diagnostics$certified)
      rr_csv(cbind(ID_RECORD = ids[rows[recipient_at]], result$diagnostics),
             file.path(destination, "RECORD_DIAGNOSTICS.csv"))
      rr_csv(data.frame(ID_RECORD = ids[rows[donor_at]], donations = result$donor_usage),
             file.path(destination, "DONOR_USAGE.csv"))
      rr_csv(as.data.frame(table(result$diagnostics$imputation)), file.path(destination, "IMPUTATION_MODES.csv"))
      saveRDS(result, file.path(destination, "RESULT.rds"))
    } else if (length(recipient_at)) {
      failed[rows[recipient_at]] <- label
      eligible[rows[recipient_at]] <- FALSE
      certified[rows[recipient_at]] <- FALSE
    }
    began <- rr_time()
    prefix <- ReSCIA::scia_compile(e$global$schema,
      e$global$edits[e$assigned <= k], simplify = FALSE)
    check <- ReSCIA::scia_check(prefix, current)
    rr_assert(all(check$valid[eligible]), paste(label, "un record accettato viola un blocco precedente."))
    rr_assert(!any(vapply(names(original), function(v)
      any(current[[v]][before$valid] != original[[v]][before$valid]), logical(1))),
      "Un record inizialmente coerente e' stato alterato.")
    validation_seconds <- rr_time() - began
    report <- data.frame(partition = label, eligible = length(rows),
      local_valid_donors = nrow(donors), local_invalid = nrow(recipients),
      resolved = resolved, unresolved = nrow(recipients) - resolved,
      derivation_required = length(recipient_at) > 0L && nrow(donors) > 0L,
      full_closure_complete = closure_complete, closure_edits = closure_edits,
      derivation_seconds = derivation_seconds, equivalence_seconds = equivalence_seconds,
      localization_seconds = localization_seconds, imputation_seconds = imputation_seconds,
      validation_seconds = validation_seconds, local_cost_certificates = local_certificates)
    reports[[k]] <- report
    rr_csv(report, file.path(destination, "SUMMARY.csv"))
    rr_csv(do.call(rbind, reports), file.path(output, "PARTITION_REPORT.csv"))
    saveRDS(list(format = "ReSCIA-restart-stage-20261230", last_partition = label,
      data = current, eligible = eligible, failed_partition = failed,
      conditional_local_certified = certified, reports = reports, config = cfg),
      file.path(output, "LATEST_STAGE_CHECKPOINT.rds"))
    rr_log(label, ": ", resolved, "/", nrow(recipients), " risolti; ",
      nrow(recipients) - resolved, " irrisolti. Checkpoint salvato.")
  }
  pipeline_seconds <- rr_time() - started
  rr_finish(root, output, cfg, e, p, current, failed, certified, reports,
            preflight_seconds, pipeline_seconds)
}
