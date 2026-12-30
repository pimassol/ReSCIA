rr_write_dat <- function(data, file, schema, template) {
  # Same field formatting as scia_write_data(), vectorized over records.
  # Keeping this orchestration separate leaves the ReSCIA package unchanged.
  rr_assert(length(template) == nrow(data), "Template DATI con numero record errato.")
  need <- max(schema$position + schema$width - 1L)
  lines <- template
  short <- nchar(lines, type = "chars") < need
  if (any(short)) lines[short] <- paste0(lines[short], strrep(" ", need - nchar(lines[short])))
  for (j in seq_along(schema$variables)) {
    value <- as.character(data[[schema$variables[j]]]); width <- schema$width[j]
    rr_assert(!anyNA(value) && all(nchar(value) <= width), "Campo DATI mancante o troppo largo.")
    text <- paste0(value, strrep(" ", width - nchar(value)))
    numeric <- grepl("^[0-9]+$", value)
    text[numeric] <- paste0(strrep("0", width - nchar(value[numeric])), value[numeric])
    substr(lines, schema$position[j], schema$position[j] + width - 1L) <- text
  }
  writeLines(lines, file, useBytes = TRUE)
  invisible(file)
}

rr_finish <- function(root, output, cfg, e, p, current, failed, certified, reports,
                      preflight_seconds, pipeline_seconds) {
  began <- rr_time()
  rr_log("\nVerifica globale ed esportazione delle 71 risposte originali...")
  original <- e$project$data; n <- nrow(current); ids <- p$ids
  before <- p$before; after <- ReSCIA::scia_check(e$global, current)
  delta <- vapply(names(original), function(v) original[[v]] != current[[v]], logical(n))
  answers <- e$mapping$SCIA[e$mapping$role == "response"]
  auxiliary <- e$mapping$SCIA[e$mapping$role == "derived_VAUX"]
  response_changes <- rowSums(delta[, answers, drop = FALSE])
  auxiliary_changes <- rowSums(delta[, auxiliary, drop = FALSE])
  rr_assert(!any(delta[before$valid, , drop = FALSE]) && !any(delta[, "V00075"]),
            "Conservazione dei record coerenti o END_INTERVIEW non rispettata.")
  dat <- file.path(output, "DATI_CORRETTI_RESCIA.dat")
  rr_log("Esportazione DATI a larghezza fissa e rilettura...")
  rr_write_dat(current, dat, e$global$schema, attr(original, "scia_raw_records"))
  exported <- ReSCIA::scia_read_data(dat, e$global$schema, pad = FALSE)
  rr_assert(all(vapply(names(current), function(v)
    identical(current[[v]], exported[[v]]), logical(1))) &&
    identical(scia_ids(attr(exported, "scia_raw_records")), ids),
    "L'esportazione DATI ha cambiato valori o ID.")
  restored <- scia_restore(attr(exported, "scia_raw_records"),
    scia_recalc_aux_fl525(p$raw), p$conversion, ids[before$valid])
  raw_final <- restored$data[, names(p$raw), drop = FALSE]
  rr_csv(raw_final, file.path(output, "FL525_RESCIA_RICOSTRUITO.csv"))
  reread <- scia_csv(file.path(output, "FL525_RESCIA_RICOSTRUITO.csv"))
  rr_assert(identical(raw_final, reread), "Rilettura del CSV finale non fedele.")
  # Recompute auxiliary fields from the actual 71 exported responses.
  recomputed <- rr_codes(reread, p$conversion, e$mapping)
  aux_match <- rep(TRUE, n)
  for (v in auxiliary) aux_match <- aux_match & recomputed[[v]] == exported[[v]]
  rr_log("Controlli globali ReSCIA, cubi originali, Horn e VAUX ricalcolate...")
  c1 <- ReSCIA::scia_check(e$global, exported)$valid
  c2 <- scia_check(restored$encoded, p$conversion)$ammissibile
  c3 <- scia_horn(scia_recalc_aux_fl525(reread), p$conversion)$ammissibile
  c4 <- ReSCIA::scia_check(e$global, recomputed)$valid
  rr_assert(identical(c1, c2) && identical(c1, c3) && identical(c1, c4) && all(aux_match),
            "I controlli indipendenti sull'esportazione o le VAUX ricalcolate discordano.")
  rr_assert(identical(c1, after$valid), "La ricostruzione delle risposte cambia l'ammissibilita'.")
  raw_delta <- p$changes(p$normal(p$raw), p$normal(reread))
  rr_assert(identical(unname(rowSums(raw_delta)), unname(response_changes)),
            "Il costo sulle 71 risposte non coincide con quello della codifica SCIA.")
  rr_csv(data.frame(ID_RECORD = ids, ReSCIA = c1, cubi_originali_R = c2,
    Horn_originale = c3, risposte_VAUX_ricalcolate = c4, VAUX_coincidenti = aux_match),
    file.path(output, "VERIFICA_INDIPENDENTE_RESCIA.csv"))
  rr_csv(restored$text_log, file.path(output, "RICOSTRUZIONE_TESTI_D12_DX4.csv"))
  readable <- current
  names(readable) <- e$mapping$original[match(names(readable), e$mapping$SCIA)]
  rr_csv(cbind(ID_RECORD = ids, readable), file.path(output, "DATI_CORRETTI_CODIFICA_SCIA.csv"))
  diagnostics <- data.frame(ID_RECORD = ids, coerente_prima = before$valid,
    coerente_dopo = after$valid, celle_risposte_modificate = response_changes,
    celle_VAUX_modificate = auxiliary_changes, partizione_non_risolta = failed,
    ottimi_condizionati_locali_certificati = after$valid & certified,
    ottimo_globale_certificato = before$valid,
    costo_ottimo_globale = ifelse(before$valid, 0, NA_real_))
  rr_csv(diagnostics, file.path(output, "DIAGNOSTICA_RECORD_RESCIA.csv"))
  rr_csv(diagnostics[!after$valid, , drop = FALSE], file.path(output, "IRRISOLTI_RESCIA.csv"))
  rr_csv(data.frame(variabile = e$mapping$original, SCIA = e$mapping$SCIA,
    ruolo = e$mapping$role, celle_modificate = colSums(delta)),
    file.path(output, "MODIFICHE_PER_VARIABILE.csv"))
  modified <- which(raw_delta, arr.ind = TRUE)
  cells <- data.frame(ID_RECORD = ids[modified[, 1L]],
    variabile = colnames(raw_delta)[modified[, 2L]], prima = character(nrow(modified)),
    dopo = character(nrow(modified)))
  for (v in unique(cells$variabile)) {
    at <- which(cells$variabile == v); rows <- match(cells$ID_RECORD[at], ids)
    cells$prima[at] <- p$raw[[v]][rows]; cells$dopo[at] <- reread[[v]][rows]
  }
  rr_csv(cells, file.path(output, "CELLE_MODIFICATE_RESCIA.csv"))
  reports <- do.call(rbind, reports)
  required <- reports$derivation_required
  rr_assert(all(reports$full_closure_complete[required]), "Un blocco corretto manca della derivazione completa.")
  invalid <- !before$valid; solved <- invalid & after$valid
  common <- solved # Archived SCIA is independently verified valid on ALL records.
  methods <- c("ReSCIA", "CONCORD_SCIA")
  comparison <- data.frame(metodo = methods, record = n,
    coerenti_prima = before$n_valid, incoerenti_prima = before$n_invalid,
    risolti = c(sum(solved), 10500L), irrisolti = c(sum(invalid & !after$valid), 0L),
    regressioni = c(sum(before$valid & !after$valid), 0L),
    celle_modificate = c(sum(response_changes), sum(p$native_changes)),
    variabili_confrontate = 71L)
  rr_csv(comparison, file.path(output, "CONFRONTO_RESCIA_SCIA_RIEPILOGO.csv"))
  paired <- data.frame(entrambi = sum(common), solo_ReSCIA = 0L,
    solo_SCIA = sum(invalid & !after$valid), nessuno = 0L)
  rr_csv(paired, file.path(output, "ESITI_APPAIATI.csv"))
  rr_csv(data.frame(ID_RECORD = ids, coerente_prima = before$valid,
    ReSCIA_coerente_dopo = after$valid, SCIA_coerente_dopo = TRUE,
    ReSCIA_celle = response_changes, SCIA_celle = p$native_changes,
    risolti_entrambi = common), file.path(output, "CONFRONTO_RESCIA_SCIA_RECORD.csv"))
  cost_row <- function(method, x, at, label) {
    z <- x[at]
    data.frame(metodo = method, insieme = label, record = length(z), celle = sum(z),
      media = if (length(z)) mean(z) else NA_real_,
      mediana = if (length(z)) stats::median(z) else NA_real_,
      massimo = if (length(z)) max(z) else NA_real_)
  }
  costs <- rbind(cost_row("ReSCIA", response_changes, common, "risolti_entrambi"),
    cost_row("CONCORD_SCIA", p$native_changes, common, "risolti_entrambi"),
    cost_row("ReSCIA", response_changes, invalid, "incoerenti_iniziali"),
    cost_row("CONCORD_SCIA", p$native_changes, invalid, "incoerenti_iniziali"))
  rr_csv(costs, file.path(output, "COSTI_CONFRONTO.csv"))
  distribution <- table(response_changes[invalid])
  rr_csv(data.frame(celle_modificate = as.integer(names(distribution)),
    record = as.integer(distribution)), file.path(output, "DISTRIBUZIONE_MODIFICHE.csv"))
  summary <- data.frame(metodo = "ReSCIA", versione = as.character(utils::packageVersion("ReSCIA")),
    algoritmo = "exact_cover", record = n, coerenti_prima = before$n_valid,
    incoerenti_prima = before$n_invalid, risolti = sum(solved), irrisolti = after$n_invalid,
    regressioni = sum(before$valid & !after$valid),
    celle_risposte_modificate = sum(response_changes), celle_VAUX_modificate = sum(auxiliary_changes),
    donazioni_testi_supplementari = nrow(restored$text_log),
    risolti_con_certificati_locali = sum(solved & certified),
    partizioni = 6L, worker_localizzazione = cfg$workers,
    derivazioni_richieste = sum(required), derivazioni_complete = sum(required),
    secondi_preflight = preflight_seconds, secondi_DERIVAZ = sum(reports$derivation_seconds),
    secondi_equivalenza = sum(reports$equivalence_seconds),
    secondi_localizzazione = sum(reports$localization_seconds),
    secondi_imputazione = sum(reports$imputation_seconds),
    secondi_verifiche_blocchi = sum(reports$validation_seconds),
    secondi_pipeline_incluso_preflight = pipeline_seconds,
    secondi_verifica_finale_export_confronto = rr_time() - began,
    sistema_operativo = .Platform$OS.type)
  rr_csv(summary, file.path(output, "RIEPILOGO_RESCIA.csv"))
  timing <- data.frame(ambito = c("preflight", "derivazione_FH", "equivalenza_P02",
    "localizzazione_exact_cover", "imputazione", "verifiche_blocchi",
    "pipeline_incluso_preflight", "verifica_finale_export_confronto"),
    secondi_ReSCIA = numeric(8L), row.names = NULL)
  # Explicitly map timing fields; do not infer equality with native executable scopes.
  timing$secondi_ReSCIA <- c(preflight_seconds, sum(reports$derivation_seconds),
    sum(reports$equivalence_seconds), sum(reports$localization_seconds),
    sum(reports$imputation_seconds), sum(reports$validation_seconds),
    pipeline_seconds, summary$secondi_verifica_finale_export_confronto)
  rr_csv(timing, file.path(output, "TEMPI_RESCIA.csv"))
  writeLines(c(
    "Frozen input: FL525_30000.csv and FL525_30000_riferimento_SSPICE.csv from SSPICE_RESTART_20261228.",
    "The reference is used only for validation; never as donors or a correction target.",
    "CONCORD/SCIA baseline: RISULTATI_SCIA_GERARCHICO_20261229_231422_65380 (Windows).",
    "Same six ordered variable partitions, domain metadata, explicit edits and incoming fixed contexts.",
    "P02 uses all five contexts admitted by exhaustive P01 metadata validation, retaining all guards and domains.",
    "ReSCIA derives the full FH closure of their guarded union; exact mutual inclusion is checked before editing.",
    "One ordered imputation call per partition; the local donor pool is not split by context or progress batch.",
    "Localisation uses six PSOCK workers registered with doParallel; imputation retains shared donor state and order.",
    "Costs in comparisons count all 71 original response fields; three derived auxiliaries are reported separately.",
    "D12/DX4 model presence. Newly required text uses the same supplementary reconstruction as the SCIA baseline.",
    "Local exact-cover certificates concern the current partition including its owned auxiliaries, conditional on fixed incoming fields.",
    "They do not certify a global minimum over 71 responses across dependent partitions.",
    "Timing scopes differ: the native GENIMP combines localisation and imputation; ReSCIA reports these separately.",
    "See baseline_SCIA timing files. Do not mix Linux functional-test timings with the Windows paper benchmark.",
    "This experiment belongs in pimassol/ReSCIA, not SSPICE-comparisons. Publish verified Windows results after review."
  ), file.path(output, "NOTE_CONFRONTO.txt"))
  saveRDS(list(summary = summary, comparison = comparison, paired = paired, costs = costs,
    diagnostics = diagnostics, data = current, config = cfg, partition_report = reports),
    file.path(output, "RESCIA_CONFRONTO_RESULT.rds"))
  rr_csv(data.frame(stato = if (after$n_invalid) "COMPLETATO_CON_IRRISOLTI" else "COMPLETATO_TUTTI_AMMISSIBILI",
    fase = "confronto_completato", risultato = basename(output)), file.path(output, "STATO_RUN.csv"))
  rr_log("\nCONFRONTO COMPLETATO")
  print(comparison, row.names = FALSE)
  rr_log("\nCosti sui record risolti da entrambi:")
  print(costs[costs$insieme == "risolti_entrambi", ], row.names = FALSE)
  rr_log("\nRisultati: ", output)
  invisible(summary)
}
