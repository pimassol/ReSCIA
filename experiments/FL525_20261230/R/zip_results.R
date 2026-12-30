# Collect only this completed/interrupted run, its input, source and baseline.
rr_zip <- function(progetto, risultato, mostra = TRUE) {
  windows <- .Platform$OS.type == "windows"
  progetto <- normalizePath(progetto, winslash = "/", mustWork = TRUE)
  risultato <- normalizePath(risultato, winslash = "/", mustWork = TRUE)
  radice <- dirname(progetto)
  if (!startsWith(risultato, paste0(progetto, "/runs/"))) stop("Run esterno al progetto.")
  roots <- file.path(progetto, c("R", "data", "metadati", "input_SCIA", "baseline_SCIA", "package"))
  files <- unlist(lapply(c(roots, risultato), list.files, recursive = TRUE,
                         full.names = TRUE, all.files = TRUE, no.. = TRUE))
  top <- list.files(progetto, full.names = TRUE)
  top <- top[!file.info(top)$isdir]
  assoluti <- sort(unique(c(files, top)))
  assoluti <- assoluti[!file.info(assoluti)$isdir]
  if (!length(assoluti)) stop("Nessun file da archiviare.")
  info <- file.info(assoluti)
  if (anyNA(info$size) || any(file.access(assoluti, 4L) != 0L)) stop("File non leggibile.")
  relativi <- paste0(basename(progetto), "/", substring(assoluti, nchar(progetto) + 2L))
  nome <- paste0("RISULTATI_RESCIA_CONCORD_", format(Sys.time(), "%Y%m%d_%H%M%S"))
  archivio <- file.path(radice, paste0(nome, ".zip"))
  k <- 1L
  while (file.exists(archivio) || file.exists(paste0(archivio, ".partial"))) {
    k <- k + 1L
    archivio <- file.path(radice, paste0(nome, "_", k, ".zip"))
  }
  cat("Cartella del progetto: ", progetto, "\n", sep = "")
  cat("Creazione ZIP: ", length(relativi), " file, ",
      round(sum(info$size) / 1024^2, 1), " MB prima della compressione.\n",
      sep = "")
  cat("Programmi R: ", sum(grepl("\\.[Rr]$", assoluti)),
      "; eseguibili EXE: ", sum(grepl("\\.exe$", assoluti, ignore.case = TRUE)),
      "; DLL: ", sum(grepl("\\.dll$", assoluti, ignore.case = TRUE)), "\n", sep = "")
  cat("Lo ZIP viene creato accanto alla cartella del progetto.\n")
  flush.console()

  if (windows) {
    powershell <- unname(Sys.which("powershell.exe"))
    if (!nzchar(powershell)) powershell <- file.path(
      Sys.getenv("SystemRoot"), "System32", "WindowsPowerShell", "v1.0",
      "powershell.exe")
    if (!file.exists(powershell)) stop("Windows PowerShell non trovato.")
    elenco <- tempfile("scia_elenco_", fileext = ".tsv")
    programma <- tempfile("scia_zip_", fileext = ".ps1")
    on.exit(unlink(c(elenco, programma)), add = TRUE)
    writeLines(enc2utf8(paste(relativi, sprintf("%.0f", info$size), sep = "\t")),
               elenco, useBytes = TRUE)
    writeLines(c(
      'param([string]$ProjectRoot, [string]$Manifest, [string]$ZipPath)',
      '$ErrorActionPreference = "Stop"',
      'Add-Type -AssemblyName System.IO.Compression',
      'Add-Type -AssemblyName System.IO.Compression.FileSystem',
      '$items = [System.IO.File]::ReadAllLines($Manifest, [Text.Encoding]::UTF8)',
      '$partial = $ZipPath + ".partial"',
      '$created = $false',
      '$stream = $null',
      '$archive = $null',
      'try {',
      '  $stream = [System.IO.File]::Open($partial, [IO.FileMode]::CreateNew)',
      '  $created = $true',
      '  $archive = [IO.Compression.ZipArchive]::new($stream, [IO.Compression.ZipArchiveMode]::Create)',
      '  $count = 0',
      '  foreach ($line in $items) {',
      '    $parts = $line.Split([char]9)',
      '    $relative = $parts[0]',
      '    $expected = [long]::Parse($parts[1], [Globalization.CultureInfo]::InvariantCulture)',
      '    $source = Join-Path $ProjectRoot $relative',
      '    $actual = Get-Item -LiteralPath $source -Force',
      '    if ($actual.Length -ne $expected) { throw "File modificato durante la raccolta: $relative" }',
      '    $entry = [IO.Compression.ZipFileExtensions]::CreateEntryFromFile(',
      '      $archive, $source, $relative.Replace([char]92, [char]47), [IO.Compression.CompressionLevel]::Optimal)',
      '    $count++',
      '    if (($count % 100 -eq 0) -or ($count -eq $items.Count)) {',
      '      Write-Host ("Archiviati {0}/{1} file" -f $count, $items.Count)',
      '    }',
      '  }',
      '  $archive.Dispose(); $archive = $null',
      '  $stream.Dispose(); $stream = $null',
      '  $check = [IO.Compression.ZipFile]::OpenRead($partial)',
      '  try {',
      '    if ($check.Entries.Count -ne $items.Count) { throw "ZIP incompleto" }',
      '    foreach ($line in $items) {',
      '      $parts = $line.Split([char]9)',
      '      $entry = $check.GetEntry($parts[0].Replace([char]92, [char]47))',
      '      if (($null -eq $entry) -or ($entry.Length -ne [long]$parts[1])) {',
      '        throw "Verifica ZIP fallita"',
      '      }',
      '    }',
      '  } finally { $check.Dispose() }',
      '  [IO.File]::Move($partial, $ZipPath)',
      '} catch {',
      '  if ($null -ne $archive) { $archive.Dispose() }',
      '  if ($null -ne $stream) { $stream.Dispose() }',
      '  if ($created -and [IO.File]::Exists($partial)) { [IO.File]::Delete($partial) }',
      '  [Console]::Error.WriteLine($_.Exception.Message)',
      '  exit 1',
      '}',
      'exit 0'
    ), programma, useBytes = TRUE)
    stato <- system2(powershell, c(
      "-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass", "-File",
      shQuote(programma), "-ProjectRoot", shQuote(radice),
      "-Manifest", shQuote(elenco), "-ZipPath", shQuote(archivio)))
  } else {
    precedente <- setwd(radice)
    on.exit(setwd(precedente), add = TRUE)
    stato <- utils::zip(archivio, files = relativi, flags = "-q")
  }
  if (!isTRUE(stato == 0L) || !file.exists(archivio))
    stop("Creazione dello ZIP non riuscita. Consultare il messaggio precedente.")
  contenuto <- utils::unzip(archivio, list = TRUE)
  indici <- match(relativi, contenuto$Name)
  if (nrow(contenuto) != length(relativi) || anyNA(indici) ||
      any(contenuto$Length[indici] != info$size))
    stop("Verifica dello ZIP non riuscita: non allegare questo archivio.")
  cat("\nZIP CREATO E VERIFICATO (",
      round(file.info(archivio)$size / 1024^2, 1), " MB):\n",
      archivio, "\n", sep = "")
  if (windows && mostra) {
    try(utils::writeClipboard(archivio), silent = TRUE)
    try(system2("explorer.exe", paste0("/select,", shQuote(
      normalizePath(archivio, winslash = "\\", mustWork = TRUE))),
      wait = FALSE), silent = TRUE)
    cat("ZIP selezionato in Esplora file; percorso copiato negli appunti.\n")
    cat("Allega lo ZIP a questa conversazione.\n")
  }
  invisible(archivio)
}
