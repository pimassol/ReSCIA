# ReSCIA

**Un'evoluzione di SCIA in R per il controllo e l'imputazione dei dati statistici.**

Autore e manutentore: **Pierpaolo Massoli**.

ReSCIA prosegue RSCIA 0.7.0 con interfaccia R e motore C++17. Il nome richiama
*R evolved* e SCIA, *Sistema per il Controllo e l'Imputazione Automatici*.

## Vignette esplicative

| Guida | Argomento |
| --- | --- |
| 01 - Da CONCORD-SCIA a ReSCIA | Metodo, continuita', novita' e riferimento al manuale 2004 |
| 02 - Primi passi e file SCIA | Questionario con filtro, correzione completa e import/export |
| 03 - Fissita', costi e imputazione | Priorita', costo esatto, greedy, donatori e pesi marginali |
| 04 - Partizioni e certificati | Derivazione simbolica, supporti, limiti e ottimalita' |

Tutti e quattro gli argomenti sono disponibili **in italiano e in inglese**,
per un totale di otto vignette. I file `a01`-`a04` sono italiani;
`b01`-`b04` sono inglesi. La guida inglese completa e'
[ReSCIA User Guide](docs/ReSCIA_User_Guide_EN.html).

I sorgenti sono in `vignettes/`. Le versioni HTML leggibili sono in `inst/doc/`.
Dal pacchetto installato:

```r
vignette(package="ReSCIA")
browseVignettes("ReSCIA")
```

## Installazione

Servono R >= 4.1 e un compilatore C++17. Su Windows si usa la versione di
Rtools corrispondente alla versione di R installata.

```r
install.packages("remotes")
remotes::install_github("pimassol/ReSCIA")
library(ReSCIA)
```

Per installare la copia scaricata, aprire una nuova sessione R nella directory
che contiene `DESCRIPTION` ed eseguire:

```r
source("tools/INSTALL_RESCIA.R")
source("tools/VERIFICA_RESCIA.R")
```

La verifica esegue gli otto gruppi di regressione distribuiti con il pacchetto.

## Primo esempio

```r
library(ReSCIA)
esempio <- scia_example()
risultato <- scia_run_classic(
  esempio$model, esempio$data,
  algorithm = "exact_cover", workers = 1L,
  degenerate = "domain", verbose = FALSE
)
scia_report(risultato)$summary
risultato$data
```

`scia_run_classic()` tenta inizialmente la derivazione globale; il
partizionamento e' la procedura alternativa quando tale derivazione rimane
incompleta. `start="partition"` seleziona l'avvio diretto in partizioni.
La correzione inizia dopo il completamento delle derivazioni locali pertinenti
e dei supporti simbolici fra partizioni.

## Struttura

| Percorso | Contenuto |
| --- | --- |
| `R/`, `src/` | Interfaccia R e motore C++17 |
| `man/` | Documentazione delle funzioni |
| `tests/` | Otto gruppi di regressione |
| `inst/examples/` | Esempi sintetici e importazione SCIA |
| `inst/validation/` | Fixture sintetiche INSMIN/RANDU e provenienza |
| `docs/` | Metodo, compatibilita' e validazioni |
| `tools/` | Installazione, verifiche e pubblicazione |
| `.github/workflows/` | Controlli automatici del pacchetto |

Il caso FL525 e' documentato con risultati aggregati in `docs/VALIDATION.md`.
La cartella operativa originale conserva input, correzioni e checkpoint.

## FL525: confronto su input congelato, 30 dicembre 2026

Il run Windows del 30 dicembre 2026 usa **ReSCIA 0.7.3**, le stesse sei
partizioni ordinate di CONCORD/SCIA, 75 campi modellati e 657 edit espliciti.
L'input congelato contiene 30.000 record: 19.500 inizialmente coerenti e
10.500 incoerenti. Il riferimento sintetico originale e' interamente coerente,
viene conservato per la verifica e non entra nella correzione o nei donatori.

Entrambi i metodi correggono tutti i 10.500 record incoerenti, senza irrisolti,
regressioni o modifiche ai record gia' coerenti. ReSCIA modifica 41.409 celle
di risposta e CONCORD/SCIA 41.891, contando tutte le 71 risposte; le modifiche
alle ausiliarie sono riportate separatamente. Tutte le sei derivazioni FH
richieste sono complete. P02 usa gli stessi cinque contesti fissi ammessi dai
metadati del run SCIA nativo. La localizzazione esatta usa sei worker; l'unica
imputazione ordinata per blocco conserva il serbatoio locale senza dividerlo.

L'[esperimento completo e riproducibile](https://github.com/pimassol/ReSCIA/tree/main/experiments/FL525_20261230) comprende entrambi i dataset,
l'input nativo, i sorgenti del pacchetto, i programmi, gli output Windows,
la baseline SCIA e una verifica indipendente Python. I certificati sono locali,
condizionati ai valori gia' fissati, e non certificano l'ottimo globale dei
blocchi dipendenti. I precedenti run RSCIA 0.7.0 restano documentati in
`docs/VALIDATION.md` come esperimenti storici su input diverso.

## Completezza e minimo cambiamento

`closure_scope="full"` deriva la chiusura dell'intero blocco.
`closure_scope="mutable"` completa la derivazione sui campi modificabili,
mantenendo simbolicamente tutti i valori dei parametri fissi.

Con partizioni dipendenti, i certificati locali sono condizionati alle scelte
precedenti. L'ottimalita' globale richiede una verifica separata. Coerenza
finale, completezza locale e ottimalita' globale hanno diagnostiche distinte.

I nomi pubblici delle funzioni `scia_*` restano disponibili nel pacchetto
`ReSCIA`. Per il nuovo nome usare nuove cache e nuovi checkpoint; conservare
i risultati RSCIA originali con il relativo ambiente di esecuzione.

Licenza GPL versione 3 o successiva. Citazione: `citation("ReSCIA")`.
