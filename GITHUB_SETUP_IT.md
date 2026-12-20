# Pubblicazione di ReSCIA 0.7.3

Il progetto comprende otto vignette R Markdown (quattro italiane e quattro inglesi) e le versioni HTML in
`inst/doc/`. Le guide complete sono `docs/Guida_ReSCIA.html` e
`docs/ReSCIA_User_Guide_EN.html`.

## Dalla cartella indicata dall'autore

Mettere ReSCIA_GitHub_0.7.3.zip nella directory:

```text
D:\linea MEB\GRAPH_QUESTIONNAIRE\RSCIA\GitHub\ReSCIA
```

Il file di avvio separato PUBBLICA_RESCIA_GITHUB_0.7.3.ps1 trova o estrae il
progetto e richiama tools/PUBLISH_GITHUB.ps1. Se la cartella contiene una
versione precedente gia' estratta, aggiornare i sorgenti prima di pubblicare.

## Da una copia gia' estratta

In PowerShell, dalla radice che contiene DESCRIPTION:

```powershell
.\tools\PUBLISH_GITHUB.ps1
```

Il programma installa Git e GitHub CLI tramite winget se mancanti, richiede
l'accesso GitHub nel browser e verifica l'account pimassol. Se servono
autorizzazioni per il workflow GitHub Actions, GitHub CLI le richiede nel
proprio flusso di accesso. Password e token non vanno scritti nel codice.

La sequenza e': crea il repository privato pimassol/ReSCIA, effettua il
commit e il push su main, verifica che il commit remoto coincida con quello
locale e rende il repository pubblico. Un push fallito non avvia il cambio
di visibilita'. Repository e remoti gia' esistenti vengono controllati;
non viene eseguito alcun push forzato.

I percorsi selezionati comprendono sorgenti, test, esempi, vignette e
documentazione. La cartella operativa RSCIA_evolution resta separata.

## Installazione e lettura delle vignette

```r
source("tools/INSTALL_RESCIA.R")
vignette(package="ReSCIA")
browseVignettes("ReSCIA")
```

Per ricostruire gli HTML servono knitr, rmarkdown e Pandoc:

```r
install.packages(c("knitr","rmarkdown"))
source("tools/BUILD_VIGNETTES.R")
```
