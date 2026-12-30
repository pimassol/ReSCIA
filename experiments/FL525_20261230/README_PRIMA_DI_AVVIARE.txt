NUOVO ESPERIMENTO ReSCIA - CONCORD/SCIA, 30 dicembre 2026

1. Estrarre la cartella ReSCIA_RESTART_20261230 dello ZIP in:
   D:/linea MEB/GRAPH_QUESTIONNAIRE/RSCIA/

   Il file di lancio deve quindi trovarsi in:
   D:/linea MEB/GRAPH_QUESTIONNAIRE/RSCIA/ReSCIA_RESTART_20261230/AVVIA_RESCIA_CONFRONTO.R

2. Nella console R eseguire:

   source(file.choose())

   Selezionare AVVIA_RESCIA_CONFRONTO.R nella cartella estratta.
   Il programma trova da solo la propria cartella: non occorre setwd().

3. Lasciare aperta la console fino a CONFRONTO COMPLETATO.
   Lo ZIP finale viene creato e verificato automaticamente accanto al progetto,
   e selezionato in Esplora file. Allegare quello ZIP alla chat.

CHE COSA ESEGUE

- Usa il nuovo riferimento originale e il nuovo file con violazioni, identici
  a quelli degli esperimenti SSPICE-editrules e SSPICE-CONCORD/SCIA conclusi.
- Verifica per contenuto gli input: 30000 record, 19500 coerenti,
  10500 incoerenti, tutte le 71 risposte; riferimento originale tutto valido.
- Il riferimento serve solo al controllo. Non entra nel serbatoio dei donatori.
- Installa i sorgenti ReSCIA 0.7.3 allegati in una libreria del nuovo progetto.
  Non occorre avere ReSCIA gia' installato globalmente.
- Per compilare su Windows serve Rtools compatibile con la propria versione R.
  foreach e doParallel vengono installati se mancanti.
- Mantiene le sei partizioni originali, le stesse fissita', lo stesso ordine
  e gli stessi contesti. ReSCIA usa localizzazione exact_cover a costi unitari.
- Per P02 considera tutti i cinque contesti ammessi dai metadati P01, come
  nel run nativo SCIA concluso. Mantiene i domini completi e i vincoli sui
  contesti; completa la derivazione FH prima della localizzazione.
  La doppia inclusione esatta verifica la chiusura prima di correggere.
- Usa sei worker PSOCK/doParallel per la localizzazione, con avanzamento
  ogni 600 record. La derivazione e' compilata e l'imputazione e' ordinata:
  una sola chiamata per blocco conserva lo stato comune del serbatoio.
- Limite per localizzazione: 120 secondi per record. Ogni localizzazione
  accettata deve essere certificata ottima. Nessun risultato parziale viene
  presentato come confronto completato.
- Riutilizza i risultati CONCORD/SCIA gia' verificati: 10500 risolti,
  0 incoerenti finali, 41891 celle di risposta modificate. Non rilancia SCIA.
- Esporta il CSV completo e il DATI corretto, le modifiche, i certificati,
  i tempi separati per fase, il confronto appaiato e i costi sui successi comuni.
- Controlla l'output con ReSCIA, i cubi R originali e le implicazioni Horn,
  ricalcolando le tre VAUX dalle 71 risposte. Conta tutte le 71 risposte.
- Salva un checkpoint dopo ogni partizione. Non riprende automaticamente
  un run interrotto: un nuovo avvio crea una nuova cartella, conservando tutto.
- Dopo un errore salva log/diagnostica e tenta comunque di creare lo ZIP.

RISULTATI E REPOSITORY

Ogni nuovo run e' in runs/RESTART_data_ora_pid. ULTIMO_RUN.txt indica l'ultimo.
Il log e' RUN.log. STATO_RUN.csv distingue completato, con irrisolti, interrotto.
I certificati di minimo costo sono locali e condizionati ai contesti fissati;
non certificano la somma come ottimo globale sulle 71 risposte.
I costi sulle risposte e sulle tre VAUX sono riportati separatamente.
Il ripristino di D12/DX4 usa la stessa ricostruzione supplementare della
baseline SCIA: il modello tratta presenza/assenza del testo.

L'aggiornamento GitHub si fara' sul repository pimassol/ReSCIA dopo aver
verificato il nuovo run Windows. Questo esperimento NON va nel repository
SSPICE-comparisons, riservato ai due confronti che coinvolgono SSPICE.
Non viene pubblicato nulla durante l'esecuzione di questi programmi.

I tempi della prova funzionale Linux non sono risultati del benchmark Windows.
I tempi native GENIMP comprendono localizzazione e imputazione; confrontare
solo ambiti documentati, consultando i file TEMPI nella baseline e nel nuovo run.
