# Derivazione FH simbolica con separatori fissi

## Il problema locale rimane Fellegi-Holt

In un blocco, M contiene tutte le variabili modificabili (fissita' minore di 9)
e S contiene i parametri fissi. Le variabili ereditate dai blocchi precedenti,
gli strati e le fissita' assolute appartengono a S. Le regole sono rettangoli
proibiti nei domini dichiarati, come nel modello categorico FH.

`closure_scope="full"` esegue le eliminazioni FH su M e S. `"mutable"` satura
le eliminazioni su TUTTE le variabili di M e conserva le condizioni su S.
La seconda modalita' non viene dichiarata completa sull'intero blocco.
E' completa per la copertura sulle variabili modificabili, simultaneamente
per ogni assegnazione dei parametri fissi.

Nessun valore osservato o imputato viene usato per questa derivazione.
Non vengono generati modelli distinti a partire dai record corretti.

## Perche' la copertura e' esattamente la stessa

Fissiamo soltanto nell'argomento matematico un valore arbitrario s di S.
Le regole attive a s diventano un sistema ordinario di edit sulle variabili M.
Ogni eliminazione FH di una variabile in M combina condizioni sui restanti
campi mediante intersezioni. Le condizioni su S vengono intersecate anch'esse.
Se i genitori sono attivi a s, la loro intersezione contiene s: la derivazione
simbolica genera quindi l'implicazione necessaria anche per quel sistema.
Le operazioni di fusione e sussunzione preservano questo argomento per ogni s.

Saturando tutte le variabili M si ottiene dunque la proprieta' FH usuale per
ogni fibra s. Per qualsiasi insieme C di campi modificabili, C copre tutti gli
edit violati se e solo se esiste un completamento modificando soltanto C,
mantenendo S e gli altri campi ai valori osservati. Lo stesso criterio vale
con la chiusura full. I due insiemi di coperture ammissibili coincidono:
qualsiasi costo positivo e qualsiasi limite di fissita' 0--8 hanno quindi
lo stesso ottimo esatto locale.

Il greedy INSMIN conta invece gli edit della matrice specifica ricevuta:
matrici equivalenti possono produrre differenti scelte greedy. Non si attribuisce
alla modalita' mutable l'identita' di quella traiettoria su una matrice full.

La selezione delle classi per l'imputazione sequenziale rimane FH: dopo una
copertura ammissibile, le implicazioni richieste per ogni sottoinsieme residuo
di M sono comprese nella saturazione. Non viene introdotto un completatore
diretto come algoritmo di correzione.

## Supporti a ritroso e compatibilita' dei passi

La sezione i riceve dalla i+1 i rettangoli proibiti sul separatore di collegamento,
li aggiunge ai propri edit e completa la derivazione FH pertinente. Proietta
poi il sistema sui propri parametri in ingresso, conservando soltanto gli
edit che non menzionano variabili modificabili.

Per la proprieta' di copertura appena descritta, modificare tutte le variabili
M e' possibile precisamente quando nessun edit interamente in S e' violato.
Gli edit proiettati descrivono quindi esattamente i valori senza completamento.
Per induzione, il messaggio di ogni sezione rappresenta la fattibilita' di tutto
il suffisso, non soltanto della sezione immediatamente successiva.

Ogni regola originale viene assegnata integralmente una volta. Le occorrenze
delle variabili nelle sezioni sono contigue. Le fissita' 9 e gli strati sono
mantenuti in TUTTI i separatori, anche prima della posizione nominale del campo.
Una scelta che soddisfa il blocco aumentato ha quindi un completamento logico
nei blocchi successivi sotto gli stessi valori immutabili dentro dominio.

Se restano vincoli soltanto sui parametri assolutamente fissi, un controllo
esatto di consistenza dei METADATI verifica che ammettano almeno uno stato.
Un sistema provatamente impossibile arresta il run; un esito sconosciuto impedisce
la correzione. Questo audit non legge o corregge record osservati.

La proprieta' non include un costo futuro minimo: gli ottimi locali non vengono
certificati come ottimo globale. Non impone la disponibilita' di donatori o di
supporto marginale scelto dall'utente.

## Criterio di partizionamento e prova delle proposte

Le proposte usano tutte le incompatibilita'. Il punteggio valuta l'intero blocco,
i separatori, le firme logiche dei codici nei domini e il carico degli edit.
Il punteggio e' un'euristica, non un limite certificato del tempo di derivazione.
`initial_plan="hierarchy"` aggiunge una proposta iniziale con il pianificatore
gerarchico; `target_size` ne limita i campi propri, non il totale ereditato.
Il piano e' accettato soltanto dopo tutte le verifiche di derivazione e supporto.

La 0.7.0 distribuisce i piloti fra diversi ordini e diverse scale del numero
di sezioni. Le prove estese procedono a turni (`extension_quantum`), privilegiando
le dimensioni del blocco realmente fallito invece del solo numero totale di
sezioni. Mantiene posti liberi per nuove proposte dopo il feedback delle prove.
Non assegna subito 600 secondi a ognuno dei primi piani con 4--5 sezioni.

`allow_reorder=FALSE` conserva l'ordine del questionario; TRUE ammette anche
min-fill, variabili centrali prima e ordine inverso. L'ordine effettivo e' esportato.
Non esiste un numero di variabili o di sezioni che garantisca in generale una
chiusura trattabile. Anche la modalita' simbolica puo' superare i budget.

## Implementazione della derivazione

Il C++ ottimizzato tiene un'agenda dei generatori la cui informazione e' cambiata,
riduce gli edit dopo i generatori produttivi e pota una combinazione quando
ogni suo proseguimento sarebbe gia' sussunto. I campi fissi vengono eliminati
soltanto in scope full. Il riferimento indipendente enumera gli stessi passi
FH senza la nuova agenda e permette confronti esaustivi sui casi piccoli.

I checkpoint conservano gli edit attivi e i generatori ancora da completare.
La ripresa dei soli snapshot prodotti dal derivatore ricostruisce gli indici
senza ripetere tutti i confronti quadratici di sussunzione fra gli input.
Gli edit nuovi continuano a essere controllati normalmente. Nessuna chiusura
parziale viene etichettata completa per consentire l'avvio della correzione.

Il tempo locale configurato vale nella chiamata corrente; il tempo storico
resta registrato. Il conteggio degli edit creati resta cumulativo. Le firme
separano scope full e mutable, domini, fissita', strati, match e supporti ricevuti.
Le vecchie cache rimangono disponibili nella directory compatibile 0.6.0.

## Verifiche indipendenti

I test simbolici enumerano tutti i valori di piccoli sistemi binari e ternari,
tutti gli stati dei parametri e tutti i sottoinsiemi dei campi modificabili.
Confrontano coperture, esistenza di completamenti e costi minimi pesati con
la chiusura full e con un riferimento indipendente. Verificano anche il rifiuto
del certificato quando una variabile fissa diventa modificabile, la ripresa
dell'agenda, le contraddizioni sui soli parametri e il ramo parallelo reale.

Questi test accompagnano l'argomento di correttezza; non sostituiscono il
confronto dell'intera catena storica Fortran, che non viene dichiarato eseguito.
