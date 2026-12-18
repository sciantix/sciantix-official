# UN — Considerazioni per lo sviluppo del modello di fission gas behaviour

Documento di lavoro per raccogliere progressivamente informazioni sperimentali, risultati della letteratura, ragionamenti fisici, ipotesi e prove numeriche utili a migliorare il modello UN sviluppato in SCIANTIX e alla preparazione di una pubblicazione scientifica.

## Coalescenza delle bolle e dipendenza dalla temperatura

Ronchi ed Elton [1], nella sezione 3 (pp. 231–232), discutono le differenze tra la microstruttura delle bolle di gas di fissione in UO₂ e UC. Nei carburi, come nei combustibili metallici, le dimensioni delle bolle aumentano con la temperatura locale e la loro densità numerica può diminuire di ordini di grandezza per un incremento di temperatura di poche centinaia di gradi. Negli ossidi, invece, gli autori riportano variazioni molto più contenute delle dimensioni e della concentrazione delle bolle all'aumentare della temperatura di irraggiamento, nelle condizioni discusse nel lavoro.

Ronchi ed Elton [1] interpretano il comportamento nei carburi attraverso la precipitazione del gas nelle bolle (trapping), la re-solution atomica e un processo efficace di coalescenza dipendente dalla temperatura. La fonte richiamata dagli autori per il comportamento delle bolle nei carburi è Ronchi, van de Laar e Blank [2] (ref. [6] del paper del 1986). Il lavoro [1] non dimostra direttamente la coalescenza in UC: l'interpretazione si basa sulla contemporanea crescita delle dimensioni delle bolle e diminuzione della loro densità numerica osservate negli studi precedenti:

$$
T\uparrow\quad\Rightarrow\quad
\begin{cases}
R_b\uparrow\\
N_b\downarrow
\end{cases}
$$

Questo andamento è compatibile con la coalescenza, ma non permette da solo di identificare univocamente il meccanismo responsabile. Possibili interpretazioni fisiche sono:

- **Coalescenza per crescita (impingement):** i centri delle bolle rimangono fissi. All'aumentare della temperatura, la maggiore mobilità del gas e delle vacanze può favorire la crescita delle bolle fino al contatto reciproco. È il meccanismo considerato dalla legge di coalescenza del modello L3, basata su Barani et al. [3].
- **Coalescenza per migrazione:** i centri delle bolle sono mobili. La migrazione delle bolle attraverso meccanismi diffusivi può essere favorita dall'aumento della temperatura, aumentando la probabilità di incontro e fusione.
- **Coalescenza assistita dalle dislocazioni:** l'evoluzione della rete di dislocazioni potrebbe favorire l'avvicinamento delle bolle oppure la loro migrazione preferenziale lungo le linee di dislocazione.

Ronchi ed Elton [1] non specificano quale di questi meccanismi sia responsabile in UC e non attribuiscono esplicitamente la coalescenza all'evoluzione delle dislocazioni. Si tratta quindi di possibili interpretazioni, non di meccanismi dimostrati dal paper.

Nel nostro modello UN L3, derivato da Rizk et al. [4], a densità di dislocazioni costante la legge di coalescenza delle dislocation bubbles è:

$$
\frac{dN_d}{dt}=-4\lambda N_d^2\frac{dV_d}{dt}
$$

con

$$
\lambda=\frac{2-\xi}{2(1-\xi)^3},\qquad \xi=N_dV_d.
$$

La temperatura non compare esplicitamente, ma influenza indirettamente la coalescenza attraverso la cinetica di crescita delle bolle. In un regime in cui la crescita è limitata dalla mobilità delle vacanze, a parità delle altre condizioni, si può avere:

$$
T\uparrow\Rightarrow D_v\uparrow\Rightarrow
\frac{dV_d}{dt}\uparrow\Rightarrow
\left|\frac{dN_d}{dt}\right|\uparrow.
$$

Anche la legge di coalescenza attuale è dunque indirettamente dipendente dalla temperatura, pur mantenendo costante la densità di dislocazioni. La domanda è se la coalescenza per semplice crescita geometrica sia sufficiente a spiegare i dati sperimentali in UC e UN o se siano necessari altri meccanismi, quali la migrazione delle bolle, l'Ostwald ripening (coarsening per trasferimento diffusivo di materia, distinto dalla fusione di bolle) o l'evoluzione della rete di dislocazioni.

### Commento personale — 28/11/2026

allora il documento suggerisce una coalescenza dipendente dalla temperatura che fa calare N di piu di un ordine di grandezza, e prima possibilita è il fatto che Diffusivita delle vacanze e dei gas è piu alta ad alta T e quindi crescono di piu le bolle ad alta T e questo favorisce la coalescenza, in questo momento il modello di UN chiamato L3 per beccare quella decrescita delle bolle deve usare un fattore davanti alla formua coalescenza x5, che è un po troppo modificare quella legge di barani [3] cosi. il punto è che nella sensitivity OAT della tesi abbiamo visto come ad alta T aumentare Dv,d con alfa_v non cambiava lo swelling perche bolle su dislocazioni avevano gia P=Peq mentre a bassa T lo cambia. ecco il punto è quindi la differenza che conta tra Dv a bassa e ad alta T, teniamo presente che abbiamo usato in L3 le Dv di Rizk [4], ma Matthews [5] ha aggiornato le D nella matrice diminuendole, quindi è interessante notare che Kosmidou [6] dice che le dislocazioni formano una rete connessa, e questo potrebbe giustificare aumento di Dv verso le dislocazioni sia per la storia scritta nella tesi del campo elastico, ma anche perche le dislocazioni connesse al bordo grano potrebbero trasportare vacanze da li, poi ad esempio la resolution toglie gas alla bolla 1 e diventa in eccesso di vacanze, che vengono immesse nella matrice e diffondono verso bolla 2 piu avanti, quindi in generale le vacanze dal bordo grano viaggiano sulla dislocazione , incontrano bolla 1 ma poi lei potrebbe metterle nella matrice e da li viaggiare e andare alle successive bolle. quindi la morale è che Matthews [5] abbassa la  Dv e questo sarebbe da vedere se calibrando di nuovo i 5 parametri come avevamo fatto per L3 , se magari aumenta questa differenza tra bassa e alta T della Dv e quindi si recupera un po piu di coalescenza ad alta T.

Rimandi utili per riprendere il ragionamento: Fig. 3.4 e sezione 4.1 della tesi per la sensitivity ad $\alpha_v$; sezione 4.3 della tesi per i limiti della coalescenza statistica tridimensionale; Fig. 4.2 di Matthews et al. [5] per le nuove diffusività a diverse stechiometrie, e Fig. 4.3 per il confronto delle predizioni di swelling; Fig. 3(g) di Kosmidou et al. [6] per la rete di dislocazioni osservata al termine dell'irraggiamento ionico (4.7 dpa), Fig. 9 per l'evoluzione della microstruttura con dose e temperatura. La connessione effettiva delle dislocazioni al bordo di grano e il trasporto di vacanze tra bolle ipotizzato nel commento restano da verificare; le immagini di [6] non dimostrano direttamente tale meccanismo. Anche l'effetto delle nuove diffusività sulla differenza tra bassa e alta temperatura e sulla coalescenza rimane da verificare numericamente.

## Distribuzione dimensionale delle bolle e limite della single-size approximation

Ronchi et al. [7], nella Fig. 10 (p. 202), mostrano gli istogrammi sperimentali delle dimensioni delle bolle in un carbonitruro ricco di azoto, $MC_{0.22}N_{0.78}$ (campione BP 2/2), a 1000, 1100, 1200 e 1400 °C. A 1000 °C quasi tutte le bolle osservate appartengono alla prima classe dimensionale. All'aumentare della temperatura la distribuzione si allarga e, a 1400 °C (1673 K), le bolle sono distribuite tra diverse classi dimensionali, senza una sola classe nettamente dominante. La larghezza delle classi indicata sull'asse delle ascisse è di 500 Å (50 nm) in termini di dimensione delle bolle. Gli autori individuano la transizione di crescita tra 1150 e 1200 °C per questo carbonitruro.

È interessante anche la Fig. 1 (p. 196) di Ronchi et al. [7], in cui sono riportate le distribuzioni dimensionali per il nitruro misto AP3 e per il carbonitruro CNP. Gli autori osservano che, sopra la temperatura critica, la dimensione media aumenta e la distribuzione diventa più asimmetrica verso le grandi dimensioni. La Fig. 5 (p. 200) mostra inoltre le micrografie delle bolle nel nitruro AP3.4 a diverse posizioni radiali.

**Considerazione personale:** nei precedenti modelli per UO₂ si è spesso utilizzata una single-size approximation, che risultava adeguata per gli obiettivi e i regimi considerati. Nel nostro caso UN, invece, la distribuzione dimensionale delle bolle grandi potrebbe essere sufficientemente ampia da rendere necessaria una descrizione multi-size a gruppi per le bolle su dislocazione. La Fig. 10 di Ronchi et al. [7] a 1673 K costituisce un'indicazione sperimentale importante in questa direzione. Occorre però ricordare che si tratta di un carbonitruro ricco di azoto e non di UN puro e che l'istogramma non identifica direttamente l'appartenenza di ogni bolla a una dislocazione. La Fig. 1 sul nitruro misto permette di approfondire la questione con un materiale più vicino ai casi della tesi.

Per bolle sferiche suddivise in classi dimensionali, lo swelling della popolazione è:

$$
S_d=\frac{4\pi}{3}\sum_i N_{d,i}R_{d,i}^3
=\frac{4\pi}{3}N_d\langle R_d^3\rangle,
\qquad N_d=\sum_i N_{d,i}.
$$

In generale, $\langle R_d^3\rangle\neq\langle R_d\rangle^3$. Questo potrebbe contribuire alla difficoltà del modello L3 di riprodurre simultaneamente swelling, raggio medio e densità numerica sperimentali. Una formulazione multi-size per la sola popolazione su dislocazioni è quindi una possibile estensione da investigare, mantenendo inizialmente invariato il resto del modello.

## Dipendenza dal fission rate e nucleazione continua delle bolle su dislocazioni

Un'altra considerazione riguarda la debole dipendenza dal fission rate del modello L3 nei due casi sperimentali AP3.2 e AP3.8 della tesi (entrambi a 1.1% FIMA, ma con fission rate diversi). Il modello non riesce a riprodurre la differenza di swelling sperimentale tra i due casi. A parità di burnup finale, una differenza fondamentale è il tempo necessario per raggiungerlo: il caso a fission rate minore viene irraggiato più a lungo.

**Considerazione personale:** forse il problema è nella one-off nucleation delle bolle su dislocazioni. In L3 la densità numerica iniziale è assegnata all'inizio dell'irraggiamento, secondo $N_d(0)=K_d\rho_d$, senza ulteriore nucleazione nel corso dell'irraggiamento. In questo modo perdiamo la dipendenza temporale associata al processo di formazione progressiva delle bolle su dislocazione. Se invece introducessimo una nucleazione continua, potremmo possibilmente recuperare una maggiore dipendenza dal tempo di irraggiamento e quindi dal fission rate a parità di burnup.

Questa è un'ipotesi da verificare: il modello contiene già dipendenze esplicite dal fission rate, e la nucleazione continua non garantisce di per sé una maggiore separazione dei due casi. L'effetto dipenderà dalla legge cinetica scelta e dalla competizione con crescita, coalescenza e re-solution. Anche le incertezze sperimentali devono essere tenute presenti. I dati dei due casi provengono da Ronchi et al. [7] (Tab. 1 e Fig. 4), ripresi da Rizk et al. [4].

## Ostwald ripening e interazione tra bolle di dimensioni diverse sulle dislocazioni

L'introduzione di una distribuzione multi-size per le bolle su dislocazione richiede di considerare anche i meccanismi di interazione tra bolle di dimensioni diverse. Un possibile fenomeno è l'Ostwald ripening, cioè il coarsening di una popolazione attraverso il trasferimento diffusivo di materia dalle bolle più piccole a quelle più grandi, senza che sia necessario il contatto diretto tra le bolle.

Consideriamo due bolle sferiche in equilibrio meccanico, alla stessa temperatura e in assenza di sforzo idrostatico esterno:

$$
p_1=\frac{2\gamma}{R_1},\qquad p_2=\frac{2\gamma}{R_2}.
$$

Se $R_1<R_2$, si ha $p_1>p_2$. La bolla piccola ha una pressione di equilibrio maggiore e quindi, a parità di temperatura e fase del gas, un maggiore potenziale chimico dello Xe. Questo può favorire l'emissione termica dello Xe dalla bolla piccola, la sua diffusione nella matrice e il successivo assorbimento da parte della bolla grande. Si può così avere un trasferimento netto di gas dalle bolle piccole a quelle grandi: le prime si restringono (se possono anche emettere vacanze), fino eventualmente a scomparire, mentre le seconde crescono.

Questo meccanismo è distinto dalla radiation-induced re-solution, nella quale l'emissione di atomi di gas è indotta dall'irraggiamento, ed è distinto anche dalla coalescenza per contatto o migrazione delle bolle. Il solo gradiente di potenziale chimico non garantisce che l'Ostwald ripening sia apprezzabile nelle condizioni di irraggiamento dell'UN: occorre verificare la cinetica di emissione e trasporto del gas e lo scambio di vacanze.

**Considerazione personale:** introducendo un multi-size sulle dislocazioni bisogna decidere come avviene effettivamente la coalescenza tra bolle di dimensioni diverse. Con una nucleazione continua, i dimeri appena formati potrebbero spostarsi attraverso la pipe diffusion lungo la dislocazione. A un certo punto, anziché crescere formando nuove bolle piccole, potrebbero essere assorbiti dalle bolle grandi già esistenti. L'Ostwald ripening è un possibile fenomeno che potrebbe contribuire a spiegare perché le bolle più piccole non sopravvivano e quelle grandi continuino a crescere, anche in presenza di nucleazione continua.

Occorre distinguere due possibili meccanismi: la migrazione di un dimero o di un piccolo cluster lungo la dislocazione e la sua cattura da parte di una bolla grande; e l'Ostwald ripening propriamente detto, in cui il gas viene emesso dalle bolle piccole e trasferito per diffusione alle grandi, eventualmente anche attraverso la dislocazione. Entrambi potrebbero ridurre la sopravvivenza dei nuovi nuclei e modificare l'evoluzione di $N_d$ e della distribuzione dimensionale. Sono ipotesi da investigare per il modello UN, non meccanismi già dimostrati sperimentalmente per questo combustibile. La loro introduzione in un modello multi-size richiederà di distinguere i trasferimenti di gas tra classi dimensionali dagli eventi di fusione e di evitare il doppio conteggio dei meccanismi già descritti da trapping, re-solution e coalescenza.

## Nucleazione continua sulle dislocazioni ed evoluzione delle distribuzioni dimensionali con temperatura e burnup

Ray e Blank [8] hanno studiato mediante TEM la microstruttura dei combustibili a carburo misto irradiati, con burnup compresi tra circa 1.8 e 11% FIMA e temperature di osservazione comprese tra 940 e 1550 K. Il lavoro è particolarmente interessante alla luce delle nostre recenti simulazioni multi-size, poiché mette in relazione la distribuzione dimensionale delle bolle con l'evoluzione della rete di dislocazioni.

Gli autori osservano i seguenti comportamenti per la popolazione di bolle piccole P1 in un ambiente dominato dalle dislocazioni (sez. 4.2.3, pp. 169–170):

**A burnup costante, aumentando la temperatura:**

- Aumenta la dimensione caratteristica delle bolle e la distribuzione si sposta verso diametri maggiori.
- La distribuzione dimensionale si allarga.

La Fig. 12 di Ray e Blank [8] (p. 170) mostra questo comportamento a 8.9% FIMA, confrontando gli istogrammi ottenuti a 1025 e 1125 K. Il trend viene osservato nell'intervallo 940–1300 K. Gli autori non osservano lo stesso andamento sistematico nelle regioni dominate dai precipitati aghiformi (*needle environment*).

**A temperatura costante, aumentando il burnup:**

- Aumenta la densità delle dislocazioni, fornendo nuovi siti di nucleazione (Fig. 5, p. 164).
- Secondo l'interpretazione degli autori, si formano nuove bolle piccole sulle nuove dislocazioni, mentre le bolle preesistenti continuano a crescere.
- La distribuzione si allarga, ma il suo picco si sposta verso diametri inferiori.

La Fig. 13 di Ray e Blank [8] (p. 170) riporta il diametro corrispondente al picco dell'istogramma in funzione del burnup a 1025 K. La Fig. 14 (a–c), nella stessa pagina, mostra direttamente gli istogrammi a 3.1, 6.8 e 11% FIMA. La Fig. 4 (p. 164) mostra inoltre una dislocazione che cresce per *spiral climb*, mentre le Figg. 3 e 8 (pp. 162 e 167) mostrano la rete di dislocazioni e le piccole bolle associate nella stessa regione del campione GOCAR MC7 a 1025 K.

Ray e Blank [8], nella sez. 5.2 (pp. 171–173), propongono proprio la nucleazione progressiva di nuove generazioni di bolle sulle dislocazioni come meccanismo che mantiene una distribuzione dimensionale. Ipotizzano che le dislocazioni appena formate, non ancora saturate dai prodotti di fissione solidi, offrano siti preferenziali di nucleazione; precisano che tale preferenza non è direttamente dimostrata. Inoltre, propongono che le bolle nucleate successivamente crescano più lentamente perché la maggiore densità dei difetti e delle bolle riduce il volume di matrice da cui ciascuna bolla può catturare gas (*capture volume*). La Fig. 11 (p. 169) è utile a questo riguardo: nel campione GOCAR MC7 a 1025 K il diametro medio delle bolle aumenta con la dimensione locale delle celle della rete dislocazionale, ovvero al diminuire della densità di dislocazioni.

**Considerazione per il nostro modello UN:** è una fisica che attualmente manca in L3, dove la nucleazione delle dislocation bubbles è one-off e la densità delle dislocazioni è costante. Una formulazione multi-size con nucleazione continua, associata all'evoluzione della rete dislocazionale e alla competizione per il gas disponibile, permetterebbe di rappresentare la coesistenza di generazioni successive di bolle. Il lavoro [8] fornisce un supporto sperimentale e interpretativo per investigare questa possibilità, ma riguarda carburi misti e principalmente la popolazione P1 (piccole bolle intragranulari, anche su dislocazioni), non direttamente la popolazione P2 che confrontiamo con L3 in UN.

Un ulteriore collegamento con il paragrafo precedente sull'Ostwald ripening e sulla cattura di piccoli cluster è nella sez. 5.3 (p. 173) di Ray e Blank [8]. Gli autori si chiedono esplicitamente se P1 venga continuamente nucleata e successivamente assorbita dalle bolle P2, anche attraverso la migrazione lungo le dislocazioni, oppure se le due popolazioni evolvano indipendentemente. Le loro osservazioni TEM suggeriscono però interazioni limitate tra P1 e P2 una volta che entrambe sono stabilite. Le bolle P2 sembrano crescere secondo una cinetica differente, favorita dalla loro posizione, ad esempio in corrispondenza di precipitati solidi o nodi della rete di dislocazioni. Le Figg. 6(a–b) (p. 165) mostrano esempi di bolle associate a precipitati. L'assorbimento dei piccoli nuclei da parte delle bolle grandi rimane quindi un'ipotesi da verificare per UN, non un risultato dimostrato da questo lavoro.

## Ripartizione del trapping tra dislocazioni nude e bolle su dislocazione nel modello multi-size

Dalle simulazioni del single-size L3 per il caso AP3.4 (1.3% FIMA), a 1800 K si ricava una configurazione caratterizzata da bolle relativamente grandi e sparse lungo una rete molto più fitta di dislocazioni. Le grandezze caratteristiche riportate nella diagnostica sono:

- Distanza caratteristica tra dislocazioni, stimata come $\rho_d^{-1/2}$: 169 nm.
- Raggio delle bolle: circa 141 nm (diametro circa 281 nm).
- Frazione nominale di linea occupata dalle bolle, $2R_dN_d/\rho_d$: 7.16%.
- Distanza media equivalente tra i centri delle bolle lungo le dislocazioni:

$$
L_b=\frac{\rho_d}{N_d}=\frac{2R_d}{0.0716}\simeq3927\ \mathrm{nm}.
$$

Il diametro delle bolle è quindi maggiore della distanza caratteristica tra dislocazioni, mentre la distanza media tra bolle lungo la linea è molto maggiore del loro diametro. Questa configurazione suggerisce che una bolla grande possa intersecare più dislocazioni. Si tratta però di una rappresentazione geometrica qualitativa basata sulle grandezze medie simulate, non di una ricostruzione spaziale della microstruttura: $L_b$ è una lunghezza di linea disponibile per bolla e non determina da sola le effettive distanze tra vicini nella rete.

Nel modello L3 il fattore $\alpha_g=17$ amplifica la diffusività efficace dello Xe nel termine di cattura sulla linea di dislocazione nuda, mentre la cattura diretta sulle bolle utilizza la diffusività della matrice. È stata effettuata una prova modificando solamente `gd_bubble_scale` da 1 a 17, mantenendo gli altri parametri calibrati di L3 per AP3.4. In questa variante entrambi i contributi di trapping utilizzano $D_{g,d}=\alpha_gD_g$:

$$
g_d=\underbrace{4\pi\alpha_gD_g(R_d+r_{\mathrm{lat}})N_d}_{g_{d,\mathrm{bolle}}}
+\underbrace{\frac{2\pi\alpha_gD_g(\rho_d-2R_dN_d)}{\ln(\Gamma_d/(Z_dr_d))-3/5}}_{g_{d,\mathrm{linea}}}.
$$

La frazione del trapping verso la popolazione su dislocazione attribuibile alla cattura diretta sulle bolle è:

$$
f_{\mathrm{bolle}}=\frac{g_{d,\mathrm{bolle}}}{g_{d,\mathrm{bolle}}+g_{d,\mathrm{linea}}},
\qquad f_{\mathrm{linea}}=1-f_{\mathrm{bolle}}.
$$

Queste frazioni non sono né la frazione di linea geometricamente occupata dalle bolle né la frazione del gas totale prodotto che viene catturata direttamente dalle bolle su dislocazione.

Risultati della prova numerica precedente, come riportati negli screenshot (non ricalcolati in questa sede):

| T [K] | L3: bolle [%] | L3: linea [%] | Modificato: bolle [%] | Modificato: linea [%] |
|---:|---:|---:|---:|---:|
| 900 | 0.66 | 99.34 | 10.45 | 89.55 |
| 1300 | 1.01 | 98.99 | 15.27 | 84.73 |
| 1600 | 1.23 | 98.77 | 18.54 | 81.46 |
| 1700 | 1.41 | 98.59 | 20.42 | 79.58 |
| 1800 | 1.53 | 98.47 | 20.07 | 79.93 |

**Considerazione personale:** allora la situazione è questa nel single size L3, poche bolle sparse , grosse che toccano le varie dislocazioni. io alfa g che aumenta D gas l'avevo messo solo verso dislocazioni, ma potrebbe avere senso metterlo anche verso bolle , non per il single size ma per il multisize per ripartire il gas in modo che va di piu verso le bolle grosse e continuano a crescere rispetto alle piccoline. vediamo. comunque le bolle prendono un 20%. anche se penso non funzionera sto approccio, 20% troppo poco.

Nel multi-size, estendendo il termine di cattura diretta a ogni classe $i$, si avrebbe ad esempio $g_{d,\mathrm{bolle},i}=4\pi\alpha_gD_g(R_{d,i}+r_{\mathrm{lat}})N_{d,i}$. A parità di concentrazione locale del gas, la cattura diretta per singola bolla è maggiore per le bolle grandi, mentre la cattura complessiva di una classe dipende anche dalla sua densità numerica. Applicare lo stesso fattore a tutte le classi non cambia direttamente la ripartizione relativa tra le sole classi di cattura diretta, a microstruttura fissata. Aumenta invece il peso di questo canale rispetto al trapping sulla linea nella formulazione originale L3.

Il fatto che anche nella variante modificata circa l'80% del trapping verso le dislocazioni avvenga sulla linea nuda indica che, per il multi-size, rimane fondamentale stabilire come il gas catturato lungo la linea venga successivamente distribuito tra nuclei e bolle di dimensioni diverse. L'eventuale trasporto lungo la rete e la cattura preferenziale da parte delle bolle grandi rimangono ipotesi da verificare. Il 20% ottenuto nella prova single-size non dimostra da solo che l'approccio multi-size non possa funzionare, ma motiva il dubbio sulla sua sufficienza. Non è stata ancora eseguita una verifica multi-size di questa specifica modifica in questa sede.

## Cattura preferenziale di gas e vacanze da parte delle bolle grandi attraverso la rete di dislocazioni

Immaginiamo che il gas venga catturato dalla dislocazione e successivamente diffonda lungo di essa. Una bolla grande non riceve necessariamente più gas solamente perché è grande. Il flusso che raggiunge ciascuna bolla dipende da:

- lunghezza di dislocazione circostante da cui può raccogliere gas;
- distanza dalle bolle vicine e competizione con queste per il gas disponibile;
- efficienza di assorbimento quando un atomo raggiunge la bolla;
- eventuale connessione con altre dislocazioni della rete.

**Considerazione personale:** ecco ad esempio questo è una giustificazione importante, le bolle grandi potrebbero assorbire piu gas/vacanze, di quelle piccole dalle dislocazioni perche toccano le altre dislocazioni della rete. questo mi sembra un idea interessante.

Nel multi-size, una bolla piccola potrebbe essere alimentata prevalentemente da una sola linea, mentre una bolla sufficientemente grande potrebbe intersecare diverse dislocazioni e ricevere gas e vacanze attraverso più percorsi diffusivi. Questa possibilità è suggerita dalla geometria discussa nel paragrafo precedente: nel single-size L3, per AP3.4 a 1800 K, il diametro delle bolle (circa 281 nm) supera la distanza caratteristica tra dislocazioni (169 nm). Le intersezioni effettive e la lunghezza di linea accessibile dipendono tuttavia dalla topologia della rete, non soltanto dal rapporto tra queste due dimensioni.

Questo meccanismo potrebbe fornire una giustificazione fisica per una ripartizione non uniforme del gas catturato sulle dislocazioni nude (circa l'80% del trapping verso la popolazione dislocazionale nella variante L3 con $\alpha_g$ applicato a entrambi i contributi). In particolare, potrebbe favorire la crescita delle bolle grandi anche quando continuano a nucleare bolle piccole. Non richiederebbe necessariamente la migrazione delle bolle stesse, né coinciderebbe con l'Ostwald ripening: si tratterebbe di un vantaggio nella raccolta di gas e difetti attraverso la rete. Per le vacanze il flusso netto dipenderebbe anche dalla forza motrice termodinamica e dalla disponibilità di difetti, e non sarebbe necessariamente diretto verso le bolle grandi.

Il ragionamento si collega alla rete di dislocazioni osservata in UN da Kosmidou et al. [6] (Fig. 3(g)) e all'ipotesi di Ray e Blank [8] (sez. 5.3, p. 173) secondo cui la posizione favorevole di alcune bolle, ad esempio in corrispondenza dei nodi dislocazionali, potrebbe spiegare la loro diversa cinetica di crescita nei carburi misti. Nessuno dei due rimandi dimostra quantitativamente il meccanismo di alimentazione preferenziale qui ipotizzato per UN.

Da investigare: descrivere nel multi-size la lunghezza efficace di rete da cui ogni classe dimensionale può raccogliere gas e vacanze, considerando connessioni, competizione con le altre bolle e conservazione della massa. L'obiettivo è capire se questa fisica possa produrre una crescita preferenziale delle bolle grandi e una distribuzione dimensionale più realistica senza introdurre arbitrariamente un fattore di amplificazione dipendente dal raggio. Non sono ancora state effettuate simulazioni di questa ipotesi.

## Disponibilità di vacanze e crescita delle bolle in prossimità del grain boundary

Kashibe et al. [9] hanno studiato mediante TEM e SEM la microstruttura delle bolle intragranulari in UO₂ prima e dopo annealing post-irraggiamento. Nel combustibile a 23 GWd/t, prima dell'annealing, la distribuzione è unimodale, con bolle di diametro medio pari a 2.2 nm (Fig. 1(a), p. 24 per il testo descrittivo).

La Fig. 3(a–b) di Kashibe et al. [9] (p. 26) mostra le superfici di frattura osservate al SEM dopo 5 ore di annealing a 1800 °C (2073 K). Si vede chiaramente che le bolle crescono maggiormente in prossimità del grain boundary. Questo supporta l'interpretazione secondo cui la disponibilità di vacanze limita la crescita delle bolle all'interno del grano. In questo caso, il grain boundary costituisce una sorgente di vacanze secondo l'interpretazione degli autori, che richiamano in particolare i bordi aperti e le superfici libere associate alla formazione di tunnel intergranulari.

Il confronto tra Fig. 2 (p. 25) e Fig. 3 (p. 26), riportato anche nella discussione a p. 32, permette di quantificare questo effetto per il combustibile a 23 GWd/t:

| Annealing | Diametro medio vicino al GB [nm] | Diametro medio al centro del grano [nm] | Estensione indicativa della zona di crescita vicino al GB [µm] |
|---|---:|---:|---:|
| 1600 °C, 5 h | 77 | 55 | 1 |
| 1800 °C, 5 h | 160 | 47 | 3 |

Gli autori propongono che l'apporto di vacanze dalle sorgenti esterne rilassi la sovrapressione delle bolle piccole e favorisca il coarsening mediante Ostwald ripening. Nelle zone interne, più lontane dalle sorgenti, la disponibilità ridotta di vacanze può mantenere le bolle sovrapressurizzate e limitarne la crescita. La Fig. 4 (p. 27) confronta la dipendenza dalla temperatura del diametro medio e della densità numerica nelle due regioni; le energie di attivazione apparenti ricavate dal diametro dopo 5 h sono rispettivamente 1.3 e 0.4 eV vicino al GB e al centro del grano. Questi valori non rappresentano direttamente le energie di attivazione della diffusività delle vacanze.

**Collegamento con il modello UN:** questa osservazione è interessante alla luce dell'ipotesi discussa nei paragrafi precedenti, secondo cui una rete di dislocazioni connessa al grain boundary potrebbe trasportare vacanze verso le bolle intragranulari, specialmente quelle grandi che intersecano più linee. Potrebbe quindi essere importante descrivere non soltanto la diffusività efficace delle vacanze, ma anche la loro effettiva disponibilità e la connessione delle bolle alle sorgenti. Il lavoro [9] riguarda UO₂ durante annealing post-irraggiamento, non UN sotto irraggiamento: non dimostra il trasporto attraverso le dislocazioni ipotizzato per il nostro modello, né misura direttamente il flusso di vacanze dal bordo di grano. La possibilità che un grain boundary agisca come sorgente o sink dipende dalle condizioni locali e dalla forza motrice termodinamica.

## Densità iniziale delle dislocazioni ed evoluzione con il burnup: correlazione di Ray e Blank

Ray e Blank [8], a p. 161 (sez. 2), riportano misure TEM effettuate su campioni di combustibile a carburi misti prima dell'irraggiamento, relativi alla campagna GOCAR e al pin DHP4. La densità iniziale delle dislocazioni, dovuta al processo di fabbricazione, è compresa tra $10^9$ e $5\times10^9\ \mathrm{cm/cm^3}$, ossia:

$$
\boxed{\rho_{d,0}=10^{13}\text{--}5\times10^{13}\ \mathrm{m^{-2}}.}
$$

Il valore costante adottato da Rizk et al. [4], $\rho_d=3\times10^{13}\ \mathrm{m^{-2}}$, si trova esattamente al centro di questo intervallo sperimentale. Anche il valore calibrato di L3, $3.5\times10^{13}\ \mathrm{m^{-2}}$, rientra nell'intervallo. Si tratta però di misure su carburi misti, non di una determinazione diretta della densità iniziale delle dislocazioni in UN.

Ray e Blank [8], a p. 163 (Eq. 1) e nella Fig. 5 a p. 164, riportano inoltre una correlazione approssimativamente lineare della densità delle dislocazioni con il burnup, ricavata dai dati a circa 1025 K nel campo 3–11% FIMA per carburi misti Na-bonded:

$$
\rho_d=C_1(F-F_0),\qquad
C_1=1.6\times10^{14}\ \mathrm{m^{-2}/(\%\ FIMA)},\qquad F_0\simeq2.4\%\ \mathrm{FIMA}.
$$

**Possibile modifica da testare nel modello UN:** adottare questa correlazione, imponendo come valore minimo quello iniziale di Rizk, ottenendo:

$$
\boxed{\rho_d(BU)=\max\left[3\times10^{13},\ 1.6\times10^{14}(BU_{\%}-2.4)\right]\ \mathrm{m^{-2}}.}
$$

Qui $BU_{\%}$ è il valore numerico del burnup espresso in percentuale FIMA (ad esempio 3.2, non 0.032). Il limite inferiore è una nostra scelta modellistica, non parte della correlazione originale. L'applicazione a UN e ai burnup inferiori al dominio del fit è un'estrapolazione da verificare. La correlazione non descrive esplicitamente la dipendenza dalla temperatura, né il recupero delle dislocazioni ad alta temperatura.

Questa formulazione potrebbe essere testata come alternativa all'ipotesi di densità costante di L3, anche in relazione alla nucleazione continua nel modello multi-size: l'aumento della lunghezza di dislocazione può fornire nuovi siti di nucleazione (Ray e Blank [8], Fig. 4, p. 164 e sez. 5.2, pp. 172–173). Non implica però automaticamente che ogni nuova porzione di linea produca una bolla; la relativa cinetica resta da definire. Non sono state effettuate nuove simulazioni per questa ipotesi.

## Nucleazione continua dipendente dalla concentrazione di Xe e riduzione della densità di bolle ad alta temperatura

Nelle prime prove del modello multi-size (population balance, PB) è stata testata, in alternativa alla one-off nucleation di L3 e alla nucleazione continua a rate costante, una legge di nucleazione delle bolle su dislocazione con una dipendenza analoga a quella della nucleazione omogenea delle bulk bubbles:

$$
\nu_d\propto D_g c^2,
$$

dove $c$ è la concentrazione di Xe in soluzione nella matrice. Nella variante mostrata nella prova numerica si assume $\nu_d=10^{-4}\nu_b$, con $\nu_b$ rate di nucleazione delle bulk bubbles. Si tratta di una legge efficace da testare per la nucleazione su dislocazioni, non dell'assunzione che questa nucleazione avvenga fisicamente in maniera omogenea nella matrice.

La legge contiene due contributi concorrenti: $D_g$ aumenta con la temperatura, mentre $c$ può diminuire, ad esempio perché diventano più efficaci il trapping e la diffusione verso il grain boundary. Se, in prima approssimazione, il bilancio del gas è quasi stazionario, dominato dal trapping e con produzione $Y\dot F$ costante, si ha:

$$
Y\dot F\simeq gc.
$$

Assumendo inoltre $g\propto D_g$ (microstruttura e fattori geometrici dei sink fissati), segue:

$$
c\propto\frac{1}{D_g}.
$$

Sostituendo nella legge di nucleazione:

$$
\nu_d\propto D_g\frac{1}{D_g^2}
=\frac{1}{D_g}.
$$

Questo spiega qualitativamente perché, nonostante la maggiore mobilità dello Xe, la nucleazione possa diminuire ad alta temperatura. Nel modello completo intervengono anche la re-solution, il trasporto al grain boundary e l'evoluzione dei sink; l'andamento inversamente proporzionale a $D_g$ non è quindi una legge generale, ma il risultato delle ipotesi semplificative appena enunciate.

**Risultati preliminari della prova numerica del 28/11/2026:** nei casi AP3.4 (1.3% FIMA) e ANP6 (3.2% FIMA), il grafico di $N_d$ vs. $T$ mostra, per la variante PB con $\nu_d=10^{-4}\nu_b$, una diminuzione molto marcata della densità delle bolle con diametro $d\geq20$ nm alle alte temperature, rispetto a L3 (one-off) e alla variante PB con nucleazione costante. Il confronto con i dati P2 di Ronchi et al. [7] (mostrati per AP3.4) è ancora insoddisfacente: la variante sovrastima la densità a bassa e media temperatura e la caduta risulta tardiva e ripida. Il grafico distingue anche la densità di tutte le classi dimensionali della variante a nucleazione variabile; è importante mantenere distinta questa quantità dalla densità delle sole bolle sopra la soglia dimensionale sperimentale. Risultati trascritti dalla prova mostrata in chat, non ricalcolati qui.

**Considerazione personale:** per adesso sono ancora lontano, pero la storia che noi vogliamo meno bolle e piu grandi ad alta T, forse è possibile riprodurla introducendo la nucleazione omogenea simile al bulk, perché se cala la concentrazione di Xe in matrice cala anche la nucleazione, e rimangono meno bolle e piu grosse.

Una riduzione del rate di nucleazione può limitare la formazione di nuove bolle e la competizione per il gas, potenzialmente favorendo la crescita di quelle già esistenti. Non elimina però direttamente le bolle preesistenti: per spiegare una riduzione effettiva di $N_d$ nel tempo occorrono anche meccanismi di perdita numerica (ad esempio coalescenza, dissoluzione o assorbimento di piccoli cluster). Nel multi-size sarà quindi utile confrontare separatamente il rate di nucleazione, $c$, la densità totale, la densità sopra la soglia di osservabilità e l'evoluzione della distribuzione dimensionale e dello swelling, per verificare se si ottengano effettivamente meno bolle e più grandi ad alta temperatura. La prova attuale costituisce un'indicazione preliminare, non una validazione della nuova legge.

## Formulazione esplicita del trasporto dello Xe lungo le dislocazioni

Una formulazione ancora più fisica del modello multi-size potrebbe introdurre una concentrazione lineare di Xe mobile sulle dislocazioni, distinta dalla concentrazione volumetrica di Xe in soluzione nella matrice:

$$
c_d \qquad [\mathrm{atomi/m}].
$$

In una descrizione spaziale, $c_d=c_d(s,t)$, dove $s$ è la coordinata lungo la linea di dislocazione. Si distinguerebbero esplicitamente quattro processi:

- Diffusione tridimensionale dalla matrice alla dislocazione.
- Diffusione unidimensionale dello Xe lungo la dislocazione (*pipe diffusion*).
- Incontro tra due atomi di Xe e nucleazione di nuovi cluster o bolle sulla dislocazione.
- Cattura dello Xe da parte delle bolle già presenti.

Questo permetterebbe alle bolle grandi di contrastare direttamente la formazione di nuovi nuclei, sottraendo gas disponibile lungo la rete. La nucleazione e la crescita delle diverse classi dimensionali competerebbero quindi per la stessa popolazione di Xe mobile sulle dislocazioni, anziché ripartire a priori tutto il gas catturato dalla linea tra le bolle. Il trapping dalla matrice verso la linea non coinciderebbe più necessariamente con l'incorporazione immediata del gas nelle bolle.

**Possibile percorso di sviluppo:** prima provare la formulazione cilindrica semplificata della nucleazione sulle dislocazioni, senza introdurre ancora una nuova equazione di diffusione 1D. Successivamente, valutare un bilancio esplicito dello Xe lungo le dislocazioni, accoppiato al bilancio nella matrice e alle popolazioni di bolle, assicurando la conservazione del gas. La formulazione 1D qui descritta è una proposta concettuale, non ancora implementata né simulata.

## Dati quantitativi sull'evoluzione delle P1 con burnup e temperatura (Ray e Blank, 1984)

Approfondimento dei risultati di Ray e Blank [8], già discussi nel paragrafo sulla nucleazione continua. Gli autori analizzano mediante TEM carburi misti $(U,Pu)C$ irradiati tra circa 1.8 e 11% FIMA e a temperature comprese tra 940 e 1550 K. Nella loro classificazione (Tab. 1, p. 159), P1 comprende bolle intragranulari di diametro 1–40 nm. Queste bolle sono associate anche a dislocazioni e precipitati, quindi non vanno identificate automaticamente con le bulk bubbles del nostro modello UN.

### Evoluzione con il burnup a temperatura pressoché costante

Le Figg. 13 e 14(a–c) di Ray e Blank [8] (p. 170) consentono di quantificare l'evoluzione delle P1 all'aumentare del burnup. I valori di $N_1$ e $T$ della tabella seguente sono quelli scritti all'interno dei singoli istogrammi della Fig. 14, convertendo le densità da cm$^{-3}$ a m$^{-3}$. I diametri del picco sono letture approssimate della Fig. 13.

| Burnup [% FIMA] | T [K] | $N_1$ [m$^{-3}$] | Diametro del picco [nm] |
|---:|---:|---:|---:|
| 3.1 | 1025 | $1.97\times10^{21}$ | circa 8 |
| 6.8 | 1015 | $2.20\times10^{21}$ | circa 6.4 |
| 11.0 | 1025 | $3.67\times10^{21}$ | circa 4.4 |

La didascalia della Fig. 14 e la discussione fanno riferimento a 1025 K, ma il pannello (b) riporta 1015 K. Le condizioni sono quindi pressoché isoterme. All'aumentare del burnup la densità numerica aumenta, la distribuzione dimensionale si allarga e il diametro corrispondente al picco diminuisce. Quest'ultimo andamento è opposto a quello descritto dagli autori per P2 e non implica che le singole bolle preesistenti si restringano.

Nella sez. 5.2 (pp. 171–173), Ray e Blank [8] interpretano qualitativamente l'evoluzione in quattro fasi:

- **Fino a circa 1.5% FIMA:** il gas è prevalentemente in soluzione dinamica nella matrice; la densità di dislocazioni è ancora relativamente bassa.
- **Circa 3% FIMA:** si forma una prima generazione di bolle sulle dislocazioni, con distribuzione relativamente stretta (Fig. 14a). Nelle regioni descritte dagli autori le dislocazioni risultano decorate dalle bolle osservate. La prima generazione cresce assorbendo gas e vacanze. L'evoluzione della rete dislocazionale per formazione di loop e spiral climb genera ulteriori siti di nucleazione.
- **Circa 7% FIMA:** nuove generazioni di bolle si formerebbero sulle nuove dislocazioni. Le loro dimensioni medie sono inferiori, in relazione alla minore dimensione delle celle della rete dislocazionale. La densità P1 aumenta e il picco si sposta verso diametri inferiori (Fig. 14b).
- **Circa 11% FIMA:** la densità aumenta ulteriormente, la distribuzione si allarga e la classe più popolata si sposta ancora verso diametri inferiori (Fig. 14c). Secondo l'interpretazione proposta, le bolle delle generazioni precedenti continuano a crescere, mentre quelle nucleate più recentemente crescono più lentamente perché dispongono di volumi di cattura del gas più piccoli.

Il meccanismo della nucleazione preferenziale sulle dislocazioni appena formate è un'ipotesi esplicita degli autori (p. 172), non un'osservazione diretta della sequenza temporale di nucleazione. La crescita dei singoli individui tra una misura e l'altra è anch'essa parte dell'interpretazione delle distribuzioni post-irraggiamento.

### Evoluzione con la temperatura a burnup costante

La Fig. 12 di Ray e Blank [8] (p. 170) mostra due istogrammi delle P1 a 8.9% FIMA. Le temperature e le densità qui riportate sono quelle indicate all'interno dei pannelli (la didascalia usa invece 1025 e 1125 K). I diametri massimi sono stime del limite superiore delle classi occupate nel grafico, non misure esatte del diametro della bolla più grande.

| Parametro | 1023 K | 1123 K |
|---|---:|---:|
| Diametro massimo indicativo [nm] | circa 24 | circa 39 |
| $N_1$ [m$^{-3}$] | $1.32\times10^{21}$ | $1.47\times10^{21}$ |

Nelle regioni dominate dalle dislocazioni, in generale gli autori osservano che aumentando la temperatura a burnup costante la distribuzione si allarga e si sposta verso diametri maggiori (sez. 4.2.3). A parità di densità locale dei difetti, la densità delle bolle diminuisce all'aumentare di $T$ (sez. 4.2.1, Fig. 10, p. 168); questo confronto non equivale a imporre densità dei difetti uguali nei due istogrammi della Fig. 12, nei quali $N_1$ aumenta leggermente. A parità di temperatura, un aumento della densità di dislocazioni è associato a una riduzione del diametro medio (Fig. 11, p. 169). Nelle regioni dominate dai precipitati aghiformi la distribuzione dimensionale mostra una dipendenza dalla temperatura molto meno sistematica.

### Swelling e gas contenuto nelle P1

Ray e Blank [8] (p. 171, Eqs. 6a–6b) propongono due correlazioni approssimate per il comportamento a circa 1025 K, combinando i dati a 3.1, 6.8 e 11% FIMA:

$$
S_1[\%]\simeq 0.032\,(BU_{\%}-1.5),
$$

$$
G_1\simeq 3.3\times10^{24}\,(BU_{\%}-1.5)\qquad [\mathrm{atomi/m^3}].
$$

$BU_{\%}$ è il valore numerico del burnup in percentuale FIMA e $S_1$ è lo swelling percentuale della P1 (indicato con $\mu_1$ nel paper). La seconda espressione deriva dal coefficiente originale $3.3\times10^{18}$ atomi/cm$^3$ per punto percentuale di burnup. Il contenuto di gas è stimato assumendo bolle all'equilibrio meccanico, con energia superficiale pari a $1.38\ \mathrm{J/m^2}$ (Eq. 5c e p. 171); non è una misura diretta dell'inventario di gas nelle singole bolle.

Nel campo esaminato lo swelling P1 rimane generalmente inferiore allo 0.5%, mentre il gas attribuito a questa popolazione rappresenta circa il 4–5% del gas prodotto. Gli autori considerano le correlazioni soltanto indicative, data la dispersione sperimentale; non sono da estrapolare a bassissimo burnup, dove produrrebbero valori negativi, né da assumere come correlazioni direttamente valide per UN.

**Utilità per il modello multi-size UN:** queste osservazioni forniscono un esempio sperimentale di come la nucleazione progressiva e la competizione per il gas possano modificare contemporaneamente $N$, la posizione del picco e la larghezza della distribuzione. Sarebbe utile confrontare questi tre indicatori separatamente nelle simulazioni, oltre allo swelling e al raggio medio. Rimane importante distinguere le P1 dei carburi misti, qui studiate, dalle grandi bolle P2 utilizzate per calibrare L3 nei nitruri.

## Diffusività recuperate da Matthews 2025 — LA-UR-25-28152

Per aggiornare le diffusività adottate in L3 si considerano le curve di Matthews et al. [5], Fig. 4.2 (p. 23), e la Eq. (4.1) (p. 24). Si riportano qui le scelte effettuate per la ricostruzione delle correlazioni da utilizzare nel nostro modello.

| Termine originale e riferimento | Formato | Significato fisico secondo Matthews | Commenti e limitazioni | Utilizzo nel nostro modello |
|---|---|---|---|---|
| **Xenon diffusivity** $D_{Xe}$ — [5], Fig. 4.2(f) | Curva digitalizzata, $y=10^{-6}$ | Diffusività complessiva dello Xe attraverso i diversi meccanismi di trasporto mediati dai difetti. | La curva scende sotto il plateau atermico a bassa T. Matthews rappresenta $D_3$ separatamente e conferma che $D_2$ è trascurabile rispetto a $D_1+D_3$. **Aggiungiamo quindi $D_3$.** Lookup digitalizzata a $\dot F=10^{19}\ \mathrm{m^{-3}s^{-1}}$: manca la dipendenza dal fission rate del contributo digitalizzato. | Diffusività del gas nella matrice: $D_g=D_{Xe}^{lookup}+D_3$. |
| **Uranium diffusivity** $D_U$ — [5], Fig. 4.2(b) | Curva digitalizzata, $y=10^{-6}$ | Uranium self-diffusivity, comprendente i contributi dei diversi difetti che trasportano uranio. Matthews identifica il trasporto dell'U come processo limitante per la crescita delle bolle. | **Non è la mobilità della singola vacanza.** Comprende i contributi termici e irradiation-enhanced. Digitalizzata a $\dot F=10^{19}\ \mathrm{m^{-3}s^{-1}}$: non abbiamo la dipendenza dal fission rate. | Diffusività efficace delle vacanze nella matrice: $D_v^{eff}=D_U^{lookup}$. |
| **Thermal equilibrium bulk diffusivity** $D_{v_U}^{bulk}$ — derivata dalla Eq. (4.1) di [5] | Analitica: $3.25\times10^{-4}\exp[-5.95/(k_BT)]$ | Contributo alla self-diffusivity dell'uranio associato al difetto $V_U$, ottenuto dal prodotto della concentrazione all'equilibrio termico per la sua mobilità, in UN stechiometrico. | Contiene soltanto la componente termica. Non dipende dal fission rate. Non deve essere sommata alla curva digitalizzata di $D_U$. | Componente termica $D_{v,1}^{eff}$ di riferimento per UN stechiometrico, utilizzata per ricavare $D_v^{GB}$. |
| **Grain-boundary self-diffusivity** $D_{v_U}^{GB}$ — [5], Eq. (4.1) | Equazione esplicita: $325\exp[-5.95/(k_BT)]$ | Matthews assume un grain boundary stechiometrico e una diffusività pari a $10^6$ volte il contributo termico bulk del difetto $V_U$. | Assunzione di modello, non misura sperimentale diretta. Non dipende dal fission rate. Nessun termine aggiuntivo richiesto dalla formulazione Matthews. | Diffusività efficace delle vacanze al grain boundary, utilizzata per la crescita delle grain-face bubbles. |

Entrambe le curve digitalizzate sono quelle indicate con $y=10^{-6}$ nei pannelli iperstechiometrici (b) e (f) di Fig. 4.2, interpretate nel nostro lavoro come corrispondenti a $UN_{1.000001}$, leggermente iperstechiometrico.

**Nota sulla notazione della stechiometria:** il report [5], sez. 3.2.1, Eq. (3.2), definisce $s=1+x=N/U$ per $UN_{1+x}$; invece il testo della sez. 4.1 e la didascalia della Fig. 4.2 riportano $1+y=U/N$, pur etichettando i valori positivi come iperstechiometrici. Si mantiene qui l'identificazione operativa della curva positiva $y=10^{-6}$, coerente con i pannelli selezionati; la convenzione esatta di $y$ va chiarita prima di attribuire una composizione quantitativa definitiva.

### Provenienza del termine atermico $D_3$

L'equazione esplicita utilizzata è quella di Rizk et al. [4], la cui fonte originale è Schneider et al. [10].

| Riferimento | Informazione fornita |
|---|---|
| **Schneider et al. [10] (2024)** — §3.3, *Radiation induced athermal diffusivity in uranium mononitride*, JNM 601, 155313 | Calcolo mediante molecular dynamics: $D_{3,Xe}=9.27\times10^{-21}\ \mathrm{m^2/s}$ per $\dot F=5\times10^{18}\ \mathrm{m^{-3}s^{-1}}$. |
| **Rizk et al. [4] (2025)** — Eq. (5) e Tab. 2, JNM 606, 155604 | Equazione esplicita $D_3=A_{03}\dot F$, con $A_{03}=1.85\times10^{-39}\ \mathrm{m^5}$. |
| **Matthews et al. [5] (2025)** — §4.1, Fig. 4.2(f) | Rappresenta separatamente il plateau atermico $D_3$ e conferma la trascurabilità di $D_{2,Xe}$. |
| **Schneider et al. [11] (2026)** — Fig. 7 e conclusioni, JNM 620, 156360 | Conferma mediante i nuovi calcoli di cluster dynamics che il contributo irradiation-enhanced dello Xe è trascurabile rispetto al contributo atermico. |

**Non abbiamo digitalizzato $D_3$: abbiamo utilizzato l'equazione analitica di Rizk [4].**

### Formulazioni finali da utilizzare nel modello

$$
\boxed{D_g(T,\dot F)=D_{Xe}^{lookup}(T)+1.85\times10^{-39}\dot F}
$$

$$
\boxed{D_v^{eff}(T)=D_U^{lookup}(T)}
$$

$$
\boxed{D_{v,1}^{eff}(T)=3.25\times10^{-4}\exp\left(-\frac{5.95}{k_BT}\right)}
$$

$$
\boxed{D_v^{GB}(T)=325\exp\left(-\frac{5.95}{k_BT}\right)}
$$

Tutte le diffusività sono espresse in m$^2$/s; $k_B$ deve essere espresso in eV/K nelle espressioni di Arrhenius sopra riportate.

**Nota importante:** Schneider et al. [10] calcolano anche una diffusività atermica dell'uranio. Tuttavia, non l'abbiamo aggiunta a $D_v^{eff}$, coerentemente con la formulazione di crescita delle bolle di Rizk [4], che non utilizza il ballistic mixing per descrivere il trasporto delle vacanze. Questo è diverso dall'affermare che la diffusività atermica dell'uranio sia fisicamente nulla. Inoltre, l'impiego della self-diffusivity complessiva dell'uranio quale diffusività efficace nella legge di scambio delle vacanze è una scelta modellistica, non un'identità tra mobilità delle singole vacanze e self-diffusivity.

Le lookup sono ottenute a un unico fission rate di riferimento: la dipendenza da $\dot F$ è quindi esplicita soltanto nel termine $D_3$ aggiunto allo Xe, non nelle curve digitalizzate. Le formule qui raccolte documentano la configurazione proposta; non costituiscono una nuova calibrazione né una verifica numerica delle lookup.

## Verifica della provenienza del termine atermico dello Xe: L3, Rizk 2025 e Schneider 2024

**Oggetto della verifica:** esclusivamente la diffusività dello Xe nella matrice, $D_g$, e in particolare il contributo atermico $D_{3,Xe}$. Non si tratta della diffusività delle vacanze o della self-diffusivity dell'uranio. Questa nota integra la sezione precedente: il valore di $D_3$ lì adottato per la nuova configurazione Matthews non coincide con quello della baseline L3.

### Termine effettivamente utilizzato in L3

Nel notebook finale `finalRizkUN_L3_solver_unificato(8)_solo_Fig3p2_assi_legenda.ipynb` è attiva la modalità `XE_DIFFUSIVITY_MODE = "rizk2025_refit_plot"`. Nel ramo corrispondente della funzione di diffusività (cella di codice con i parametri del modello, indice 8 del notebook) sono definiti:

```python
D10 = 2.967341817979e-03
Q1 = 5.013616576464e+00
A20 = 4.498475254045e-68
B1 = -1.790671812685e+01
B2 = 9.255235831189e-01
A30 = 1.189275430019e-38
```

La configurazione L3 usa `D2_xe_scale = 0.0`, `Dg_D1_scale = 1.0`, `Dg_D3_scale = 1.0` e `Dg_scale = 1.0`. Il contributo irradiation-enhanced dello Xe è quindi escluso. Il coefficiente `A30` del ramo refit sostituisce localmente quello nominale `p.A30` della Tabella 2 di Rizk, indipendentemente dal valore nominale definito nella classe dei parametri.

$$
\boxed{D_{3,Xe}^{L3}=1.189275430019\times10^{-38}\dot F}
$$

La correlazione di base per la diffusività nella matrice in L3 (prima di eventuali ulteriori moltiplicatori globali) è pertanto:

$$
\boxed{D_g^{L3}(T,\dot F)=2.967341817979\times10^{-3}\exp\left(-\frac{5.013616576464}{k_BT}\right)+1.189275430019\times10^{-38}\dot F.}
$$

Il fattore calibrato $\alpha_g=17$ (`Dg_dislocation_scale`) riguarda il trasporto verso le dislocazioni, non il coefficiente atermico della diffusività della matrice.

### Confronto tra Schneider 2024 e la tabella di Rizk 2025

Schneider et al. [10], §3.3, Eq. (2), pp. 5–6, riportano dai calcoli di molecular dynamics:

$$
D_{3,Xe}=9.27\times10^{-21}\ \mathrm{m^2/s},\qquad
\dot F=5\times10^{18}\ \mathrm{m^{-3}s^{-1}}.
$$

Assumendo la dipendenza lineare dal fission rate, il coefficiente corrispondente è:

$$
A_{03}=\frac{D_{3,Xe}}{\dot F}=\frac{9.27\times10^{-21}}{5\times10^{18}}=1.854\times10^{-39}\ \mathrm{m^5}.
$$

Rizk et al. [4], Eq. (5) e Tabella 2, p. 4, utilizzano $A_{03}=1.85\times10^{-39}\ \mathrm{m^5}$. I due valori sono quindi coerenti a meno dell'arrotondamento. La differenza risiede invece nel refit adottato in L3.

| Parametro | Schneider [10] (2024) | Rizk [4] (2025), Tab. 2 | L3, refit Fig. 4 di [4] |
|---|---:|---:|---:|
| $D_{10}$ [m²/s] | — | $1.56\times10^{-3}$ | $2.96734\times10^{-3}$ |
| $Q_1$ [eV] | — | 4.94 | 5.01362 |
| $A_{03}$ [m⁵] | $1.854\times10^{-39}$ | $1.85\times10^{-39}$ | $1.18927543\times10^{-38}$ |

Le unità di $A_{03}$ possono anche essere esplicitate come m$^5$/fissione se si mantiene il conteggio delle fissioni nelle unità di $\dot F$. Nella notazione del codice il coefficiente è denominato `A30`.

$$
\frac{A_{03}^{L3}}{A_{03}^{Rizk,tab}}\simeq 6.43.
$$

### Origine della discrepanza e limite del refit

La curva nera di $D_g$ nella Fig. 4 di Rizk [4], p. 7, presenta un plateau atermico dell'ordine di $10^{-19}$ m²/s. Nella didascalia non è specificato il fission rate utilizzato. La digitalizzazione del plateau permette di ricavare il prodotto $A_{03}\dot F$, ma non di identificare separatamente il coefficiente $A_{03}$ senza conoscere il fission rate assunto.

Nel notebook finale non è stata ritrovata la procedura originale di fitting che permetta di verificare quale fission rate fosse stato utilizzato durante la sua ricostruzione. Non è quindi possibile attribuire con certezza la discrepanza a un errore nella tabella di Rizk, alla scelta del fission rate nel refit o ad altre cause. La tesi (p. 16) dichiara l'utilizzo dei fit delle curve di Fig. 4 per le diffusività.

### Conseguenze per il passaggio alle diffusività di Matthews

| Modalità disponibile nel notebook | $A_{03}$ [m⁵] |
|---|---:|
| `rizk2025_table_D1D3` | $1.85\times10^{-39}$ |
| `rizk2025_refit_plot` (L3) | $1.189275430019\times10^{-38}$ |
| `matthews2025_fig42_lookup` | $1.85\times10^{-39}$ |

Nella nuova configurazione Matthews si propone di mantenere il coefficiente originale di Schneider [10], come riportato nella tabella di Rizk [4]:

$$
\boxed{D_g^{new}(T,\dot F)=D_{Xe}^{Matthews,lookup}(T)+1.85\times10^{-39}\dot F.}
$$

Questa formulazione assume che la curva digitalizzata di Matthews [5], Fig. 4.2(f), non includa il contributo atermico: occorre mantenere esplicita tale ipotesi per evitare un eventuale doppio conteggio. Il codice tratta la lookup a $\dot F=10^{19}$ m$^{-3}$s$^{-1}$ come contributo non atermico e aggiunge l'intero $D_3$ alla fission-rate density specifica di ciascun caso.

**Considerazione per la nuova calibrazione:** passando da L3 a Matthews non cambiano soltanto la componente termica dello Xe e la diffusività efficace delle vacanze; a parità di fission rate si riduce anche il contributo atermico dello Xe di un fattore 6.43. Sarà utile separare gli effetti delle modifiche alle varie diffusività mediante prove dedicate, prima di attribuire le variazioni di swelling, trapping, nucleazione o FGR a un singolo meccanismo. La variazione di un termine non implica una riduzione dello stesso fattore della diffusività totale a ogni temperatura.

Verifica documentale e del codice; nessuna nuova simulazione o modifica del notebook effettuata in questa fase.



## Ricostruzione del fission rate della Fig. 4 di Rizk e origine del coefficiente atermico in L3 (30 novembre 2026)

Nel modello L3 avevamo ricavato il coefficiente atermico dello Xe, $A_{03,Xe}$, mediante il refit della curva Gas della Fig. 4 di Rizk et al. [4], anziché utilizzare il valore della Tabella 2. La spiegazione più probabile della discrepanza è che nel vecchio refit fosse stato assunto un fission rate pari a $10^{19}$ m$^{-3}$s$^{-1}$, mentre quello corrispondente al plateau della figura, utilizzando il coefficiente fisicamente motivato di Schneider et al. [10], risulta circa $6.19\times10^{19}$ m$^{-3}$s$^{-1}$.

La nuova digitalizzazione della Fig. 4 di Rizk [4], p. 7, restituisce a bassa temperatura un plateau pari a $D_{3,Xe}^{Fig.4}\simeq1.14837\times10^{-19}$ m$^2$/s (file `Rizk2025_Fig4_Xe_redigitized.csv`). In questo intervallo il contributo termico è trascurabile e $D_{2,Xe}$ è escluso secondo la formulazione di Rizk. Pertanto $D_g\simeq D_{3,Xe}=A_{03,Xe}\dot F$.

Schneider et al. [10], §3.3, riportano $D_{3,Xe}=9.27\times10^{-21}$ m$^2$/s a $\dot F=5\times10^{18}$ m$^{-3}$s$^{-1}$. Da questi risultati di molecular dynamics si ricava:

$$
A_{03,Xe}^{Schneider}=\frac{9.27\times10^{-21}}{5\times10^{18}}=1.854\times10^{-39}\ \mathrm{m^5},
$$

in accordo con il valore arrotondato $1.85\times10^{-39}$ m$^5$ della Tabella 2 di Rizk [4]. Vincolando quindi il coefficiente atermico a tale valore, il fission rate implicito nel plateau digitalizzato è:

$$
\boxed{\dot F_{Fig.4}\simeq\frac{1.14837\times10^{-19}}{1.854\times10^{-39}}=6.19\times10^{19}\ \mathrm{m^{-3}s^{-1}}.}
$$

Al contrario, usando il coefficiente del vecchio refit L3, $A_{03,Xe}^{L3}=1.189275430019\times10^{-38}$ m$^5$, lo stesso plateau implica $\dot F\simeq9.66\times10^{18}$ m$^{-3}$s$^{-1}$, ossia circa $10^{19}$. Questo è un forte indizio che nel refit originario fosse stato assunto proprio $10^{19}$, ottenendo così un coefficiente atermico sovrastimato di circa 6.41 volte rispetto a Schneider [10]. Non è stata però recuperata la procedura originale di refit e la didascalia della Fig. 4 non specifica il fission rate: entrambi i valori di fission rate sono quindi ricostruzioni indirette, non condizioni di calcolo documentate dagli autori o dal vecchio script. La piccola differenza residua rispetto al rapporto 6.19 è compatibile con le differenze tra il fit e la nuova digitalizzazione.

Per verificare le conseguenze sulla diffusività totale dello Xe sono state confrontate tre curve a parità di $\dot F=6.19\times10^{19}$ m$^{-3}$s$^{-1}$: Rizk Tabella 2, L3 originale e L3 con il solo $A_{03,Xe}$ sostituito dal valore di Schneider. La correzione fa coincidere sostanzialmente i plateau a bassa temperatura, mentre a temperatura elevata rimane la differenza tra i contributi termici $D_1$ (indipendenti da $\dot F$). Il grafico è salvato come `Dg_compare_Rizk_L3_Fdot_6p19e19.png` e i valori rappresentativi come `Dg_compare_Rizk_L3_Fdot_6p19e19.csv`. Nel grafico è stato adottato il coefficiente non arrotondato di Schneider anche per la curva della Tabella 2; la differenza rispetto al coefficiente tabulato è trascurabile.

Per il futuro sviluppo del modello è quindi preferibile utilizzare $A_{03,Xe}=1.854\times10^{-39}$ m$^5$, mantenendo distinta questa correzione dalla scelta delle diffusività termiche dello Xe e delle diffusività efficaci delle vacanze. Il problema identificato riguarda esclusivamente il termine atermico dello Xe.

## Verifica del termine atermico nella Fig. 4.2(f) di Matthews 2025 (30 novembre 2026)

Un dettaglio importante per l'utilizzo delle nuove diffusività dello Xe, precedentemente sfuggito, è che nella Fig. 4.2(f) di Matthews et al. [5] le curve colorate rappresentano il contributo diffusivo mediato dai difetti, sostanzialmente coincidente con il termine termico $D_1$, mentre la linea orizzontale grigia tratteggiata rappresenta separatamente il termine atermico $D_3$.

A p. 9, §3.1.1, Matthews et al. [5] scrivono:

> Consequently, the net xenon diffusivity can be described using the thermal equilibrium, $D_1$, diffusivity along with the $D_3$ diffusivity.

Gli autori indicano quindi esplicitamente che la diffusività complessiva dello Xe può essere descritta come:

$$
\boxed{D_{Xe}\simeq D_1+D_3.}
$$

Il valore numerico del coefficiente atermico non è specificato direttamente in questo passaggio. Nella Fig. 4.2(f), p. 23, sono rappresentate separatamente:

- Le curve colorate delle diffusività calcolate con Centipede per le diverse stechiometrie, comprendenti i contributi di trasporto mediati dai difetti.
- La linea orizzontale grigia tratteggiata, indicata esplicitamente come $D_3$.

Le curve colorate utilizzate per la lookup possono quindi essere interpretate come:

$$
\boxed{D_{Xe}^{lookup}=D_1+D_2\simeq D_1,}
$$

poiché il contributo irradiation-enhanced $D_{2,Xe}$ è trascurabile. Non si tratta dunque di una diffusività totale già comprensiva del plateau atermico. Per ricostruire la diffusività complessiva occorre aggiungere $D_3$ separatamente.

### Verifica quantitativa del plateau atermico

In una precedente chat è stata estratta la posizione della linea tratteggiata dal grafico vettoriale della Fig. 4.2(f) di Matthews et al. [5], p. 23. Il risultato riportato è:

$$
\log_{10}\left(\frac{D_3}{\mathrm{m^2/s}}\right)=-19.733,
$$

ovvero:

$$
\boxed{D_3^{plot}\simeq1.85\times10^{-20}\ \mathrm{m^2/s}.}
$$

Utilizzando il coefficiente atermico della Tabella 2 di Rizk et al. [4], coerente con i calcoli di molecular dynamics di Schneider et al. [10], si ricava il fission rate implicito nel grafico:

$$
\dot F=\frac{D_3^{plot}}{A_{03,Xe}}=\frac{1.85\times10^{-20}}{1.85\times10^{-39}},
$$

$$
\boxed{\dot F\simeq10^{19}\ \mathrm{fissions\,m^{-3}s^{-1}}.}
$$

| Verifica | Risultato |
|---|---:|
| Plateau estratto dal grafico di Matthews [5], Fig. 4.2(f) | $1.85\times10^{-20}$ m²/s |
| Plateau previsto usando Rizk [4], Tab. 2 | $1.85\times10^{-20}$ m²/s |
| Fission rate ricavato dal plateau | $10^{19}$ m⁻³ s⁻¹ |
| Fission rate dichiarato nella didascalia della Fig. 4.2 | $10^{19}$ m⁻³ s⁻¹ |

I valori coincidono entro la precisione della digitalizzazione. Questa verifica grafica fornisce un riscontro numerico indipendente, rispetto alla tabella di Rizk, della compatibilità del termine atermico rappresentato da Matthews con il coefficiente di Schneider 2024/Rizk 2025, pur non essendo una determinazione fisica indipendente di tale coefficiente né una prova della sua specifica provenienza bibliografica.

Viene quindi rafforzata la correttezza della formulazione adottata per le nuove diffusività dello Xe nella matrice:

$$
\boxed{D_g(T,\dot F)=D_{Xe}^{lookup}(T)+1.85\times10^{-39}\dot F.}
$$

Si può equivalentemente utilizzare il valore non arrotondato ricavato da Schneider [10], $A_{03,Xe}=1.854\times10^{-39}$ m$^5$. Il termine atermico non è stato digitalizzato per costruire la lookup: viene calcolato analiticamente alla fission-rate density effettiva di ogni caso, mentre la lookup delle curve colorate è riferita alle condizioni della Fig. 4.2(f) ($\dot F=10^{19}$ m$^{-3}$s$^{-1}$, stechiometria selezionata $y=10^{-6}$). L'eventuale residua dipendenza dal fission rate del contributo $D_2$ non è rappresentata dalla lookup.

Questa nota riguarda esclusivamente la diffusività dello Xe, non quella efficace delle vacanze. La verifica vettoriale è riportata dalla precedente chat, come fornita dall'utente, e non è stata ripetuta durante l'aggiornamento del documento.

## Provenienza di $K_d$: trasferimento della correlazione delle P1 nei carburi al modello delle bolle grandi nei nitruri

Ray e Blank [8] (1984), Fig. 10(a), p. 168, riportano la densità numerica locale delle piccole bolle P1 in funzione della densità di linea delle dislocazioni nei carburi misti $(U,Pu)C$. La popolazione P1 è definita nella Tabella 1, p. 159, mediante diametri di 1–40 nm (raggi di 0.5–20 nm). I due punti a 1025 K e la retta tratteggiata della Fig. 10(a) consentono di stimare la pendenza:

$$
K_{P1}=\frac{\Delta N_1}{\Delta\rho_d}\simeq1.2\times10^6\ \mathrm{bolle/m}.
$$

Il reciproco della pendenza corrisponde a circa 833 nm di linea dislocazionale aggiuntiva per ogni bolla aggiuntiva. Non va necessariamente interpretato come distanza media effettiva tra i centri delle bolle, poiché la correlazione presenta un'intercetta non nulla. Si tratta di una stima grafica approssimata, non di un coefficiente esplicitamente tabulato da Ray e Blank.

Rizk et al. [4], §3.1.3, pp. 4–5 e Fig. 2(a), riprendono questi dati come base per la densità lineare iniziale della popolazione di dislocation bubbles del modello UN:

$$
N_d(0)=K_d\rho_d(0),\qquad
\frac{\partial N_{d,n}}{\partial t}=\frac{N_d}{\rho_d}\frac{\partial\rho_d}{\partial t}.
$$

La seconda espressione è l'Eq. (10) di Rizk. Nelle simulazioni pubblicate la densità di dislocazioni è mantenuta costante; pertanto il termine di nucleazione legato alla variazione di $\rho_d$ è nullo e la popolazione iniziale evolve principalmente per crescita e coalescenza. In realtà Rizk adotta $K_d=5\times10^5$ bolle/m (Tabella 1 e introduzione al §4, p. 6), riducendo il valore dell'ordine di $10^6$ bolle/m suggerito dai dati sui carburi per migliorare il confronto con le misure di swelling intragranulare. In L3 il valore calibrato è $K_d=4.1\times10^5$ bolle/m.

Rizk usa quindi le misure delle piccole P1 di Ray e Blank [8] per motivare la densità lineare iniziale e i dati delle grandi bolle di Ronchi et al. [7] (in particolare il nitruro misto $(U_{0.8}Pu_{0.2})N$) per valutare l'evoluzione della stessa popolazione modellistica. Implicitamente, nella rappresentazione single-size, una popolazione inizialmente nucleata sulle dislocazioni è fatta evolvere fino alle dimensioni delle bolle grandi mediante crescita e coalescenza.

**Commento personale (testo originale):** rizk sta usando Kd ricavato dalle bolle piccolissime che non centra un cazzo con le bolle grandi, e poi è per UC e non per UN

Il limite fisico da investigare è duplice: il trasferimento tra materiali diversi (carburo misto e nitruro) e il trasferimento tra popolazioni dimensionali diverse (P1 e grandi bolle P2). Ray e Blank [8], §5.3, p. 173, suggeriscono che le P2 possano nucleare in posizioni particolarmente favorevoli, quali precipitati solidi o nodi della rete dislocazionale, ed essere soggette a una cinetica di crescita diversa; una volta stabilite le due popolazioni, le osservazioni suggeriscono una debole interazione tra loro. Non è quindi dimostrato che la densità lineare misurata per P1 costituisca una misura della densità dei nuclei destinati a diventare P2. Questo non esclude che una parte dei nuclei possa evolvere in bolle grandi, ma rende $K_d$ un parametro efficace incerto, non una proprietà sperimentale direttamente determinata per UN o per P2.

Per lo sviluppo multi-size è interessante verificare se sia necessario distinguere la nucleazione delle piccole bolle sulle dislocazioni dalla selezione dei siti favorevoli alla crescita delle grandi bolle, invece di usare indiscriminatamente la stessa densità lineare iniziale per entrambe. Il confronto con le misure delle P1 deve essere distinto dal confronto con le misure delle P2.

## Differenza tra pendenza sperimentale, densità lineare delle bolle e legge di nucleazione: Rizk 2023 vs 2025

Un'ulteriore criticità nell'utilizzo di $K_d$ emerge distinguendo la pendenza della correlazione sperimentale di Ray e Blank [8], $\Delta N_1/\Delta\rho_d$, dal rapporto istantaneo $N_1/\rho_d$. Le due grandezze hanno le stesse unità (bolle/m), ma non sono equivalenti se la relazione tra $N_1$ e $\rho_d$ presenta un'intercetta non nulla.

Ray e Blank [8], Fig. 10(a), p. 168, e Tabelle 3 e 4, pp. 163 e 169, riportano i seguenti valori (arrotondati) per due campioni di carburo misto a 1025 K:

| Burnup [% FIMA] | $\rho_d$ [m$^{-2}$] | $N_1$ [m$^{-3}$] | $N_1/\rho_d$ [bolle/m] |
|---:|---:|---:|---:|
| 3.1 | $1.3\times10^{14}$ | $2.0\times10^{21}$ | $1.54\times10^7$ |
| 11.0 | $1.4\times10^{15}$ | $3.5\times10^{21}$ | $2.50\times10^6$ |

Tra i due punti, la densità di dislocazioni aumenta di 10.77 volte, mentre la densità numerica delle P1 aumenta soltanto di 1.75 volte. Il rapporto $N_1/\rho_d$ diminuisce di un fattore 6.15, ossia di circa l'84%. La pendenza è invece:

$$
K_{P1}=\frac{3.5\times10^{21}-2.0\times10^{21}}{1.4\times10^{15}-1.3\times10^{14}}\simeq1.18\times10^6\ \mathrm{bolle/m}.
$$

La retta passante per i due punti ha un'intercetta di circa $1.85\times10^{21}$ m$^{-3}$. Una proporzionalità diretta ancorata al primo punto prevederebbe invece, per la densità di dislocazioni del secondo punto, $N_1\simeq2.15\times10^{22}$ m$^{-3}$, contro $3.5\times10^{21}$ m$^{-3}$ osservati. L'intercetta è un'estrapolazione matematica, non una misura a densità di dislocazioni nulla.

### Rizk 2023

Nel report di Rizk et al. [12], §3.5, Eq. (3.13), p. 15 e Fig. 3.11, p. 16, la nucleazione sulle nuove linee di dislocazione è descritta da:

$$
\boxed{\nu_d=K_d\frac{d\rho_d}{dt}}.
$$

Per il solo contributo della nucleazione, con $K_d$ costante:

$$
\Delta N_d=K_d\Delta\rho_d.
$$

Il report adotta $K_d=10^6$ bolle/m, motivandolo sia con il precedente modello per UO2 (Barani et al. [3]) sia con le misure nei carburi di Ray e Blank [8], dalle quali riporta una pendenza di $1.2\times10^6$ bolle/m a 1025 K. Rizk 2023 distingue esplicitamente $N_d$ da $K_d\rho_d$, osservando che il numero di bolle nucleate su una nuova linea può diminuire nel tempo per re-solution e coalescenza. Discute inoltre l'intercetta non nulla delle correlazioni sperimentali, interpretandola come la concentrazione di bolle intragranulari in assenza delle linee di difetto considerate.

In generale, raddoppiare $\rho_d$ non implica raddoppiare $N_d$: in assenza di altri termini, $N_d(t)=N_d(0)+K_d[\rho_d(t)-\rho_d(0)]$.

### Rizk 2025

Nella pubblicazione di Rizk et al. [4], §3.1.3, Eq. (10) e Eq. (12), la formulazione cambia:

$$
\boxed{\nu_d=\frac{N_d}{\rho_d}\frac{d\rho_d}{dt}},\qquad N_d(0)=K_d\rho_d(0).
$$

Il valore di $K_d$ serve quindi per l'inizializzazione, mentre la legge di nucleazione utilizza il rapporto istantaneo $N_d/\rho_d$. Considerando soltanto questo termine e assumendo $\rho_d>0$:

$$
\frac{d}{dt}\left(\frac{N_d}{\rho_d}\right)=0,
\qquad
N_d(t)=N_d(0)\frac{\rho_d(t)}{\rho_d(0)}.
$$

Pertanto, in assenza di coalescenza o altri termini di variazione di $N_d$, se raddoppia $\rho_d$ raddoppia anche $N_d$. La coalescenza può invece ridurre $N_d/\rho_d$ e, nella formulazione del 2025, ridurre anche il coefficiente istantaneo che regola la nucleazione su nuove linee. Il report 2023 mantiene distinto il coefficiente di nucleazione dalla densità lineare delle bolle sopravvissute. Nella configurazione L3 a $\rho_d$ costante, entrambi i termini di nucleazione associati alla variazione della densità di dislocazioni sono nulli.

### Considerazione per lo sviluppo del modello UN

La legge del 2023 è più direttamente coerente con l'interpretazione della pendenza sperimentale di Ray e Blank. Quella del 2025 introduce un'ipotesi differente: il numero di nuove bolle per unità di nuova linea dipende dal numero di bolle già esistenti per unità di linea. Questo accoppiamento tra coalescenza e nucleazione merita di essere valutato nel nuovo modello multi-size, in particolare se si vuole descrivere separatamente la formazione di nuove generazioni di bolle piccole e la crescita delle grandi.

La correlazione sperimentale riguarda comunque misure post-irraggiamento delle P1 nei carburi misti, non il numero di eventi di nucleazione misurato nel tempo. Non dimostra direttamente né una legge cinetica di nucleazione né la sua validità per le P2 o per UN. La maggiore coerenza con la pendenza non costituisce da sola una validazione del modello del 2023.

## Perché utilizzare la self-diffusivity dell'uranio anziché quella dell'azoto per la crescita delle bolle

Matthews et al. [5], §4.1, p. 24, identificano la diffusione dell'uranio come il processo limitante della self-diffusion di UN, rilevante per la crescita delle bolle sovrapressurizzate. Nel report scrivono:

> Since uranium diffusion is slower than nitrogen diffusion at all stoichiometries and temperatures, it remains as the rate limiting diffusivity for self-diffusion, a key parameter for bubble growth due to over-pressurization.

Pertanto, nell'intervallo di temperature e stechiometrie considerato:

$$
D_N>D_U.
$$

Il sottoreticolo dell'azoto riesce a riarrangiarsi più velocemente, mentre il trasporto dell'uranio costituisce il collo di bottiglia per la crescita delle bolle.

Inoltre, Schneider et al. [11], §3.2.3 (*Self- and fission gas diffusivities*), Fig. 5, confermano che la diffusione dell'uranio in UN è prevalentemente mediata da vacanze (*vacancy-mediated*). Gli autori precisano che a bassa temperatura possono intervenire altri difetti e che il ballistic mixing può dominare sulla diffusione termicamente attivata.

Queste considerazioni motivano la scelta modellistica già discussa nella sezione sulle diffusività di Matthews:

$$
\boxed{D_v^{eff}\simeq D_U^{self}}.
$$

Non stiamo dicendo che la mobilità della singola vacanza sia uguale alla self-diffusivity dell'uranio: quest'ultima comprende l'effetto delle concentrazioni e delle mobilità dei difetti responsabili del trasporto. Nel nostro modello essa viene impiegata come diffusività efficace per descrivere la crescita delle bolle mediata dallo scambio di vacanze; il termine atermico dovuto al ballistic mixing non viene aggiunto a tale legge di crescita, come già precisato nelle sezioni precedenti.

## Esistenza del termine atermico $D_3$ per U e N e distinzione rispetto alla diffusività efficace delle vacanze

Schneider et al. [10], §3.3, Eq. (2), pp. 5–6, calcolano mediante molecular dynamics il trasporto atermico indotto dalle cascate di spostamento e dagli effetti termici locali per tutte e tre le specie (U, N e Xe). Per un fission rate di

$$
\dot F=5\times10^{18}\ \mathrm{m^{-3}s^{-1}},
$$

ottengono:

| Specie | Diffusività atermica $D_3$ [m²/s] |
|---|---:|
| U | $2.48\times10^{-22}$ |
| N | $5.80\times10^{-22}$ |
| Xe | $9.27\times10^{-21}$ |

Assumendo la dipendenza lineare dal fission rate utilizzata dagli autori, dividendo ciascuna diffusività per $\dot F$ si ottengono le correlazioni:

$$
\boxed{D_{3,U}=4.96\times10^{-41}\dot F}
$$

$$
\boxed{D_{3,N}=1.16\times10^{-40}\dot F}
$$

$$
\boxed{D_{3,Xe}=1.854\times10^{-39}\dot F\simeq1.85\times10^{-39}\dot F}
$$

I coefficienti di proporzionalità sono espressi in m⁵ e le diffusività in m²/s. Schneider et al. [11] (2026) rappresentano infatti il contributo atermico anche nelle figure della diffusività dell'uranio (Fig. 5) e dell'azoto (Fig. 6), oltre che dello Xe (Fig. 7).

### Dobbiamo aggiungere $D_{3,U}$ alla diffusività efficace delle vacanze?

Rizk et al. [4], §3.1.1, p. 4, scrivono esplicitamente:

> $D_3$ is only applicable to atoms such as xenon and is not utilized for self defects.

Infatti, nella Tabella 2 di Rizk, il coefficiente $A_{03}$ per $V_U$ non è presente.

La distinzione fisica è importante: il ballistic mixing produce spostamenti atomici, ma questo non significa automaticamente che produca un flusso netto di vacanze verso una bolla sovrappressurizzata. La diffusività atermica di un atomo di uranio non è la diffusività di una vacanza di uranio, né dimostra da sola l'esistenza di un contributo equivalente alla crescita delle bolle guidata dalla differenza di pressione.

Per questo, coerentemente con la formulazione di Rizk e con la scelta modellistica già discussa, manteniamo il termine atermico per lo Xe, ma non aggiungiamo $D_{3,U}$ alla diffusività efficace utilizzata nella legge di crescita delle bolle. Si tratta di una scelta modellistica, non dell'affermazione che la diffusività atermica dell'uranio sia nulla. Un eventuale contributo diretto del ballistic mixing al trasporto netto di vacanze richiederebbe una giustificazione fisica specifica.

## Aggiornamento delle diffusività efficaci per la crescita delle bolle e correzione del refit di Rizk 2025 (30 novembre 2026)

### Scelta dei contributi alla diffusività efficace delle vacanze

La conclusione operativa delle considerazioni precedenti è che, per la legge di crescita delle bolle sovrapressurizzate, utilizziamo i contributi alla self-diffusivity dell'uranio termico ($D_{1,U}$) e irradiation-enhanced ($D_{2,U}$), ma **non** il contributo atermico dovuto al ballistic mixing ($D_{3,U}$):

$$
\boxed{D_v^{eff}(T,\dot F)\simeq D_{1,U}(T)+D_{2,U}(T,\dot F)}
$$

Questa è una closure efficace per il trasporto di vacanze nella legge di crescita, non un'identità con la mobilità della singola vacanza. Matthews [5], §4.1, p. 24, identifica la diffusione dell'U come limitante rispetto a quella dell'N; Schneider [11], §3.2.3, descrive il trasporto dell'U prevalentemente mediato da vacanze; Rizk [4], §3.1.1, p. 4, esclude esplicitamente $D_3$ per i self-defects. La scelta non implica che $D_{3,U}$ sia fisicamente nullo. Si distingue quindi la self-diffusivity atomica totale (che può comprendere anche $D_{3,U}$) dal coefficiente efficace impiegato nella crescita delle bolle.

Per lo Xe si mantiene invece $D_g\simeq D_{1,Xe}+D_{3,Xe}$, trascurando $D_{2,Xe}$ nella formulazione analitica; nella lookup di Matthews l'eventuale piccolo contributo residuo $D_{2,Xe}$ è già compreso e non va aggiunto separatamente.

Per quantificare l'importanza della distinzione, Schneider [10], §3.3, fornisce $D_{3,U}=4.96\times10^{-41}\dot F$. Alla fission-rate density di riferimento delle lookup di Matthews:

$$
\dot F_{ref}=10^{19}\ \mathrm{m^{-3}s^{-1}},\qquad
\boxed{D_{3,U}=4.96\times10^{-22}\ \mathrm{m^2/s}}
$$

$$
\log_{10}\left(D_{3,U}/(\mathrm{m^2/s})\right)\simeq-21.30.
$$

Nel grafico delle diffusività efficaci delle vacanze in funzione della temperatura, il termine sarebbe una linea orizzontale poco sotto $10^{-21}$ m²/s (grafico interno `Dv_con_D3_U.png`, senza incorporare l'immagine in questo documento). Supera ampiamente entrambe le correlazioni a bassa temperatura: per esempio a 900 K è circa $4.0\times10^4$ volte la lookup Matthews e $7.8\times10^3$ volte il nuovo refit Rizk, valutati entrambi a $10^{19}$ m$^{-3}$s$^{-1}$. Aggiungerlo introdurrebbe un plateau e modificherebbe drasticamente la cinetica a bassa temperatura. Il semplice confronto dei valori non giustifica tuttavia un flusso netto di vacanze guidato dalla sovrapressione: manteniamo quindi l'esclusione di $D_{3,U}$.

Per Matthews [5], Fig. 4.2(b), la curva iperstechiometrica digitalizzata ($y=10^{-6}$, 83 punti) contiene già i contributi mediati dai difetti termici e irradiation-enhanced:

$$
\boxed{D_v^{eff}(T) = D_U^{lookup}(T;\dot F_{ref}=10^{19},y=10^{-6})\simeq D_{1,U}+D_{2,U}}.
$$

Non si aggiungono altri termini $D_1$, $D_2$ o $D_3$ a questa lookup. La sua dipendenza dal fission rate rimane congelata al valore di riferimento e la separazione quantitativa tra $D_{1,U}$ e $D_{2,U}$ per questa composizione non è disponibile. La curva stechiometrica termica derivata dalla Eq. (4.1) di Matthews serve soltanto a costruire la diffusività al grain boundary, non a separare i contributi della lookup iperstechiometrica.

### Correzione del fission rate assunto nel refit storico delle vacanze Rizk

Rizk [4], §3.1.1, Eqs. (3)–(5) e Tabella 2, usa $D_v=D_1+D_2$, senza $D_3$ per i self-defects. Per il singolo termine irradiation-enhanced riportato per $V_U$ (nessun coefficiente cubico tabulato):

$$
D_1=D_{10}\exp[-Q_1/(k_BT)],\qquad
D_2=A_{02}\sqrt{\dot F}\exp\left[-\frac{B_{21}}{k_BT}-\frac{B_{22}}{(k_BT)^2}\right].
$$

I coefficienti tabulati per $V_U$ non riproducono la curva della Fig. 4 quando inseriti direttamente nell'Eq. (4): in particolare il prefattore $A_{02}$ e i segni di $B_{21}$ e $B_{22}$ determinano valori molto superiori. La curva è stata pertanto rifittata, non trattata come una misura sperimentale.

La Fig. 4 di Rizk non dichiara il fission rate nella didascalia. Dall'estrazione precedente del plateau Xe ($D_{3,Xe}^{plot}\simeq1.145\times10^{-19}$ m$^2$/s) e dal coefficiente originale $A_{03}=1.85\times10^{-39}$ si inferisce:

$$
\dot F_{plot}\simeq6.19\times10^{19}\ \mathrm{fissions\,m^{-3}\,s^{-1}}.
$$

Questa è una ricostruzione indiretta, condizionata alla validità del coefficiente atermico e all'ipotesi che il medesimo fission rate sia stato usato per la curva vacancy della figura; non è un valore dichiarato esplicitamente dagli autori. Secondo la ricostruzione e la correzione documentate nel riepilogo aggiornato, L3 storico aveva assunto $10^{19}$ nel refit: a parità di forma della curva, $A_{02}$ va diviso per $\sqrt{6.19}\simeq2.488$; $D_1$ resta invariato. Analogamente il vecchio prefattore Xe atermico di L3 era sovrastimato rispetto alla correlazione originale; nel multi-size con Matthews si usa già $1.85\times10^{-39}$.

### Coefficienti del nuovo refit delle vacanze

Il file `Rizk2025_Fig4_vacancy_digitized.csv` conserva 163 punti estratti dalla Fig. 4 di Rizk. Nel notebook `UN_L3_Rizk_Dv_Fref_corrected.ipynb` sono presenti tre varianti, `historical`, `normalized` (default del notebook) e `redigitized_full`. Il nuovo confronto usa **redigitized_full**, non la sola normalizzazione.

| Coefficiente | Tabella 2 Rizk | L3 storico | L3 normalizzato | Nuovo refit completo |
|---|---:|---:|---:|---:|
| $D_{10}$ [m²/s] | 1.35e-2 | 1.122978768506e-2 | 1.122978768506e-2 | 0.012360454536516016 |
| $Q_1$ [eV] | 5.66 | 5.596873538604 | 5.596873538604 | 5.626205703423396 |
| $A_{02}$ [m$^{7/2}$ s$^{-1/2}$] | 1.32e-19 | 7.805188680989e-28 | 3.13717e-28 (circa) | 6.304681500309537e-29 |
| $B_{21}$ [eV] | -0.62 | 0.9932675113163 | 0.9932675113163 | 0.6883459946011046 |
| $B_{22}$ [eV²] | -0.04 | 0.02082395503235 | 0.02082395503235 | 0.03656207711272754 |

Il fit completo è una ricostruzione numerica della curva pubblicata, non un'errata corrige ufficiale né una validazione indipendente della legge $\sqrt{\dot F}$. Per una variante Rizk coerente con il fattore GB originale, si può usare $D_v^{GB}=10^6D_1$ con i coefficienti termici della variante scelta; la correlazione GB di Matthews resta invece quella della Eq. (4.1).

### Confronto delle diffusività efficaci a identico fission rate

La didascalia della Fig. 4.2 di Matthews [5], p. 23, dichiara esplicitamente una densità di fissione costante pari a $10^{19}$ fissioni m$^{-3}$ s$^{-1}$. Il confronto seguente usa **esattamente due curve** a questo valore: la lookup U originale di 83 punti ($y=10^{-6}$) e il nuovo refit completo Rizk valutato a $10^{19}$, dopo essere stato ricostruito alla densità di fissione inferita di $6.19\times10^{19}$.

Grafico interno di riferimento: `Matthews_vs_Rizk2025_Dv_F1e19.png` (nome riportato nel riepilogo delle diffusività; immagine non incorporata).

| T [K] | Matthews [m²/s] | Rizk nuovo refit [m²/s] | Rizk/Matthews |
|---:|---:|---:|---:|
| 900 | 1.243e-26 | 6.386e-26 | 5.14 |
| 1200 | 8.283e-25 | 8.420e-24 | 10.17 |
| 1400 | 2.839e-24 | 1.228e-22 | 43.24 |
| 1600 | 8.402e-23 | 2.365e-20 | 281.54 |
| 1800 | 9.298e-21 | 2.185e-18 | 235.00 |
| 2000 | 3.959e-19 | 8.215e-17 | 207.51 |

La differenza rimane di oltre due ordini di grandezza alle alte temperature. Il nuovo fit non elimina quindi la differenza tra i due modelli. Nel modello Matthews, non è ancora disponibile una separazione affidabile fra $D_{1,U}$ e $D_{2,U}$ per $y=10^{-6}$, né la dipendenza dal fission rate della curva U. Non si può semplicemente sottrarre la componente termica stechiometrica della Eq. (4.1) e attribuire tutta la differenza all'irraggiamento. In particolare non si aggiunge il ballistic mixing di U alla legge di assorbimento delle vacanze: la diffusione atermica atomica non equivale alla mobilità di un difetto o a un flusso di vacanze guidato dalla pressione.

### Formulazione analitica aggiornata e stato di implementazione

Il nuovo refit completo delle vacanze (variante `redigitized_full`) si scrive, sostituendo i coefficienti della tabella precedente:

$$
\boxed{\begin{aligned}
D_v^{eff}(T,\dot F)={}&0.012360454536516016\exp\left(-\frac{5.626205703423396}{k_BT}\right)\\
&+6.304681500309537\times10^{-29}\sqrt{\dot F}\,\exp\left[-\frac{0.6883459946011046}{k_BT}-\frac{0.03656207711272754}{(k_BT)^2}\right].
\end{aligned}}
$$

Tutte le diffusività sono espresse in m²/s, $k_B$ in eV/K, $T$ in K e $\dot F$ in m$^{-3}$s$^{-1}$. Il nuovo refit completo modifica anche i coefficienti termici rispetto alla baseline storica; la sola variante `normalized` corregge invece soltanto $A_{02}$, lasciando invariata la forma del vecchio fit a parità di fission rate di riferimento corretto. Per lo Xe si mantiene la precedente correzione di $A_{03,Xe}$ al valore di Schneider [10] (o al suo arrotondamento in [4]).

Fonte interna dell'aggiornamento: `2026 Diffusivity UN various references - aggiornato (1).md`, aggiornato il 30/11/2026, §§1–5. I coefficienti e i valori del nuovo refit sono quelli documentati in quel file; i valori tabulati per Rizk sono stati anche ricontrollati per sostituzione numerica nella formula. Non sono state rifatte la digitalizzazione e la regressione in questa chat. Secondo tale riepilogo, il notebook multi-size `UN_multisize_solution_D_Matthews_Xe_FGR.ipynb` utilizza già la lookup Xe Matthews con $D_3$ analitico, ma mantiene le diffusività delle vacanze Rizk storiche; il nuovo refit delle vacanze non è ancora stato applicato alle simulazioni multi-size. La variante Matthews per le vacanze non è ancora stata adottata come baseline. L'aggiornamento di questo documento non modifica il notebook storico né costituisce una nuova calibrazione.

---

## Aggiornamento del 30/11/2026 — modello multi-size N10 con diffusività Matthews e nucleazione volumetrica sulle dislocazioni

Questa sezione documenta la configurazione operativa raggiunta al termine della giornata. Integra e, per lo stato di implementazione delle diffusività delle vacanze e del population balance, **supera le indicazioni preliminari delle sezioni precedenti**, che vengono conservate come storico delle decisioni. Il riferimento implementativo è il notebook autonomo `UN_multisize_N10_volume_nucleation.ipynb`, con i risultati di calibrazione `UN_fixedN_calibrated_scores.csv`, `UN_fixedN_calibrated_curves.csv` e la verifica `N10_volume_nucleation_verification.csv`. Le formulazioni di seguito sono state controllate nel notebook; i risultati numerici sono ripresi dai CSV già prodotti, non da nuove simulazioni eseguite durante la redazione di questa nota.

### 1. Diffusività adottate nella configurazione finale

La nuova baseline usa tutte e tre le diffusività di Matthews et al. [5]. Per Xe e U vengono mantenute le digitalizzazioni originali della Fig. 4.2 (rispettivamente 112 e 83 punti, curva $y=10^{-6}$), interpolate linearmente nelle coordinate $10^4/T$ e $\log_{10}D$, senza un nuovo fit di Arrhenius. Il fission rate delle lookup è quello esplicitamente dichiarato nella didascalia, $\dot F_0=10^{19}$ fissioni m$^{-3}$ s$^{-1}$.

**Xe nella matrice:**

$$
\boxed{D_g(T,\dot F)=D_{Xe}^{lookup}(T)+1.85\times10^{-39}\dot F.}
$$

La lookup rappresenta il contributo mediato dai difetti ($D_{1,Xe}+D_{2,Xe}\simeq D_{1,Xe}$); il plateau atermico è aggiunto analiticamente secondo Schneider [10] e Rizk [4]. Non si aggiunge un ulteriore $D_{2,Xe}$ alla lookup.

**Diffusività efficace delle vacanze nella matrice:** la self-diffusivity dell'uranio rappresenta il trasporto limitante per la crescita delle bolle (Matthews [5], §4.1, p. 24); non coincide con la mobilità di una singola vacanza. Si assume

$$
D_{1,U}^{ref}(T)=3.25\times10^{-4}\exp\left(-\frac{5.95}{k_BT}\right),
$$

$$
D_{2,U}^{eff,ref}(T)=D_U^{lookup}(T)-D_{1,U}^{ref}(T).
$$

Prendendo come ipotesi la dipendenza $\sqrt{\dot F}$ utilizzata da Rizk per la diffusione irradiation-enhanced, la correlazione implementata è

$$
\boxed{D_v(T,\dot F)=D_{1,U}^{ref}(T)+[D_U^{lookup}(T)-D_{1,U}^{ref}(T)]\sqrt{\frac{\dot F}{10^{19}}}.}
$$

Questa costruzione recupera la lookup esattamente a $\dot F=\dot F_0$. Il residuo è positivo nell'intervallo originale verificato. **È una nostra approssimazione**, non una separazione di $D_1$ e $D_2$ pubblicata da Matthews: il termine termico analitico si riferisce a UN stechiometrico, mentre la lookup è leggermente iperstechiometrica. Si attribuisce quindi al termine scalato anche l'eventuale differenza dovuta alla stechiometria. In particolare il limite $\dot F\to0$ restituisce la componente termica stechiometrica assunta, non necessariamente la self-diffusivity termica reale della composizione $y=10^{-6}$. Non si include $D_{3,U}$ nella crescita guidata dalla pressione, coerentemente con Rizk [4]. La dipendenza da $\sqrt{\dot F}$ rimane da verificare mediante dati Centipede/Schneider [11] a più fission rate.

**Diffusività efficace al grain boundary:**

$$
\boxed{D_v^{GB}=10^6D_{1,U}^{ref}=325\exp\left(-\frac{5.95}{k_BT}\right).}
$$

È la Eq. (4.1) di Matthews [5], per il GB assunto stechiometrico; non contiene il termine irradiation-enhanced. Le tre diffusività sono in m$^2$/s, $k_B$ in eV/K nelle leggi di Arrhenius. Le amplificazioni efficaci presso le dislocazioni sono $D_{g,d}=\alpha_g D_g$ e $D_{v,d}=\alpha_v D_v$; non alterano le diffusività nominali della matrice o del GB.

Sensitivity della $D_v$ ricostruita al fission rate (file `Matthews_Dv_fission_rate_sensitivity.csv` e `.png`):

| T [K] | $\dot F=10^{18}$ | $\dot F=10^{19}$ | $\dot F=6.19\times10^{19}$ | $\dot F=10^{20}$ |
|---:|---:|---:|---:|---:|
| 900 | 3.93e-27 | 1.24e-26 | 3.09e-26 | 3.93e-26 |
| 1200 | 2.62e-25 | 8.28e-25 | 2.06e-24 | 2.62e-24 |
| 1400 | 9.82e-25 | 2.84e-24 | 6.88e-24 | 8.71e-24 |
| 1600 | 6.69e-23 | 8.40e-23 | 1.21e-22 | 1.38e-22 |
| 1800 | 7.81e-21 | 9.30e-21 | 1.25e-20 | 1.40e-20 |
| 2000 | 3.51e-19 | 3.96e-19 | 4.94e-19 | 5.38e-19 |

La sensibilità è più forte nella regione in cui domina il residuo efficace $D_2$; tende a ridursi dove domina $D_1$. Con gli stessi parametri della vecchia soluzione D, il passaggio da Xe Matthews + vacanze L3 a tutte le diffusività Matthews ha ridotto lo swelling P2 di AP3.4 a 1600 K da circa 1.627% a 0.382%: occorreva quindi ricalibrare il modello, non semplicemente sostituire le correlazioni. Le diffusività Rizk rifittate nella sezione precedente restano un riferimento alternativo, **non** sono quelle attive in N10.

### 2. Struttura del population balance multi-size

Si mantiene il modello single-size per le bulk bubbles e per le grain-face bubbles; soltanto le dislocation bubbles sono suddivise in classi dimensionali. Il trasporto dello Xe nella matrice è rappresentato mediante la diffusione spettrale in un grano sferico di raggio $r_{gr}$, con bordo perfettamente assorbente. Per la classe $i$ delle dislocation bubbles si conservano separatamente $N_i$ [bolle/m$^3$], $q_{g,i}$ [atomi/m$^3$] e $q_{v,i}$ [vacanze/m$^3$], oltre alla distribuzione del gas sui modi spettrali.

Per ogni classe non vuota:

$$
n_{g,i}=\frac{q_{g,i}}{N_i},\qquad n_{v,i}=\frac{q_{v,i}}{N_i},\qquad
V_i=\Omega_{fg}n_{g,i}+\Omega n_{v,i},\qquad R_i=\left(\frac{3V_i}{4\pi}\right)^{1/3},
$$

con $\Omega=a^3/4$ volume del sito di U nella matrice e $\Omega_{fg}$ covolume dello Xe. Per bulk e dislocation bubbles si mantiene l'EOS a volume escluso di Rizk [4], Eq. (28), non Carnahan–Starling:

$$
p_i=\frac{k_BT n_{g,i}}{\Omega n_{v,i}},\qquad p_{eq,i}=\frac{2\gamma_b}{R_i}.
$$

Qui $k_B$ è in J/K e si assume sforzo idrostatico nullo nei casi simulati. Il raggio è ricavato dagli inventari effettivi della classe, non imposto uguale al centro nominale del bin. Per una generica popolazione si ricollocano le bolle nelle classi dopo crescita, restringimento e fusione, conservando gli inventari di gas e vacanze durante i trasferimenti.

#### 2.1 Trasporto spettrale del gas e trapping

Per la concentrazione di gas in soluzione nella matrice si considera schematicamente

$$
\frac{\partial c}{\partial t}=D_g\nabla^2c+Y\dot F-(g_b+\sum_i g_{d,i}+g_{n,d})c+b_bq_b+\sum_i b_iq_{g,i}-2\nu_b,
\qquad c(r_{gr},t)=0.
$$

I termini di scambio sono accoppiati ai bilanci delle popolazioni e trattati sui modi spettrali. In questa scrittura $c$ indica il campo locale; i coefficienti di nucleazione del solver sono invece valutati con la concentrazione media rappresentata $\bar c=\sum_m c_m$ (indicata semplicemente con $c$ nelle equazioni seguenti). Per produzione uniforme, i pesi e gli autovalori adottati nel codice sono

$$
w_m=\frac{6}{\pi^2m^2},\qquad \ell_m=D_g\left(\frac{m\pi}{r_{gr}}\right)^2,
\qquad \Delta q_{GB}=\Delta t\sum_m \ell_m c_m^{n+1}.
$$

La somma finita dei pesi è inferiore a uno; si conserva il gas effettivamente rappresentato dai modi e si esporta anche la normalizzazione alla produzione nominale $Y\dot F t$. Il coupling verso l'intergranulare è unidirezionale: il GB resta un sink perfetto per la diffusione nel grano.

Il coefficiente di trapping delle bulk bubbles nel codice contiene anche il raggio di cattura atomico $r_{lat}$:

$$
g_b=4\pi D_g(R_b+r_{lat})N_b,\qquad J_b=g_bc.
$$

Per le dislocazioni:

$$
\rho_{free}=\max\left(0,\rho_d-2\sum_iR_iN_i\right),\quad
\Gamma_d=(\pi\rho_d)^{-1/2},\quad r_c=Z_dr_d,\quad L_d=\ln(\Gamma_d/r_c)-3/5,
$$

$$
\boxed{g_{line}=\frac{2\pi\alpha_gD_g\rho_{free}}{L_d}},\qquad J_{line}=g_{line}c,
$$

$$
g_{direct,i}=4\pi\alpha_gD_g(R_i+r_{lat})N_i.
$$

I coefficienti $g$ sono in s$^{-1}$ e i flussi $J$ in atomi m$^{-3}$ s$^{-1}$. Il fattore $\alpha_g$ amplifica sia il trapping diretto sulle bolle sia quello sulla linea nuda, non il trapping bulk. La lunghezza libera resta quella della formulazione di Rizk generalizzata alle classi: non si corregge ulteriormente il termine sottratto per le intersezioni con più linee.

#### 2.2 Ripartizione geometrica del gas catturato sulla linea

Una bolla nata su una dislocazione può intersecarne altre se diventa sufficientemente grande. Si assume che il numero efficace di linee accessibili per una bolla di classe $i$ sia proporzionale a

$$
k_i=1+\pi\rho_dR_i^2.
$$

Il termine 1 rappresenta la linea su cui nasce la bolla, il secondo è una stima geometrica del numero di intersezioni aggiuntive per linee distribuite statisticamente. Si ripartisce il gas disponibile per la crescita con i pesi

$$
w_i^{line}=\frac{N_i k_i}{\sum_jN_jk_j},\qquad \sum_i w_i^{line}=1.
$$

Indicando con $g_{n,d}$ il coefficiente che riserva gas alla nucleazione (definito nella sezione 3):

$$
\boxed{g_{d,i}=g_{direct,i}+(g_{line}-g_{n,d})w_i^{line}.}
$$

Così una bolla grande può essere alimentata da più dislocazioni senza introdurre un esponente empirico del raggio. Si tratta comunque di una closure statistica (flusso equivalente per linea, nessuna topologia o pipe diffusion risolta). Se non esistono bolle, il gas della linea non riservato ai nuclei resta nella matrice. Nucleazione e crescita non devono consumare due volte gli stessi atomi.

#### 2.3 Re-solution e scambio di vacanze

Si mantiene il coefficiente di re-solution di Rizk [4], valutato nel codice con $R+r_{lat}$:

$$
b(R)=10^{-25}\dot F\left[2.64-2.02\exp\left(-\frac{2.61\times10^{-9}}{R+r_{lat}}\right)\right].
$$

Il gas emesso torna ai modi della matrice. Per la popolazione bulk il codice include la perdita di bolle associata alla re-solution, con aggiornamento semi-implicito coerente con

$$
\dot N_b=\nu_b-\frac{b_bN_b}{n_{g,b}-1}
$$

quando $n_{g,b}>1$. Nel population balance delle dislocazioni la re-solution agisce sull'inventario di gas; **non è presente un termine autonomo di distruzione di $N_i$ per re-solution**. Le variazioni numeriche delle dislocation bubbles derivano principalmente da nucleazione e fusione; lo spostamento tra classi può cambiare anche la densità osservabile senza cambiare quella totale.

Per lo scambio di vacanze, indicando con $N_{space}$ la densità totale della popolazione pertinente (bulk o dislocazioni), il solver usa la chiusura di tipo cella:

$$
\delta=\left(\frac{3}{4\pi N_{space}}\right)^{1/3},\quad \psi=R/\delta,\qquad
\zeta=\frac{10\psi(1+\psi^3)}{-\psi^6+5\psi^2-9\psi+5},
$$

$$
\boxed{\frac{dn_v}{dt}=\frac{2\pi D_v^{loc}\delta}{k_BT\zeta}(p-p_{eq}).}
$$

Si usa $D_v^{loc}=D_v$ per il bulk e $D_v^{loc}=\alpha_vD_v$ per tutte le classi delle dislocation bubbles. Le vacanze possono essere assorbite o emesse; la crescita è integrata mediante una soluzione quadratica positiva, congelando i coefficienti geometrici del passo e usando il gas aggiornato. Non è risolto un bilancio esplicito della popolazione mobile di vacanze o interstiziali nella matrice: la conservazione dei loro inventari durante la fusione non equivale alla conservazione globale delle vacanze del materiale. Alla prima formazione della popolazione bulk, il solver inizializza il contenuto di vacanze con la routine `seed` (pressione iniziale pari a circa un terzo di quella capillare), poi applica la legge di crescita.

### 3. Nucleazione continua — nuova formulazione volumetrica adottata il 30/11/2026

#### 3.1 Nucleazione omogenea nel bulk

La legge di Rizk [4] resta invariata:

$$
\boxed{\nu_b=8\pi f_nD_g\Omega_{fg}^{1/3}c^2.}
$$

Qui $f_n$ è adimensionale e $\Omega_{fg}^{1/3}$ è una lunghezza caratteristica di cattura, non il volume di una regione di nucleazione. Il rate è in bolle m$^{-3}$ s$^{-1}$; la corrispondente domanda di gas è $2\nu_b$. Il fattore 8$\pi$ è quello della correlazione di Rizk; in un'interpretazione mediante collisioni diffusionali tra due particelle identiche, la diffusività relativa, la distanza di cattura e il fattore di conteggio delle coppie devono essere trattati in modo coerente, senza aggiungere arbitrariamente un altro fattore 1/2 alla legge pubblicata.

#### 3.2 Formulazione precedente di N10 (cilindrica, basata sulla probabilità)

Nelle prime calibrazioni la nucleazione su dislocazione era

$$
P_{nuc}^{old}=f_{n,d}^{old}\Omega_{fg}c,\qquad
\nu_d^{old}=\frac12P_{nuc}^{old}g_{line}c.
$$

Il volume $\Omega_{fg}$ serviva a rendere la probabilità adimensionale; tuttavia non era motivato specificamente dalla geometria della dislocazione. Il fattore 1/2 convertiva la domanda di atomi di Xe in numero di dimeri. In questa versione $\alpha_g$ compariva nella nucleazione attraverso $g_{line}$.

#### 3.3 Nuova legge: nucleazione nella frazione di volume interessata dalle dislocazioni

**Considerazione personale:** utilizzare una legge della stessa forma della nucleazione bulk, limitata al volume di materiale vicino alle dislocazioni. Non amplificare direttamente la diffusività nella legge di nucleazione con $\alpha_g$: mantenere questo fattore esclusivamente nel trapping e lasciare che sia $f_{n,d}$ a rappresentare l'efficacia della nucleazione eterogenea.

La densità di dislocazioni è una lunghezza di linea per unità di volume ($\rho_d=L_{tot}/V_{fuel}$). Si definisce una regione cilindrica efficace di raggio $r_c=Z_dr_d=1.73$ nm attorno alla porzione libera della linea. Il volume per unità di volume di combustibile risulta

$$
\boxed{\phi_{d,free}=\pi r_c^2\rho_{free}.}
$$

Questa è una frazione geometrica approssimata (si trascurano sovrapposizioni fra cilindri); per N10 il massimo è $4.6876\times10^{-4}$, pari allo 0.04688% del volume del combustibile. Non si tratta del volume fisico del core delle dislocazioni misurato sperimentalmente: il raggio di cattura viene assunto come raggio della regione efficace di nucleazione.

**Formulazione finale adottata:**

$$
\boxed{\nu_d^{new}=8\pi f_{n,d}^{new}D_g\Omega_{fg}^{1/3}c^2\phi_{d,free}}
$$

$$
\boxed{\nu_d^{new}=8\pi^2 f_{n,d}^{new}D_g\Omega_{fg}^{1/3}c^2(Z_dr_d)^2\max\left(0,\rho_d-2\sum_iR_iN_i\right).}
$$

La nuova nucleazione contiene **$D_g$, non $\alpha_gD_g$**. Si mantiene una dipendenza quadratica dalla concentrazione di Xe, coerente con l'idea di formazione di un dimero. La concentrazione usata è quella della matrice; la concentrazione locale sulla linea non viene risolta. Il valore di $f_{n,d}$ è un fattore efficace adimensionale da calibrare, non direttamente la probabilità che un atomo catturato nuclea. La legge non è pubblicata da Rizk o Matthews: è una nuova proposta di chiusura geometrica del nostro modello.

La nucleazione bulk resta invariata, senza moltiplicarla per $1-\phi_{d,free}$; la correzione geometrica sarebbe inferiore allo 0.05% nelle condizioni di N10. Se si volesse imporre una partizione spaziale esatta delle regioni di nucleazione, andrebbe invece introdotta anche nella legge bulk e verificata separatamente.

#### 3.4 Competizione tra nucleazione e crescita e conservazione del gas

Ogni nuovo nucleo sulle dislocazioni contiene 2 atomi di Xe e 2 vacanze. Si riserva al canale di nucleazione una domanda di gas pari a $2\nu_d$. Definendo

$$
g_{n,d}=16\pi f_{n,d}^{new}D_g\Omega_{fg}^{1/3}\phi_{d,free}c,
$$

si ha $2\nu_d=g_{n,d}c$ e la frazione di gas catturato sulla linea che alimenta i nuclei è

$$
P_{nuc}^{new}=\frac{g_{n,d}}{g_{line}}=\frac{8\pi f_{n,d}^{new}\Omega_{fg}^{1/3}r_c^2L_d}{\alpha_g}c
$$

per linea libera non nulla. Si verifica $0\leq P_{nuc}^{new}\leq1$ e il solver interrompe l'esecuzione con una red flag se questa condizione non è soddisfatta. Per $\rho_{free}=0$ entrambi i flussi sono nulli. Il flusso residuo $(g_{line}-g_{n,d})c$ è distribuito alle bolle esistenti con i pesi geometrici del §2.2. L'implementazione discreta valuta $g_{n,d}$ con $c^n$ e usa il gas aggiornato implicitamente: $\Delta N_{nuc,d}=\Delta t\,g_{n,d}(c^n)c^{n+1}/2$. Per il bulk la domanda $2\nu_b(c^n)\Delta t$ è sottratta esplicitamente al gas; il time step è limitato per non consumare più del 10% del gas già in soluzione tramite questo termine. I nuclei sulle dislocazioni sono inseriti dopo il trasporto e le collisioni del passo.

#### 3.5 Equivalenza matematica con N10 precedente

Esplicitando il trapping cilindrico nella legge precedente si ottiene

$$
\nu_d^{old}=\frac{\pi f_{n,d}^{old}\Omega_{fg}\alpha_gD_g c^2\rho_{free}}{L_d}.
$$

Uguagliando i coefficienti delle due leggi, si ricava

$$
\boxed{f_{n,d}^{new}=\frac{f_{n,d}^{old}\alpha_g\Omega_{fg}^{2/3}}{8\pi r_c^2 L_d}.}
$$

Per N10, $L_d=3.23271$, il fattore di conversione è 0.00795024 e si passa da $f_{n,d}^{old}=1.010080039702\times10^{-4}$ a $f_{n,d}^{new}=8.030380100846\times10^{-7}$. **Non è una nuova calibrazione**: mantenendo fissi $\rho_d$, $\alpha_g$ e la geometria, la dipendenza della nucleazione da $D_g$, $c^2$ e $\rho_{free}$ è identica, come pure il coefficiente di sottrazione del gas al trapping. Variando $\rho_d$ (anche con il burnup) o $\alpha_g$ a parità di $f_{n,d}$, le due chiusure non sono più identiche. Questa differenza è proprio interessante per le prossime analisi fisiche. Il rapporto con il rate di nucleazione bulk nella nuova formulazione è

$$
\frac{\nu_d^{new}}{\nu_b}=\frac{f_{n,d}^{new}}{f_n}\phi_{d,free}.
$$

Il volume caratteristico compare soltanto nella frazione geometrica; non serve più introdurre il volume atomico di Xe come fattore di probabilità. La nuova scelta non dimostra comunque la concentrazione locale dello Xe o la reale estensione della regione di nucleazione.

### 4. Coalescenza multi-size e interazione bulk–dislocation

Si generalizza la coalescenza statistica 3D per impingement di Barani [3]. La frazione volumetrica e il fattore di packing per la popolazione dislocazionale sono

$$
\xi=\frac{4\pi}{3}\sum_iN_iR_i^3,\qquad \lambda=\frac{2-\xi}{2(1-\xi)^3}.
$$

Per due classi $i,j$, il volume di esclusione geometrica è $4\pi(R_i+R_j)^3/3$. La variazione positiva durante il passo di crescita, prima delle collisioni, dà il numero di eventi per volume:

$$
E_{ij}=\frac{\lambda N_iN_j}{1+\delta_{ij}}\frac{4\pi}{3}\left[(R_i^*+R_j^*)^3-(R_i+R_j)^3\right]_+,\qquad i\leq j.
$$

Qui $R^*$ indica i raggi dopo lo scambio di gas e vacanze; $[x]_+=\max(x,0)$. Nel limite differenziale il kernel vale $4\pi\lambda(R_i+R_j)^2[\dot R_i+\dot R_j]_+$. Si usa un aggiornamento simultaneo delle collisioni tra classi, dimezzando gli eventi diagonali per non contare due volte le coppie identiche. Ogni fusione toglie due genitori e aggiunge un prodotto, con

$$
n_g^{new}=n_{g,i}+n_{g,j},\qquad n_v^{new}=n_{v,i}+n_{v,j},\qquad R_{new}=(R_i^{*3}+R_j^{*3})^{1/3}.
$$

Si include anche l'impingement tra bulk bubbles e dislocation bubbles:

$$
E_{bi}=\frac{4\pi}{3}N_bN_i\left[(R_b^*+R_i^*)^3-(R_b+R_i)^3\right]_+.
$$

Non si applica $\lambda$ a questo kernel misto. Una bulk bubble catturata viene eliminata dalla popolazione bulk e i suoi inventari sono trasferiti alla bolla su dislocazione; la sola cattura di una bulk bubble non aumenta né riduce il numero di dislocation bubbles. Il solver usa una procedura batch che rappresenta il numero medio di bulk bubbles catturate con due esiti interi adiacenti, conservando gli inventari ma approssimando la dispersione effettiva dei singoli eventi. Non è inclusa la coalescenza bulk–bulk, né un kernel 1D lungo le dislocazioni, né migrazione delle bolle o Ostwald ripening. L'amplificazione arbitraria della coalescenza 3D (ad esempio x5) non è attiva nella configurazione N10.

### 5. Modulo intergranulare e gas partition/FGR

È stato recuperato il modulo grain-face di L3 (formulazione Rizk/Pastore), alimentandolo con gli incrementi di gas arrivato al bordo nei soli passi accettati del solver multi-size. La geometria lenticolare usa l'angolo $\theta$ e il fattore $f(\theta)=1-3\cos\theta/2+\cos^3\theta/2$:

$$
V_{gf}=\frac{4\pi}{3}R_{gf}^3 f(\theta)=\Omega_{fg}n_{g,gf}+\Omega n_{v,gf},\qquad A_{gf}=\pi R_{gf}^2\sin^2\theta,
$$

$$
F_c=N_{gf}A_{gf},\quad \kappa_{gf}=\frac{3}{2r_{gr}},\quad N_{gf}^{vol}=\kappa_{gf}N_{gf}.
$$

$N_{gf}$ è la densità areale. Per lo scambio di vacanze al GB:

$$
\zeta_{gf}=-\frac{(3-F_c)(1-F_c)+2\ln F_c}{4},\qquad
\frac{dn_{v,gf}}{dt}=\frac{2\pi D_v^{GB}\delta_{GB}}{k_BT\zeta_{gf}}(p_{gf}-p_{eq,gf}).
$$

Si conserva l'EOS di Rizk; si ammette l'emissione di vacanze. Prima della saturazione si usa la legge di coalescenza areale Pastore/White, e dopo saturazione la relazione di coverage costante in crescita:

$$
\frac{dN_{gf}}{dt}=-\frac{6N_{gf}^2}{3+4F_c}\frac{dA_{gf}}{dt}\quad(F_c<F_{c,sat}),\qquad
\frac{dN_{gf}}{dt}=-\frac{N_{gf}}{A_{gf}}\frac{dA_{gf}}{dt}\quad(F_c=F_{c,sat}).
$$

Il rilascio è nullo prima della saturazione; dopo l'interconnessione si rilascia il gas delle bolle perse, $\dot q_{rel}=-\kappa_{gf}n_{g,gf}\dot N_{gf}$. Il codice usa un predittore accoppiato 3x3 e una proiezione alla soglia $F_{c,sat}=0.5$; non crea nuove bolle in caso di restringimento dopo la saturazione. Il bilancio del GB è $q_{GB}=q_{gf}+q_{rel}$. La diffusività GB attiva è quella analitica di Matthews, non la precedente Rizk.

Il gas partition è rappresentato con cinque aree colorate piene (stacked area):

$$
q_{mat}+q_b+\sum_iq_{g,i}+q_{gf}+q_{rel}=q_{prod}^{rep}+q_{init},\qquad q_{init}=2N_{d,0}.
$$

Le frazioni sono normalizzate a $q_{prod}^{rep}+q_{init}$ e sommano al 100%. Per FGR si esportano $100q_{rel}/q_{prod}^{rep}$ e la versione normalizzata alla produzione nominale $100q_{rel}/(Y\dot Ft)$, utile per il confronto con L3. Gas to GB comprende gas trattenuto al grain face e gas rilasciato; non equivale al solo FGR. Il confronto con Rizk Fig. 9 resta diagnostico, non sperimentale.

### 6. Osservabili e impostazioni numeriche

Le misure P2 vengono confrontate con le sole bolle di diametro $\geq20$ nm. Definendo $I_{obs}=\{i:R_i\geq10\ \mathrm{nm}\}$:

$$
N_{obs}=\sum_{i\in I_{obs}}N_i,\qquad \bar R_{obs}=\frac{\sum_{i\in I_{obs}}N_iR_i}{N_{obs}},\qquad S_{obs}=\frac{4\pi}{3}\sum_{i\in I_{obs}}N_iR_i^3.
$$

Il codice esporta anche $N_{all}$, $\bar R_{all}$ e $S_{all}$ senza filtro e il coefficiente di variazione $CV=\sigma_R/\bar R$ della distribuzione completa. Lo swelling totale da gas include $S_{b}+S_{d,all}+S_{gf}$, con $S_{gf}=\kappa_{gf}N_{gf}V_{gf}$. I valori percentuali sono 100 volte le frazioni volumetriche. In generale il raggio medio aritmetico non può essere inserito nella formula single-size per ricavare lo swelling esatto della popolazione multi-size.

| Impostazione | Valore attivo |
|---|---:|
| Classi di raggio (logaritmiche) | 128 |
| Intervallo nominale dei bin | 0.25–2000 nm |
| Modi spettrali | 160 |
| Time step massimo | 3 h |
| Limite di perdita numerica per collisioni in un passo | 0.90 |
| T di simulazione | 900–1800 K, passo 50 K |
| Soglia osservabilità P2 | raggio 10 nm (diametro 20 nm) |

Il time step è adattativo per la fase iniziale, la nucleazione bulk e la coalescenza. La soglia 0.90 è una scelta numerica, non una proprietà fisica. Le bolle possono avere un raggio effettivo oltre l'ultimo bin; il limite nominale non tronca il volume. L'inizializzazione sulle dislocazioni usa una popolazione piccola ma non nulla per evitare che i primi nuclei ricevano quasi tutto il flusso sulla linea. Il valore $N_{d,0}$ non va calibrato sui dati sperimentali: deve rimanere fisso durante la ricerca fisica e sarà verificato insieme a modi, time step, numero e intervallo delle classi. La configurazione N10 inizializza ciascuna bolla con due Xe e due vacanze. Il gas iniziale viene incluso nel bilancio. La relazione storica $N_d(0)=K_d\rho_d$ non determina la popolazione iniziale effettiva del PB (la variabile $K_d$ rimane nella classe dei parametri ereditata da L3, ma non controlla il solver multi-size).

### 7. Parametri della soluzione N10 — configurazione finale con nucleazione volumetrica

**Cinque parametri fisici efficaci da calibrare**; $N_{d,0}$ è separato e fissato. I valori qui riportati sono quelli a precisione piena del notebook `UN_multisize_N10_volume_nucleation.ipynb` (cella `PARAMS`).

| Parametro | Valore attivo | Significato |
|---|---:|---|
| $f_n$ | 2.5102623185928568e-6 | Nucleazione omogenea bulk |
| $f_{n,d}^{new}$ | **8.0303801008456862e-7** | Nucleazione volumetrica su dislocazioni, senza $\alpha_g$ |
| $\rho_d$ [m$^{-2}$] | 4.9854835940740922e13 | Densità di linea costante |
| $\alpha_g$ | 10.0 | Amplificazione del trapping verso bolle e linea di dislocazione |
| $\alpha_v$ | 15.278237974746377 | Amplificazione della diffusività efficace delle vacanze per le bolle su dislocazione |
| $N_{d,0}$ [m$^{-3}$] (fisso) | 6.2425757680059992e16 | Inizializzazione numerica, non calibrato |

Il vecchio valore di $f_{n,d}$ (1.010080039702e-4) vale **solo per la legge cilindrica precedente**; non va riutilizzato nella nuova formula. N10 mantiene $\rho_d$ costante rispetto a tempo, temperatura e burnup. La correlazione di Ray e Blank [8] è stata esplorata in precedenti varianti, ma non è attiva in questa soluzione.

Principali costanti del notebook (le correlazioni di diffusività sono nel §1 di questo aggiornamento):

| Grandezza | Valore |
|---|---:|
| $Y$ (Xe/fissione) | 0.24 |
| $r_{gr}$ [m] | 6.0e-6 |
| $a$ [m] | 4.889e-10 |
| $\Omega$ [m$^3$] | $a^3/4$ |
| $\Omega_{fg}$ [m$^3$] | 8.5e-29 |
| $\gamma_b$ [J/m$^2$] | 1.11 |
| $r_{lat}$ [m] | 2.1e-10 |
| $r_d$ [m] | 3.46e-10 |
| $Z_d$ | 5 |
| $N_{gf,0}$ [m$^{-2}$] | 1.0e13 |
| $R_{gf,0}$ [m] | 2.42e-10 |
| $\theta_{gf}$ | 59° |
| $\delta_{GB}$ [m] | 4.0e-10 |
| $F_{c,sat}$ | 0.5 |

La durata di ciascun irraggiamento è $t_f=(BU_{\%}/100)(4/a^3)/\dot F$, con burnup in % FIMA. I quattro casi utilizzati per i confronti sono:

| Caso | Burnup [% FIMA] | $\dot F$ [m$^{-3}$ s$^{-1}$] |
|---|---:|---:|
| AP3.2 | 1.1 | 5.767844763153473e19 |
| AP3.8 | 1.1 | 6.863735268152632e19 |
| AP3.4 | 1.3 | 7.498198192099515e19 |
| ANP6 | 3.2 | 7.760680190110210e19 |

### 8. Calibrazioni effettuate e motivazione della scelta di N10

Il percorso della giornata ha compreso la calibrazione con il solo Xe Matthews, poi con tutte le diffusività Matthews e infine una ricerca mirata con $N_{d,0}$ fisso. L'ultima ricerca ha privilegiato valori più contenuti di $\alpha_g$, perché la buona soluzione M226 richiedeva $\alpha_g\simeq70.64$ e non abbiamo una conferma sperimentale di un'amplificazione così elevata. M114 era interessante per la minore amplificazione dello Xe, ma richiedeva $\alpha_v\simeq65.46$. Con la nuova ricerca si sono ottenute famiglie di soluzioni competitive anche con $\alpha_g=10$–30. L'archivio della ricerca è `UN_fixedN_search_archive.csv`.

La loss usa gli RMSE dei logaritmi naturali delle predizioni rispetto ai dati sperimentali, con uguale peso per swelling, raggio e densità numerica:

$$
e_X=\sqrt{\frac{1}{n_X}\sum_k\ln^2(X_{sim,k}/X_{exp,k})},\qquad \mathcal L=\sqrt{\frac{e_S^2+e_R^2+e_N^2}{3}}.
$$

Sono stati utilizzati i 39 punti di swelling dei quattro pin, 9 di raggio e 28 di number density di AP3.4, interpolando le curve simulate alle temperature sperimentali. Gas partition e FGR non entrano nella loss. Si riporta inoltre l'RMSE assoluto dello swelling in punti percentuali.

| Soluzione | $\alpha_g$ | $\alpha_v$ | RMSE swelling [pp] | Loss |
|---|---:|---:|---:|---:|
| L3 storico | 17 | 10 | 0.805 | 0.958 |
| D con Rizk | 23.68 | 0.507 | 1.033 | 0.628 |
| M226 (tutte D Matthews, vecchia nucleazione) | 70.64 | 15.58 | 0.692 | 0.459 |
| M114 (tutte D Matthews, vecchia nucleazione) | 12.65 | 65.46 | 0.855 | 0.467 |
| B10 (N iniziale fisso) | 10.00 | 45.67 | 0.807 | 0.469 |
| B20 (N iniziale fisso) | 19.89 | 20.65 | 0.681 | 0.410 |
| B28 (N iniziale fisso) | 27.73 | 14.01 | 0.645 | 0.402 |
| **N10** | **10.00** | **15.278** | **0.64325** | **0.39716** |
| N15 (N iniziale fisso) | 14.83 | 12.48 | 0.647 | 0.393 |

Per N10 i valori esatti degli errori sono $e_S=0.320876$, $e_R=0.136733$, $e_N=0.592927$. N10 è stato scelto per l'accordo con lo swelling e la microstruttura senza richiedere scaling factors eccessivi; non è il minimo assoluto della loss. Il basso $f_n$ e la densità di dislocazioni prossima al limite superiore esplorato sono aspetti da approfondire; non sono determinazioni sperimentali indipendenti. La gas partition differisce da L3, in particolare spostando più gas verso le dislocation bubbles ad alta T. Non va assunta corretta soltanto perché lo swelling è ben riprodotto.

### 9. Verifica della nuova nucleazione, risultati e grafici da conservare

La verifica numerica registrata in `N10_volume_nucleation_verification.csv` è stata confrontata con N10 in `UN_fixedN_calibrated_curves.csv`, usando 128 classi, 160 modi e time step massimo 3 h. Si ottiene:

| Caso | T [K] | Swelling P2 [%] | R osservabile [nm] | N osservabile [m$^{-3}$] | FGR [%] |
|---|---:|---:|---:|---:|---:|
| AP3.4 | 900 | 0.525723 | 51.8732 | 8.73427e18 | 0 |
| AP3.4 | 1600 | 2.338223 | 105.3196 | 3.89512e18 | 0 |
| AP3.4 | 1800 | 6.811537 | 328.2901 | 3.37489e17 | 0.510209 |
| ANP6 | 1600 | 4.951113 | 86.2793 | 1.53601e19 | 2.881522 |

Le differenze relative massime dei quattro punti fra vecchia e nuova formulazione sono circa $1.4\times10^{-15}$ sullo swelling, $1.5\times10^{-15}$ sul raggio, $3.6\times10^{-15}$ su N e $3.7\times10^{-15}$ sul FGR. Il residuo globale di conservazione del gas nei quattro ricalcoli è inferiore a $1.3\times10^{-15}$ (residuo normalizzato alla produzione rappresentata e gas iniziale). La griglia completa precedente di N10 comprende 76 simulazioni, ma **non è stata rieseguita integralmente con la nuova legge**: l'equivalenza analitica a parametri costanti e i quattro ricalcoli supportano il trasferimento dei risultati.

Gas partition a 1600 K (percentuali della quantità totale rappresentata):

| Caso | Matrix | Bulk | Dislocations | Grain face | Released |
|---|---:|---:|---:|---:|---:|
| AP3.4 | 0.906 | 27.717 | 65.809 | 5.569 | 0.000 |
| ANP6 | 0.413 | 61.616 | 31.437 | 3.652 | 2.882 |

I grafici di riferimento già generati per N10 sono nella cartella `N10_corrected_plots/`: `N10_swelling_zoom.png`, `N10_swelling_full.png`, `N10_R_N.png`, `N10_gas_partition_filled.png`, `N10_GB_FGR.png`, `N10_swelling_components.png` e `N10_results.csv`. Si mantengono sempre i punti sperimentali originali di L3 nei plot S, R e N, distinguendo AP3.2 e AP3.8. La gas partition va mostrata ad aree piene, con le cinque popolazioni impilate al 100%, non soltanto come linee separate. Le curve tratteggiate L3 di riferimento sono quelle storiche archiviate, non quelle del refit Rizk corretto. I nomi sono riferimenti agli artefatti della giornata; le immagini e i notebook non sono incorporati in questo Markdown.

### 10. Questioni ancora aperte / prossimi passi

- Mantenere $N_{d,0}$ fisso nelle prossime calibrazioni; successivamente verificare convergenza con classi, limite superiore dei raggi, modi, time step e inizializzazione. In particolare il bilancio del gas chiuso non dimostra da solo la convergenza della distribuzione o del FGR.
- Studiare la sensibilità della nuova legge volumetrica a $\rho_d$ e $\alpha_g$ separatamente: la riparametrizzazione precedente non rende equivalenti le leggi durante una nuova calibrazione o con $\rho_d(BU,T)$ variabile.
- Recuperare la dipendenza fisica da fission rate e stechiometria per $D_v$ Matthews, possibilmente con lookup Centipede a più fission rate, anziché assumere definitivamente la separazione termico/irradiation-enhanced utilizzata oggi.
- Risolvere la dipendenza ancora invertita dello swelling tra AP3.2 e AP3.8 a 1.1% FIMA e l'eccessiva crescita ad alta temperatura; verificare la pressione delle bolle, la gas partition e la distribuzione dimensionale con dati indipendenti.
- Motivare o migliorare la regione efficace di nucleazione cilindrica e la ripartizione statistica per intersezioni; in seguito studiare pipe diffusion esplicita, coalescenza lungo linea, migrazione e Ostwald ripening. Questi meccanismi non sono implementati nella baseline attuale.
- Per la densità di dislocazioni, approfondire la produzione durante l'irraggiamento e il recupero termico. La legge di Ray e Blank nei carburi non è automaticamente trasferibile all'UN. Mantenere distinti i dati P1 e P2 e i confronti separate-effects rispetto alla validazione integrale del FGR.

**Baseline da conservare:** `UN_multisize_N10_volume_nucleation.ipynb`. Tutte le diffusività Matthews attive, legge di nucleazione volumetrica senza amplificazione diretta $\alpha_g$, EOS di Rizk, PB delle dislocation bubbles, modulo intergranulare, cinque parametri calibrabili e $N_{d,0}$ fisso. La nuova formulazione è un progresso nella trasparenza delle ipotesi geometriche, non un'ulteriore conferma sperimentale di un meccanismo microscopico.

## Sorgenti di vacanze durante annealing out-of-pile: ruolo della rete di dislocazioni (4 dicembre 2026)

Anche in assenza di produzione di difetti per fissione, le bolle possono scambiare vacanze con la matrice. Possibili sorgenti o riserve sono grain boundaries, dislocazioni (tramite climb), superfici libere e porosità, e difetti residui del precedente irraggiamento, almeno durante il transitorio iniziale dell'annealing. La direzione netta dello scambio dipende dai potenziali chimici e dagli stati di sforzo; non tutti questi siti sono necessariamente sorgenti in ogni condizione. Le vacanze termiche all'equilibrio esistono anche senza irraggiamento.

White [13], §4.2 (*Selective inhibited growth*), p. 98, assume esplicitamente che la rete di dislocazioni possa emettere o assorbire vacanze e che il bilancio di scambio con le bolle regoli la concentrazione di vacanze. Nelle condizioni di forte vacancy starvation del suo modello per UO2 post-irradiation annealed, le bolle sovrapressurizzate assorbono vacanze e la disponibilità è limitata dalla rete di dislocazioni. Confrontando le Eqs. (7) e (8), White ottiene un fattore di attenuazione della cinetica efficace di assorbimento:

$$
\frac{Z_v\rho_d}{k_v^2},\qquad k_v^2=4\pi\bar R C_B+Z_v\rho_d,
$$

con $Z_v\rho_d$ sink strength dislocazionale e $C_B$ densità numerica delle bolle. Il fattore è piccolo quando la sink strength delle bolle prevale sulla capacità di scambio della rete. Questa è una chiusura del modello di White, non una misura diretta di pipe diffusivity.

**Considerazione per UN:** le dislocazioni possono quindi avere due ruoli fisicamente distinti: fornire un percorso di trasporto rapido (pipe diffusion) e fungere direttamente da sorgenti/sink di vacanze attraverso il dislocation climb. Il secondo ruolo non richiede necessariamente che ogni linea sia collegata al grain boundary. In L3 e N10 il fattore $\alpha_v$ modifica la diffusività efficace, senza risolvere esplicitamente il bilancio di emissione e assorbimento delle vacanze della rete. Un'estensione potrebbe distinguere mobilità, disponibilità e forza motrice dello scambio, evitando di interpretare automaticamente una maggiore densità di dislocazioni come una maggiore produzione netta di vacanze.

White tratta UO2 durante annealing fuori pila e propone una spiegazione modellistica della vacancy starvation; non dimostra quantitativamente lo stesso meccanismo in UN sotto irraggiamento. La lista generale delle sorgenti riportata sopra è una considerazione fisica, non una lista attribuita integralmente a White. Nessuna nuova simulazione è stata eseguita.

## Confronto tra White (2001) e Kashibe (1993): crescita delle bolle e disponibilità di vacanze (4 dicembre 2026)

Questa nota raccoglie considerazioni fisiche sulla crescita delle bolle intragranulari in UO₂ durante annealing post-irraggiamento, a partire dal confronto discusso in chat tra White [13] e Kashibe et al. [9]. I due lavori propongono interpretazioni differenti, associate a differenti osservazioni sperimentali.

| Fenomeno | White [13] (2001) | Kashibe et al. [9] (1993) |
|---|---|---|
| Assorbimento di vacanze | Sì | Sì |
| Coalescenza per migrazione | Non necessaria per spiegare i risultati discussi da White | Proposta per bolle fino a circa 50–60 nm di diametro |
| Ostwald ripening | Evidenze contrarie alla sua interpretazione dei risultati sperimentali | Proposto per bolle oltre circa 100 nm di diametro |
| Sorgenti di vacanze | Dislocazioni nel modello | Grain boundaries, superfici libere, sub-grain boundaries |

White osserva che la densità numerica della popolazione di bolle cresciute rimane approssimativamente costante durante l'annealing. Kashibe, invece, osserva una marcata diminuzione della densità numerica accompagnata dalla crescita delle bolle. Le interpretazioni sono quindi legate a risultati sperimentali differenti e non sono necessariamente contraddittorie. Non si può concludere che la migrazione delle bolle o l'Ostwald ripening siano universalmente assenti sulla base delle osservazioni di White, né che le soglie dimensionali proposte da Kashibe siano universali. I diametri indicati sono quelli riportati nel confronto fornito in chat, non una nuova verifica quantitativa dei paper.

Come già discusso nella sezione su Kashibe [9], Fig. 3 e discussione a p. 32, dopo 5 ore di annealing a 1800 °C (2073 K) il diametro medio delle bolle è circa 160 nm vicino al grain boundary e 47 nm al centro del grano. Gli autori attribuiscono questa differenza alla disponibilità di vacanze dalle sorgenti esterne, che favorisce il rilassamento della sovrapressione e il coarsening.

### Bilancio tra apporto e assorbimento di vacanze nel modello di White

White [13], §4.2, Eqs. (7)–(8), considera il bilancio tra la capacità della rete dislocazionale di fornire vacanze e la capacità delle bolle di assorbirle, nel regime in cui le dislocazioni sono sorgenti. Non si tratta, in questo regime, di due popolazioni che competono per assorbire le stesse vacanze. Le rispettive sink strengths, entrambe in m$^{-2}$, sono:

$$
\underbrace{Z_v\rho_d}_{\text{dislocazioni}},\qquad
\underbrace{4\pi\bar R N_b}_{\text{bolle}}.
$$

Qui $Z_v$ è il fattore di efficienza di cattura delle vacanze delle dislocazioni, $\rho_d$ la densità di linea, $\bar R$ il raggio medio e $N_b$ la densità numerica della popolazione di bolle considerata da White (indicata con $C_B$ nel suo lavoro; non necessariamente la popolazione bulk del nostro modello UN).

Il fattore di attenuazione già riportato nella nota precedente è

$$
\eta_v=\frac{Z_v\rho_d}{4\pi\bar R N_b+Z_v\rho_d}.
$$

Quando

$$
Z_v\rho_d\ll 4\pi\bar R N_b,
$$

si ha $\eta_v\ll1$: nel regime considerato da White, in cui la rete dislocazionale alimenta le bolle, si manifesta vacancy starvation e la crescita viene inibita rispetto al caso con disponibilità di vacanze non limitante. Le sink strengths quantificano la capacità di scambio diffusivo, non direttamente un rate di produzione di vacanze; il flusso effettivo dipende anche dalle concentrazioni e dalle forze motrici termodinamiche. Una dislocazione può essere sorgente o sink a seconda delle condizioni.

**Considerazione fisica:** non conta soltanto quanto velocemente diffondono le vacanze, ma anche quante vacanze sono effettivamente disponibili rispetto alla domanda delle bolle. Nel modello N10 il fattore $\alpha_v$ amplifica la diffusività efficace presso le dislocazioni, senza risolvere esplicitamente il bilancio delle vacanze mobili. Questa osservazione aiuta a distinguere mobilità e disponibilità dei difetti.

**Finalità della nota (indicazione dell'utente):** non è una cosa certa da implementare nel modello UN, è solo come fenomeno fisico per imparare, man mano vediamo cosa capiamo. Il confronto è raccolto per approfondire progressivamente la fisica della crescita delle bolle, non come proposta di implementazione già decisa o come prescrizione di modifica di N10/L3. I lavori riguardano UO₂ out-of-pile; non si assume che la chiusura di White sia direttamente trasferibile a UN in-pile. Il confronto è trascritto e contestualizzato a partire dagli screenshot forniti, senza riesaminare in questa sede i due lavori originali. Nessun codice, parametro o modello è stato modificato.

### Chiarimento del significato fisico del fattore di White — bilancio quasi stazionario

**Considerazione principale dell'utente:** la morale credo sia semplicemnte dislocazioni come sorgente di vacanze, tutto qui.

La sink strength indica la capacità di scambio diffusivo con un difetto, non il segno del flusso netto. Le dislocazioni possono emettere o assorbire vacanze mediante climb. La direzione dipende dalle concentrazioni di equilibrio locali (e quindi dalle forze motrici termodinamiche).

Per rendere esplicito il significato del fattore già riportato, si propone la seguente derivazione didattica semplificata delle Eqs. (5)–(8) di White [13], §4.2, p. 98, ripresa dal messaggio fornito dall'utente. Non è una trascrizione letterale delle equazioni originali. Considerando soltanto lo scambio con dislocazioni e bolle, senza produzione per irraggiamento, ricombinazione o ulteriori sorgenti/sink, il bilancio delle vacanze mobili è:

$$
\frac{dC_v}{dt}=\underbrace{D_v^{mob}Z_v\rho_d(C_{v,d}^{eq}-C_v)}_{\text{scambio con dislocazioni}}-\underbrace{D_v^{mob}4\pi\bar R N_b(C_v-C_{v,b}^{eq})}_{\text{scambio con bolle}}.
$$

$C_v$ è la concentrazione di vacanze mobili nella matrice; $C_{v,d}^{eq}$ e $C_{v,b}^{eq}$ sono le concentrazioni locali di equilibrio presso dislocazioni e bolle. Qui $D_v^{mob}$ è la diffusività delle vacanze mobili, assunta uguale per entrambi i termini di scambio, e non la self-diffusivity efficace dell'uranio utilizzata in L3/N10. Con concentrazioni in m$^{-3}$, ciascun termine è in m$^{-3}$s$^{-1}$.

- Se $C_{v,d}^{eq}>C_v>C_{v,b}^{eq}$, le dislocazioni emettono vacanze e le bolle le assorbono.
- Se $C_v>C_{v,d}^{eq}$ e $C_v>C_{v,b}^{eq}$, entrambe assorbono vacanze dalla matrice. In questo secondo caso si può parlare di competizione tra sink; senza altre sorgenti, tale situazione non può essere mantenuta in regime stazionario.

Nel primo caso, assumendo il bilancio quasi stazionario ($dC_v/dt\simeq0$), si ottiene:

$$
Z_v\rho_d(C_{v,d}^{eq}-C_v)=4\pi\bar R N_b(C_v-C_{v,b}^{eq}),
$$

$$
C_v=\frac{Z_v\rho_d C_{v,d}^{eq}+4\pi\bar R N_b C_{v,b}^{eq}}{Z_v\rho_d+4\pi\bar R N_b}.
$$

Sottraendo la concentrazione di equilibrio delle bolle:

$$
\boxed{C_v-C_{v,b}^{eq}=\underbrace{\frac{Z_v\rho_d}{Z_v\rho_d+4\pi\bar R N_b}}_{\eta_v}(C_{v,d}^{eq}-C_{v,b}^{eq}).}
$$

Il fattore adimensionale $\eta_v$ (indicato anche come $f_v$ nel messaggio) attenua la forza motrice diffusiva per l'assorbimento delle vacanze rispetto al caso ideale in cui la matrice rimanga alla concentrazione di equilibrio delle dislocazioni. Non rappresenta una riduzione della mobilità microscopica delle vacanze, anche se può essere incorporato matematicamente in un coefficiente efficace di crescita.

- Se $Z_v\rho_d\gg4\pi\bar R N_b$, allora $\eta_v\to1$ e $C_v\to C_{v,d}^{eq}$: la rete sostiene la disponibilità di vacanze.
- Se $Z_v\rho_d\ll4\pi\bar R N_b$, allora $\eta_v\to0$ e $C_v\to C_{v,b}^{eq}$: la forza motrice per la crescita di ciascuna bolla è ridotta (vacancy starvation).

Nel regime di vacancy starvation qui considerato, **le dislocazioni alimentano le bolle, non competono con esse per assorbire le vacanze**. Il confronto delle sink strengths da solo non determina il verso del flusso, né implica che le dislocazioni siano sorgenti inesauribili.

La morale da conservare è semplicemente che le dislocazioni possono essere sorgenti di vacanze, oltre a fungere da percorsi diffusivi. Questa nota serve a comprendere il fenomeno fisico in UO2 out-of-pile; non è una decisione di implementazione per UN. La derivazione è stata ricontrollata algebricamente a partire dal messaggio fornito, senza riesaminare in questa sede il PDF originale di White. Nessuna modifica a L3 o N10.

## Evoluzione della densità di dislocazioni al variare del fission rate — Djonovic et al. (2026) (4 dicembre 2026)

Djonovic, Barani, Bernachy-Barbe, Luzzi e Pizzocri [14] sviluppano un modello meccanicistico dell'evoluzione dei difetti e della densità di dislocazioni in UO₂ sotto irraggiamento, nel contesto della high-burnup restructuring. Il lavoro considera la produzione di difetti puntuali sotto irraggiamento, la loro ricombinazione e l'interazione con difetti estesi, l'evoluzione dei dislocation loops e la formazione della rete dislocazionale. È particolarmente interessante perché non limita la densità di dislocazioni a una correlazione empirica in funzione di temperatura e burnup.

Nelle schermate fornite viene riportata la Eq. (22):

$$
\rho_{tot}=\rho_d^{(0)}+2\pi R_l C_l.
$$

Il secondo termine rappresenta la lunghezza di linea associata a loop circolari di raggio medio $R_l$ [m] e concentrazione volumetrica $C_l$ [m$^{-3}$]; entrambi i termini hanno unità m$^{-2}$. La schermata riferisce inoltre una distinzione fra loop isolati e rete dislocazionale mediante un raggio critico. La numerazione dell'equazione e i dettagli di tale distinzione sono ripresi dal materiale fornito, non verificati direttamente nel testo integrale dell'articolo. In particolare, la densità totale non va identificata automaticamente con la densità di linea del network disponibile per la nucleazione o il trapping delle bolle in UN.

### Risultati e figure da ricordare

- Fig. 1(a): confronto tra predizioni e dati di Nogita e Une; Fig. 1(b): evoluzione della densità totale a diverse temperature, a $\dot F=10^{19}$ fissioni m$^{-3}$ s$^{-1}$. La densità cresce con il burnup, con incrementi progressivamente più piccoli.
- Fig. 2: a burnup fissato la densità totale diminuisce al crescere della temperatura; il recupero termico contrasta l'accumulo di difetti. Il modello è valutato nell'intervallo 100–1100 °C.
- **Fig. 3 e §3.3:** confronto delle predizioni a tre fission-rate density: $5\times10^{18}$ (a,b), $10^{19}$ (c,d) e $5\times10^{19}$ (e,f) fissioni m$^{-3}$ s$^{-1}$. A parità di temperatura e burnup, le curve cambiano al variare del fission rate; nei pannelli forniti la densità prevista aumenta passando da $10^{19}$ a $5\times10^{19}$.

La dipendenza deriva dal bilancio tra processi termicamente attivati e processi dipendenti dall'irraggiamento, tra cui produzione dei difetti e re-solution indotta dai frammenti di fissione. A parità di burnup finale, un fission rate maggiore comporta un tempo di irraggiamento minore; questo modifica la competizione fra accumulo e recupero dei difetti. L'effetto del fission rate nella Fig. 3 è una **predizione del modello**, non una misura sperimentale indipendente a tutti e tre i fission rate. Gli autori segnalano la necessità di ampliare il database di validazione a differenti condizioni di temperatura e fission rate.

### Collegamento con il nostro problema UN

**Considerazione personale (testo originale):** fission rate density vedi cambia la dislocation density evolution. e questo utile saperlo per il nostro problema del UN.

In L3 e N10 la densità di dislocazioni è mantenuta costante; questo esclude un possibile canale indiretto attraverso cui il fission rate può influenzare nucleazione, trapping e crescita delle bolle. I due casi AP3.2 e AP3.8, a 1.1% FIMA, hanno rispettivamente $\dot F=5.768\times10^{19}$ e $6.864\times10^{19}$ m$^{-3}$ s$^{-1}$ (rapporto circa 1.19). Sperimentalmente AP3.8 presenta swelling maggiore, mentre le baseline simulate non recuperano correttamente tale differenza. È quindi interessante approfondire una dipendenza del tipo

$$
\rho_d=\rho_d(T,BU,\dot F),
$$

senza assumere che la stessa relazione sia valida quantitativamente per UO₂ e UN. Una variazione della densità dislocazionale potrebbe modificare sia il trapping sulla linea sia il numero di nuclei e la distribuzione del gas fra le bolle; il segno risultante della variazione dello swelling non è deducibile dalla sola Fig. 3. I fission rate del nostro confronto differiscono inoltre molto meno rispetto a quelli esplorati nel paper. Il lavoro è dunque utile per comprendere il fenomeno fisico, non costituisce una decisione di implementazione né una dimostrazione della causa della discrepanza AP3.2/AP3.8. Nessuna modifica al codice e nessuna nuova simulazione.

Fonte: schermate fornite (Figg. 1–3) e anteprima indicizzata dell'articolo [14], inclusi §3.3 e §4.1. Il testo integrale non è stato riesaminato in questa sede perché l'apertura diretta della pagina non è riuscita; DOI, autori, titolo e contenuto dei paragrafi citati sono stati verificati tramite l'anteprima.



## Sopravvivenza delle bolle sotto irraggiamento: distruzione delle cavità e re-solution atomica (6 dicembre 2026)

Ronchi ed Elton [1], *Radiation re-solution of fission gas in uranium dioxide and carbide*, pp. 228–231 (in particolare abstract e introduzione a p. 228, §2 e Fig. 1), distinguono due fenomeni fisici: la reimplantazione di singoli atomi di gas nella matrice per collisioni con frammenti di fissione e atomi di rinculo, e la contrazione o distruzione delle cavità associata all'interazione con i fission spikes. Secondo gli autori, la sola re-solution atomica calcolata non è sufficientemente efficace per spiegare la distruzione delle bolle osservata sotto irraggiamento negli ossidi.

Gli autori propongono invece un meccanismo di rilassamento superficiale dell'onda d'urto generata dal passaggio del frammento di fissione, che provoca la contrazione di bolle e pori. Nel quadro interpretativo del lavoro, questo meccanismo è efficace negli ossidi ma non nei carburi, nei quali l'energia depositata dal frammento si disperde più rapidamente. Gli autori lo considerano una delle ragioni fondamentali della differenza tra le distribuzioni dimensionali delle bolle nei due materiali. Sottolineano però che la contrazione della cavità mediante questo meccanismo non comporta di per sé la rimozione degli atomi di gas dalla bolla: la vera re-solution atomica e la scomparsa o riduzione della cavità osservabile non sono fenomeni equivalenti. Per spiegare l'elevato rilascio diffusivo negli ossidi occorre quindi considerare anche altri processi.

**Considerazione da approfondire per UN:** non soltanto quanto velocemente crescono le bolle in UN rispetto all'UO₂, ma anche quanto efficacemente riescono a sopravvivere all'irraggiamento. La distribuzione dimensionale osservata è il risultato sia della formazione e della crescita delle bolle sia dei meccanismi che ne limitano la sopravvivenza. È utile distinguere la perdita di gas dalla perdita di volume della cavità e dalla perdita numerica della popolazione: un coefficiente di re-solution atomica non descrive automaticamente tutti e tre gli effetti. Questo si collega alla discussione iniziale del documento sulle differenze fra ossidi e carburi e sulla coalescenza.

Il meccanismo proposto da Ronchi ed Elton riguarda UO₂ e UC; il lavoro non dimostra che la sopravvivenza delle bolle in UN sia governata dallo stesso meccanismo né quantifica una differenza UN–UO₂. Si conserva questa osservazione per comprendere meglio la fisica dei combustibili, senza assumere che sia necessario implementare un nuovo termine di distruzione delle bolle in L3 o N10. Riferimento [1] già presente in bibliografia; il contenuto è stato ricontrollato nel testo delle pp. 228–231 del PDF locale, senza nuove simulazioni.

## Mobilità delle bolle e trasporto atomico del gas nei nitruri e carburi — Coquerelle e Walker (1980) (6 dicembre 2026)

Coquerelle e Walker [15], *Fission Gas Release and Microscopic Swelling in Highly Rated Advanced Fuels*, p. 50 (pagina 9 del PDF), discutono i meccanismi di trasporto del gas nei combustibili MX delle campagne DN1 e DN2:

- Le bolle nei nitruri e nei carburi crescono rapidamente fino a dimensioni per le quali la loro mobilità diventa estremamente bassa. Gli autori riportano che per bolle di dimensioni superiori a circa 100 Å (10 nm), gli spostamenti quadratici medi in tempi di interesse tecnologico sono trascurabili nelle condizioni discusse. Il valore è una scala dimensionale indicativa riportata dagli autori, non una soglia universale né una misura specifica della mobilità delle P2 su dislocazioni in UN.
- Durante l'irraggiamento, prodotti di fissione possono precipitare o segregare sulle superfici delle bolle grandi, ostacolandone la migrazione. Nel quadro interpretativo degli autori, rimane efficace il meccanismo lento di diffusione volumetrica; l'esempio quantitativo riportato a p. 50 riguarda il carburo misto, non il nitruro.
- Il gas nei pori è relativamente più ricco di Kr rispetto al bonded gas (Tab. II, p. 44; discussione a p. 50). Gli autori interpretano questo risultato come evidenza dell'importanza della diffusione atomica, poiché il Kr, più piccolo dello Xe, diffonde più rapidamente. La traslazione di bolle intere difficilmente spiegherebbe il frazionamento Xe/Kr osservato. Il bonded gas comprende gas in soluzione e in bolle fini; non è una misura separata delle popolazioni bulk e dislocazionali.
- Gli autori distinguono inoltre la migrazione delle bolle dal *bubble sweeping* dovuto alla migrazione di pori o bordi di grano (pp. 50–51). Quest'ultimo è riportato soprattutto per carburi e carbonitruri poveri di azoto; secondo gli autori, la migrazione delle bolle contribuisce poco al rilascio complessivo del gas.

**Considerazione fisica per UN:** la coalescenza per migrazione di bolle grandi non va assunta automaticamente come spiegazione della decrescita di $N_d$; la coalescenza per crescita a centri fissi è un meccanismo distinto e non viene esclusa da queste osservazioni. Si conserva questa nota per approfondire la fisica, non come decisione di implementazione o dimostrazione di una legge quantitativa per UN. Fonte primaria consultata: [15], Tab. II e pp. 50–51. Nessun cambiamento a L3 o N10.



## Confronto della re-solution in normal operation e delle dimensioni delle bolle in UO₂ e nitruro misto (6 dicembre 2026)

### Confronto dei coefficienti di re-solution

Per la normal operation in UO₂ si prende come riferimento Pizzocri et al. (2018) [16], anziché Barani et al. (2020) [3], dedicato anche al coarsening durante i transitori. La legge di re-solution eterogenea adottata per UO₂ (Turnbull) è:

$$
b_{UO_2}=2\pi\mu_{ff}(R+R_{ff})^2\dot F,
$$

con $\mu_{ff}=6\,\mu\mathrm{m}$ (range del frammento di fissione) e $R_{ff}=1\,\mathrm{nm}$ (raggio di influenza della traccia). $R$ è il raggio della bolla. Per il modello UN di Rizk et al. (2025) [4] si ha invece:

$$
b_{UN}=10^{-25}\dot F\left[2.64-2.02\exp\left(-\frac{2.61\times10^{-9}}{R}\right)\right],
$$

con $R$ espresso in metri e $\dot F$ in fissioni m$^{-3}$ s$^{-1}$. A parità di fission rate, $\dot F=10^{19}$ fissioni m$^{-3}$ s$^{-1}$:

| R [nm] | $b_{UO_2}$ [s$^{-1}$] | $b_{UN}$ [s$^{-1}$] | $b_{UO_2}/b_{UN}$ |
|---:|---:|---:|---:|
| 0.5 | 8.482e-4 | 2.629e-6 | 323 |
| 1.0 | 1.508e-3 | 2.491e-6 | 605 |
| 2.0 | 3.393e-3 | 2.092e-6 | 1622 |

I valori sono ricalcolati dalle formule (il rapporto a 2 nm riportato nella schermata era 1623, per arrotondamento). Il rapporto cresce con il raggio: la legge eterogenea per UO₂ aumenta con $R$, mentre quella per UN diminuisce. Poiché entrambe sono lineari in $\dot F$, il rapporto a parità di raggio non dipende dal fission rate comune.

La distinzione fisica è importante: nel modello eterogeneo di Pizzocri [16] un evento di re-solution elimina l'intera bolla e trasferisce il suo gas alla matrice; nel modello di Rizk [4] la re-solution rappresenta invece l'espulsione di singoli atomi di gas. In entrambi i modelli il termine di perdita dell'inventario complessivo di gas nelle bolle è proporzionale a $bm$ (con $m$ inventario di gas nelle bolle), per cui il confronto dei coefficienti è significativo come confronto del tasso relativo di perdita di gas a parità di inventario. Non equivale però a confrontare due frequenze di distruzione delle cavità o di perdita della densità numerica delle bolle. Per il trapping diffusivo si ritrova la legge di Ham, $g=4\pi D_g RN$, per una popolazione di bolle sferiche.

### Riepilogo del confronto sperimentale

| Grandezza | UO₂ | (U,Pu)N | UO₂ |
|---|---|---|---|
| Riferimento | Baker 1977 [17] | Ronchi 1978 [7] | Barani 2020 [3] |
| Irraggiamento | Base irradiation | Base irradiation | Power ramp |
| BU [% FIMA] | ≈1 | 1.3 | ≈1–2.2 |
| T [K] | 1273–2073 | 1040–1723 | Picco ≈2080 nel caso 4005-A |
| R [nm] | 0.55–1.25 | 53–175 | 19–190 |
| Swelling [%] | 0.06–0.31 | 1.1–3.9 | 0.1–6.5 |

La tabella riprende i valori delle schermate fornite, senza nuova digitalizzazione o verifica puntuale dei singoli dati sperimentali nei tre articoli. I valori per Ronchi riguardano il nitruro misto (U,Pu)N, non UN puro. I tre intervalli non costituiscono un confronto controllato a condizioni identiche e non necessariamente rappresentano la stessa popolazione di bolle o la stessa definizione di swelling. In particolare i dati dopo power ramp non sono direttamente assimilabili alla base irradiation.

**Considerazione fisica da approfondire:** la re-solution è un candidato interessante per comprendere la differenza tra UN e UO₂. Nelle rispettive formulazioni, per bolle nanometriche i coefficienti differiscono di circa tre ordini di grandezza (fattori circa 300–1600 nell'intervallo confrontato), mentre le diffusività dello Xe discusse nel confronto precedente sono molto più vicine in alcune condizioni. Questa è una differenza fra correlazioni modellistiche, non una misura sperimentale diretta del rapporto fra le re-solution nei due materiali, né una dimostrazione che la re-solution sia l'unica causa delle differenze dimensionali. Si collega alla discussione precedente sulla sopravvivenza delle bolle sotto irraggiamento, distinguendo distruzione della cavità e re-solution atomica. L'obiettivo è comprendere il fenomeno fisico, senza assumere che sia necessario modificare L3 o N10.

Fonti: schermate fornite; coefficienti numericamente ricalcolati; metadati bibliografici di [16] e [17] verificati. Il PDF di [16] è accessibile come testo indicizzato, ma il rendering delle pagine non è riuscito; i range sperimentali sono conservati come confronto preliminare. Nessuna modifica al codice.

## Domanda aperta: ristrutturazione del combustibile UN ed effetti sulle bolle e sullo swelling

Coquerelle e Walker (1980) [15], pp. 45–47, Figg. 2–3, mostrano come la microstruttura e la porosità dei combustibili MX cambino durante l'irraggiamento, distinguendo zone caratterizzate da differenti processi di ristrutturazione. Le osservazioni sui nitruri riguardano il nitruro misto (U,Pu)N. Si osservano, in particolare, crescita dei grani ed evoluzione della porosità intergranulare.

**Domanda di ricerca da approfondire: nel combustibile UN, anche a basso burnup e durante la normale irradiazione (senza power ramp), avviene una ristrutturazione dei grani o della porosità? Se sì, in quali condizioni di temperatura, burnup e fission rate, e come questa ristrutturazione modifica le dimensioni, la densità numerica e la distribuzione delle bolle di gas di fissione e, di conseguenza, lo swelling?**

La domanda nasce anche dal confronto con UO₂: rimane da chiarire se nell'ossido, a basso burnup, senza power ramp e senza ristrutturazione dei grani, si osservino bolle intragranulari con raggio medio dell'ordine di 100 nm. La crescita associata alla ristrutturazione è un possibile meccanismo aggiuntivo, non necessariamente l'unico. Occorre distinguere la crescita dei grani, l'evoluzione dei pori di fabbricazione e delle cavità intergranulari dalla crescita delle bolle intragranulari; non attribuire automaticamente alla ristrutturazione le grandi bolle osservate da Ronchi [7].

Si tratta esclusivamente di una domanda aperta per comprendere meglio la fisica e interpretare i dati sperimentali, non di una proposta di implementazione in L3 o N10. Il confronto con gli studi su UO₂ citati nella schermata (Noirot e Dowek) resta da approfondire; non sono qui introdotti nuovi risultati bibliografici non verificati.

## AP3 (DN1): correzione della normalizzazione volumetrica del fission rate e della densità atomica (6 dicembre 2026)

### Dati sperimentali e convenzioni di volume

Ronchi e Sari (1975) [18], §2 e Tab. 1, p. 141, riportano per il nitruro misto $(U_{0.8}Pu_{0.2})N$ della campagna DN1 il parametro reticolare $a=4.8904$ Å, la porosità iniziale media $P_0=0.15$ (85% TD) e il diametro del pellet $d_f=8.30$ mm. La lunghezza del fuel stack è 475 mm. La durata riportata è 57 full power days (1368 h equivalenti a piena potenza); la tabella indica un burnup massimo di 1.3% FIMA. AP3.2, AP3.4 e AP3.8 sono sezioni dello stesso pin: non vi è evidenza di durate di irraggiamento differenti. Il tempo cronologico, comprendente gli shutdown, non coincide necessariamente con i full power days.

Il modello storico L3 utilizza $a=4.889$ Å e $N_{HM}=4/a^3$, cioè la densità atomica del materiale compatto, mentre ricava la fission rate density dalla potenza lineare dividendo per l'intera area geometrica del pellet. Questa combinazione mescola due riferimenti volumetrici. La stessa verifica di coerenza va applicata a N10.

Per la struttura rock-salt (quattro atomi di metallo pesante per cella convenzionale):

$$
N_{HM}^{solid}=\frac{4}{a^3}=3.420006\times10^{28}\ \mathrm{m^{-3}},
\qquad
N_{HM}^{pellet}=(1-P_0)N_{HM}^{solid}=2.907005\times10^{28}\ \mathrm{m^{-3}}.
$$

Il precedente parametro reticolare dava $3.422945\times10^{28}$ m$^{-3}$, con una differenza di circa 0.086%; l'effetto della porosità è invece significativo.

Con $A_f=\pi(d_f/2)^2$ ed energia per fissione assunta $E_f=200$ MeV, le due convenzioni sono:

$$
\dot F_{pellet}=\frac{q'}{E_f A_f},\qquad
\dot F_{solid}=\frac{q'}{E_f A_f(1-P_0)}=\frac{\dot F_{pellet}}{0.85}.
$$

La prima è riferita al volume geometrico totale del pellet (pori inclusi); la seconda al volume iniziale di materiale solido. La seconda è maggiore del 17.65%. Si tratta di una normalizzazione iniziale omogeneizzata, non di una misura della fission rate density locale o di un modello dell'evoluzione della porosità durante l'irraggiamento.

### Ricalcolo per le sezioni AP3

Le potenze lineari e i burnup locali sono quelli di Ronchi et al. (1978) [7], Tab. 1, p. 197. Per AP3.8 si riporta anche il valore alternativo di Coquerelle e Walker (1980) [15], Fig. 7, p. 50 (115 kW/m invece di 119 kW/m).

| Sezione | BU [% FIMA] | $q'$ [kW/m] | $\dot F_{pellet}$ [10$^{19}$ m$^{-3}$ s$^{-1}$] | $\dot F_{solid}$ [10$^{19}$ m$^{-3}$ s$^{-1}$] | Tempo storico [h] | Tempo coerente [h] | BU atteso a 1368 h [% FIMA] |
|---|---:|---:|---:|---:|---:|---:|---:|
| AP3.2 | 1.1 | 100 | 5.768 | 6.786 | 1813 | 1540 | 0.977 |
| AP3.4 | 1.3 | 130 | 7.498 | 8.821 | 1648 | 1400 | 1.270 |
| AP3.8 | 1.1 | 119 | 6.864 | 8.075 | 1524 | 1294 | 1.163 |
| AP3.8 (valore alternativo [15]) | 1.1 | 115 | 6.633 | 7.804 | — | 1339 | 1.124 |

I tempi sono calcolati assumendo un fission rate costante rappresentativo della potenza riportata e usando BU come frazione (1.1% = 0.011):

$$
t=\frac{BU\,N_{HM}^{solid}}{\dot F_{solid}}=\frac{BU\,N_{HM}^{pellet}}{\dot F_{pellet}}.
$$

La correzione avvicina le durate calcolate ai 57 FPD sperimentali, in particolare AP3.4 e AP3.8 se si usa la potenza di [15]. Non elimina la discrepanza fra AP3.2 e AP3.8, perché il rapporto fra le rispettive potenze rimane 1.19 (oppure 1.15 usando [15]). Se invece si impongono i BU locali e 1368 h, i fission rate equivalenti nel solido sono $7.639\times10^{19}$ m$^{-3}$ s$^{-1}$ per entrambe AP3.2 e AP3.8, e $9.028\times10^{19}$ m$^{-3}$ s$^{-1}$ per AP3.4. Sono valori ricostruiti, non misure indipendenti.

### Implicazioni per L3 e N10 e domanda ancora aperta

Per un modello locale riferito al volume di materiale solido, la convenzione proposta è utilizzare il parametro reticolare sperimentale, mantenere $N_{HM}=4/a^3$ e convertire il fission rate da potenza lineare dividendo per $1-P_0$. Non ridurre simultaneamente $N_{HM}$ del 15% e aumentare $\dot F$ del 17.65%: si conterebbe due volte la porosità nel calcolo del BU. Prima di applicare la modifica occorre verificare la convenzione di volume di tutti gli inventari, dello swelling, delle correlazioni di diffusività e della re-solution; in particolare $D_2$, $D_3$, $b$ e la produzione di Xe dipendono da $\dot F$. La correzione è specifica di AP3; non estenderla automaticamente ad ANP6 senza verificarne la densità iniziale.

**Domanda ancora aperta:** come sono stati determinati i burnup e le potenze locali della campagna DN1? Sono le potenze medie temporali, nominali o riferite a una fase particolare? Se AP3.2 e AP3.8 hanno condiviso la stessa durata, la stessa densità atomica iniziale e il medesimo BU finale, l'integrale temporale del fission rate (riferito allo stesso volume iniziale) deve essere lo stesso. La diversa potenza tabulata non dimostra da sola una differenza del fission rate medio. Il documento originale di Richter et al. (1974), *Preparation of High-Performance Non-Oxide Fuels: First Results of Fast Flux Experiment DN-1*, IAEA STI/PUB/346, vol. I, pp. 71–84, resta da recuperare. Non attribuire ancora la differenza di swelling delle sezioni a una sensitivity fisica al fission rate isolata sperimentalmente.

Nessuna modifica ai notebook o nuova calibrazione: si registrano i dati sperimentali e i calcoli di coerenza, assumendo 200 MeV/fissione e porosità iniziale del 15%.

## Ronchi (1979): precedente storico del modello multisize con nucleazione continua

Ronchi [19], *Physical processes and mechanisms related to fission gas swelling in MX-type nuclear fuels*, §3.2–3.3, in particolare Figg. 7–9, pp. 66–67, propone un trattamento di popolazioni di bolle che nascono in tempi differenti durante l'irraggiamento, crescono e interagiscono. È un precedente concettualmente molto vicino all'idea che ha motivato il nostro modello multisize N10 con nucleazione continua, anziché imporre una sola popolazione inizialmente nucleata (one-off).

| Bassa temperatura | Alta temperatura |
|---|---|
| Mobilità delle bolle ridotta. | Le piccole bolle hanno maggiore mobilità. |
| Si formano nuove popolazioni in successivi intervalli temporali. | Le nuove bolle vengono rapidamente catturate dalle popolazioni precedenti. |
| La distribuzione evolve lentamente. | Una popolazione stabile dominante controlla la cinetica del gas. |
| Il regime stazionario può richiedere tempi molto lunghi. | Il regime stazionario viene raggiunto più rapidamente. |

Nella Fig. 7 Ronchi calcola l'evoluzione temporale della concentrazione delle bolle e del gas in soluzione per un carburo misto (MC) a 200 W/g. La Fig. 8 rappresenta il caso di cinetica rapida, in cui la prima popolazione stabilizzata mantiene una concentrazione pressoché costante e assorbe le nuove bolle; le popolazioni transitorie continuano a essere rigenerate. La Fig. 9 rappresenta invece la cinetica lenta, per cui occorre ripetere il processo di nucleazione–coalescenza–crescita a intervalli successivi, introducendo popolazioni $j$ con densità numerica $N_j$, inventario di gas e dimensione caratteristica propri.

La coalescenza viene modellata attraverso la sovrapposizione dei *capture volumes* delle diverse popolazioni: le bolle appena nucleate, generalmente più mobili, possono migrare e venire incorporate nelle popolazioni più vecchie. Le popolazioni nate più tardi possono progressivamente diventare trascurabili ed essere eliminate dal sistema di equazioni. In §3.3(b), pp. 67–68, Ronchi osserva anche che una diminuzione della temperatura può permettere la formazione di nuove popolazioni stabili, poiché le nuove bolle non sono più sufficientemente mobili per raggiungere quelle preesistenti.

**Commento per la nostra ricerca:** Ronchi aveva già proposto un'idea simile al nostro modello multisize: nucleazione durante l'irraggiamento, coesistenza di popolazioni nate in momenti diversi, crescita e interazione tra bolle vecchie e nuove, con un'evoluzione dipendente dalla temperatura. Questo è un riferimento teorico utile per motivare la direzione del lavoro N10. Non si tratta però dello stesso modello matematico: Ronchi usa popolazioni statistiche (distribuzioni lognormali, §3.2), con coalescenza associata alla migrazione e ai volumi di cattura, mentre N10 segue classi/coorti di bolle con proprie equazioni di evoluzione. Le Figg. 7–9 e l'esempio di MC non costituiscono una validazione quantitativa della legge di nucleazione sulle dislocazioni in UN. Resta da verificare quali di questi meccanismi siano rilevanti nelle condizioni sperimentali del nitruro misto AP3.


## Dati sperimentali sulla gas partition nei nitruri misti e sul rilascio locale di Xe (7 dicembre 2026)

I lavori di Ronchi et al. [7], Coquerelle e Walker [15] e Ronchi e Walker [20] forniscono informazioni complementari sulla distribuzione del gas di fissione. Occorre distinguere le frazioni riferite al gas prodotto da quelle riferite al solo gas trattenuto, e le misure dirette da quelle ricostruite mediante ipotesi sulla pressione delle bolle o correzioni dell'EPMA. Tutti i risultati qui raccolti riguardano nitruri misti (U,Pu)N, non UN puro.

### Ronchi et al. (1978) [7] — Gas nelle grandi bolle intragranulari di AP3

Nella §6.1, p. 199, gli autori stimano che le bolle osservate nel nitruro AP3 a basso burnup contengano circa il **10–20% del gas totale prodotto**, con pressioni stimate di 60–200 atm, assumendo equilibrio meccanico con la matrice. Si tratta di una stima derivata dalle distribuzioni dimensionali osservate, non di una misura indipendente della pressione o dell'inventario di gas nelle P2. Il confronto con la popolazione dislocazionale di L3/N10 è quindi indicativo: occorre applicare una soglia di osservabilità coerente e ricordare che non è dimostrata l'associazione di ogni bolla osservata a una dislocazione.

### Coquerelle e Walker (1980) [15] — Separazione sperimentale tra gas nei pori e bonded gas

La Tab. II, p. 44, riporta i risultati di gas chromatography per la sezione **ANP/3.2**, nitruro misto Na-bonded (non la sezione ANP6 utilizzata per il confronto di swelling nella tesi). Gli autori liberano il gas trattenuto in due stadi: macinazione del combustibile fino a una polvere fine, quindi dissoluzione in acido nitrico, raccogliendo e analizzando Xe e Kr in ciascuno stadio. La distinzione è operativa: *gas in pores* e *bonded gas*, quest'ultimo comprendente il gas in soluzione e nelle bolle. Nella nota a p. 50 gli autori distinguono le bolle di diametro inferiore a 1 µm, formate durante l'irraggiamento, dai pori di diametro superiore a 1 µm, in parte già presenti dopo la fabbricazione. Non si tratta di una separazione diretta tra bulk, dislocation e grain-face bubbles.

| Inventario (Tab. II) | Xe [mm³/g fuel] | Kr [mm³/g fuel] |
|---|---:|---:|
| Gas in pores | 126.7 | 20.98 |
| Bonded gas | 395.1 | 55.56 |
| Totale trattenuto (somma) | 521.8 | 76.54 |

Normalizzando ciascun inventario al totale trattenuto della stessa specie si ottiene:

| Inventario | Xe trattenuto [%] | Kr trattenuto [%] |
|---|---:|---:|
| Gas in pores | 24.28 | 27.41 |
| Bonded gas | 75.72 | 72.59 |

Le percentuali sono ricalcolate dai valori della tabella, **non sono percentuali del gas prodotto**. Per esempio, la frazione di Xe nei pori è $126.7/(126.7+395.1)=0.2428$. La tabella non fornisce da sola il FGR di questa sezione. Il gas nei pori è relativamente più ricco di Kr rispetto al bonded gas, coerentemente con l'interpretazione di [15] dell'importanza del trasporto atomico e della diffusione più rapida del Kr. La porosità è dunque anche un inventario di gas trattenuto, non soltanto un percorso di rilascio.

### Coquerelle e Walker (1980) [15] — Profilo radiale del rilascio di Xe in AP3

La Fig. 7, p. 50, riporta il profilo EPMA nel nitruro misto He-bonded del pin AP3 (sezione associata ad AP3.8 nella nostra ricostruzione delle condizioni sperimentali: 1.1 at.% burnup e 115 kW/m secondo [15], anziché 119 kW/m in [7]). A p. 48 gli autori descrivono un piccolo foro centrale e due zone strutturali:

| Regione | Microstruttura | Xe release riportato | Complemento al 100% |
|---|---|---:|---:|
| Zona III, dal foro centrale a $r/r_0=0.85$ | Regione interna con porosità intergranulare | circa 45% | circa 55% |
| Zona IV, $r/r_0>0.85$ | Regione periferica non ristrutturata | circa 15% | circa 85% |
| Intera sezione | Rilascio integrato dal profilo radiale | 30–35% | 65–70% |

Le percentuali di release sono riferite allo Xe prodotto, secondo l'interpretazione degli autori. Il complemento rappresenta la frazione non attribuita al release nel loro bilancio, non una misura separata di tutti gli inventari. Gli autori riportano un buon accordo del valore integrato con la cromatografia (Fig. 4). L'EPMA misura il bonded Xe e può sottostimare lo Xe nelle cavità grandi; pertanto il deficit locale non è automaticamente una misura del gas effettivamente arrivato al plenum. Non si devono sommare le frazioni locali di AP3 con quelle della Tab. II di ANP/3.2, né assumere che la stessa gas partition valga in entrambe le campagne.

La maggiore temperatura nella regione interna favorisce il trasporto diffusivo del gas verso i grain boundaries. Inoltre la porosità intergranulare sviluppata durante la ristrutturazione può offrire percorsi di rilascio; il grado di interconnessione può diventare limitante anche quando il trasporto atomico è rapido (discussione di [15], pp. 50–51, in particolare sui carbonitruri). Questa è una spiegazione fisica coerente con le osservazioni, non una separazione quantitativa dei due effetti per AP3.

### Gas partition Ronchi — Sintesi dei vincoli sperimentali (15 dicembre 2026)

Dai lavori di Ronchi et al. [7], §6.1, p. 199, e Coquerelle e Walker [15], pp. 48–50, emergono due vincoli complementari per i nitruri misti della campagna AP3:

- **Xe release:** circa 45% nella zona III interna ristrutturata ($r/r_0\leq 0.85$), circa 15% nella zona IV periferica e 30–35% integrato sulla sezione, in accordo con la cromatografia secondo [15]. I valori locali sono dedotti dall'EPMA, non misure dirette del rilascio locale al plenum.
- **Gas nelle grandi bolle intragranulari osservate:** circa 10–20% del gas totale prodotto, con pressioni stimate di 60–200 atm (6.1–20.3 MPa), assumendo equilibrio meccanico con la matrice [7]. Questa popolazione è associata alle dislocation bubbles nell'interpretazione adottata nel nostro modello. Ronchi non assegna esplicitamente il 10–20% a una temperatura precisa: non va quindi interpretato come una curva in funzione di T né come una misura diretta dell'inventario delle dislocation bubbles.

**Interpretazione:** se, a parità di campione, base di normalizzazione e scala di integrazione, il deficit EPMA coincide con il FGR misurato indipendentemente, l'EPMA contabilizza complessivamente il gas trattenuto entro le incertezze sperimentali (circa 65–70% dello Xe prodotto nel caso AP3 discusso in [15]). Questo non permette di distinguere quanto gas sia in soluzione, nelle bulk bubbles, nelle grandi bolle intragranulari o ai grain boundaries e nei pori. L'accordo integrale non dimostra che l'EPMA abbia sensibilità unitaria per ogni popolazione.

In particolare, il FGR dipende anche dalla formazione e dall'interconnessione della porosità aperta: conoscere il gas rilasciato non equivale a conoscere né il gas totale arrivato ai grain boundaries né quello ancora trattenuto nelle grain-face bubbles. Non possiamo quindi ricavare separatamente il contenuto di gas delle bulk bubbles e dei grain boundaries da questi dati. Il 10–20% di [7] costituisce invece un vincolo indicativo, basato sull'equilibrio meccanico, per le grandi bolle intragranulari. I due lavori non forniscono una gas partition completa e simultanea per la stessa sezione e temperatura; non sottrarre direttamente il 10–20% dal 65–70% come se fossero inventari misurati sullo stesso campione.

### Ronchi e Walker (1980) [20] — Raggio, densità numerica e gas nelle bolle grandi; correzione EPMA

Il lavoro *Determination of xenon concentrations in nuclear fuels by electron microprobe analysis*, §4, Tab. 1, p. 2183 e Fig. 6, fornisce un ulteriore dataset su nitruro misto. In questo campione la spettrometria di massa indica che il gas prodotto è stato interamente trattenuto durante l'irraggiamento. Non va identificato con AP3: il profilo radiale di produzione dello Xe non è uniforme e il campione viene utilizzato per verificare la correzione EPMA.

La tabella seguente trascrive tutti i punti della Tab. 1, convertendo i raggi da Å a nm e le concentrazioni numeriche da $10^{12}$ cm$^{-3}$ a $10^{18}$ m$^{-3}$. La colonna *Gas content* conserva la definizione degli autori (percentuale di gas contenuta nelle popolazioni di bolle indicate).

| $r/r_0$ | T [K] | R [nm] | N [$10^{18}$ m$^{-3}$] | Gas content [%] | Xe misurato [wt%] | Xe corretto [wt%] | Xe atteso [wt%] |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 0.98 | 1525 | 50 | 8.8 | 17 | 0.45 | 0.48 | 0.48 |
| 0.87 | 1565 | 90 | 7.3 | 18 | 0.35 | 0.38 | 0.39 |
| 0.80 | 1595 | 100 | 5.4 | 26 | 0.28 | 0.32 | 0.38 |
| 0.70 | 1635 | 120 | 5.2 | 26 | 0.22 | 0.29 | 0.32 |
| 0.65 | 1645 | 100 | 5.9 | 29 | 0.20 | 0.26 | 0.29 |
| 0.55 | 1665 | 110 | 6.3 | 25 | 0.20 | 0.26 | 0.27 |
| 0.47 | 1690 | 105 | 4.7 | 29 | 0.20 | 0.25 | 0.25 |
| 0.40 | 1705 | 95 | 4.7 | 35 | 0.19 | 0.23 | 0.23 |
| 0.30 | 1710 | 80 | 4.6 | 26 | 0.19 | 0.25 | 0.23 |
| 0.25 | 1715 | 90 | 6.0 | 26 | 0.15 | 0.18 | 0.23 |

La quota attribuita alle bolle grandi varia quindi tra il **17% e il 35%**. La nota alla Tab. 1 indica che il gas rimanente si trova in bolle di raggio inferiore a 50 Å (5 nm), rilevate mediante TEM, e in soluzione solida. Gli autori riportano anche una popolazione aggiuntiva nelle zone centrali, con dimensione dell'ordine di 7000 Å (700 nm; non esplicitamente identificata qui come raggio o diametro) e concentrazione $5\times10^{16}$ m$^{-3}$, contenente una piccola percentuale di gas considerata nella correzione.

Le concentrazioni corrette sono ricavate mediante un modello della produzione e dell'assorbimento dei raggi X che usa la distribuzione delle bolle; non costituiscono misure dirette e indipendenti dell'inventario di ciascuna popolazione. Gli autori osservano che già per bolle di diametro superiore a circa 20 Å (2 nm) l'intensità caratteristica dello Xe può essere sottostimata, con errore crescente al crescere delle dimensioni delle bolle. Il buon accordo complessivo tra concentrazioni corrette e attese nel campione a ritenzione completa supporta l'importanza della correzione; non si può trasferire un unico fattore correttivo a tutti i campioni.

### Utilità per il modello UN e limiti del confronto

Questi risultati sono utili per confronti indipendenti della gas partition e del FGR, ma non consentono di validare separatamente tutte le cinque componenti di L3/N10 (matrix, bulk, dislocations, grain face, released). Il dato [7] è una stima delle grandi bolle osservate; [20] distingue bolle grandi da gas nelle piccole bolle e in soluzione senza separare questi ultimi due inventari; [15] distingue gas nei pori e bonded gas e fornisce un profilo di release. Nessuno di questi lavori fornisce direttamente $N_{gf}$ e $R_{gf}$ delle sole grain-face fission gas bubbles come definite nel modello.

**Considerazione per il FGR:** può essere importante distinguere il gas trattenuto nei pori chiusi dal gas che raggiunge pori interconnessi con il gap/plenum. Ronchi e Sari [18], p. 150, precisano che il gas arrivato ai grain boundaries viene completamente rilasciato soltanto quando il trasporto attraverso i canali di porosità è sufficiente; altrimenti i pori intergranulari crescono. Nel modello attuale il gas arrivato al GB è assegnato alle grain-face bubbles e il rilascio è governato dalla soglia di coverage $F_{c,sat}=0.5$, senza un inventario separato per la porosità di fabbricazione. La distinzione tra gas arrivato al GB e gas effettivamente rilasciato va conservata. La possibile introduzione di porosità aperta/chiusa è una direzione di studio, non una decisione di implementazione.

Fonti primarie ricontrollate: [7], §6.1, p. 199; [15], Tab. II, Figg. 4 e 7, pp. 44, 48, 50–51; [20], §4 e Tab. 1, p. 2183; [18], p. 150. Nessuna nuova simulazione o modifica al codice.


## AP3.8: profilo EPMA in funzione della temperatura e sensibilità alle dimensioni delle bolle (7 dicembre 2026)

### Coquerelle e Walker (1980) [15] — Fig. 7, p. 50

La Fig. 7 identifica esplicitamente la sezione **AP3.8**, nitruro misto $(U_{0.8}Pu_{0.2})N$, He-bonded, irraggiato nel Dounreay Fast Reactor (DN1), a burnup locale di 1.1 at.% (1.1% FIMA) e potenza lineare locale di 115 kW/m secondo [15] (119 kW/m in Ronchi et al. [7]). Si tratta quindi di un caso per il quale disponiamo sia del microscopic swelling sperimentale [7] sia del profilo radiale dello Xe mediante EPMA [15].

L'ordinata della figura è la concentrazione in massa dello Xe, espressa in **wt% (weight percent)**, non la percentuale dello Xe prodotto che rimane nel combustibile:

$$
w_{Xe}[\%]=100\frac{m_{Xe}}{m_{\mathrm{campione}}}.
$$

Ad esempio, 0.1 wt% corrisponde a 0.1 g di Xe per 100 g di campione. L'asse superiore riporta la temperatura locale ricostruita dagli autori; l'asse inferiore riporta la posizione lungo il diametro del pellet. Le coppie indicate direttamente sugli assi della figura sono:

| $r/r_0$ (valore assoluto) | T [K] |
|---:|---:|
| 1.00 | 885 |
| 0.75 | 1225 |
| 0.50 | 1450 |
| 0.25 | 1575 |
| 0.00 | 1625 |

**Risultati approssimati dalla figura:** nella discussione in chat sono state stimate le concentrazioni medie per quattro intervalli radiali, separando i due lati del pellet. I valori seguenti sono letture grafiche manuali indicative, non dati tabulati dagli autori, né una digitalizzazione di precisione dei singoli punti. La temperatura rappresentativa è il punto medio dell'intervallo termico, non la media delle temperature dei singoli punti. La media Xe è la media aritmetica (arrotondata) dei due valori laterali, non una media volumetrica sull'intero pellet.

| Intervallo $r/r_0$ | Intervallo T [K] | T rappresentativa [K] | Xe sinistra [wt%] | Xe destra [wt%] | Xe medio [wt%] |
|---|---:|---:|---:|---:|---:|
| 0.75–1.00 | 885–1225 | 1055 | 0.109 | 0.097 | 0.103 |
| 0.50–0.75 | 1225–1450 | 1338 | 0.077 | 0.065 | 0.071 |
| 0.25–0.50 | 1450–1575 | 1513 | 0.063 | 0.061 | 0.062 |
| 0.00–0.25 | 1575–1625 | 1600 | 0.046 | 0.065 | 0.056 |

Il segnale dello Xe diminuisce passando dalle regioni periferiche fredde alle regioni centrali calde. La figura mostra anche una dispersione locale e differenze fra i due lati del pellet. Per un eventuale confronto quantitativo sarà opportuno digitalizzare tutti i punti, conservando la posizione radiale, e associare a ciascuno la temperatura interpolata dall'asse superiore, tenendo conto delle incertezze sperimentali e della ricostruzione termica.

### Normalizzazione allo Xe prodotto

Per convertire i wt% in una frazione dello Xe prodotto occorre conoscere la concentrazione teorica $w_{Xe,prod}$, sulla medesima base di massa e alle condizioni di burnup e resa di fissione del campione:

$$
f_{EPMA}=\frac{w_{Xe,EPMA}}{w_{Xe,prod}},\qquad f_{missing}=1-f_{EPMA}.
$$

A titolo puramente illustrativo, nella discussione precedente si è assunto $w_{Xe,prod}\simeq0.12$ wt%. **Questo valore è una stima preliminare, non un valore esplicitamente dichiarato per AP3.8 né una normalizzazione verificata.** Dipende, tra l'altro, dalle rese isotopiche di Xe per U/Pu, dal burnup, dal tempo di raffreddamento e dalla base di massa. Utilizzando tale ipotesi e le medie arrotondate della tabella si ottiene:

| T rappresentativa [K] | Xe contabilizzato dall'EPMA [% del prodotto] | Xe non contabilizzato [% del prodotto] |
|---:|---:|---:|
| 1055 | 85.8 | 14.2 |
| 1338 | 59.2 | 40.8 |
| 1513 | 51.7 | 48.3 |
| 1600 | 46.7 | 53.3 |

Queste percentuali sono derivate da valori approssimati dalla figura e da una normalizzazione ipotetica; non sostituiscono le percentuali riportate dagli autori (circa 15% di release in zona IV, 45% in zona III e 30–35% integrato sulla sezione, con accordo riportato con la cromatografia). Gli intervalli radiali scelti per la tabella non coincidono con le due zone strutturali (confine a $r/r_0=0.85$). Non utilizzare il deficit del segnale EPMA come FGR locale certo: parte del gas non rilevato può essere ancora presente nelle cavità del combustibile.

### Ronchi e Walker (1980) [20] — Quali bolle contribuiscono al bonded Xe misurato mediante EPMA?

Il termine *bonded gas* di [15] comprende operativamente lo Xe in soluzione solida e quello nelle bolle fini; la distinzione adottata tra bolle e pori è indicativamente a 1 µm di diametro (500 nm di raggio). Non è un legame chimico e non è una soglia di rilevabilità dell'EPMA. Le grandi bolle intragranulari P2 possono quindi appartenere al bonded gas, ma contribuire soltanto parzialmente al segnale.

Ronchi e Walker [20], §3.2, pp. 2180–2182, Figg. 4–5, calcolano la *fractional intensity yield* dello Xe:

$$
\eta_X=\frac{I_{\mathrm{bubble}}}{I_{\mathrm{atomic\ dispersion}}}.
$$

Il denominatore rappresenta l'intensità ottenibile con la stessa quantità di Xe dispersa atomicamente nella matrice. Il valore unitario indica assenza di sottostima relativa; $\eta_X=0.5$ indica un'intensità pari alla metà di quella di riferimento, non il rilascio del 50% del gas. Per una singola popolazione, la correzione della concentrazione misurata richiede la divisione per la relativa fractional yield (con le altre correzioni strumentali appropriate).

**Valori indicativi approssimati dalla Fig. 4 di [20], p. 2181**, come stimati graficamente nella discussione in chat:

| Raggio della bolla [nm] | $\eta_X$ indicativa [%] | Deficit relativo del segnale [%] |
|---:|---:|---:|
| 1 | 99 | 1 |
| 5 | 96 | 4 |
| 10 | 92 | 8 |
| 20 | 84 | 16 |
| 50 | 68 | 32 |
| 100 | 48 | 52 |
| 175 | 35 | 65 |
| 300 | 21 | 79 |

Sono letture grafiche approssimate, da ridigitalizzare prima di un impiego quantitativo; non sono una correlazione analitica o una tabella sperimentale per UN. La Fig. 4 è un calcolo per un ipotetico carburo misto $(U,Pu)C$, con inventario Xe fissato a $1.14\times10^{-4}$ mol/cm³, bolle assunte in equilibrio meccanico ($p=2\gamma/R$) e tensioni del fascio di 15, 25 e 55 kV. Gli autori precisano che il segnale dipende anche dalla densità del gas nelle bolle, dalla loro concentrazione numerica e dalla tensione del fascio; in particolare la Fig. 5 mostra l'influenza della densità del gas a diverse concentrazioni di bolle. La statistica di misura peggiora per popolazioni di bolle grandi e poco numerose.

La conclusione fisica di [20], §5, è che il deficit del segnale inizia già per diametri superiori a circa 2 nm e cresce con la dimensione. Non vi è una soglia netta oltre la quale tutte le bolle diventano invisibili, né la misura EPMA classifica le bolle secondo la loro posizione (bulk, dislocazioni, GB). Nel nitruro misto effettivamente analizzato in [20], Tab. 1, p. 2183, gli autori osservano mediante TEM anche piccole bolle di raggio inferiore a 5 nm e considerano trascurabile la correzione relativa a questa popolazione e al gas in soluzione. Il dataset completo è già trascritto nella sezione precedente. Per esempio, a 1705 K, con bolle grandi di raggio 95 nm, la concentrazione passa da 0.19 wt% misurati a 0.23 wt% corretti, coincidenti con il valore atteso. In quel campione la spettrometria di massa aveva indicato ritenzione completa del gas, a conferma che un deficit EPMA può esistere anche senza FGR.

### Importanza per la validazione della gas partition di L3/N10

Il profilo sperimentale di AP3.8 è particolarmente importante perché può fornire un vincolo aggiuntivo, dipendente dalla temperatura, sulla ripartizione del gas nel modello, indipendentemente dal confronto con lo swelling P2. In prima approssimazione si potrebbe costruire un osservabile sintetico EPMA a partire dagli inventari simulati, anziché confrontare direttamente il deficit del segnale con il FGR:

$$
G_{EPMA}^{model}\simeq G_{mat}+\eta_b G_b+\eta_d G_d+\eta_{gf} G_{gf}.
$$

Per il multisize N10 il termine relativo alle dislocation bubbles potrebbe essere sostituito da $\sum_i\eta_i G_{d,i}$, pesando il gas di ciascuna classe con la relativa risposta strumentale. Le quantità $G$ devono essere riferite alla stessa base (ad esempio tutte normalizzate allo Xe prodotto); il gas effettivamente rilasciato dal campione non contribuisce al segnale. La relazione è una proposta di confronto modellistico semplificato, non l'equazione originale di Ronchi e Walker. Qualora esistano ulteriori inventari di gas trattenuto non rappresentati dal modello, anche il loro possibile contributo va considerato.

In particolare, lo Xe mancante nell'EPMA può includere sia gas effettivamente rilasciato sia gas nelle grandi bolle intragranulari e intergranulari sottostimate. Pertanto la misura non permette, da sola, di ricavare le cinque frazioni di gas partition. La correzione dipendente da raggio, densità del gas, densità numerica e geometria va verificata per il nitruro misto e per le condizioni di misura di [15]; non si assume automaticamente che la curva calcolata per il carburo sia trasferibile a UN. Occorre inoltre verificare se e quali correzioni dimensionali fossero già state applicate ai dati originali di Coquerelle e Walker, oltre alle correzioni EPMA convenzionali.

**Da conservare per la ricerca:** confrontare in futuro $G_{EPMA}^{model}(T)$ con il profilo sperimentale di AP3.8 e, separatamente, con i vincoli integrali di gas release e con le stime dell'inventario delle grandi bolle [7,20]. È un possibile modo di limitare l'incertezza della gas partition, non una validazione già eseguita. Le letture grafiche qui raccolte sono riprese dalla discussione precedente senza una nuova digitalizzazione; le condizioni e i limiti fisici derivano dalle Figg. 7 di [15] e 4–5, Tab. 1 e §§3.2, 4–5 di [20]. Nessuna modifica a L3 o N10 e nessuna nuova simulazione.

## ANP/3.2: significato sperimentale del bonded Xe misurato mediante gascromatografia (7 dicembre 2026)

**Riferimento:** Coquerelle e Walker (1980) [15], sezione *Gas Chromatography*, pp. 44–45, Tab. II; definizione di bubbles e pores nella nota a p. 50. Approfondimento dei dati sulla gas partition già raccolti sopra.

Il punto fondamentale è che il 75.72% di bonded Xe di ANP/3.2 **non è ricavato dall'EPMA**: è la frazione dello Xe trattenuto nel combustibile che rimane nel materiale dopo la macinazione e viene recuperata nella successiva dissoluzione chimica. Si tratta dunque di un vincolo sperimentale indipendente dalla risposta dimensionale dell'EPMA.

La procedura è effettuata su campioni di combustibile di massa nota, di dimensioni confrontabili con quelle di un pellet:

1. Macinazione fino a ottenere una polvere con granulometria inferiore a 1 µm: il gas liberato viene raccolto mediante una cold trap e analizzato mediante gascromatografia per determinare Xe e Kr. Gli autori attribuiscono questa frazione al *gas in pores*.
2. Dissoluzione della polvere in acido nitrico concentrato: il gas ancora trattenuto viene liberato, raccolto e analizzato separatamente. Gli autori definiscono questa frazione *bonded gas*, comprendente il gas nel reticolo e nelle bolle rimanenti.

La gascromatografia separa i componenti della miscela gassosa in base ai differenti tempi di ritenzione nella colonna, consentendo di quantificare Xe e Kr. La distinzione tra i due inventari deriva invece dalle due fasi di estrazione, non dalla colonna cromatografica.

| Stadio di estrazione (ANP/3.2) | Xe [mm³/g fuel] | Frazione dello Xe trattenuto [%] |
|---|---:|---:|
| Macinazione — gas in pores | 126.7 | 24.28 |
| Dissoluzione successiva — bonded gas | 395.1 | 75.72 |
| Totale | 521.8 | 100 |

Le percentuali sono ricalcolate dalla Tab. II. La normalizzazione è allo Xe trattenuto prima della macinazione, non allo Xe prodotto per fissione. A differenza dell'EPMA, la misura non richiede una correzione della fractional X-ray intensity yield delle bolle; rimane subordinata alla completezza dell'estrazione e alla selettività della macinazione.

**Interpretazione per la gas partition UN:** il gas liberato per macinazione è associabile alla porosità (potenzialmente in larga parte intergranulare), ma la misura non identifica la posizione cristallografica delle cavità aperte. Non è dimostrato che tutti i pori intergranulari siano aperti durante la macinazione o che nessuna bolla intragranulare lo sia. Analogamente il bonded gas può comprendere matrice, piccole bolle bulk, grandi bolle P2 e cavità intergranulari rimaste chiuse dopo la macinazione. La distinzione convenzionale degli autori tra bubbles (diametro < 1 µm) e pores (diametro > 1 µm) non rappresenta una soglia di separazione sperimentale perfetta.

Come possibile confronto modellistico, non come identificazione esatta degli inventari:

$$
G_{\mathrm{bonded}} \simeq G_{\mathrm{mat}}+G_b+G_d+G_{gf,\mathrm{non\ aperte}}.
$$

La misura non consente di separare $G_b$, $G_d$ e $G_{gf}$ individualmente; non si deve identificare automaticamente il 24.28% con tutto e soltanto il gas intergranulare. È importante conservare questo dato insieme all'EPMA di AP3.8, proprio perché le due tecniche hanno limiti diversi.

### FGR di ANP e distinzione rispetto ad AP3.8

La Tab. II di [15] non riporta il rapporto Xe/Kr del plenum per ANP. Ronchi et al. [7], p. 199, riportano la failure del pin ANP e la perdita di circa metà del sodio di bonding. Non è quindi disponibile nei dati esaminati una misura diretta affidabile del FGR del pin ANP. In principio, se si recuperasse l'inventario locale di Xe prodotto nella sezione ANP/3.2 (in unità e condizioni di riferimento coerenti con la Tab. II), si potrebbe stimare il deficit di ritenzione:

$$
F_{Xe,\mathrm{deficit}}=1-\frac{521.8\ \mathrm{mm^3/g\ fuel}}{G_{Xe}^{\mathrm{prod}}}.
$$

Servono il burnup locale, la resa di Xe appropriata e la base di normalizzazione/condizioni volumetriche. Il deficit non distinguerebbe il rilascio durante l'irraggiamento da eventuali perdite dovute alla failure o ad altri trasferimenti di gas. Non utilizzare automaticamente il 3.2% FIMA di ANP6 per ANP/3.2: quest'ultimo è l'identificativo della sezione analizzata mediante cromatografia, non un burnup dichiarato.

Per AP3.8, [15], p. 48, gli autori riportano il 45% di Xe release nella zona interna e il 15% in periferia mediante EPMA, e 30–35% integrato sulla sezione, dichiarandone il buon accordo con la cromatografia e richiamando la Fig. 4 (valore integrale AP3 dell'ordine del 35%). Tuttavia la Tab. II delle analisi cromatografiche non contiene AP3: la verifica non è ricostruibile in modo indipendente da quella tabella. Inoltre la Fig. 4 riguarda valori integrali dei pin, non misure radiali. Il 45% locale non è confermato separatamente mediante cromatografia. Conservare il 30–35% come valore riportato dagli autori per la sezione AP3.8, con questa riserva, e il profilo EPMA come osservabile sperimentale distinto dal FGR effettivo.

Non si devono combinare direttamente le frazioni di ANP/3.2 con il rilascio di AP3.8 per costruire un'unica gas partition. Nessuna nuova simulazione o modifica a L3/N10.



## ANP/3.2: bilancio complessivo Xe + Kr con la resa originale del modello (8 dicembre 2026)

### Burnup del pin e identificazione della sezione

Blank et al. [21], *Dense Fuels in Europe*, Tab. 1, p. 97, identificano esplicitamente ANP (RAPSODIE, fine irraggiamento 1974, Na-bonding, potenza lineare massima 130 kW/m, densità iniziale 94% TD, smear density 83.3%, O 1700 ppm, C 600 ppm) e riportano $F_{\max}=3.4$ at.%. Blank [22], Tab. 4-4, p. 216, riporta invece 4 at.% per ANP, citando Blank (1977), coerentemente con il valore approssimativo citato da Ronchi et al. [7], p. 199. Il burnup di ANP6 è 3.2% FIMA [7], Tab. 1, p. 197. Il burnup locale della distinta sezione ANP/3.2 analizzata in [15] rimane non documentato nelle fonti esaminate. La sigla ANP/3.2 non è un valore di burnup. Si usa 3.4% come scenario di riferimento, non come misura locale.

### Misure assolute di gas trattenuto

Dalla Tab. II di Coquerelle e Walker [15], p. 44 (ricontrollata anche visivamente):

| Inventario [mm³/g fuel] | Xe | Kr | Xe + Kr |
|---|---:|---:|---:|
| Gas liberato mediante macinazione (gas in pores) | 126.70 | 20.98 | 147.68 |
| Gas liberato mediante dissoluzione successiva (bonded gas) | 395.10 | 55.56 | 450.66 |
| Totale trattenuto | 521.80 | 76.54 | 598.34 |

Sul totale trattenuto Xe + Kr, il bonded gas rappresenta il 75.32% e il gas nei pori il 24.68%. Si tratta di una misura di estrazione, indipendente dall'EPMA, non di una separazione univoca delle popolazioni modellistiche. Il paper non riporta il gas prodotto o il rilascio diretto di ANP/3.2.

### Resa di fissione e condizioni volumetriche

Blank [22], Tab. 4-18, p. 262, riporta 22.8 atomi Xe e 2.5 atomi Kr per 100 fissioni di Pu-239, ossia $Y_{Xe}=0.228$, $Y_{Kr}=0.025$, somma $0.253$. Questi valori sono riferiti a Pu-239, non a U o al combustibile UN in generale. La resa effettiva di un combustibile misto dipende dalle frazioni di fissione isotopiche, dallo spettro e dalla storia di irraggiamento/raffreddamento. **Decisione: mantenere la resa originale 0.24 atomi/fissione**, verificata come `XE_YIELD = 0.24` nei notebook L3 e N10; per il presente confronto si usa questa resa come proxy della specie gassosa aggregata Xe + Kr, senza attribuirle lo status di resa isotopica sperimentale di ANP. Non si modifica il codice e non si somma 0.025 a 0.24.

I volumi della Tab. II non sono volumi geometrici delle bolle alle temperature in-pile: il gas viene estratto, raccolto e analizzato dopo l'irraggiamento. La temperatura e la pressione da usare per convertire moli in mm³ sono quelle di riferimento del volume cromatografico. In [15], pp. 43–45, Tab. II, non sono esplicitamente dichiarate; nemmeno nella riproduzione consultata in IAEA-TECDOC-970 (1997) sono state individuate. Si assume provvisoriamente STP (273.15 K, 1 atm), $V_m=22.414$ L/mol. A 293.15 K e 1 atm sarebbe invece circa 24.055 L/mol; a 1000 K e 1 atm circa 82.06 L/mol, ma quest'ultima non è una condizione di riferimento giustificata dall'esperimento. La EOS delle bolle e la loro pressione in-pile non servono per questo bilancio di quantità di gas estratto.

### Ricostruzione quantitativa con $Y_g=0.24$

Con massa molare approssimata del nitruro misto $M_{fuel}=250$ g/mol (un atomo metallico per unità formula), burnup FIMA espresso come frazione $B$ e volume molare di riferimento espresso in L/mol:

$$
G_{prod}=\frac{B\,Y_g}{M_{fuel}}V_m\,10^6 \quad [\mathrm{mm^3/g\ fuel}].
$$

Il denominatore assume la massa del combustibile per mole di metallo iniziale come approssimazione della base gravimetrica sperimentale. Il deficit di gas trattenuto vale $1-598.34/G_{prod}$; le frazioni bonded e pores sono rispettivamente $450.66/G_{prod}$ e $147.68/G_{prod}$.

| BU ipotizzato [% FIMA] | Gas prodotto [mm³/g] | Bonded [% prodotto] | Pores [% prodotto] | Deficit / FGR stimato [% prodotto] |
|---:|---:|---:|---:|---:|
| 2.8 | 602.49 | 74.80 | 24.51 | 0.69 |
| 3.0 | 645.52 | 69.81 | 22.88 | 7.31 |
| 3.2 | 688.56 | 65.45 | 21.45 | 13.10 |
| 3.4 | 731.59 | 61.60 | 20.19 | 18.21 |
| 4.0 | 860.70 | 52.36 | 17.16 | 30.48 |


**Scenario di riferimento: BU = 3.4% FIMA, $Y_g=0.24$, STP: gas prodotto 731.59 mm³/g, bonded 61.60%, pores 20.19%, deficit/FGR stimato 18.21% (133.25 mm³/g).** Il precedente valore 22.4% derivava dalla resa 0.253 e non è il risultato con la resa originale. Se i volumi fossero invece riferiti a 293.15 K e 1 atm, a parità di BU e resa il deficit sarebbe circa 23.8%. Questa differenza evidenzia l'importanza della convenzione volumetrica. A STP e con la resa adottata, il burnup minimo compatibile con il totale trattenuto è circa 2.78% FIMA. Se 3.4% fosse effettivamente il burnup massimo, 18.21% sarebbe un limite superiore condizionato alle ipotesi, non un FGR misurato.

**Utilità per la validazione:** ANP/3.2 offre un vincolo sulla gas partition totale Xe + Kr indipendente dall'EPMA di AP3.8. L'inventario bonded è potenzialmente confrontabile con matrice + bulk + dislocation bubbles + cavità non aperte nella macinazione; il gas nei pori è potenzialmente associato in larga parte alla porosità intergranulare, non automaticamente all'intera popolazione grain-face. Il dato riguarda una sezione del pin e non un FGR integrale direttamente misurato nel plenum. La failure di ANP [7] impedisce di distinguere il rilascio durante l'irraggiamento da eventuali perdite o trasferimenti successivi. Non utilizzare queste stime come target sperimentale definitivo senza verificare burnup locale, resa effettiva e condizioni di riferimento dei volumi. Nessuna modifica a L3 o N10.

## Pipe diffusion in UN e UO₂ — Perriot et al. (2025): lavoro da recuperare (9 dicembre 2026)

Perriot, Galvin, Schneider e Cooper [23], del Los Alamos National Laboratory (LANL), hanno presentato al congresso TMS 2025, il 24 marzo 2025, il lavoro *Pipe Diffusion Along Edge Dislocation in UO₂ and UN Nuclear Fuels*. È un riferimento particolarmente importante perché studia la pipe diffusion direttamente in UN, oltre che in UO₂, senza dover trasferire al nitruro risultati ottenuti esclusivamente nell'ossido.

Secondo l'abstract ufficiale [23], gli autori utilizzano potenziali interatomici, calcoli nudged elastic band (NEB) e simulazioni di dinamica molecolare (MD) per caratterizzare il trasporto accelerato lungo le dislocazioni a spigolo di Xe, vacanze di uranio ($V_U$) e interstiziali di uranio ($U_i$). Le tre famiglie di dislocazioni considerate sono $\frac12\langle110\rangle\{100\}$, $\frac12\langle110\rangle\{110\}$ e $\frac12\langle110\rangle\{111\}$. Gli autori intendono trasferire i risultati a modelli di scala superiore per i codici di fuel performance.

**Utilità per il nostro modello UN:** recuperare le energie di migrazione, i prefattori e le eventuali correlazioni $D_{Xe}^{pipe}(T)$ e $D_{V_U}^{pipe}(T)$, per confrontare il trasporto lungo le dislocazioni con quello nella matrice. Il lavoro è particolarmente pertinente alla proposta di introdurre un bilancio esplicito dello Xe mobile lungo la rete dislocazionale nel modello multi-size, alla ripartizione del gas tra nucleazione e crescita e al possibile trasporto di vacanze verso le bolle. Le diffusività lungo il core non coincidono automaticamente con i coefficienti efficaci di cattura dalla matrice verso la dislocazione ($\alpha_g$) o di scambio delle vacanze con le bolle ($\alpha_v$): per collegarli occorre una descrizione coerente della geometria, delle concentrazioni dei difetti e dei processi di scambio. In particolare, la mobilità di una singola vacanza non equivale alla self-diffusivity dell'uranio usata nella legge di crescita di L3/N10.

**Stato della ricerca bibliografica al 9 dicembre 2026:** abstract e programma ufficiale del congresso individuati; testo integrale, slide, eventuale report tecnico corrispondente e DOI non reperiti. L'abstract non riporta valori quantitativi delle diffusività o delle energie di attivazione. Priorità: recuperare le slide o il manoscritto dagli autori e verificare eventuali pubblicazioni successive. Non si assume che il lavoro non sia mai stato pubblicato, ma soltanto che non sia stato individuato un articolo corrispondente. Nessuna modifica al codice o ai parametri di L3/N10.

## Casi integrali di FGR nei nitruri — JOYO, AP3, ANP, SP1 e SNAP50 (9 dicembre 2026)

### JOYO: misure integrali di Tanaka et al. (2004) [24]

Tanaka et al. [24], §§2–4, Tabb. 1–3 e Fig. 3, studiano due pin di (U,Pu)N irradiati in JOYO MK-II. Il burnup di 4.3% FIMA è il picco della campagna, non il burnup uniforme di tutto il pin; 75 kW/m è la massima potenza lineare, raggiunta all'inizio dell'irraggiamento.

| Grandezza | L413 | L414 |
|---|---:|---:|
| Burnup di picco [% FIMA] | 4.3 | 4.3 |
| Potenza lineare massima [kW/m] | 75 | 75 |
| Durata [effective full power days] | 276 | 276 |
| Densità iniziale pellet [% TD] | 84.8 | 86.0 |
| Smear density [% TD] | 77.8 | 82.2 |
| Diametro pellet [mm] | 7.28 | 7.43 |
| Gap diametrale [µm] | 320 | 170 |
| Bonding | He | He |
| Ossigeno [ppm in massa] | 200 | 200 |
| Densità finale [% TD] | 79.0 | 80.6 |
| Swelling [%] | 7.4 | 6.7 |
| Porosità chiusa finale [% vol.] | 16.8 | 15.3 |
| Porosità aperta finale [% vol.] | 4.2 | 4.1 |
| FGR misurato [%] | 3.3 | 5.2 |
| FGR simulato Rizk 2023 [12], Tab. 3.6 [%] | 5.2 | 4.5 |

Il **pin-puncturing test** (§3.1, p. 79; §4.4, p. 83) misura il gas passato dai pellet al volume libero del pin: si perfora il cladding in un sistema di raccolta a tenuta e si analizza il gas recuperato. In generale il gas nei pori chiusi e nelle bolle non comunicanti non viene raccolto; la descrizione dell'apparato è una spiegazione generale della tecnica, non un dettaglio strumentale fornito da Tanaka. Si distingue quindi il FGR misurato direttamente dal deficit di segnale EPMA. Non è stata ricostruita una storia termica del combustibile per JOYO: la potenza lineare da sola non determina T (contano anche gap, conducibilità e condizioni al contorno).

### JOYO L414: gas partition e limite della misura EPMA

Tanaka [24], §3.4, p. 80 e §5.2, pp. 84–85, Figg. 9 e 11, Eqs. (1)–(2), integra i profili radiali EPMA misurati in tre sezioni assiali ($X/L=0.95,0.5,0.06$). Il fascio ha diametro 50 µm e profondità di penetrazione circa 0.5 µm. Il gas attribuito alla regione intragranulare è $3.18\times10^{-3}$ mol/pin; la produzione calcolata con ORIGEN2 è $3.95\times10^{-3}$ mol/pin. Il rapporto è 80.51%; sottraendo anche il FGR misurato di 5.2% resta 14.29%. Gli autori arrotondano la ripartizione a 80% intragranulare, 15% bolle e 5% rilasciato.

**L'EPMA non separa direttamente gli inventari per posizione geometrica.** Secondo Tanaka, per cavità di diametro superiore a 0.05 µm il segnale può scendere a circa 70% di quello in matrice; richiamando precedenti lavori, considera rilevabile il gas nelle piccole bolle intragranulari (<0.04 µm) e non rilevabile quello nelle grandi bolle al GB (>0.1 µm, nelle condizioni di misura discusse). Queste dimensioni non sono soglie universali. L'80% può includere gas in cavità piccole rilevabili; una parte delle grandi bolle intragranulari può invece contribuire al deficit. Il 15% è una stima per differenza, non una misura esclusiva delle grain-face bubbles. L'attribuzione prevalente al GB è coerente con la microstruttura osservata (§5.1), ma non costituisce una separazione univoca degli inventari. Inoltre il recoil può rilasciare gas senza passaggio diffusivo per il GB.

In Fig. 7, p. 83, alcune bolle risultano interconnesse nella regione centrale, ma non si osserva la formazione di tunnel di rilascio. In Fig. 5 e §4.2, p. 82, non si osserva un'importante evoluzione di foro centrale o grani colonnari; sono presenti cricche radiali e pori di fabbricazione. Gli autori interpretano il basso rilascio principalmente come recoil da superfici dei pellet, pori aperti e cricche comunicanti con il volume libero. La porosità chiusa trattiene gas; quella connessa alla superficie favorisce il rilascio. Interconnessione locale delle bolle e percolazione fino alla superficie del pellet sono fenomeni distinti.

### Confronto con AP3 e ANP: priorità fisica del gas to GB

| Caso | BU [% FIMA] | Potenza lineare [kW/m] | FGR / release riportato | Gas fuori dall'inventario intragranulare/bonded (proxy) |
|---|---:|---:|---|---|
| JOYO L414 | 4.3 picco | 75 max | 5.2% misurato al pin | circa 20% (deficit EPMA) |
| AP3, zona interna | 1.1 locale | 115–119 | circa 45% locale EPMA | non separato |
| AP3, periferia | 1.1 locale | 115–119 | circa 15% locale EPMA | non separato |
| AP3, sezione integrata | 1.1 locale | 115–119 | 30–35% riportato | non separato |
| ANP/3.2 | 3.4 ipotizzato | 130 max del pin | 18.21% deficit stimato | 38.40% pores + deficit |

AP3: come già documentato da Coquerelle e Walker [15], p. 48, Fig. 7 p. 50, viene descritto un piccolo foro centrale e una regione interna con porosità intergranulare fino a $r/r_0=0.85$. Il foro è una caratteristica osservata dopo irraggiamento, non un foro di fabbricazione assunto nel modello. Tanaka [24], p. 85, richiama esplicitamente le misure di AP3 a 115 kW/m, 1.1% FIMA, e propone che la maggiore potenza rispetto a JOYO renda più rilevante il rilascio diffusivo. Il profilo EPMA non misura direttamente il gas effettivamente arrivato al plenum in ciascuna regione; il valore integrato 30–35% è riportato da [15] in accordo con la cromatografia. La fonte [15] non è stata riaperta in questa sessione: foro centrale e valore integrato sono ripresi dalla precedente verifica documentata nel Research Log, mentre 45%/15% sono confermati anche nel testo originale di Tanaka. ANP/3.2 è una sezione diversa da ANP6: il bilancio 61.60% bonded, 20.19% pores e 18.21% deficit è quello dello scenario già documentato (BU ipotizzato 3.4%, resa 0.24, STP); permangono le incertezze su BU locale, volumi di riferimento, failure e attribuzione dei pori al GB.

**Considerazione dell'utente:** per il modello intragranulare è più interessante il gas to grain boundary del solo FGR, perché il rilascio finale dipende dalla porosità e dalla connettività. JOYO suggerisce circa 20% di gas fuori dall'inventario intragranulare, ANP circa 40% fuori dal bonded gas, mentre AP3 a maggiore potenza mostra release locale fino a 45% e integrato 30–35%. JOYO ha potenza lineare inferiore, pur avendo burnup più alto. L'ipotesi è che il trasporto diffusivo verso il GB sia meno rilevante a minore temperatura. Non assumere però che il 20% e il 38% siano misure esatte e direttamente confrontabili del flusso al GB, né che AP3 abbia necessariamente un gas to GB superiore al FGR totale se parte del rilascio avviene per vie che bypassano il GB.

Nel modello L3/N10 con GB perfettamente assorbente, senza ritorno di gas e senza percorsi diretti alternativi, il bilancio è $q_{GB}=q_{gf}+q_{rel}$. Questo permette di confrontare separatamente il trasporto fuori dal grano e il rilascio intergranulare, invece di usare soltanto il FGR come target di calibrazione. In un modello più generale bisogna distinguere anche porosità di fabbricazione, gas nelle cavità, recoil e connessione della rete al volume libero. Non è una decisione di modificare il codice.

### Altri casi di irraggiamento: Storms (1988) [25]

Storms, Tab. 1, pp. 120–122, raccoglie dati di rilascio in UN e nitruri misti. Le temperature sotto riportate sono **temperature medie calcolate del combustibile** (colonna Thomas et al., non temperatura di centro pellet o cladding). Storms confronta tre diverse ricostruzioni termiche (Ross, Baars, Thomas), con differenze anche significative. Non è specificata nella tabella la precisa ponderazione spaziale/temporale delle medie Thomas: non identificarle automaticamente con una media volumetrica dell'intero pin o una temperatura locale isoterma. Alcune righe sono campioni/sezioni di una campagna, non necessariamente interi pin indipendenti. Le percentuali di release sono quelle tabulate; non sono gas to GB.

| Caso | Fuel | BU [% FIMA] | T media Thomas [K] | TD [%] | FGR [%] |
|---|---|---:|---:|---:|---:|
| ORNL 57-642 | UN | 1.18 | 1493 | 95 | 0.34 |
| ORNL 57-665-T | UN | 4.58 | 1286 | 95 | 1.36 |
| ORNL 57-665-M | UN | 4.58 | 1388 | 95 | 5.96 |
| ORNL 57-003-T | UN | 4.17 | 1485 | 95 | 6.00 |
| ORNL 57-003-3T | UN | 4.17 | 1572 | 95 | 11.50 |
| PW 26-231-127* | UN | 1.91 | 1807 | 96.1 | 30.80 |
| BMI B-2-3 | (U,Pu)N | 8.22 | 1294 | 94 | 3.70 |
| EBR C-5 | (U,Pu)N | 8.10 | 1139 | 94.1 | 1.56 |
| EBR K-4 | (U,Pu)N | 9.12 | 1119 | 97 | 0.80 |
| BMI B-3-7* | (U,Pu)N | 5.49 | 1907 | 88.5 | 21.70 |
| BMI B-3-8 | (U,Pu)N | 8.06 | 1798 | 89.8 | 12.90 |
| BMI 50-6 B2* | (U,Pu)N | 18.71 | 1275 | 83.9 | 27.00 |

*Punti contrassegnati con asterisco nella tabella originale, esclusi dal fit secondo Storms. I dati mostrano che burnup alto non implica necessariamente FGR alto. A parità nominale di BU 4.58% e TD 95%, ORNL 57-665-T e -M hanno FGR 1.36% e 5.96% rispettivamente a 1286 e 1388 K: un confronto utile, ma non un esperimento controllato della sola temperatura. Per un confronto con il modello locale occorre ricostruire T(r,z,t), produzione locale e integrare gli inventari, non imporre T media e confrontare direttamente con FGR integrale. Una possibile media spaziale, da non attribuire a Thomas senza verifica, è $\bar T=\int_V T\,dV/V$.

### Casi integrali modellati da Rizk e confronto con le simulazioni locali

Rizk 2025 [4], §4.3, Fig. 11: SP1 NBU-3 (UN, 0.81% FIMA, 87% TD, pin-average T 1830 K) ha FGR sperimentale circa 7.5% e simulato circa 4.9%; SNAP50 57-642 (UN, 1.18% FIMA, 95% TD, temperatura media circa 400 K inferiore a SP1) ha FGR sperimentale circa 0.35% e simulato circa 0.5%. I valori sono letture approssimate della figura, non risultati di nuove simulazioni. La T media di SNAP50 ricavata da questa differenza (~1430 K) non coincide necessariamente con quella di Thomas (1493 K). Matthews et al. 1988 [27], Tab. 3, riporta NBU-2 (0.74% FIMA) Xe 5.7%, Kr 5.0%; NBU-3 Xe 7.9%, Kr 7.1%. Rizk 2023 [12], §3.13.1, riporta invece 15% misurato per NBU-3 e circa 0.001% calcolato: possibile somma impropria delle percentuali Xe e Kr, non dimostrata; non utilizzare 15% come dato certo. Una frazione aggregata richiede ponderazione per le rispettive produzioni, non somma delle percentuali.

Dalla precedente lettura grafica di Rizk [4], Fig. 9, e Matthews [5], Fig. 4.5, a 1800 K le stime locali di FGR sono rispettivamente circa 2.5% e 6% per 1.1% FIMA e circa 3% e 8% per 3.2% FIMA (Matthews, curva $y=10^{-6}$). Questi valori sono trascritti dalla precedente analisi, non nuovamente digitalizzati. Non sono dati integrali misurati su AP3/ANP. La discordanza motiva un confronto separato della ritenzione intragranulare e del rilascio finale, senza attribuirla automaticamente a un unico parametro.

### Quanto conta la temperatura rispetto al burnup? Wallenius (2022) [26]

Wallenius [26], §2, pp. 2–3, Figg. 1–2, e §3, pp. 3–5, Figg. 4–9, elabora una correlazione empirica a partire da dati di irraggiamento con bonding Na ed He.

- Tra 3 e 9% FIMA la soglia per superare 1% di FGR si colloca indicativamente tra 1150 e 1400 K; oltre 10% FIMA la soglia sembra spostarsi verso temperature inferiori.
- Nel database esaminato la dipendenza dalla temperatura risulta più forte di quella dal burnup. Questo non significa che il burnup sia irrilevante.
- Per combustibili con basso contenuto di ossigeno (ordine di 500 ppm o meno), a 1200 K o meno la correlazione prevede FGR trascurabile fino a 10% FIMA (Fig. 8). È una predizione condizionata alla composizione, non un limite universale misurato.
- L'autore propone che le impurità di ossigeno riducano la barriera efficace di migrazione del gas e contribuiscano alla dispersione dei dati. Si tratta di interpretazione e correlazione empirica, da verificare indipendentemente, non di una misura diretta della diffusività Xe in funzione dell'ossigeno.

Queste considerazioni aiutano a comprendere perché JOYO (200 ppm O) possa presentare FGR contenuto a burnup maggiore di AP3. ANP ha un contenuto di ossigeno riportato di 1700 ppm [21]; per AP3 il dato rimane da verificare. Temperatura, composizione, bonding, densità e connettività dei pori cambiano simultaneamente: non si può isolare quantitativamente l'effetto di una sola variabile dai confronti disponibili. Wallenius tratta il FGR finale, non il gas to GB. Nessuna nuova simulazione o modifica a L3/N10.

## Approfondimento JOYO — rapporto primario JNC TN9400 2002-001 e recoil release (9 dicembre 2026)

Il rapporto giapponese di Tanaka, Maeda e Koyama [28] (gennaio 2002), precedente all'articolo [24], documenta le prove distruttive post-irraggiamento sui due pin di nitruro misto (U,Pu)N L413 e L414. I numeri di pagina seguenti sono quelli stampati nel rapporto (pagina PDF = pagina stampata + 11). Si tratta della stessa campagna JOYO, non di un nuovo esperimento indipendente. La fonte è il PDF `JNC-TN9400-2002-001.pdf` fornito dall'utente, in particolare §§2.1–2.3, 3.2, 3.3.8, 3.4–3.5, 4.1, 4.4 e 4.6.

### 1. Condizioni di irraggiamento e temperatura del combustibile

Tab. 2.4 (p. 36), valori originali delle temperature in °C, qui convertiti anche in K (arrotondati all'unità). Le condizioni di irraggiamento sono indicate come provvisorie dagli autori. Le temperature fuel surface e centerline sono calcolate con il codice FUTUER assumendo condizioni BOL e dati nominali di fabbricazione, non misurate né medie temporali. Il rapporto completa l'informazione mancante nell'articolo del 2004.

| Campione | L41332 | L41423 | L41441 | L41452 |
|---|---:|---:|---:|---:|
| X/L | 0.49 | 0.06 | 0.50 | 0.95 |
| D.F.C.B. [mm] | 98.0 | 11.7 | 100.5 | 190.6 |
| BU [GWd/t], Tab. 2.4 | 40 | 38 | 39 | 36 |
| Potenza lineare di picco [kW/m] | 72 | 73 | 76 | 70 |
| T cladding a metà spessore [°C] | 540 | 430 | 540 | 620 |
| T superficie fuel [°C] | 1470 | 1060 | 1180 | 1230 |
| T centro fuel [°C] | 1790 | 1420 | 1530 | 1550 |
| T superficie fuel [K] | 1743 | 1333 | 1453 | 1503 |
| T centro fuel [K] | 2063 | 1693 | 1803 | 1823 |

Tabb. 2.2–2.3, pp. 34–35, e Fig. 2.3, p. 43: storia di irraggiamento per i cinque cicli, durata totale 276 EFPD (6624 h equivalenti a piena potenza). I valori di potenza sono massimi del pin, non medie locali.

| Ciclo | 29 | 30 | 31 | 32 | 33 |
|---|---:|---:|---:|---:|---:|
| EFPD | 24 | 60 | 55 | 69 | 68 |
| L413 potenza BOC/EOC [kW/m] | 72/71 | 70/68 | 67/66 | 67/65 | 66/65 |
| L414 potenza BOC/EOC [kW/m] | 76/75 | 73/72 | 71/69 | 70/69 | 70/68 |

La distinzione tra 75 kW/m arrotondati in [24] e 72/76 kW/m nei due pin è quindi esplicitata. Tab. 3.4 (p. 40): burnup misurato su L41334 e L41443, sezioni distinte da quelle EPMA, rispettivamente 4.33 ± 0.09 e 4.39 ± 0.10 at.% (39.0 ± 0.8 e 39.5 ± 0.9 GWd/t). Non assegnare questi valori misurati uniformemente a tutti i punti del pin. Tab. 2.1 (p. 33): stack attivo 200.1/198.8 mm, diametro pellet 7.28/7.43 mm, altezza pellet 8 mm, gap diametrale 0.32/0.17 mm, densità 84.8/86.0% TD, smear density 77.8/82.2% TD, N/M 1.001/1.013, arricchimento U-235 19.39 wt.% per entrambi, contenuto Pu 18.62 wt.% secondo la voce di tabella, O 0.02 wt.%.

### 2. Profili EPMA: quattro sezioni, otto direzioni radiali

Le Figg. 3.47–3.50 (pp. 90–91) riportano la concentrazione di Xe mediante SXMA (shielded X-ray microprobe analyzer, equivalente qui a EPMA), per due direzioni L-1/L-2 in ogni sezione, rispetto alla produzione calcolata con ORIGEN2. L41441 corrisponde alla sezione centrale discussa in [24], Fig. 9. Tab. 3.2 (p. 38) riporta i riferimenti di produzione locali, ottenuti correggendo per il rapporto tra burnup locale e massimo.

| Campione | BU calcolato [GWd/t] | Xe prodotto locale [mol/cm³] | Xe rilevato al centro [%] | Xe rilevato alla superficie [%] | Media radiale [%] |
|---|---:|---:|---:|---:|---:|
| L41332 | 39.460 | 5.340e-4 | 53.2 | 91.3 | 79.3 |
| L41423 | 38.420 | 5.196e-4 | 41.2 | 91.7 | 78.9 |
| L41441 | 39.367 | 5.324e-4 | 38.8 | 90.2 | 83.5 |
| L41452 | 35.983 | 4.867e-4 | 31.9 | 90.4 | 77.3 |

Produzione integrale ORIGEN2: L413 = 3.772e-3 mol/pin (volume stack 7.063 cm³), L414 = 3.948e-3 mol/pin (7.413 cm³). I valori di produzione e burnup provengono dalla tabella; le percentuali EPMA sono ricavate dalla digitalizzazione approssimativa precedente, salvata in `JOYO_Xe_EPMA_digitized.csv`. Non sono percentuali tabulate dagli autori. In questa nota sono state ricalcolate le medie dal CSV, interpolando linearmente le due direzioni sul medesimo raggio normalizzato ed estendendo costantemente i valori estremi laddove necessario. Con $x=r/R$ e produzione uniforme nella sezione:

$$
f_{EPMA}(x)=100\,c_{Xe,EPMA}(x)/c_{Xe,prod},\qquad \bar f_{EPMA}=2\int_0^1 x f_{EPMA}(x)\,dx.
$$

Il centro del pellet contribuisce poco alla media volumetrica; ad esempio la regione $r/R<0.5$ occupa soltanto il 25% della sezione. L'80.5% pubblicato in [24] è integrale sul pin L414 (3.18e-3 / 3.95e-3 mol/pin), non il valore della periferia né quello locale a una singola T. L413 ha una sola sezione analizzata: [28], p. 23, esclude un'integrazione assiale affidabile per quel pin. Le percentuali centrali molto inferiori alla media (32–53%) indicano un forte deficit locale di segnale, non un FGR locale misurato.

Controllo della ricostruzione assiale: usando i pesi di lunghezza 0.280, 0.445, 0.275 per le tre sezioni di L414 (confini ai punti medi, come in Eq. 4.2 e Fig. 4.3), la media delle frazioni pesata anche con la produzione locale è 80.63%. Se invece si integra la concentrazione EPMA con il volume nominale 7.413 cm³ e si normalizza all'inventario ORIGEN2 globale 3.948e-3 mol, si ottiene circa 78.16%. La differenza deriva anche dal fatto che la produzione locale ricostruita non integra esattamente all'inventario globale tabulato. Non sostituire la misura integrale pubblicata con queste ricostruzioni approssimate senza riconciliare la normalizzazione e i dati originali.


**Profilo medio delle due direzioni su griglia comune (percentuale di Xe prodotto locale, ricalcolato dal CSV):**

| r/R | L41332 | L41423 | L41441 | L41452 |
|---:|---:|---:|---:|---:|
| 0.0 | 53.2 | 41.2 | 38.8 | 31.9 |
| 0.1 | 56.4 | 38.1 | 39.7 | 34.5 |
| 0.2 | 59.2 | 41.5 | 41.1 | 37.1 |
| 0.3 | 64.5 | 51.6 | 47.7 | 47.2 |
| 0.4 | 70.4 | 55.6 | 63.0 | 52.6 |
| 0.5 | 72.7 | 65.3 | 75.4 | 70.5 |
| 0.6 | 81.5 | 84.5 | 87.3 | 78.3 |
| 0.7 | 85.4 | 88.9 | 95.5 | 88.6 |
| 0.8 | 82.2 | 91.9 | 99.3 | 86.6 |
| 0.9 | 83.8 | 90.0 | 94.1 | 90.1 |
| 1.0 | 91.3 | 91.7 | 90.2 | 90.4 |

### 3. Gas partition: cosa possiamo davvero dedurre dall'EPMA

Per L414: EPMA 80.51%, FGR misurato 5.2%, residuo per differenza 14.29%. Il massimo teorico dell'inventario intragranulare trattenuto è 94.8% del prodotto se tutto il gas non rilasciato fosse intragranulare; non è una stima sperimentale della partition. Può essere superiore a 80.5% se le grandi dislocation bubbles sono sottostimate, ma l'EPMA può includere anche gas in piccole cavità intergranulari. Il rapporto [28], §4.4, p. 22, richiama la diminuzione della resa X quando la cavità supera circa 0.05 µm di diametro e assume bolle intragranulari prevalentemente di 0.01–0.04 µm; cita l'assenza di rivelazione per le grandi bolle al GB oltre circa 0.1 µm. Questa ipotesi non è necessariamente valida per le grandi P2 di Ronchi o le dislocation bubbles simulate. Non è una curva di efficienza EPMA misurata per JOYO, né implica che tutte le bolle di diametro >100 nm siano invisibili.

Un confronto del modello multisize con l'esperimento dovrebbe idealmente passare attraverso un operatore di osservazione:

$$
f_{EPMA}=\eta_{sol}f_{sol}+\eta_b f_b+\sum_i\eta_{d,i}f_{d,i}+\eta_{gb}f_{gb}+\eta_{pore}f_{pore}.
$$

Le efficienze dipendono da dimensione, geometria e preparazione del campione; non sono note quantitativamente. Il deficit 19.49% non è un target esatto di gas to GB: include gas non rivelato in varie popolazioni e gas rilasciato per percorsi anche non diffusivi. Il residuo 14.29% non è una misura esclusiva delle grain-face bubbles. Per esempio, nell'ipotesi limite di completa visibilità di soluzione/bulk e completa invisibilità delle altre cavità, $f_d+f_{gb}+f_{pore}=14.29\%$; se le efficienze sono intermedie il vincolo cambia. Non si può identificare univocamente ciascuna popolazione con i soli due osservabili EPMA e FGR.

### 4. Grain size, porosità e assenza di percolazione globale

Tab. 3.3, p. 39, e Figg. 3.54–3.57, pp. 95–96: diametri medi equivalenti in sezione, senza evidente crescita dei grani al centro.

| Campione | Centro [µm] | Posizione intermedia lato L-1 [µm] | Periferia lato L-1 [µm] |
|---|---:|---:|---:|
| L41332 | 3.80 | 3.42 | 3.08 |
| L41423 | 3.41 | 3.66 | 3.76 |
| L41441 | 4.06 | 4.06 | 3.86 |
| L41452 | 3.51 | 3.34 | 3.62 |

Per JOYO è quindi ragionevole esplorare $r_{gr}\sim1.5$–$2\,\mu$m invece dei 6 µm dei casi L3/N10 di riferimento; si tratta di metà del diametro equivalente 2D, non di un raggio 3D direttamente misurato. Il tempo diffusivo caratteristico scala come $r_{gr}^2/D_g$, quindi 6 → 2 µm riduce di un fattore 9 tale scala, a D fissata, ma non determina direttamente il FGR. Occorre considerare la stereologia e la definizione di raggio nel modello.

Tab. 3.1 e Figg. 3.2–3.10, pp. 37, 46–54, §3.2.2 pp. 9–10: distribuzioni di area dei pori osservati otticamente e frazioni areali; cinque regioni A–E attraversano il diametro. La soglia di 10 µm di diametro equivalente viene adottata per escludere grandi pori e parte delle cricche, e tentare di evidenziare le cavità formate sotto irraggiamento. La separazione non identifica in modo univoco l'origine di ogni poro. Non sono distribuzioni TEM di nanobolle. Le classi degli istogrammi sono in area equivalente (µm²), non raggio.

| Campione | Porosità totale periferia A [% area] | Totale centro C [% area] | Cavità <10 µm periferia A [% area] | Cavità <10 µm centro C [% area] |
|---|---:|---:|---:|---:|
| L41332 | 23.5 | 45.0 | 12.6 | 35.2 |
| L41423 | 15.9 | 37.9 | 10.1 | 25.1 |
| L41441 | 10.0 | 37.1 | 7.8 | 30.7 |
| L41452 | 17.1 | 43.3 | 10.0 | 33.3 |

Le frazioni sono locali, non swelling volumetrico totale. Le due periferie possono differire, specialmente per L41332. Le foto ottiche 3.1–3.17 (pp. 109–125) e l'immagine a elettroni secondari 3.18 (p. 126, L41423, barra 30 µm) illustrano la microstruttura. §4.4, pp. 22–24: gli autori osservano precipitazione e crescita di bolle ai GB e triple junctions soprattutto al centro, ma non una rete di cavità concatenate fino alla superficie del pellet nella regione osservata. Interpretano quindi il basso FGR come compatibile con gas trattenuto in porosità chiusa. L'assenza di una rete percolante nelle immagini non è una prova di assenza assoluta di percorsi in tutto il volume; sono presenti interconnessioni locali, cricche e pori periferici comunicanti. L414 presenta più collegamenti periferici e cricche passanti secondo gli autori (p. 24), possibile spiegazione del FGR 5.2% maggiore di L413 (3.3%).

### 5. Recoil release, porosità aperta e distinzione rispetto a D3

**Chiarimento fisico:** il direct recoil è athermal release: un prodotto di fissione nato vicino a una superficie libera può attraversarla per la propria energia cinetica, senza migrazione termicamente attivata. Il knock-out può espellere un atomo di gas già presente per trasferimento di energia da particelle energetiche. Entrambi sono distinti dalla diffusività atermica $D_3$ (atomic mixing da cascate di spostamento), che descrive il trasporto statistico all'interno della matrice. La re-solution di gas da una bolla verso la matrice non è di per sé FGR. Direct recoil in un poro chiuso trasferisce gas a tale inventario, non al plenum; solo se il percorso comunica con il volume libero si ottiene rilascio integrale. Questi sono chiarimenti fisici generali, non misure separate dei tre contributi per JOYO.

Bauer et al. [29], citati in [28], §4.4, p. 23, Fig. 4.4 (p. 105, riproduzione di Fig. 8 di Bauer), suggeriscono che a bassa porosità iniziale prevalga il recoil dalle superfici geometriche del pellet; sopra circa 15% di porosità, il rilascio attraverso la porosità connessa alla superficie aumenta. La soglia è empirica per i campioni e le condizioni considerate, non un criterio universale di percolazione, né equivalente alla soglia del 50% di coverage delle grain-face bubbles. La porosità aperta si definisce per connettività, non per una dimensione minima di 1 µm. Può comprendere pori di fabbricazione, cricche e canali intergranulari accessibili, compatibilmente con la tecnica di misura.

La figura riporta una linea di riferimento per il recoil dalla superficie geometrica intorno a 0.5 sulla scala originale; **attenzione**: Tanaka descrive il proprio confronto come FGR per unità di burnup e i punti aggiunti L413/L414 sono circa 0.8 e 1.2, coerenti con 3.3/4.3 e 5.2/4.3. L'ordinata inglese riprodotta da Bauer reca soltanto 'Fission Gas Release, percent'. Non interpretare quindi 0.5 come FGR integrale di JOYO o adottare una correlazione quantitativa prima di aver recuperato il lavoro originale di Bauer. Gli autori usano la porosità nominale pre-irraggiamento (15.2/14.0%) e interpretano il FGR osservato come somma di recoil e rilascio attraverso pori adiacenti a superfici e cricche passanti. Non attribuiscono quantitativamente il rilascio ai singoli meccanismi.

### 6. Confronto con Coquerelle e ricostruzione termica preliminare

[28], p. 23, richiama Coquerelle e Walker [15] per DN1, 115 kW/m e 1.1 at.%: circa 50% di Xe uscito dai grani fino a r/R=0.85, <15% in periferia e 30–35% integrato sulla sezione. [15] riporta circa 45% nella zona interna (si conserva la differenza di arrotondamento tra fonti). Tanaka attribuisce la maggiore ritenzione di JOYO alla minore potenza e temperatura; non è una prova che la sola temperatura spieghi la differenza. Microstruttura, porosità connessa, impurità, bonding e storia termica sono possibili fattori concorrenti. Il deficit EPMA di JOYO al centro può superare quello di Coquerelle pur in presenza di FGR integrale molto più basso, evidenziando la distinzione tra deficit locale e rilascio al plenum.

Per associare provvisoriamente i profili EPMA a T si può assumere $T(x)=T_c-(T_c-T_s)x^2$, con i valori BOL di Tab. 2.4. È un'approssimazione per generazione uniforme e conducibilità costante, non il profilo calcolato dagli autori né la storia di irraggiamento. L41332 ha T BOL maggiore ma segnale EPMA centrale maggiore dei campioni L414: non si ottiene un'unica curva ritenzione–T. §4.6, pp. 25–27, discute la rilocazione dei frammenti, favorita dal gap iniziale più largo di L413, come possibile causa di differente evoluzione termica e distribuzione non assialsimmetrica. §4.1.2, pp. 17–18, osserva assenza di marcata crescita dei grani e di ristrutturazione tipica di MOX, suggerendo temperature effettive contenute; non assume che le temperature BOL rimangano costanti.

**Conclusione per L3/N10:** prima di calibrare la diffusività o il trapping per ottenere FGR 3–5% a JOYO, distinguere trasporto fuori dal grano, inventario nelle cavità e percolazione/rilascio, oltre al contributo atermico diretto. Il modello attuale ha un GB assorbente e collega il rilascio alla saturazione della grain-face coverage; non descrive esplicitamente connettività dei pori di fabbricazione, cricche e recoil diretto. Non assumere che tutto il gas che raggiunge il GB raggiunga il plenum, né che il FGR abbia necessariamente attraversato il GB. Queste sono indicazioni per approfondire la fisica, non decisioni di implementazione. Dataset CSV precedente conservato; nessuna nuova calibrazione o simulazione. La digitalizzazione precedente non è stata rifatta punto per punto; sono state ricontrollate le tabelle e ricalcolate le integrazioni dal CSV. Il rapporto originale di Bauer non è stato esaminato in questa sede.


## Database FGR integrale consolidato e confronto FGR–temperatura (9 dicembre 2026)

Questa nota amplia le sezioni precedenti con tutti i punti quantitativi di FGR integrale raccolti nelle discussioni di oggi e con le nuove campagne individuate nel report Deep Research `deep-research-report (5).md`. I dati non costituiscono un database esaustivo di Storms; sono un sottoinsieme selezionato. Le righe duplicate fra le precedenti tabelle sono riportate una sola volta nel CSV/grafico. I valori sperimentali sono trascritti dalle precedenti verifiche e dal Research Log, non nuovamente estratti uno per uno dai PDF primari in questa sessione.

### 1. Dati di FGR finale e temperature

**Definizione di T:** i dati Storms [25] utilizzano la media fuel calcolata secondo Thomas; per SP1 NBU-3 si usa la temperatura media approssimata del pin di Rizk [4]. Non è garantita la medesima ponderazione spaziale/temporale. SNAP-50 W17–W19 riporta la temperatura media del cladding, JOYO un intervallo spaziale BOL e BOR-60 due temperature massime (BOL ed EOL). Non usare tali temperature indistintamente come T locale o T media. Le frazioni FGR sono riportate nella convenzione della fonte, in alcuni casi specifiche dello Xe. Per JOYO, BU 4.3% è il picco; per BOR-60 si riporta il BU medio e, nelle note, quello massimo. Le percentuali HFIR sono quelle delle cinque capsule discusse in chat, con temperatura e burnup noti soltanto come intervalli della campagna in questa raccolta: non è stata verificata la corrispondenza individuale.

| Caso | Fuel | BU [% FIMA] | T [K] | Definizione T | TD [%] | FGR [%] | Fonte / note |
|---|---|---:|---|---|---:|---:|---|
| ORNL 57-669-T | UN | 2.72 | 1196 | Media fuel, Thomas | 95 | 0.05 | [25], Tab. 1 |
| ORNL 57-665-T | UN | 4.58 | 1286 | Media fuel, Thomas | 95 | 1.36 | [25], Tab. 1 |
| ORNL 57-669-B | UN | 2.72 | 1289 | Media fuel, Thomas | 95 | 0.02 | [25], Tab. 1 |
| ORNL 57-665-B | UN | 4.58 | 1330 | Media fuel, Thomas | 95 | 1.78 | [25], Tab. 1 |
| ORNL 57-669-M | UN | 2.72 | 1338 | Media fuel, Thomas | 95 | 0.13 | [25], Tab. 1 |
| ORNL 57-665-M | UN | 4.58 | 1388 | Media fuel, Thomas | 95 | 5.96 | [25], Tab. 1 |
| ORNL 57-612-M | UN | 2.54 | 1400 | Media fuel, Thomas | 95 | 0.37 | [25], Tab. 1 |
| ORNL 57-642 | UN | 1.18 | 1493 | Media fuel, Thomas | 95 | 0.34 | [25], Tab. 1 |
| ORNL 57-003-T | UN | 4.17 | 1485 | Media fuel, Thomas | 95 | 6 | [25], Tab. 1 |
| ORNL 57-003-2T | UN | 4.17 | 1547 | Media fuel, Thomas | 95 | 10.3 | [25], Tab. 1 |
| ORNL 57-003-B | UN | 4.17 | 1547 | Media fuel, Thomas | 95 | 12.6 | [25], Tab. 1 |
| ORNL 57-003-3T | UN | 4.17 | 1572 | Media fuel, Thomas | 95 | 11.5 | [25], Tab. 1 |
| ORR-UN-4 M11 | UN | 2.76 | 1588 | Media fuel, Thomas | 84.6 | 4.3 | [25], Tab. 1 |
| PW 26-231-127 | UN | 1.91 | 1807 | Media fuel, Thomas | 96.1 | 30.8 | [25], Tab. 1; * escluso dal fit |
| EBR K-4 | (U,Pu)N | 9.12 | 1119 | Media fuel, Thomas | 97 | 0.8 | [25], Tab. 1 |
| EBR C-5 | (U,Pu)N | 8.1 | 1139 | Media fuel, Thomas | 94.1 | 1.56 | [25], Tab. 1 |
| BMI B-1-4 | (U,Pu)N | 5.85 | 1187 | Media fuel, Thomas | 94 | 2.1 | [25], Tab. 1 |
| BMI B-2-2 | (U,Pu)N | 5.48 | 1281 | Media fuel, Thomas | 94 | 5 | [25], Tab. 1 |
| BMI B-2-3 | (U,Pu)N | 8.22 | 1294 | Media fuel, Thomas | 94 | 3.7 | [25], Tab. 1 |
| BMI B-1-3 | (U,Pu)N | 3.6 | 1365 | Media fuel, Thomas | 81.4 | 13.4 | [25], Tab. 1 |
| BMI B-3-8 | (U,Pu)N | 8.06 | 1798 | Media fuel, Thomas | 89.8 | 12.9 | [25], Tab. 1 |
| BMI B-3-7 | (U,Pu)N | 5.49 | 1907 | Media fuel, Thomas | 88.5 | 21.7 | [25], Tab. 1; * escluso dal fit |
| BMI 50-6 B2 | (U,Pu)N | 18.71 | 1275 | Media fuel, Thomas | 83.9 | 27 | [25], Tab. 1; * escluso dal fit |
| SP1 NBU-3 | UN | 0.81 | 1830 | Media pin fuel | 87 | 7.9 | [27], Tab. 3; [4], Fig. 11; Xe, T ≈ |
| SP1 NBU-2 | UN | 0.74 | — | Non disponibile | — | 5.7 | [27], Tab. 3; Xe, Kr 5.0% |
| 26-602-W17 | UN | 0.97 | 1214 | Media cladding | 95.4 | 0.02 | [30]; Xe, 5940 h |
| 26-602-W18 | UN | 0.91 | 1366 | Media cladding | 95.6 | 0.2 | [30]; Xe, 5940 h |
| 26-602-W19 | UN | 0.86 | 1339 | Media cladding | 94.8 | 0.08 | [30]; Xe, 5940 h |
| JOYO L413 | (U,Pu)N | 4.3 (picco) | 1743–2063 | Superficie–centro BOL (inviluppo) | 84.8 | 3.3 | [24,28] |
| JOYO L414 | (U,Pu)N | 4.3 (picco) | 1333–1823 | Superficie–centro BOL (inviluppo) | 86 | 5.2 | [24,28] |
| BOR-60 45% PuN phase 1 | (U,Pu)N | 4.7 (medio) | 1253–1763 | T max EOL–BOL | — | 22.4 | [31], Tabb. 3.2, 5.2; peak BU 5.4% |
| BOR-60 45% PuN phase 2 | (U,Pu)N | 8.2 (medio) | 1206–1763 | T max EOL–BOL | — | 19.1 | [31], Tabb. 3.2, 5.2; peak BU 9.4% |
| BOR-60 60% PuN phase 1 | (U,Pu)N | 6.1 (medio) | 1423–2033 | T max EOL–BOL | — | 8.3 | [31], Tabb. 3.2, 5.2; peak BU 7% |
| BOR-60 60% PuN phase 2 | (U,Pu)N | 10.6 (medio) | 1383–2033 | T max EOL–BOL | — | 19.4 | [31], Tabb. 3.2, 5.2; peak BU 12.1% |
| HFIR MiniFuel value 1 | U(C,N), some Gd | ≈0.6–1 (campagna) | 683–733 | Intervallo T campagna | — | 0.16 | [32]; T e BU non associati individualmente |
| HFIR MiniFuel value 2 | U(C,N), some Gd | ≈0.6–1 (campagna) | 683–733 | Intervallo T campagna | — | 2.09 | [32]; T e BU non associati individualmente |
| HFIR MiniFuel value 3 | U(C,N), some Gd | ≈0.6–1 (campagna) | 683–733 | Intervallo T campagna | — | 3.49 | [32]; T e BU non associati individualmente |
| HFIR MiniFuel value 4 | U(C,N), some Gd | ≈0.6–1 (campagna) | 683–733 | Intervallo T campagna | — | 0.03 | [32]; T e BU non associati individualmente |
| HFIR MiniFuel value 5 | U(C,N), some Gd | ≈0.6–1 (campagna) | 683–733 | Intervallo T campagna | — | 0.08 | [32]; T e BU non associati individualmente |

I valori di BOR-60 sono riportati come coppie di condizioni per due composizioni, con le fasi della campagna distinte senza assumerle statisticamente indipendenti. La massima temperatura del fuel diminuisce da 1763 a 1253/1206 K per il nitruro con 45% PuN, e da 2033 a 1423/1383 K per quello con 60% PuN. Gli autori attribuiscono il maggiore rilascio del primo materiale nella prima fase alla maggiore porosità intergranulare. I punti di fase 1 e fase 2 non sono una curva FGR(T) dello stesso campione raffreddato: non si assume che il FGR cumulativo diminuisca in un pin integro. La genealogia dei singoli pin e le basi di normalizzazione vanno confermate nei report originali. Nel caso JOYO L413 il dato termico si riferisce alla sola sezione L41332; per L414 l'inviluppo comprende le tre sezioni della Tab. 2.4 [28]. La T alta BOL non equivale alla temperatura mantenuta durante 276 EFPD.

Per ORNL 57-642 non si conta nuovamente lo stesso esperimento SNAP50 57-642 di Rizk 2025: Thomas 1493 K, FGR 0.34%, mentre Rizk riporta circa 1430 K e circa 0.35% sperimentale, con circa 0.5% simulato (lettura grafica). Per SP1 NBU-3 si mantiene il dato Xe 7.9% di Matthews 1988 (Kr 7.1%), non si aggiunge come altro esperimento il 7.5% approssimato da Rizk 2025 né il 15% di Rizk 2023 (incoerenza già discussa). Rizk 2025 simula circa 4.9% per SP1. Rizk 2023, Tab. 3.6, simula 5.2% e 4.5% per JOYO L413/L414, a fronte di 3.3% e 5.2% misurati; per SP1 NBU-3 circa 0.001%. Queste predizioni non entrano nel plot sperimentale.

### 2. Profili locali, gas partition e casi senza temperatura confrontabile

| Caso | BU [% FIMA] | T [K] | Osservabile | Risultato |
|---|---:|---|---|---|
| AP3.8 interno, zona III | 1.1 locale | circa 1090–1625 locale | Deficit Xe EPMA | circa 45% |
| AP3.8 periferia, zona IV | 1.1 locale | circa 885–1090 locale | Deficit Xe EPMA | circa 15% |
| AP3.8 sezione | 1.1 locale | profilo 885–1625 locale | Release integrato riportato dagli autori | 30–35%, accordo riferito con cromatografia |
| JOYO L414 whole pin | 4.3 picco | inviluppo locale BOL 1333–1823 | Deficit integrato EPMA / FGR / residuo | 19.49% / 5.2% / 14.29% |
| ANP/3.2 | 3.4 ipotizzato | non recuperata | Pores + deficit | 38.40% nello scenario ipotizzato; 18.21% deficit, 20.19% pores |
| BOR-60 | 9.4 e 12.1 picco | variabile, vedi tabella | Profilo radiale EPMA | Fig. 6.7, p. 170, [31]; Xe più trattenuto in periferia, da digitalizzare |
| Ronchi e Walker [20] | da recuperare | 1525–1715 locale (punti della Tab. 1) | EPMA + correzione per cavità | Ritenzione integrale completa secondo spettrometria; 17–35% attribuito alle grandi bolle |

I dati di AP3 non vengono disegnati come punti di FGR integrale: il 15% e 45% sono deficit locali, e 30–35% è un'integrazione di sezione, senza una temperatura media documentata per il confronto. Il raggio del pellet è 4.15 mm; il confine delle zone a 0.85 r0 corrisponde a circa 3.53 mm. L'intervallo termico periferico deriva dall'interpolazione dei nodi della Fig. 7 di [15] (885 K a r/r0=1, 1225 K a 0.75); 1090 K è una stima non un valore stampato. La campagna DN può aver subito temperature centrali fino a circa 2300 K prima della gap closure, seguita da una diminuzione di circa 400 K; questa storia generale non è una ricostruzione quantitativa specifica di AP3.8. Il deficit periferico potrebbe dipendere dalla storia termica, recoil, pori e sottostima EPMA. La presenza di un piccolo foro centrale in AP3 e la ristrutturazione sono già documentate nelle sezioni precedenti. ANP/3.2 rimane distinto da ANP6; i valori 18.21/38.40% sono stime condizionate a BU, resa e STP, non FGR misurato. Il riferimento alla failure di ANP proviene da [7], p. 199; il legame con la sezione analizzata e le perdite non è ricostruito quantitativamente.

I profili locali di JOYO sono già riportati nella sezione precedente, inclusi i dati termici BOL della Tab. 2.4 [28]. Il profilo radiale BOR-60 [31] è un ulteriore riferimento indipendente da approfondire; per ora non è stata effettuata la digitalizzazione e non si ricava un nuovo gas to GB numerico.

### 3. Grafico e interpretazione

![FGR sperimentale vs temperatura](UN_FGR_vs_temperature.png)

File dati associato: [UN_FGR_integral_data.csv](UN_FGR_integral_data.csv). Contiene 39 record, di cui 38 rappresentati nel grafico (SP1 NBU-2 non ha T disponibile). I cerchi e i quadrati rappresentano UN e (U,Pu)N con temperatura media fuel; i triangoli indicano la temperatura media del cladding. I segmenti JOYO descrivono l'inviluppo delle temperature locali BOL, quelli BOR-60 collegano le T massime BOL/EOL per lo stesso risultato FGR; i segmenti HFIR indicano il solo intervallo di campagna. Non sono barre d'errore né curve sperimentali di dipendenza del rilascio dalla T. Il colore di punti e segmenti JOYO/BOR-60 indica BU, mentre il BU dei singoli dati HFIR non è associato in questa raccolta. I tre punti contrassegnati con * sono mantenuti come dati riportati da Storms ma esclusi dal suo fit secondo la precedente lettura. Non si aggiungono punti duplicati da correlazioni o simulazioni. Non è stato eseguito alcun fit.

**Considerazione dell'utente:** in generale sopra circa 1400 K il FGR sembra aumentare fino a circa 10%. Il sottoinsieme UN ORNL ad alto burnup (circa 4.2–4.6% FIMA, 95% TD) mostra valori 1.36–1.78% a 1286–1330 K, 5.96% a 1388 K, 6% a 1485 K, 10.3–12.6% a 1547–1572 K. A BU inferiore (circa 1–3% FIMA) si osservano però anche valori <1% a 1400–1493 K, mentre SP1 NBU-3 raggiunge 7.9% a circa 1830 K. Il punto PW a 1807 K supera 30%, e nei nitruri misti si raggiungono 13.4% già a 1365 K (81.4% TD) e 27% a 1275 K (18.71% FIMA, 83.9% TD; punto anomalo). Quindi 1400 K non è una soglia fisica universale e 10% non è un limite superiore; la temperatura è un fattore importante ma BU, porosità, grain size, impurità, bonding e storia termica non sono controllati simultaneamente. I valori di BOR-60 e JOYO non vanno inclusi in un fit in funzione della T media usando l'estremo BOL/EOL o il centro dell'intervallo.

Wallenius [26] trova con la propria correlazione che tra 3 e 9% FIMA la soglia per FGR >1% ricade approssimativamente tra 1150 e 1400 K; per fuel low-O (circa <=500 ppm) a T <=1200 K prevede FGR molto contenuto fino a 10% FIMA. La sensibilità alla temperatura è più forte di quella al BU nell'ambito della correlazione, e la concentrazione di O è proposta come spiegazione della dispersione. Non sono limiti sperimentali universali e riguardano il release finale, non il trasferimento fuori dal grano.

### 4. Altri dataset da recuperare

Il report Deep Research identifica NASA TM X-2890 [33], due campioni UN a circa 93% TD (intervalli termici riportati 425–1323 e 552–1502 K, fino a circa 7.8% BU), con misure online di release e sviluppo di porosità interconnessa ad alta T. Non sono ancora estratti valori di FGR cumulativo associabili in modo univoco a T/BU: i rate di rilascio delle specie radioattive non sono automaticamente equivalenti a un FGR finale di Xe stabile. ORNL-4461 (DOI 10.2172/4467048), SP-100/SP-3/FSP-1 e SNAP-50/CANEL sono ulteriori fonti da estrarre pin-by-pin. ROADRUNNER [34] (873/1173/1473 K, target 3.75/6/7.5% FIMA) è un programma da monitorare per futuri dati PIE; il paper di design non fornisce valori finali misurati di FGR.

**Implicazione per SCIANTIX:** conservare la distinzione tra inventario netto uscito dalla regione intragranulare, trasferimento cumulativo attraverso il GB, accumulo in cavità e FGR al plenum. La buona riproduzione del solo FGR non prova la correttezza del trasporto intragranulare. Il dataset JOYO suggerisce una quota di deficit EPMA di circa 20%, ma l'inventario nel GB non è misurato separatamente. La simulazione locale L3/N10 a T costante non è direttamente confrontabile con il FGR integrale a T media, perché la dipendenza dalla temperatura e dalla microstruttura è non lineare. Un confronto integrale richiede ponderazione per la produzione locale, ricostruzione T(r,z,t), e condizioni geometriche coerenti. Nessuna nuova simulazione o modifica ai modelli in questo aggiornamento.


## Bibliografia

[1] C. Ronchi and P. T. Elton, “Radiation re-solution of fission gas in uranium dioxide and carbide,” *Journal of Nuclear Materials*, vol. 140, pp. 228–244, 1986. DOI: [10.1016/0022-3115(86)90205-9](https://doi.org/10.1016/0022-3115(86)90205-9).

[2] C. Ronchi, J. van de Laar, and H. Blank, “The Sodium-Bonding Pin Concept for Advanced Fuels. Part III: Calculations of the Swelling Performance,” *Nuclear Technology*, vol. 68, no. 1, pp. 48–65, 1985. DOI: [10.13182/NT85-A33566](https://doi.org/10.13182/NT85-A33566). (Fonte primaria citata in [1]; testo integrale non ancora esaminato.)

[3] T. Barani, G. Pastore, A. Magni, D. Pizzocri, P. Van Uffelen, and L. Luzzi, “Modeling intra-granular fission gas bubble evolution and coarsening in uranium dioxide during in-pile transients,” *Journal of Nuclear Materials*, vol. 538, art. 152195, 2020. DOI: [10.1016/j.jnucmat.2020.152195](https://doi.org/10.1016/j.jnucmat.2020.152195).

[4] J. T. Rizk, M. W. D. Cooper, P.-C. A. Simon, A. J. Schneider, D. A. Andersson, S. R. Novascone, and C. Matthews, “Mechanistic nuclear fuel performance modeling of uranium nitride,” *Journal of Nuclear Materials*, vol. 606, art. 155604, 2025. DOI: [10.1016/j.jnucmat.2024.155604](https://doi.org/10.1016/j.jnucmat.2024.155604).

[5] C. Matthews, C. O. Galvin, A. J. Schneider, and M. W. D. Cooper, “Finish development, test and then demonstrate new baseline fuel performance capability for UN fuel swelling models under steady-state and transient conditions,” Los Alamos National Laboratory, Rep. LA-UR-25-28152, 2025.

[6] M. Kosmidou, C. Matthews, A. J. Terricabras, H. T. Vo, W.-Y. Chen, J. T. White, C. A. Kohnert, D. D. Byler, D. A. Andersson, M. W. D. Cooper, and E. Kardoulaki, “Temperature dependency of dislocation evolution in Kr-irradiated Uranium mononitride (UN) through in-situ TEM observation and modeling,” *Acta Materialia*, vol. 288, art. 120824, 2025. DOI: [10.1016/j.actamat.2025.120824](https://doi.org/10.1016/j.actamat.2025.120824).

[7] C. Ronchi, I. L. F. Ray, H. Thiele, and J. Van de Laar, “Swelling analysis of highly-rated MX-type LMFBR fuels: II. Microscopic swelling behaviour,” *Journal of Nuclear Materials*, vol. 74, pp. 193–211, 1978.

[8] I. L. F. Ray and H. Blank, “Microstructure and fission gas bubbles in irradiated mixed carbide fuels at 2 to 11 a/o burnup,” *Journal of Nuclear Materials*, vol. 124, pp. 159–174, 1984. DOI: [10.1016/0022-3115(84)90020-5](https://doi.org/10.1016/0022-3115(84)90020-5).

[9] S. Kashibe, K. Une, and K. Nogita, “Formation and growth of intragranular fission gas bubbles in UO₂ fuels with burnup of 6–83 GWd/t,” *Journal of Nuclear Materials*, vol. 206, pp. 22–34, 1993.

[10] A. Schneider, J. Rizk, M. Kosmidou, C. Matthews, D. A. Andersson, and M. W. D. Cooper, “Radiation induced athermal diffusivity in uranium mononitride,” *Journal of Nuclear Materials*, vol. 601, art. 155313, 2024. DOI: [10.1016/j.jnucmat.2024.155313](https://doi.org/10.1016/j.jnucmat.2024.155313).

[11] A. J. Schneider, C. Matthews, D. A. Andersson, and M. W. D. Cooper, “Ab-initio informed cluster dynamics simulation of self- and Xe diffusivity in uranium mononitride under irradiation,” *Journal of Nuclear Materials*, vol. 620, art. 156360, 2026. DOI: [10.1016/j.jnucmat.2025.156360](https://doi.org/10.1016/j.jnucmat.2025.156360).

[12] J. T. Rizk, A. J. Schneider, M. W. D. Cooper, D. A. Andersson, and C. Matthews, “Development of Mechanistic Fission Gas Release and Swelling Models for UN Fuels in BISON,” Los Alamos National Laboratory, Rep. LA-UR-23-29157, July 2023 (PDF consultato: rev. 1, issued 2024-12-17).

[13] R. J. White, “The growth of intra-granular bubbles in post-irradiation annealed UO2 fuel,” in *Nuclear fuel behaviour modelling at high burnup and its experimental support*, IAEA-TECDOC-1233, IAEA, Vienna, July 2001, pp. 91–104, §4.2, pp. 97–99, Eqs. (5)–(8). [PDF IAEA](https://www-pub.iaea.org/MTCD/Publications/PDF/te_1233_prn.pdf).

[14] A. Djonovic, T. Barani, F. Bernachy-Barbe, L. Luzzi, and D. Pizzocri, “Modelling dislocation density evolution in UO₂ under irradiation,” *Journal of Nuclear Materials*, December 2026, art. 157084. DOI: [10.1016/j.jnucmat.2026.157084](https://doi.org/10.1016/j.jnucmat.2026.157084). In particolare §3.3, §4.1 e Figg. 1–3.

[15] M. Coquerelle and C. T. Walker, “Fission Gas Release and Microscopic Swelling in Highly Rated Advanced Fuels,” *Nuclear Technology*, vol. 48, no. 1, pp. 43–53, 1980. DOI: [10.13182/NT80-A32446](https://doi.org/10.13182/NT80-A32446).

[16] D. Pizzocri, G. Pastore, T. Barani, A. Magni, L. Luzzi, P. Van Uffelen, S. A. Pitts, A. Alfonsi, and J. D. Hales, “A model describing intra-granular fission gas behaviour in oxide fuel for advanced engineering tools,” *Journal of Nuclear Materials*, vol. 502, pp. 323–330, 2018. DOI: [10.1016/j.jnucmat.2018.02.024](https://doi.org/10.1016/j.jnucmat.2018.02.024).

[17] C. Baker, “The fission gas bubble distribution in uranium dioxide from high temperature irradiated SGHWR fuel pins,” *Journal of Nuclear Materials*, vol. 66, pp. 283–291, 1977. DOI: [10.1016/0022-3115(77)90117-9](https://doi.org/10.1016/0022-3115(77)90117-9).

[18] C. Ronchi and C. Sari, “Swelling analysis of highly rated MX-type LMFBR fuels. I. Restructuring and porosity behaviour,” *Journal of Nuclear Materials*, vol. 58, pp. 140–152, 1975. DOI: [10.1016/0022-3115(75)90100-2](https://doi.org/10.1016/0022-3115(75)90100-2). In particolare §2, Tab. 1, p. 141 e Fig. 1(d), p. 143.

[19] C. Ronchi, “Physical processes and mechanisms related to fission gas swelling in MX-type nuclear fuels,” *Journal of Nuclear Materials*, vol. 84, pp. 55–84, 1979. DOI: [10.1016/0022-3115(79)90150-8](https://doi.org/10.1016/0022-3115(79)90150-8). In particolare §3.2–3.3, Figg. 7–9, pp. 66–67, e §3.3(b), pp. 67–68.

[20] C. Ronchi and C. T. Walker, “Determination of xenon concentrations in nuclear fuels by electron microprobe analysis,” *Journal of Physics D: Applied Physics*, vol. 13, pp. 2175–2184, 1980. [Pagina dell'articolo IOP](https://iopscience.iop.org/0022-3727/13/12/004). In particolare §4, Tab. 1, p. 2183 e Fig. 6.

[21] H. Blank, K. Richter, M. Coquerelle, Hj. Matzke, M. Campana, C. Sari, and I. L. F. Ray, “Dense fuels in Europe,” *Journal of Nuclear Materials*, vol. 166, pp. 95–104, 1989. Tab. 1, p. 97.

[22] H. Blank, “Nonoxide Ceramic Nuclear Fuels,” in *Materials Science and Technology*, 1994, cap. 4 (in particolare Tab. 4-4, p. 216, e Tab. 4-18, p. 262). PDF allegato: `Blank1994_NonoxideCeramicNuclearFuels.pdf`.

[23] R. Perriot, C. Galvin, A. Schneider, and M. Cooper, “Pipe Diffusion Along Edge Dislocation in UO₂ and UN Nuclear Fuels,” presentation at the 2025 TMS Annual Meeting & Exhibition, 24 March 2025, Los Alamos National Laboratory. [Abstract ufficiale TMS/ProgramMaster](https://www.programmaster.org/PM/PM.nsf/ViewSessionSheets?OpenAgent=&ParentUNID=9793EB3CC45FD10285258B7D00423398); [programma ufficiale TMS 2025, p. 33](https://www.tms.org/TMS2025/downloads/TMS2025_TechnicalProgram.pdf#page=33). DOI e testo integrale non reperiti al 9 dicembre 2026.


[24] K. Tanaka, K. Maeda, K. Katsuyama, M. Inoue, T. Iwai, and Y. Arai, “Fission gas release and swelling in uranium–plutonium mixed nitride fuels,” *Journal of Nuclear Materials*, vol. 327, pp. 77–87, 2004. DOI: [10.1016/j.jnucmat.2004.01.002](https://doi.org/10.1016/j.jnucmat.2004.01.002).

[25] E. K. Storms, “An equation which describes fission gas release from UN reactor fuel,” *Journal of Nuclear Materials*, vol. 158, pp. 119–129, 1988. DOI: [10.1016/0022-3115(88)90161-4](https://doi.org/10.1016/0022-3115(88)90161-4). Tab. 1, pp. 120–122.

[26] J. Wallenius, “An improved correlation for gas release from nitride fuels,” *Journal of Nuclear Materials*, vol. 558, art. 153402, 2022. DOI: [10.1016/j.jnucmat.2021.153402](https://doi.org/10.1016/j.jnucmat.2021.153402).

[27] Riferimento Matthews et al. (1988), *Fabrication and testing of uranium nitride fuel for space power reactors*, Tab. 3. DOI: [10.1016/0022-3115(88)90029-3](https://doi.org/10.1016/0022-3115(88)90029-3).

[28] K. Tanaka, K. Maeda, and S. Koyama, *Post Irradiation Examination of Uranium-Plutonium Mixed Nitride Fuels for Fast Reactor — Destructive Examinations of Nitride Fuel*, Japan Nuclear Cycle Development Institute, Rep. JNC TN9400 2002-001, January 2002. [PDF JAEA](https://jopss.jaea.go.jp/pdfdata/JNC-TN9400-2002-001.pdf).

[29] A. A. Bauer et al., “Mixed-Nitride Fuel Irradiation Performance,” *Proceedings on Fast Reactor Fuel Element Technology*, 1971, p. 785. Fonte citata in [28], ref. [29], e Fig. 4.4; originale non consultato in questa sede.

[30] DeCrescente et al., *Uranium Nitride Fuel Development, SNAP-50*, PWAC-488 (1965), dati ripresi dalla documentazione BISON, [Pratt and Whitney CANEL SNAP-50 Experiments](https://mooseframework.inl.gov/bison/nitride/PW-CANEL/SNAP50/doc/PWCANEL_SNAP50.html). Report primario non ricontrollato in questa sessione.

[31] IAEA, *IAEA-TECDOC-1689* (2012), [PDF](https://www-pub.iaea.org/mtcd/publications/pdf/tecdoc-cd-1689/PDF/TECDOC_1689.pdf), Tabb. 3.2, 5.2 e §6.3, Fig. 6.7, p. 170; dati BOR-60 ripresi dalla precedente ricerca.

[32] J. M. Harp et al., *Postirradiation Examination from Separate Effects Irradiation Testing of Uranium Nitride Kernels and Coated Particles* (2021). [Scheda ORNL](https://www.ornl.gov/publication/postirradiation-examination-separate-effects-irradiation-testing-uranium-nitride). Identificazione individuale delle capsule e associazione T/BU da verificare.

[33] NASA TM X-2890 (1973), *Fission-Gas-Release Rates from Irradiated Uranium Nitride Specimens*, [NASA NTRS](https://ntrs.nasa.gov/citations/19730023797). Da estrarre quantitativamente.

[34] *ROADRUNNER uranium nitride MiniFuel: Experimental design, fabrication and pre-irradiation baseline characterization for accelerated burnup testing* (2026), DOI [10.1016/j.nucengdes.2026.114913](https://doi.org/10.1016/j.nucengdes.2026.114913). Paper sul design e caratterizzazione iniziale, non dati FGR PIE finali.

