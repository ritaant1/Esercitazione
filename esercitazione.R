library(tidyverse)
library(tidylog)
library(ggplot2)

#2. Inserisci nel codice:
#titolo dataset: Variation in avian morphology along a short tropical elevational gradient
#autore/i: Abhimanyu Lele, Holly M. Garrod, Euan Ferguson, Carmen Azahara Prieto Gil, Mike Ellis
#anno: 2018/2019
#link o DOI: https://doi.org/10.1111%2Fbtp.13110
#breve descrizione: dataset contenente misure di sei variabili morfologiche di 3444 individui di diverse specie di uccelli
#dal file.txt con le info: he variables included here are unflattened wing chord, length of longest retrix, 
#bill length from nares to tip, bill width at nares, bill depth at nares, and weight, as described in Pyle.
#inoltre ci sono i valori di quota dei siti di cattura e anno di raccolta, sesso ed età degli individui


dir.create("data") #creo una cartella per salvare i dati 
dati_raw<-read.csv("data/dataset.csv", header=T, sep=",") #carico il dataset, la prima riga contiene i nomi delle colonne, i valori sono separati da virgole
dir.create("figures") #creo una cartella per salvare i grafici

head(dati_raw) #mostra le prime 6 righe del dataset
str(dati_raw) #del pacchetto R base, mostra la struttura 
dim(dati_raw) #conta righe e colonne
names(dati_raw) #mostra i nomi delle colonne

#7. Conta righe e colonne.
dim(dati_raw)
#8. Controlla nomi delle colonne.
names(dati_raw)
#9. Rinomina colonne in modo chiaro.
colnames(dati_raw) <- c("Anno", "Specie", "Eta", "Sesso", "Ala", "Coda", "Bill_length", "Bill_width", "Bill_depth", "Peso", "Quota")
#10. Verifica presenza di NA.
is.na(dati_raw) #controllo se ci sono NA 
#11. Individua quali colonne hanno NA.
colNA<-colSums(is.na(dati_raw)) #conto il numero di NA per ogni colonna

#12. Decidi come gestire i NA (documenta la scelta).
#ho deciso di eliminare tutte gli NA perchè la perdita del 27% delle osservazioni su 3444 osservazioni è trascurabile

#13. Controlla i tipi di variabili.
glimpse(dati_raw) #visualizzazione più rapida del dataset 
species_counts <- length(unique(dati_raw$Specie)) #conto il numero di specie presenti nel dataset
n_obs_specie<-dati_raw |> #conto le osservazioni per specie 
  group_by(Specie) |> 
  summarise(n = n())

#14. Converti i tipi se necessario.

#15. Crea un dataset pulito.
#16. Usa `select()` per mantenere solo le variabili utili.
dati_clean<-dati_raw |> 
  select(-Sesso,-Anno,-Eta) |> #tolgo le colonne con troppi NA o che non sono utili per le analisi successive
  drop_na() #elimino tutte le righe che contengono NA, per evitare problemi nelle analisi successive

sum(is.na(dati_clean)) #verifico che non ci siano più NA nel dataset pulito
#17. Usa `filter()` per rimuovere dati problematici.
#18. Commenta tutte le scelte fatte.

#19. Crea almeno una nuova variabile numerica (`mutate()`).
dati_clean<-dati_clean |> 
  mutate(Bill_ratio = Bill_length / Bill_depth) #utilizzo mutate che crea una nuova colonna 

#20. Crea una variabile categorica (`case_when()`).
dati_clean <- dati_clean |>
  mutate(elevation_class = factor( #trasformo in una variabile categorica con factor 
    case_when(                    #uso case_when per definire le categorie in base alla quota
      Quota < 350 ~ "Bassa Quota",
      Quota >= 350 & Quota < 550 ~ "Media Quota",
      Quota >= 550 ~ "Alta Quota"
    ), 
    levels = c("Bassa Quota", "Media Quota", "Alta Quota") #definisco l'ordine dei livelli della variabile categorica
  ))

#21. Trasforma una variabile numerica in classi basate sui quartili.
dati_clean <- dati_clean |> 
  mutate(
    Classe_Peso = ntile(Peso, 4), #divido il peso in 4 parti in base ai quartili
    Classe_Peso = factor(Classe_Peso, 
                         levels = c(1, 2, 3, 4), #definisco l'ordine dei livelli 
                         labels = c("Molto Leggero", "Leggero", "Medio", "Pesante"))) #assegno delle etichette 

#22. Se manca una variabile categorica, creane una
dati_clean <- dati_clean |> 
  mutate(Forma_Becco = ifelse
         (Bill_ratio > median(Bill_ratio, na.rm=T), "Sottile", "Spesso")) #classifico la forma del becco in base al rapporto tra lunghezza e profondità
                                                                          #usando la mediana come soglia per distinguere tra "Sottile" e "Spesso"


#23. Calcola: - media - deviazione standard - minimo - massimo
#24. Usa `group_by()` + `summarise()`.
#25. Conta osservazioni per gruppo.
#26. Crea almeno una tabella riassuntiva completa.
statistiche <- dati_clean |> 
  select(-Quota) |> #non ha senso calcolare queste statistiche per la quota
  group_by(Specie) |> #raggrupppo in base alle specie 
  summarise(
    n=n(),           #conto le osservazioni per specie 
    across(where(is.numeric) & -n,  #applico le funzioni solo alle variabili numeriche, escludendo la colonna n che ho appena creato
    list(                           #creo una lista di funzioni da applicare a tutte le variabili numeriche
    media = ~mean(.x, na.rm = TRUE),
    sd    = ~sd(.x, na.rm = TRUE),
    max   = ~max(.x, na.rm = TRUE),
    min   = ~min(.x, na.rm = TRUE)
  )))


#27. Analizza almeno due variabili categoriali insieme.
confronto <- dati_clean |>
  count(Classe_Peso, Forma_Becco) |> #conto il numero di osservazioni per ogni combinazione di classe di peso e forma del becco
  pivot_wider(names_from = Forma_Becco, values_from = n, values_fill = 0) #creo una tabella in formato wide 


  
#28. Crea una tabella in formato wide.
dati_pivot <- dati_clean |> 
  mutate(ID = row_number()) |> # Aggiunge un numero univoco a ogni riga, per non avere problemi con il pivot wider dopo 
  select(ID, Specie, Ala, Coda) #seleziono solo le colonne che mi interessano 

#29. Usa `pivot_longer()`
tabella_long <- dati_pivot |> #trasformo la tabella sopra creata in formato long 
  pivot_longer(
    cols = c(Ala, Coda), #specifico le colonne che voglio trasformare in formato long
    names_to = "Tipo_Misura", #assegno il nome alla nuova colonna 
    values_to = "Lunghezza_mm" #assegno il nome alla colonna che conterrà i valori delle misure
  )

#30. Spiega perché il formato long è utile.
#particolarmente utile per la creazione di grafici con ggplot, per confrontare due misure nello stesso grafico 

#31. Usa `pivot_wider()`.
tabella_wide <- tabella_long |> #trasformo la tabella in formato wide
  pivot_wider(
    names_from = Tipo_Misura, 
    values_from = Lunghezza_mm
  )

#32. Commenta differenza tra long e wide.
#Il formato long è più adatto per l'analisi dei dati e la creazione di grafici, quello wide è migliore per la visualizzazione umana 
  

#33. Scatterplot tra due variabili numeriche.
#34. Aggiungi: - titolo - etichette - tema
#35. Colora per categoria.
statistiche<-statistiche |>  #aggiungo una colonna che classifica il peso per assegnare i colori 
  mutate(
    Classe_Peso = ntile(Peso_media, 4),
    Classe_Peso = factor(Classe_Peso, 
                         levels = c(1, 2, 3, 4),
                         labels = c("Molto Leggero", "Leggero", "Medio", "Pesante")))

Ala_peso<-ggplot(statistiche, aes(x = Ala_media, y = Peso_media, color=Classe_Peso)) + #plotto il valore medio per ogni osservazione del peso e dell'ala 
  geom_point() + 
  theme_minimal() +
  labs(title = "Relazione tra Lunghezza Alare e Peso", #assegno titolo e etichette assi
       x = "Lunghezza Ala (mm)",
       y = "Peso (g)")



#36. Boxplot (numerica vs categorica). Forma del becco rispetto al peso 
statistiche<-statistiche |>                                    #ricreo bill_ratio ma usando i valori medi per specie 
  mutate(Bill_ratio = Bill_length_media / Bill_depth_media) |> 
  mutate(Forma_Becco = ifelse(Bill_ratio > median(Bill_ratio, na.rm=T), "Sottile", "Spesso"))
  
becco_peso<-ggplot(statistiche, aes(x = Forma_Becco, y = Peso_media, fill = Forma_Becco)) +
  geom_boxplot(alpha =0.7) +
  scale_fill_manual(values = c("Massiccio" = "#D55E00", "Sottile" = "#0072B2")) +
  theme_minimal() +
  labs(title = "Distribuzione del Peso in base alla Forma del Becco",
       x = "Forma del Becco",
       y = "Peso Corporeo (g)")


#37. Barplot da dati aggregati. 
per_barplot<-statistiche |> 
  select(Specie, Peso_media, Forma_Becco) #seleziono solo le colonne che mi interessano

bar_plot<-ggplot(per_barplot, aes(x = Forma_Becco, y = Peso_media)) + #il peso medio per forma del becco
  geom_col(fill = "steelblue", width = 0.6) 



#38. Grafico con dati in formato long.
grafico_long <- ggplot(tabella_long, aes(x = Tipo_Misura, y = Lunghezza_mm, fill = Tipo_Misura)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Distribuzione delle Misure di Ala e Coda",
       x = "Tipo di Misura",
       y = "Lunghezza (mm)") +
  scale_fill_manual(values = c("Ala" = "#56B4E9", "Coda" = "#E69F00"))

#39. Salva i grafici in `figures/`.
ggsave("figures/Ala_peso.png",
       plot= Ala_peso,
       width = 150, 
       height = 60, 
       units= "mm", 
       dpi = 300)
ggsave("figures/Becco_peso.png",
       plot= becco_peso,
       width = 150, 
       height = 60, 
       units= "mm", 
       dpi = 300)

ggsave("figures/Bar_plot.png",
       plot= bar_plot,
       width = 150, 
       height = 60, 
       units= "mm", 
       dpi = 300)

#40. Esporta una tabella pulita (`.csv`).
write.csv(dati_clean, "data/dati_clean.csv", row.names = FALSE) #esporto il dataset pulito in formato csv
#41. Esporta una tabella riassuntiva.
write.csv(statistiche, "data/statistiche.csv", row.names = FALSE) #esporto la tabella con le statistiche per specie in formato csv
#42. Esporta almeno 3 grafici
#43. Salva il dataset finale (`.rds`).
saveRDS(dati_clean, "data/dati_clean.rds") #salvo il dataset pulito in formato rds, che conserva i tipi di variabili e la struttura del dataset


#Che dataset hai scelto? un dataset che contiene misure di sei variabili morfologiche di 3444 individui 
#Variabili utilizzate? tutte quelle riguanrdanti le misurazioni contiunue, e le specie
#Grafico più informativo? quello che riguarda la relazione tra l'ala e il peso
#Risultato principale?

