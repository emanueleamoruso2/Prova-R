## Analisi Obiettivo ordini
library(data.table)
library(tidyverse)
library(ISLR)
library(stringr)
library(lubridate);library(dateutils)
library(xlsx)
library(readxl)
Ordini25 <- as.data.frame(read_excel("C:/Users/eamoru01/Desktop/Marketing/Analisi Dati/Analisi obiettivo ordini clienti italia/Prova per R totale ordini 2025.xlsx"))
Ordini24 <- as.data.frame(read_excel("C:/Users/eamoru01/Desktop/Marketing/Analisi Dati/Analisi obiettivo ordini clienti italia/Prova per R totale ordini 2024.xlsx"))
Ordini25=Ordini25 %>% filter(`Area Manager (RSA)`!="NO RSA") %>% mutate(Data=as.Date(Data)) %>% mutate(Mese=month(Data)) %>% mutate(Giorno=day(Data))
Ordini24=Ordini24 %>% mutate(Data=as.Date(Data)) %>% mutate(Mese=month(Data)) %>% mutate(Giorno=day(Data))
## calcolare media complessiva 2025, media complessiva 2025 fino al penultimo mese, media di tutti i mesi 2025, media penultimo mese 2024, media ultimo mese 2025
## calcolare media settimane per mese 2025, calcolare media complessiva settimane 2025, media complessiva settimane 2025 fino al precedente mese
for(i in 1:nrow(Ordini25)){
if(Ordini25$Giorno[i]>=1 & Ordini25$Giorno[i]<=7){
Ordini25$Week[i]=1
}
else if(Ordini25$Giorno[i]>7 & Ordini25$Giorno[i]<=14){
Ordini25$Week[i]=2
}
else if(Ordini25$Giorno[i]>14 & Ordini25$Giorno[i]<=23){
Ordini25$Week[i]=3
}
else{
Ordini25$Week[i]=4
}
}
## aggiunta settimane per file ordini24
for(i in 1:nrow(Ordini24)){
if(Ordini24$Giorno[i]>=1 & Ordini24$Giorno[i]<=7){
Ordini24$Week[i]=1
}
else if(Ordini24$Giorno[i]>7 & Ordini24$Giorno[i]<=14){
Ordini24$Week[i]=2
}
else if(Ordini24$Giorno[i]>14 & Ordini24$Giorno[i]<=23){
Ordini24$Week[i]=3
}
else{
Ordini24$Week[i]=4
}
}
## l'ultima fase di preprocessing è quella di assegnare solo l'agenzia dell'anagrafica cliente al dataset che si riferisce al 2025
Ordini25$Agente_def=ifelse(Ordini25$Agente!=Ordini25$DESCRIZIONE_AGENTE_ANAGRAFICA,Ordini25$DESCRIZIONE_AGENTE_ANAGRAFICA[Ordini25$Agente!=Ordini25$DESCRIZIONE_AGENTE_ANAGRAFICA],Ordini25$Agente)
Ordini25$Agente_def[Ordini25$Agente_def=="Diretto Azienda Trentino"]="Senter Davide (Trentino)"
Ordini25=Ordini25[,-c(which(colnames(Ordini25)=="Agente"|colnames(Ordini25)=="DESCRIZIONE_AGENTE_ANAGRAFICA"))]

