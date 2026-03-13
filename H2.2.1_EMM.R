setwd("C:/Users/anna-/Documents/EmPra WS202526/CSV dateien")
library("rstatix")
library("tidyverse")
library("ggpubr")
library("emmeans")
library("gt")


#H2.2.1: Vergleich von AV3(RA) zwischen UV1(PAR) und UV1(SER) unter Einfluss von UV2(INH) -> Erwartung: AV3(RA) höher bei UV1(SER) als bei UV1(PAR)
#durch Estimated Marginal Means (EMMs) – 'adjustierte Mittelwerte' oder 'modellbasierte Mittelwerte' -> emmeans()-FUnktion



datenRA <- read.csv("dataRating_wide.csv")
datenRA <- select(datenRA, -starts_with("confidence"), -starts_with("Reihenfolge"), -starts_with("UV.Instruktion")) # alle Spalten die hier nicht benötigt werden getilgt um Übersicht zu bewahren
datenRA <- filter(datenRA, !participantID %in% c("A09","A12","A14")) #A09 und A12 wegen outlier-testing entfernt, A14 wegen fehlenden Daten in RA
View(datenRA) #überprüfen



# MW für Strategien für jede VP, da der Unterschied zwischen den einzelnen Blöcke hier uninteressant ist; dann tilgen der überflüssigen Zeilen 
datenRA.rowmeans <-   select(
  mutate(datenRA,
         RA.SER.mean = rowMeans(select(datenRA, starts_with("effort.ser")), na.rm = TRUE),
         RA.PAR.mean = rowMeans(select(datenRA, starts_with("effort.par")), na.rm = TRUE)),
  -starts_with("effort"),
)
View(datenRA.rowmeans)



#library("rstatix")
# mean/sd 
RA.mean.sd <- get_summary_stats(
  datenRA.rowmeans,
  vars = c(("RA.SER.mean"), ("RA.PAR.mean")),   
  type = "mean_sd"
)
View(RA.mean.sd)



#wide-Format zu long-Format; 
RA.long <- pivot_longer(
  datenRA.rowmeans,
  cols = starts_with("RA"),
  names_to = c("Strategie"),
  names_pattern = "RA\\.(PAR|SER)\\.mean",
  values_to = "RA"
)
View(RA.long) #überprüfen




#UV für EMM als Faktor -> factor()
RA.long$UV.Instruk <- factor(RA.long$UV.Instruk,
                                      levels = c("ACT","INH"))
RA.long$Strategie <- factor(RA.long$Strategie,
                             levels = c("SER","PAR"))
str(RA.long) #überprüfen 



# Datensatz für inhibierende Strategie, gemäß H2.2.1
RA.long.INH <- subset(RA.long, UV.Instruk == "INH")
View(RA.long.INH) #überprüfen




#EMMs 
H2.2.1 <- emmeans_test(
  data = (RA.long.INH),
  formula = RA ~ Strategie
)
H2.2.1

tab <- H2.2.1 [,c("term",".y.","group1","group2","df","statistic","p","p.adj")]
gt(tab)



#library("ggpubr")
#Visualisierung
# Visualiserung in H2.2.2 denkt beide Hypothesen ab

