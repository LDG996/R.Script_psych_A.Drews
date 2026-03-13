setwd("C:/Users/anna-/Documents/EmPra WS202526/CSV dateien")
library("rstatix")
library("tidyverse")
library("ggpubr")
setwd("D:/RWTH/AL2 Empra")



datenRA <- read.csv("dataRating_wide.csv")
datenRA <- select(datenRA, -starts_with("confidence"), -starts_with("Reihenfolge"), -starts_with("UV.Instruktion")) # alle Spalten die hier nicht benötigt werden getilgt um Übersicht zu bewahren
datenRA <- filter(datenRA, !participantID %in% c("A09","A12","A14")) #A09 und A12 wegen outlier-testing entfernt, A14 wegen fehlenden Daten in RA
View(datenRA) #überprüfen




# MW für die jeweilige Strategie, für jede VP, da der Unterschied zwischen den einzelnen Blöcke hier uninteressant ist; dann tilgen der überflüssigen Zeilen 
datenRA.rowmeans <-   select(
  mutate(datenRA,
         RA.SER.mean = rowMeans(select(datenRA, starts_with("effort.ser")), na.rm = TRUE),
         RA.PAR.mean = rowMeans(select(datenRA, starts_with("effort.par")), na.rm = TRUE)),
  -starts_with("effort"),
)
View(datenRA.rowmeans)



#library("rstatix")
# mean/sd 
RA.mean.sd<- get_summary_stats(
  datenRA.rowmeans,
  vars = c("RA.SER.mean", "RA.PAR.mean"),   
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



#UV für ANOVA als Faktor -> factor()
RA.long$Strategie <- factor(RA.long$Strategie,
                                levels = c("SER","PAR"))
str(RA.long) #überprüfen 



#library("rstatix")
#ANOVA
RA.aov <- anova_test(
  data = RA.long, dv = RA, wid = participantID,
  between = UV.Instruk, within = Strategie
)
get_anova_table(RA.aov)
View(RA.aov)
#Nur zum erstellen einer Tabelle im ANOVA-Tabellen.R-Skript:
saveRDS(RA.aov, file = "C:/Users/anna-/Documents/EmPra WS202526/R/ANOVAs/Tabellen/rds/RA_aov.rds") #hier noch einen sinnvollen Zielordner wählen!



#library("ggpubr")
#Visualisierung
ggline(RA.long, 
       x = "Strategie", y = "RA", #dieses x/y legt fest welche Spalte jeweils aufgetragen ist, aber unten bei labs() ...
       color = "UV.Instruk", # Gruppierung über Farben
       # linetype = "Kongruenz",   # Alternative: Gruppierung über Linientypen (statt Farbe)
       # scale_linetype_manual(values = c("solid", "dashed")) 
       # mögliche Linientypen:
       # "solid"     = durchgezogene Linie
       # "dashed"    = gestrichelt
       # "dotted"    = gepunktet
       # "dotdash"   = Punkt-Strich
       # "longdash"  = lange Striche
       # "twodash"   = Doppelstrich-Muster
       add = "mean_se", palette = c("black", "grey")) +
       scale_y_continuous(limits = c(0,6), breaks = seq(0,6,1)) + #einfach als Achsenursprung=0 so: expand_limits(y = 0) +
  labs(#title = "RA nach Strategie und Block", 
       x = "Strategie!!1!",                           # hier ist x/y die Achsenbeschriftung; wenn nicht angegeben -> übernimmt Name Spalte
       y = "RA [0-6]",                    # apparantly APA nummt Dinge wie die Einheitmit gier hin
       color = "Instruktion"
  ) +
  theme(axis.title = element_text(size = 14, face = "bold"),
        axis.text = element_text(size = 12),
        legend.position = "right"
  )

#erstellen png für Word; plotted immer letztes ggline/ggplot/...; außer man bennent die im Muster "plotName <- ggline(...)", aber dann wird unten rechts keine Vorschau angezeigt
ggsave("C:/Users/anna-/Documents/EmPra WS202526/R/ANOVAs/Grafiken/RA_mixed_ANOVA_graphic.png", #Zielordner und Name der Datei
       width = 16, #typischer Weise 16 für 2 Spalten; 8 für 1
       height = 12,
       units = "cm",
       dpi = 300 #"dots per inch" -> im Grunde  die Qualität; 300 typisch für publikation/Druck
)













