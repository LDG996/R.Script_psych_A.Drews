setwd("C:/Users/anna-/Documents/EmPra WS202526/CSV dateien")
library("rstatix")
library("tidyverse")
library("ggpubr")
library("emmeans")
library("gt")


#H2.2.2: Vergleich von AV3(RA) zwischen UV1(PAR) und UV1(SER) unter Einfluss von UV2(ACT) -> Erwartung: AV3(RA) niedriger bei UV1(SER) als bei UV1(PAR)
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



# Datensatz für aktivierender Strategie, gemäß H2.2.2
RA.long.ACT <- subset(RA.long, UV.Instruk == "ACT")
View(RA.long.ACT) #überprüfen




#EMMs 
H2.2.2 <- emmeans_test(
  data = (RA.long.ACT),
  formula = RA ~ Strategie
)
H2.2.2

tab <- H2.2.2[,c("term",".y.","group1","group2","df","statistic","p","p.adj")]
gt(tab)


#library("ggpubr")
#Visualisierung
ggline(RA.long, 
       x = "UV.Instruk", y = "RA", #dieses x/y legt fest welche Spalte jeweils aufgetragen ist, aber unten bei labs() ...
       # color = "Kongruenz", # Gruppierung über Farben
       # palette = c("black", "grey"),
       linetype = "Strategie",   # Alternative: Gruppierung über Linientypen (statt Farbe)
       # mögliche Linientypen:
       # "solid"     = durchgezogene Linie
       # "dashed"    = gestrichelt
       # "dotted"    = gepunktet
       # "dotdash"   = Punkt-Strich
       # "longdash"  = lange Striche
       # "twodash"   = Doppelstrich-Muster
       add = "mean_se", ) +
  scale_linetype_manual(values = c("2", "8"))+
  scale_y_continuous(limits = c(0,6), breaks = seq(0,6,1)) + #einfach als Achsenursprung=0 so: expand_limits(y = 0) +
  labs(
       x = "Instruktion",                           # hier ist x/y die Achsenbeschriftung; wenn nicht angegeben -> übernimmt Name Spalte
       y = "RA [0-6]",                    # apparantly APA nummt Dinge wie die Einheitmit gier hin
  ) +
  theme(axis.title = element_text(size = 14, face = "bold"),
        axis.text = element_text(size = 12),
        legend.position = "right"
  )

#erstellen png für Word; plotted immer letztes ggline/ggplot/...; außer man bennent die im Muster "plotName <- ggline(...)", aber dann wird unten rechts keine Vorschau angezeigt
ggsave("C:/Users/anna-/Documents/EmPra WS202526/R/H2.2.1_H2.2.2_graphic.png", #Name der Datei
       width = 16, #typischer Weise 16 für 2 Spalten; 8 für 1
       height = 12,
       units = "cm",
       dpi = 300 #"dots per inch" -> im Grunde  die Qualität; 300 typisch für publikation/Druck
)

