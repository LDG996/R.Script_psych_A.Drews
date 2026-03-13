setwd("C:/Users/anna-/Documents/EmPra WS202526/CSV dateien")
library("rstatix")
library("tidyverse")
library("ggpubr")


datenFQ1 <- read.csv("dataRTFehler_wide.csv")
datenFQ1 <- select(datenFQ1, -starts_with("FehlerR1"), -starts_with("FehlerR2"), -starts_with("Reihenfolge"), -starts_with("RT2"), -starts_with("UV.Instruk.y"), -starts_with("RT1"), -starts_with("FehlerQuote2")) # alle Spalten die hier nicht benötigt werden getilgt um Übersicht zu bewahren
datenFQ1 <- filter(datenFQ1, !participantID %in% c("A09","A12","A14")) #A09 und A12 wegen outlier-testing entfernt, A14 wegen fehlenden Daten in RA
View(datenFQ1) #überprüfen


#wide-Format zu long-Format; 
FQ1.long <- pivot_longer(
  datenFQ1,
  cols = starts_with("FehlerQuote1"),
  names_to = c("Strategie", "Kongruenz"),
  names_pattern = "FehlerQuote1\\.(parallel|seriell)\\.(inkomp|komp)",
  values_to = "FQ1"
)
View(FQ1.long) #überprüfen



#UV für ANOVA als Faktor -> factor()
FQ1.long$Strategie <- factor(FQ1.long$Strategie,
                             levels = c("seriell","parallel")) 
FQ1.long$Kongruenz <- factor(FQ1.long$Kongruenz,
                             levels = c("komp","inkomp"))
FQ1.long$UV.Instruk.x <- factor(FQ1.long$UV.Instruk.x,
                                levels = c("ACT","INH"))
str(FQ1.long) #überprüfen 



#library("rstatix")
# mean/sd 
FQ1.mean.sd<- get_summary_stats(
  datenFQ1,
  vars = c("FehlerQuote1.parallel.inkomp", "FehlerQuote1.seriell.inkomp", "FehlerQuote1.parallel.komp", "FehlerQuote1.seriell.komp"),   
  type = "mean_sd"
)
View(FQ1.mean.sd)



#library("rstatix")
#ANOVA
FQ1.aov <- anova_test(
  data = FQ1.long, dv = FQ1, wid = participantID,
  between = UV.Instruk.x, within = c(Strategie, Kongruenz)
)
get_anova_table(FQ1.aov) 
View(FQ1.aov)
#Nur zum erstellen einer Tabelle im ANOVA-Tabellen.R-Skript:
saveRDS(FQ1.aov, file = "C:/Users/anna-/Documents/EmPra WS202526/R/ANOVAs/Tabellen/rds/FQ1_aov.rds") #hier noch einen sinnvollen Zielordner wählen!



#library("ggpubr")
#Visualisierung
ggline(FQ1.long, 
       x = "Strategie", y = "FQ1", #dieses x/y legt fest welche Spalte jeweils aufgetragen ist, aber unten bei labs() ...
       color = "Kongruenz", # Gruppierung über Farben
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
  # scale_y_continuous(limits = c(0,7), breaks = seq(0,7,1)) + #einfach als Achsenursprung=0 so: expand_limits(y = 0) +
  labs(title = "FQ1 nach Strategie, Kongruenz, Instruktion", 
       x = "Strategie",                           # hier ist x/y die Achsenbeschriftung; wenn nicht angegeben -> übernimmt Name Spalte
       y = "FQ1 [%]",                                # apparantly APA nummt Dinge wie die Einheitmit gier hin
  ) +
  theme(axis.title = element_text(size = 14, face = "bold"),
        axis.text = element_text(size = 12),
        legend.position = "right"
  )

#erstellen png für Word; plotted immer letztes ggline/ggplot/...; außer man bennent die im Muster "plotName <- ggline(...)", aber dann wird unten rechts keine Vorschau angezeigt
ggsave("C:/Users/anna-/Documents/EmPra WS202526/R/ANOVAs/Grafiken/FQ1_3way_ANOVA_graphic.png", #Name der Datei
       width = 16, #typischer Weise 16 für 2 Spalten; 8 für 1
       height = 12,
       units = "cm",
       dpi = 300 #"dots per inch" -> im Grunde  die Qualität; 300 typisch für publikation/Druck
)

