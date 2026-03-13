setwd("C:/Users/anna-/Documents/EmPra WS202526/CSV dateien")
library("rstatix")
library("tidyverse")
library("ggpubr")



datenFQ2 <- read.csv("dataRTFehler_wide.csv")
datenFQ2 <- select(datenFQ2, -starts_with("FehlerR1"), -starts_with("FehlerR2"), -starts_with("Reihenfolge"), -starts_with("RT2"), -starts_with("UV.Instruk.y"), -starts_with("RT1"), -starts_with("FehlerQuote1")) # alle Spalten die hier nicht benötigt werden getilgt um Übersicht zu bewahren
datenFQ2 <- filter(datenFQ2, !participantID %in% c("A09","A12","A14")) #A09 und A12 wegen outlier-testing entfernt, A14 wegen fehlenden Daten in RA
View(datenFQ2) #überprüfen




#wide-Format zu long-Format; 
FQ2.long <- pivot_longer(
  datenFQ2,
  cols = starts_with("FehlerQuote2"),
  names_to = c("Strategie", "Kongruenz"),
  names_pattern = "FehlerQuote2\\.(parallel|seriell)\\.(inkomp|komp)",
  values_to = "FQ2"
)
View(FQ2.long) #überprüfen



#UV für ANOVA als Faktor -> factor()
FQ2.long$Strategie <- factor(FQ2.long$Strategie,
                             levels = c("seriell","parallel")) 
FQ2.long$Kongruenz <- factor(FQ2.long$Kongruenz,
                             levels = c("komp","inkomp"))
FQ2.long$UV.Instruk.x <- factor(FQ2.long$UV.Instruk.x,
                                levels = c("ACT","INH"))
str(FQ2.long) #überprüfen 



#library("rstatix")
# mean/sd 
FQ2.mean.sd<- get_summary_stats(
  datenFQ2,
  vars = c("FehlerQuote2.parallel.inkomp", "FehlerQuote2.seriell.inkomp", "FehlerQuote2.parallel.komp", "FehlerQuote2.seriell.komp"),   
  type = "mean_sd"
)
View(FQ2.mean.sd)



#library("rstatix")
#ANOVA
FQ2.aov <- anova_test(
  data = FQ2.long, dv = FQ2, wid = participantID,
  between = UV.Instruk.x, within = c(Strategie, Kongruenz)
)
get_anova_table(FQ2.aov) 
#Nur zum erstellen einer Tabelle im ANOVA-Tabellen.R-Skript:
saveRDS(FQ2.aov, file = "C:/Users/anna-/Documents/EmPra WS202526/R/ANOVAs/Tabellen/rds/FQ2_aov.rds") #hier noch einen sinnvollen Zielordner wählen!



#library("ggpubr")
#Visualisierung
ggline(FQ2.long, 
       x = "Strategie", y = "FQ2", #dieses x/y legt fest welche Spalte jeweils aufgetragen ist, aber unten bei labs() ...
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
  labs(title = "FQ2 nach Strategie und Kongruenz", 
       x = "Strategie!!1!",                           # hier ist x/y die Achsenbeschriftung; wenn nicht angegeben -> übernimmt Name Spalte
       y = "FQ2 (Mittelwert)/[%]",                    # apparantly APA nummt Dinge wie die Einheitmit gier hin
  ) +
  theme(axis.title = element_text(size = 14, face = "bold"),
        axis.text = element_text(size = 12),
        legend.position = "right"
  )

#erstellen png für Word; plotted immer letztes ggline/ggplot/...; außer man bennent die im Muster "plotName <- ggline(...)", aber dann wird unten rechts keine Vorschau angezeigt
ggsave("C:/Users/anna-/Documents/EmPra WS202526/FQ2_3way_ANOVA_graphic.png", #Zielordner und Name der Datei
       width = 16, #typischer Weise 16 für 2 Spalten; 8 für 1
       height = 12,
       units = "cm",
       dpi = 300 #"dots per inch" -> im Grunde  die Qualität; 300 typisch für publikation/Druck
)






