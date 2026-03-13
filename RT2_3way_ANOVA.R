setwd("C:/Users/anna-/Documents/EmPra WS202526/CSV dateien")
library("rstatix")
library("tidyverse")
library("ggpubr")



datenRT2 <- read.csv("dataRTFehler_wide.csv")
datenRT2 <- select(datenRT2, -starts_with("FehlerR1"), -starts_with("FehlerR2"), -starts_with("Reihenfolge"), -starts_with("RT1"), -starts_with("UV.Instruk.y"), -starts_with("FehlerQuote1"), -starts_with("FehlerQuote2")) # alle Spalten die hier nicht benötigt werden getilgt um Übersicht zu bewahren
datenRT2 <- filter(datenRT2, !participantID %in% c("A09","A12","A14")) #A09 und A12 wegen outlier-testing entfernt, A14 wegen fehlenden Daten in RA
View(datenRT2) #überprüfen



#wide-Format zu long-Format; 
RT2.long <- pivot_longer(
  datenRT2,
  cols = starts_with("RT2"),
  names_to = c("Strategie", "Kongruenz"),
  names_pattern = "RT2\\.(parallel|seriell)\\.(inkomp|komp)",
  values_to = "RT2"
)
View(RT2.long) #überprüfen



#UV für ANOVA als Faktor -> factor()
RT2.long$Strategie <- factor(RT2.long$Strategie,
                             levels = c("seriell","parallel")) 
RT2.long$Kongruenz <- factor(RT2.long$Kongruenz,
                             levels = c("komp","inkomp"))
RT2.long$UV.Instruk.x <- factor(RT2.long$UV.Instruk.x,
                                levels = c("ACT","INH"))
str(RT2.long) #überprüfen 



#library("rstatix")
# mean/sd 
RT2.mean.sd<- get_summary_stats(
  datenRT2,
  vars = c("RT2.parallel.inkomp", "RT2.seriell.inkomp", "RT2.parallel.komp", "RT2.seriell.komp"),   
  type = "mean_sd"
)
View(RT2.mean.sd)



#library("rstatix")
#ANOVA
RT2.aov <- anova_test(
  data = RT2.long, dv = RT2, wid = participantID,
  between = UV.Instruk.x, within = c(Strategie, Kongruenz)
)
get_anova_table(RT2.aov) 
#Nur zum erstellen einer Tabelle im ANOVA-Tabellen.R-Skript:
saveRDS(RT2.aov, file = "C:/Users/anna-/Documents/EmPra WS202526/R/ANOVAs/Tabellen/rds/RT2_aov.rds") #hier noch einen sinnvollen Zielordner wählen!



#library("ggpubr")
#Visualisierung
ggline(RT2.long, 
       x = "Strategie", y = "RT2", #dieses x/y legt fest welche Spalte jeweils aufgetragen ist, aber unten bei labs() ...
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
  labs(title = "RT2 nach Strategie und Kongruenz", 
       x = "Strategie!!1!",                           # hier ist x/y die Achsenbeschriftung; wenn nicht angegeben -> übernimmt Name Spalte
       y = "RT2 (Mittelwert)/[%]",                    # apparantly APA nummt Dinge wie die Einheitmit gier hin
  ) +
  theme(axis.title = element_text(size = 14, face = "bold"),
        axis.text = element_text(size = 12),
        legend.position = "right"
  )

#erstellen png für Word; plotted immer letztes ggline/ggplot/...; außer man bennent die im Muster "plotName <- ggline(...)", aber dann wird unten rechts keine Vorschau angezeigt
ggsave("C:/Users/anna-/Documents/EmPra WS202526/RT2_3way_ANOVA_graphic.png", #Zielordner und Name der Datei
       width = 16, #typischer Weise 16 für 2 Spalten; 8 für 1
       height = 12,
       units = "cm",
       dpi = 300 #"dots per inch" -> im Grunde  die Qualität; 300 typisch für publikation/Druck
)













