setwd("C:/Users/anna-/Documents/EmPra WS202526/CSV dateien")
library("rstatix")
library("tidyverse")
library("ggpubr")
library("emmeans")
library("gt")

#H1.1b: Effekt UV2(Instruktion) auf AV1(RT2) unter Ausschluss von UV1(PAR), und Isolierung von UV3(Kongruenz)
#durch Estimated Marginal Means (EMMs) – 'adjustierte Mittelwerte' oder 'modellbasierte Mittelwerte' -> emmeans()-FUnktion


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


#UV für EMM als Faktor -> factor()
RT2.long$Kongruenz <- factor(RT2.long$Kongruenz,
                             levels = c("komp","inkomp"))
RT2.long$UV.Instruk.x <- factor(RT2.long$UV.Instruk.x,
                                levels = c("ACT","INH"))
str(RT2.long) #überprüfen 



# Datensatz für serielle Strategie selektieren, gemäß H1.1.b
RT2.long.SER <- subset(RT2.long, Strategie == "seriell")
View(RT2.long.SER) #überprüfen



#library("rstatix")
# mean/sd 
RT2.mean.sd<- get_summary_stats(
  RT2.long.SER,
  vars = c("RT2"),   
  type = "mean_sd"
)
View(RT2.mean.sd)




#EMMs 
H1.1.b.inkomp <- emmeans_test(
  data = subset(RT2.long.SER, Kongruenz == "inkomp"),
  formula = RT2 ~ UV.Instruk.x
)
H1.1.b.inkomp

H1.1.b.komp <- emmeans_test(
  data = subset(RT2.long.SER, Kongruenz == "komp"),
  formula = RT2 ~ UV.Instruk.x
)
H1.1.b.komp 

tab1 <- H1.1.b.komp [,c("term",".y.","group1","group2","df","statistic","p","p.adj")]
gt(tab1)

tab <- H1.1.b.inkomp [,c("term",".y.","group1","group2","df","statistic","p","p.adj")]
gt(tab)



#library("ggpubr")
#Visualisierung
ggline(RT2.long.SER, 
       x = "UV.Instruk.x", y = "RT2", #dieses x/y legt fest welche Spalte jeweils aufgetragen ist, aber unten bei labs() ...
       # color = "Kongruenz", # Gruppierung über Farben
       # palette = c("black", "grey"),
       linetype = "Kongruenz",   # Alternative: Gruppierung über Linientypen (statt Farbe)
       # mögliche Linientypen:
       # "solid"     = durchgezogene Linie
       # "dashed"    = gestrichelt
       # "dotted"    = gepunktet
       # "dotdash"   = Punkt-Strich
       # "longdash"  = lange Striche
       # "twodash"   = Doppelstrich-Muster
       add = "mean_se", ) +
  scale_linetype_manual(values = c("solid", "dashed"))+
  # scale_y_continuous(limits = c(0,7), breaks = seq(0,7,1)) + #einfach als Achsenursprung=0 so: expand_limits(y = 0) +
  labs( 
       x = "Instruktion",                           # hier ist x/y die Achsenbeschriftung; wenn nicht angegeben -> übernimmt Name Spalte
       y = "RT2 [ms]",                    # apparantly APA nummt Dinge wie die Einheitmit gier hin
  ) +
  theme(axis.title = element_text(size = 14, face = "bold"),
        axis.text = element_text(size = 12),
        legend.position = "right"
  )

#erstellen png für Word; plotted immer letztes ggline/ggplot/...; außer man bennent die im Muster "plotName <- ggline(...)", aber dann wird unten rechts keine Vorschau angezeigt
ggsave("C:/Users/anna-/Documents/EmPra WS202526/R/Hypothesen/Ergebnisse/H1.1.b_graphic.png", #Name der Datei
       width = 16, #typischer Weise 16 für 2 Spalten; 8 für 1
       height = 12,
       units = "cm",
       dpi = 300 #"dots per inch" -> im Grunde  die Qualität; 300 typisch für publikation/Druck
)


