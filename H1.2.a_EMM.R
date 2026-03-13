setwd("C:/Users/anna-/Documents/EmPra WS202526/CSV dateien")
library("rstatix")
library("tidyverse")
library("ggpubr")
library("emmeans")
library("gt")


#H1.2.a: Effekt UV2(Instruktion) auf AV2(FQ1) unter Ausschluss von UV1(PAR), und Isolierung von UV3(Kongruenz)
#durch Estimated Marginal Means (EMMs) – 'adjustierte Mittelwerte' oder 'modellbasierte Mittelwerte' -> emmeans()-FUnktion


datenFQ1 <- read.csv("dataRTFehler_wide.csv")
datenFQ1 <- select(datenFQ1, -starts_with("FehlerR1"), -starts_with("FehlerR2"), -starts_with("Reihenfolge"), -starts_with("RT1"), -starts_with("UV.Instruk.y"), -starts_with("RT2"), -starts_with("FehlerQuote2")) # alle Spalten die hier nicht benötigt werden getilgt um Übersicht zu bewahren
datenFQ1 <- filter(datenFQ1, !participantID %in% c("A09","A12","A14")) #A09 und A12 wegen outlier-testing entfernt, A14 wegen fehlenden Daten in RA
View(datenFQ1) #überprüfen



#wide-Format zu long-Format; 
FQ1.long <- pivot_longer(
  datenFQ1,
  cols = starts_with("FehlerQuote1"),
  names_to = c("Strategie", "Kongruenz"),
  names_pattern = "FehlerQuote1\\.(parallel|seriell)\\.(inkomp|komp)",
  values_to = "FehlerQuote1"
)
View(FQ1.long) #überprüfen



#UV für EMM als Faktor -> factor()
FQ1.long$Kongruenz <- factor(FQ1.long$Kongruenz,
                             levels = c("komp","inkomp"))
FQ1.long$UV.Instruk.x <- factor(FQ1.long$UV.Instruk.x,
                                levels = c("ACT","INH"))
str(FQ1.long) #überprüfen 



# Datensatz für serielle Strategie selektieren, gemäß H1.2.a
FQ1.long.SER <- subset(FQ1.long, Strategie == "seriell")
View(FQ1.long.SER) #überprüfen



#library("rstatix")
# mean/sd 
FQ1.mean.sd<- get_summary_stats(
  FQ1.long.SER,
  vars = c("FehlerQuote1"),   
  type = "mean_sd"
)
View(FQ1.mean.sd)




#EMMs 
H1.2.a.inkomp <- emmeans_test(
  data = subset(FQ1.long.SER, Kongruenz == "inkomp"),
  formula = FQ1 ~ UV.Instruk.x
)
H1.2.a.inkomp

H1.2.a.komp <- emmeans_test(
  data = subset(FQ1.long.SER, Kongruenz == "komp"),
  formula = FQ1 ~ UV.Instruk.x
)
H1.2.a.komp 

tab1 <- H1.2.a.komp [,c("term",".y.","group1","group2","df","statistic","p","p.adj")]
gt(tab1)

tab <- H1.2.a.inkomp [,c("term",".y.","group1","group2","df","statistic","p","p.adj")]
gt(tab)



#library("ggpubr")
#Visualisierung
ggline(FQ1.long, 
       x = "UV.Instruk.x", y = "FehlerQuote1", #dieses x/y legt fest welche Spalte jeweils aufgetragen ist, aber unten bei labs() ...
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
       y = "FQ1 [%]",                    # apparantly APA nummt Dinge wie die Einheitmit gier hin
  ) +
  theme(axis.title = element_text(size = 14, face = "bold"),
        axis.text = element_text(size = 12),
        legend.position = "right"
  )

#erstellen png für Word; plotted immer letztes ggline/ggplot/...; außer man bennent die im Muster "plotName <- ggline(...)", aber dann wird unten rechts keine Vorschau angezeigt
ggsave("C:/Users/anna-/Documents/EmPra WS202526/R/Hypothesen/Ergebnisse/H1.2.a_graphic.png", #Name der Datei
       width = 16, #typischer Weise 16 für 2 Spalten; 8 für 1
       height = 12,
       units = "cm",
       dpi = 300 #"dots per inch" -> im Grunde  die Qualität; 300 typisch für publikation/Druck
)

