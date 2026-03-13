library("rstatix")    
library("flextable")  # Tabellen für Word
library("officer")    # Word-Dokument erstellen/exportieren

FQ1.aov <- readRDS("C:/Users/anna-/Documents/EmPra WS202526/R/ANOVAs/Tabellen/rds/FQ1_aov.rds") #gleichen Zielordner wählen!



# Tabelle abrufen
anova_tab <- get_anova_table(FQ1.aov)

# Spalten für auswählen 
anova_tab <- anova_tab[, c("Effect", "DFn", "DFd", "F", "p", "ges")]

# Partial eta squared berechnen 
# η²p = F*DFn / (F*DFn + DFd)
anova_tab$eta2p <- (anova_tab$F * anova_tab$DFn) / (anova_tab$F * anova_tab$DFn + anova_tab$DFd)

# Zahlen nach APA runden 
anova_tab$F <- round(anova_tab$F, 2)
anova_tab$p <- round(anova_tab$p, 3)
anova_tab$ges <- round(anova_tab$ges, 2)
anova_tab$eta2p <- round(anova_tab$eta2p, 2)

# P-Werte APA Konform
# Erstens: Kopie der numerischen p-Werte
p_values <- anova_tab$p
# Zweitens: p < 0.001 als "< .001" markieren, alle anderen runden
p_formatted <- character(length(p_values))  # leeres Character-Vector
for(i in seq_along(p_values)){
  if(p_values[i] < 0.001){
    p_formatted[i] <- "< .001"
  } else {
    p_formatted[i] <- sprintf("%.3f", p_values[i])  # nur echte Zahlen hier
  }
}
# Drittens: Ergebnis zu Tabelle hinzufügen
anova_tab$p_formatted <- p_formatted


# Spaltennamen gemäß APA ändern
colnames(anova_tab) <- c("Effekt", "df1", "df2", "F", "p", "η²", "ηₚ²")
# Tabelle erstellen
colnames(anova_tab) <- c("Effekt", "df1", "df2", "F", "p", "η²", "ηₚ²", "p-Wert")
table <- flextable(anova_tab[, c("Effekt", "df1", "df2", "F", "p-Wert", "η²", "ηₚ²")])
table <- theme_booktabs(table)
table <- autofit(table)
table

# direkt in Word-Datei speichern
doc <- read_docx() #bzw. vielleicht eine Kopie oder einfach nur eine Word Datei "Results ANOVA"
doc <- body_add_par(doc, "ANOVA Ergebnisse für FQ1", style = "heading 1") #erstellt einfach nur den Satz in den ANführungszeichen, ist aber nützlich zur Übersihct
doc <- body_add_flextable(doc, table) #auch hier die selbe Word Datei
print(doc, target = "C:/Users/anna-/Documents/EmPra WS202526/R/ANOVAs/Tabellen/ANOVA_Tabelle_FQ1.docx")