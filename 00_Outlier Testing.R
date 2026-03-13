setwd("C:/Users/anna-/Documents/EmPra WS202526/CSV dateien")
library("rstatix")
library("tidyverse")
library("ggpubr")

## identify_outliers() -> Außreißer: "1.Quartil-1,5*Interquatilsabstände" bzw. "3.Quartil+1,5*Interquatilsabstände" 
#### -> bei "extremer Ausreißer" wird der Multiplikator der Interquartilsabstände 3 statt 1.5
###### Ergebnis: 2 wiederholte extreme Ausreißer: A09, A12 werden rausgenommen

#Isolierung von UV:Instruktion(ACT)/Gruppierung nach UVs
outliersRT.FQ.INH <- read.csv("dataRTFehler_wide.csv")
outliersRT.FQ.INH <- filter(outliersRT.FQ.INH, !UV.Instruk.x %in% c("ACT")) 
View(outliersRT.FQ.INH) 

identify_outliers(outliersRT.FQ.INH, RT1.parallel.inkomp)
identify_outliers(outliersRT.FQ.INH, RT1.parallel.komp)
identify_outliers(outliersRT.FQ.INH, RT1.seriell.inkomp)
identify_outliers(outliersRT.FQ.INH, RT1.seriell.komp)
identify_outliers(outliersRT.FQ.INH, RT2.parallel.inkomp)
identify_outliers(outliersRT.FQ.INH, RT2.parallel.komp)
identify_outliers(outliersRT.FQ.INH, RT2.seriell.inkomp) #2Aureißer(A02,A14)
identify_outliers(outliersRT.FQ.INH, RT2.seriell.komp)
identify_outliers(outliersRT.FQ.INH, FehlerQuote1.parallel.inkomp) #1Außreißer (A12)
identify_outliers(outliersRT.FQ.INH, FehlerQuote1.parallel.komp) #1Außreißer (A12)
identify_outliers(outliersRT.FQ.INH, FehlerQuote1.seriell.inkomp) #1extremerAußreißer (A12)
identify_outliers(outliersRT.FQ.INH, FehlerQuote1.seriell.komp) #1extremerAußreißer (A12)
identify_outliers(outliersRT.FQ.INH, FehlerQuote2.parallel.inkomp)
identify_outliers(outliersRT.FQ.INH, FehlerQuote2.parallel.komp) #1extremerAußreißer (A12)
identify_outliers(outliersRT.FQ.INH, FehlerQuote2.seriell.inkomp) #1extremerAußreißer (A12)
identify_outliers(outliersRT.FQ.INH, FehlerQuote2.seriell.komp) #1extremerAußreißer (A12)

## A12 raus?



#Isolierung von UV:Instruktion(ACT)/Gruppierung nach UVs
outliersRT.FQ.ACT <- read.csv("dataRTFehler_wide.csv")
outliersRT.FQ.ACT <- filter(outliersRT.FQ.ACT, !UV.Instruk.x %in% c("INH")) 
View(outliersRT.FQ.ACT) 

identify_outliers(outliersRT.FQ.ACT, RT1.parallel.inkomp)
identify_outliers(outliersRT.FQ.ACT, RT1.parallel.komp)
identify_outliers(outliersRT.FQ.ACT, RT1.seriell.inkomp)
identify_outliers(outliersRT.FQ.ACT, RT1.seriell.komp)
identify_outliers(outliersRT.FQ.ACT, RT2.parallel.inkomp)
identify_outliers(outliersRT.FQ.ACT, RT2.parallel.komp) #1extremerAußreißer (A13)
identify_outliers(outliersRT.FQ.ACT, RT2.seriell.inkomp) 
identify_outliers(outliersRT.FQ.ACT, RT2.seriell.komp)
identify_outliers(outliersRT.FQ.ACT, FehlerQuote1.parallel.inkomp) #1extremerAußreißer (A09)
identify_outliers(outliersRT.FQ.ACT, FehlerQuote1.parallel.komp) #1extremerAußreißer (A09)
identify_outliers(outliersRT.FQ.ACT, FehlerQuote1.seriell.inkomp) #1extremerAußreißer (A09)
identify_outliers(outliersRT.FQ.ACT, FehlerQuote1.seriell.komp) #1extremerAußreißer (A09)
identify_outliers(outliersRT.FQ.ACT, FehlerQuote2.parallel.inkomp) #1extremerAußreißer (A09) #2Ausreißer (A15,V05)
identify_outliers(outliersRT.FQ.ACT, FehlerQuote2.parallel.komp) #1extremerAußreißer (A09)
identify_outliers(outliersRT.FQ.ACT, FehlerQuote2.seriell.inkomp) #1extremerAußreißer (A09)
identify_outliers(outliersRT.FQ.ACT, FehlerQuote2.seriell.komp) #1extremerAußreißer (A09)

## A09 ist eh raus wegen fehlenden Daten ("NA" im Datensatz)
