# Praxistest PMM - 5AHWIT - 15.12.2026 (Baeckerei / Teiglinge)
# Aufgabe 1: Teiglinge in der Baeckerei
# Ausfuehren: Source (oben rechts) oder Zeile fuer Zeile.

# 1) Einlesen
# Die Datei verwendet ";" als Trennzeichen und "," als Dezimalzeichen
# (anders als im Unterricht). Deshalb: sep=";", dec=",".
# Wichtig: ohne dec="," wuerde R die Kommazahlen falsch lesen oder als Text erkennen.
teiglinge <- read.csv("daten/teiglinge.csv", sep = ";", dec = ",", stringsAsFactors = FALSE)

# Kontrolle: Struktur und erste Werte gegen die CSV-Datei pruefen
cat("\n========== Struktur ==========\n")
str(teiglinge)
cat("\n========== Erste 10 Werte (Kontrolle gegen CSV) ==========\n")
print(head(teiglinge, 10))
cat("\nKlasse von gewicht_g:", class(teiglinge$gewicht_g), "\n")
cat("Anzahl fehlender Gewichte (NA):", sum(is.na(teiglinge$gewicht_g)), "\n")

# 2) Neue Spalte is_ok
# Sollgewicht 80 g, Toleranz +-1.5 g => in Ordnung: 78.5 bis 81.5 (inklusive)
# Teiglinge ohne Gewicht bekommen NA.
teiglinge$is_ok <- ifelse(is.na(teiglinge$gewicht_g), NA,
                   ifelse(teiglinge$gewicht_g >= 78.5 & teiglinge$gewicht_g <= 81.5,
                          "in_Toleranz", "ausserhalb"))

# Kontrolle der neuen Spalte
cat("\n========== Haeufigkeiten is_ok ==========\n")
print(table(teiglinge$is_ok, useNA = "ifany"))

# 3) Kreuztabelle Backlinie x is_ok
tab <- table(teiglinge$linie, teiglinge$is_ok)
cat("\n========== Kreuztabelle (Backlinie x is_ok) ==========\n")
print(tab)
cat("\nZeilensummen:\n")
print(rowSums(tab))
cat("\nSpaltensummen:\n")
print(colSums(tab))
cat("\nGesamt (ohne NA):\n")
print(sum(tab))

# 4) Chi-Quadrat-Test
test <- chisq.test(tab)
cat("\n========== Chi-Quadrat-Test ==========\n")
print(test)

cat("\n========== Erwartete Haeufigkeiten ==========\n")
print(round(test$expected, 4))

cat("\n========== Zellbeitraege ( (beobachtet-erwartet)^2 / erwartet ) ==========\n")
print(round(test$residuals^2, 6))

cat("\n========== Zusammenfassung fuer Excel ==========\n")
cat("X^2 =", unname(test$statistic), "\n")
cat("df  =", unname(test$parameter), "\n")
cat("p   =", unname(test$p.value), "\n")
