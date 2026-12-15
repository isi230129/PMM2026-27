# Aufgabe 1 - Teiglinge in der Bäckerei
# 5AHWIT, 2026-12-15

library(tidyverse)

# 2. Einlesen
# Die Datei verwendet Semikolon als Trennzeichen und Komma als Dezimalzeichen.
# Deshalb read_csv2() (bzw. read_delim mit delim=";" und locale decimal_mark=",").
teiglinge <- read_csv2("daten/teiglinge.csv")

# Kontrolle: erste Gewichte gegen die CSV prüfen
print(head(teiglinge, 10))
print(summary(teiglinge$gewicht_g))
# In der CSV stehen z. B. 79,3 / 79,9 / 80,4 / 78,9 / 81,1 ... -> passt.

# 3. Spalte is_ok
# In Ordnung: 78,5 g bis 81,5 g (inklusive). Fehlende Gewichte -> NA.
teiglinge <- teiglinge |>
  mutate(
    is_ok = case_when(
      is.na(gewicht_g) ~ NA_character_,
      gewicht_g >= 78.5 & gewicht_g <= 81.5 ~ "in_Toleranz",
      TRUE ~ "ausserhalb"
    )
  )

# Kontrolle
print(count(teiglinge, is_ok))

# 4. Kreuztabelle Backlinie x is_ok und Chi-Quadrat-Test
kreuz <- table(teiglinge$linie, teiglinge$is_ok)
cat("\n========== Kreuztabelle (Backlinie x is_ok) ==========")
print(kreuz)

test <- chisq.test(kreuz)
cat("\n========== Chi-Quadrat-Test ==========")
print(test)

cat("\nErwartete Häufigkeiten:\n")
print(test$expected)
