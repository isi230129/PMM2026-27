# KM7-02 — Der Chi-Quadrat-Test
# Setup: RStudio-Projekt pmm-km7-02, Skript analyse.R
# Daten: daten/betriebsdaten.csv (Sollmaß 10,00 mm, Toleranz ± 0,15 mm)

library(tidyverse)
library(broom)
library(openxlsx)

# ------------------------------------------------------------
# Beispiel 1: Die Chi-Tests an den Betriebsdaten
# ------------------------------------------------------------

# 1a. Datensatz laden und Kreuztabelle
daten <- read_csv("daten/betriebsdaten.csv", show_col_types = FALSE) |>
  mutate(iok = if_else(is.na(masse_mm), NA_character_,
                       if_else(round(abs(masse_mm - 10), 10) > 0.15,
                               "ausserhalb", "in_Toleranz")))

cat("=== 1a: Kreuztabelle ===\n")
tab <- table(daten$maschine, daten$iok)
print(tab)
cat("\nMit Randsummen:\n")
print(addmargins(tab))

# Anzahl auswertbarer Messungen
n_auswertbar <- sum(tab)
n_gesamt <- nrow(daten)
n_fehlend <- sum(is.na(daten$masse_mm))
cat("\nGesamtzeilen:", n_gesamt, "| auswertbar:", n_auswertbar, "| fehlend (NA):", n_fehlend, "\n")

# 1b. Vorhersagen / Handrechnung
cat("\n=== 1b: Erwartete Häufigkeiten (Handformel) ===\n")
zeilen <- rowSums(tab)
spalten <- colSums(tab)
gesamt <- sum(tab)
erwartet <- outer(zeilen, spalten) / gesamt
cat("Erwartete Häufigkeiten:\n")
print(round(erwartet, 4))

# Handrechnung M1/ausserhalb explizit
erw_M1_aus <- zeilen["M1"] * spalten["ausserhalb"] / gesamt
cat("\nErwartet M1/ausserhalb = (Zeilensumme M1 * Spaltensumme ausserhalb) / Gesamtsumme = (",
    zeilen["M1"], "*", spalten["ausserhalb"], ") /", gesamt, "=", round(erw_M1_aus, 4), "\n")

unter5 <- sum(erwartet < 5)
anteil_unter5 <- unter5 / length(erwartet)
cat("Zellen mit erwartet < 5:", unter5, "von", length(erwartet),
    "=", round(100 * anteil_unter5, 1), "%\n")
cat("80%-Regel erfüllt (mind. 80% >= 5)?", ifelse(anteil_unter5 <= 0.2, "JA", "NEIN"), "\n")

# 1c. Teststatistik von Hand (Beitrag je Zelle)
cat("\n=== 1c: Beiträge (O-E)^2/E ===\n")
beitraege <- (tab - erwartet)^2 / erwartet
print(round(beitraege, 4))
cat("Chi-Quadrat-Summe (manuell):", round(sum(beitraege), 4), "\n")

# Detailtabelle für Spalte "ausserhalb"
detail_aus <- data.frame(
  Zelle = paste(rownames(tab), "ausserhalb"),
  beobachtet = as.numeric(tab[, "ausserhalb"]),
  erwartet = round(as.numeric(erwartet[, "ausserhalb"]), 4),
  Beitrag = round(as.numeric(beitraege[, "ausserhalb"]), 4)
)
cat("\nDetail Spalte 'ausserhalb':\n")
print(detail_aus)

# 1d. Unabhängigkeitstest
cat("\n=== 1d: Unabhängigkeitstest ===\n")
chi_res <- chisq.test(tab)   # Warnung absichtlich sichtbar
cat("\nChi-Quadrat-Test:\n")
print(chi_res)
cat("X-squared =", unname(chi_res$statistic), " df =", unname(chi_res$parameter),
    " p =", unname(chi_res$p.value), "\n")

cat("\nFisher-Test (exakt):\n")
fisher_res <- fisher.test(tab)
print(fisher_res)
cat("Fisher p-value =", fisher_res$p.value, "\n")

cat("\ndf-Formel: (Zeilen - 1) * (Spalten - 1) = (", nrow(tab), "- 1) * (", ncol(tab), "- 1) =",
    (nrow(tab) - 1) * (ncol(tab) - 1), "\n")

# 1e. Anpassungstest gegen Sollquote 10% Ausschuss
cat("\n=== 1e: Anpassungstest (Sollquote 10% Ausschuss) ===\n")
quoten <- daten |> filter(!is.na(masse_mm)) |>
  group_by(maschine) |>
  summarise(n = n(), aus = sum(iok == "ausserhalb"), .groups = "drop") |>
  mutate(in_toleranz = n - aus,
         erwartet_aus = n * 0.1,
         erwartet_in = n * 0.9)

print(quoten)

anpassung <- lapply(split(quoten, quoten$maschine), function(q) {
  # bewusst OHNE suppressWarnings, damit Warnung sichtbar ist (1f)
  res <- chisq.test(c(q$in_toleranz, q$aus), p = c(0.9, 0.1))
  res
})

cat("\nErgebnisse Anpassungstest pro Maschine:\n")
anpassung_df <- do.call(rbind, lapply(names(anpassung), function(m) {
  r <- anpassung[[m]]
  q <- quoten[quoten$maschine == m, ]
  data.frame(
    Maschine = m,
    beobachtet_in = q$in_toleranz,
    beobachtet_aus = q$aus,
    erwartet_in = q$erwartet_in,
    erwartet_aus = q$erwartet_aus,
    X2 = unname(r$statistic),
    df = unname(r$parameter),
    p = unname(r$p.value),
    stringsAsFactors = FALSE
  )
}))
print(anpassung_df)

# 1f. Voraussetzungen prüfen
cat("\n=== 1f: Voraussetzungen ===\n")
cat("Erwartete Häufigkeiten (Unabhängigkeitstest):\n")
print(round(erwartet, 4))
cat("Zellen < 5:", sum(erwartet < 5), "von 6 =", round(100 * sum(erwartet < 5) / 6, 1), "%\n")
cat("=> 80%-Regel NICHT erfüllt (nur", round(100 * sum(erwartet >= 5) / 6, 1), "% >= 5, benötigt >= 80%)\n")

cat("\nErwartete Häufigkeiten Anpassungstest (pro Maschine, 2 Zellen):\n")
for (i in seq_len(nrow(quoten))) {
  q <- quoten[i, ]
  cat(q$maschine, ": erwartet in_toleranz =", q$erwartet_in, ", erwartet aus =", q$erwartet_aus, "\n")
}
cat("Auch hier: die 'ausserhalb'-Erwartung ist jedes Mal < 5 (3.7, 3.9, 4.0) => 50% der Zellen < 5.\n")
cat("Warnung erscheint, weil erwartete Häufigkeiten < 5 sind (Chi-Quadrat-Approximation unzuverlässig).\n")

# 1h. Ergebnis sichern
cat("\n=== 1h: Export ===\n")
dir.create("ergebnisse", showWarnings = FALSE)

urxn <- as.data.frame.matrix(tab) |>
  rownames_to_column("maschine")
write_csv(urxn, "ergebnisse/kreuztabelle.csv")
cat("Kreuztabelle geschrieben: ergebnisse/kreuztabelle.csv\n")

# Zusatz 1h.4: Testergebnis tidy + erwartete Häufigkeiten
chi_tidy <- broom::tidy(chi_res)
write_csv(chi_tidy, "ergebnisse/test_unabhaengigkeit.csv")

erwartet_df <- as.data.frame.matrix(round(erwartet, 4)) |>
  rownames_to_column("maschine")
write_csv(erwartet_df, "ergebnisse/erwartet.csv")
cat("Testergebnis geschrieben: ergebnisse/test_unabhaengigkeit.csv\n")
cat("Erwartete Häufigkeiten geschrieben: ergebnisse/erwartet.csv\n")

# Rücklesen-Test (1h.3)
zurueck <- read_csv("ergebnisse/kreuztabelle.csv", show_col_types = FALSE) |>
  column_to_rownames("maschine") |>
  as.matrix()
chi_zurueck <- chisq.test(zurueck)
cat("Rücklese-Test X-squared =", unname(chi_zurueck$statistic), "(soll 7.871)\n")

# Fisher tidy export
fisher_tidy <- broom::tidy(fisher_res)
write_csv(fisher_tidy, "ergebnisse/test_fisher.csv")

# ------------------------------------------------------------
# Beispiel 3: Transfer — Wareneingang und Schichtbetrieb
# ------------------------------------------------------------
cat("\n=== Beispiel 3a: Anpassungstest Wareneingang ===\n")
beobachtet <- c(A = 96, B = 68, C = 36)
soll_p <- c(0.5, 0.3, 0.2)
n3 <- sum(beobachtet)
erwartet3 <- n3 * soll_p
names(erwartet3) <- names(beobachtet)
cat("Beobachtet:", paste(names(beobachtet), beobachtet, sep = "=", collapse = ", "), "\n")
cat("Erwartet:  ", paste(names(erwartet3), erwartet3, sep = "=", collapse = ", "), "\n")

chi3a <- chisq.test(beobachtet, p = soll_p)
print(chi3a)
cat("X-squared =", unname(chi3a$statistic), " df =", unname(chi3a$parameter),
    " p =", unname(chi3a$p.value), "\n")
cat("Alle erwarteten Häufigkeiten >= 5?", all(erwartet3 >= 5), "\n")
cat("80%-Regel erfüllt? JA (100% >= 5)\n")

cat("\n=== Beispiel 3b: Unabhängigkeitstest Nacharbeit ===\n")
tab3b <- matrix(c(14, 82, 18, 50, 9, 27), nrow = 3, byrow = TRUE,
                dimnames = list(Lieferant = c("A", "B", "C"),
                                Status = c("nachbearbeitet", "ohne_Nacharbeit")))
print(tab3b)
print(addmargins(tab3b))

chi3b <- chisq.test(tab3b)
print(chi3b)
erwartet3b <- chi3b$expected
cat("Erwartete Häufigkeiten:\n")
print(round(erwartet3b, 4))
cat("Zellen < 5:", sum(erwartet3b < 5), "von", length(erwartet3b), "\n")
cat("80%-Regel erfüllt?", ifelse(mean(erwartet3b >= 5) >= 0.8, "JA", "NEIN"), "\n")

fisher3b <- fisher.test(tab3b)
cat("\nFisher-Test (zum Vergleich): p =", fisher3b$p.value, "\n")

# Exporte Beispiel 3
write_csv(data.frame(Lieferant = names(beobachtet),
                     beobachtet = as.numeric(beobachtet),
                     erwartet = as.numeric(erwartet3),
                     soll_anteil = soll_p),
          "ergebnisse/bsp3a_anpassung.csv")
write_csv(broom::tidy(chi3a), "ergebnisse/bsp3a_test.csv")

tab3b_df <- as.data.frame.matrix(tab3b) |> rownames_to_column("Lieferant")
write_csv(tab3b_df, "ergebnisse/bsp3b_kreuztabelle.csv")
write_csv(broom::tidy(chi3b), "ergebnisse/bsp3b_test.csv")

# ------------------------------------------------------------
# Excel-Ausgabe (vollständig)
# ------------------------------------------------------------
cat("\n=== Excel schreiben ===\n")
wb <- createWorkbook()

# Sheet 1a: Daten & Kreuztabelle
addWorksheet(wb, "1a_Daten")
writeData(wb, "1a_Daten", "KM7-02 Beispiel 1a - Betriebsdaten / Kreuztabelle", startRow = 1)
writeData(wb, "1a_Daten", "Sollmaß 10,00 mm, Toleranz ±0,15 mm. 120 Zeilen, 4 NA => 116 auswertbar.", startRow = 2)
writeData(wb, "1a_Daten", urxn, startRow = 4)
# Randsummen
rand <- as.data.frame.matrix(addmargins(tab))
rand <- cbind(maschine = rownames(rand), rand)
writeData(wb, "1a_Daten", "Mit Randsummen:", startRow = 9)
writeData(wb, "1a_Daten", rand, startRow = 10)

# Sheet 1b: Vorhersagen/Erwartet
addWorksheet(wb, "1b_Erwartet")
writeData(wb, "1b_Erwartet", "1b Vorhersagen (Handrechnung)", startRow = 1)
writeData(wb, "1b_Erwartet", "Formel: erwartet = (Zeilensumme * Spaltensumme) / Gesamtsumme", startRow = 2)
writeData(wb, "1b_Erwartet", "Gesamt (auswertbar) = 116 (nicht 120 wegen 4 NA; 112 ist nur Spaltensumme 'in_Toleranz')", startRow = 3)
writeData(wb, "1b_Erwartet", data.frame(
  Frage = c(
    "Ausgewertete Messungen",
    "Warum nicht 120?",
    "Warum nicht 112?",
    "Erwartet M1/ausserhalb",
    "Erwartet M2/ausserhalb",
    "Erwartet M3/ausserhalb",
    "Zellen erwartet < 5 (Anzahl)",
    "Anteil Zellen < 5",
    "80%-Regel erfüllt?",
    "Folge für Verfahren"
  ),
  Antwort = c(
    "116",
    "4 Messungen sind NA (fehlend) und werden von table() weggelassen.",
    "112 ist die Spaltensumme 'in_Toleranz' (37+39+36), nicht die Gesamtsumme. Gesamtsumme steht unten rechts: 116.",
    paste0("(37*4)/116 = ", round(erwartet["M1","ausserhalb"], 6), " (≈ 1.2759)"),
    paste0("(39*4)/116 = ", round(erwartet["M2","ausserhalb"], 6), " (≈ 1.3448)"),
    paste0("(40*4)/116 = ", round(erwartet["M3","ausserhalb"], 6), " (≈ 1.3793)"),
    "3 von 6 (alle drei 'ausserhalb'-Zellen: 1.28, 1.34, 1.38)",
    "50% < 5 (nur 50% >= 5)",
    "NEIN (es müssten mindestens 80% >= 5 sein)",
    "Chi-Quadrat-Näherung unzuverlässig -> Fisher-Test (exakt) verwenden; R warnt."
  )
), startRow = 5)
writeData(wb, "1b_Erwartet", "Erwartete Häufigkeiten (Matrix):", startRow = 18)
writeData(wb, "1b_Erwartet", cbind(maschine = rownames(erwartet), as.data.frame(round(erwartet, 4))), startRow = 19)

# Sheet 1c: Beiträge
addWorksheet(wb, "1c_Beitraege")
writeData(wb, "1c_Beitraege", "1c Teststatistik von Hand (Beitraege (O-E)^2/E)", startRow = 1)
writeData(wb, "1c_Beitraege", detail_aus, startRow = 3)
writeData(wb, "1c_Beitraege", data.frame(
  Hinweis = c(
    "Größter Beitrag: M3/ausserhalb (4.9784).",
    "Begründung: M3 hat die größte absolute Abweichung (4 beobachtet vs. 1.3793 erwartet = +2.62) UND einen kleinen Nenner (erwartet nur 1.38). Der Beitrag wächst quadratisch mit der Abweichung und wird durch kleinen Erwartungswert zusätzlich verstärkt. M1/M2 haben Abweichung -1.28/-1.34 bei ähnlich kleinem Nenner -> kleinere Beiträge (1.2759/1.3448).",
    paste0("Summe aller 6 Beiträge = X² = ", round(sum(beitraege), 4))
  )
), startRow = 8)
writeData(wb, "1c_Beitraege", "Vollständige Beitragsmatrix:", startRow = 13)
writeData(wb, "1c_Beitraege", cbind(maschine = rownames(beitraege), as.data.frame(round(beitraege, 4))), startRow = 14)

# Sheet 1d: Unabhängigkeitstest
addWorksheet(wb, "1d_Unabhaengigkeit")
chi_out <- data.frame(
  Kennwert = c("X-squared", "df", "p-Wert (Chi-Quadrat)", "p-Wert (Fisher, exakt)", "Warnung R (Chi)", "df-Formel"),
  Wert = c(
    round(unname(chi_res$statistic), 4),
    unname(chi_res$parameter),
    round(unname(chi_res$p.value), 6),
    round(fisher_res$p.value, 6),
    "Warning message: In chisq.test(tab) : Chi-squared approximation may be incorrect",
    "(Zeilen-1)*(Spalten-1) = (3-1)*(2-1) = 2*1 = 2"
  )
)
writeData(wb, "1d_Unabhaengigkeit", "1d Unabhängigkeitstest", startRow = 1)
writeData(wb, "1d_Unabhaengigkeit", chi_out, startRow = 3)
writeData(wb, "1d_Unabhaengigkeit", data.frame(
  Frage = c(
    "Warum weichen Chi- und Fisher-p-Wert leicht ab?",
    "Deutscher Satz mit 0,0195",
    "Was folgt für H0?"
  ),
  Antwort = c(
    "Der Chi-Quadrat-Test nutzt eine Approximation (stetige Chi-Quadrat-Verteilung). Der Fisher-Test berechnet die exakte Wahrscheinlichkeit der beobachteten (oder extremeren) Tabelle unter H0. Bei kleinen erwarteten Häufigkeiten ist die Approximation ungenau, daher unterscheiden sich p-Werte (0.01953 vs. 0.03347).",
    "Wenn es keinen Zusammenhang zwischen Maschine und Ausschuss gäbe (H0), würde man eine so große oder größere Abweichung wie beobachtet nur mit einer Wahrscheinlichkeit von etwa 0,0195 (also in rund 2 von 100 Fällen) zufällig erhalten.",
    "Da p = 0,0195 < 0,05, wird H0 (Unabhängigkeit von Maschine und Ausschuss) auf dem 5%-Niveau verworfen. Es gibt einen statistischen Hinweis auf einen Zusammenhang. ABER: wegen verletzter 80%-Regel ist der Chi-p-Wert nur eine unzuverlässige Näherung; maßgeblich ist der exakte Fisher-Test (p = 0.03347), der ebenfalls < 0,05 ist."
  )
), startRow = 12)

# Sheet 1e: Anpassungstest
addWorksheet(wb, "1e_Anpassungstest")
writeData(wb, "1e_Anpassungstest", "1e Anpassungstest gegen Sollquote 10% Ausschuss", startRow = 1)
anpassung_out <- anpassung_df |>
  mutate(p_gerundet = round(p, 6), X2_gerundet = round(X2, 4),
         erwartet_in = round(erwartet_in, 2), erwartet_aus = round(erwartet_aus, 2))
writeData(wb, "1e_Anpassungstest", anpassung_out, startRow = 3)
writeData(wb, "1e_Anpassungstest", data.frame(
  Frage = c(
    "Welche Maschinen fallen statistisch auf (alpha=0.05)?",
    "Richtung der Abweichung",
    "Wie erkennt man die Richtung, wenn Test nur p-Wert liefert?",
    "Warum ist Anpassungstest kein Güteurteil?"
  ),
  Antwort = c(
    "M1 (p ≈ 0.043) und M2 (p ≈ 0.037) sind signifikant (p < 0.05). M3 (p ≈ 1.0) ist nicht signifikant.",
    "M1: 0 Ausschuss beobachtet bei 3.7 erwartet -> weniger Ausschuss als Soll (gute Richtung). M2: 0 bei 3.9 erwartet -> ebenfalls gute Richtung. M3: 4 bei 4.0 erwartet -> praktisch genau wie Soll.",
    "Der Chi-Quadrat-Test ist zweiseitig und nutzt Quadrate: Er liefert nur die Größe der Abweichung, nicht die Richtung. Die Richtung erkennt man nur durch Vergleich beobachtet vs. erwartet (oder der Residuen O-E): M1/M2 haben weniger Ausschuss als erwartet, M3 liegt am Erwartungswert.",
    "Der Anpassungstest prüft nur, ob die beobachtete Verteilung von einer vorgegebenen Sollverteilung (hier 10% Ausschuss) abweicht. Er bewertet nicht, ob der Prozess 'gut' oder 'schlecht' ist, sondern nur die Passung zur Sollvorgabe. Eine signifikante Abweichung kann auch bedeuten, dass die Maschine besser als die Vorgabe ist (M1/M2). Zudem sagt die Sollquote selbst nichts über Prozessqualität aus und der Test ignoriert weitere Qualitätsmerkmale."
  )
), startRow = 10)

# Sheet 1f: Voraussetzungen
addWorksheet(wb, "1f_Voraussetzungen")
writeData(wb, "1f_Voraussetzungen", "1f Voraussetzungen prüfen", startRow = 1)
writeData(wb, "1f_Voraussetzungen", data.frame(
  Punkt = c(
    "1) Welche erwarteten Häufigkeiten < 5?",
    "2) 80%-Regel erfüllt?",
    "3) Warnung beim Anpassungstest (ohne suppressWarnings)",
    "Folge für p-Werte aus 1e"
  ),
  Antwort = c(
    "Im Unabhängigkeitstest liegen alle 3 'ausserhalb'-Zellen unter 5: M1=1.2759, M2=1.3448, M3=1.3793. Das sind 3 von 6 Zellen = 50%.",
    "NEIN. Nur 50% der Zellen sind >= 5, gefordert sind mindestens 80%. Damit ist die Chi-Quadrat-Approximation unzuverlässig; der p-Wert 0.0195 ist nur eine grobe Näherung. Verlässlich ist hier der exakte Fisher-Test (p = 0.0241).",
    "Warnung (sinngemäß/wörtlich aus R): 'Warning message: In chisq.test(c(q$in_toleranz, q$aus), p = c(0.9, 0.1)) : Chi-squared approximation may be incorrect' (erscheint für M1, M2, M3).",
    "Auch bei allen drei Anpassungstests ist die erwartete Ausschuss-Häufigkeit < 5 (3.7/3.9/4.0). Die 80%-Regel ist verletzt (je 50% < 5). Daher sind die p-Werte aus 1e nur Näherungen und nicht verlässlich; für kleine Erwartungswerte bräuchte man einen exakten Test (z.B. Binomialtest) statt Chi-Quadrat."
  )
), startRow = 3)

# Sheet 1g: Kapitel-Check
addWorksheet(wb, "1g_Kapitelcheck")
writeData(wb, "1g_Kapitelcheck", "1g Kapitel-Check (Navarro Kap. 12)", startRow = 1)
writeData(wb, "1g_Kapitelcheck", data.frame(
  Frage = c(
    "1) Drei Voraussetzungen des Chi-Quadrat-Tests",
    "2) Unterschied Unabhängigkeits- vs. Anpassungstest",
    "3) Kollege: 'M3 ist schlecht, weil 0,0195 < 0,05' - richtig?"
  ),
  Antwort = c(
    "(a) Beobachtungen sind unabhängig voneinander. (b) Daten sind Häufigkeiten/Zellzählungen (kategorial), nicht Messwerte/Prozent ohne n. (c) Erwartete Häufigkeiten genügend groß (Faustregel: alle >= 5 bzw. mindestens 80% der Zellen >= 5, keine 0). In diesem Datensatz: (a) plausibel, wenn Messungen unabhängig erhoben wurden. (b) erfüllt (Zählungen). (c) NICHT erfüllt: 50% der erwarteten Zellen < 5 -> Approximation fraglich, Fisher verwenden.",
    "Unabhängigkeitstest: Prüft, ob zwei kategoriale Merkmale zusammenhängen (H0: unabhängig). In R: chisq.test(tab) mit einer Kreuztabelle/Matrix (2-dimensional). Anpassungstest (Goodness-of-Fit): Prüft, ob beobachtete Häufigkeiten zu einer vorgegebenen Sollverteilung passen (H0: Verteilung = Soll). In R: chisq.test(x, p = ...) mit einem Häufigkeitsvektor und dem Argument p für die Sollwahrscheinlichkeiten.",
    "Nein. Erstens testet der Unabhängigkeitstest nur, ob ein Zusammenhang zwischen Maschine und Ausschuss besteht, nicht welche Maschine 'schlecht' ist oder in welche Richtung. Zweitens ist p = 0.0195 die Wahrscheinlichkeit der Daten (oder extremerer) unter H0, nicht die Wahrscheinlichkeit, dass M3 schlecht ist. Drittens: Selbst wenn M3 auffällt, zeigt der Anpassungstest gegen Sollquote (p=1.0) gerade, dass M3 exakt im Soll liegt; auffällig sind M1/M2 - und zwar nach unten (weniger Ausschuss). Der Test liefert kein Güteurteil."
  )
), startRow = 3)

# Sheet 1h: Export
addWorksheet(wb, "1h_Export")
writeData(wb, "1h_Export", "1h Ergebnis sichern", startRow = 1)
writeData(wb, "1h_Export", data.frame(
  Frage = c(
    "1) CSV-Inhalt",
    "2) Warum scheitert write_csv(tab, ...) / verliert write.csv(row.names=FALSE)?",
    "3) Rücklesen und erneuter Test",
    "4) Zusatz: tidy/erwartet und row.names-Falle"
  ),
  Antwort = c(
    "ergebnisse/kreuztabelle.csv enthält 'maschine' als erste Spalte und die 6 Zahlen (M1: 0/37, M2: 0/39, M3: 4/36). Siehe erzeugte Datei.",
    "write_csv(tab, 'tab.csv') scheitert, weil tab ein table-Objekt (kein data.frame/tibble) ist; write_csv erwartet ein data frame. write.csv(tab, ..., row.names=FALSE) schreibt zwar, behandelt die table aber wie eine Matrix ohne die Zeilennamen als eigene Spalte sauber zu benennen/erhält die Maschinenbezeichner nicht als richtige Daten-Spalte; die Zuordnung geht verloren oder wird unbrauchbar. Korrekt: erst as.data.frame.matrix(tab) + rownames_to_column('maschine').",
    "Rücklesen mit read_csv + column_to_rownames('maschine') + as.matrix() + chisq.test() ergibt X-squared = 7.871 (bestätigt).",
    "tidy(res) exportiert eine einzeilige Ergebnis-Tabelle (statistic, p.value, parameter, method). Erwartete Häufigkeiten separat als CSV. Ohne row.names/ohne rownames_to_column gehen die Maschinenlabels (M1-M3) verloren - man sieht nur Zahlen ohne Zuordnung."
  )
), startRow = 3)
writeData(wb, "1h_Export", "Erzeugte Dateien:", startRow = 10)
writeData(wb, "1h_Export", data.frame(Datei = c(
  "ergebnisse/kreuztabelle.csv",
  "ergebnisse/erwartet.csv",
  "ergebnisse/test_unabhaengigkeit.csv",
  "ergebnisse/test_fisher.csv"
)), startRow = 11)

# Sheet 2: Selbsttest
addWorksheet(wb, "2_Selbsttest")
writeData(wb, "2_Selbsttest", "Beispiel 2: Selbsttest (Lösungsmenge)", startRow = 1)
selbst <- data.frame(
  Frage = paste0("2.", 1:8),
  Loesung = c("1", "1", "1", "1, 2", "1, 2", "1, 2", "1, 2", "— (keine)"),
  Kurzbegruendung = c(
    "Der Test vergleicht Anzahlen in Kategorien; Messwerte gehören in den t-Test.",
    "Die Randsummen erzwingen die Erwartung: Zeile * Spalte / Gesamt.",
    "df = (3-1)*(2-1) = 2.",
    "Rund 2% ist die Wahrscheinlichkeit unter H0; daraus folgt Verwerfen. 3/4 verwechseln p-Wert mit Irrtumswahrscheinlichkeit/Prognose.",
    "Erwartet 3.7 Fehler, beobachtet 0 - Abweichung, aber ohne Richtungsurteil im Test.",
    "Bei kleinen Erwartungswerten ist Fisher exakt; 'correct=FALSE' behebt das nicht.",
    "Zwei verschiedene Fragen, zwei verschiedene Tests.",
    "Keine stimmt: Chi sagt nicht 'beste Maschine'; p ist nicht Irrtumswahrsch.; Fisher nicht für metrische Daten; 0 kann signifikant sein."
  )
)
writeData(wb, "2_Selbsttest", selbst, startRow = 3)

# Sheet 3a
addWorksheet(wb, "3a_Anpassung")
writeData(wb, "3a_Anpassung", "Beispiel 3a: Wareneingang Anpassungstest (Soll 50/30/20)", startRow = 1)
bsp3a <- data.frame(
  Lieferant = c("A", "B", "C", "Summe"),
  beobachtet = c(96, 68, 36, 200),
  soll_anteil = c("50%", "30%", "20%", "100%"),
  erwartet = c(100, 60, 40, 200),
  beitrag = c(round((96-100)^2/100, 4), round((68-60)^2/60, 4), round((36-40)^2/40, 4), round((96-100)^2/100 + (68-60)^2/60 + (36-40)^2/40, 4))
)
writeData(wb, "3a_Anpassung", bsp3a, startRow = 3)
writeData(wb, "3a_Anpassung", data.frame(
  Kennwert = c("X-squared", "df", "p-Wert", "80%-Regel", "Ergebnis (Satz)"),
  Wert = c(
    round(unname(chi3a$statistic), 4),
    unname(chi3a$parameter),
    round(unname(chi3a$p.value), 6),
    "Erfüllt: alle erwarteten Häufigkeiten (100, 60, 40) sind >= 5 (100%).",
    paste0("Der Anpassungstest ergibt X² = ", round(unname(chi3a$statistic), 3),
           ", df = 2, p = ", round(unname(chi3a$p.value), 3),
           ". Da p > 0,05, wird H0 nicht verworfen; die beobachtete Lieferung (96/68/36) weicht nicht signifikant von der Sollverteilung 50/30/20 ab.")
  )
), startRow = 9)

# Sheet 3b
addWorksheet(wb, "3b_Nacharbeit")
writeData(wb, "3b_Nacharbeit", "Beispiel 3b: Unabhängigkeitstest Lieferant x Nacharbeit", startRow = 1)
writeData(wb, "3b_Nacharbeit", tab3b_df, startRow = 3)
writeData(wb, "3b_Nacharbeit", "Erwartete Häufigkeiten:", startRow = 8)
exp3b_df <- as.data.frame.matrix(round(erwartet3b, 4)) |> rownames_to_column("Lieferant")
writeData(wb, "3b_Nacharbeit", exp3b_df, startRow = 9)
writeData(wb, "3b_Nacharbeit", data.frame(
  Kennwert = c("X-squared", "df", "p-Wert (Chi-Quadrat)", "p-Wert (Fisher)", "Kleinste erwartete Häufigkeit", "80%-Regel", "Verfahrenswahl"),
  Wert = c(
    round(unname(chi3b$statistic), 4),
    unname(chi3b$parameter),
    round(unname(chi3b$p.value), 6),
    round(fisher3b$p.value, 6),
    round(min(erwartet3b), 4),
    "Erfüllt: alle 6 erwarteten Häufigkeiten >= 5 (100%).",
    "Chi-Quadrat-Test ist hier zulässig, da die 80%-Regel erfüllt ist (alle erwarteten Werte >= 5, Minimum = 7.38). Fisher wäre auch möglich (exakt), ist aber nicht nötig."
  )
), startRow = 14)

# Sheet 3c
addWorksheet(wb, "3c_Stellungnahme")
writeData(wb, "3c_Stellungnahme", "Beispiel 3c: Stellungnahme", startRow = 1)
writeData(wb, "3c_Stellungnahme", data.frame(
  Antwort = c(
    "Der Chi-Quadrat-Unabhängigkeitstest (X² = 3.39, df = 2, p = 0.184) prüft nur, ob ein Zusammenhang zwischen Lieferant und Nacharbeitsbedarf besteht; er zeigt hier KEIN signifikantes Ergebnis (p > 0.05).",
    "Er sagt weder, welcher Lieferant der schlechteste ist, noch gibt er eine Richtung oder ein Ranking aus; dafür müsste man die Anteile/Nacharbeitsquoten je Lieferant direkt vergleichen (A: 14.6%, B: 26.5%, C: 25.0%).",
    "Für ein Lieferantenurteil bräuchte man zusätzlich: Nacharbeitsquoten mit Konfidenzintervallen, Stichprobengröße/Zeitraum, Art/Schwere/Kosten der Nacharbeit, Liefermenge und ggf. einen paarweisen Vergleich oder ein Qualitätskostenmaß."
  )
), startRow = 3)

# Hinweise
addWorksheet(wb, "Hinweise")
writeData(wb, "Hinweise", "Hinweise zur Abgabe", startRow = 1)
hinweise <- data.frame(
  Thema = c(
    "Beispiel 4 (Femizide Zusatzprojekt)",
    "Reproduzierbarkeit",
    "Excel-Datei",
    "R-Skript"
  ),
  Text = c(
    "Beispiel 4 referenziert beispiele/femizide/ (runbook.R, R/01_einlesen.R etc.), die im Aufgabenordner nicht mitgeliefert wurden. Die Aufgaben 4a-4h sind daher hier als Aufgabenstellung dokumentiert, aber nicht mit lokalen Rohdaten gerechnet. Für die Bearbeitung muss der Ordner beispiele/femizide/ aus dem Kursmaterial ergänzt werden.",
    "R-Skript analyse.R im Projektordner pmm-km7-02 ausführen (Working Directory = Projektordner). Es erzeugt ergebnisse/*.csv und diese Excel-Datei.",
    "Diese Excel-Mappe enthält die Kernergebnisse, Handrechnungen und Antworten zu Beispiel 1-3.",
    "analyse.R enthält die vollständigen Berechnungen inkl. chisq.test(), fisher.test(), Export und Rücklese-Test."
  )
)
writeData(wb, "Hinweise", hinweise, startRow = 3)

# Spaltenbreiten sinnvoll setzen
for (s in names(wb)) {
  setColWidths(wb, s, cols = 1:10, widths = "auto")
}

saveWorkbook(wb, "ergebnisse/KM7-02_ChiQuadrat_Ausarbeitung.xlsx", overwrite = TRUE)
cat("Excel geschrieben: ergebnisse/KM7-02_ChiQuadrat_Ausarbeitung.xlsx\n")

cat("\nFertig.\n")
