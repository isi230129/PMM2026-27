# Praxistest PMM – 5AHWIT – 9. Dezember 2026

**Dauer:** 80 Minuten  **Punkte:** 40

| Aufgabe | Inhalt | Punkte | Zeit (Richtwert) |
|---|---|---:|---:|
| 1 | Bäckerei in R | 8 | 15 min |
| 2 | Bäckerei in Excel von Hand rechnen | 12 | 20 min |
| 3 | Zusammenhang von X², df und p-Wert | 8 | 15 min |
| 4 | Studierendendaten ausführen und interpretieren | 12 | 25 min |

## Hilfsmittel

Erlaubt sind die Lesson KM7-02 und deine eigenen Unterlagen aus dem
Unterricht. Zusammenarbeit ist nicht erlaubt. Chatbots und andere
KI-Werkzeuge sind nicht erlaubt.

Die Lesson liegt als Datei im Arbeitslaufwerk: Öffne
`lektion-km7-02/lesson.html` im Windows-Explorer mit einem Doppelklick,
dann öffnet sie sich im Browser. In VS Code wird die Datei nur als Quelltext
angezeigt. Die Links auf andere Lektionen funktionieren in dieser Kopie nicht.

## Wo du arbeitest

Nach der Anmeldung bei Net.FX liegen die Angabedateien im Arbeitslaufwerk
(`Z:`). Du arbeitest direkt dort und kopierst nichts auf den lokalen
Rechner. Alles, was du erstellst oder änderst, speicherst du im
Arbeitslaufwerk. Am Ende gibst du den Test über den Net.FX-Client mit
„Test-Lösung abgeben“ ab. Dort liegen dann:

- dein RStudio-Projekt (die `.Rproj`-Datei) und das Skript `analyse.R`,
- die ausgefüllte Datei `baeckerei.xlsx`,
- dieses `README.md` mit deinen Antworten im Abschnitt „Deine Antworten“.

Die Dateien `daten/`, `studierende.R` und der Ordner `lektion-km7-02/`
bleiben, wie sie sind.

---

## Aufgabe 1 – Teiglinge in der Bäckerei (8 Punkte)

Eine Bäckerei wiegt Teiglinge für Semmeln ab. Sollgewicht **80 g**, Toleranz
**± 1,5 g**. Ein Teigling ist in Ordnung, wenn er zwischen 78,5 g und 81,5 g
wiegt. Die Datei `daten/teiglinge.csv` enthält 400 Wägungen von vier
Backlinien (`L1` bis `L4`). Bei acht Teiglingen wurde das Gewicht nicht
notiert.

1. **Projekt anlegen (2 P).** Lege in diesem Ordner ein RStudio-Projekt an und
   darin das Skript `analyse.R`.
2. **Einlesen (2 P).** Lies `daten/teiglinge.csv` in R ein. Die Datei hat ein
   anderes Trennzeichen und ein anderes Dezimalzeichen als die Datei aus dem
   Unterricht. Kontrolliere die ersten Gewichte in R gegen die Datei: R kann
   Zahlen ohne Fehlermeldung falsch lesen.
3. **Spalte `is_ok` (2 P).** Erstelle eine neue Spalte mit dem Namen
   **`is_ok`**. Sie bekommt den Wert `"in_Toleranz"` oder `"ausserhalb"`.
   Teiglinge ohne Gewicht bekommen `NA`.
4. **Kreuztabelle und Test (2 P).** Erstelle die Kreuztabelle Backlinie ×
   `is_ok` und führe darauf den Chi-Quadrat-Test aus.

Lass dir die Kreuztabelle und das Testergebnis in der Konsole anzeigen. Du
brauchst beide in Aufgabe 2.

## Aufgabe 2 – Dieselbe Auswertung in Excel (12 Punkte)

Öffne `baeckerei.xlsx` direkt aus dem Arbeitslaufwerk und speichere es an Ort und
Stelle, ohne neuen Namen. Zeigt Excel „Geschützte Ansicht“, klicke zuerst auf
„Bearbeiten aktivieren“. Alle grauen Zellen füllst du aus. Rechne nur mit den Grundrechenarten (`+`, `-`, `*`, `/`,
`^` für Quadrat) und Zellbezügen. Die einzige fertig vorgegebene Formel ist
die für den p-Wert.

| Schritt | Zellen | Was du einträgst | Punkte |
|---|---|---|---:|
| 1 Beobachtet | B5 bis C8 | die acht Häufigkeiten aus deiner R-Kreuztabelle | |
| 1 Summen | D5 bis D9, B9, C9 | Zeilensummen, Spaltensummen, Gesamtzahl | 2 |
| 2 Erwartet | B13 bis C16 | Zeilensumme × Spaltensumme ÷ Gesamtzahl | 3 |
| 3 Abweichung | B20 bis C23 | beobachtet − erwartet (Reihenfolge zählt, Vorzeichen behalten; zum Beispiel L1 „ausserhalb“: 6 − 9,75 = −3,75) | 1 |
| 4 Zellbeitrag | B27 bis C30 | Abweichung² ÷ erwartet | 2 |
| X² | B32 | Summe aller acht Zellbeiträge | 2 |
| df | B33 | (Zeilen − 1) × (Spalten − 1) | 1 |
| p-Wert | B34 | `=CHIVERT(B32;B33)` | 1 |

Die Zeilen 5, 13, 20 und 27 gehören zu Linie L1, die Zeilen 8, 16, 23 und 30 zu
L4. Spalte B ist immer „ausserhalb“, Spalte C immer „in_Toleranz“.

Vergleiche am Ende X² und p-Wert in Excel mit deiner R-Ausgabe. Sie müssen
übereinstimmen. Falls die Formel `CHIVERT` auf deinem Rechner nicht
funktioniert, versuche `=CHISQ.VERT.RECHTS(B32;B33)` und sonst die Tabelle in
Aufgabe 3.

## Aufgabe 3 – Wie X², df und p-Wert zusammenhängen (8 Punkte)

### Lies zuerst: Was die Werte bedeuten

- **Beobachtet und erwartet:** *Beobachtet* ist die Zahl, die in der Kreuztabelle
  steht. *Erwartet* ist die Zahl, die in der Zelle stünde, wenn Zeile und
  Spalte nichts miteinander zu tun hätten (Nullhypothese, H₀). Man erhält sie
  aus Zeilensumme × Spaltensumme ÷ Gesamtzahl.
- **X² (Chi-Quadrat):** eine Maßzahl dafür, wie weit beobachtet und erwartet
  in allen Zellen auseinanderliegen. Pro Zelle rechnet man
  (beobachtet − erwartet)² ÷ erwartet, dann addiert man alles. X² ist nie
  negativ; je größer, desto weiter weg von H₀. X² wird aber auch größer, wenn
  mehr Fälle dazukommen oder die Tabelle mehr Zellen hat. Aus X² allein kann
  man deshalb noch nichts schließen.
- **df (Freiheitsgrade):** df = (Zeilen − 1) × (Spalten − 1). Die Zahl sagt, wie
  viele Zellen man frei wählen kann, nachdem alle Summen feststehen. Sie legt
  fest, an welchem Maßstab X² gemessen wird, damit Tabellen unterschiedlicher
  Größe vergleichbar sind. Bei gleichem X² gehört zu einem größeren df ein
  anderer p-Wert.
- **p-Wert:** Wahrscheinlichkeit, dass eine Tabelle *ohne* Zusammenhang (H₀ gilt)
  rein zufällig ein X² ergibt, das mindestens so groß ist wie das berechnete.
  Der p-Wert entsteht also immer aus zwei Zahlen zusammen: X² **und** df. Ein
  kleiner p-Wert (kleiner als 0,05) heißt: Ein so großes X² ist unter H₀
  unwahrscheinlich, H₀ wird verworfen. Ein großer p-Wert heißt: Das X² passt
  zu H₀, es gibt keinen Beleg für einen Zusammenhang.

**Grenzwerte der Chi-Quadrat-Verteilung:** Liegt das berechnete X² über dem
Grenzwert, dann ist der p-Wert kleiner als die Zahl in der Spaltenüberschrift.

| df | X² ab hier: p < 0,05 | p < 0,01 | p < 0,001 |
|---:|---:|---:|---:|
| 1 | 3,84 | 6,63 | 10,83 |
| 2 | 5,99 | 9,21 | 13,82 |
| 3 | 7,81 | 11,34 | 16,27 |
| 4 | 9,49 | 13,28 | 18,47 |
| 5 | 11,07 | 15,09 | 20,52 |
| 6 | 12,59 | 16,81 | 22,46 |
| 7 | 14,07 | 18,48 | 24,32 |
| 8 | 15,51 | 20,09 | 26,12 |
| 9 | 16,92 | 21,67 | 27,88 |
| 10 | 18,31 | 23,21 | 29,59 |

### Dann: zwei Versuche und vier Fragen

**Versuch 1 (gleiche Kreuztabelle, anderes df).** Trage in B36 und B37 die
Formel für den p-Wert ein, einmal mit df = 1 und einmal mit df = 6:

- B36: `=CHIVERT(B32;1)`
- B37: `=CHIVERT(B32;6)`

**Versuch 2 (andere Fallzahl).** Ändere die acht beobachteten Häufigkeiten in
B5 bis C8 vorübergehend auf das Doppelte und sieh dir X² in B32 an. Mache die
Änderung danach mit „Rückgängig“ wieder weg.

Beantworte die Fragen 3a bis 3d in „Deine Antworten“ (je 2 Punkte).

## Aufgabe 4 – Studierende in Österreich (12 Punkte)

Die Datei `daten/studierende.csv` enthält, wie viele Personen in Österreich im
Jahr 2023 nach Fachrichtung, Abschluss und Geschlecht studiert haben (Quelle:
Eurostat). Das Skript `studierende.R` wertet sie vollständig aus. Du musst
keinen Code schreiben, sondern die Ausgaben lesen und deuten.

1. **Ausführen (2 P).** Öffne `studierende.R` in RStudio und klicke auf
   „Source“ (oben rechts). Die Konsole zeigt vier Abschnitte: Kreuztabelle,
   Chi-Quadrat-Test, Frauenanteil in Prozent, Abweichungen (residuen).
2. **Interpretieren (10 P).** Beantworte die Fragen 4a bis 4d in „Deine
   Antworten“. Schreibe in ganzen Sätzen und nenne bei jeder Antwort die
   Zahlen aus der Konsole, auf die du dich stützt.

Die Ausgabe „Abweichungen (residuen)“ zeigt für jede Zelle, wie stark sie vom
erwarteten Wert abweicht – berechnet als (beobachtet − erwartet) geteilt durch
die Wurzel des erwarteten Werts, damit große und kleine Zellen vergleichbar
sind. Null heißt: beobachtet und erwartet sind gleich.
Positive Werte: Es werden mehr Studierende beobachtet als erwartet. Negative
Werte: weniger. Die Zeilen 1 bis 10 gehören zu den zehn Fachrichtungen in der
Reihenfolge der Kreuztabelle.

---

## Deine Antworten

### Aufgabe 3

**3a** (2 P) Notiere den p-Wert aus Aufgabe 2 (df = 3) und die p-Werte aus
Versuch 1 (df = 1 und df = 6). Erkläre, warum sich der p-Wert ändert, obwohl X²
gleich bleibt.

```text
Aus Aufgabe 2 (gleiche Tabelle, X² = 13,33): p-Wert bei df = 3 ist 0,003973 (also p < 0,01). Aus Versuch 1: bei df = 1 ist p = 0,000261, bei df = 6 ist p = 0,038070. Obwohl X² gleich bleibt (13,33), ändert sich der p-Wert, weil der p-Wert immer aus X² und df gemeinsam berechnet wird. Die Freiheitsgrade legen fest, welche Chi-Quadrat-Verteilung als Maßstab gilt: Bei größerem df ist die Verteilung weiter nach rechts verschoben (höherer Erwartungswert), daher wirkt derselbe X²-Wert weniger extrem und der p-Wert wird größer. Bei df = 1 ist X² = 13,33 sehr extrem (weit über 10,83, also p < 0,001), bei df = 6 liegt es nur knapp über dem 0,05-Grenzwert von 12,59 (daher p knapp unter 0,05).
```

**3b** (2 P) Was zeigt Versuch 2? Nenne X² bei den verdoppelten Zahlen und
erkläre, ob die Backlinien dadurch unterschiedlichere Ergebnisse liefern als
vorher.

```text
Bei den verdoppelten Häufigkeiten (B5:C8 jeweils ×2, Gesamtzahl 784 statt 392) verdoppelt sich X² von 13,33 auf 26,66 (p sinkt bei df = 3 auf ca. 0,0000069). Das bedeutet aber nicht, dass die Backlinien unterschiedlichere Ergebnisse liefern als vorher: Die Anteile sind identisch geblieben (z. B. L4 hat weiterhin 19/98 = 19,4 % außerhalb statt z. B. L1 mit 6/98 = 6,1 %). X² wird größer, weil mehr Fälle in die Berechnung eingehen (die Abweichungen werden mitverdoppelt, während im Nenner „erwartet“ nur einfach mitwächst) – X² hängt also von der Fallzahl ab, nicht nur vom Muster. Der gleiche relative Unterschied wird bei größerer Stichprobe nur statistisch besser nachweisbar.
```

**3c** (2 P) Denke dir eine zweite Bäckerei mit derselben Kreuztabelle der
Größe nach (4 Zeilen, 2 Spalten), aber X² = 2,1. Lies mit der Tabelle ab,
ob der p-Wert über oder unter 0,05 liegt. Wie lautet die Entscheidung über H₀,
und was bedeutet sie für die vier Linien dieser Bäckerei, was nicht?

```text
Bei 4 Zeilen und 2 Spalten gilt df = (4−1)×(2−1) = 3. In der Tabelle liegt der Grenzwert für p < 0,05 bei df = 3 bei 7,81. Da X² = 2,1 deutlich unter 7,81 liegt, ist der p-Wert größer als 0,05. Entscheidung: H₀ wird nicht verworfen (beibehalten). Das bedeutet: Es gibt keinen statistischen Beleg für einen Zusammenhang zwischen Backlinie und Ergebnis (in/außer Toleranz); die beobachteten Unterschiede können gut durch Zufall entstanden sein. Es bedeutet nicht, dass die vier Linien nachweislich gleich gut sind oder dass es keinen Unterschied gibt – nur, dass die Daten keinen ausreichenden Beleg für einen Unterschied liefern.
```

**3d** (2 P) In der Bäckerei gehen rund 392 Teiglinge in den Test ein, bei den
Studierenden sind es rund 362 000. X² ist dort etwa 54 500, hier etwa 13. Hei**ß**t
das, der Zusammenhang bei den Studierenden ist „4000-mal stärker“? Begründe mit
den beiden Gründen, die X² größer machen.

```text
Nein, das heißt nicht, dass der Zusammenhang 4000-mal stärker ist. X² ist zwischen unterschiedlichen Datensätzen nicht direkt als Stärke vergleichbar, weil es aus zwei Gründen größer wird: (1) Größere Fallzahl: Bei den Studierenden gehen rund 362.000 Fälle ein, bei der Bäckerei nur 392. X² wächst mit der Anzahl der Beobachtungen, selbst wenn das Muster gleich bliebe (siehe Versuch 2). (2) Mehr Zellen in der Tabelle: Die Studierenden-Tabelle hat 10 Zeilen × 6 Spalten = 60 Zellen (df = 45), die Bäckerei nur 4 × 2 = 8 Zellen (df = 3); mehr Zellbeiträge werden aufsummiert. Um die Evidenz/Stärke zu beurteilen, muss man X² zusammen mit df als p-Wert interpretieren (und für Stärke eigene Maße wie Cramérs V nutzen) – nicht X² allein.
```

### Aufgabe 4

**4a** (2 P) Nenne die Fachrichtung mit dem höchsten und die mit dem
niedrigsten Frauenanteil im Bachelor, jeweils mit dem Prozentsatz.

```text
Den höchsten Frauenanteil im Bachelor hat „Gesundheit und Soziales“ mit 76,9 % (14.398 weiblich von 18.735 insgesamt). Den niedrigsten Frauenanteil im Bachelor hat „Informatik und Kommunikation“ mit 20,4 % (2.967 weiblich von 14.569 insgesamt).
```

**4b** (3 P) Nenne drei Zellen mit der größten Abweichung. Schreibe zu jeder:
Fachrichtung, Spalte, Abweichungswert und ob dort mehr oder weniger Studierende
beobachtet werden als erwartet.

```text
1. Informatik und Kommunikation, Bachelor_männlich: Residuum +79,9. Es werden deutlich mehr Studierende beobachtet als erwartet (beobachtet 11.602, erwartet ca. 5.615).
2. Technik und Ingenieurwesen, Bachelor_männlich: Residuum +69,4. Es werden deutlich mehr Studierende beobachtet als erwartet (beobachtet 18.716, erwartet ca. 11.325).
3. Pädagogik, Bachelor_weiblich: Residuum +69,4. Es werden deutlich mehr Studierende beobachtet als erwartet (beobachtet 21.809, erwartet ca. 13.693).
(Alle drei Werte stammen aus der Ausgabe „Abweichungen (residuen)“; positive Residuen bedeuten „mehr beobachtet als erwartet“.)
```

**4c** (3 P) Beschreibe in drei bis vier Sätzen das Muster: Welche
Fachrichtungen sind von Frauen oder von Männern stärker besetzt als erwartet?
Ändert sich das Muster vom Bachelor über den Master zum Doktorat?

```text
Frauen sind vor allem in Pädagogik (Bachelor weiblich Residuum +69,4; Frauenanteil Bachelor 70,5 %, Master 77,4 %, Doktorat 75,4 %) und in Gesundheit und Soziales (Bachelor Frauenanteil 76,9 %, Residuum Bachelor_weiblich +19,7) sowie tendenziell in Kunst und Geisteswissenschaften (Bachelor 65,7 % Frauen) und Sozialwissenschaften (Bachelor 64,1 %) stärker vertreten als erwartet. Männer sind dagegen besonders stark in Informatik und Kommunikation (Bachelor_männlich +79,9, Master_männlich +24,2; Frauenanteil nur 20,4 % im Bachelor) und Technik und Ingenieurwesen (Bachelor_männlich +69,4, Master_männlich +23,2; Frauenanteil 31,4 % im Bachelor) überrepräsentiert, was sich in stark negativen Residuen bei den weiblichen Spalten dieser Fächer zeigt (z. B. Informatik Bachelor_weiblich −47,2). Das Grundmuster (technische/IT-Fächer männerdominiert, Pädagogik/Gesundheit/Geisteswissenschaften frauendominiert) bleibt über Bachelor, Master und Doktorat grundsätzlich bestehen, schwächt sich aber in einigen Fächern auf höheren Abschlussstufen ab (z. B. Gesundheit und Soziales Frauenanteil 76,9 % → 60,3 % → 53,7 %; Kunst und Geisteswissenschaften 65,7 % → 63,3 % → 55,3 %), während es in anderen (z. B. Informatik/Technik) nahezu stabil bleibt.
```

**4d** (2 P) Nenne zwei mögliche Erklärungen für das Muster. Schreibe dazu
einen Satz, was der Chi-Quadrat-Test über die Ursachen *nicht* aussagt.

```text
Mögliche Erklärungen sind erstens gesellschaftliche Rollenbilder und Sozialisationsprozesse, die Interessen und Studienwahl schon vor dem Studium beeinflussen (z. B. MINT vs. soziale/pädagogische Berufe). Zweitens können unterschiedliche wahrgenommene Berufsaussichten, Arbeitsplatzkulturen oder fehlende Vorbilder/Role Models in bestimmten Fachrichtungen dazu beitragen, dass sich Frauen und Männer ungleich auf die Fächer verteilen. Der Chi-Quadrat-Test zeigt nur, dass ein statistisch auffälliger Zusammenhang zwischen Fachrichtung/Abschluss und Geschlecht besteht (H₀ der Unabhängigkeit wird verworfen, X² = 54.506, df = 45, p < 0,001) – er sagt nichts darüber aus, welche Ursachen dieses Muster hat oder in welche Richtung ein möglicher Einfluss wirkt.
```
