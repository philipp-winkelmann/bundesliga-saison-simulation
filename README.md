# Bundesliga 2024/25: Poisson-Modell & Saison-Simulation

Wie wahrscheinlich war Bayern Münchens Meisterschaft wirklich? Dieses Projekt schätzt die Torstärke aller 18 Bundesliga-Teams mit einer Poisson-Regression und simuliert daraus die komplette Saison **10.000-mal** (Monte-Carlo-Simulation).

*Studienprojekt an der FH Münster (2026), umgesetzt in R / Quarto. Der Startcode zum Einlesen der Daten wurde im Kurs bereitgestellt.*

**Vollständige Analyse mit Code und Ergebnissen:** [bundesliga_simulation.md](bundesliga_simulation.md)
**Quellcode (Quarto):** [bundesliga_simulation.qmd](bundesliga_simulation.qmd)
---

## Vorgehen

1. **Datenaufbereitung:** Spielergebnisse ins Long-Format gebracht, also eine Zeile pro Team und Spiel.
2. **Poisson-Regression:** `goals ~ home + team + opponent` schätzt die erwarteten Tore eines Teams abhängig von Heimspiel, eigener Angriffsstärke und Defensivstärke des Gegners.
3. **Erwartete Tore (λ):** Für jedes Saisonspiel werden die erwarteten Tore von Heim- und Auswärtsteam berechnet.
4. **Monte-Carlo-Simulation:** Für jedes Spiel werden Tore per Zufall aus der Poisson-Verteilung gezogen, daraus wird die Abschlusstabelle berechnet. Das Ganze wird 10.000-mal wiederholt.
5. **Auswertung:** Meisterwahrscheinlichkeit (Anteil der Saisons auf Platz 1) und durchschnittliche Punkte je Team.

## Ergebnisse

| Team | Meisterwahrscheinlichkeit | Ø Punkte |
|---|---|---|
| Bayern München | **94,97 %** | 82,6 |
| Bayer Leverkusen | 3,05 % | 64,7 |
| Eintracht Frankfurt | 0,97 % | 60,8 |
| Borussia Dortmund | 0,64 % | 59,5 |
| Übrige 14 Teams | jeweils < 0,3 % | – |

- Bayern war laut Modell der klare Favorit. Der Titel war also „verdient“.
- Der **Heimvorteil** ist positiv (Koeffizient 0,081), aber **nicht statistisch signifikant** (p = 0,21).
- Am unteren Ende haben Bochum, Holstein Kiel und Heidenheim das höchste Abstiegsrisiko.

![Meisterwahrscheinlichkeit](bundesliga_simulation_files/figure-commonmark/plot-champion-prob-1.png)

![Punkteverteilung](bundesliga_simulation_files/figure-commonmark/plot-team-points-1.png)

## Grenzen des Modells

- Heim- und Auswärtstore werden **unabhängig** simuliert. In der Realität beeinflussen sich die Teams gegenseitig, etwa durch defensiveres Spiel nach einer Führung.
- Der **Heimvorteil gilt für alle Teams gleich**, obwohl er je nach Stadion und Fans variiert.
- Die Teamstärke ist über die Saison **konstant**. Form, Verletzungen, Trainerwechsel oder Belastung durch den Europapokal werden nicht berücksichtigt.
- Das Modell wurde auf derselben Saison geschätzt, die simuliert wird. Für eine echte Prognose würde man es auf Vorsaison-Daten trainieren.


## Ausführen

1. `bundesliga_simulation.qmd` in RStudio öffnen und **Render** klicken.

Benötigtes Paket: `ggplot2`

## Methoden & Tools

R · Quarto · ggplot2 · Poisson-Regression (GLM) · Monte-Carlo-Simulation
