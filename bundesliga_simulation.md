# Bundesliga 2024/25: Poisson-Modell & Saison-Simulation
Philipp Winkelmann

## Daten

<details class="code-fold">
<summary>Startcode anzeigen</summary>

``` r
library(ggplot2)

data_candidates <- c(
  "bundesliga_2024_25.csv",
  "static/bundesliga_2024_25.csv"
)

data_file <- data_candidates[file.exists(data_candidates)][1]

if (length(data_file) == 0 || is.na(data_file)) {
  stop("Die Datei 'bundesliga_2024_25.csv' wurde nicht gefunden.")
}

matches <- read.csv(data_file, stringsAsFactors = FALSE)
matches$date <- as.Date(matches$date)
matches$match_id <- seq_len(nrow(matches))

matches_long <- rbind(
  data.frame(
    match_id = matches$match_id,
    matchday = matches$matchday,
    team = matches$home_team,
    opponent = matches$away_team,
    home = 1L,
    goals = matches$home_goals,
    stringsAsFactors = FALSE
  ),
  data.frame(
    match_id = matches$match_id,
    matchday = matches$matchday,
    team = matches$away_team,
    opponent = matches$home_team,
    home = 0L,
    goals = matches$away_goals,
    stringsAsFactors = FALSE
  )
)

matches_long$team <- factor(matches_long$team)
matches_long$opponent <- factor(matches_long$opponent)
```

</details>

## Teil 1: Modell

*goals beschreibt die Zielvariable, also die Variable, die mithilfe der
anderen Variablen (home, team, opponent) erklärt werden soll. Das Modell
beschreibt die erwartete Toranzahl eines Teams in Abhängigkeit davon, ob
es zuhause (home) spielt, welches Team angreift (team) und gegen welchen
Gegner gespielt wird (opponent). Dabei ist Bayer Leverkusen die
Referenzkategorie, weshalb das Team nicht als eigener Koeffizient im
Output erscheint. Der Intercept beschreibt den Basisfall des
Poisson-Modells, während der mögliche Heimvorteil, der in der Bundesliga
oft genannt wird, um zu sagen, dass die Heimmannschaft aufgrund des
Austragungsortes einen Vorteil gegenüber der Auswärtsmannschaft hat,
über den Koeffizienten home erfasst wird. Insgesamt modelliert das
Poisson-Modell also die erwartete Toranzahl eines Teams für eine
bestimmte Spielsituation.*

``` r
fit_goals <- glm(
  goals ~ home + team + opponent,
  family = poisson(link = "log"),
  data = matches_long
)

summary(fit_goals)
```


    Call:
    glm(formula = goals ~ home + team + opponent, family = poisson(link = "log"), 
        data = matches_long)

    Coefficients:
                                      Estimate Std. Error z value Pr(>|z|)    
    (Intercept)                       0.505801   0.198648   2.546 0.010890 *  
    home                              0.081380   0.064637   1.259 0.208019    
    teamBayern München                0.307297   0.155194   1.980 0.047694 *  
    teamBorussia Dortmund            -0.005036   0.167607  -0.030 0.976030    
    teamBorussia Mönchengladbach     -0.254724   0.179430  -1.420 0.155716    
    teamEintracht Frankfurt          -0.054020   0.169428  -0.319 0.749852    
    teamFC Augsburg                  -0.714608   0.206334  -3.463 0.000533 ***
    teamFC St. Pauli                 -0.948835   0.222938  -4.256 2.08e-05 ***
    teamHeidenheim                   -0.644708   0.202599  -3.182 0.001462 ** 
    teamHolstein Kiel                -0.344784   0.185614  -1.858 0.063236 .  
    teamMainz 05                     -0.270230   0.179377  -1.506 0.131942    
    teamRB Leipzig                   -0.301881   0.181297  -1.665 0.095890 .  
    teamSC Freiburg                  -0.375083   0.185513  -2.022 0.043190 *  
    teamTSG Hoffenheim               -0.421812   0.189119  -2.230 0.025721 *  
    teamUnion Berlin                 -0.714608   0.206333  -3.463 0.000533 ***
    teamVfB Stuttgart                -0.107038   0.172146  -0.622 0.534083    
    teamVfL Bochum                   -0.756133   0.210537  -3.591 0.000329 ***
    teamVfL Wolfsburg                -0.239984   0.178512  -1.344 0.178832    
    teamWerder Bremen                -0.273144   0.180365  -1.514 0.129927    
    opponentBayern München           -0.266114   0.233928  -1.138 0.255292    
    opponentBorussia Dortmund         0.170222   0.207471   0.820 0.411953    
    opponentBorussia Mönchengladbach  0.263933   0.202380   1.304 0.192184    
    opponentEintracht Frankfurt       0.063222   0.212532   0.297 0.766107    
    opponentFC Augsburg               0.130392   0.207347   0.629 0.529440    
    opponentFC St. Pauli             -0.095723   0.218552  -0.438 0.661396    
    opponentHeidenheim                0.360190   0.197520   1.824 0.068218 .  
    opponentHolstein Kiel             0.597650   0.189496   3.154 0.001611 ** 
    opponentMainz 05                 -0.018860   0.216026  -0.087 0.930431    
    opponentRB Leipzig                0.089267   0.210339   0.424 0.671277    
    opponentSC Freiburg               0.184256   0.205603   0.896 0.370159    
    opponentTSG Hoffenheim            0.431014   0.195214   2.208 0.027251 *  
    opponentUnion Berlin              0.130392   0.207347   0.629 0.529441    
    opponentVfB Stuttgart             0.200964   0.205656   0.977 0.328478    
    opponentVfL Bochum                0.401723   0.195727   2.052 0.040125 *  
    opponentVfL Wolfsburg             0.210775   0.204776   1.029 0.303341    
    opponentWerder Bremen             0.262816   0.202376   1.299 0.194064    
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for poisson family taken to be 1)

        Null deviance: 813.54  on 611  degrees of freedom
    Residual deviance: 681.20  on 576  degrees of freedom
    AIC: 1917.2

    Number of Fisher Scoring iterations: 5

*Der Koeffizient home ist positiv (0.081380), was auf einen möglichen
Heimvorteil hindeutet. Dieser “Vorteil” ist aber nicht statistisch
signifikant (p-Wert = 0.208019). Der Team-Koeffizient von Bayern München
liegt bei 0.307297, was bedeutet, dass Bayern München als angreifendes
Team eine höhere erwartete Toranzahl angenommen wird als für die
Referenzkategorie Bayer Leverkusen. Umgekehrt bedeutet opponentBayern
München = -0.266114, dass andere Mannschaften gegen Bayern München im
Durchschnitt weniger Tore erwarten können als gegen den Referenzgegner
Bayer Leverkusen.*

## Teil 2: Erwartete Tore

<details class="code-fold">
<summary>Code zur Berechnung der erwarteten Tore anzeigen</summary>

``` r
make_fixtures_with_lambda <- function(fit_goals, matches) {
  fixtures_with_lambda <- matches[
    ,
    c("matchday", "date", "home_team", "away_team")
  ]

  team_levels <- fit_goals$xlevels$team
  opponent_levels <- fit_goals$xlevels$opponent

  newdata_home <- data.frame(
    home = 1L,
    team = factor(matches$home_team, levels = team_levels),
    opponent = factor(matches$away_team, levels = opponent_levels)
  )

  newdata_away <- data.frame(
    home = 0L,
    team = factor(matches$away_team, levels = team_levels),
    opponent = factor(matches$home_team, levels = opponent_levels)
  )

  fixtures_with_lambda$lambda_home <- predict(
    fit_goals,
    newdata = newdata_home,
    type = "response"
  )

  fixtures_with_lambda$lambda_away <- predict(
    fit_goals,
    newdata = newdata_away,
    type = "response"
  )

  return(fixtures_with_lambda)
}

fixtures_with_lambda <- make_fixtures_with_lambda(fit_goals, matches)

head(fixtures_with_lambda, 10)
```

</details>

       matchday       date                home_team           away_team lambda_home
    1         1 2024-08-23 Borussia Mönchengladbach    Bayer Leverkusen   1.3943900
    2         1 2024-08-24              FC Augsburg       Werder Bremen   1.1449821
    3         1 2024-08-24              SC Freiburg       VfB Stuttgart   1.5114371
    4         1 2024-08-24           TSG Hoffenheim       Holstein Kiel   2.1447418
    5         1 2024-08-24                 Mainz 05        Union Berlin   1.5641508
    6         1 2024-08-24               RB Leipzig          VfL Bochum   1.9877889
    7         1 2024-08-24        Borussia Dortmund Eintracht Frankfurt   1.9066866
    8         1 2024-08-25            VfL Wolfsburg      Bayern München   1.0844605
    9         1 2024-08-25             FC St. Pauli          Heidenheim   0.9985361
    10        2 2024-08-30             Union Berlin        FC St. Pauli   0.7999947
       lambda_away
    1    2.1591920
    2    1.4377070
    3    1.7914390
    4    1.8076572
    5    0.7963898
    6    0.8512370
    7    1.8626553
    8    2.7839571
    9    0.7908634
    10   0.7315116

*Bei der Begegnung Borussia Mönchengladbach vs. Bayer Leverkusen lautet
der erwartete Torwert für die Heimmannschaft Borussia Mönchengladbach
1.39 und für das Auswärtsteam Bayer Leverkusen 2.16 . Der Wert lambda
zeigt noch kein Spielergebnis, sondern nur den Mittelwert der
Poisson-Verteilung. Somit lässt sich sagen, dass das Modell Bayer
Leverkusen offensiv stärker sieht und einen Vorteil für die Mannschaft
erwartet. Wie das Ergebnis aussieht, lässt sich noch nicht genau sagen.
Simulationen könnten sein: 1:2, 0:1, 1:3 oder auch 2:1 . Jedoch lässt
sich sagen, dass ein Ergebnis mit mehr Toren für Leverkusen tendenziell
wahrscheinlicher ist. Deutlich spannender hingegen ist die Begegnung
Borussia Dortmund vs. Eintracht Frankfurt, da die Werte lambda viel
näher beieinanderliegen, nämlich 1.91 für Dortmund zu 1.86 für Eintracht
Frankfurt. Dementsprechend würden Spielsimulationen mit engen
Ergebnissen wie Unentschieden oder knappe Siege öfter vorkommen als bei
der Begegnung Borussia Mönchengladbach vs. Bayer Leverkusen oder bei der
wohl eindeutigsten Begegnung VfL Wolfsburg vs. Bayern München.*

## Teil 3: Saison-Simulation

<details class="code-fold">
<summary>Code zur Saison-Simulation anzeigen</summary>

``` r
build_league_table <- function(results_df) {
  teams <- sort(unique(c(results_df$home_team, results_df$away_team)))

  table_df <- data.frame(
    team = teams,
    played = 0L,
    wins = 0L,
    draws = 0L,
    losses = 0L,
    goals_for = 0L,
    goals_against = 0L,
    goal_diff = 0L,
    points = 0L,
    stringsAsFactors = FALSE
  )

  for (i in seq_len(nrow(results_df))) {
    home_team <- results_df$home_team[i]
    away_team <- results_df$away_team[i]
    home_goals <- results_df$sim_home_goals[i]
    away_goals <- results_df$sim_away_goals[i]

    home_idx <- match(home_team, table_df$team)
    away_idx <- match(away_team, table_df$team)

    table_df$played[home_idx] <- table_df$played[home_idx] + 1L
    table_df$played[away_idx] <- table_df$played[away_idx] + 1L

    table_df$goals_for[home_idx] <- table_df$goals_for[home_idx] + home_goals
    table_df$goals_against[home_idx] <- table_df$goals_against[home_idx] + away_goals
    table_df$goals_for[away_idx] <- table_df$goals_for[away_idx] + away_goals
    table_df$goals_against[away_idx] <- table_df$goals_against[away_idx] + home_goals

    if (home_goals > away_goals) {
      table_df$wins[home_idx] <- table_df$wins[home_idx] + 1L
      table_df$losses[away_idx] <- table_df$losses[away_idx] + 1L
      table_df$points[home_idx] <- table_df$points[home_idx] + 3L
    } else if (home_goals < away_goals) {
      table_df$wins[away_idx] <- table_df$wins[away_idx] + 1L
      table_df$losses[home_idx] <- table_df$losses[home_idx] + 1L
      table_df$points[away_idx] <- table_df$points[away_idx] + 3L
    } else {
      table_df$draws[home_idx] <- table_df$draws[home_idx] + 1L
      table_df$draws[away_idx] <- table_df$draws[away_idx] + 1L
      table_df$points[home_idx] <- table_df$points[home_idx] + 1L
      table_df$points[away_idx] <- table_df$points[away_idx] + 1L
    }
  }

  table_df$goal_diff <- table_df$goals_for - table_df$goals_against

  table_df <- table_df[
    order(
      -table_df$points,
      -table_df$goal_diff,
      -table_df$goals_for,
      table_df$team
    ),
  ]

  table_df$position <- seq_len(nrow(table_df))
  rownames(table_df) <- NULL

  table_df <- table_df[
    ,
    c("position", "team", "points", "goal_diff")
  ]

  return(table_df)
}

simulate_season <- function(fixtures_with_lambda) {
  results_df <- fixtures_with_lambda

  results_df$sim_home_goals <- rpois(
    n = nrow(results_df),
    lambda = results_df$lambda_home
  )

  results_df$sim_away_goals <- rpois(
    n = nrow(results_df),
    lambda = results_df$lambda_away
  )

  return(results_df)
}

set.seed(123)
n_sim <- 10000L

# Idee:
# - eine Matrix für die Punkte anlegen
# - eine zweite Matrix für die Tabellenpositionen anlegen
# - pro Simulation die Abschlusstabelle berechnen
# - Punkte und Positionen teamweise in die Matrizen eintragen
teams <- sort(unique(fixtures_with_lambda$home_team))
n_teams <- length(teams)

points_mat <- matrix(NA_real_, nrow = n_sim, ncol = n_teams)
position_mat <- matrix(NA_integer_, nrow = n_sim, ncol = n_teams)
colnames(points_mat) <- teams
colnames(position_mat) <- teams

for (sim in seq_len(n_sim)) {
  simulated_results <- simulate_season(fixtures_with_lambda)
  season_table <- build_league_table(simulated_results)

  points_mat[sim, season_table$team] <- season_table$points
  position_mat[sim, season_table$team] <- season_table$position
}

points_mat[1:6, 1:18]
```

</details>

         Bayer Leverkusen Bayern München Borussia Dortmund Borussia Mönchengladbach
    [1,]               71             78                48                       57
    [2,]               75             72                64                       54
    [3,]               64             83                60                       58
    [4,]               58             77                58                       49
    [5,]               66             83                44                       37
    [6,]               65             70                59                       42
         Eintracht Frankfurt FC Augsburg FC St. Pauli Heidenheim Holstein Kiel
    [1,]                  69          36           32         37            18
    [2,]                  61          42           35         28            37
    [3,]                  55          40           44         31            22
    [4,]                  55          32           32         42            36
    [5,]                  51          37           38         26            32
    [6,]                  56          37           42         28            25
         Mainz 05 RB Leipzig SC Freiburg TSG Hoffenheim Union Berlin VfB Stuttgart
    [1,]       63         50          48             23           33            55
    [2,]       50         52          39             40           38            46
    [3,]       48         48          35             47           38            63
    [4,]       50         49          41             38           41            61
    [5,]       67         51          44             33           46            60
    [6,]       65         57          44             35           33            58
         VfL Bochum VfL Wolfsburg Werder Bremen
    [1,]         24            52            44
    [2,]         22            57            42
    [3,]         31            42            43
    [4,]         24            52            47
    [5,]         36            53            40
    [6,]         36            41            41

## Teil 4: Auswertung und Visualisierung

<details class="code-fold">
<summary>Code zur Auswertung anzeigen</summary>

``` r
champion_probability <- colMeans(position_mat == 1)
mean_points <- colMeans(points_mat)

summary_table <- data.frame(
  team = names(champion_probability),
  champion_probability = as.numeric(champion_probability),
  mean_points = as.numeric(mean_points),
  row.names = NULL,
  check.names = FALSE
)

summary_table <- summary_table[order(-summary_table$champion_probability), ]

summary_table
```

</details>

                           team champion_probability mean_points
    2            Bayern München               0.9497     82.6175
    1          Bayer Leverkusen               0.0305     64.7218
    5       Eintracht Frankfurt               0.0097     60.7923
    3         Borussia Dortmund               0.0064     59.4661
    10                 Mainz 05               0.0021     55.1165
    15            VfB Stuttgart               0.0011     54.3399
    17            VfL Wolfsburg               0.0002     49.0165
    11               RB Leipzig               0.0001     50.7315
    12              SC Freiburg               0.0001     45.1225
    18            Werder Bremen               0.0001     46.2217
    4  Borussia Mönchengladbach               0.0000     46.7942
    6               FC Augsburg               0.0000     36.4006
    7              FC St. Pauli               0.0000     36.6159
    8                Heidenheim               0.0000     31.3290
    9             Holstein Kiel               0.0000     32.0303
    13           TSG Hoffenheim               0.0000     35.5084
    14             Union Berlin               0.0000     36.5948
    16               VfL Bochum               0.0000     27.1822

### Erläuterung (die wichtigsten Ergebnisse)

*(Die Auswertung der 10000 Simulationen zeigt deutlich, dass Bayern
München mit großem Abstand der klare Favorit auf die Meisterschaft war
und somit in der letzten Saison “verdient” gewonnen hat. Die geschätzte
Meisterschaftswahrscheinlichkeit lag bei 94.95% und Bayern hatte mit 82
Punkten die mit Abstand höchste durchschnittliche Punktzahl. Darauf
folgt Bayer Leverkusen als stärkster Verfolger, jedoch mit weitem
Abstand, einer geringen Chance Meister zu werden (3%) und einer
durchschnittlichen Punktzahl von 65 Punkten. Die links stehenden Zahlen
im Dataframe zeigen die ursprüngliche Reihenfolge der Teams in der
zunächst alphabetisch aufgebauten Tabelle, die nach dem Sortieren
beibehalten wurde.)*

``` r
ggplot(summary_table, aes(
  x = reorder(team, champion_probability),
  y = champion_probability
)) +
  geom_col(fill = "#1b6ca8") +
  coord_flip() +
  labs(
    x = "Team",
    y = "Meisterwahrscheinlichkeit",
    title = "Geschätzte Meisterwahrscheinlichkeit aus 10000 Simulationen"
  )
```

![](bundesliga_simulation_files/figure-commonmark/plot-champion-prob-1.png)

### Erläuterung (Visualisierung Balkendiagramm)

*Das Balkendiagramm visualisiert die geschätzten
Meisterwahrscheinlichkeiten aller 18 Teams aus den 10000 Simulationen
und macht den enormen Unterschied zwischen Bayern München und dem
restlichen Feld auf einen Blick sichtbar. Während der Bayern
München-Balken die Skala fast vollständig ausfüllt (95%), ist nur Bayer
Leverkusen als Verfolger noch erkennbar abgebildet. Bei den übrigen 16
Mannschaften liegt die Meisterwahrscheinlichkeit unter 1%, sodass deren
Balken in der Auflösung des Diagramms kaum bzw. gar nicht sichtbar sind.
Die visuelle Darstellung verdeutlicht damit deutlich besser als die
reine Zahlentabelle, wie eindeutig die Tabellenspitze in der Saison
2024/25 vom Modell vorhergesagt wird.*

``` r
team_order <- summary_table$team
points_df <- data.frame(points_mat, check.names = FALSE)
points_long <- stack(points_df)
names(points_long) <- c("points", "team")

ggplot(
  transform(points_long, team = factor(as.character(team), levels = rev(team_order))),
  aes(x = team, y = points)
) +
  geom_boxplot(fill = "#c16622", outlier.alpha = 0.25) +
  coord_flip() +
  labs(
    x = "Team",
    y = "Simulierte Punkte",
    title = "Boxplots der simulierten Punkteverteilungen je Team"
  )
```

![](bundesliga_simulation_files/figure-commonmark/plot-team-points-1.png)

### Erläuterung (Visualisierung Boxplot)

*Der Boxplot zeigt für jedes Team die Verteilung der über alle 10000
Simulationen erreichten Punkte. Die Box umfasst dabei den Bereich
zwischen dem 25%- und dem 75%-Quantil, der dicke Strich markiert den
Median und die Punkte außerhalb der dünnen Linie (oberhalb und
unterhalb) stellen Ausreißer dar. Sichtbar ist, dass Bayern München
nicht nur die höchste mittlere Punktzahl erreicht, sondern auch eine
vergleichsweise hoch liegende Verteilung hat, deren unteres Ende oft
noch über dem oberen Ende der Verfolger liegt. Das verdeutlicht
zusätzlich zur Meisterwahrscheinlichkeit die Dominanz des Teams in der
Saison 2024/25. Bayer Leverkusen folgt mit deutlichem Abstand als
zweitstärkstes Team, während sich das breite Mittelfeld in einem
ähnlichen Punktebereich überlappt, sodass die Tabellenplätze dort von
Saison zu Saison stark schwanken können. Am unteren Ende zeigen die
Boxen von Bochum, Holstein Kiel und Heidenheim deutlich niedrigere
Punktwerte und damit ein erhöhtes Abstiegsrisiko. Insgesamt macht der
Boxplot sichtbar, dass das Modell zwar klare Tendenzen liefert, aber die
einzelnen Saisonergebnisse aufgrund der Zufallskomponente der
Poisson-Verteilung durchaus streuen können.*

### Erläuterung (Grenzen des verwendeten Modells)

- *1.Unabhängigkeit von Heim-und Auswärtstoren: Das Modell simuliert die
  Tore beider Mannschaften unabhängig voneinander mit jeweils einer
  eigenen Poisson-Verteilung. In der Realität beeinflussen sich die
  beiden Teams jedoch gegenseitig, sodass das Team, welches früh in
  Führung geht z.B. daraufhin im Spielfluss defensiver agiert.*
- *2.Konstanter Heimvorteil: Der geschätzte Heimvorteil (Koeffizient
  “home”) gilt im Modell für alle Teams gleichermaßen. Tatsächlich
  unterscheidet sich dieser Heimvorteil von Mannschaft zu Mannschaft, je
  nachdem wie z.B. die Zuschauerkulisse und/oder der Reiseaufwand des
  Gegners ist.*
- *3.Keine Berücksichtigung von Form, Verletzungen oder individuellen
  Faktoren der Spieler: Das Modell nutzt für jedes Team eine konstante
  Stärke über die gesamte Saison. Reale Einflüsse, wie Verletzungen
  wichtiger Spieler, Trainerwechsel oder zusätzliche Belastung durch
  internationale Wettbewerbe (z.B. Champions League) werden nicht
  berücksichtigt.*
