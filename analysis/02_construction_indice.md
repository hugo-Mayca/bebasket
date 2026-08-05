construction_indice
================
Hugo Mayca
2026-08-04

``` r
# Paramètres du modèle (calibrables en v2)
theta <- 0.5   # part de création attribuée au passeur
phi   <- 0.5   # part de possession déniée par un contre
gamma <- 0.5   # concavité de l'ajustement d'adversité
```

## Bloc 1 — Efficiences par équipe et par match

On calcule, pour chaque équipe et chaque match, les possessions (FGA +
0,44·FTA + TO − OREB) et les points par possession (PPP). `rho_o` est le
PPP de l’équipe du joueur, `rho_d` celui de l’adversaire.

``` r
eff_equipe <- box_scores_propres |>
  group_by(match_id, cote, entityId) |>
  summarise(
    pts  = sum(points, na.rm = TRUE),
    fga  = sum(pointsTwoAttempted + pointsThreeAttempted, na.rm = TRUE),
    fta  = sum(freeThrowsAttempted, na.rm = TRUE),
    to   = sum(turnovers, na.rm = TRUE),
    oreb = sum(reboundsOffensive, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(poss = fga + 0.44 * fta + to - oreb,
         ppp  = pts / poss)

# rho_o (PPP du joueur), rho_d (PPP adverse) et identité de l'adversaire
eff_match <- eff_equipe |>
  group_by(match_id) |>
  mutate(rho_o      = ppp,
         rho_d      = rev(ppp),
         adversaire = rev(entityId)) |>
  ungroup() |>
  select(match_id, cote, entityId, rho_o, rho_d, adversaire)
```

## Bloc 2 — Force de chaque équipe et ajustement d’adversité

La force saison de chaque équipe (efficience offensive et défensive)
sert à pondérer les actions par la difficulté : contre une bonne
défense, les points valent plus ; contre une bonne attaque, les stats
défensives valent plus. La forme concave `(x / moyenne)^gamma` amortit
les écarts.

``` r
force_equipe <- eff_equipe |>
  group_by(match_id) |>
  mutate(pts_enc = rev(pts), poss_adv = rev(poss)) |>
  ungroup() |>
  group_by(entityId) |>
  summarise(
    off_eff = sum(pts)     / sum(poss),       # attaque de l'équipe
    def_eff = sum(pts_enc) / sum(poss_adv),   # défense (pts concédés / poss adverses)
    .groups = "drop"
  )

moy_off <- mean(force_equipe$off_eff)
moy_def <- mean(force_equipe$def_eff)

adversite <- force_equipe |>
  transmute(
    adversaire = entityId,
    a_off = (def_eff / moy_def)^gamma,   # points valorisés selon la défense adverse
    a_def = (off_eff / moy_off)^gamma    # stats déf valorisées selon l'attaque adverse
  )
```

## Bloc 3 — L’indice (dérivation à la Berri)

Chaque action est convertie en points espérés via son effet sur les
possessions, puis pondérée par l’adversité. `val_brute` est la
production totale du joueur sur le match (son impact).

``` r
indice <- box_scores_propres |>
  left_join(eff_match, by = c("match_id", "cote", "entityId")) |>
  left_join(adversite, by = "adversaire") |>
  mutate(
    fgm = pointsTwoMade + pointsThreeMade,
    fga = pointsTwoAttempted + pointsThreeAttempted,

    val_off = (
        points
      - rho_o * (fga - fgm)                                    # tirs manqués
      - 0.44 * rho_o * (freeThrowsAttempted - freeThrowsMade)  # LF manqués
      + rho_o * reboundsOffensive                              # rebonds offensifs
      - rho_o * turnovers                                      # balles perdues
      + theta * rho_o * assists                                # passes décisives
    ) * a_off,

    val_def = (
        rho_d * reboundsDefensive                              # rebonds défensifs
      + rho_d * steals                                         # interceptions
      + phi * rho_d * blocks                                   # contres
    ) * a_def,

    val_brute = val_off + val_def
  )
```

## Bloc 4 — Contrôle de validité

La somme des valeurs individuelles d’une équipe doit corréler avec sa
marge au score : c’est le test à la Berri qui vérifie que l’indice capte
bien ce qui fait gagner.

``` r
indice |>
  group_by(match_id, cote) |>
  summarise(somme_val = sum(val_brute, na.rm = TRUE),
            pts = sum(points, na.rm = TRUE), .groups = "drop") |>
  group_by(match_id) |>
  mutate(marge = pts - rev(pts)) |>
  ungroup() |>
  summarise(correlation = cor(somme_val, marge, use = "complete.obs"))
```

    ## # A tibble: 1 × 1
    ##   correlation
    ##         <dbl>
    ## 1       0.633

## Bloc 5 — Notes sur 100

Deux échelles distinctes. La **note de saison** est un percentile sur
les joueurs éligibles (robuste, lisible : « meilleur que X % de la ligue
»). La **note de match** est standardisée contre une référence figée sur
toute la saison, donc stable dans le temps (un 85 vaut toujours un 85).

``` r
# référence figée : moyenne et écart-type de toutes les perfs de match éligibles
ref <- indice |>
  filter(minutes_num > 10) |>
  summarise(mu    = mean(val_brute, na.rm = TRUE),
            sigma = sd(val_brute,   na.rm = TRUE))

indice <- indice |>
  mutate(note_match = pmin(100, pmax(0, 50 + 15 * (val_brute - ref$mu) / ref$sigma)))
```

``` r
# table de correspondance entityId -> nom d'équipe
correspondance_equipes <- map(box_scores_bruts, \(box) {
  if (is.null(box)) return(NULL)
  box$data$fixture$competitors |>
    select(entityId, equipe_nom = name)
}) |>
  list_rbind() |>
  distinct(entityId, .keep_all = TRUE)

classement_saison <- indice |>
  group_by(personName, entityId) |>
  summarise(
    n_matchs   = n(),
    indice_moy = mean(val_brute, na.rm = TRUE),
    min_moy    = mean(minutes_num, na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(n_matchs >= 10) |>                       # seuil d'éligibilité saison
  mutate(note_saison = 100 * percent_rank(indice_moy)) |>
  left_join(correspondance_equipes, by = "entityId") |>
  arrange(desc(note_saison))
```

## Classement de la saison

``` r
classement_saison |>
  select(personName, equipe_nom, note_saison, indice_moy, n_matchs, min_moy) |>
  slice_head(n = 20)
```

    ## # A tibble: 20 × 6
    ##    personName         equipe_nom         note_saison indice_moy n_matchs min_moy
    ##    <chr>              <chr>                    <dbl>      <dbl>    <int>   <dbl>
    ##  1 Mathis Dossou-Yovo Nanterre                 100         17.8       21    24.2
    ##  2 Nelly Joseph       Strasbourg                99.5       16.6       35    26.6
    ##  3 Elie Okobo         Monaco                    99.0       16.0       40    26.3
    ##  4 Gavin Ware         Limoges                   98.5       15.8       29    22.4
    ##  5 Stéphane Gombauld  Nancy                     98.0       15.6       28    25.7
    ##  6 Eddie Ekiyor       Saint-Quentin             97.5       15.5       30    27.5
    ##  7 Gregor Hrovat      Dijon                     97.0       15.4       30    30.2
    ##  8 Ivan Fevrier       Le Portel                 96.5       15.3       17    28.9
    ##  9 Valentin Chery     Gravelines-Dunker…        96.0       14.8       30    23.9
    ## 10 Landers Nolley II  Nancy                     95.5       14.4       29    30.4
    ## 11 Nadir Hifi         Paris                     94.9       14.4       42    21.8
    ## 12 Hugo Robineau      Boulazac                  94.4       14.1       20    23.1
    ## 13 Kevin Kokila       Bourg-en-Bresse           93.9       14.0       32    22.6
    ## 14 Angelo Warner      Boulazac                  93.4       13.8       32    26.2
    ## 15 Jordan Barnett     Dijon                     92.9       13.5       30    26.8
    ## 16 Grant Golden       Chalon/Saône              92.4       13.4       16    21.8
    ## 17 Mike James         Monaco                    91.9       13.3       20    23.7
    ## 18 Mike Davis Jr      Strasbourg                91.4       13.2       32    24.9
    ## 19 Lionel Gaudoux     Chalon/Saône              90.9       13.2       25    23.9
    ## 20 Zac Cuthbertson    Chalon/Saône              90.4       13.1       31    25.7
