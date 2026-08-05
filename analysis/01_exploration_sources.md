Test des sources et du webscrapping
================
2026-07-16

## Test de politesse : que nous autorisent le site proballers ?

``` r
session_pb <- bow(
  url = "https://www.proballers.com/fr/basketball/ligue/1/france-betclic-elite",
  user_agent = user_agent_omni,
  delay = 10
)
session_pb   # robots.txt : le chemin est marqué "scrapable"

# Essai réel : le serveur renvoie pourtant un 403 (protection anti-bot)
resp <- httr::GET(
  "https://www.proballers.com/fr/basketball/ligue/1/france-betclic-elite/joueurs",
  httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64)")
)
httr::status_code(resp)
```

Le site Proballers n’a pas marché. Marqué Scrappable, mais error 403
lors de l’essai du scrapping. On va regarder le site de la LNB
maintenant.

## Test de scrapping avec la LNB

``` r
session_lnb <- bow(
  url = "https://lnb.fr",
  user_agent = user_agent_omni,
  delay = 10
)

page_stats <- session_lnb |>
  nod(path = "/fr/stats-centre") |>
  scrape()

page_stats |> html_table()   # liste vide : les données ne sont pas dans le HTML (appli JS)
```

``` r
compet <- fromJSON("https://api-prod.lnb.fr/competition/getMainCompetition?year=2025")

external_id <- compet$data |>
  filter(competition_name == "Betclic ÉLITE") |>
  pull(external_id)
```

En ayant fouillé dans la page HTML de la LNB, j’obtiens les différents
get et l’adresse API dont j’ai besoin pour accéder à l’API. Avec cette
fonction, je récupère l’id pour la compétition “BetClic Elite”. A noter
qu’il y a également la PRO B et les espoirs des deux championnats.

Par contre, le competition_id n’est pas la variable nécessaire pour
accéder au championnat désiré. Dans le payload d’un POST de la page
HTML, on trouve competitionexternalid = 302. Il ne faut donc pas
utiliser competition_id mais external_id. Je l’ai changé directement
dans le code.

Maintenant on va essayer de faire une requête JSON pour avoir un POST

``` r
requete_donnees_joueurs_betclic <- request("https://api-prod.lnb.fr/altrstats/getPersonCriterion") |>
  req_body_json(list(
    competitionExternalId = external_id,
    year = 2025,
    criterion = "sReboundsTotal",
    format = "average"
  )) |>
  req_perform() |>
  resp_body_json(simplifyVector = TRUE)

donnees_joueurs_betclic <- requete_donnees_joueurs_betclic$data

saveRDS(donnees_joueurs_betclic, "data/donnees_joueurs_2025.rds")
```

La requête marche bien et j’obtiens les données pour les meilleurs
rebondeurs de la ligue. J’obtiens même toutes les stats sur ces joueurs
là.

Maintenant, je regarde si les différentes variables présentes et à la
qualité des données dans l’ensemble, puis on s’attaquera petit à petit à
des stats descriptives. J’enregistre déjà cette base de données. Il faut
aussi que je récupère les box score et le calendrier pour pouvoir faire
un indice de difficulté.

``` r
# Endpoints identifiés en inspectant le trafic réseau (F12) du site LNB :
# - calendrier (POST)           : https://api-prod.lnb.fr/match/getCalendar
# - détails d'un match (GET)    : https://api-prod.lnb.fr/match/getMatchDetails/<match_id>
# - box-score (GET, Sportradar) :
#     https://embed-api.eui.connect.sportradar.com/v1/embed/12/fixture_detail?fixtureId=<match_id>
#
# À noter : l'identifiant de match de la LNB EST le fixtureId Sportradar (même UUID).
```

L’API du calendrier marche en POST et limite le nombre de requête d’un
coup. On passe par une boucle pour récupérer tous les matchs de la
saison 2025-2025, puis on enregistre les données.

``` r
recuperer_calendrier <- function(debut, fin) {
  request("https://api-prod.lnb.fr/match/getCalendar") |>
    req_body_json(list(
      competition_external_id = 0,
      year = 2025,
      division_external_id = 1,
      start_date = as.character(debut),
      end_date   = as.character(fin)
    )) |>
    req_perform() |>
    resp_body_json(simplifyVector = TRUE)
}

# premiers et derniers jours de chaque mois de la saison
debuts <- seq(as.Date("2025-09-01"), as.Date("2026-06-01"), by = "month")
fins   <- seq(as.Date("2025-10-01"), as.Date("2026-07-01"), by = "month") - 1

# une requête par mois, avec une pause d'une seconde entre chaque (politesse)
calendrier_complet <- map2(debuts, fins, \(d, f) {
  Sys.sleep(1)
  recuperer_calendrier(d, f)$data
})

# empiler les mois, puis déplier la colonne-liste : une ligne par match
matchs <- bind_rows(calendrier_complet) |>
  unnest(data)

saveRDS(matchs, "data/calendrier_2025.rds")
```

Il faudra que je charge les données la prochaine fois que je l’utilise.
Maintenant on passe à l’obtention des box scores.

``` r
recuperer_boxscore <- function(fixture_id) {
  url <- paste0(
    "https://embed-api.eui.connect.sportradar.com/v1/embed/12/fixture_detail?fixtureId=",
    fixture_id
  )
  fromJSON(url)
}

# test sur les 3 premiers matchs avant de lancer toute la saison
box_scores <- matchs$match_id |>
  head(3) |>
  map(\(id) { Sys.sleep(1); recuperer_boxscore(id) })
```

Les box scores sont obtenus. Il reste un peu de nettoyage à faire ainsi
qu’à sauvegarder les données. On test sur 3 matchs l’ensemble des
données ainsi que le nettoyage avant de passer à l’intégralité de la
saison (279 matchs).

``` r
# =========================================================================
# PRÉALABLE — ajouter entityId dans extraire_equipe, puis reconstruire la base
# =========================================================================
extraire_equipe <- function(equipe, cote) {
  rows <- equipe$persons$rows[[1]]
  bind_cols(
    rows |> select(personId, personName, entityId, position, starter, participated),
    rows$statistics
  ) |>
    mutate(
      across(-c(personId, personName, entityId, position, starter, participated, minutes), as.numeric),
      minutes_num = as.numeric(duration(minutes), "minutes"),
      cote = cote
    )
}
# puis relancer le chunk base-propre (pur calcul, aucun re-téléchargement)

# empile les deux équipes d'un match et y ajoute l'identifiant de match
extraire_match <- function(box, match_id) {
  base <- box$data$statistics$data$base
  bind_rows(
    extraire_equipe(base$home, "home"),
    extraire_equipe(base$away, "away")
  ) |>
    mutate(match_id = match_id, .before = 1)
}
```

``` r
# test du nettoyage sur un match
test <- extraire_match(box_scores[[1]], matchs$match_id[1])
glimpse(test)
```

Le nettoyage et le test se sont bien passés, on passe aux 279 matchs.

``` r
# ~5 min avec la pause d'une seconde. À lancer une seule fois.
box_scores_bruts <- matchs$match_id |>
  map(\(id) {
    Sys.sleep(1)
    possibly(recuperer_boxscore, otherwise = NULL)(id)
  }, .progress = TRUE)

saveRDS(box_scores_bruts, "data/boxscores_bruts_2025.rds")
```

``` r
# indices des matchs effectivement récupérés (le reste vaut NULL)
scrape_reussi <- !map_lgl(box_scores_bruts, is.null)

box_scores_propres <- map2(
  box_scores_bruts[scrape_reussi],
  matchs$match_id[scrape_reussi],
  possibly(extraire_match, otherwise = NULL)
) |>
  list_rbind() |>
  filter(minutes_num > 0)   # on retire les joueurs n'ayant pas joué

saveRDS(box_scores_propres, "data/boxscores_propres_2025.rds")

glimpse(box_scores_propres)
```

    ## Rows: 5,645
    ## Columns: 31
    ## $ match_id              <chr> "b9da0426-6d55-11f0-9f79-8bb582d8f542", "b9da042…
    ## $ personId              <chr> "2ead5f90-84fd-11f0-8b57-c70f93d6654e", "306f89d…
    ## $ personName            <chr> "Tony Snell", "Cyrille Eliezer-Vanerot", "Angelo…
    ## $ entityId              <chr> "c3b5d870-55b5-11f0-9d0f-171bcde6f181", "c3b5d87…
    ## $ position              <chr> "GF", "F", "PG", "SF", "PF", "PG", "PF", "C", "S…
    ## $ starter               <lgl> TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, FAL…
    ## $ participated          <lgl> TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, …
    ## $ assists               <dbl> 0, 1, 0, 1, 0, 2, 3, 0, 2, 9, 1, 2, 0, 0, 1, 8, …
    ## $ blocks                <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, …
    ## $ blocksReceived        <dbl> 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, …
    ## $ efficiency            <dbl> 9, 3, 17, 5, 3, 3, 3, 3, 4, 14, 12, 12, 9, -1, 9…
    ## $ foulsTotal            <dbl> 4, 2, 1, 3, 5, 2, 3, 3, 2, 3, 1, 0, 2, 0, 2, 2, …
    ## $ freeThrowsAttempted   <dbl> 0, 0, 2, 4, 2, 2, 0, 4, 0, 4, 0, 8, 0, 0, 2, 3, …
    ## $ freeThrowsMade        <dbl> 0, 0, 1, 2, 1, 2, 0, 2, 0, 3, 0, 5, 0, 0, 2, 2, …
    ## $ freeThrowsPercentage  <dbl> NA, NA, 50.00, 50.00, 50.00, 100.00, NA, 50.00, …
    ## $ minutes               <chr> "PT16M47S", "PT18M47S", "PT25M23S", "PT26M8S", "…
    ## $ plusMinus             <dbl> -11, -10, -14, -18, -7, -1, -11, -16, -26, -11, …
    ## $ points                <dbl> 9, 5, 21, 11, 8, 2, 0, 6, 0, 8, 7, 13, 8, 0, 6, …
    ## $ pointsThreeAttempted  <dbl> 3, 3, 6, 5, 3, 0, 2, 1, 2, 3, 1, 3, 0, 1, 0, 5, …
    ## $ pointsThreeMade       <dbl> 3, 1, 4, 3, 1, 0, 0, 0, 0, 1, 1, 2, 0, 0, 0, 0, …
    ## $ pointsThreePercentage <dbl> 100.00, 33.33, 66.67, 60.00, 33.33, NA, 0.00, 0.…
    ## $ pointsTwoAttempted    <dbl> 1, 2, 5, 4, 4, 0, 2, 5, 0, 2, 2, 1, 5, 0, 2, 4, …
    ## $ pointsTwoMade         <dbl> 0, 1, 4, 0, 2, 0, 0, 2, 0, 1, 2, 1, 4, 0, 2, 2, …
    ## $ pointsTwoPercentage   <dbl> 0.00, 50.00, 80.00, 0.00, 50.00, NA, 0.00, 40.00…
    ## $ rebounds              <dbl> 2, 2, 3, 3, 3, 1, 6, 5, 3, 1, 2, 1, 3, 0, 1, 2, …
    ## $ reboundsDefensive     <dbl> 1, 2, 3, 3, 2, 1, 4, 3, 1, 1, 2, 1, 2, 0, 1, 2, …
    ## $ reboundsOffensive     <dbl> 1, 0, 0, 0, 1, 0, 2, 2, 2, 0, 0, 0, 1, 0, 0, 0, …
    ## $ steals                <dbl> 0, 0, 1, 0, 0, 0, 0, 1, 1, 1, 1, 1, 0, 0, 1, 1, …
    ## $ turnovers             <dbl> 1, 2, 4, 2, 3, 2, 2, 3, 0, 1, 0, 1, 1, 0, 0, 1, …
    ## $ minutes_num           <dbl> 16.783333, 18.783333, 25.383333, 26.133333, 15.1…
    ## $ cote                  <chr> "home", "home", "home", "home", "home", "home", …

``` r
# nombre de matchs récupérés et de lignes joueur × match
n_distinct(box_scores_propres$match_id)
```

    ## [1] 278

``` r
nrow(box_scores_propres)
```

    ## [1] 5645

``` r
# effectif retenu par match (les deux équipes réunies)
box_scores_propres |>
  count(match_id) |>
  summarise(min = min(n), mediane = median(n), max = max(n))
```

    ##   min mediane max
    ## 1  16      20  24

``` r
# chaque match comporte bien deux équipes (home / away)
box_scores_propres |>
  distinct(match_id, cote) |>
  count(match_id) |>
  count(nb_equipes = n)
```

    ##   nb_equipes   n
    ## 1          2 278

``` r
# matchs éventuellement perdus lors de la récupération
sum(!scrape_reussi)
```

    ## [1] 0
