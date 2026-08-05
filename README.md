Création d’un indicateur de qualité pour les joueurs de Betclic Elite,
saison 2025-2026
================

# Indicateur de note pour les joueurs de Betclic Elite

Le but de ce projet est de créer un indicateur similaire à celui de
InStat pour BeBasket. Pour cela, on va utiliser les données de
ProBallers et créer une première version d’un indicateur pour les
joueurs de Betclic Elite. Le but est que cet indicateur soit automatisé
et robuste.

Nous avons utilisé les données de la LNB, disponible via leur API. Nous
avons récupéré les Box-Scores de tous les matchs de la saison et avons
créé un indicateur pour donner une note aux joueurs.

## La note individuelle

Les joueurs obtiennent deux notes: une par journée et une pour la
saison. Cette dernière est la moyenne des notes individuelles
hebdomadaires. Pour calculer notre indicateur, nous nous sommes inspirés
du travail de Berri (1999) qui rapporte les actions aux PPP (Points par
possession) et avons procédé en plusieurs étapes.

### Calculs des possessions et des PPP

Nous avons dans un premier temps calculé le nombre de possessions par
match. Pour cela, nous avons utilisé la formule classique de la
littérature : Poss = fga + 0.44 \* fta + to - oreb. Les PPP sont
ensuites le rapport de points dans le match et le nombre de possessions
(PPP = PTS/Poss). Nous avons ensuite utilisé les PPP pour créer un
paramètre offensif et un défensif (qui est le PPP de l’équipe adverse).
Cela permet de savoir si le joueur affronte une bonne équipe,
offensivement comme défensivement.

### Construction de l’indicateur

Basé sur les travaux de Berri (1999), nous avons rapporté chaque
statistiques basiques (points, rebonds, interceptions, contres, passes,
pertes de balles) à ce qu’elles rapportent en termes de PPP. Par
exemple, un rebond offensif rapporte une possession supplémentaire, donc
un PPP de plus tandis qu’un rebond défensif prive l’équipe adverse d’une
occasion et rapport alors un PPP adverse de plus.

Nous avons ensuite rapporté cette note, qui pouvait prendre toutes
sortes de valeurs, en un indicateur allant de 0 à 100. La note de la
saison est rapporté par rapport aux percentiles, c’est à dire que le
joueur ayant une note de 90 a une note moyenne supérieure à 90% des
joueurs du championnat. Les notes par match pour l’année 2026-2027
seront ramené sur 100 par rapport aux notes de la saison 2025-2026.
