# std-stubs-not-exported

## Ce qui DEVRAIT se passer

Seuls les génériques des fonctions publiques du projet sont exportés. Ceux de la bibliothèque standard restent internes. Quand le projet exporte une méthode pour l'un d'eux (`filter`), son `.default` est enregistré aussi.

Trouvé en portant `hms` en TypR (RENDU.md, E21).
