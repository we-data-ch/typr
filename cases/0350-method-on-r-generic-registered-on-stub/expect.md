# method-on-r-generic-registered-on-stub

## Ce qui DEVRAIT se passer

`base::seq(x)` et un `seq(x)` ordinaire doivent trouver `seq.hms`.

Une méthode sur une classe que R donne à ses propres valeurs (`numeric`) n'est pas enregistrée sur le générique de R : `base::scale(c(1, 2))` changerait pour toute la session.

Trouvé en portant `hms` en TypR (RENDU.md, E21).
