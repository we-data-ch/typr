# tag-shared-by-two-unions-misses-method

## Ce qui DEVRAIT se passer

`.Circle(1.0)` appartient à `Shape` et à `Blob`. Les appels doivent afficher `a shape` puis `a blob`.

Aujourd'hui `find_union_for_tag` choisit une seule union pour la classe du littéral (ici `Blob`), donc `area.Shape` est introuvable. Proche de 0280, mais ici les deux unions sont nommées.
