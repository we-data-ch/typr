# a tied record parameter cannot be passed where its bound is expected

## Ce qui DEVRAIT se passer

Dans le corps, `p` est une variable rigide bornée par le record de la signature. Le passer à une
fonction qui attend cette borne doit être accepté, que l'appelée lie son retour (`f`) ou non
(`size`), et `g(a)$tag` / `h(a)$tag` restent des `char`.

Aujourd'hui : « No signature of function 'f' matches this call », avec `__RIGID_0` comme type
d'argument. Deux fonctions génériques sur un record ne se composent donc pas.

## Localisation

`Type::is_subtype_raw` (`components/type/mod.rs`) n'a pas de règle `Rigid(A) <: B'` quand la borne
de `A` est `<: B'`. `rfcs/0035-record-bound-generics.md` (section *Body*) prévoit cette règle et
l'étape 4 du plan la donne pour acquise.
