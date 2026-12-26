# a named argument takes a whole expression

Seule une valeur simple était lue après `nom =` : `f(b = 2 + 3)` et `\f(b = 2 + 3)` étaient des erreurs de syntaxe, et `f(b = 9 -1)` passait deux arguments, `9` et `-1`. La valeur est maintenant une expression complète. Corrigé dans `key_value_impl` (`parsing/elements.rs`).
