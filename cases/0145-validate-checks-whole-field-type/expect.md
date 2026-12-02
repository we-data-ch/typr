# validate_<Type> checks the whole declared type of each field

`validate_<Type>` ne contrôlait que la classe de base d'un champ : les raffinements, les unions de
littéraux et les tableaux n'étaient vérifiés que par leur présence, un enregistrement imbriqué
exigeait la classe R (refusant les données venues de JSON), et un alias importé d'un autre module
perdait son contrôle. Voir les décisions 0038 et 0039.

Code : `transpiling/validators.rs`. L'exécution R est couverte par
`crates/typr-cli/tests/validators.rs`.
