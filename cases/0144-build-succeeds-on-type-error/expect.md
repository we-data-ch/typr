# typr build succeeds on a program with type errors

`typr build` affichait l'erreur de type mais générait le R et retournait 0, alors que `typr check`
retournait 1. Il doit échouer sans rien générer. Le code de sortie est vérifié par
`crates/typr-cli/tests/build_type_errors.rs`.
