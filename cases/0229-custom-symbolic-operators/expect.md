# Custom symbolic operators (RFC-0000-custom-operators)

`>>`, `>=>` and `<+>` are defined with backticked names and used bare. The program checks composition, chaining, Kleisli composition over `Option`, the single loosest precedence, the prefix form, `%<+>%` naming the same operator, and that `x>-1`, `x*-1` and `x<=-1` keep their meaning.
