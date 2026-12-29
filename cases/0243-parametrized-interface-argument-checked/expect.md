# The type argument of an interface is checked and inferred

Target case for `rfcs/0000-parametrized-interfaces.md`. `type Boxy<T> <- interface { ... }` is parsed and the number of arguments is checked, but the argument itself is ignored: a type whose method returns `int` is accepted as `Boxy<char>`. When the argument is a generic, it is not inferred.

## What should happen

`read(Pt:{ x = 1 })` is an `int`. `wrong(Pt:{ x = 1 })` is refused, because `Pt` gives a `Boxy<int>`.

## Where

`check_interface_satisfaction` in `type_checking/interface_satisfaction.rs` and the `(typ, Type::Interface(..))` arm of `is_subtype_raw`. A generic on the required side accepts any type.
