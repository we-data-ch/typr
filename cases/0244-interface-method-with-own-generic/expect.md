# A method with its own generic is callable through its interface

Target case for `rfcs/0000-parametrized-interfaces.md`. An interface method can mention a generic that is not a parameter of the interface. The interface is accepted, but the method cannot be called on a value bounded by it.

## What should happen

`U` is chosen at each call, as for an ordinary generic function. The program prints `generic method ok`.

## Where

The method call on a rigid value, in `crates/typr-core/src/processes/type_checking/function_application.rs`.
