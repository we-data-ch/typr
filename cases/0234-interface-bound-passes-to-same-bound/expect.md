# A value bounded by an interface satisfies that interface in another call

Inside a function, `a: Ea@A` is a rigid variable. Passing it to another function that asks for `Ea@A` is refused, although `a` satisfies `Ea` by definition. The same happens from `Eab <- Ea & Eb` to `Ea`. No generic algorithm can be built from another one.

## What should happen

Both calls type-check and the program prints `bounds compose`. A rigid satisfies its own bound, and every interface that bound includes.

## Where

`is_subtype_raw`, arm `(typ, Type::Interface(..))`, in `crates/typr-core/src/components/type/mod.rs`: it calls `to_interface`, which looks for free functions declared on the type and finds none for a rigid. The bound is available through `Context::get_interface_constraint`, already used in `type_checking/function.rs`.
