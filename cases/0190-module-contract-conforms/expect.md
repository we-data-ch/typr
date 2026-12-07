# a module contract: block types in spec::m, emitted in R/spec.R

`spec/coords.spec.ty` describes module `coords` (`module coords { type Coords; @origin; @shift; }`)
with a `Test {}`; `spec/circle.spec.ty` describes module `circle`, whose type names
`spec::coords::Coords`. `TypR/coords.ty` and `TypR/circle.ty` import the block types explicitly
(`use spec::coords::Coords;`) and define the promised members, public.

Expected (rfcs/0000-module-contracts.md): `typr build` passes; the contract module is emitted
in its own `R/spec.R`, an environment holding one environment per block
(`spec$coords <- coords`); a file that imports from it includes `spec.R` and binds
`Coords <- spec$coords$Coords`. `typr run` prints the circle.

Where: `conformance::contract_root` (the `spec` module, `ModulePosition::Contract`),
`eval_module` (a contract module exports its nested modules), `to_r_module` / `to_r_use_module`.
