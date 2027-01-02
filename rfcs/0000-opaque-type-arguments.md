- **Status:** draft
- **RFC PR:** we-data-ch/typr#0000
- **Tracking issue:** —
- **Implemented in:** working tree, not released
- **Start date:** 2027-01-02

# The arguments of an opaque type count

## Summary

`Id<Patient>` and `Id<Treatment>` are two types, and an opaque scalar has its own
S3 class.

## Motivation

With `opaque Id<E> <- int;`, a function on `Id<Patient>` accepted `Id<Treatment>`,
and `set(counter, "wrong")` on a `State<int>` only failed at run time.

## Guide-level explanation

```typr
opaque Id<E> <- int;
type Patient <- .Patient;
type Treatment <- .Treatment;
let show_patient <- fn(pid: Id<Patient>): char { "patient" };
show_patient(1 as! Id<Treatment>);   # T042
```

`Patient` and `Treatment` must differ: two transparent aliases of one structure
are the same type (decision 0052).

## Reference-level explanation

- **Typing rules.** `T<A..>` is a subtype of `T<B..>`, `T` opaque, when each
  argument is a subtype of its counterpart. An argument list left out accepts any.
  When an opaque argument settles a generic of the signature, the other arguments
  must fit it.
- **Emitted R.** A method on an opaque type is registered under its name
  (`show.PatientId`, `increment.State`), and `as!` sets this class.

## Drawbacks

Arguments are covariant, which is unsound for a mutable `State<T>`:
`State<int>` is accepted where `State<int | char>` is expected, and may then be
given a `char`.

## Unresolved questions

- Should `State` be invariant?
