# `use` imports every overload of a function

`Bank` defines `amount` on two records. After `use Bank::{amount}`, only the `Money` overload is known: `amount(Vat:{ ... })` is refused with "No signature of function 'amount' matches this call".

## What should happen

The program is accepted and prints `overloads ok`.
