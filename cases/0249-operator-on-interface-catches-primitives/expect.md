# An operator defined on an interface leaves integer arithmetic alone

`+` is defined on `Priced`, and its body adds two integers. R stops with "no applicable method for 'price' applied to an object of class integer".

## What should happen

The program prints `interface operator ok`.

## Where

A method whose first parameter is an interface is also emitted as `.default`. For an operator, `Ops.Integer` (`std.R`) calls `NextMethod()`, which finds `` `+.default` `` before R's primitive, so `4 + 4` runs the user's method on integers.
