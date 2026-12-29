# An operator defined on (record, int) runs its own method

`Money * int` type-checks, then stopped in R with "non-numeric argument to binary operator". R finds `*.Money` for the left operand and `Ops.Integer` for the right one, sees two different methods, warns, and uses neither. Two records that each overload the same operator met the same conflict.

## What should happen

The first operand chooses the method, as in the type checker. The program prints its five `ok` lines, with no warning about incompatible methods: infix call, comparison, two overloaded records, call lifted over an array, and call on an interface in a function body.

## Where

`chooseOpsMethod.default` in `crates/typr-cli/configs/src/std.R`. R asks it which method to use when the operands disagree; base R's own default picks neither. Naming the method at the call site would not cover a body typed by an interface, where the class is only known at run time.

R calls `chooseOpsMethod` from version 4.3 on. Older versions still have the conflict.
