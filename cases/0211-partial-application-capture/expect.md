`\sub(a = b)` leaves `b` open, so the closure `function(b) sub(b, b)` read its own
argument instead of the outer `b` and returned 0 for `f(1)` with `b <- 10`.
The checker now rejects it (T076) and asks for the value to be bound to another name.

Fix: `type_checking/partial_application.rs`.
