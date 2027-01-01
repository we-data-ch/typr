`configs/std/base.ty` declares `@tolower: (x: char) -> char;`, yet `tolower("ABC")` has the type `any`, so the annotated binding is rejected. Because of this, a closure calling it learns nothing.
