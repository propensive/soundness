# Proof by Construction, in brief

[This Scala code](@read) reads XML while the program runs. [That can fail](@unhandled), so the
compiler forces me to handle the error.

[But](@handled) if I write the same XML as [a literal](@literal), the compiler checks it for me,
as it compiles. Now it can't fail, [so there is nothing to handle](@alone).

[Same thing](@yaml) for other formats. Proven correct at compile-time. Or the [compiler](@json) tells you.

[This is Soundness](@logo). Full video in the link.
