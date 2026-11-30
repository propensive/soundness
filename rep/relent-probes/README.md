# `rep/relent-probes/` — can the compiler make a task cooperate?

Cancellation in parasite is cooperative: `cancel` marks a task, interrupts its strand and waits,
but the body stops only at a *cancellation point* (`relent()`, `snooze`, an `await`). Issue #2458
asks whether the type system, or capture or separation checking, can ensure that a task's body
calls `relent`, given that it must be called *repeatedly* to be of any use. These probes answer
that against a model of a task small enough to need no Soundness on the classpath.

```bash
rep/relent-probes/check.sh        # the pinned toolchain; the harness is sepcheck-probes'
```

`pN-*.pos.scala` must compile and `pN-*.neg.scala` must fail with every `//EXPECT:` matched, as
in `rep/sepcheck-probes/`. `p1-kernel.lib.scala` is the model the capture-checked probes share;
`p5-macro.lib.scala` is the macro of P5.

## Findings (2026-11-29, 3.11.0-54094c068ffa2602-pro-1.2.1, all green)

| # | Probe | Establishes |
|---|---|---|
| P1 | `p1-brand.pos`, `p1-brand-missing.neg` | **"At least once" is enforceable by the result type.** A body typed `Worker ?=> Relented[result]`, where only the cancellation point mints a `Relented`, is rejected unless it ends in one. |
| P1 | `p1-brand-vacuous.pos` | **And it is worth nothing.** A loop which never relents, followed by one branded cancellation point, satisfies the brand. The single check comes after the work, where a cancelled task's result is discarded anyway. |
| P2 | `p2-consume-unused.pos`, `p2-consume-twice.neg` | **A consumed token points the wrong way.** Separation checking is affine: a body which ignores its token is accepted, so nothing is obliged, while a *second* `relent` on the token is a use after consumption. The encoding permits zero calls and forbids two. |
| P3 | `p3-capture-upper-bound.pos` | **A capture set is an upper bound.** `() ->{worker} result` accepts a body which never touches the worker, so no capture annotation can demand that a cancellation point is reachable. |
| P3 | `p3-pure-body.neg` | **The bound does certify the opposite.** Every cancellation point needs the `Worker`, so a body typed pure provably has none: "cannot be cancelled" is checkable, where "can be" is not. |
| P4 | `p4-step-brand.pos`, `p4-step-brand-missing.neg` | **The brand on a loop's step gives regularity.** A loop combinator whose step must return `Relented[Unit]` has a cancellation point in every iteration. It covers that loop only: a raw `while` beside it, or a long step, is unseen. (A `cooperate(condition)(step)` form whose two closures share a `var` is a separation failure, so the probe's loop is counted.) |
| P5 | `p5-loop-relents.pos`, `p5-loop-spins.neg` | **A syntactic check finds the certain cases.** An inline `async` which inspects its body reports every `while` loop that mentions no `Worker`. It is conservative — a loop which passes the worker to a helper is assumed to relent — and it sees neither recursion nor loops in methods the body calls. |

## Reading

No type carries the property that is wanted. "Is called at least once" is a typestate, and P1
shows both that it can be had and that it does not bound how long a cancelled task runs on.
"Is called regularly" is a liveness property, which neither the type system nor either checker
expresses; P2 and P3 show the two checkers failing in the ways their designs predict (affine,
not linear; upper bounds, not lower).

What can be checked is narrower and still useful:

- **A loop with no `Monitor` in it cannot be cancelled while it runs** (P3, P5). That is a
  property of the syntax, with no false positives worth the name, and it is where an uncooperative
  task actually comes from. It fits an advisory lint rule over task bodies better than a macro
  in `async`, which would make the most-used entry point `inline`.
- **A loop which relents by construction** (P4) removes the obligation instead of checking it:
  a combinator for use inside a task, whose every iteration is a cancellation point.

Neither replaces the run-time fact that a `cancel` waits on a task which does not cooperate. A
`Worker` already counts its `relents` and carries the `Codepoint` it was spawned at, so a
`cancel` which has waited too long could say which task it is waiting for.

## Outcome

P1's brand was adopted, as `parasite.Relenting[result]`, but not as an obligation on every
task: most tasks are never cancelled through their handle. It decides the handle's type
instead. `async` gives a `Task[result] & Cancellable` when its body is an
`Relenting[result]` and a plain `Task` otherwise, and `cancel` is a member of
`Cancellable` alone, so only a task which is to be cancelled must say where it would stop. The
choice is made by a typeclass on the body's type (`Spawnable`), with a fallback instance for
every other type; a match type cannot make it, since an opaque type is not provably disjoint
from anything.

Three things the model here did not show:

- An opaque type declared in the same file as the method which takes it is transparent to an
  `export` forwarder of that method, so `Relenting` has a file of its own.
- The body's type is now inferred from the body alone, so an expected `Task[Unit]` no longer
  discards the value of a body which yields something else.
- Under capture checking, an inferred type argument which is an intersection takes a capture
  set on each half, which `unsafeAssumePure` does not remove: a `Task[Unit] & Cancellable`
  laundered through `supervise` needs both type arguments written out.
