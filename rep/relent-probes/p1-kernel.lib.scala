// The shared model of a task for the relent probes (issue #2458): a `Worker` capability which
// every cancellation point needs, and a `Relented` brand which only `relent` mints.
package kernel

import language.experimental.captureChecking
import language.experimental.separationChecking

trait Worker extends caps.SharedCapability:
  def cancelled: Boolean

// Transparent in this file only: elsewhere a `Relented[result]` cannot be made from a `result`.
opaque type Relented[+result] = result

// The cancellation point, in two forms: the plain one, and one which brands a value as having
// passed through it.
def relent()(using worker: Worker): Unit = if worker.cancelled then throw InterruptedException()

def relenting[result](value: result)(using worker: Worker): Relented[result] =
  relent()
  value

private def worker(): Worker = new Worker { def cancelled = false }

// A task whose body is unconstrained, as `async` is today.
def async[result](body: Worker ?=> result): result = body(using worker())

// A task whose body must end in a cancellation point.
def branded[result](body: Worker ?=> Relented[result]): result = body(using worker())

// A loop whose every step must end in a cancellation point. Counted, because a condition and a
// step which share a `var` are two closures over one mutable capability, which separation
// checking rejects.
def cooperate(count: Int)(step: Int => Worker ?=> Relented[Unit])(using Worker): Unit =
  var index = 0
  while index < count do
    step(index)
    index += 1
