// P24: failure mode chosen by the `Probate` in scope (parasite item: cascading failure). A
// self-contained model. With a raising probate `async` returns a `Task`, whose `await` demands
// a tactic for the body's error, as today. With a cascading probate it returns a `Fiber`,
// whose `await` is plain: the body's error is the scope's to raise. The scope's error type is
// solved from the caller's tactic, taken BEFORE the block (compare p24-block-inferred.neg and
// p24-stacked-tactics.neg), and a cascading `async` must fit it (p24-unhandled.neg).
import language.experimental.captureChecking
import scala.caps

class Hazard extends Exception
class HttpError extends Hazard
class DiskError extends Hazard
class AsyncError extends Hazard

trait Durable extends caps.SharedCapability, caps.Classifier
trait Monitor extends Durable

trait Tactic[-error <: Hazard] extends caps.Control:
  def abort(error: error): Nothing

def raise[error <: Hazard](error: error)(using tactic: Tactic[error]^): Nothing =
  tactic.abort(error)

// The scope's failure channel: shared, because every task of the scope reports to it.
trait Cascade[-error <: Hazard] extends Durable:
  def fail(error: error): Unit

sealed trait Raising
sealed trait Cascading

trait Probate:
  type Mode

// The handle `async` returns, decided by the probate's mode and the body's error.
trait Delivery[mode, error <: Hazard]:
  type Handle[+result]

object Delivery:
  given raising: [error <: Hazard]
  =>  ( Delivery[Raising, error] { type Handle[+result] = Task[result, error | AsyncError] } ) =
    new Delivery[Raising, error] { type Handle[+result] = Task[result, error | AsyncError] }

  given cascading: [error <: Hazard] => (cascade: Cascade[error])
  =>  ( Delivery[Cascading, error] { type Handle[+result] = Fiber[result] } ) =
    new Delivery[Cascading, error] { type Handle[+result] = Fiber[result] }

object probates:
  given cancelProbate: (Probate { type Mode = Raising }) = new Probate { type Mode = Raising }
  given cascadeProbate: (Probate { type Mode = Cascading }) =
    new Probate { type Mode = Cascading }

// A raising handle: `await` delivers the body's error to the awaiter.
trait Task[+result, error <: Hazard]:
  def await()(using Monitor^): (Tactic[error]^) ?=> result

// A cascading handle: a failure never reaches the awaiter, so `await` is plain.
trait Fiber[+result]:
  def await()(using Monitor^): result

def async[body, error <: Hazard]
  ( evaluate: (Tactic[error]^) ?->{caps.any.only[Durable]} body )
  ( using monitor: Monitor^, probate: Probate )
  ( using delivery: Delivery[probate.Mode, error] )
:   delivery.Handle[body]^{monitor, evaluate} = ???

def supervise[result, error <: Hazard](using tactic: Tactic[error]^)
  ( block: (Monitor, Cascade[error]) ?=> result )
:   result = ???

def fetch()(using Tactic[HttpError]^): Int = raise(HttpError())
def load()(using Tactic[DiskError]^): Int = raise(DiskError())

// Today's shape, unchanged: each await handles the body's error and AsyncError.
def raising()(using Tactic[HttpError | AsyncError]^): Int =
  import probates.cancelProbate
  supervise:
    val first = async(fetch())
    val second = async(fetch())
    first.await() + second.await()

// Cascading: the awaits are plain, and the scope raises what its tasks raise.
def cascading()(using Tactic[HttpError | DiskError | AsyncError]^): Int =
  import probates.cascadeProbate
  supervise:
    val first = async(fetch())
    val second = async(load())
    first.await() + second.await()

// Both kinds in one scope, by a local import.
def mixed()(using Tactic[HttpError | DiskError | AsyncError]^): Int =
  import probates.cascadeProbate
  supervise:
    val first = async(fetch())
    val second =
      import probates.cancelProbate
      async(load())
    first.await() + second.await()
