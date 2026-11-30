// P24: the scope's error is solved from ONE tactic, so a caller with stacked tactics (what
// `raises HttpError raises DiskError` gives) is ambiguous. See p24-failure-modes.pos.
//EXPECT: Ambiguous given instances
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

def stacked()(using Tactic[HttpError]^, Tactic[DiskError]^, Tactic[AsyncError]^): Int =
  import probates.cascadeProbate
  supervise:
    val first = async(fetch())
    first.await()
