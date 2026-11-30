// P23 (limitation): the natural spelling fails. A lambda LITERAL passed to a `consume` parameter
// may not capture a local `val` holding a freshly constructed `Mutable`: consuming the literal
// reaches through `buffer` to the fresh `any` its own definition hides, and that is reported as
// an illegal access. A `var` and a parameter pass (p23-consume-body.pos); binding the closure to
// a name first helps for a plain `() => T` parameter but not for an `except`-typed context
// function, so it is no workaround. Stock Scala 3.10.2-RC2 behaves identically, so this is upstream's, not
// the fork's; it is what keeps parasite on the explicit `resource.transfer { … }` carrier.
//EXPECT: hidden by the previous definition
import language.experimental.captureChecking
import language.experimental.separationChecking
import scala.caps

trait Durable extends caps.SharedCapability, caps.Classifier
trait Monitor extends Durable
class Buffer extends caps.Mutable:
  private var n: Int = 0
  update def write(): Unit = n += 1
trait Task[+result]

def spawn[result](consume body: () => result)(using monitor: Monitor^): Task[result]^{monitor} =
  new Task[result] {}

def use()(using monitor: Monitor^): Unit =
  val buffer = Buffer()
  val task = spawn(() => buffer.write())
