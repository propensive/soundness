// P23: a task body taken by `consume` (the Ox `fork` shape, VirtusLab 2026-11-24). The body is
// typed `->{any.except[Control]}` (p22) and consumed, so the exclusive capabilities it closes
// over move into the task with no carrier type and no cast: a local `var`, and `Mutable`
// parameters (two of them). Shared
// `Durable` captures (the monitor, a sink) are unaffected and stay usable by the spawner. The
// body is written as parasite's are: a context function. Compare p23-local-val-literal.neg.
import language.experimental.captureChecking
import language.experimental.separationChecking
import scala.caps

trait Durable extends caps.SharedCapability, caps.Classifier
trait Monitor extends Durable:
  def cancelled: Boolean
trait Sink extends Durable:
  def log(s: String): Unit
class Buffer extends caps.Mutable:
  private var n: Int = 0
  update def write(): Unit = n += 1
class Worker
trait Task[+result]:
  def await()(using Monitor^): result

def spawn[result](consume body: Worker ?->{caps.any.except[caps.Control]} result)
  ( using monitor: Monitor^ )
:   Task[result]^{monitor} =
  // The worker retains the body; p22 shows a retained field cannot be `except`-typed, so the
  // one assertion stays, justified by the `consume` above.
  val run: Worker -> result = caps.unsafe.unsafeAssumePure((worker: Worker) => body(using worker))
  new Task[result]:
    def await()(using Monitor^): result = run(Worker())

def use(sink: Sink^, consume first: Buffer^, consume second: Buffer^)(using monitor: Monitor^): Int =
  var count = 0
  val one = spawn { first.write(); second.write(); 1 }       // two exclusive parameters
  val two = spawn { count += 1; sink.log("x"); 2 }            // a local var, and a shared sink
  val three = spawn { sink.log("y"); if monitor.cancelled then 0 else 3 } // shared: reusable
  sink.log("z")
  one.await() + two.await() + three.await()
