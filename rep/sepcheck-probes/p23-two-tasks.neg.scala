// P23 (negative twin): nor may two task bodies share one exclusive resource.
//EXPECT: passed as a consume parameter to method spawn
import language.experimental.captureChecking
import language.experimental.separationChecking
import scala.caps

trait Durable extends caps.SharedCapability, caps.Classifier
trait Monitor extends Durable
class Buffer extends caps.Mutable:
  private var n: Int = 0
  update def write(): Unit = n += 1
class Worker
trait Task[+result]

def spawn[result](consume body: Worker ?->{caps.any.except[caps.Control]} result)
  ( using monitor: Monitor^ )
:   Task[result]^{monitor} = new Task[result] {}

def use(consume buffer: Buffer^)(using monitor: Monitor^): Unit =
  val first = spawn { buffer.write() }
  val second = spawn { buffer.write() }
