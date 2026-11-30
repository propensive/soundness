// P23 (negative twin): nor a local `var` the body writes — the data race of the blog's example.
//EXPECT: passed as a consume parameter to method spawn
import language.experimental.captureChecking
import language.experimental.separationChecking
import scala.caps

trait Durable extends caps.SharedCapability, caps.Classifier
trait Monitor extends Durable
class Worker
trait Task[+result]

def spawn[result](consume body: Worker ?->{caps.any.except[caps.Control]} result)
  ( using monitor: Monitor^ )
:   Task[result]^{monitor} = new Task[result] {}

def use()(using monitor: Monitor^): Int =
  var count = 10
  val task = spawn { count += 1 }
  count += 2
  count
