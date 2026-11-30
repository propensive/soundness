// P2 (neg): what the consumed token does enforce is the opposite of what is wanted. A second
// `relent` on the same token is a use after consumption, so the encoding forbids exactly the
// repetition which makes a cancellation point useful.
//EXPECT: Separation failure
import language.experimental.captureChecking
import language.experimental.separationChecking

class Token extends caps.Mutable:
  private var spent: Boolean = false
  update def spend(): Unit = spent = true

def relent(consume token: Token^): Unit = token.spend()

def body(consume token: Token^): Int =
  relent(token)
  relent(token)
  42

def task(): Int = body(Token())
