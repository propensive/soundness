// P2 (pos): a token which `relent` consumes puts no obligation on the body. Separation
// checking is affine: it can forbid a second use, but it cannot demand a first, so a body
// which ignores its token is accepted.
import language.experimental.captureChecking
import language.experimental.separationChecking

class Token extends caps.Mutable:
  private var spent: Boolean = false
  update def spend(): Unit = spent = true

def relent(consume token: Token^): Unit = token.spend()

def body(consume token: Token^): Int = 42
def task(): Int = body(Token())
