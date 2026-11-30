// A task constructor which inspects its body: every `while` loop in it must mention a `Worker`
// somewhere, since every cancellation point takes one. A syntactic check, and a conservative
// one — a loop which passes the worker to a helper is assumed to relent there.
package inspected

import scala.quoted.*

trait Worker:
  def cancelled: Boolean

def relent()(using worker: Worker): Unit = if worker.cancelled then throw InterruptedException()
def helper(n: Int)(using Worker): Int = { relent(); n + 1 }

inline def async[result](inline body: Worker ?=> result): result =
  ${ Inspection.check[result]('body) }

object Inspection:
  def check[result: Type](body: Expr[Worker ?=> result])(using Quotes): Expr[result] =
    import quotes.reflect.*

    object mentions extends TreeAccumulator[Boolean]:
      def foldTree(found: Boolean, tree: Tree)(owner: Symbol): Boolean = tree match
        case term: Ident if term.tpe.widen <:< TypeRepr.of[Worker] => true
        case _ => foldOverTree(found, tree)(owner)

    object loops extends TreeTraverser:
      override def traverseTree(tree: Tree)(owner: Symbol): Unit =
        tree match
          case loop@While(_, _) if !mentions.foldTree(false, loop)(owner) =>
            report.error("this loop has no cancellation point: it never uses its Worker", loop.pos)

          case _ =>
            ()

        super.traverseTree(tree)(owner)

    loops.traverseTree(body.asTerm)(Symbol.spliceOwner)
    '{ $body(using new Worker { def cancelled = false }) }
