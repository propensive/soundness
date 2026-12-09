package scratch

enum Shape derives Discernible:
  case Circle(r: Int)
  case Square(s: Int)

object Unset
type Opt[T] = T | Unset.type
case class Email(n: Int)

def a(xs: (List[Int], Int)): Boolean = xs == (Nil, 1)
def b(xs: List[String], ys: List[String]): Boolean = xs == ys
def c(x: Opt[Int]): Boolean = x == Unset
def d(x: Opt[Int]): Boolean = x == 3
def e(x: String | Null, y: String | Null): Boolean = x == y
def f(x: Opt[Email]): Boolean = x == Unset
def g(x: List[Shape]): Boolean = x == List(Shape.Circle(1))
def h(x: Map[String, List[Int]], y: Set[Int]): Boolean = x == Map() && y == Set(1)
def i(x: (Opt[Int], Opt[String])): Boolean = x == (Unset, "a")
def j(x: List[String], y: List[Int]): Boolean = x == y
def k(x: Unset.type): Boolean = x == Unset
def l(x: Opt[List[Int]]): Boolean = x == List(1)
@main def run(): Unit =
  scala.Predef.println(a((List(), 1))); scala.Predef.println(b(List("a"), List("a"))); scala.Predef.println(c(Unset)); scala.Predef.println(d(3)); scala.Predef.println(!d(4))
  scala.Predef.println(e(null, null)); scala.Predef.println(!e("a", null)); scala.Predef.println(e("a", "a")); scala.Predef.println(g(List(Shape.Circle(1))))
  scala.Predef.println(h(Map(), Set(1))); scala.Predef.println(i((Unset, "a"))); scala.Predef.println(!i((1, "a"))); scala.Predef.println(l(List(1)))
