package scratch

enum Shape derives Discernible:
  case Circle(r: Int)
  case Square(s: Int, name: String)
  case Dot

sealed trait Tree derives Discernible
case class Leaf(n: Int) extends Tree
case class Branch(left: Tree, right: Tree) extends Tree

def a(x: Shape, y: Shape): Boolean = x == y
def b(x: Tree, y: Tree): Boolean = x == y
@main def run(): Unit =
  scala.Predef.println(a(Shape.Circle(1), Shape.Circle(1)))
  scala.Predef.println(!a(Shape.Circle(1), Shape.Circle(2)))
  scala.Predef.println(!a(Shape.Circle(1), Shape.Dot))
  scala.Predef.println(a(Shape.Square(1, "a"), Shape.Square(1, "a")))
  scala.Predef.println(b(Branch(Leaf(1), Leaf(2)), Branch(Leaf(1), Leaf(2))))
  scala.Predef.println(!b(Branch(Leaf(1), Leaf(2)), Branch(Leaf(1), Leaf(3))))
