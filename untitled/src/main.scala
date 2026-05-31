import scala.::

def f(x: Int): Int = {
  var y = x
  y = y + 1
  y
}

val x: List[Int] = for (x <- List(1,2,3))
  yield x*2
val y: List[Int] = List(1, 2, 3).foldRight(Nil)((x,acc) => x :: acc)
val t: Int = List(1,2,3).foldLeft(0)(_ - _)

@main
def main(): Unit = {
  println(t)
}

