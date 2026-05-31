
def apply(n:Int, f:Int =>Int) = {
  f(n)
}


def doubler(): Int => Int = {
  def double(x: Int): Int = 2 * x
  double
}

def trycatch(t: Int => Int, c: Int => Int)(x: Int): Int = {
  if (t(x) == 0) c(x)
  else t(x)
}

def square(x: Int): Int = x * x
def triple(x: Int): Int = 3

def realtrycatch(t : => Int, c: => Int): Int = {
    if (t == 0) c
    else t
}

def foldWith (acc: Int)(op: (Int,Int) => Int)(start: Int, stop: Int): Int = {
  def tail_fold(crt: Int, acc: Int): Int  = { if (crt == stop) acc
  else tail_fold(crt + 1, op(acc, crt))
  }
  tail_fold(start, acc)
}

def foldWith2(acc: Int)(op: (Int,Int) => Int)(start: Int, stop: Int): Int = {
  def tail_fold2(crt: Int, acc: Int): Int  = { if (crt == stop + 1) acc
  else op(crt,tail_fold2(crt + 1, acc))
  }
  tail_fold2(start, acc)
}

def add(x: Int, y: Int): Int = x + y

def foldConditional(acc: Int)(op: (Int,Int) => Int, p: Int => Boolean)(start: Int, stop: Int): Int = {
  def aux_foldCondition (crt: Int, acc: Int): Int = {
    if (crt == stop + 1) acc
    else if(p(crt)) op(crt, aux_foldCondition(crt + 1, op(crt, acc)))
    else aux_foldCondition(crt + 1, stop)
  }
  aux_foldCondition(start, acc)
}

def foldMap(acc: Int)(op: (Int,Int) => Int, f: Int => Int)(start: Int, stop: Int): Int = {
  foldWith(acc)((x, y) => op(f(x), y))(start, stop)
}

def multiply(x: Int) = (y: Int) => x * y

def compare(x: Int)(y: Int)(z: Int): Int = {
  if (x > y && x > z) x
    else if (y > x && y > z) y
    else z
}

def shiftOY(line: Double => Double, delta_y: Double): Double => Double = {
  def shifted(x: Double): Double = {
    line(x) + delta_y
  }
  shifted
}

def shiftOX(line: Double => Double, delta_x: Double): Double => Double = {
  def shifted(y: Double): Double = {
    line(y + delta_x)
  }
  shifted
}

def intersect(line1: Double => Double, line2: Double => Double)(start: Int, stop: Int): Boolean = {
  def aux_intersect(crt:Int): Boolean = {
    if(crt == stop + 1) false
    else if(line1(crt) == line2(crt)) true
    else aux_intersect(crt + 1)
  }
  aux_intersect(start)
}

@main
def main(): Unit = {
  println("sum is " + apply(5, doubler()))
  println("functions programming " + trycatch(square, triple)(0))
  println("real try catch " + realtrycatch(square(8), triple(0)))
  println("sum from interval is " + foldWith(0)(add)(1, 10))
  println("sum from interval is " + foldWith2(1)(add)(2, 4))
  println("predicate function " + foldConditional(0)(add, (x) => x%2 == 0)(1, 10))
  println("foldMap: " + foldMap(0)(add, (x) => x + 1)(1, 3))
  println("multiply: " + multiply(5)(3))
  println("compare " + compare(4)(8)(3))
  println("shiftOY " + shiftOY((x) => 2 * x + 3, 2.0)(3))
  println("shiftOX " + shiftOX((x) => 2 * x + 3, 2.0)(3))
  println("intersect " + intersect((x) => x, (x) => x/2 + 1)(0, 4))
}

