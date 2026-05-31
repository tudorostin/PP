trait Nat
case object Zero extends Nat
case class Succ(x: Nat) extends Nat

def add(x: Nat, y: Nat): Nat = {
  x match {
    case Zero => y
    case Succ(n) => add(n, Succ(y))
  }
}
def multiply(x: Nat, y: Nat): Nat = {
  x match {
    case Zero => Zero
    case Succ(n) => add(multiply(n , y), y)
  }
}
def toNat(x: Int): Nat = {
  x match {
    case 0 => Zero
    case n => Succ(toNat(n - 1))
  }
}

def realrealtrycatch(t: => Option[Int], c: => Int): Int = {
  t match {
    case Some(n) => n
    case None => c
  }
}

def toNatOpt(x: Int): Option[Nat] = {
  x match {
    case 0 => Some(Zero)
    case n => Some(Succ(toNat(n - 1)))
  }
}

def addOpt(x: Option[Nat], y: Option[Nat]): Option[Nat] = {
  x match {
    case Some(Zero) => Some(y.get)
    case Some(Succ(n)) => Some(add(n , Succ(y.get)))
  }
}

trait Expr
case class Atom(a: Int) extends Expr
case class Add(e1: Expr, e2: Expr) extends Expr
case class Mult(e1: Expr, e2: Expr) extends Expr

def evaluate(e: Expr): Int = {
  e match {
    case Atom(n) => n
    case Add(e1, e2) => evaluate(e1) + evaluate(e2)
    case Mult(e1, e2) => evaluate(e1) * evaluate(e2)
  }
}

def simplify(e: Expr): Expr = {
  e match {
    case Mult(e1, e2) => (simplify(e1), simplify(e2)) match {
      case (Atom(a), Atom(b)) => Atom(a * b)
      case (a,b) => Mult(a, b)
    }
    case Add(e1, e2) => (simplify(e1), simplify(e2)) match {
      case (Atom(a), Atom(b)) => Atom(a + b)
      case (a,b) => Add(a, b)
    }
  }
}

def optimize(e: Expr): Expr = {
  e match {
    case Atom(n) => Atom(n)
    case Add(e1, e2) => (optimize(e1), optimize(e2)) match {
      case (Atom(0), a) => a
      case (b, Atom(a)) => b
      case (Atom(a), Atom(b)) => Atom(a + b)
      case (a, b) => Add(a,b)
    }
    case Mult(e1, e2) => (optimize(e1), optimize(e2)) match {
      case (Atom(1), a) => a
      case (b, Atom(a)) => b
      case (Atom(a), Atom(b)) => Atom(a * b)
      case (a, b) => Mult(a, b)
    }
  }
}

@main
def main(): Unit = {
//  println("add: " + add(Succ(Succ(Zero)),Succ(Succ(Succ(Zero)))))
//  println("multiply: " + multiply(Succ(Succ(Zero)),Succ(Succ(Succ(Zero)))))
//  println("toNat: " + toNat(3))
//  println("toNatOpt: " + toNatOpt(3))
//  println("addOpt: " + addOpt(Some(Succ(Succ(Zero))),Some(Succ(Succ(Succ(Zero))))))
//  print("realrealtrycatchh: " + realrealtrycatch(None,4))
println("evaluate: " + evaluate(Atom(3)))
}

