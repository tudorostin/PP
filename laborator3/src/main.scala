

trait IList
case object Void extends IList
case class Cons(x: Int, xs: IList) extends IList

def isEmpty(l: IList) : Boolean = {
  l match {
    case Void => true
    case Cons(x, xs) => false
  }
}

def size(l: IList) : Int = {
  l match {
    case Void => 0
    case Cons(x, xs) => 1 + size(xs)
  }
}

def contains(e: Int, l: IList) : Boolean = {
  l match {
    case Void => false
    case Cons(x, xs) => if (x == e) true else contains(e, xs)
  }
}

def max(l: IList) : Int = {
  l match {
    case Cons(x, Void) => x
    case Cons(x, xs) => Math.max(x, max(xs))
  }
}

def take(n: Int)(l: IList): IList = {
  l match {
    case Void => Void
    case Cons(x, xs) if n > 0 => Cons(x, take(n - 1)(xs))
    case _ => Void
  }
}

def drop(n: Int)(l: IList) : IList = {
  l match {
    case Void => Void
    case Cons(x, xs) if n > 0 => drop(n-1)(xs)
    case _ => l
  }
}

def append(l1: IList, l2: IList) : IList = {
  l1 match {
    case Void => l2
    case Cons(x,xs) => Cons(x, append(xs, l2))
  }
}

def last(l: IList) : Int = {
  l match {
    case Void => 0
    case Cons(x, Void) => x
    case Cons(x, xs) => last(xs)
  }
}

def reverse(l: IList): IList = {
  l match {
    case Void => Void
    case Cons(x, xs) => append(reverse(xs), Cons(x, Void))
  }
}


def isSorted(l: IList) : Boolean = {
  l match {
    case Void => true
    case Cons(x, Void) => true
    case Cons(x, Cons(y, ys)) => if (x > y) false else isSorted(Cons(y, ys))
  }
}

  def merge(l1: IList, l2: IList): IList = {
    (l1, l2) match {
      case (l, Void) => l
      case (Void, l) => l
      case (Cons(x, xs), Cons(y, ys)) =>
        if (x > y) Cons(x, merge(xs, l2))
        else Cons(y, merge(l1, ys))
    }
  }

def mergesort(l: IList) : IList = {
  l match {
    case Void => l
    case (Cons(_, Void)) => l
    case _ =>
      val mid = size(l) / 2
      merge(mergesort(take(mid)(l)), mergesort(drop(mid)(l)))
  }
}

//trait BinaryTree {
//  override def toString: String = super.toString: String
//}
//
//case object TVoid extends BinaryTree {
//  override def toString: String = "-"
//}
//
//case class Node(left: BinaryTree, info: Int, right: BinaryTree) extends BinaryTree {
//  override def toString: String = {
//    def prettyPrint(tree: BinaryTree, depth: Int): String = {
//      tree match {
//        case TVoid =>"\t" * (depth + 1) +  tree.toString() + "\n"
//        case Node(l, value, r) =>
//          "\t" * (depth + 1) + value.toString() + "\n" +
//            prettyPrint(l, depth+1) + prettyPrint(r, depth+1)
//      }
//    }
//
//    prettyPrint(this, 0)
//  }
//}




@main
def main(): Unit = {
  val l = Cons(1, Cons(4, Cons(3, Void)))
  val l2 = Cons(5, Cons(7, Cons(8, Void)))
  println("isEmpty: " + isEmpty(l))
  println("size: " + size(l))
  println("contains: " + contains(5, l))
  println("max: " + max(l))
  println("take: " + take(2)(l))
  println("drop: " + drop(2)(l))
  println("last: " + last(l))
  println("reverse: " + reverse(l2))
  println("isSorted: " + isSorted(l))
  println("merge: " + merge(l, l2))
  println("mergesort: " + mergesort(l2))
}

