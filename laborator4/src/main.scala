import scala.::
import scala.annotation.tailrec
import scala.collection.immutable.Nil.filter

@tailrec
def atLeastk(k: Int, l: List[Int]): Boolean = {
  if (k == 0) true
  else {
    l match {
      case Nil => false
      case _ :: tail => atLeastk(k - 1, tail)
    }
  }
}

@tailrec
def atLeastkPred(pred: Int => Boolean)(k: Int, l: List[Int]): Boolean = {
  if (k == 0) true
  else if(l.isEmpty) false
  else {
    if (pred(l.head)) atLeastkPred(pred)(k - 1, l.tail)
    else atLeastkPred(pred)(k, l.tail)
  }
}

def takeP(p: Int => Boolean)(l: List[Int]): List[Int] = {
  if(l.isEmpty) Nil
  else if (p(l.head)) l.head::takeP(p)(l.tail)
  else takeP(p)(l.tail)
}

def part(p: Int => Boolean)(l: List[Int]): (List[Int], List[Int]) = {
  l match {
    case Nil => (Nil, Nil)
    case head :: tail =>
      val (yes, no) = part(p)(tail)
      if (p(head)) (head :: yes, no)
      else (yes, head :: no)
  }
}

type Str = List[Char]

def remUpper(list: List[Str]): List[Str] = {
  list.map(l => l.filter(x => !x.isUpper))
}

def longer(k: Int, list: List[Str]): List[Str] = {
  list.filter(_.length > k)
}

def howMany(k: Int)(list: List[Str]): Int = {
  list.foldRight(0)((email: Str, acc: Int) => if(email.length > k) acc + 1 else acc)
}

def split(sep: Char, l: Str): List[Str] = {
  def op(c: Char, acc: List[Str]): List[Str] =
    acc match {
      case Nil => if (c == sep) Nil else List(List(c))
      case line :: xs =>
        if (c == sep) Nil :: acc
        else (c :: line) :: xs
    }
  l.foldRight(Nil)(op)
}

def domains(list: List[Str]): List[Str] = {
  list.map(_.dropWhile(_ != '@').drop(1).takeWhile(_ != '.'))
}


type Gradebook = List[(Str,Int)] //the type Gradebook now refers to a list of pairs of String and Int

def increment(g: Gradebook, p: (Str, Int) => Boolean): Gradebook =
  g.map(x => if(p(x._1, x._2)) (x._1, x._2 + 1) else (x._1, x._2))

def average(g: Gradebook): Double = {
  g.foldRight(0)((grades: List[(Str, Int)], acc: Double) => acc + grades.)
}

@main
def main(): Unit = {
  println("at least: " + atLeastk(7, List(1, 2, 3, 4, 5, 6)))
  println("at least pred k " + atLeastkPred(_%2 == 0)(8, List(1, 2, 3, 4, 5, 6)))
  println("takeP: " + takeP(_%2 == 0)(List(1, 2, 3, 4)))
  println("part: " + part(_%2 == 0)(List(1,2,3,4,5,6)))
  val l: List[Str] = List("matei@gmail.com", "mihai@gmail.com", "tEst@mail.com", "email@email.com", "short@ax.ro").map(x => x.toList)
  println("remUpper: " + remUpper(l))
  println("longer: " + longer(3, l))
  println("howMany: " + howMany(2)(l))
  println("split: " + split('\n',"""1 2 3
                                   |4 5 6
                                   |7 8 9""".stripMargin.toList))
  println("domains: " + domains(l))

  val gradebook: List[(Str, Int)] = List((List('G'),3), (List('F'), 10), (List('M'),6), (List('P'),4))

  println("increment: " + increment(gradebook, (x, y) => y % 5 > 2))


}

