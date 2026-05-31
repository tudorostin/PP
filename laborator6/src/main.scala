
implicit class ceva(s: String) extends AnyVal {
  def <<(n: Int): String = s.drop(n)

  def >>(n: Int): String = s.dropRight(n)

  def >>>(n: Int): String = {
    val aux = s.drop(s.length - n)
    val result = (s.takeRight(n) + aux).mkString("")
    result
  }

  def <<<(n: Int): String = {
    val aux = s.drop(n)
    val result = (s.take(s.length - n).reverse + aux).mkString("")
    result
  }

  def unary_~ = {
    s.map(c => if (c.isLower) c.toUpper else c.toLower)
  }

  //  def <=> (str: String): Int = {
  //    if(s.equals(str)) 0 else {
  //      val result = s.zip(str)
  //      result.map {
  //        case (s1, s2) => if(s1 > s2) 1 else -1
  //      }
  //    }
  //  }


  def /(n: Int): List[String] = {
    s.grouped(n).toList
  }
}

trait Player {}
case object One extends Player {
  override def toString: String = "X"
}
case object Two extends Player {
  override def toString: String = "0"
}
case object Empty extends Player {
  override def toString: String = "."
}

type Line = List[Player]
type BoardList = List[Line]

case class Board(b: BoardList) {
  override def toString: String = {
    b.map(x => x.mkString).mkString("\n")
  }
}

def makeBoard(s: String): Board = {
  def toPos(c: Char): Player =
    c match {
      case 'X' => One
      case '0' => Two
      case _ => Empty
    }
  val board: BoardList = s.split('\n').toList.map(x => x.toList.map(toPos))
  Board(board)
}


@main
def main(): Unit ={
  println("Hello world!" / 3)
  println(~ "xXx1337ScAlAcOdErxXx")

  val t1 =
    """X0X0X0
      |0X0X0X
      |X0X0X0
      |.XX0..
      |X00...
      |X0X0X0""".stripMargin

  val t2: String =
    """......
    |......
    |......
    |.XX...
    |.0000.
    |......""".stripMargin

val t3: String =
  """0X0X0.
    |000.X0
    |0.0X..
    |0..0..
    |0X..0X
    |...X..""".stripMargin

  println(makeBoard(t1).toString)


}
