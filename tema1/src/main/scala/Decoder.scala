import Types.{Bit, Digit, Even, NoParity, Odd, One, Parity, Pixel, Str, Zero}

import scala.annotation.tailrec
import scala.collection.immutable

object Decoder {
  // TODO 1.1
  def toBit(s: Char): Bit = {
    s match {
      case '0' => Zero
      case '1' => One
    }
  }
  def toBit(s: Int): Bit = {
    s match {
      case 0 => Zero
      case 1 => One
    }
  }

  // TODO 1.2
  def complement(c: Bit): Bit = {
    c match {
      case Zero => One
      case One => Zero
    }
  }


  // TODO 1.3
  val LStrings: List[String] = List("0001101", "0011001", "0010011", "0111101", "0100011",
    "0110001", "0101111", "0111011", "0110111", "0001011")
  val leftOddList: List[List[Bit]] = LStrings.map(_.map(toBit).toList) // codificări L
  val rightList: List[List[Bit]] = LStrings.map(_.map(toBit).toList)//convertesc fiecare cod in bit
                                            .map(_.map(complement))// fac complementul pentru fiecare bit
//                                                                    // codificări R
  val leftEvenList: List[List[Bit]] = rightList.map(_.reverse) // inversul codificarii R
//                                                            // codificări  G
//
  // TODO 1.4
  def group[A](l: List[A]): List[List[A]] = {
    @tailrec
    def aux_group(remain: List[A], current: List[A], result: List[List[A]]): List[List[A]] = {
      remain match {
        case Nil => if(current.isEmpty) result else result :+ current
        case x::xs =>
          if(current.isEmpty || x == current.head) {
          aux_group(xs, x :: current, result)
        } else {
            aux_group(xs, List(x), result :+ current)
          }
      }
    }
    aux_group(l, List(), List())
  }
  
  // TODO 1.5
  def runLength[A](l: List[A]): List[(Int, A)] = {
    group(l).map(pair => (pair.length, pair.head))
  }
  
  case class RatioInt(n: Int, d: Int) extends Ordered[RatioInt] {
    require(d != 0, "Denominator cannot be zero")
    private val gcd = BigInt(n).gcd(BigInt(d)).toInt
    val a = n / gcd // numărător
    val b = d / gcd // numitor

    override def toString: String = s"$a/$b"


    override def equals(obj: Any): Boolean = obj match {
      case that: RatioInt => this.a.abs == that.a.abs &&
        this.b.abs == that.b.abs &&
        this.a.sign * this.b.sign == that.a.sign * that.b.sign
      case _ => false
    }

    // TODO 2.1
    def -(other: RatioInt): RatioInt = {
      RatioInt(this.a * other.b - this.b * other.a, this.b * other.b)
    }
    def +(other: RatioInt): RatioInt = {
      RatioInt(this.a * other.b + other.a * this.b, this.b * other.b)
    }
    def *(other: RatioInt): RatioInt = {
      RatioInt(this.a * other.a, this.b * other.b)
    }
    def /(other: RatioInt): RatioInt = {
      RatioInt(this.a * other.b, this.b * other.a)
    }

    // TODO 2.2
    def compare(other: RatioInt): Int = {
      if (this.a * other.b < other.a * this.b) -1
      else if (this.a * other.b > other.a * this.b) 1
      else 0
    }
  }
  
  // TODO 3.1
  def scaleToOne[A](l: List[(Int, A)]): List[(RatioInt, A)] = {
    // suma tuturor aparitiilor fiecarui element ne da nr total de elemente
    l.map { case (count, element) =>
      (RatioInt(count, l.map(_._1).sum), element)
    }
  }

  // TODO 3.2
  def scaledRunLength(l: List[(Int, Bit)]): (Bit, List[RatioInt]) = {
    // primul bit este elementul (_.2) din head
    (l.head._2, l.map(_._1) // dimensiunile segmentelor
                        .map(frecv => RatioInt(frecv, l.map(_._1).sum))) //calculez frecventa relativa
  }
  
  // TODO 3.3

  def toParities(s: Str): List[Parity] = {
    s.map {
      case 'L' => Odd
      case 'G' => Even
      case _ => NoParity
    }
  }

  // TODO 3.4
  val PStrings: List[String] = List("LLLLLL", "LLGLGG", "LLGGLG", "LLGGGL", "LGLLGG",
    "LGGLLG", "LGGGLL", "LGLGLG", "LGLGGL", "LGGLGL")
  val leftParityList: List[List[Parity]] = PStrings.map(x => toParities(x.toList))

  // TODO 3.5
  type SRL = (Bit, List[RatioInt])
  val leftOddSRL:  List[SRL] = leftOddList.map(runLength).map(scaledRunLength)
  val leftEvenSRL:  List[SRL] = leftEvenList.map(runLength).map(scaledRunLength)
  val rightSRL:  List[SRL] = rightList.map(runLength).map(scaledRunLength)

  // TODO 4.1
  def distance(l1: SRL, l2: SRL): RatioInt = {
    if (l1._1 != l2._1) RatioInt(1000, 1) //daca primii biti sunt diferiti returnez ceva mare <=> infinity
    else l1._2.zip(l2._2) //parcurg lista zipata si calculez dif
                        .map {case (r1, r2) => RatioInt((r1.a * r2.b - r1.b * r2.a).abs, r2.b * r1.b)}
                        .foldRight(RatioInt(0, 2004))(_ + _)//adun dif la acc (RatioInt(0,orice) = 0 acc init)
  }

  // TODO 4.2
  def bestMatch(SRL_Codes: List[SRL], digitCode: SRL): (RatioInt, Digit) = {
    (SRL_Codes.map(s => distance(s, digitCode)).min,
      SRL_Codes.map(s => distance(s, digitCode)).indexOf(SRL_Codes.map(s => distance(s, digitCode)).min))
  }
  
  // TODO 4.3
  def bestLeft(digitCode: SRL): (Parity, Digit) = {
    if (bestMatch(leftOddSRL, digitCode)._1 < bestMatch(leftEvenSRL, digitCode)._1)
      (Odd, bestMatch(leftOddSRL, digitCode)._2)
    else (Even, bestMatch(leftEvenSRL, digitCode)._2)
  }


  // TODO 4.4
  def bestRight(digitCode: SRL): (Parity, Digit) = {
    (NoParity,bestMatch(rightSRL, digitCode)._2)
  }

  def chunkWith[A](f: List[A] => (List[A], List[A]))(l: List[A]): List[List[A]] = {
    l match {
      case Nil => Nil
      case _ =>
        val (h, t) = f(l)
        h :: chunkWith(f)(t)
    }
  }
  
  def chunksOf[A](n: Int)(l: List[A]): List[List[A]] =
    chunkWith((l: List[A]) => l.splitAt(n))(l)

  // TODO 4.5
  def findLast12Digits(rle:  List[(Int, Bit)]): List[(Parity, Digit)] = {
    if(rle.length == 59) {
      //elimin 3 biti de la start si iau 6 cifre * 4 = 24 biti => primele 6 cifre
      val leftMatch = rle.drop(3).take(24)
      //elimin bitii din stanga (24) + 3 de la final + 5 din mijloc = 32 biti eliminati => ultimele 6 cifre
      val rightMatch = rle.drop(32).take(24)
      // pentru fiecare grup de 4 biti aplic bestLeft sau bestRight pentru a-i gasi
      //cea mai buna potrivire pt o cifra
      val resultLeftMatch = chunksOf(4)(leftMatch).map(x => bestLeft(scaledRunLength(x)))
      val resultRightMatch = chunksOf(4)(rightMatch).map(x => bestRight(scaledRunLength(x)))
      resultLeftMatch ::: resultRightMatch // concatenez listele
    } else {
      Nil
    }
  }

  // TODO 4.6
  def firstDigit(l: List[(Parity, Digit)]): Option[Digit] = {
    Some(leftParityList.indexOf(l.take(6).map { //imi creez codificarea pt grupul stang (primele 6 codificari)
      case (Odd, _) => Odd //apoi returnez indexul pe care se afla codificarea respectiva care imi va da
      case (Even, _) => Even //cifra de paritate 
      case _ => NoParity
    }))
  }

  // TODO 4.7

  def aux_checkDigit (digit: Int, position: Int): Int = {
    if(position % 2 == 1) 1 * digit else 3 * digit
  }

  def checkDigit(l: List[Digit]): Digit = {
    ( 10 - ( l.zipWithIndex.map {
      case (digit, position) =>
        aux_checkDigit(digit, position + 1)
    }.sum % 10)) % 10
  }
  
  // TODO 4.8
  def verifyCode(code: List[(Parity, Digit)]): Option[String] = {
    if(code.length == 13 // verific daca sunt 13 cifre
      //verific daca urmatoarele codificari corespund cifrei de paritate conform tabelului
      && firstDigit(code).contains(leftParityList.indexOf(code.take(6).map(_._1)))
      // verific daca cifra de control coincide cu ultima cifra din codul de bare
      // dropRight(1) pentru a nu lua in calcul cifra de control
      && checkDigit(code.map(_._2).dropRight(1)) == code.last._2) {
      Some(code.map(_._2).mkString)
    } else None
  }

  // TODO 4.9


  def solve(rle: List[(Int, Bit)]): Option[String] = {
      //adaug prima cifra la ultimele 12 pentru a obtine codul de bare de 13
      // apoi fac verificarea daca este valid codul sau nu
      verifyCode((NoParity, firstDigit(findLast12Digits(rle)).get) :: findLast12Digits(rle))
  }



  def checkRow(row: List[Pixel]): List[List[(Int, Bit)]] = {
    val rle = runLength(row);

    def condition(sl: List[(Int, Pixel)]): Boolean = {
      if (sl.isEmpty) false
      else if (sl.size < 59) false
      else sl.head._2 == 1 &&
        sl.head._1 == sl.drop(2).head._1 &&
        sl.drop(56).head._1 == sl.drop(58).head._1
    }

    rle.sliding(59, 1)
      .filter(condition)
      .toList
      .map(_.map(pair => (pair._1, toBit(pair._2))))
  }
}


