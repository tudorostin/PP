package org.jetbrains.scala

import com.sun.org.apache.xpath.internal.operations.Bool

import scala.annotation.tailrec

def fact(n: Int): Int = {
  @tailrec
  def aux_fact(n: Int, acc: Int): Int =
    if (n == 0) acc
    else aux_fact(n - 1, n * acc)

  aux_fact(n, 1)
}

def gcd(a: Int, b: Int): Int = {
  if (a == 0 || b == 0) 0
  if (a == b) a
  else if (a > b) {
    gcd(a-b, b)
  } else {
    gcd (a, b - a)
  }
}

def sumTail(n: Int): Int = {
  @tailrec
  def aux_sumTail(n: Int, acc: Int): Int =
    if (n == 0) acc
    else aux_sumTail(n - 1, n * n + acc)
  aux_sumTail(n, 0)
}

def sumNats(start: Int, stop: Int): Int = {
  @tailrec
  def aux_sumNats(start: Int, stop: Int, acc : Int): Int = if (start == stop) acc
    else aux_sumNats(start, stop - 1, acc + stop)

    aux_sumNats(start, stop, 0)
}

def directSum(start: Int, stop: Int): Int = {
  if(start == stop) 0
  else stop + directSum(start, stop - 1)
}

def prime(start: Int, stop: Int): Int = {
  @tailrec
  def isPrime(n: Int, i: Int): Boolean =  { if (n < 2) false
  else if (n % i == 0) false
  else if (i * i > n) true
  else isPrime(n, i + 1)
  }

  @tailrec
  def aux_prime(start: Int, stop: Int, acc: Int): Int = if(start == stop) acc
    else if (isPrime(start, 2)) aux_prime(start + 1, stop, acc + start)
    else aux_prime(start + 1, stop, acc)

    aux_prime(start,stop, 0)
}

object Main {
  def main(args: Array[String]): Unit = {
    println("Factorial is " + fact(5))
    println("Cmmdc este " + gcd(12, 6))
    println("tail sum is " + sumTail(3))
    println("sum is " + sumNats(4, 8))
    println("sum is " + directSum(4,8))
    println("sumPrime is " + prime(4,8))
  }
}
