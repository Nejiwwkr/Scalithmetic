package net.nejiwwkr.arithmetic.structures

trait Exponential[T] {
  def exp(x: T): T
}

object Exponential {
  given Exponential[Double] = math.exp _
}