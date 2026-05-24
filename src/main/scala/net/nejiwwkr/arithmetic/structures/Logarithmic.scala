package net.nejiwwkr.arithmetic.structures

trait Logarithmic[T] {
  def ln(x: T): T
}

object Logarithmic {
  given Logarithmic[Double] = math.log _
}