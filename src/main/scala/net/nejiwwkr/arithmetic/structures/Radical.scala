package net.nejiwwkr.arithmetic.structures

trait Radical[T] {
  def sqrt(x: T): T
}

object Radical {
  given Radical[Double] = math.sqrt _
}
