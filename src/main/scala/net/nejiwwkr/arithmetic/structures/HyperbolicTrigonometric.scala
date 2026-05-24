package net.nejiwwkr.arithmetic.structures

trait HyperbolicTrigonometric[T] {
  def sinh(x: T): T
  def cosh(x: T): T
  def tanh(x: T): T
}

object HyperbolicTrigonometric {
  given HyperbolicTrigonometric[Double] = new HyperbolicTrigonometric[Double] {
    override def sinh(x: Double): Double = math.sinh(x)
    override def cosh(x: Double): Double = math.cosh(x)
    override def tanh(x: Double): Double = math.tanh(x)
  }
}
