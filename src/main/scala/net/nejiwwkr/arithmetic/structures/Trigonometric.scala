package net.nejiwwkr.arithmetic.structures

trait Trigonometric[T] {
  def sin(x: T): T
  def cos(x: T): T
  def tan(x: T): T
}

object Trigonometric {
  given Trigonometric[Double] = new Trigonometric[Double] {
    override def sin(x: Double): Double = math.sin(x)
    override def cos(x: Double): Double = math.cos(x)
    override def tan(x: Double): Double = math.tan(x)
  }
}
