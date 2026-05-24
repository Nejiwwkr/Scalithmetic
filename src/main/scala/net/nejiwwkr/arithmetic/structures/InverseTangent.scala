package net.nejiwwkr.arithmetic.structures

trait InverseTangent[T] {
  def atan(x: T): T
  def atan2(y: T,x: T): T
}

object InverseTangent {
  given InverseTangent[Double] = new InverseTangent[Double] {
    override def atan(x: Double): Double = math.atan(x)
    override def atan2(x: Double, y: Double): Double = math.atan2(x, y)
  }

}