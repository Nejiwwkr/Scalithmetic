package net.nejiwwkr.arithmetic.structures

private val integral = implicitly[Integral[Int]]
given Fractional[Int] = new Fractional[Int] {
  override def div(x: Int, y: Int): Int = x/y

  override def plus(x: Int, y: Int): Int = x+y

  override def minus(x: Int, y: Int): Int = x-y

  override def times(x: Int, y: Int): Int = x*y

  override def negate(x: Int): Int = -x

  override def fromInt(x: Int): Int = integral.fromInt(x)

  override def parseString(str: String): Option[Int] = integral.parseString(str)

  override def toInt(x: Int): Int = integral.toInt(x)

  override def toLong(x: Int): Long = integral.toLong(x)

  override def toFloat(x: Int): Float = integral.toFloat(x)

  override def toDouble(x: Int): Double = integral.toDouble(x)

  override def compare(x: Int, y: Int): Int = integral.compare(x,y)
}