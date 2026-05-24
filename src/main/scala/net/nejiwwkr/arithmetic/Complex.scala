package net.nejiwwkr.arithmetic

import Complex.getFractionalOfComplex

import scala.language.implicitConversions
import scala.math.Fractional.Implicits.infixFractionalOps
import scala.math.Ordering.Implicits.infixOrderingOps
import scala.util.NotGiven
import net.nejiwwkr.arithmetic.structures._

class Complex[@specialized(Specializable.AllNumeric) T: Fractional](val real: T, val imaginary: T)(using NotGiven[T <:< Complex[_]]) {
  def normSquared: T = real * real + imaginary * imaginary

  implicit val fractional: Fractional[Complex[T]] = getFractionalOfComplex[T]

  inline def +(inline other: Complex[T]): Complex[T] = fractional.plus(this, other)
  inline def -(inline other: Complex[T]): Complex[T] = fractional.minus(this, other)
  inline def *(inline other: Complex[T]): Complex[T] = fractional.times(this, other)
  inline def /(inline other: Complex[T]): Complex[T] = fractional.div(this, other)
  inline def ^(inline other: Complex[T])(
    using Trigonometric[T], HyperbolicTrigonometric[T], Radical[T], InverseTangent[T], Exponential[T], Logarithmic[T], Power[T]
  ): Complex[T] = net.nejiwwkr.arithmetic.pow(this,other)
  inline def unary_- : Complex[T] = fractional.negate(this)

  override def toString: String = real.toString + (if (imaginary > implicitly[Fractional[T]].zero) "+" else "") + imaginary.toString + "i"

  def compareByMagnitude(x: Complex[T], y: Complex[T]): Int = implicitly[Fractional[T]].toInt(x.normSquared - y.normSquared)

  def magnitude(using r: Radical[T]): T = r.sqrt(real * real + imaginary * imaginary)

  def conjugate: Complex[T] = Complex(real, -imaginary)

  def phase(using it: InverseTangent[T]): T = it.atan2(imaginary, real)

  def toPolar(using Radical[T], InverseTangent[T]): (T, T) = (magnitude, phase)

  import net.nejiwwkr.arithmetic.ComplexConversions.numberToComplex
  def inverse: Complex[T] = conjugate / normSquared

  def isReal: Boolean = imaginary == implicitly[Fractional[T]].zero

  def isImaginary: Boolean = real == implicitly[Fractional[T]].zero
}

object Complex {
  implicit def getFractionalOfComplex[T: Fractional]: Fractional[Complex[T]] = new Fractional[Complex[T]] {
    private val frac = implicitly[Fractional[T]]

    inline override def plus(x: Complex[T], y: Complex[T]): Complex[T] = Complex[T](x.real + y.real, x.imaginary + y.imaginary)

    inline override def minus(x: Complex[T], y: Complex[T]): Complex[T] = Complex[T](x.real - y.real, x.imaginary - y.imaginary)

    inline override def times(x: Complex[T], y: Complex[T]): Complex[T] = Complex[T](x.real * y.real - x.imaginary * y.imaginary, x.real * y.imaginary + x.imaginary * y.real)

    inline override def negate(x: Complex[T]): Complex[T] = Complex[T](-x.real, -x.imaginary)

    inline override def div(x: Complex[T], y: Complex[T]): Complex[T] = {
      val den = y.real * y.real + y.imaginary * y.imaginary
      Complex((x.real * y.real + x.imaginary * y.imaginary) / den, (x.imaginary * y.real - x.real * y.imaginary) / den)
    }

    inline override def fromInt(x: Int): Complex[T] = Complex[T](frac fromInt x,frac.zero)

    inline override def toInt(x: Complex[T]): Int = frac toInt x.real

    inline override def toLong(x: Complex[T]): Long = frac toLong x.real

    inline override def toFloat(x: Complex[T]): Float = frac toFloat x.real

    inline override def toDouble(x: Complex[T]): Double = frac toDouble x.real

    inline override def compare(x: Complex[T], y: Complex[T]): Int = throw new UnsupportedOperationException("Complex can't be compared")

    override def parseString(str: String): Option[Complex[T]] = {
      val cleaned = str.replaceAll("\\s", "")

      if (cleaned.isEmpty) return None
      if (!cleaned.contains('i')) return frac.parseString(cleaned).map(real => Complex(real, frac.zero))

      if (cleaned == "i" || cleaned == "+i") return Some(Complex(frac.zero, frac.one))
      else if (cleaned == "-i") return Some(Complex(frac.zero, frac.negate(frac.one)))

      val standardPattern = """^([+-]?\d*\.?\d*)([+-]\d*\.?\d*)i$""".r
      val imagOnlyPattern = """^([+-]?\d*\.?\d*)i$""".r

      cleaned match {
        case standardPattern(realStr, imagStr) =>
          val realOpt =
            if (realStr.isEmpty || realStr == "+" || realStr == "-") Some(if (realStr == "-") frac.negate(frac.zero) else frac.zero)
            else frac.parseString(realStr)

          val imagOpt =
            if (imagStr == "+" || imagStr == "-") Some(if (imagStr == "-") frac.negate(frac.one) else frac.one)
            else frac.parseString(imagStr)

          for {
            real <- realOpt
            imag <- imagOpt
          } yield Complex(real, imag)

        case imagOnlyPattern(imagStr) =>
          val imagOpt =
            if (imagStr == "+" || imagStr.isEmpty) Some(frac.one)
            else if (imagStr == "-") Some(frac.negate(frac.one))
            else frac.parseString(imagStr)

          imagOpt.map(imag => Complex(frac.zero, imag))

        case _ => None
      }
    }
  }

  def apply[T: Fractional](real: T, imaginary: T): Complex[T] = new Complex(real, imaginary)
  
  def i[T: Fractional]: Complex[T] = Complex(implicitly[Fractional[T]].zero, implicitly[Fractional[T]].one)

  def one[T: Fractional]: Complex[T] = Complex(implicitly[Fractional[T]].one, implicitly[Fractional[T]].zero)

  def zero[T: Fractional]: Complex[T] = Complex(implicitly[Fractional[T]].zero, implicitly[Fractional[T]].zero)
}