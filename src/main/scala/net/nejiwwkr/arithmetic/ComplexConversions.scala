package net.nejiwwkr.arithmetic

import scala.language.implicitConversions
import scala.util.NotGiven

object ComplexConversions {
  implicit def numberToComplex[T: Fractional](value: T): Complex[T] = Complex[T](value, implicitly[Fractional[T]].zero)

  import Complex.getFractionalOfComplex
  implicit def stringToComplex[T: Fractional](str: String): Complex[T] = getFractionalOfComplex[T].parseString(str).getOrElse(Complex(implicitly[Fractional[T]].zero,implicitly[Fractional[T]].zero))

  extension [T: Fractional](n: T) def i(using NotGiven[T <:< Complex[_]]) : Complex[T] = Complex(implicitly[Fractional[T]].zero, n)

  implicit def liftComplex[T: Fractional, U: Fractional](c: Complex[T])(using ev: T => U): Complex[U] = new Complex[U](ev(c.real), ev(c.imaginary))
}
