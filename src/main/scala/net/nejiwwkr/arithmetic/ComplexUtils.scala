package net.nejiwwkr.arithmetic

import net.nejiwwkr.arithmetic.structures.*

import scala.math.Fractional.Implicits.infixFractionalOps

def sin[T: Fractional](c: Complex[T])(using t: Trigonometric[T], h: HyperbolicTrigonometric[T]): Complex[T] = Complex(t.sin(c.real) * h.cosh(c.imaginary), t.cos(c.real) * h.sinh(c.imaginary))

def cos[T: Fractional](c: Complex[T])(using t: Trigonometric[T], h: HyperbolicTrigonometric[T]): Complex[T] = Complex(t.cos(c.real) * h.cosh(c.imaginary), -t.sin(c.real) * h.sinh(c.imaginary))

def tan[T: Fractional](c: Complex[T])(using t: Trigonometric[T], h: HyperbolicTrigonometric[T]): Complex[T] = sin(c) / cos(c)

def pow[T: Fractional](c1: Complex[T], c2: Complex[T])(
  using t: Trigonometric[T], h: HyperbolicTrigonometric[T], r: Radical[T], it: InverseTangent[T], e: Exponential[T], l: Logarithmic[T], p: Power[T]
): Complex[T] = {
  val a = c1.real
  val b = c1.imaginary
  val c = c2.real
  val d = c2.imaginary
  val sq = a * a + b * b
  val at = it.atan(b / a)
  val n = p.pow(sq, c / implicitly[Fractional[T]].fromInt(2)) * e.exp(-d * at)
  Complex(
    t.cos(d * l.ln(r.sqrt(sq)) + c * at) * n,
    t.sin(d * l.ln(r.sqrt(sq)) + c * at) * n
  )
}

def sqrt[T: Fractional : Trigonometric : HyperbolicTrigonometric : Radical : InverseTangent : Exponential : Logarithmic : Power](c: Complex[T]): Complex[T] = {
  import net.nejiwwkr.arithmetic.ComplexConversions.numberToComplex
  pow(c, implicitly[Fractional[T]].one / implicitly[Fractional[T]].fromInt(2))
}

def exp[T: Fractional](c: Complex[T])(using t: Trigonometric[T], e: Exponential[T]): Complex[T] = Complex(e.exp(c.real) * t.cos(c.imaginary), e.exp(c.real) * t.sin(c.imaginary))

def ln[T: Fractional : InverseTangent : Radical](c: Complex[T])(using l: Logarithmic[T]): Complex[T] = Complex(l.ln(c.magnitude), c.phase)