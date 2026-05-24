package net.nejiwwkr.arithmetic

import scala.math
import scala.math.Fractional.Implicits.infixFractionalOps
import scala.reflect.ClassTag
import scala.util.NotGiven
import net.nejiwwkr.arithmetic.structures._

class Vector[N <: Int : ValueOf, E : Fractional : ClassTag] {
  inline def size: Int = valueOf[N]
  val data: Array[E] = new Array[E](size)

  def this(generator: Int => E) = {
    this()
    for (i <- data.indices) data(i) = generator(i)
  }
  
  def this(startIndex: Int, elements: Array[E]) = {
    this()
    val copyLength = math.min(data.length, elements.length - startIndex)
    if (copyLength > 0) {
      System.arraycopy(elements, startIndex, data, 0, copyLength)
    }
    for (i <- copyLength until data.length) {
      data(i) = implicitly[Fractional[E]].zero
    }
  }
  
  def this(elements: E*) = this(0,Array[E](elements*))

  def apply(i: Int): E = data(i)
  
  def update(i: Int, value: E): Unit = {
    data(i) = value
  }

  def *(other: Vector[N, E]): E = {
    val num = implicitly[Fractional[E]]
    (0 until size).map { i =>
      num.times(this (i), other(i))
    }.foldLeft(num.zero)(num.plus)
  }

  def *(n: E)(using NotGiven[E <:< Vector[_,_]]): Vector[N, E] = {
    new Vector[N,E](data.map(_ * n))
  }

  def x(other: Vector[3, E])(using N =:= 3): Vector[3, E] = {
    val result = new Vector[3, E]
    result.data(0) = this (1) * other(2) - this (2) * other(1)
    result.data(1) = this (2) * other(0) - this (0) * other(2)
    result.data(2) = this (0) * other(1) - this (1) * other(0)
    result
  }
  
  def x(other: Vector[2, E])(using N =:= 2): E = this (0) * other(1) - this (1) * other(0)
  

  def ^(other: Vector[N, E]): Bivector[N, E] = {
    val num = implicitly[Fractional[E]]
    import num._

    val resultData = new Array[E]((size * (size - 1)) / 2)

    var index = 0
    for {
      i <- 0 until size
      j <- i + 1 until size
    } {
      resultData(index) = this (i) * other(j) - this (j) * other(i)
      index += 1
    }

    new Bivector[N, E](resultData)
  }

  def +(other: Vector[N, E]): Vector[N, E] = new Vector[N, E](i => this (i) + other(i))

  def -(other: Vector[N, E]): Vector[N, E] = new Vector[N, E](i => this (i) - other(i))

  def unary_- : Vector[N, E] = new Vector[N, E](i => -this (i))

  def magnitude(using Radical[E]): E = implicitly[Radical[E]].sqrt(data.map(x => x * x).foldLeft(implicitly[Fractional[E]].zero)(implicitly[Fractional[E]].plus))

  def normalize(using Radical[E]): Vector[N, E] = {
    val mag = magnitude
    if (mag == implicitly[Fractional[E]].zero) this
    else this * (implicitly[Fractional[E]].one / mag)
  }

  inline def ∧(other: Vector[N, E]): Bivector[N, E] = this ^ other
  
  inline def wedge(other: Vector[N, E]): Bivector[N, E] = this ^ other

  inline def ⋅(other: Vector[N, E]): E = this * other
  
  inline def dot(other: Vector[N, E]): E = this * other

  inline def ×(other: Vector[2, E])(using N =:= 2): E = this x other
  
  inline def cross(other: Vector[2, E])(using N =:= 2): E = this x other

  inline def ×(other: Vector[3, E])(using N =:= 3): Vector[3, E] = this x other

  inline def cross(other: Vector[3, E])(using N =:= 3): Vector[3, E] = this x other

  import net.nejiwwkr.arithmetic.LinearConversions.vectorToMatrix
  
  inline def ⊕(other: Vector[N,E]): Matrix[N, N, E] = vectorToMatrix(this) * other.transpose
  
  inline def outer(other: Vector[N,E]): Matrix[N, N, E] = vectorToMatrix(this) * other.transpose
}

object Vector {
  def apply[N <: Int : ValueOf]: PartialVector[N] = new PartialVector[N]

  class PartialVector[N <: Int : ValueOf] {

    def apply[E : Fractional : ClassTag](elements: E*): Vector[N,E] = new Vector[N,E](elements :_*)

    def apply[E : Fractional : ClassTag](startIndex: Int, elements: Array[E]): Vector[N,E] = new Vector[N,E](startIndex, elements)

    def apply[E : Fractional : ClassTag](generator: Int => E): Vector[N,E] = new Vector[N,E](generator)
  }
}
