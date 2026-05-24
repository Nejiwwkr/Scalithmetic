package net.nejiwwkr.arithmetic

import cats.kernel.{Group, Monoid}

import scala.language.implicitConversions
import scala.reflect.ClassTag

object LinearConversions {
  implicit def vectorToMatrix[N <: Int : ValueOf,E : Fractional : ClassTag](v: Vector[N,E]): Matrix[N, 1, E] = new Matrix[N, 1, E](v.data.clone())
  
  extension [N <: Int : ValueOf,E : Fractional : ClassTag](obj: Matrix[N, 1, E]) {
    def colToVec: Vector[N,E] = {
      new Vector[N,E](obj.data.clone())
    }
  }
  extension [N <: Int : ValueOf,E : Fractional : ClassTag](obj: Matrix[1, N, E]) {
    def rowToVec: Vector[N,E] = {
      new Vector[N,E](obj.data.clone())
    }
  }
  extension [E : Fractional : ClassTag](n: E) {
    def *[N <: Int : ValueOf](other: Vector[N,E]): Vector[N, E] = other * n
    def *[M <: Int : ValueOf,N <: Int : ValueOf](other: Matrix[M,N,E]): Matrix[M, N, E] = other * n
  }


  implicit def liftMatrix[M <: Int : ValueOf, N <: Int : ValueOf, E1: Fractional : ClassTag, E2: Fractional : ClassTag](source: Matrix[M,N,E1])(using ev: E1 => E2): Matrix[M,N,E2] = {
    new Matrix[M,N,E2](source.data.map(ev)*)
  }

  /**
   * Real matrices of the same size (or same dimension) form an additive group under matrix addition.
   * @tparam M the row size
   * @tparam N the col size
   * @tparam E the element type
   * @return a group of specific type of matrix
   */
  implicit def additiveGroup[M <: Int : ValueOf, N <: Int : ValueOf,E: Fractional : ClassTag]: Group[Matrix[M,N,E]] = new Group[Matrix[M, N, E]] {
    override def empty: Matrix[M, N, E] = new Matrix[M,N,E](implicitly[Fractional[E]].zero)

    override def combine(x: Matrix[M, N, E], y: Matrix[M, N, E]): Matrix[M, N, E] = x + y

    override def inverse(a: Matrix[M, N, E]): Matrix[M, N, E] = -a
  }

  /**
   * Real square matrices of the same order (or same size) form a multiplicative monoid under matrix multiplication.
   * @tparam M the size of the square matrix
   * @tparam E the element type
   * @return a monoid of specific type of square matrix
   */
  implicit def multiplicativeMonoid[M <: Int : ValueOf,E: Fractional : ClassTag]: Monoid[Matrix[M,M,E]] = new Monoid[Matrix[M, M, E]] {
    override def empty: Matrix[M, M, E] = Matrix.identity[M,E]

    override def combine(x: Matrix[M, M, E], y: Matrix[M, M, E]): Matrix[M, M, E] = x * y
  }
}