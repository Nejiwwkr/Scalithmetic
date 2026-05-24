package net.nejiwwkr.arithmetic.structures

trait VectorSpace[V[_],F] {
  def plus(v1: V[F], v2: V[F]): V[F]
  def times(scalar: F, vector: V[F]): V[F]
  def zero: V[F]
  def negate(vector: V[F]): V[F]
}
