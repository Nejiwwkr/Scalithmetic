package net.nejiwwkr.arithmetic

import scala.reflect.ClassTag

class Bivector[N <: Int : ValueOf, E : Fractional : ClassTag] {
  val size: Int = valueOf[N]
  private val dimension: Int = (size * (size - 1)) / 2
  val data: Array[E] = new Array[E](dimension)
  for (i <- data.indices) data(i) = implicitly[Fractional[E]].zero

  def this(components: Array[E]) = {
    this()
    require(components.length == dimension, s"Bivector requires $dimension components, got ${components.length}")
    Array.copy(components, 0, data, 0, dimension)
  }

  def this(components: Array[(Int, Int, E)]) = {
    this()
    val num = implicitly[Fractional[E]]
    for (i <- data.indices) data(i) = num.zero
    components.foreach { case (i, j, value) =>
      require(i < j && i >= 0 && j < size, s"Invalid bivector indices: ($i, $j)")
      data(bivectorIndex(i, j)) = value
    }
  }

  def apply(i: Int, j: Int): E = {
    require(i < j, "Bivector indices must satisfy i < j")
    data(bivectorIndex(i, j))
  }

  private def bivectorIndex(i: Int, j: Int): Int = {
    i * (2 * size - i - 3) / 2 + j - 1
  }

  override def toString: String = {
    val components = for {
      i <- 0 until size
      j <- i + 1 until size
    } yield s"e_$i∧e_$j: ${apply(i, j)}"
    s"Bivector(${components.mkString(", ")})"
  }
}