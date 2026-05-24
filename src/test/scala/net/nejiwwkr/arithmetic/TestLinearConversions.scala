package net.nejiwwkr.arithmetic

import cats.kernel.Group
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test

class TestLinearConversions {

  @Test
  def testVectorToMatrix(): Unit = {
    import LinearConversions.given
    val v = new Vector[3, Int](1, 2, 3)
    val mat: Matrix[3, 1, Int] = v
    assertEquals(3, mat.size._1)
    assertEquals(1, mat.size._2)
    assertEquals(1, mat(0, 0))
    assertEquals(2, mat(1, 0))
    assertEquals(3, mat(2, 0))
  }

  @Test
  def testColToVec(): Unit = {
    import LinearConversions.*
    val mat = new Matrix[3, 1, Int](10, 20, 30)
    val vec = mat.colToVec
    assertEquals(3, vec.size)
    assertEquals(10, vec(0))
    assertEquals(20, vec(1))
    assertEquals(30, vec(2))
  }

  @Test
  def testRowToVec(): Unit = {
    import LinearConversions.*
    val mat = new Matrix[1, 3, Int](100, 200, 300)
    val vec = mat.rowToVec
    assertEquals(3, vec.size)
    assertEquals(100, vec(0))
    assertEquals(200, vec(1))
    assertEquals(300, vec(2))
  }

  @Test
  def testScalarTimesVector(): Unit = {
    import LinearConversions.*
    val v = new Vector[3, Int](1, 2, 3)
    val result = 5 * v
    assertEquals(5, result(0))
    assertEquals(10, result(1))
    assertEquals(15, result(2))
  }

  @Test
  def testScalarTimesMatrix(): Unit = {
    import LinearConversions.*
    val mat = new Matrix[2, 2, Int](1, 2, 3, 4)
    val result = 3 * mat
    assertEquals(3, result(0, 0))
    assertEquals(6, result(0, 1))
    assertEquals(9, result(1, 0))
    assertEquals(12, result(1, 1))
  }

  @Test
  def testLiftMatrix(): Unit = {
    import LinearConversions.given
    val intMat = new Matrix[2, 2, Int](1, 2, 3, 4)
    given Conversion[Int, Double] = _.toDouble
    val doubleMat: Matrix[2, 2, Double] = intMat
    assertEquals(1.0, doubleMat(0, 0), 0.001)
    assertEquals(2.0, doubleMat(0, 1), 0.001)
    assertEquals(3.0, doubleMat(1, 0), 0.001)
    assertEquals(4.0, doubleMat(1, 1), 0.001)
  }

  @Test
  def testAdditiveGroupForMatrix(): Unit = {
    import LinearConversions.given
    val group = summon[Group[Matrix[2, 2, Int]]]
    val a = new Matrix[2, 2, Int](1, 2, 3, 4)
    val b = new Matrix[2, 2, Int](5, 6, 7, 8)

    val sum = group.combine(a, b)
    assertEquals(6, sum(0, 0))
    assertEquals(8, sum(0, 1))
    assertEquals(10, sum(1, 0))
    assertEquals(12, sum(1, 1))

    val zero = group.empty
    assertEquals(0, zero(0, 0))
    assertEquals(0, zero(0, 1))
    assertEquals(0, zero(1, 0))
    assertEquals(0, zero(1, 1))

    val inv = group.inverse(a)
    val shouldBeZero = group.combine(a, inv)
    assertEquals(0, shouldBeZero(0, 0))
    assertEquals(0, shouldBeZero(0, 1))
    assertEquals(0, shouldBeZero(1, 0))
    assertEquals(0, shouldBeZero(1, 1))
  }

  @Test
  def testMultiplicativeMonoidForSquareMatrix(): Unit = {
    import LinearConversions.multiplicativeMonoid
    val monoid = summon[cats.kernel.Monoid[Matrix[2, 2, Int]]]
    val a = new Matrix[2, 2, Int](1, 2, 3, 4)
    val b = new Matrix[2, 2, Int](0, 1, 1, 0)

    val prod = monoid.combine(a, b)
    assertEquals(2, prod(0, 0))
    assertEquals(1, prod(0, 1))
    assertEquals(4, prod(1, 0))
    assertEquals(3, prod(1, 1))

    val identity = monoid.empty
    val aTimesId = monoid.combine(a, identity)
    assertEquals(a(0, 0), aTimesId(0, 0))
    assertEquals(a(0, 1), aTimesId(0, 1))
    assertEquals(a(1, 0), aTimesId(1, 0))
    assertEquals(a(1, 1), aTimesId(1, 1))
  }
}