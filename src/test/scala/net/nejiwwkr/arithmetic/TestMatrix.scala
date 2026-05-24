package net.nejiwwkr.arithmetic

import net.nejiwwkr.arithmetic.{NonDiagonalizableException, SingularException}
import org.junit.jupiter.api.Assertions.{assertEquals, assertFalse, assertTrue, fail}
import org.junit.jupiter.api.Test

import scala.util.Try

given Fractional[Int] = new Fractional[Int] {
  override def div(x: Int, y: Int): Int = x / y

  override def plus(x: Int, y: Int): Int = x + y

  override def minus(x: Int, y: Int): Int = x - y

  override def times(x: Int, y: Int): Int = x * y

  override def negate(x: Int): Int = -x

  override def fromInt(x: Int): Int = x

  override def parseString(str: String): Option[Int] = Try(str.toInt).toOption

  override def toInt(x: Int): Int = x

  override def toLong(x: Int): Long = x.toLong

  override def toFloat(x: Int): Float = x.toFloat

  override def toDouble(x: Int): Double = x.toDouble

  override def compare(x: Int, y: Int): Int = x - y
}

class TestMatrix {
  @Test
  def testDefaultConstructor(): Unit = {
    val mat = new Matrix[3, 2, Double]
    assertEquals((3, 2), mat.size)
    for (i <- 0 until 6) {
      assertEquals(0.0, mat.get(i), 0.0)
    }
  }

  @Test
  def testGeneratorConstructor(): Unit = {
    val mat = new Matrix[3, 3, Int](i => i)
    assertEquals(0, mat(0, 0))
    assertEquals(1, mat(0, 1))
    assertEquals(8, mat(2, 2))
  }

  @Test
  def testFillConstructor(): Unit = {
    val mat = new Matrix[2, 3, Double](5.0)
    for (i <- 0 until 2; j <- 0 until 3) {
      assertEquals(5.0, mat(i, j), 0.0)
    }
  }

  @Test
  def testVarargsConstructor(): Unit = {
    val mat = new Matrix[2, 3, Int](1, 2, 3, 4, 5, 6)
    assertEquals(1, mat(0, 0))
    assertEquals(3, mat(0, 2))
    assertEquals(4, mat(1, 0))
    assertEquals(6, mat(1, 2))
  }

  @Test
  def testCompanionApply(): Unit = {
    val mat = Matrix[2, 2, Int](1, 2, 3, 4)
    assertEquals(1, mat(0, 0))
    assertEquals(2, mat(0, 1))
    assertEquals(3, mat(1, 0))
    assertEquals(4, mat(1, 1))
  }

  @Test
  def testElementAccess(): Unit = {
    val mat = new Matrix[2, 3, Int](1, 2, 3, 4, 5, 6)
    assertEquals(1, mat(0, 0))
    assertEquals(6, mat(1, 2))
    assertEquals(4, mat(1, 0))
  }

  @Test
  def testRowAccessor(): Unit = {
    val mat = new Matrix[3, 3, Int](1, 2, 3, 4, 5, 6, 7, 8, 9)
    val row = mat(1)
    assertEquals(4, row(0))
    assertEquals(5, row(1))
    assertEquals(6, row(2))
  }

  @Test
  def testElementUpdate(): Unit = {
    val mat = new Matrix[2, 2, Int](1, 2, 3, 4)
    val updated = mat.set(1, 99)
    assertEquals(1, updated(0, 0))
    assertEquals(99, updated(0, 1))
    assertEquals(3, updated(1, 0))
    assertEquals(4, updated(1, 1))
    // 原矩阵不变
    assertEquals(2, mat(0, 1))
  }

  @Test
  def testRowAccessorUpdate(): Unit = {
    val mat = new Matrix[2, 2, Int](1, 2, 3, 4)
    val updated = mat(0).update(1, 99)
    assertEquals(99, updated(0, 1))
  }

  @Test
  def testAddition(): Unit = {
    val a = new Matrix[2, 2, Int](1, 2, 3, 4)
    val b = new Matrix[2, 2, Int](5, 6, 7, 8)
    val sum = a + b
    assertEquals(6, sum(0, 0))
    assertEquals(8, sum(0, 1))
    assertEquals(10, sum(1, 0))
    assertEquals(12, sum(1, 1))
  }

  @Test
  def testAdditionDouble(): Unit = {
    val a = new Matrix[2, 2, Double](1.5, 2.5, 3.5, 4.5)
    val b = new Matrix[2, 2, Double](0.5, 1.5, 2.5, 3.5)
    val sum = a + b
    assertEquals(2.0, sum(0, 0), 0.001)
    assertEquals(4.0, sum(0, 1), 0.001)
    assertEquals(6.0, sum(1, 0), 0.001)
    assertEquals(8.0, sum(1, 1), 0.001)
  }

  @Test
  def testSubtraction(): Unit = {
    val a = new Matrix[2, 2, Int](5, 6, 7, 8)
    val b = new Matrix[2, 2, Int](1, 2, 3, 4)
    val diff = a - b
    assertEquals(4, diff(0, 0))
    assertEquals(4, diff(0, 1))
    assertEquals(4, diff(1, 0))
    assertEquals(4, diff(1, 1))
  }

  @Test
  def testMatrixMultiplication(): Unit = {
    val a = new Matrix[2, 3, Int](1, 2, 3, 4, 5, 6)
    val b = new Matrix[3, 2, Int](7, 8, 9, 10, 11, 12)
    val c = a * b
    // [[1*7+2*9+3*11, 1*8+2*10+3*12], [4*7+5*9+6*11, 4*8+5*10+6*12]]
    // = [[58, 64], [139, 154]]
    assertEquals(58, c(0, 0))
    assertEquals(64, c(0, 1))
    assertEquals(139, c(1, 0))
    assertEquals(154, c(1, 1))
  }

  @Test
  def testMatrixMultiplicationDouble(): Unit = {
    val a = new Matrix[2, 2, Double](1.0, 0.0, 0.0, 1.0)
    val b = new Matrix[2, 2, Double](2.0, 3.0, 4.0, 5.0)
    val c = a * b
    assertEquals(2.0, c(0, 0), 0.001)
    assertEquals(3.0, c(0, 1), 0.001)
    assertEquals(4.0, c(1, 0), 0.001)
    assertEquals(5.0, c(1, 1), 0.001)
  }

  @Test
  def testScalarMultiplication(): Unit = {
    val mat = new Matrix[2, 2, Int](1, 2, 3, 4)
    val result = mat * 2
    assertEquals(2, result(0, 0))
    assertEquals(4, result(0, 1))
    assertEquals(6, result(1, 0))
    assertEquals(8, result(1, 1))
  }

  @Test
  def testUnaryNegation(): Unit = {
    val mat = new Matrix[2, 2, Int](1, -2, 3, -4)
    val neg = -mat
    assertEquals(-1, neg(0, 0))
    assertEquals(2, neg(0, 1))
    assertEquals(-3, neg(1, 0))
    assertEquals(4, neg(1, 1))
  }

  @Test
  def testTranspose(): Unit = {
    val mat = new Matrix[2, 3, Int](1, 2, 3, 4, 5, 6)
    val t = mat.transpose
    assertEquals(3, t.size._1)
    assertEquals(2, t.size._2)
    assertEquals(1, t(0, 0))
    assertEquals(4, t(0, 1))
    assertEquals(2, t(1, 0))
    assertEquals(5, t(1, 1))
    assertEquals(3, t(2, 0))
    assertEquals(6, t(2, 1))
  }

  @Test
  def testTransposeAlias(): Unit = {
    val mat = new Matrix[2, 2, Int](1, 2, 3, 4)
    val t = mat.T
    assertEquals(1, t(0, 0))
    assertEquals(3, t(0, 1))
    assertEquals(2, t(1, 0))
    assertEquals(4, t(1, 1))
  }

  @Test
  def testDeterminant2x2(): Unit = {
    val mat = new Matrix[2, 2, Double](1.0, 2.0, 3.0, 4.0)
    val det = mat.det
    assertEquals(-2.0, det, 0.001)
  }

  @Test
  def testDeterminant3x3(): Unit = {
    val mat = new Matrix[3, 3, Double](1.0, 2.0, 3.0, 0.0, 1.0, 4.0, 5.0, 6.0, 0.0)
    val det = mat.det
    assertEquals(1.0, det, 0.001)
  }

  @Test
  def testDeterminantIdentity(): Unit = {
    val mat = Matrix.identity[3, Double]
    val det = mat.det
    assertEquals(1.0, det, 0.001)
  }

  @Test
  def testRankFull(): Unit = {
    val mat = new Matrix[3, 3, Double](1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0)
    assertEquals(3, mat.rank)
  }

  @Test
  def testRankDeficient(): Unit = {
    val mat = new Matrix[3, 3, Double](1.0, 2.0, 3.0, 2.0, 4.0, 6.0, 1.0, 1.0, 1.0)
    assertEquals(2, mat.rank)
  }

  @Test
  def testRankZeroMatrix(): Unit = {
    val mat = Matrix.zero[3, Double]
    assertEquals(0, mat.rank)
  }

  @Test
  def testInverse2x2(): Unit = {
    val mat = new Matrix[2, 2, Double](1.0, 2.0, 3.0, 4.0)
    mat.inverse match {
      case Right(inv) =>
        assertEquals(-2.0, inv(0, 0), 0.001)
        assertEquals(1.0, inv(0, 1), 0.001)
        assertEquals(1.5, inv(1, 0), 0.001)
        assertEquals(-0.5, inv(1, 1), 0.001)
      case Left(err) => fail("Expected inverse, got error: " + err)
    }
  }

  @Test
  def testInverseSingular(): Unit = {
    val mat = new Matrix[2, 2, Double](1.0, 2.0, 2.0, 4.0)
    mat.inverse match {
      case Right(inv) => fail("Expected error for singular matrix")
      case Left(err) => assertTrue(err == SingularException)
    }
  }

  @Test
  def testInverseIdentity(): Unit = {
    val mat = Matrix.identity[3, Double]
    mat.inverse match {
      case Right(inv) =>
        for (i <- 0 until 3; j <- 0 until 3) {
          if (i == j) assertEquals(1.0, inv(i, j), 0.001)
          else assertEquals(0.0, inv(i, j), 0.001)
        }
      case Left(err) => fail("Expected inverse")
    }
  }

  @Test
  def testPowerZero(): Unit = {
    val mat = new Matrix[2, 2, Double](1.0, 2.0, 3.0, 4.0)
    mat.^(0) match {
      case Right(result) =>
        assertEquals(1.0, result(0, 0), 0.001)
        assertEquals(0.0, result(0, 1), 0.001)
        assertEquals(0.0, result(1, 0), 0.001)
        assertEquals(1.0, result(1, 1), 0.001)
      case Left(err) => fail("Expected identity matrix")
    }
  }

  @Test
  def testPowerPositive(): Unit = {
    val mat = new Matrix[2, 2, Double](1, 1, 0, 1)
    mat.^(3) match {
      case Right(result) =>
        assertEquals(1, result(0, 0))
        assertEquals(3, result(0, 1))
        assertEquals(0, result(1, 0))
        assertEquals(1, result(1, 1))
      case Left(err) => fail("Expected power result")
    }
  }

  @Test
  def testPowerNegative(): Unit = {
    val mat = new Matrix[2, 2, Double](2.0, 0.0, 0.0, 2.0)
    mat.^(-1) match {
      case Right(result) =>
        assertEquals(0.5, result(0, 0), 0.001)
        assertEquals(0.0, result(0, 1), 0.001)
        assertEquals(0.0, result(1, 0), 0.001)
        assertEquals(0.5, result(1, 1), 0.001)
      case Left(err) => fail("Expected inverse")
    }
  }

  @Test
  def testEigenvalues2x2Symmetric(): Unit = {
    val mat = new Matrix[2, 2, Double](2.0, -1.0, -1.0, 2.0)
    val eig = mat.eigen
    assertEquals(2, eig.length)

    // 特征值应为 3 和 1
    val evals = eig.map(_._1).sorted
    assertEquals(1.0, evals(0), 0.01)
    assertEquals(3.0, evals(1), 0.01)
  }

  @Test
  def testEigenvaluesIdentity(): Unit = {
    val mat = Matrix.identity[3, Double]
    val eig = mat.eigen
    assertEquals(3, eig.length)
    eig.foreach { case (eval, _) =>
      assertEquals(1.0, eval, 0.001)
    }
  }

  @Test
  def testIsDiagonalizableSymmetric(): Unit = {
    val mat = new Matrix[2, 2, Double](1.0, 2.0, 2.0, 1.0)
    assertTrue(mat.isDiagonalizable)
  }

  @Test
  def testIsDiagonalizableNonSymmetric(): Unit = {
    val mat = new Matrix[2, 2, Double](1.0, 2.0, 3.0, 4.0)
    assertFalse(mat.isDiagonalizable)
  }

  @Test
  def testDiagonalize(): Unit = {
    val mat = new Matrix[2, 2, Double](2.0, -1.0, -1.0, 2.0)
    mat.diagonalize match {
      case Right(p) =>
        assertEquals(2, p.size._1)
        assertEquals(2, p.size._2)
      case Left(err) => fail("Expected diagonalization")
    }
  }

  @Test
  def testDiagonalizeNonSymmetric(): Unit = {
    val mat = new Matrix[2, 2, Double](1.0, 2.0, 3.0, 4.0)
    mat.diagonalize match {
      case Right(p) => fail("Expected error for non-symmetric matrix")
      case Left(err) => assertTrue(err == NonDiagonalizableException)
    }
  }

  @Test
  def testMapElements(): Unit = {
    val mat = new Matrix[2, 2, Int](1, 2, 3, 4)
    val doubled = mat.mapElements[Int](_ * 2)
    assertEquals(2, doubled(0, 0))
    assertEquals(4, doubled(0, 1))
    assertEquals(6, doubled(1, 0))
    assertEquals(8, doubled(1, 1))
  }

  @Test
  def testMapElementsTypeChange(): Unit = {
    val mat = new Matrix[2, 2, Int](1, 2, 3, 4)
    val asDouble = mat.mapElements[Double](_.toDouble * 1.5)
    assertEquals(1.5, asDouble(0, 0), 0.001)
    assertEquals(3.0, asDouble(0, 1), 0.001)
  }

  @Test
  def testMatrixPolynomial(): Unit = {
    // 计算 A^2 + 2A + I
    val a = new Matrix[2, 2, Double](1.0, 2.0, 3.0, 4.0)
    val a2 = a * a
    val a2Plus2a = a2 + (a * 2.0)
    val id = Matrix.identity[2, Double]
    val result = a2Plus2a + id

    assertEquals(10.0, result(0, 0), 0.001)
    assertEquals(14.0, result(0, 1), 0.001)
    assertEquals(21.0, result(1, 0), 0.001)
    assertEquals(31.0, result(1, 1), 0.001)
  }

  @Test
  def testTransposeProductIdentity(): Unit = {
    val mat = new Matrix[2, 3, Double](1.0, 2.0, 3.0, 4.0, 5.0, 6.0)
    val prod = mat.transpose * mat
    assertEquals(3, prod.size._1)
    assertEquals(3, prod.size._2)
    // 结果应该是对称的
    assertTrue(prod.isDiagonalizable)
  }

  @Test
  def test1x1Matrix(): Unit = {
    val mat = new Matrix[1, 1, Int](42)
    assertEquals(42, mat(0, 0))
    assertEquals(42, mat.det)
    assertEquals(1, mat.rank)
  }

  @Test
  def testMatrixWithZeroRow(): Unit = {
    val mat = new Matrix[3, 3, Double](1.0, 2.0, 3.0, 0.0, 0.0, 0.0, 4.0, 5.0, 6.0)
    assertEquals(2, mat.rank)
  }

  @Test
  def testIdentityCreation(): Unit = {
    val id = Matrix.identity[4, Double]
    for (i <- 0 until 4; j <- 0 until 4) {
      if (i == j) assertEquals(1.0, id(i, j), 0.001)
      else assertEquals(0.0, id(i, j), 0.001)
    }
  }

  @Test
  def testZeroCreation(): Unit = {
    val zero = Matrix.zero[3, Double]
    for (i <- 0 until 3; j <- 0 until 3) {
      assertEquals(0.0, zero(i, j), 0.001)
    }
  }

  @Test
  def testPartialMatrixApply(): Unit = {
    val mat = Matrix[2, 3][Int](1, 2, 3, 4, 5, 6)
    assertEquals(1, mat(0, 0))
    assertEquals(6, mat(1, 2))
  }

  @Test
  def testStringRepresentation(): Unit = {
    val mat = new Matrix[2, 2, Int](1, 2, 3, 4)
    val str = mat.toString
    assertTrue(str.contains("1"))
    assertTrue(str.contains("2"))
    assertTrue(str.contains("3"))
    assertTrue(str.contains("4"))
    assertTrue(str.contains("\t"))
  }

  @Test
  def testChainedOperations(): Unit = {
    val a = new Matrix[2, 2, Int](1, 2, 3, 4)
    val b = new Matrix[2, 2, Int](2, 0, 1, 2)

    // (A + B) * 2 - A
    val result = (a + b) * 2 - a

    assertEquals(5, result(0, 0))
    assertEquals(2, result(0, 1))
    assertEquals(5, result(1, 0))
    assertEquals(8, result(1, 1))
  }
}