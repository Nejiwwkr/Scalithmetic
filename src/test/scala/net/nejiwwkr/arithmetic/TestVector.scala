package net.nejiwwkr.arithmetic

import net.nejiwwkr.arithmetic.structures.{Radical, Trigonometric}
import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test
import org.junit.jupiter.api.function.Executable

given Radical[Double] with
  def sqrt(x: Double): Double = math.sqrt(x)

given Trigonometric[Double] with
  def sin(x: Double): Double = math.sin(x)
  def cos(x: Double): Double = math.cos(x)
  def tan(x: Double): Double = math.tan(x)

class TestVector {

  @Test
  def testDefaultConstructor(): Unit = {
    val v = new Vector[3, Double]
    assertEquals(3, v.size)
    for i <- 0 until 3 do assertEquals(0.0, v(i), 0.0)
  }

  @Test
  def testGeneratorConstructor(): Unit = {
    val v = new Vector[4, Int](i => i * i)
    assertEquals(0, v(0))
    assertEquals(1, v(1))
    assertEquals(4, v(2))
    assertEquals(9, v(3))
  }

  @Test
  def testVarargsConstructor(): Unit = {
    val v = new Vector[3, Int](10, 20, 30)
    assertEquals(10, v(0))
    assertEquals(20, v(1))
    assertEquals(30, v(2))
  }

  @Test
  def testArrayCopyConstructor(): Unit = {
    val arr = Array(1, 2, 3, 4, 5)
    val v = new Vector[3, Int](1, arr)
    assertEquals(2, v(0))
    assertEquals(3, v(1))
    assertEquals(4, v(2))
  }

  @Test
  def testApplyAndUpdate(): Unit = {
    val v = new Vector[2, Double]
    v(0) = 3.14
    v(1) = 2.71
    assertEquals(3.14, v(0), 0.001)
    assertEquals(2.71, v(1), 0.001)
  }

  @Test
  def testDotProduct(): Unit = {
    val v1 = new Vector[3, Int](1, 2, 3)
    val v2 = new Vector[3, Int](4, 5, 6)
    val dot = v1 * v2
    assertEquals(1*4 + 2*5 + 3*6, dot)
  }

  @Test
  def testScalarMultiplication(): Unit = {
    val v = new Vector[3, Int](1, 2, 3)
    val scaled = v * 2
    assertEquals(2, scaled(0))
    assertEquals(4, scaled(1))
    assertEquals(6, scaled(2))
  }

  @Test
  def testCrossProduct2D(): Unit = {
    val v1 = new Vector[2, Int](1, 2)
    val v2 = new Vector[2, Int](3, 4)
    val cross = v1 x v2
    assertEquals(1*4 - 2*3, cross)
  }

  @Test
  def testCrossProduct3D(): Unit = {
    val v1 = new Vector[3, Int](1, 2, 3)
    val v2 = new Vector[3, Int](4, 5, 6)
    val cross = v1 x v2
    assertEquals(3, cross.size)
    assertEquals(2*6 - 3*5, cross(0))
    assertEquals(3*4 - 1*6, cross(1))
    assertEquals(1*5 - 2*4, cross(2))
  }

  @Test
  def testWedgeProduct(): Unit = {
    val v1 = new Vector[3, Int](1, 2, 3)
    val v2 = new Vector[3, Int](4, 5, 6)
    val wedge = v1 ^ v2
    assertEquals(3, wedge.size)
    // 分量: e12, e13, e23
    assertEquals(1*5 - 2*4, wedge(0, 1))
    assertEquals(1*6 - 3*4, wedge(0, 2))
    assertEquals(2*6 - 3*5, wedge(1, 2))
  }

  @Test
  def testVectorAddition(): Unit = {
    val v1 = new Vector[3, Int](1, 2, 3)
    val v2 = new Vector[3, Int](10, 20, 30)
    val sum = v1 + v2
    assertEquals(11, sum(0))
    assertEquals(22, sum(1))
    assertEquals(33, sum(2))
  }

  @Test
  def testVectorSubtraction(): Unit = {
    val v1 = new Vector[3, Int](10, 20, 30)
    val v2 = new Vector[3, Int](1, 2, 3)
    val diff = v1 - v2
    assertEquals(9, diff(0))
    assertEquals(18, diff(1))
    assertEquals(27, diff(2))
  }

  @Test
  def testUnaryNegation(): Unit = {
    val v = new Vector[3, Int](1, -2, 3)
    val neg = -v
    assertEquals(-1, neg(0))
    assertEquals(2, neg(1))
    assertEquals(-3, neg(2))
  }

  @Test
  def testMagnitude(): Unit = {
    val v = new Vector[3, Double](3.0, 4.0, 0.0)
    assertEquals(5.0, v.magnitude, 0.001)
  }

  @Test
  def testNormalize(): Unit = {
    val v = new Vector[3, Double](3.0, 4.0, 0.0)
    val norm = v.normalize
    assertEquals(0.6, norm(0), 0.001)
    assertEquals(0.8, norm(1), 0.001)
    assertEquals(0.0, norm(2), 0.001)
    assertEquals(1.0, norm.magnitude, 0.001)
  }

  @Test
  def testNormalizeZeroVector(): Unit = {
    val v = new Vector[3, Double](0, 0, 0)
    val norm = v.normalize
    assertEquals(0.0, norm(0), 0.001)
    assertEquals(0.0, norm(1), 0.001)
    assertEquals(0.0, norm(2), 0.001)
  }

  @Test
  def testOuterProduct(): Unit = {
    val v = new Vector[3, Int](1, 2, 3)
    val outer = v.outer(v)
    assertEquals(3, outer.size._1)
    assertEquals(3, outer.size._2)
    for i <- 0 until 3; j <- 0 until 3 do
      assertEquals(v(i) * v(j), outer(i, j))
  }

  @Test
  def testSyntaxAliases(): Unit = {
    val v1 = new Vector[3, Int](1, 2, 3)
    val v2 = new Vector[3, Int](4, 5, 6)
    assertEquals(v1 * v2, v1.dot(v2))
    assertEquals(v1 * v2, v1.⋅(v2))
    assertEquals((v1 x v2)(0), v1.cross(v2)(0))
    assertEquals((v1 ^ v2)(0,1), v1.wedge(v2)(0,1))
    assertEquals((v1 ^ v2)(0,1), v1.∧(v2)(0,1))
    assertEquals(v1.outer(v2)(0,0), (v1 ⊕ v2)(0,0))
  }
}