package net.nejiwwkr.arithmetic

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test

class TestBivector {

  @Test
  def testDefaultConstructor(): Unit = {
    val b = new Bivector[3, Double]
    assertEquals(3, b.size)
    assertEquals(0.0, b(0, 1), 0.001)
    assertEquals(0.0, b(0, 2), 0.001)
    assertEquals(0.0, b(1, 2), 0.001)
  }

  @Test
  def testArrayConstructor(): Unit = {
    val components = Array(1.0, 2.0, 3.0)
    val b = new Bivector[3, Double](components)
    assertEquals(1.0, b(0, 1), 0.001)
    assertEquals(2.0, b(0, 2), 0.001)
    assertEquals(3.0, b(1, 2), 0.001)
  }

  @Test
  def testTupleConstructor(): Unit = {
    val components = Array((0, 1, 10.0), (1, 2, 20.0))
    val b = new Bivector[3, Double](components)
    assertEquals(10.0, b(0, 1), 0.001)
    assertEquals(0.0, b(0, 2), 0.001)
    assertEquals(20.0, b(1, 2), 0.001)
  }

  @Test
  def testTupleConstructorInvalidIndex(): Unit = {
    val components = Array((2, 1, 10.0))
    assertThrows(classOf[IllegalArgumentException], () => new Bivector[3, Double](components))
  }

  @Test
  def testApply(): Unit = {
    val components = Array(1.0, 2.0, 3.0, 4.0, 5.0, 6.0)
    val b = new Bivector[4, Double](components)
    assertEquals(1.0, b(0, 1), 0.001)
    assertEquals(2.0, b(0, 2), 0.001)
    assertEquals(3.0, b(0, 3), 0.001)
  }

  @Test
  def testApplyRequiresILessJ(): Unit = {
    val b = new Bivector[3, Double]
    assertThrows(classOf[IllegalArgumentException], () => b(1, 0))
  }

  @Test
  def testToString(): Unit = {
    val b = new Bivector[3, Double](Array(1.5, 2.5, 3.5))
    val str = b.toString
    assertTrue(str.contains("e_0∧e_1: 1.5"))
    assertTrue(str.contains("e_0∧e_2: 2.5"))
    assertTrue(str.contains("e_1∧e_2: 3.5"))
  }
}