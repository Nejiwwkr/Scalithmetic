package net.nejiwwkr.arithmetic

import org.junit.jupiter.api.Assertions.*
import org.junit.jupiter.api.Test

class TestStringConversions {

  @Test
  def testLatexParse2x2(): Unit = {
    import StringConversions.strToMatrix
    val latex = "\\begin{pmatrix} 1 & 2 \\\\ 3 & 4 \\end{pmatrix}"
    val result = strToMatrix[2, 2, Int](latex)
    result match {
      case Right(mat) =>
        assertEquals(1, mat(0, 0))
        assertEquals(2, mat(0, 1))
        assertEquals(3, mat(1, 0))
        assertEquals(4, mat(1, 1))
      case Left(err) => fail(s"Expected matrix, got $err")
    }
  }

  @Test
  def testLatexParse3x3(): Unit = {
    import StringConversions.strToMatrix
    val latex = "\\begin{pmatrix} 1.5 & 2.5 & 3.5 \\\\ 4.5 & 5.5 & 6.5 \\\\ 7.5 & 8.5 & 9.5 \\end{pmatrix}"
    val result = strToMatrix[3, 3, Double](latex)
    result match {
      case Right(mat) =>
        assertEquals(1.5, mat(0, 0), 0.001)
        assertEquals(5.5, mat(1, 1), 0.001)
        assertEquals(9.5, mat(2, 2), 0.001)
      case Left(err) => fail(s"Expected matrix, got $err")
    }
  }

  @Test
  def testDslParse2x2(): Unit = {
    import StringConversions.strToMatrix
    val dsl = "[[1,2],[3,4]]"
    val result = strToMatrix[2, 2, Int](dsl)
    result match {
      case Right(mat) =>
        assertEquals(1, mat(0, 0))
        assertEquals(2, mat(0, 1))
        assertEquals(3, mat(1, 0))
        assertEquals(4, mat(1, 1))
      case Left(err) => fail(s"Expected matrix, got $err")
    }
  }

  @Test
  def testDslParseWithIncompleteRow(): Unit = {
    import StringConversions.strToMatrix
    val dsl = "[[1,2,3],[4]]"
    val result = strToMatrix[2, 3, Int](dsl)
    result match {
      case Right(mat) =>
        assertEquals(1, mat(0, 0))
        assertEquals(2, mat(0, 1))
        assertEquals(3, mat(0, 2))
        assertEquals(4, mat(1, 0))
        assertEquals(0, mat(1, 1))
        assertEquals(0, mat(1, 2))
      case Left(err) => fail(s"Expected matrix, got $err")
    }
  }

  @Test
  def testDslParseEmptyRow(): Unit = {
    import StringConversions.strToMatrix
    val dsl = "[[],[]]"
    val result: Either[MatrixException, Matrix[2, 2, Int]] = dsl
    result match {
      case Right(mat) =>
        assertEquals(0, mat(0, 0))
        assertEquals(0, mat(0, 1))
        assertEquals(0, mat(1, 0))
        assertEquals(0, mat(1, 1))
      case Left(err) => fail(s"Expected matrix, got $err")
    }
  }

  @Test
  def testInvalidFormatReturnsSyntaxException(): Unit = {
    import StringConversions.strToMatrix
    val invalid = "not a matrix"
    val result = strToMatrix[2, 2, Int](invalid)
    result match {
      case Right(_) => fail("Expected SyntaxException")
      case Left(err) => assertEquals(SyntaxException, err)
    }
  }

  @Test
  def testWrongRowCountReturnsSyntaxException(): Unit = {
    import StringConversions.strToMatrix
    val dsl = "[[1,2],[3,4],[5,6]]"
    val result = strToMatrix[2, 2, Int](dsl)
    result match {
      case Right(_) => fail("Expected SyntaxException due to row count mismatch")
      case Left(err) => assertEquals(SyntaxException, err)
    }
  }

  @Test
  def testDslParseWithExtraElementsTruncates(): Unit = {
    import StringConversions.strToMatrix
    val dsl = "[[1,2,99],[3,4,88]]"
    val result = strToMatrix[2, 2, Int](dsl)
    result match {
      case Right(mat) =>
        assertEquals(1, mat(0, 0))
        assertEquals(2, mat(0, 1))
        assertEquals(3, mat(1, 0))
        assertEquals(4, mat(1, 1))
      case Left(err) => fail(s"Expected matrix, got $err")
    }
  }
}