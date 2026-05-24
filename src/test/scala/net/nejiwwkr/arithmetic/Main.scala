package net.nejiwwkr.arithmetic

import net.nejiwwkr.arithmetic.Complex
import net.nejiwwkr.arithmetic.Matrix.{I, O}
import net.nejiwwkr.arithmetic.LinearConversions.*
import net.nejiwwkr.arithmetic.structures._

import scala.language.postfixOps

@main
def main(): Unit = {
  val c1 = Complex(1.0, 1.0)
  val c2 = Complex(10.0, 1.0)
  println(c1 normSquared)
  println(c2 normSquared)
  println(-c1)
  println(c2 * c1)
  println(c2 / c1)

  val c3 = c1 + c2
  println(c3)

  import net.nejiwwkr.arithmetic.ComplexConversions.*
  println(11.0 + c1)
  println(c2 * (c1 - c3 + 10.0))
  println(c2 * "2.2+1.0i")
  val c4 = c2 + 1 + (1.0 i)
  println(c4)
  
  val matrix = new Matrix[3,3,Double](_ => math.random())
  println(matrix)
  println(matrix rank)
  println(matrix det)

  println(Complex(1.0,2.0)  + "2.2+1.0i" * (sin(1.0 + (2.0 i)) ^ Complex(1.0,10.0)) - 10.0)
  println(Complex(1.0,2.0)  + "2.2+1.0i")
  println(Matrix[3,3,Double](2,2,2,1,0,0,2,1,0))
  println(Matrix[3,3,Double](2,2,2,1,0,0,2,1,0).transpose)

  import net.nejiwwkr.arithmetic.StringConversions.strToMatrix
  val input = "[[1,2],[3,4]]"
  val result: Either[MatrixException, Matrix[2,4,Double]] = input
  result match {
    case Left(x) => println(x)
    case Right(y) => println(y)
  }
  println(
    ((O[3][Double] + 2.0 * Matrix[3, 3][Double](1, 0, 1, 0, 1, 0, 1, 0, 1)) * Matrix[3, 3][Double](1, 2, 3, 0, 4).T - (-I[3][Double] + Matrix[3, 3][Float](1))) ^ 4
  )
}

