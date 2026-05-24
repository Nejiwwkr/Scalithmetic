package net.nejiwwkr.arithmetic

import scala.language.implicitConversions
import scala.reflect.ClassTag
import scala.util.Try

object StringConversions {
  /**
   * Implicit conversion from String to Matrix supporting LaTeX and DSL formats.
   *
   * ==Supported formats==
   * ===LaTeX:===
   * \begin{pmatrix} 1 & 2 \\ 3 & 4 \end{pmatrix}
   * ===DSL:===
   * `[[1,2],[3,4]]` or `[[1,2,3],[1]]` (incomplete matrices filled with zeros)
   * @note Wrong format of string may return [[SyntaxException]]
   * @note Mismatch `[M,N]` and your string would always cause unpredictable behaviour. Mismatch of `M` may cause SyntaxException, while mismatching of `N` is undefined
   */
  implicit def strToMatrix[M <: Int : ValueOf, N <: Int : ValueOf, E: Fractional : ClassTag](str: String): Either[MatrixException, Matrix[M, N, E]] = {
    val trimmed = str.trim

    if (trimmed.startsWith("\\begin{")) {
      parseLatexMatrix(trimmed)
    } else if (trimmed.startsWith("[[")) {
      parseDslMatrix(trimmed)
    } else {
      Left(SyntaxException)
    }
  }

  /**
   * Parse LaTeX matrix format like \begin{pmatrix} 1 & 2 \\ 3 & 4 \end{pmatrix}
   */
  private def parseLatexMatrix[M <: Int : ValueOf, N <: Int : ValueOf, E: Fractional : ClassTag](latex: String): Either[MatrixException, Matrix[M, N, E]] = {
    val matrixRegex = """\\begin\{pmatrix}(.*?)\\end\{pmatrix}""".r
    val fractional = implicitly[Fractional[E]]
    val classTag = implicitly[ClassTag[E]]

    latex match {
      case matrixRegex(content) =>
        val rows = content.split("\\\\").map(_.trim).filter(_.nonEmpty)
        val matrixData = rows.map { row =>
          row.split("&").map(_.trim).filter(_.nonEmpty).map { element =>
            Try(fractional.parseString(element).getOrElse(fractional.zero)).getOrElse(fractional.zero)
          }
        }

        validateAndCreateMatrix(matrixData)

      case _ =>
        Left(SyntaxException)
    }
  }

  /**
   * Parse DSL matrix format like `[[1,2],[3,4]]` or `[[1,2,3],[1]]` (incomplete rows filled with zeros)
   */
  private def parseDslMatrix[M <: Int : ValueOf, N <: Int : ValueOf, E: Fractional : ClassTag](dsl: String): Either[MatrixException, Matrix[M, N, E]] = {
    val fractional = implicitly[Fractional[E]]
    val classTag = implicitly[ClassTag[E]]

    val content = dsl.substring(2, dsl.length - 2)
    val rowStrings = content.split("],\\[", -1).map(_.replaceAll("[\\[\\]]", ""))

    val matrixData = rowStrings.map { rowStr =>
      if (rowStr.isEmpty) {
        Array.empty[E]
      } else {
        rowStr.split(",").map(_.trim).filter(_.nonEmpty).map { element =>
          Try(fractional.parseString(element).getOrElse(fractional.zero))
            .getOrElse(fractional.zero)
        }
      }
    }

    validateAndCreateMatrix(matrixData)
  }

  /**
   * Validate matrix dimensions and create the Matrix instance
   */
  private def validateAndCreateMatrix[M <: Int : ValueOf, N <: Int : ValueOf, E: Fractional : ClassTag](matrixData: Array[Array[E]]): Either[MatrixException, Matrix[M, N, E]] = {
    val expectedRows = valueOf[M]
    val expectedCols = valueOf[N]
    val fractional = implicitly[Fractional[E]]

    if (matrixData.length != expectedRows) {
      return Left(SyntaxException)
    }

    val filledMatrix = matrixData.map { row =>
      if (row.length < expectedCols) {
        row ++ Array.fill(expectedCols - row.length)(fractional.zero)
      } else if (row.length > expectedCols) {
        row.take(expectedCols)
      } else {
        row
      }
    }

    val flatData = filledMatrix.flatten

    Right(new Matrix[M, N, E](flatData: _*))
  }
}
