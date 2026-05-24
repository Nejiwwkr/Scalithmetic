package net.nejiwwkr.arithmetic.structures

trait Power[T] {
  def pow(a: T, b: T): T
}

object Power {
  given Power[Double] = math.pow(_, _)

  given Power[Int] = new Power[Int] {
    def pow(a: Int, b: Int): Int = {
      if (b < 0) return 0 
      if (b == 0) return 1 
      var result = 1
      var base = a
      var exp = b
      while (exp > 0) {
        if ((exp & 1) == 1) result *= base 
        base *= base 
        exp >>= 1 
      }
      result
    }
  }
}