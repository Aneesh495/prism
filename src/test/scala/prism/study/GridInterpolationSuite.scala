package prism.study

import munit.FunSuite

class GridInterpolationSuite extends FunSuite {
  private def grid(shape: GridShape)(f: Vector[BigInt] => BigInt): Vector[BigInt] =
    Vector.tabulate(shape.size)(i => f(shape.coordinate(i).map(BigInt(_))))

  test("exact tensor Newton basis reconstructs independent power-polynomial observations") {
    val shape = GridShape(Vector(3, 4))
    for {
      a <- -2 to 2
      b <- -2 to 2
      c <- -2 to 2
    } {
      def f(x: Vector[BigInt]): BigInt =
        BigInt(a) * x(0).pow(2) * x(1).pow(3) + BigInt(b) * x(1) + BigInt(c)
      val p = GridInterpolation.reconstruct(shape, grid(shape)(f))
      for (x <- -2 to 5; y <- -2 to 5) {
        val at = Vector(BigInt(x), BigInt(y))
        assertEquals(p.evaluate(at), f(at))
      }
      val expected = if (a != 0) Some(Vector(2, 3))
        else if (b != 0) Some(Vector(0, 1))
        else if (c != 0) Some(Vector(0, 0)) else None
      assertEquals(p.degrees, expected)
    }
  }

  test("all bounded tensor coordinates roundtrip and singleton axes are constants") {
    val shape = GridShape(Vector(1, 3, 2, 4))
    for (i <- 0 until shape.size) assertEquals(shape.index(shape.coordinate(i)), i)
    val p = GridInterpolation.reconstruct(shape, grid(shape)(v => v(1) * v(2) + BigInt(3) * v(3)))
    assertEquals(p.degrees, Some(Vector(0, 1, 1, 1)))
    assertEquals(p.evaluate(Vector[BigInt](-20, -2, 4, 3)), BigInt(1))
  }

  test("four eight-wide axes and 200-bit coefficients retain exact algebra") {
    val shape = GridShape(Vector(8, 8, 8, 8))
    val scale = BigInt(1) << 200
    def f(v: Vector[BigInt]): BigInt = scale * (v(0).pow(3) - v(1) * v(2).pow(2) + v(3))
    val p = GridInterpolation.reconstruct(shape, grid(shape)(f))
    assertEquals(p.degrees, Some(Vector(3, 1, 2, 1)))
    for (at <- Vector(Vector[BigInt](-3, 2, 8, 9), Vector[BigInt](7, 7, 7, 7),
      Vector[BigInt](0, 0, 0, 0))) assertEquals(p.evaluate(at), f(at))
    assertEquals(p.coefficients.count(_ != 0), 6)
  }

  test("shape, observation, evaluation and exact zero contracts") {
    intercept[IllegalArgumentException] { GridShape(Vector.empty) }
    intercept[IllegalArgumentException] { GridShape(Vector(9)) }
    intercept[IllegalArgumentException] { GridShape(Vector(2, 2, 2, 2, 2)) }
    val shape = GridShape(Vector(2, 2))
    intercept[IllegalArgumentException] { GridInterpolation.reconstruct(shape, Vector(BigInt(1))) }
    intercept[IllegalArgumentException] { GridInterpolation.reconstruct(shape, Vector.fill(4)(BigInt(1) << 300)) }
    val p = GridInterpolation.reconstruct(shape, Vector.fill(4)(BigInt(0)))
    assertEquals(p.degrees, None)
    assertEquals(p.evaluate(Vector(BigInt(0), BigInt(-10))), BigInt(0))
    intercept[IllegalArgumentException] { p.evaluate(Vector(BigInt(1))) }
    intercept[IllegalArgumentException] { p.evaluate(Vector(BigInt(1000001), BigInt(0))) }
    intercept[IllegalArgumentException] { shape.index(Vector(0, 2)) }
  }
}
