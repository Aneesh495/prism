package prism.study

import munit.FunSuite

class GridPowerPolynomialSuite extends FunSuite {
  private def f(n: Int, d: Int = 1): GridFraction = GridFraction.of(BigInt(n), BigInt(d))
  private def reconstruct(shape: GridShape)(fn: Vector[BigInt] => BigInt): GridPowerPolynomial =
    GridPowerPolynomial.convert(GridInterpolation.reconstruct(shape,
      Vector.tabulate(shape.size)(i => fn(shape.coordinate(i).map(BigInt(_))))))

  test("power basis agrees with 125 independent signed tensor polynomials") {
    val shape = GridShape(Vector(3, 4))
    for (a <- -2 to 2; b <- -2 to 2; c <- -2 to 2) {
      def fn(v: Vector[BigInt]): BigInt = BigInt(a) * v(0).pow(2) * v(1).pow(3) + BigInt(b) * v(1) + c
      val p = reconstruct(shape)(fn)
      assertEquals(p.coefficient(Vector(2, 3)), f(a))
      assertEquals(p.coefficient(Vector(0, 1)), f(b))
      assertEquals(p.coefficient(Vector(0, 0)), f(c))
      assertEquals(p.denominator, BigInt(1))
      for (x <- -2 to 2; y <- -2 to 2)
        assertEquals(p.evaluate(Vector(f(x), f(y))), GridFraction.of(fn(Vector(BigInt(x),BigInt(y)))))
    }
  }

  test("binomial polynomials retain denominator, negative rational values and mixed partials") {
    val shape = GridShape(Vector(3, 3))
    val p = GridPowerPolynomial.convert(GridInterpolation.fromCoefficients(shape,
      Vector.tabulate(shape.size)(i => if (i == shape.index(Vector(2, 2))) BigInt(1) else BigInt(0))))
    assertEquals(p.denominator, BigInt(4))
    assertEquals(p.coefficient(Vector(2, 2)), f(1, 4))
    assertEquals(p.coefficient(Vector(2, 1)), f(-1, 4))
    assertEquals(p.coefficient(Vector(1, 2)), f(-1, 4))
    assertEquals(p.coefficient(Vector(1, 1)), f(1, 4))
    assertEquals(p.evaluate(Vector(f(-1, 2), f(3, 2))), f(9, 64))
    val mixed = p.derivative(Vector(1, 1))
    assertEquals(mixed.evaluate(Vector(f(-1, 2), f(3, 2))), f(-1))
    assertEquals(p.derivative(Vector(2, 2)).coefficient(Vector(0, 0)), f(1))
    assertEquals(p.derivative(Vector(3, 0)).degrees, None)
    assertEquals(p.derivative(Vector(3, 0)).denominator, BigInt(1))
    intercept[IllegalArgumentException] { p.derivative(Vector(-1,0)) }
  }

  test("four axes with 200-bit signed coefficients normalize exactly") {
    val shape = GridShape(Vector(8, 8, 8, 8))
    val scale = BigInt(1) << 200
    def fn(v: Vector[BigInt]): BigInt = scale * (v(0).pow(3) - v(1) * v(2).pow(2) + v(3))
    val p = reconstruct(shape)(fn)
    assertEquals(p.denominator, BigInt(1))
    assertEquals(p.degrees, Some(Vector(3, 1, 2, 1)))
    assertEquals(p.numerators.count(_ != 0), 3)
    assertEquals(p.evaluate(Vector(f(-3), f(2), f(8), f(9))), GridFraction.of(fn(Vector[BigInt](-3,2,8,9))))
    assertEquals(p.derivative(Vector(0, 1, 2, 0)).coefficient(Vector(0, 0, 0, 0)), GridFraction.of(-2 * scale))
    assertEquals(GridFraction.of(4, -6), f(-2,3))
    intercept[IllegalArgumentException] { GridFraction.of(1,0) }
  }
}
