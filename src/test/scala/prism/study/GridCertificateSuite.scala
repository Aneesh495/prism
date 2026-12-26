package prism.study

import munit.FunSuite

class GridCertificateSuite extends FunSuite {
  test("independent binomial coefficient replay agrees on every binary 2x2 grid") {
    val shape = GridShape(Vector(2, 2))
    for (mask <- 0 until 16) {
      val observations = Vector.tabulate(4)(i => BigInt((mask >> i) & 1))
      val c = GridCertificate.create(shape, observations)
      assert(GridCertificate.verify(c))
      assert(!GridCertificate.verify(c.copy(coefficients =
        c.coefficients.updated(0, c.coefficients(0) + 1))))
      assert(!GridCertificate.verify(c.copy(observations =
        c.observations.updated(3, c.observations(3) + 1))))
      assert(!GridCertificate.verify(c.copy(nonzeroCount = c.nonzeroCount + 1)))
      assert(!GridCertificate.verify(c.copy(degrees =
        if (c.degrees.isDefined) None else Some(Vector(0, 0)))))
    }
  }

  test("independent degree and observation witness handles signed large integers") {
    val shape = GridShape(Vector(4, 4, 3))
    val scale = BigInt(1) << 200
    val data = Vector.tabulate(shape.size) { i =>
      val v = shape.coordinate(i).map(BigInt(_))
      scale * (v(0).pow(3) - v(1).pow(2) * v(2) + 2)
    }
    val c = GridCertificate.create(shape, data)
    assert(GridCertificate.verify(c))
    assertEquals(c.degrees, Some(Vector(3, 2, 1)))
    assertEquals(c.nonzeroCount, 6)
    assert(!GridCertificate.verify(c.copy(widths = Vector(4, 3, 4))))
    assert(!GridCertificate.verify(c.copy(coefficients = c.coefficients.dropRight(1))))
    assert(!GridCertificate.verify(c.copy(observations =
      data.updated(0, BigInt(1) << 300))))
  }

  test("all-zero, singleton, and maximum distinct coefficient cases") {
    val shape = GridShape(Vector(8, 8, 8, 8))
    val observations = Vector.tabulate(shape.size) { i =>
      val v = shape.coordinate(i).map(BigInt(_))
      v(0) * v(1) * v(2) * v(3)
    }
    val c = GridCertificate.create(shape, observations)
    assert(GridCertificate.verify(c))
    assertEquals(c.nonzeroCount, 1)
    assertEquals(c.degrees, Some(Vector(1, 1, 1, 1)))
    val zero = GridCertificate.create(GridShape(Vector(1)), Vector(BigInt(0)))
    assert(GridCertificate.verify(zero))
    assertEquals(zero.degrees, None)
    assert(!GridCertificate.verify(zero.copy(widths = Vector.empty)))
  }
}
