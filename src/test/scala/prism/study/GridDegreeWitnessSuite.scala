package prism.study

import munit.FunSuite

class GridDegreeWitnessSuite extends FunSuite {
  private def observations(shape: GridShape)(fn: Vector[Int] => BigInt): Vector[BigInt] =
    Vector.tabulate(shape.size)(i => fn(shape.coordinate(i)))

  test("every small signed tensor polynomial agrees with analytic degree bounds") {
    val shape = GridShape(Vector(3, 4))
    for (a <- -2 to 2; b <- -2 to 2; c <- -2 to 2) {
      val values = observations(shape)(v => BigInt(a) * v(0) * v(0) * v(1) * v(1) * v(1) + b*v(1) + c)
      for (x <- 0 to 2; y <- 0 to 3) {
        val fits = (a == 0 || (x >= 2 && y >= 3)) && (b == 0 || y >= 1)
        val result = GridDegreeWitness.find(shape, values, Vector(x,y))
        assertEquals(result.isEmpty, fits)
        result.foreach { w =>
          assert(GridDegreeWitness.verify(shape, values, w))
          assert(!GridDegreeWitness.verify(shape, values, w.copy(predicted = w.predicted + 1)))
          assert(!GridDegreeWitness.verify(shape, values, w.copy(observed = w.observed + 1)))
        }
      }
    }
  }

  test("pure training agreement does not permit an unchecked held-out claim") {
    val shape = GridShape(Vector(4))
    val values = Vector[BigInt](0, 1, 2, 100)
    val w = GridDegreeWitness.find(shape, values, Vector(1)).get
    assertEquals(w, GridDegreeWitness(Vector(1), Vector(3), BigInt(3), BigInt(100)))
    assert(GridDegreeWitness.verify(shape, values, w))
    assert(!GridDegreeWitness.verify(shape, values.updated(1, BigInt(2)), w))
    assert(!GridDegreeWitness.verify(shape, values, w.copy(point = Vector(1))))
    assert(!GridDegreeWitness.verify(shape, values, w.copy(bounds = Vector(4))))
    assertEquals(GridDegreeWitness.find(shape, values, Vector(3)), None)
    intercept[IllegalArgumentException] { GridDegreeWitness.find(shape, values, Vector(-1)) }
  }

  test("four-axis signed held-out point with 200-bit observations") {
    val shape = GridShape(Vector(8, 8, 8, 8))
    val scale = BigInt(1) << 200
    val values = observations(shape)(v => scale * (BigInt(v(0)).pow(3) + v(3)))
    val result = GridDegreeWitness.find(shape, values, Vector(2,0,0,1)).get
    assertEquals(result.point, Vector(3,0,0,0))
    assertEquals(result.observed - result.predicted, 6 * scale)
    assert(GridDegreeWitness.verify(shape, values, result))
    assertEquals(GridDegreeWitness.find(shape, values, Vector(3,0,0,1)), None)
  }
}
