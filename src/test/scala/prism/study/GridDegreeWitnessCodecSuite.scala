package prism.study

import munit.FunSuite

class GridDegreeWitnessCodecSuite extends FunSuite {
  private val shape = GridShape(Vector(4))
  private val grid = GridCertificate.create(shape, Vector[BigInt](0,1,2,100))
  private val original = GridCertificateCodec.encode(grid)
  private val witness = GridDegreeWitness.find(shape, grid.observations, Vector(1)).get
  private val detached = GridDegreeWitnessCodec.encode(grid, witness)

  test("canonical detached degree refutation independently replays the full original grid") {
    assertEquals(GridDegreeWitnessCodec.decode(original, detached), Some(witness))
    assertEquals(detached.split("\n", -1).toVector.drop(2), Vector("1","3","3","100",""))
    val differentGrid = GridCertificate.create(shape, Vector[BigInt](0,1,9,100))
    // Prefix and held-out values are identical, but the original full grid differs.
    assert(GridDegreeWitness.verify(shape, differentGrid.observations, witness))
    assertEquals(GridDegreeWitnessCodec.decode(GridCertificateCodec.encode(differentGrid), detached), None)
  }

  test("detached degree refutation rejects altered bound, point and values") {
    val fields = detached.split("\n", -1).toVector
    for ((index, replacement) <- Vector(1 -> ("0" * 64), 2 -> "3", 3 -> "1",
        4 -> "4", 5 -> "101", 4 -> "03", 4 -> "-0", 2 -> "1,0")) {
      assertEquals(GridDegreeWitnessCodec.decode(original, fields.updated(index, replacement).mkString("\n")), None)
    }
    assertEquals(GridDegreeWitnessCodec.decode(original.dropRight(1), detached), None)
    assertEquals(GridDegreeWitnessCodec.decode(original, detached.dropRight(1)), None)
    intercept[IllegalArgumentException] {
      GridDegreeWitnessCodec.encode(grid, witness.copy(predicted = witness.predicted + 1))
    }
  }
}
