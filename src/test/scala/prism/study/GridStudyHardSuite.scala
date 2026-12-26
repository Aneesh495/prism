package prism.study

import munit.FunSuite

/** End-to-end independently specified hard finite grid, not production data. */
class GridStudyHardSuite extends FunSuite {
  test("4096-cell 200-bit signed observations survive the full detached interface") {
    val shape = GridShape(Vector(8,8,8,8))
    val scale = BigInt(1) << 200
    def fn(v: Vector[Int]): BigInt =
      scale * (BigInt(v(0)).pow(3) - BigInt(v(1)) * v(2) * v(2) + v(3))
    val values = Vector.tabulate(shape.size)(i => fn(shape.coordinate(i)))
    val certificate = GridCertificate.create(shape, values)
    assert(GridCertificate.verify(certificate))
    val text = GridCertificateCodec.encode(certificate)
    assert(text.length > 200000)
    val reconstructed = GridCertificateCodec.decode(text).get
    assertEquals(reconstructed, certificate)
    val expected = Vector("degree=3,1,2,1", "denominator=1",
      "term=3,0,0,0:" + scale, "term=0,1,2,0:" + (-scale),
      "term=0,0,0,1:" + scale).mkString("\n")
    assertEquals(GridStudyCommand.run(Vector("inspect"), text), Right(expected))
    assertEquals(GridStudyCommand.run(Vector("bound","3,1,2,1"), text), Right("fits=true"))
    val witness = GridStudyCommand.run(Vector("bound","2,1,2,1"), text)
    assertEquals(witness, Right(Vector("fits=false","point=3,0,0,0",
      "predicted=" + (21*scale), "observed=" + (27*scale)).mkString("\n")))
    val detached = GridStudyCommand.run(Vector("witness","2,1,2,1"), text).toOption.get
    assertEquals(GridStudyCommand.replay(text, detached), Right("verified=true"))
    val parsed = GridDegreeWitnessCodec.decode(text, detached).get
    assertEquals(parsed.predicted, 21*scale)
    assertEquals(parsed.observed, 27*scale)
    val different = GridCertificate.create(shape, values.updated(4095, values(4095)+1))
    assertEquals(GridDegreeWitnessCodec.decode(GridCertificateCodec.encode(different), detached), None)
    val altered = certificate.copy(observations = values.updated(4095, values(4095)+1))
    assert(!GridCertificate.verify(altered))
  }
}
