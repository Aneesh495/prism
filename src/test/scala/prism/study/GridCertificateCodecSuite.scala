package prism.study

import munit.FunSuite

class GridCertificateCodecSuite extends FunSuite {
  test("canonical finite witness text roundtrips all signed two-axis cases") {
    val shape = GridShape(Vector(2, 2))
    for (a <- -2 to 2; b <- -2 to 2; c <- -2 to 2) {
      val observations = Vector.tabulate(4) { i =>
        val v = shape.coordinate(i)
        BigInt(a * v(0) * v(1) + b * v(1) + c)
      }
      val proof = GridCertificate.create(shape, observations)
      val text = GridCertificateCodec.encode(proof)
      assertEquals(GridCertificateCodec.decode(text), Some(proof))
      assertEquals(GridCertificateCodec.encode(GridCertificateCodec.decode(text).get), text)
    }
  }

  test("zero and signed large observation certificates remain exact") {
    val shape = GridShape(Vector(2))
    val magnitude = BigInt(1) << 200
    for (data <- Vector(Vector(BigInt(0), BigInt(0)), Vector(-magnitude, magnitude))) {
      val c = GridCertificate.create(shape, data)
      assertEquals(GridCertificateCodec.decode(GridCertificateCodec.encode(c)), Some(c))
    }
  }

  test("noncanonical or mathematically false witnesses fail semantic replay") {
    val c = GridCertificate.create(GridShape(Vector(2)), Vector(BigInt(1), BigInt(2)))
    val text = GridCertificateCodec.encode(c)
    val lines = text.split("\n", -1).toVector
    for (bad <- Vector(text.dropRight(1), text + "\n",
        lines.updated(1, "02").mkString("\n"),
        lines.updated(2, "01,2").mkString("\n"),
        lines.updated(3, "1,2").mkString("\n"),
        lines.updated(4, "zero").mkString("\n"),
        lines.updated(5, "0").mkString("\n")))
      assertEquals(GridCertificateCodec.decode(bad), None)
    intercept[IllegalArgumentException] {
      GridCertificateCodec.encode(c.copy(nonzeroCount = 0))
    }
  }
}
