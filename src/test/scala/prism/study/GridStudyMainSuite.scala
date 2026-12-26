package prism.study

import munit.FunSuite

class GridStudyMainSuite extends FunSuite {
  private val certificate = GridCertificateCodec.encode(GridCertificate.create(
    GridShape(Vector(4)), Vector[BigInt](0,1,2,100)))

  test("offline interface emits exact monomial form and independently checked witness") {
    // P(x)=x+97*x*(x-1)*(x-2)/6.
    assertEquals(GridStudyCommand.run(Vector("inspect"), certificate),
      Right("degree=3\ndenominator=6\nterm=1:200\nterm=2:-291\nterm=3:97"))
    assertEquals(GridStudyCommand.run(Vector("bound","1"), certificate),
      Right("fits=false\npoint=3\npredicted=3\nobserved=100"))
    assertEquals(GridStudyCommand.run(Vector("bound","3"), certificate), Right("fits=true"))
  }

  test("offline interface rejects invalid certificates and malformed bounds") {
    assert(GridStudyCommand.run(Vector("inspect"), certificate.replace("0,1,2,100", "0,1,2,101")).isLeft)
    for (a <- Vector(Vector.empty, Vector("inspect","extra"), Vector("bound"), Vector("bad"),
        Vector("bound","4"), Vector("bound","-1"), Vector("bound","0,1")))
      assert(GridStudyCommand.run(a, certificate).isLeft)
  }
  test("witness and replay interface keeps detached mathematics canonical") {
    val detached = GridStudyCommand.run(Vector("witness", "1"), certificate).toOption.get
    assertEquals(GridStudyCommand.replay(certificate, detached), Right("verified=true"))
    assert(GridStudyCommand.replay(certificate, detached.replace("100", "101")).isLeft)
    assert(GridStudyCommand.run(Vector("witness", "3"), certificate).isLeft)
  }
  test("actual main writes and replays a detached record without altering the original") {
    val dir = java.nio.file.Files.createTempDirectory("prism-grid-degree")
    val original = dir.resolve("original.cert")
    val detached = dir.resolve("degree.cert")
    try {
      java.nio.file.Files.writeString(original, certificate)
      GridStudyMain.main(Array("witness", original.toString, "1", detached.toString))
      val text = java.nio.file.Files.readString(detached)
      assertEquals(GridStudyCommand.replay(certificate, text), Right("verified=true"))
      GridStudyMain.main(Array("verify", original.toString, detached.toString))
      assertEquals(java.nio.file.Files.readString(original), certificate)
    } finally {
      java.nio.file.Files.deleteIfExists(detached)
      java.nio.file.Files.deleteIfExists(original)
      java.nio.file.Files.deleteIfExists(dir)
    }
  }
}
