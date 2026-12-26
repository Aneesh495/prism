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
}
