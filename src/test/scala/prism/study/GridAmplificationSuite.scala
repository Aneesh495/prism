package prism.study

import munit.FunSuite

class GridAmplificationSuite extends FunSuite {
  private def f(n: Int, d: Int = 1): GridFraction = GridFraction.of(BigInt(n), BigInt(d))
  private def abs(x: GridFraction): GridFraction = GridFraction.of(x.numerator.abs, x.denominator)
  private def greater(a: GridFraction, b: GridFraction): Boolean =
    a.numerator * b.denominator > b.numerator * a.denominator

  test("184 rational points, 996 cardinal weights and 16894 literal sign perturbations agree") {
    var points = 0
    var weights = 0
    var signs = 0
    val maxima = Vector(f(1), f(1), f(5,4), f(13,8), f(139,64), f(383,128),
      f(139985,32768), f(862781,131072))
    for (w <- 1 to 8) {
      val shape = GridShape(Vector(w))
      val impulse = Vector.tabulate(w) { i =>
        GridPowerPolynomial.convert(GridInterpolation.reconstruct(shape,
          Vector.tabulate(w)(j => BigInt(if (i == j) 1 else 0))))
      }
      var best = f(0)
      for (q <- -4 to 4*w) {
        val at = Vector(f(q,4))
        val cardinal = GridAmplification.axisWeights(w, at.head)
        val independent = impulse.map(_.evaluate(at))
        assertEquals(cardinal, independent)
        assertEquals(cardinal.foldLeft(f(0))(_ + _), f(1))
        val gain = GridAmplification.gain(shape, at)
        var brute = f(0)
        for (mask <- 0 until (1 << w)) {
          val value = abs(independent.indices.foldLeft(f(0)) { (v,i) =>
            v + independent(i) * f(if ((mask & (1 << i)) != 0) 1 else -1)
          })
          if (greater(value, brute)) brute = value
          signs += 1
        }
        assertEquals(gain, brute)
        if (q >= 0 && q <= 4*(w-1) && greater(gain,best)) best = gain
        points += 1
        weights += w
      }
      assertEquals(best,maxima(w-1))
      assertEquals(GridAmplification.gain(shape,Vector(f(-1))),f((1 << w)-1))
    }
    assertEquals((points,weights,signs),(184,996,16894))
  }

  test("tensor product gain is attained by an independently reconstructed sign witness") {
    val shape = GridShape(Vector(8,8))
    val at = Vector(f(1,4), f(1,4))
    val gain = GridAmplification.gain(shape,at)
    assertEquals(gain,GridFraction.of(BigInt("744391053961"),BigInt("17179869184")))
    val observations = GridAmplification.worstSigns(shape,at)
    assert(observations.forall(v => v.abs == 1))
    assertEquals(GridPowerPolynomial.convert(GridInterpolation.reconstruct(shape,observations))
      .evaluate(at),gain)
    val four = GridAmplification.gain(GridShape(Vector(8,8,8,8)),Vector.fill(4)(f(1,4)))
    assertEquals(four,GridFraction.of(BigInt("554118041217168413789521"),
      BigInt("295147905179352825856")))
    assertEquals(GridAmplification.gain(shape,Vector(f(3),f(6))),f(1))
    intercept[IllegalArgumentException] { GridAmplification.axisWeights(9, f(0)) }
    intercept[IllegalArgumentException] { GridAmplification.gain(shape,Vector(f(0))) }
  }
}
