package prism.datalog.optimizer

final class HistogramSuite extends munit.FunSuite {
  test("finite endpoints spanning the full double range stay usable") {
    val hi = Double.MaxValue
    val histogram = new EquiWidthHistogram(-hi, hi, 4)
    histogram.add(-0.75 * hi)
    histogram.add(0.75 * hi)
    assertEquals(histogram.total, 2L)
    assertEqualsDouble(histogram.estimateSelectivityLessOrEqual(0.0), 0.5, 1e-12)
    assertEquals(histogram.estimateSelectivityLessOrEqual(hi), 1.0)
  }

  test("a subnormal span still yields a finite estimate") {
    val hi = java.lang.Double.MIN_VALUE
    val histogram = new EquiWidthHistogram(0.0, hi, 4)
    histogram.add(0.0)
    histogram.add(hi)
    assertEquals(histogram.total, 2L)
    assertEquals(histogram.estimateSelectivityLessOrEqual(0.0), 0.0)
    assertEquals(histogram.estimateSelectivityLessOrEqual(hi), 1.0)
  }

  test("closed ranges retain exact mass for a point histogram") {
    val empty = new EquiWidthHistogram(50.0, 50.0, 4)
    assertEquals(empty.estimateSelectivityRange(50.0, 50.0), 0.0)
    empty.add(50.0)
    empty.add(50.0)
    assertEquals(empty.estimateSelectivityRange(50.0, 50.0), 1.0)
    assertEquals(empty.estimateSelectivityRange(50.0, 51.0), 1.0)
    assertEquals(empty.estimateSelectivityRange(49.0, 50.0), 1.0)
    assertEquals(empty.estimateSelectivityRange(51.0, 50.0), 0.0)
    assertEquals(empty.estimateSelectivityRange(51.0, 52.0), 0.0)
    assertEquals(empty.estimateSelectivityRange(48.0, 49.0), 0.0)
  }

  test("normal buckets and point intervals keep their existing behavior") {
    val histogram = new EquiWidthHistogram(0.0, 100.0, 2)
    List(10.0, 30.0, 60.0, 80.0).foreach(histogram.add)
    assertEqualsDouble(histogram.estimateSelectivityLessOrEqual(25.0), 0.25, 1e-12)
    assertEqualsDouble(histogram.estimateSelectivityLessOrEqual(75.0), 0.75, 1e-12)
    val point = new EquiWidthHistogram(50.0, 50.0, 4)
    point.add(50.0)
    assertEquals(point.estimateSelectivityLessOrEqual(49.0), 0.0)
    assertEquals(point.estimateSelectivityLessOrEqual(50.0), 1.0)
  }
}
