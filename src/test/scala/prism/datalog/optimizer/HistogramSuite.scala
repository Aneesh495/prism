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
  test("interleaved histogram updates preserve literal prefix and range estimates") {
    val random = new scala.util.Random(1817L)
    for (buckets <- List(1, 2, 3, 7, 16, 31, 64, 257)) {
      val histogram = new EquiWidthHistogram(0.0, buckets.toDouble, buckets)
      val counts = Array.fill[Long](buckets)(0L)
      var total = 0L
      def literal(upper: Double): Double = {
        if (total == 0 || upper < 0.0) 0.0
        else if (upper >= buckets) 1.0
        else {
          val position = upper / buckets.toDouble * buckets
          val index = position.toInt
          var sum = 0.0
          var i = 0
          while (i < index) { sum += counts(i); i += 1 }
          (sum + counts(index) * (position - index)) / total
        }
      }
      for (step <- 0 until 2048) {
        val v = random.nextInt(buckets + 2) - 1 + 0.25
        if (step % 3 == 0) {
          histogram.add(v)
          if (v >= 0 && v <= buckets) {
            counts((v / buckets * buckets).toInt) += 1L
            total += 1L
          }
        } else {
          val w = random.nextInt(buckets + 2) - 1 + 0.75
          assertEquals(histogram.estimateSelectivityLessOrEqual(v), literal(v))
          val (lo, hi) = (math.min(v, w), math.max(v, w))
          assertEquals(histogram.estimateSelectivityRange(lo, hi), math.max(0.0, literal(hi) - literal(lo)))
        }
      }
      assertEquals(histogram.total, total)
    }
  }

  test("query-heavy histogram workload matches literal scan with paired timings") {
    val n = 32768
    val histogram = new EquiWidthHistogram(0.0, n.toDouble, n)
    val counts = Array.fill[Long](n)(0L)
    for (i <- 0 until n) {
      val repeats = i % 4 + 1
      for (_ <- 0 until repeats) histogram.add(i.toDouble + 0.25)
      counts(i) = repeats.toLong
    }
    val total = counts.sum.toDouble
    val queries = Array.tabulate(4096)(i => ((i * 7919) % n).toDouble + 0.5)
    def baseline(): Array[Double] = queries.map { q =>
      val pos = q/n*n
      val index = pos.toInt
      var i = 0
      var sum = 0.0
      while (i < index) { sum += counts(i); i += 1 }
      (sum + counts(index) * (pos - index))/total
    }
    def fast(): Array[Double] = queries.map(histogram.estimateSelectivityLessOrEqual)
    val old = Array.fill[Double](3)(0.0)
    val updated = Array.fill[Double](3)(0.0)
    for (rep <- 0 until 3) {
      def timed(f: () => Array[Double]): (Array[Double], Double) = {
        val start = System.nanoTime()
        val result = f()
        (result, (System.nanoTime() - start) / 1e6)
      }
      val (a, b) = if (rep % 2 == 0) {
        val x = timed(() => baseline()); val y = timed(() => fast()); (x, y)
      } else {
        val y = timed(() => fast()); val x = timed(() => baseline()); (x, y)
      }
      assert(a._1.sameElements(b._1))
      old(rep) = a._2; updated(rep) = b._2
    }
    println(f"Histogram query-heavy workload: 4096 identical estimates; paired scan ${old.sorted.apply(1)}%.3f -> Fenwick ${updated.sorted.apply(1)}%.3f ms (update cost excluded)")
  }
}
