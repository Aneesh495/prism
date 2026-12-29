package prism.datalog.optimizer

final class HistogramSuite extends munit.FunSuite {
  test("invalid histogram endpoints and NaN predicates are rejected without losing infinite query sentinels") {
    intercept[IllegalArgumentException] { new EquiWidthHistogram(Double.NegativeInfinity, 1.0, 4) }
    intercept[IllegalArgumentException] { new EquiWidthHistogram(0.0, Double.PositiveInfinity, 4) }
    val histogram = new EquiWidthHistogram(-1.0, 1.0, 4)
    histogram.add(0.25)
    intercept[IllegalArgumentException] { histogram.estimateSelectivityLessOrEqual(Double.NaN) }
    intercept[IllegalArgumentException] { histogram.estimateSelectivityRange(Double.NaN, 1.0) }
    intercept[IllegalArgumentException] { histogram.estimateSelectivityRange(-1.0, Double.NaN) }
    assertEquals(histogram.estimateSelectivityLessOrEqual(Double.NegativeInfinity), 0.0)
    assertEquals(histogram.estimateSelectivityLessOrEqual(Double.PositiveInfinity), 1.0)
  }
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
  test("narrow range estimates retain probability beside a nearly full CDF") {
    val histogram = new EquiWidthHistogram(0.0, 1.0, 4)
    for (_ <- 0 until 1023) histogram.add(0.125)
    histogram.add(0.875)
    val lower = 0.875
    val upper = java.lang.Math.nextUp(lower)
    // Last bucket has one observation and width 1/4. Compute its
    // continuous mass directly, not by subtracting two rounded CDFs.
    val expected = (upper - lower) * 4.0 / 1024.0
    assert(expected > 0.0)
    assertEquals(histogram.estimateSelectivityLessOrEqual(upper),
      histogram.estimateSelectivityLessOrEqual(lower))
    assertEquals(histogram.estimateSelectivityRange(lower, upper), expected)
    // A boundary-straddling interval contains tails of adjacent buckets.
    val two = new EquiWidthHistogram(0.0, 1.0, 4)
    for (_ <- 0 until 1022) two.add(0.125)
    two.add(0.625)
    two.add(0.875)
    val lo = java.lang.Math.nextDown(0.75)
    val hi = java.lang.Math.nextUp(0.75)
    assertEquals(two.estimateSelectivityRange(lo, hi), (hi - lo) * 4.0 / 1024.0)
    assertEquals(two.estimateSelectivityRange(-1.0, 2.0), 1.0)
    assertEquals(two.estimateSelectivityRange(1.1, 2.0), 0.0)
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
          // Independent literal integral over each bucket, avoiding the
          // same cumulative-probability subtraction as the old algorithm.
          val left = math.max(0.0, lo / buckets.toDouble * buckets)
          val right = math.min(buckets.toDouble, hi / buckets.toDouble * buckets)
          val integral = counts.indices.map { i =>
            counts(i).toDouble * math.max(0.0, math.min(right, i + 1.0) - math.max(left, i.toDouble))
          }.sum
          val expected = if (total == 0L) 0.0 else integral / total.toDouble
          assertEqualsDouble(histogram.estimateSelectivityRange(lo, hi), expected, 1e-14)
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
  test("paired Fenwick storage preserves full mixed-workload input and query parity") {
    val n = 32769
    val random = new scala.util.Random(68271L)
    val values = Array.fill(48000)(random.nextInt(n).toDouble + 0.25)
    val queries = Array.fill(48000)(random.nextInt(n).toDouble + 0.5)
    // Exact previous implementation, including bounds, interpolation and totals.
    def baseline(stride: Int): Array[Double] = {
      val histogram = new PreviousHistogram(0.0, n.toDouble, n)
      val out = new Array[Double](values.length / stride)
      for (i <- values.indices) {
        histogram.add(values(i))
        if (i % stride == stride - 1) out(i / stride) = histogram.estimateSelectivityLessOrEqual(queries(i))
      }
      assertEquals(histogram.total, values.length.toLong)
      out
    }
    def paired(stride: Int): Array[Double] = {
      val histogram = new EquiWidthHistogram(0.0, n.toDouble, n)
      val out = new Array[Double](values.length / stride)
      for (i <- values.indices) {
        histogram.add(values(i))
        if (i % stride == stride - 1) out(i / stride) = histogram.estimateSelectivityLessOrEqual(queries(i))
      }
      assertEquals(histogram.total, values.length.toLong)
      out
    }
    for (stride <- List(1, 8, 64)) {
      def timed(f: () => Array[Double]): (Array[Double], Double) = {
        val start = System.nanoTime()
        val out = f()
        (out, (System.nanoTime() - start) / 1e6)
      }
      assert(baseline(stride).sameElements(paired(stride)))
      val old = Array.ofDim[Double](5)
      val fresh = Array.ofDim[Double](5)
      for (rep <- 0 until 5) {
        val (a, b) = if (rep % 2 == 0) {
          val x = timed(() => baseline(stride)); val y = timed(() => paired(stride)); (x, y)
        } else {
          val y = timed(() => paired(stride)); val x = timed(() => baseline(stride)); (x, y)
        }
        assert(a._1.sameElements(b._1))
        old(rep) = a._2
        fresh(rep) = b._2
      }
      println(f"Histogram mixed stride ${stride}: 48000 updates, ${values.length / stride} identical queries; paired ${old.sorted.apply(2)}%.3f -> ${fresh.sorted.apply(2)}%.3f ms")
    }
  }
}

/**
 * Equi-width histogram for numeric column selectivity and frequency estimation.
 */
private final class PreviousHistogram(
  val minVal: Double,
  val maxVal: Double,
  val numBuckets: Int
) extends Serializable {
  require(maxVal >= minVal, "maxVal must be >= minVal")
  require(numBuckets > 0, "numBuckets must be > 0")

  private val span = maxVal - minVal
  private def bucketPosition(value: Double): Double = {
    // Normalize before dividing into buckets; a bucket width can underflow.
    val distance = if (span.isPosInfinity) value * 0.5 - minVal * 0.5 else value - minVal
    val width = if (span.isPosInfinity) maxVal * 0.5 - minVal * 0.5 else span
    distance / width * numBuckets
  }
  private val counts = new Array[Long](numBuckets)
  // Zero-based Fenwick tree: exact disjoint prefix sums, updated on each observation.
  private val prefix = new Array[Long](numBuckets)
  private var totalCount: Long = 0L

  def add(value: Double): Unit = {
    if (value >= minVal && value <= maxVal) {
      val idx = if (value == maxVal) numBuckets - 1 else math.min(numBuckets - 1, math.max(0, bucketPosition(value).toInt))
      counts(idx) += 1
      var i = idx
      while (i < numBuckets) {
        prefix(i) += 1
        i = i | (i + 1)
      }
      totalCount += 1
    }
  }

  def total: Long = totalCount

  /**
   * Estimates fraction of rows satisfying value <= upper.
   */
  def estimateSelectivityLessOrEqual(upper: Double): Double = {
    if (totalCount == 0L || upper < minVal) 0.0
    else if (upper >= maxVal) 1.0
    else {
      val position = bucketPosition(upper)
      val targetBucket = math.min(numBuckets - 1, math.max(0, position.toInt))
      var countBefore = 0L
      var end = targetBucket
      while (end > 0) {
        countBefore += prefix(end - 1)
        end = end & (end - 1)
      }
      var sum = countBefore.toDouble
      // Interpolate inside target bucket
      val fractionInBucket = position - targetBucket
      sum += counts(targetBucket) * math.min(1.0, math.max(0.0, fractionInBucket))
      sum / totalCount.toDouble
    }
  }

  /**
   * Estimates fraction of rows satisfying lower <= value <= upper.
   */
  def estimateSelectivityRange(lower: Double, upper: Double): Double = {
    if (totalCount == 0L || lower > upper) return 0.0
    // A point histogram is an exact atom, not a continuous bucket.
    if (minVal == maxVal) return if (lower <= minVal && minVal <= upper) 1.0 else 0.0
    val selUpper = estimateSelectivityLessOrEqual(upper)
    val selLower = estimateSelectivityLessOrEqual(lower)
    math.max(0.0, selUpper - selLower)
  }
}
