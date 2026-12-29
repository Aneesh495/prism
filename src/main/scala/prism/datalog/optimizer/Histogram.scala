package prism.datalog.optimizer

/**
 * Equi-width histogram for numeric column selectivity and frequency estimation.
 */
final class EquiWidthHistogram(
  val minVal: Double,
  val maxVal: Double,
  val numBuckets: Int
) extends Serializable {
  require(java.lang.Double.isFinite(minVal) && java.lang.Double.isFinite(maxVal), "Histogram endpoints must be finite")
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
  // Pair adjacent buckets. The odd bucket prefix needs only the preceding even count;
  // the Fenwick tree represents only complete pairs, halving its storage and removing
  // the even-index update without increasing the number of prefix terms.
  private val prefix = new Array[Long](numBuckets / 2)
  private var totalCount: Long = 0L

  def add(value: Double): Unit = {
    if (value >= minVal && value <= maxVal) {
      val idx = if (value == maxVal) numBuckets - 1 else math.min(numBuckets - 1, math.max(0, bucketPosition(value).toInt))
      counts(idx) += 1
      var i = idx >>> 1
      while (i < prefix.length) {
        prefix(i) += 1
        i = i | (i + 1)
      }
      totalCount += 1
    }
  }

  def total: Long = totalCount

  private def countBefore(bucket: Int): Long = {
    var count = 0L
    var end = bucket >>> 1
    if ((bucket & 1) != 0) count += counts(bucket - 1)
    while (end > 0) {
      count += prefix(end - 1)
      end = end & (end - 1)
    }
    count
  }

  /**
   * Estimates fraction of rows satisfying value <= upper.
   */
  def estimateSelectivityLessOrEqual(upper: Double): Double = {
    require(!upper.isNaN, "Histogram predicate cannot be NaN")
    if (totalCount == 0L || upper < minVal) 0.0
    else if (upper >= maxVal) 1.0
    else {
      val position = bucketPosition(upper)
      val targetBucket = math.min(numBuckets - 1, math.max(0, position.toInt))
      var sum = countBefore(targetBucket).toDouble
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
    require(!lower.isNaN && !upper.isNaN, "Histogram predicate cannot be NaN")
    if (totalCount == 0L || lower > upper) return 0.0
    // A point histogram is an exact atom, not a continuous bucket.
    if (minVal == maxVal) return if (lower <= minVal && minVal <= upper) 1.0 else 0.0
    if (upper < minVal || lower > maxVal) return 0.0
    val lo = if (lower <= minVal) 0.0 else bucketPosition(lower)
    val hi = if (upper >= maxVal) numBuckets.toDouble else bucketPosition(upper)
    val loBucket = math.min(numBuckets - 1, math.max(0, lo.toInt))
    val hiBucket = math.min(numBuckets - 1, math.max(0, hi.toInt))
    val loFraction = math.min(1.0, math.max(0.0, lo - loBucket))
    val hiFraction = math.min(1.0, math.max(0.0, hi - hiBucket))

    // Integrate only the overlapping bucket mass. Subtract exact integer
    // prefixes for complete buckets before normalizing; subtracting two
    // rounded CDFs near one can otherwise erase small but positive ranges.
    val mass =
      if (loBucket == hiBucket) counts(loBucket) * math.max(0.0, hiFraction - loFraction)
      else {
        val full = countBefore(hiBucket) - countBefore(loBucket + 1)
        counts(loBucket) * (1.0 - loFraction) + full.toDouble + counts(hiBucket) * hiFraction
      }
    math.min(1.0, math.max(0.0, mass / totalCount.toDouble))
  }
}
