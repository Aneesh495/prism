package prism.study

/** A detached finite mathematical witness. No production inputs are read. */
case class GridCertificate(
    widths: Vector[Int],
    observations: Vector[BigInt],
    coefficients: Vector[BigInt],
    degrees: Option[Vector[Int]],
    nonzeroCount: Int
)

object GridCertificate {
  def create(shape: GridShape, observations: Vector[BigInt]): GridCertificate = {
    val p = GridInterpolation.reconstruct(shape, observations)
    GridCertificate(shape.widths, observations, p.coefficients, p.degrees,
      p.coefficients.count(_ != 0))
  }

  /** Independent finite forward-difference formula, not the in-place tensor
    * algorithm. For each k, enumerate j <= k with alternating binomial weights.
    * The product of triangular axis sizes bounds the total leaf visits.
    */
  def verify(certificate: GridCertificate): Boolean = {
    val c = certificate
    if (c.widths.isEmpty || c.widths.size > 4 ||
        !c.widths.forall(w => w >= 1 && w <= 8)) return false
    val size = c.widths.product
    if (c.observations.size != size || c.coefficients.size != size ||
        !c.observations.forall(_.bitLength <= 256) ||
        !c.coefficients.forall(_.bitLength <= 300)) return false

    val strides = c.widths.scanLeft(1)(_ * _).dropRight(1)
    // Small exact Pascal rows; built by addition instead of the primary
    // generalized-binomial recurrence.
    val rows = Vector.iterate(Vector(BigInt(1)), 8) { row =>
      (BigInt(0) +: row).zip(row :+ BigInt(0)).map { case (a, b) => a + b }
    }
    var nonzero = 0
    val expectedDegrees = Array.fill(c.widths.size)(0)
    var index = 0
    while (index < size) {
      val k = c.widths.indices.map(a => (index / strides(a)) % c.widths(a)).toVector
      def coefficient(axis: Int, flat: Int, weight: BigInt): BigInt = {
        if (axis == k.size) weight * c.observations(flat)
        else {
          (0 to k(axis)).foldLeft(BigInt(0)) { (sum, j) =>
            val unsigned = weight * rows(k(axis))(j)
            val signed = if ((k(axis) - j) % 2 == 0) unsigned else -unsigned
            sum + coefficient(axis + 1, flat + j * strides(axis), signed)
          }
        }
      }
      val expected = coefficient(0, 0, BigInt(1))
      if (expected != c.coefficients(index)) return false
      if (expected != 0) {
        nonzero += 1
        k.indices.foreach(a => expectedDegrees(a) = math.max(expectedDegrees(a), k(a)))
      }
      index += 1
    }
    val degrees = if (nonzero == 0) None else Some(expectedDegrees.toVector)
    nonzero == c.nonzeroCount && degrees == c.degrees
  }
}
