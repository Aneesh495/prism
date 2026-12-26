package prism.study

/** Finite, purely mathematical tensor grid. Axis zero is the fastest index.
  * This study is independent of Prism's production dataflow and semirings.
  */
final class GridShape private (val widths: Vector[Int]) {
  val strides: Vector[Int] = widths.scanLeft(1)(_ * _).dropRight(1)
  val size: Int = widths.product

  def coordinate(index: Int): Vector[Int] = {
    require(index >= 0 && index < size, "grid index outside shape")
    widths.indices.map(i => (index / strides(i)) % widths(i)).toVector
  }

  def index(coordinate: Vector[Int]): Int = {
    require(coordinate.size == widths.size &&
      widths.indices.forall(i => coordinate(i) >= 0 && coordinate(i) < widths(i)),
      "coordinate outside shape")
    coordinate.indices.map(i => coordinate(i) * strides(i)).sum
  }
}

object GridShape {
  def apply(widths: Vector[Int]): GridShape = {
    require(widths.nonEmpty && widths.size <= 4, "one through four axes required")
    require(widths.forall(w => w >= 1 && w <= 8), "axis widths must be in 1..8")
    new GridShape(widths)
  }
}

/** Exact coefficients in product Newton basis:
  * P(x) = sum_k c(k) product_i choose(x_i,k_i).
  * Negative integer arguments use generalized binomial coefficients.
  */
final class GridInterpolation private (
    val shape: GridShape, val coefficients: Vector[BigInt]) {

  def evaluate(point: Vector[BigInt]): BigInt = {
    require(point.size == shape.widths.size, "point dimension mismatch")
    require(point.forall(_.abs <= 1000000), "evaluation point outside study bounds")
    val basis = point.indices.map(i =>
      Vector.tabulate(shape.widths(i))(k => GridInterpolation.choose(point(i), k)))
    coefficients.indices.foldLeft(BigInt(0)) { (sum, index) =>
      val order = shape.coordinate(index)
      val term = order.indices.foldLeft(coefficients(index)) { (v, axis) =>
        v * basis(axis)(order(axis))
      }
      sum + term
    }
  }

  /** Componentwise exact degree, absent for the identically zero polynomial. */
  def degrees: Option[Vector[Int]] = {
    val nonzero = coefficients.indices.filter(i => coefficients(i) != 0)
    if (nonzero.isEmpty) None
    else Some(Vector.tabulate(shape.widths.size)(axis =>
      nonzero.map(i => shape.coordinate(i)(axis)).max))
  }
}

object GridInterpolation {
  def choose(n: BigInt, k: Int): BigInt = {
    require(k >= 0 && k <= 7, "basis order outside study bounds")
    (1 to k).foldLeft(BigInt(1)) { (v, j) => v * (n - j + 1) / j }
  }

  def fromCoefficients(shape: GridShape, values: Vector[BigInt]): GridInterpolation = {
    require(values.size == shape.size, "coefficient count mismatch")
    require(values.forall(_.bitLength <= 300), "coefficient exceeds study bounds")
    new GridInterpolation(shape, values)
  }

  /** Apply the forward-difference transform along each axis separately.
    * For a line, descending in-place differences preserve earlier coefficients.
    * The tensor transform takes O(N * sum(width_i)) arithmetic operations.
    */
  def reconstruct(shape: GridShape, observations: Vector[BigInt]): GridInterpolation = {
    require(observations.size == shape.size, "observation count mismatch")
    require(observations.forall(_.bitLength <= 256), "observation exceeds study bounds")
    val work = observations.toArray
    shape.widths.indices.foreach { axis =>
      val stride = shape.strides(axis)
      val width = shape.widths(axis)
      val period = stride * width
      for {
        block <- 0 until shape.size by period
        offset <- 0 until stride
        order <- 1 until width
        j <- (width - 1) to order by -1
      } {
        val pos = block + offset + j * stride
        work(pos) = work(pos) - work(pos - stride)
      }
    }
    fromCoefficients(shape, work.toVector)
  }
}
