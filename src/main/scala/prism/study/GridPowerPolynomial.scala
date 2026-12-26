package prism.study

/** Reduced exact fraction for the standalone finite polynomial study. */
final case class GridFraction(numerator: BigInt, denominator: BigInt) {
  require(denominator > 0 && numerator.gcd(denominator) == 1, "fraction must be canonical")
  def +(other: GridFraction): GridFraction =
    GridFraction.of(numerator * other.denominator + other.numerator * denominator,
      denominator * other.denominator)
  def *(other: GridFraction): GridFraction =
    GridFraction.of(numerator * other.numerator, denominator * other.denominator)
  def pow(order: Int): GridFraction = {
    require(order >= 0 && order <= 7, "power outside grid bounds")
    GridFraction.of(numerator.pow(order), denominator.pow(order))
  }
}

object GridFraction {
  def of(n: BigInt, d: BigInt = BigInt(1)): GridFraction = {
    require(d != 0, "zero denominator")
    val divisor = n.gcd(d)
    val sign = if (d.signum < 0) -1 else 1
    GridFraction(n * sign / divisor, d.abs / divisor)
  }
}

/** Exact tensor monomial coefficients with one positive reduced denominator.
  * Independent from the runtime dataflow; no floating-point approximations.
  */
final class GridPowerPolynomial private (
    val shape: GridShape, val numerators: Vector[BigInt], val denominator: BigInt) {
  def coefficient(order: Vector[Int]): GridFraction =
    GridFraction.of(numerators(shape.index(order)), denominator)

  def degrees: Option[Vector[Int]] = {
    val terms = numerators.indices.filter(i => numerators(i) != 0)
    if (terms.isEmpty) None
    else Some(shape.widths.indices.map(axis => terms.map(i => shape.coordinate(i)(axis)).max).toVector)
  }

  def evaluate(point: Vector[GridFraction]): GridFraction = {
    require(point.size == shape.widths.size, "point dimension mismatch")
    require(point.forall(p => p.numerator.bitLength <= 256 && p.denominator.bitLength <= 256),
      "point exceeds rational study bounds")
    val powers = point.indices.map(i => Vector.tabulate(shape.widths(i))(point(i).pow))
    numerators.indices.filter(i => numerators(i) != 0).foldLeft(GridFraction.of(0)) { (sum, index) =>
      val order = shape.coordinate(index)
      val term = order.indices.foldLeft(GridFraction.of(numerators(index), denominator)) {
        (value, axis) => value * powers(axis)(order(axis))
      }
      sum + term
    }
  }

  /** Mixed partial derivatives, preserving exact normalization and original shape. */
  def derivative(orders: Vector[Int]): GridPowerPolynomial = {
    require(orders.size == shape.widths.size && orders.forall(k => k >= 0 && k <= 32),
      "derivative orders outside study bounds")
    val output = Array.fill(shape.size)(BigInt(0))
    numerators.indices.foreach { index =>
      val exponent = shape.coordinate(index)
      if (orders.indices.forall(i => orders(i) <= exponent(i))) {
        val target = exponent.indices.map(i => exponent(i) - orders(i)).toVector
        val multiplier = exponent.indices.foldLeft(BigInt(1)) { (acc, i) =>
          (0 until orders(i)).foldLeft(acc)((v, j) => v * (exponent(i) - j))
        }
        output(shape.index(target)) = numerators(index) * multiplier
      }
    }
    GridPowerPolynomial.normalized(shape, output.toVector, denominator)
  }
}

object GridPowerPolynomial {
  private def factorial(n: Int): BigInt = (1 to n).foldLeft(BigInt(1))(_ * _)

  private def normalized(shape: GridShape, values: Vector[BigInt], denominator: BigInt): GridPowerPolynomial = {
    val divisor = values.foldLeft(denominator)((g, n) => g.gcd(n))
    new GridPowerPolynomial(shape, values.map(_ / divisor), denominator / divisor)
  }

  /** Apply one triangular integer change of basis at a time.
    * Each axis uses (width-1)! to clear all binomial denominators.
    * Complexity O(N * sum(width_i)); unlike direct Cartesian expansion,
    * no term needs to enumerate every combination of its lower powers.
    */
  def convert(source: GridInterpolation): GridPowerPolynomial = {
    val shape = source.shape
    var work = source.coefficients
    var denominator = BigInt(1)
    shape.widths.indices.foreach { axis =>
      val width = shape.widths(axis)
      val scale = factorial(width - 1)
      val rows = Vector.tabulate(width) { order =>
        val falling = (0 until order).foldLeft(Vector(BigInt(1))) { (p, root) =>
          Vector.tabulate(p.size + 1) { i =>
            p.lift(i - 1).getOrElse(BigInt(0)) - root * p.lift(i).getOrElse(BigInt(0))
          }
        }
        falling.map(_ * (scale / factorial(order)))
      }
      val next = Array.fill(shape.size)(BigInt(0))
      val stride = shape.strides(axis)
      val period = stride * width
      for {
        block <- 0 until shape.size by period
        offset <- 0 until stride
        order <- 0 until width
        exponent <- 0 to order
      } {
        val from = block + offset + order * stride
        val to = block + offset + exponent * stride
        next(to) += work(from) * rows(order)(exponent)
      }
      denominator *= scale
      work = next.toVector
    }
    normalized(shape, work, denominator)
  }
}
