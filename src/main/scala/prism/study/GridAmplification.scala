package prism.study

/** Pointwise exact amplification for bounded tensor interpolation.
  * If every observation changes by at most one, the maximum absolute
  * interpolant change is the sum of absolute cardinal weights. This is a
  * pointwise statement, not a maximum over a continuous domain.
  */
object GridAmplification {
  private def absolute(v: GridFraction): GridFraction =
    GridFraction.of(v.numerator.abs, v.denominator)

  def axisWeights(width: Int, at: GridFraction): Vector[GridFraction] = {
    require(width >= 1 && width <= 8, "axis width outside study bounds")
    require(at.numerator.bitLength <= 256 && at.denominator.bitLength <= 256,
      "point exceeds rational study bounds")
    Vector.tabulate(width) { i =>
      (0 until width).filter(_ != i).foldLeft(GridFraction.of(1)) { (weight, j) =>
        weight * GridFraction.of(at.numerator - at.denominator * j,
          at.denominator * (i - j))
      }
    }
  }

  private def axes(shape: GridShape, at: Vector[GridFraction]): Vector[Vector[GridFraction]] = {
    require(at.size == shape.widths.size, "point dimension mismatch")
    shape.widths.indices.map(i => axisWeights(shape.widths(i), at(i))).toVector
  }

  /** Tensor separation avoids enumerating all grid entries merely to compute gain. */
  def gain(shape: GridShape, at: Vector[GridFraction]): GridFraction =
    axes(shape, at).foldLeft(GridFraction.of(1)) { (total, weights) =>
      total * weights.map(absolute).foldLeft(GridFraction.of(0))(_ + _)
    }

  /** A literal +/-1 observation perturbation attaining the pointwise gain. */
  def worstSigns(shape: GridShape, at: Vector[GridFraction]): Vector[BigInt] = {
    val weights = axes(shape, at)
    Vector.tabulate(shape.size) { index =>
      val coordinate = shape.coordinate(index)
      val sign = coordinate.indices.foldLeft(1) { (s, axis) =>
        s * weights(axis)(coordinate(axis)).numerator.signum
      }
      BigInt(if (sign < 0) -1 else 1)
    }
  }
}
