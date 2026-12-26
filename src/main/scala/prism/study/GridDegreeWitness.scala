package prism.study

/** A held-out point refuting a componentwise degree bound on a finite grid.
  * The bound defines a unique prefix interpolation problem. A differing
  * held-out value rules out every polynomial satisfying the claimed bounds.
  */
final case class GridDegreeWitness(bounds: Vector[Int], point: Vector[Int],
    predicted: BigInt, observed: BigInt)

object GridDegreeWitness {
  private def valid(shape: GridShape, observations: Vector[BigInt], bounds: Vector[Int]): Boolean =
    observations.size == shape.size && observations.forall(_.bitLength <= 256) &&
      bounds.size == shape.widths.size &&
      bounds.indices.forall(i => bounds(i) >= 0 && bounds(i) < shape.widths(i))

  private def prefix(shape: GridShape, observations: Vector[BigInt], bounds: Vector[Int]): (GridShape, Vector[BigInt]) = {
    val train = GridShape(bounds.map(_ + 1))
    (train, Vector.tabulate(train.size)(i => observations(shape.index(train.coordinate(i)))))
  }

  def find(shape: GridShape, observations: Vector[BigInt], bounds: Vector[Int]): Option[GridDegreeWitness] = {
    require(valid(shape, observations, bounds), "invalid degree study")
    val entire = GridInterpolation.reconstruct(shape, observations)
    if (entire.degrees.forall(d => d.indices.forall(i => d(i) <= bounds(i)))) return None
    val (trainingShape, values) = prefix(shape, observations, bounds)
    val training = GridInterpolation.reconstruct(trainingShape, values)
    val heldOut = observations.indices.iterator.filter { index =>
      val at = shape.coordinate(index)
      at.indices.exists(i => at(i) > bounds(i))
    }
    heldOut.map { index =>
      val point = shape.coordinate(index)
      GridDegreeWitness(bounds, point, training.evaluate(point.map(BigInt(_))), observations(index))
    }.find(w => w.predicted != w.observed)
  }

  /** Independent tensor Lagrange replay, not the producer's Newton transform.
    * The full supplied finite observation grid binds both the prefix and
    * held-out observation. No extrapolation claim beyond this grid is made.
    */
  def verify(shape: GridShape, observations: Vector[BigInt], witness: GridDegreeWitness): Boolean = {
    val bounds = witness.bounds
    val point = witness.point
    if (!valid(shape, observations, bounds) ||
        point.size != shape.widths.size ||
        !point.indices.forall(i => point(i) >= 0 && point(i) < shape.widths(i)) ||
        !point.indices.exists(i => point(i) > bounds(i)) ||
        witness.observed != observations(shape.index(point)) ||
        witness.predicted == witness.observed) return false
    val (train, values) = prefix(shape, observations, bounds)
    val weights = point.indices.map { axis =>
      Vector.tabulate(train.widths(axis)) { j =>
        (0 until train.widths(axis)).filter(_ != j).foldLeft(GridFraction.of(1)) { (v, m) =>
          v * GridFraction.of(BigInt(point(axis) - m), BigInt(j - m))
        }
      }
    }
    val expected = values.indices.foldLeft(GridFraction.of(0)) { (sum, i) =>
      val coordinate = train.coordinate(i)
      val contribution = coordinate.indices.foldLeft(GridFraction.of(values(i))) { (v, axis) =>
        v * weights(axis)(coordinate(axis))
      }
      sum + contribution
    }
    expected == GridFraction.of(witness.predicted)
  }
}
