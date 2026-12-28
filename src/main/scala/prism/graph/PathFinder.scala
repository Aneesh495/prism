package prism.graph

import prism.core.semiring.Tropical
import scala.collection.mutable

final case class WeightedPath(
  nodes: List[Long],
  totalWeight: Double
)

/**
 * Path finding algorithms: Dijkstra SSSP via Tropical algebra, All-Pairs Shortest Path,
 * and k-hop neighborhood traversals.
 */
object PathFinder {

  def dijkstra(graph: PropertyGraph, source: Long, weightProperty: String = "weight"): Map[Long, Double] = {
    val distances = mutable.Map[Long, Double]()
    val pq = mutable.PriorityQueue[(Double, Long)]()(Ordering.by(-_._1))

    distances.put(source, 0.0)
    pq.enqueue((0.0, source))

    val visited = mutable.Set[Long]()

    while (pq.nonEmpty) {
      val (dist, u) = pq.dequeue()
      if (!visited.contains(u)) {
        visited += u

        for (edge <- graph.getOutEdges(u)) {
          val v = edge.to
          val w = edge.properties.get(weightProperty) match {
            case Some(prism.core.data.Datum.F64(valD)) => valD
            case Some(prism.core.data.Datum.I64(valL)) => valL.toDouble
            case _ => 1.0
          }

          val alt = dist + w
          if (alt < distances.getOrElse(v, Double.PositiveInfinity)) {
            distances.put(v, alt)
            pq.enqueue((alt, v))
          }
        }
      }
    }

    distances.toMap
  }

  def kHopNeighborhood(graph: PropertyGraph, source: Long, maxHops: Int): Set[Long] = {
    val visited = mutable.Set[Long](source)
    var currentFrontier = Set[Long](source)

    var hop = 0
    while (hop < maxHops && currentFrontier.nonEmpty) {
      hop += 1
      val nextFrontier = mutable.Set[Long]()
      for (u <- currentFrontier) {
        for (edge <- graph.getOutEdges(u)) {
          val v = edge.to
          if (!visited.contains(v)) {
            visited += v
            nextFrontier += v
          }
        }
      }
      currentFrontier = nextFrontier.toSet
    }

    visited.toSet
  }

  def allPairsShortestPath(graph: PropertyGraph, numNodes: Int): Array[Array[Double]] = {
    require(numNodes >= 0, "node count must be nonnegative")
    // All edges in this API have unit cost. Build the induced adjacency once,
    // keeping Long vertex IDs in range before narrowing to array indices.
    val adjacency = Array.tabulate(numNodes) { u =>
      graph.getOutEdges(u.toLong).iterator.map(_.to)
        .filter(v => v >= 0L && v < numNodes.toLong).map(_.toInt).toArray
    }
    val dist = Array.fill(numNodes, numNodes)(Double.PositiveInfinity)
    val queue = new Array[Int](numNodes)
    for (source <- 0 until numNodes) {
      val row = dist(source)
      row(source) = 0.0
      queue(0) = source
      var front = 0
      var back = 1
      while (front < back) {
        val u = queue(front)
        front += 1
        val next = row(u) + 1.0
        val neighbors = adjacency(u)
        var k = 0
        while (k < neighbors.length) {
          val v = neighbors(k)
          if (row(v) == Double.PositiveInfinity) {
            row(v) = next
            queue(back) = v
            back += 1
          }
          k += 1
        }
      }
    }

    dist
  }

  /** Diagnostic only: does a single direct edge have a substitute path?
    * Structural reachability and weighted/hop distance are distinct.
    * No graph mutation is performed; callers must not assume edge labels
    * or additional domain semantics are preserved by substitution.
    */
  final case class EdgeAlternative(
    directWeight: Double,
    alternativeWeight: Option[Double],
    alternativeHops: Option[Int]
  ) {
    def preservesReachability: Boolean = alternativeHops.nonEmpty
    def preservesWeightedDistance: Boolean = alternativeWeight.exists(_ <= directWeight)
    def preservesHopDistance: Boolean = alternativeHops.exists(_ <= 1)
  }

  def edgeAlternative(graph: PropertyGraph, edgeId: Long,
      weightProperty: String = "weight"): EdgeAlternative = {
    val edge = graph.getEdge(edgeId).getOrElse(
      throw new IllegalArgumentException(s"Unknown edge $edgeId"))
    def weight(e: Edge): Double = {
      val w = e.properties.get(weightProperty) match {
        case Some(prism.core.data.Datum.F64(x)) => x
        case Some(prism.core.data.Datum.I64(x)) => x.toDouble
        case _ => 1.0
      }
      require(java.lang.Double.isFinite(w) && w >= 0.0,
        "Edge alternative requires finite nonnegative weights")
      w
    }

    val direct = weight(edge)
    val hops = mutable.Map.empty[Long, Int]
    val queue = mutable.Queue(edge.from)
    hops(edge.from) = 0
    while (queue.nonEmpty) {
      val u = queue.dequeue()
      for (e <- graph.getOutEdges(u) if e.id != edgeId) {
        // Validate the entire reachable reduced domain before claiming a
        // nonnegative shortest-path certificate.
        weight(e)
        if (!hops.contains(e.to)) {
          hops(e.to) = hops(u) + 1
          queue.enqueue(e.to)
        }
      }
    }

    val costs = mutable.Map(edge.from -> 0.0)
    val pq = mutable.PriorityQueue[(Double, Long)]()(Ordering.by(-_._1))
    pq.enqueue((0.0, edge.from))
    while (pq.nonEmpty) {
      val (distance, u) = pq.dequeue()
      if (distance == costs(u)) {
        for (e <- graph.getOutEdges(u) if e.id != edgeId) {
          val next = distance + weight(e)
          if (next < costs.getOrElse(e.to, Double.PositiveInfinity)) {
            costs(e.to) = next
            pq.enqueue((next, e.to))
          }
        }
      }
    }
    EdgeAlternative(direct, costs.get(edge.to), hops.get(edge.to))
  }

}
