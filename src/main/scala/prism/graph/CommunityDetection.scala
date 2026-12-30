package prism.graph

import scala.collection.mutable

/**
 * Community detection via Label Propagation Algorithm (LPA).
 * Groups graph vertices into densely connected clusters.
 */
object CommunityDetection {

  def detectCommunities(
    graph: PropertyGraph,
    nodes: Seq[Long],
    maxIterations: Int = 20
  ): Map[Long, Long] =
    propagate(graph, nodes, maxIterations).labels

  private[graph] final case class Propagation(
    labels: Map[Long, Long],
    sweeps: Int,
    snapshotIncidences: Long,
    neighborVotes: Long
  )

  /** A stable induced multigraph snapshot. Parallel edges and both
    * incidences of a self-loop retain their original vote multiplicity.
    * The caller's order (including repeated nodes) remains asynchronous.
    */
  private[graph] def propagate(
    graph: PropertyGraph,
    nodes: Seq[Long],
    maxIterations: Int
  ): Propagation = {
    val order = nodes.toVector
    val labels = mutable.Map.from(order.map(node => node -> node))
    if (maxIterations <= 0)
      return Propagation(labels.toMap, 0, 0L, 0L)

    var incidences = 0L
    val adjacency = graph.synchronized {
      labels.keysIterator.map { node =>
        val counts = mutable.Map.empty[Long, Long]
        val neighbors = graph.getOutEdges(node).iterator.map(_.to) ++
          graph.getInEdges(node).iterator.map(_.from)
        neighbors.foreach { neighbor =>
          incidences += 1L
          if (labels.contains(neighbor))
            counts(neighbor) = counts.getOrElse(neighbor, 0L) + 1L
        }
        node -> counts.toVector
      }.toMap
    }

    var iter = 0
    var changed = true
    var votes = 0L
    while (changed && iter < maxIterations) {
      iter += 1
      changed = false
      for (node <- order) {
        val freq = mutable.Map.empty[Long, Long]
        for ((neighbor, multiplicity) <- adjacency(node)) {
          votes += 1L
          val label = labels(neighbor)
          freq(label) = freq.getOrElse(label, 0L) + multiplicity
        }
        if (freq.nonEmpty) {
          // Resolve ties in one pass without allocating a second map.
          var dominantLabel = node
          var maxCount = 0L
          for ((label, count) <- freq) {
            if (count > maxCount || (count == maxCount && label < dominantLabel)) {
              maxCount = count
              dominantLabel = label
            }
          }
          if (labels(node) != dominantLabel) {
            labels(node) = dominantLabel
            changed = true
          }
        }
      }
    }
    Propagation(labels.toMap, iter, incidences, votes)
  }
}
