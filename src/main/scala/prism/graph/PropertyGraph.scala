package prism.graph

import prism.core.data.{Datum, Tuple}
import scala.collection.mutable

final case class Vertex(
  id: Long,
  labels: Set[String],
  properties: Map[String, Datum]
)

final case class Edge(
  id: Long,
  from: Long,
  to: Long,
  label: String,
  properties: Map[String, Datum]
)

/**
 * In-memory Property Graph with label indexing and property lookups.
 * Interoperates directly with Prism differential Datalog relations.
 */
final class PropertyGraph extends Serializable {
  private val vertices = mutable.Map[Long, Vertex]()
  private val edges = mutable.Map[Long, Edge]()
  private val outEdges = mutable.Map[Long, mutable.LinkedHashMap[Long, Edge]]()
  private val inEdges = mutable.Map[Long, mutable.LinkedHashMap[Long, Edge]]()
  private val labelIndex = mutable.Map[String, mutable.Set[Long]]()

  def addVertex(id: Long, labels: Set[String] = Set.empty, properties: Map[String, Datum] = Map.empty): Vertex = synchronized {
    val v = Vertex(id, labels, properties)
    vertices.put(id, v).foreach { old =>
      for (lbl <- old.labels -- labels) {
        labelIndex.get(lbl).foreach { ids =>
          ids -= id
          if (ids.isEmpty) labelIndex.remove(lbl)
        }
      }
    }
    outEdges.getOrElseUpdate(id, mutable.LinkedHashMap.empty[Long, Edge])
    inEdges.getOrElseUpdate(id, mutable.LinkedHashMap.empty[Long, Edge])
    for (lbl <- labels) {
      labelIndex.getOrElseUpdate(lbl, mutable.Set()) += id
    }
    v
  }

  def addEdge(id: Long, from: Long, to: Long, label: String, properties: Map[String, Datum] = Map.empty): Edge = synchronized {
    require(vertices.contains(from), s"Source vertex $from does not exist")
    require(vertices.contains(to), s"Target vertex $to does not exist")
    val e = Edge(id, from, to, label, properties)
    edges.put(id, e).foreach { old =>
      outEdges(old.from).remove(id)
      inEdges(old.to).remove(id)
    }
    outEdges.getOrElseUpdate(from, mutable.LinkedHashMap.empty[Long, Edge]).put(id, e)
    inEdges.getOrElseUpdate(to, mutable.LinkedHashMap.empty[Long, Edge]).put(id, e)
    e
  }


  /** Removes the canonical edge and both adjacency entries atomically. */
  def removeEdge(id: Long): Option[Edge] = synchronized {
    edges.remove(id).map { old =>
      outEdges(old.from).remove(id)
      inEdges(old.to).remove(id)
      old
    }
  }

  /** Cascade incident edges exactly once, including self-loops. */
  def removeVertex(id: Long): Option[Vertex] = synchronized {
    vertices.get(id).map { old =>
      val incident = (outEdges(id).keysIterator ++ inEdges(id).keysIterator).toSet
      incident.foreach(removeEdge)
      outEdges.remove(id)
      inEdges.remove(id)
      old.labels.foreach { label =>
        labelIndex.get(label).foreach { ids =>
          ids -= id
          if (ids.isEmpty) labelIndex.remove(label)
        }
      }
      vertices.remove(id)
      old
    }
  }

  def getVertex(id: Long): Option[Vertex] = synchronized { vertices.get(id) }
  def getEdge(id: Long): Option[Edge] = synchronized { edges.get(id) }

  def getOutEdges(vertexId: Long): Seq[Edge] = synchronized {
    outEdges.get(vertexId).fold(Vector.empty[Edge])(_.valuesIterator.toVector)
  }

  def getInEdges(vertexId: Long): Seq[Edge] = synchronized {
    inEdges.get(vertexId).fold(Vector.empty[Edge])(_.valuesIterator.toVector)
  }

  def findByLabel(label: String): Set[Long] = synchronized {
    labelIndex.getOrElse(label, Set.empty).toSet
  }

  def getVerticesByLabel(label: String): Set[Long] = findByLabel(label)

  def numVertices: Int = synchronized { vertices.size }
  def numEdges: Int = synchronized { edges.size }

  /**
   * Exports graph edges as relational tuples: (from, to, label).
   */
  def toRelationTuples: Seq[Tuple] = synchronized {
    edges.values.map { e =>
      Tuple.of(e.from, e.to, e.label)
    }.toSeq
  }
}
