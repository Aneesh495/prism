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


/** Canonical detached graph state: sorted vertex and edge identities. */
final case class GraphSnapshot(vertices: Vector[Vertex], edges: Vector[Edge])

/** One atomic local graph transition. Removal and upsert sets must be disjoint. */
final case class GraphDelta(
  removeVertices: Set[Long] = Set.empty,
  removeEdges: Set[Long] = Set.empty,
  upsertVertices: Vector[Vertex] = Vector.empty,
  upsertEdges: Vector[Edge] = Vector.empty
)

object GraphSnapshot {
  def checked(vertices: Vector[Vertex], edges: Vector[Edge]): GraphSnapshot = {
    val ids = vertices.map(_.id).toSet
    require(ids.size == vertices.size, "duplicate vertex identity")
    require(edges.map(_.id).toSet.size == edges.size, "duplicate edge identity")
    require(edges.forall(e => ids(e.from) && ids(e.to)), "dangling edge endpoint")
    GraphSnapshot(vertices.sortBy(_.id), edges.sortBy(_.id))
  }

  def applyDelta(before: GraphSnapshot, delta: GraphDelta): GraphSnapshot = {
    val initial = checked(before.vertices, before.edges)
    val vs = initial.vertices.map(v => v.id -> v).toMap
    val es = initial.edges.map(e => e.id -> e).toMap
    val vu = delta.upsertVertices.map(v => v.id -> v).toMap
    val eu = delta.upsertEdges.map(e => e.id -> e).toMap
    require(vu.size == delta.upsertVertices.size && eu.size == delta.upsertEdges.size,
      "duplicate upsert identity")
    require(delta.removeVertices.subsetOf(vs.keySet) && delta.removeEdges.subsetOf(es.keySet),
      "unknown removal identity")
    require((delta.removeVertices intersect vu.keySet).isEmpty &&
      (delta.removeEdges intersect eu.keySet).isEmpty, "conflicting removal and upsert")
    val nextV = (vs -- delta.removeVertices) ++ vu
    val remainingE = (es -- delta.removeEdges).filter { case (_, e) =>
      !delta.removeVertices(e.from) && !delta.removeVertices(e.to)
    }
    val nextE = remainingE ++ eu
    checked(nextV.values.toVector, nextE.values.toVector)
  }


  /** Signed multiset changes for the existing (from, to, label) relation.
    * Parallel edges sharing one tuple retain their exact multiplicities.
    */
  def relationDelta(before: GraphSnapshot, after: GraphSnapshot): Vector[(Tuple, Long)] = {
    def counts(s: GraphSnapshot): Map[Tuple, Long] =
      checked(s.vertices, s.edges).edges.groupMapReduce(
        e => Tuple.of(e.from, e.to, e.label))(_ => 1L)(_ + _)
    val a = counts(before)
    val b = counts(after)
    (a.keySet ++ b.keySet).toVector.sorted.map { tuple =>
      tuple -> (b.getOrElse(tuple, 0L) - a.getOrElse(tuple, 0L))
    }.filter(_._2 != 0L)
  }

  def between(before: GraphSnapshot, after: GraphSnapshot): GraphDelta = {
    val a = checked(before.vertices, before.edges)
    val b = checked(after.vertices, after.edges)
    val av = a.vertices.map(v => v.id -> v).toMap
    val ae = a.edges.map(e => e.id -> e).toMap
    val bv = b.vertices.map(v => v.id -> v).toMap
    val be = b.edges.map(e => e.id -> e).toMap
    val removedVertices = av.keySet -- bv.keySet
    GraphDelta(
      removedVertices,
      ae.keySet -- be.keySet,
      b.vertices.filter(v => av.get(v.id) != Some(v)),
      b.edges.filter(e => ae.get(e.id) != Some(e) ||
        ae.get(e.id).exists(old => removedVertices(old.from) || removedVertices(old.to)))
    )
  }
}

object PropertyGraph {
  def fromSnapshot(snapshot: GraphSnapshot): PropertyGraph = {
    val canonical = GraphSnapshot.checked(snapshot.vertices, snapshot.edges)
    val graph = new PropertyGraph()
    canonical.vertices.foreach(v => graph.addVertex(v.id, v.labels, v.properties))
    canonical.edges.foreach(e => graph.addEdge(e.id, e.from, e.to, e.label, e.properties))
    graph
  }
}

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


  def snapshot(): GraphSnapshot = synchronized {
    GraphSnapshot(vertices.values.toVector.sortBy(_.id), edges.values.toVector.sortBy(_.id))
  }

  /** Validate the full target graph before changing any live index. */
  def applyDelta(delta: GraphDelta): GraphSnapshot = synchronized {
    val next = GraphSnapshot.applyDelta(snapshot(), delta)
    delta.removeEdges.toVector.sorted.foreach(removeEdge)
    delta.removeVertices.toVector.sorted.foreach(removeVertex)
    delta.upsertVertices.sortBy(_.id).foreach(v => addVertex(v.id, v.labels, v.properties))
    delta.upsertEdges.sortBy(_.id).foreach(e => addEdge(e.id, e.from, e.to, e.label, e.properties))
    next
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
