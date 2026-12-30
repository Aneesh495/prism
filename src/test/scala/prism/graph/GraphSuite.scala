package prism.graph

import munit.FunSuite
import prism.core.data.Datum

class GraphSuite extends FunSuite {

  test("PropertyGraph supports vertices, edges, and label indices") {
    val graph = new PropertyGraph()
    val v1 = graph.addVertex(1L, Set("User", "Admin"), Map("name" -> Datum.Str("Alice")))
    val v2 = graph.addVertex(2L, Set("User"), Map("name" -> Datum.Str("Bob")))
    val v3 = graph.addVertex(3L, Set("Server"), Map("host" -> Datum.Str("prod-1")))

    val e1 = graph.addEdge(10L, 1L, 2L, "KNOWS", Map("weight" -> Datum.F64(1.5)))
    val e2 = graph.addEdge(11L, 2L, 3L, "CONNECTS_TO", Map("weight" -> Datum.F64(3.0)))

    assertEquals(graph.getVertex(1L), Some(v1))
    assertEquals(graph.getVertex(99L), None)
    assertEquals(graph.getEdge(10L), Some(e1))

    val users = graph.getVerticesByLabel("User")
    assertEquals(users, Set(1L, 2L))

    val v1Out = graph.getOutEdges(1L)
    assertEquals(v1Out.map(_.to), List(2L))

    val v3In = graph.getInEdges(3L)
    assertEquals(v3In.map(_.from), List(2L))
  }

  test("PathFinder computes Dijkstra shortest paths on weighted graphs") {
    val graph = new PropertyGraph()
    // Nodes 1 to 4
    for (i <- 1L to 4L) {
      graph.addVertex(i)
    }

    // Edges: 1->2 (w=1.0), 2->4 (w=2.0) [path 1-2-4 total 3.0]
    // 1->3 (w=4.0), 3->4 (w=1.0) [path 1-3-4 total 5.0]
    graph.addEdge(101L, 1L, 2L, "LINK", Map("weight" -> Datum.F64(1.0)))
    graph.addEdge(102L, 2L, 4L, "LINK", Map("weight" -> Datum.F64(2.0)))
    graph.addEdge(103L, 1L, 3L, "LINK", Map("weight" -> Datum.F64(4.0)))
    graph.addEdge(104L, 3L, 4L, "LINK", Map("weight" -> Datum.F64(1.0)))

    val dists = PathFinder.dijkstra(graph, 1L)
    assertEquals(dists(1L), 0.0)
    assertEquals(dists(2L), 1.0)
    assertEquals(dists(3L), 4.0)
    assertEquals(dists(4L), 3.0)
  }

  test("CommunityDetection groups connected clusters via label propagation") {
    val graph = new PropertyGraph()
    // Cluster A: 1, 2, 3
    for (i <- 1L to 6L) graph.addVertex(i)

    // Complete triangle 1-2-3
    graph.addEdge(1L, 1L, 2L, "E")
    graph.addEdge(2L, 2L, 1L, "E")
    graph.addEdge(3L, 2L, 3L, "E")
    graph.addEdge(4L, 3L, 2L, "E")
    graph.addEdge(5L, 3L, 1L, "E")
    graph.addEdge(6L, 1L, 3L, "E")

    // Complete triangle 4-5-6
    graph.addEdge(7L, 4L, 5L, "E")
    graph.addEdge(8L, 5L, 4L, "E")
    graph.addEdge(9L, 5L, 6L, "E")
    graph.addEdge(10L, 6L, 5L, "E")
    graph.addEdge(11L, 6L, 4L, "E")
    graph.addEdge(12L, 4L, 6L, "E")

    // Single weak bridge between 3 and 4
    graph.addEdge(13L, 3L, 4L, "E")
    graph.addEdge(14L, 4L, 3L, "E")

    val communities = CommunityDetection.detectCommunities(graph, 1L to 6L, maxIterations = 25)
    // 1, 2, 3 should belong to the same community
    assertEquals(communities(1L), communities(2L))
    assertEquals(communities(2L), communities(3L))

    // 4, 5, 6 should belong to the same community
    assertEquals(communities(4L), communities(5L))
    assertEquals(communities(5L), communities(6L))
  }

  test("GraphPattern compiles multi-step graph path into Datalog rule") {
    val step1 = PathStep(
      fromNode = NodePattern("u", Some("Person")),
      edge = EdgePattern(Some("e1"), Some("FRIEND")),
      toNode = NodePattern("v")
    )
    val step2 = PathStep(
      fromNode = NodePattern("v"),
      edge = EdgePattern(Some("e2"), Some("FRIEND")),
      toNode = NodePattern("w", Some("Person"))
    )

    val rule = GraphPattern.compilePath("friendOfFriend", List(step1, step2))
    assertEquals(rule.head.predicate, "friendOfFriend")
    assertEquals(rule.head.terms.length, 2)
    assert(rule.body.exists {
      case prism.datalog.ast.PositiveAtom("FRIEND", _) => true
      case _ => false
    })
  }

  test("edge alternatives distinguish reachability, weighted distance, and hop distance") {
    val g = new PropertyGraph()
    for (i <- 1L to 4L) g.addVertex(i)
    def edge(id: Long, a: Long, b: Long, w: Double): Unit = {
      g.addEdge(id, a, b, "LINK", Map("weight" -> Datum.F64(w)))
      ()
    }
    edge(1, 1, 2, 2.0)
    edge(2, 2, 3, 3.0)
    edge(3, 1, 3, 1.0)
    edge(4, 3, 4, 1.0)
    val original = PathFinder.dijkstra(g, 1)
    val shortcut = PathFinder.edgeAlternative(g, 3)
    assertEquals(shortcut.alternativeWeight, Some(5.0))
    assertEquals(shortcut.alternativeHops, Some(2))
    assert(shortcut.preservesReachability)
    assert(!shortcut.preservesWeightedDistance && !shortcut.preservesHopDistance)
    assert(!PathFinder.edgeAlternative(g, 4).preservesReachability)
    assertEquals(PathFinder.dijkstra(g, 1), original)
    edge(5, 1, 3, 9.0)
    val expensive = PathFinder.edgeAlternative(g, 5)
    assert(expensive.preservesWeightedDistance && expensive.preservesHopDistance)
    intercept[IllegalArgumentException](PathFinder.edgeAlternative(g, 999))
    edge(6, 2, 4, -1.0)
    intercept[IllegalArgumentException](PathFinder.edgeAlternative(g, 3))
  }

  test("edge alternative agrees with enumerated paths in 100 seeded forward DAGs") {
    val rng = new scala.util.Random(2035)
    for (_ <- 0 until 100) {
      val n = 4 + rng.nextInt(4)
      val graph = new PropertyGraph()
      for (i <- 0 until n) graph.addVertex(i.toLong)
      val edges = (for {
        a <- 0 until n
        b <- (a + 1) until n
        if rng.nextBoolean()
      } yield (a.toLong, b.toLong, 1 + rng.nextInt(9))).zipWithIndex
      for (((a, b, w), id) <- edges)
        graph.addEdge(id.toLong, a, b, "LINK", Map("weight" -> Datum.I64(w.toLong)))
      for (((a, b, w), excluded) <- edges) {
        def enumerate(u: Long, cost: Double, hops: Int): Seq[(Double, Int)] =
          if (u == b) Seq((cost, hops))
          else edges.filter { case ((from, _, _), id) => from == u && id != excluded }
            .flatMap { case ((_, to, weight), _) => enumerate(to, cost + weight, hops + 1) }
        val paths = enumerate(a, 0.0, 0)
        val observed = PathFinder.edgeAlternative(graph, excluded.toLong)
        assertEquals(observed.alternativeWeight, paths.map(_._1).minOption)
        assertEquals(observed.alternativeHops, paths.map(_._2).minOption)
      }
    }
  }

  test("unit-cost all-pairs sparse traversal agrees with literal Floyd-Warshall") {
    def previous(g: PropertyGraph, n: Int): Array[Array[Double]] = {
      val d = Array.fill(n, n)(Double.PositiveInfinity)
      for (i <- 0 until n) d(i)(i) = 0.0
      for (i <- 0 until n; edge <- g.getOutEdges(i.toLong)) {
        val v = edge.to
        if (v >= 0L && v < n.toLong) d(i)(v.toInt) = math.min(d(i)(v.toInt), 1.0)
      }
      for (k <- 0 until n; i <- 0 until n; j <- 0 until n)
        if (d(i)(k) + d(k)(j) < d(i)(j)) d(i)(j) = d(i)(k) + d(k)(j)
      d
    }
    val rng = new scala.util.Random(1735)
    for (trial <- 0 until 64) {
      val n = trial % 18
      val g = new PropertyGraph()
      for (i <- 0 until n) g.addVertex(i.toLong)
      var id = 0L
      for (i <- 0 until n; j <- 0 until n if rng.nextInt(5) == 0) {
        g.addEdge(id, i.toLong, j.toLong, "LINK")
        id += 1
      }
      assertEquals(PathFinder.allPairsShortestPath(g, n).map(_.toList).toList,
        previous(g, n).map(_.toList).toList)
    }
    val n = 256
    val g = new PropertyGraph()
    for (i <- 0 until n) g.addVertex(i.toLong)
    for (i <- 0 until n) {
      val next = (i / 8) * 8 + (i + 1) % 8
      g.addEdge(i.toLong, i.toLong, next.toLong, "LINK")
    }
    val before = System.nanoTime()
    val old = previous(g, n)
    val middle = System.nanoTime()
    val current = PathFinder.allPairsShortestPath(g, n)
    val after = System.nanoTime()
    assertEquals(current.map(_.toList).toList, old.map(_.toList).toList)
    assertEquals(current.map(_.count(java.lang.Double.isFinite)).sum, 2048)
    g.addVertex(4294967296L)
    g.addVertex(-1L)
    g.addEdge(1000L, 7L, 4294967296L, "LINK")
    g.addEdge(1001L, 7L, -1L, "LINK")
    assertEquals(PathFinder.allPairsShortestPath(g, n).map(_.toList).toList,
      current.map(_.toList).toList)
    println(s"APSP sparse clusters: ${n.toLong*n*n} Floyd candidate cells, 2048 reachable-edge visits, old_ms=${(middle-before)/1e6}, new_ms=${(after-middle)/1e6}")
  }

  test("vertex replacement removes stale labels and preserves incident edges") {
    val g = new PropertyGraph()
    g.addVertex(1L, Set("old", "shared"))
    g.addVertex(2L, Set("other"))
    g.addEdge(9L, 1L, 2L, "E")
    val previous = g.getVerticesByLabel("old")
    g.addVertex(1L, Set("new", "shared"), Map("x" -> Datum.I64(7L)))
    assertEquals(previous, Set(1L))
    assertEquals(g.getVerticesByLabel("old"), Set.empty[Long])
    assertEquals(g.getVerticesByLabel("new"), Set(1L))
    assertEquals(g.getVerticesByLabel("shared"), Set(1L))
    assertEquals(g.getOutEdges(1L).map(_.id), Seq(9L))
    assertEquals(g.numVertices, 2)
  }

  test("edge replacement updates both adjacency indexes and relation export exactly once") {
    val g = new PropertyGraph()
    (1L to 4L).foreach(i => g.addVertex(i))
    g.addEdge(9L, 1L, 2L, "old")
    val snapshot = g.getOutEdges(1L)
    val replaced = g.addEdge(9L, 3L, 4L, "new", Map("weight" -> Datum.I64(5L)))
    assertEquals(snapshot.map(_.to), Seq(2L))
    assertEquals(g.getOutEdges(1L), Seq.empty[Edge])
    assertEquals(g.getInEdges(2L), Seq.empty[Edge])
    assertEquals(g.getOutEdges(3L), Seq(replaced))
    assertEquals(g.getInEdges(4L), Seq(replaced))
    assertEquals(g.getEdge(9L), Some(replaced))
    assertEquals(g.numEdges, 1)
    assertEquals(g.toRelationTuples.toSet, Set(prism.core.data.Tuple.of(3L, 4L, "new")))
    assertEquals(PathFinder.kHopNeighborhood(g, 1L, 2), Set(1L))
    val again = g.addEdge(9L, 3L, 3L, "self")
    assertEquals(g.getOutEdges(3L), Seq(again))
    assertEquals(g.getInEdges(3L), Seq(again))
    assertEquals(g.getInEdges(4L), Seq.empty[Edge])
    intercept[IllegalArgumentException](g.addEdge(9L, 3L, 999L, "invalid"))
    assertEquals(g.getEdge(9L), Some(again))
  }

  test("indexed mutation and cascade deletion match an independent canonical model") {
    val g = new PropertyGraph()
    val rnd = new scala.util.Random(20301230)
    val ids = Vector(-5L, 0L, 1L, 2L, 3L, 4294967296L)
    val labels = Vector("A", "B", "C")
    var vs = Map.empty[Long, Vertex]
    var es = Map.empty[Long, Edge]
    var comparisons = 0
    for (step <- 0 until 512) {
      val a = ids(rnd.nextInt(ids.size))
      val b = ids(rnd.nextInt(ids.size))
      val id = rnd.nextInt(15).toLong
      rnd.nextInt(4) match {
        case 0 =>
          val ls = labels.filter(_ => rnd.nextBoolean()).toSet
          val v = Vertex(a, ls, Map("step" -> Datum.I64(step.toLong)))
          assertEquals(g.addVertex(a, ls, v.properties), v)
          vs = vs.updated(a, v)
        case 1 =>
          if (vs.contains(a) && vs.contains(b)) {
            val e = Edge(id, a, b, "E", Map("step" -> Datum.I64(step.toLong)))
            assertEquals(g.addEdge(id, a, b, e.label, e.properties), e)
            es = es.updated(id, e)
          } else {
            intercept[IllegalArgumentException](g.addEdge(id, a, b, "E"))
          }
        case 2 =>
          assertEquals(g.removeEdge(id), es.get(id))
          es = es - id
        case _ =>
          assertEquals(g.removeVertex(a), vs.get(a))
          vs = vs - a
          es = es.filter { case (_, e) => e.from != a && e.to != a }
      }
      assertEquals(g.numVertices, vs.size)
      assertEquals(g.numEdges, es.size)
      assertEquals(g.toRelationTuples.groupMapReduce(identity)(_ => 1)(_ + _),
        es.values.toVector.map(e => prism.core.data.Tuple.of(e.from, e.to, e.label))
          .groupMapReduce(identity)(_ => 1)(_ + _))
      for (v <- ids) {
        assertEquals(g.getVertex(v), vs.get(v))
        assertEquals(g.getOutEdges(v).sortBy(_.id), es.values.filter(_.from == v).toVector.sortBy(_.id))
        assertEquals(g.getInEdges(v).sortBy(_.id), es.values.filter(_.to == v).toVector.sortBy(_.id))
        comparisons += 3
      }
      for (l <- labels) {
        assertEquals(g.findByLabel(l), vs.values.filter(_.labels(l)).map(_.id).toSet)
        comparisons += 1
      }
      for (e <- 0L until 15L) {
        assertEquals(g.getEdge(e), es.get(e))
        comparisons += 1
      }
    }
    assertEquals(comparisons, 18432)
  }

  test("cascade deletion preserves parallel edges outside the vertex and stable old snapshots") {
    val g = new PropertyGraph()
    (0L to 3L).foreach(i => g.addVertex(i, Set("v")))
    g.addEdge(1L, 0L, 1L, "E")
    g.addEdge(2L, 1L, 0L, "E")
    g.addEdge(3L, 1L, 1L, "E")
    g.addEdge(4L, 2L, 3L, "E")
    g.addEdge(5L, 2L, 3L, "E")
    val old = g.getOutEdges(1L)
    assert(g.removeVertex(1L).nonEmpty)
    assertEquals(old.map(_.id), Seq(2L, 3L))
    assertEquals(g.numEdges, 2)
    assertEquals(g.getOutEdges(2L).map(_.id), Seq(4L, 5L))
    assertEquals(g.findByLabel("v"), Set(0L, 2L, 3L))
    assertEquals(g.removeVertex(1L), None)
    assertEquals(g.removeEdge(3L), None)
    assertEquals(PathFinder.kHopNeighborhood(g, 0L, 2), Set(0L))
  }

  test("canonical graph snapshot and delta roundtrip preserve graph data and indexed queries") {
    val rng = new scala.util.Random(4381L)
    val universe = (-2L to 4L).toVector
    def sample(): GraphSnapshot = {
      val ids = universe.filter(_ => rng.nextBoolean())
      val vertices = ids.map(i => Vertex(i, Set(if (rng.nextBoolean()) "A" else "B"),
        Map("v" -> Datum.I64(rng.nextInt(3).toLong))))
      val edges = (0L until 12L).filter(_ => ids.nonEmpty && rng.nextBoolean()).map { id =>
        Edge(id, ids(rng.nextInt(ids.size)), ids(rng.nextInt(ids.size)), "E",
          Map("weight" -> Datum.I64(rng.nextInt(5).toLong)))
      }.toVector
      GraphSnapshot(vertices.reverse, edges.reverse)
    }
    for (_ <- 0 until 200) {
      val a = sample()
      val b = sample()
      val graph = PropertyGraph.fromSnapshot(a)
      val expected = GraphSnapshot.checked(b.vertices, b.edges)
      val d = GraphSnapshot.between(a, b)
      assertEquals(GraphSnapshot.applyDelta(a, d), expected)
      assertEquals(graph.applyDelta(d), expected)
      assertEquals(graph.snapshot(), expected)
      assertEquals(PropertyGraph.fromSnapshot(graph.snapshot()).snapshot(), expected)
      for (id <- universe) {
        assertEquals(graph.getOutEdges(id).sortBy(_.id), expected.edges.filter(_.from == id))
        assertEquals(graph.getInEdges(id).sortBy(_.id), expected.edges.filter(_.to == id))
      }
      val back = GraphSnapshot.between(b, a)
      assertEquals(graph.applyDelta(back), GraphSnapshot.checked(a.vertices, a.edges))
      assertEquals(graph.snapshot(), GraphSnapshot.checked(a.vertices, a.edges))
    }
  }

  test("invalid snapshots and rejected deltas never partially mutate the graph") {
    val g = new PropertyGraph()
    val v = g.addVertex(1L, Set("A"))
    val e = g.addEdge(1L, 1L, 1L, "E")
    val before = g.snapshot()
    intercept[IllegalArgumentException](PropertyGraph.fromSnapshot(GraphSnapshot(Vector(v, v), Vector(e))))
    intercept[IllegalArgumentException](PropertyGraph.fromSnapshot(GraphSnapshot(Vector(v), Vector(e, e))))
    intercept[IllegalArgumentException](PropertyGraph.fromSnapshot(GraphSnapshot(Vector.empty, Vector(e))))
    val invalid = Vector(
      GraphDelta(removeVertices = Set(99L)),
      GraphDelta(removeEdges = Set(99L)),
      GraphDelta(removeVertices = Set(1L), upsertVertices = Vector(v)),
      GraphDelta(removeEdges = Set(1L), upsertEdges = Vector(e)),
      GraphDelta(upsertVertices = Vector(v, v)),
      GraphDelta(upsertEdges = Vector(e, e)),
      GraphDelta(removeVertices = Set(1L), upsertEdges = Vector(e.copy(id = 2L))),
      GraphDelta(upsertVertices = Vector(v.copy(id = 2L)), upsertEdges = Vector(e.copy(to = 99L)))
    )
    for (d <- invalid) {
      intercept[IllegalArgumentException](g.applyDelta(d))
      assertEquals(g.snapshot(), before)
      assertEquals(g.getOutEdges(1L), Seq(e))
      assertEquals(g.findByLabel("A"), Set(1L))
    }
  }

  test("property graph signed relation deltas drive the native Datalog engine without stale multiplicities") {
    import prism.core.data.Tuple
    import prism.datalog.ast.Fact
    import prism.datalog.compiler.Compiler
    import prism.datalog.parser.Parser
    val rng = new scala.util.Random(8120L)
    val nodes = (1L to 5L).toVector
    val g = new PropertyGraph()
    nodes.foreach(i => g.addVertex(i))
    val program = Parser.parse("link(X, Y, L) :- edge(X, Y, L).")
      .copy(facts = List(Fact("edge", List(Datum.I64(0L), Datum.I64(0L), Datum.Str("seed")), 0L)))
    val compiled = Compiler.compile(program)
    compiled.run()
    assertEquals(compiled.query("link"), Set.empty[Tuple])
    var before = g.snapshot()
    var expectedCounts = Map.empty[Tuple, Long]
    for (_ <- 0 until 160) {
      val id = rng.nextInt(18).toLong
      if (rng.nextBoolean()) {
        val from = nodes(rng.nextInt(nodes.size))
        val to = nodes(rng.nextInt(nodes.size))
        g.addEdge(id, from, to, if (rng.nextBoolean()) "A" else "B")
      } else g.removeEdge(id)
      val after = g.snapshot()
      val literal = after.edges.groupMapReduce(e => Tuple.of(e.from, e.to, e.label))(_ => 1L)(_ + _)
      val changes = GraphSnapshot.relationDelta(before, after)
      for ((tuple, weight) <- changes) {
        val next = expectedCounts.getOrElse(tuple, 0L) + weight
        assert(next >= 0L)
        expectedCounts = if (next == 0L) expectedCounts - tuple else expectedCounts.updated(tuple, next)
        if (weight > 0L) compiled.insertFact("edge", tuple, weight)
        else compiled.retractFact("edge", tuple, -weight)
      }
      assertEquals(expectedCounts, literal)
      assertEquals(compiled.query("link"), literal.keySet)
      before = after
    }
    // Explicit parallel edges: deleting the first of two must not erase the fact.
    val a = g.snapshot()
    g.addEdge(100L, 1L, 2L, "parallel")
    g.addEdge(101L, 1L, 2L, "parallel")
    val b = g.snapshot()
    assertEquals(GraphSnapshot.relationDelta(a, b), Vector(Tuple.of(1L, 2L, "parallel") -> 2L))
    g.removeEdge(100L)
    val d = g.snapshot()
    assertEquals(GraphSnapshot.relationDelta(b, d), Vector(Tuple.of(1L, 2L, "parallel") -> -1L))
  }


  test("community votes preserve literal asynchronous multigraph label propagation") {
    def literal(g: PropertyGraph, nodes: Seq[Long], cap: Int): (Map[Long, Long], Int, Long) = {
      var labels = nodes.map(n => n -> n).toMap
      var sweeps = 0
      var visits = 0L
      var changed = true
      while (changed && sweeps < cap) {
        sweeps += 1
        changed = false
        for (node <- nodes) {
          val neighbors = g.getOutEdges(node).map(_.to) ++ g.getInEdges(node).map(_.from)
          visits += neighbors.size
          val votes = neighbors.flatMap(labels.get).groupBy(identity)
          if (votes.nonEmpty) {
            val selected = votes.toVector.sortBy { case (label, v) => (-v.size, label) }.head._1
            if (selected != labels(node)) {
              labels = labels.updated(node, selected)
              changed = true
            }
          }
        }
      }
      (labels, sweeps, visits)
    }
    val rng = new scala.util.Random(2035L)
    val ids = Vector(Long.MinValue, -5L, 0L, 1L, 2L, 5L, Long.MaxValue)
    for (_ <- 0 until 256) {
      val g = new PropertyGraph()
      ids.foreach(g.addVertex(_))
      for (edge <- 0 until rng.nextInt(100))
        g.addEdge(edge.toLong, ids(rng.nextInt(ids.size)), ids(rng.nextInt(ids.size)), "E")
      val selected = rng.shuffle(ids).filter(_ => rng.nextBoolean())
      val nodes = if (selected.nonEmpty && rng.nextBoolean()) selected :+ selected.head else selected
      for (cap <- Seq(0, 1, 2, 8)) {
        val (expected, sweeps, _) = literal(g, nodes, cap)
        val actual = CommunityDetection.propagate(g, nodes, cap)
        assertEquals(actual.labels, expected)
        assertEquals(actual.sweeps, sweeps)
        assertEquals(CommunityDetection.detectCommunities(g, nodes, cap), expected)
      }
    }

    val g = new PropertyGraph()
    val n = 64
    (0 until n).foreach(i => g.addVertex(i.toLong))
    for (i <- 0 until n - 1; k <- 0 until 64)
      g.addEdge((i * 64 + k).toLong, i.toLong, (i + 1).toLong, "E")
    val nodes = (0 until n).reverse.map(_.toLong)
    val (expected, sweeps, literalVisits) = literal(g, nodes, 20)
    val actual = CommunityDetection.propagate(g, nodes, 20)
    assertEquals(actual.labels, expected)
    assertEquals(actual.sweeps, sweeps)
    assertEquals((literalVisits, actual.snapshotIncidences, actual.neighborVotes),
      (161280L, 8064L, 2520L))
    println(s"Multigraph LPA: $literalVisits literal incidence visits, ${actual.snapshotIncidences} snapshot incidences, ${actual.neighborVotes} grouped votes")
  }

}
