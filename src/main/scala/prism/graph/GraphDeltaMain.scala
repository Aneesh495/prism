package prism.graph

import java.nio.file.{Files, Path}
import prism.core.data.{Datum, Tuple}
import prism.datalog.ast.Fact
import prism.datalog.compiler.Compiler
import prism.datalog.parser.Parser
import scala.util.control.NonFatal

/** Bounded, local, synthetic property-graph transition replay. */
object GraphDeltaMain {
  private val MaxBytes = 65536
  private val MaxCommands = 512
  private val MaxCommits = 128

  private def id(text: String): Long =
    text.toLongOption.getOrElse(throw new IllegalArgumentException("invalid numeric identity"))

  private def label(text: String): String = {
    require(text.matches("[A-Za-z0-9_]{1,24}"), "invalid label")
    text
  }

  private def tupleJson(t: Tuple, count: Long): String =
    s"""[${t(0).asLong},${t(1).asLong},"${t(2).asString}",$count]"""

  /** All output is retained until the complete input has been accepted. */
  def replay(text: String): Vector[String] = {
    require(text.getBytes(java.nio.charset.StandardCharsets.UTF_8).length <= MaxBytes,
      "graph transaction file too large")
    val graph = new PropertyGraph()
    val program = Parser.parse("link(X, Y, L) :- edge(X, Y, L).")
      .copy(facts = List(Fact("edge",
        List(Datum.I64(0L), Datum.I64(0L), Datum.Str("seed")), 0L)))
    val compiled = Compiler.compile(program)
    compiled.run()
    var before = graph.snapshot()
    val records = Vector.newBuilder[String]
    var commands = 0
    var commits = 0
    var vu = Vector.empty[Vertex]
    var eu = Vector.empty[Edge]
    var vr = Vector.empty[Long]
    var er = Vector.empty[Long]

    def hasChanges: Boolean = vu.nonEmpty || eu.nonEmpty || vr.nonEmpty || er.nonEmpty

    def commit(): Unit = {
      require(hasChanges, "empty transaction")
      require(commits < MaxCommits, "too many transactions")
      require(vr.distinct.size == vr.size && er.distinct.size == er.size, "duplicate removal")
      val next = graph.applyDelta(GraphDelta(vr.toSet, er.toSet, vu, eu))
      val changes = GraphSnapshot.relationDelta(before, next)
      for ((tuple, weight) <- changes) {
        if (weight > 0L) compiled.insertFact("edge", tuple, weight)
        else compiled.retractFact("edge", tuple, -weight)
      }
      val counts = graph.toRelationTuples.groupMapReduce(identity)(_ => 1L)(_ + _)
      require(next == graph.snapshot(), "indexed snapshot mismatch")
      require(compiled.query("link") == counts.keySet, "differential relation mismatch")
      val vertices = next.vertices.map(v => s"""[${v.id},"${v.labels.head}"]""").mkString("[", ",", "]")
      val edges = next.edges.map(e => s"""[${e.id},${e.from},${e.to},"${e.label}"]""").mkString("[", ",", "]")
      val relations = counts.toVector.sortBy(_._1).map((t, w) => tupleJson(t, w)).mkString("[", ",", "]")
      val delta = changes.map((t, w) => tupleJson(t, w)).mkString("[", ",", "]")
      commits += 1
      records += s"""{"step":$commits,"vertices":$vertices,"edges":$edges,"relations":$relations,"delta":$delta}"""
      before = next
      vu = Vector.empty
      eu = Vector.empty
      vr = Vector.empty
      er = Vector.empty
    }

    for (line <- text.linesIterator.map(_.trim) if line.nonEmpty && !line.startsWith("#")) {
      commands += 1
      require(commands <= MaxCommands, "too many commands")
      line.split("\\s+").toList match {
        case "V" :: v :: name :: Nil => vu :+= Vertex(id(v), Set(label(name)), Map.empty)
        case "E" :: e :: a :: b :: name :: Nil => eu :+= Edge(id(e), id(a), id(b), label(name), Map.empty)
        case "DV" :: v :: Nil => vr :+= id(v)
        case "DE" :: e :: Nil => er :+= id(e)
        case "COMMIT" :: Nil => commit()
        case _ => throw new IllegalArgumentException("invalid graph command")
      }
    }
    require(!hasChanges && commits > 0, "missing final commit or empty input")
    records.result()
  }

  def main(args: Array[String]): Unit = {
    try {
      require(args.length == 1, "usage: GraphDeltaMain TRANSACTION_FILE")
      val path = Path.of(args(0))
      require(Files.isRegularFile(path) && Files.size(path) <= MaxBytes, "invalid graph command file")
      replay(Files.readString(path)).foreach(println)
    } catch {
      case NonFatal(error) =>
        System.err.println("graph replay rejected: " + error.getMessage)
        System.exit(2)
    }
  }
}
