package prism.examples

import java.nio.file.{Files, Path}
import prism.core.data.Tuple
import prism.datalog.compiler.Compiler
import prism.datalog.parser.Parser

/** A fixed abstract graph. No real network, coordinates or external targets. */
object PagesGraphLab {
  val mandatory = (1L, 2L)
  val optional = Vector((2L, 3L), (3L, 4L), (4L, 5L), (1L, 4L), (2L, 5L))
  val nodes = (1L to 5L).toVector
  val rules =
    """tc(X, Y) :- edge(X, Y).
      |tc(X, Y) :- tc(X, Z), edge(Z, Y).
      |""".stripMargin

  def edges(mask: Int): Vector[(Long, Long)] = {
    require(mask >= 0 && mask < (1 << optional.length))
    Vector(mandatory) ++ optional.zipWithIndex.collect {
      case (edge, index) if (mask & (1 << index)) != 0 => edge
    }
  }

  def oracle(mask: Int): Set[(Long, Long)] = {
    val reach = Array.ofDim[Boolean](nodes.size, nodes.size)
    for ((a, b) <- edges(mask)) reach((a - 1).toInt)((b - 1).toInt) = true
    for (k <- nodes.indices; i <- nodes.indices; j <- nodes.indices) {
      reach(i)(j) = reach(i)(j) || (reach(i)(k) && reach(k)(j))
    }
    (for (i <- nodes.indices; j <- nodes.indices if reach(i)(j)) yield
      (nodes(i), nodes(j))).toSet
  }

  /** Enumerate the full finite graph space via single-edge Gray-code transitions. */
  def capture(): Vector[(Int, Set[(Long, Long)])] = {
    val initial = s"edge(${mandatory._1}, ${mandatory._2}).\n" + rules
    val compiled = Compiler.compile(Parser.parse(initial))
    compiled.run()
    var previous = 0
    (0 until (1 << optional.length)).map { index =>
      val mask = index ^ (index >> 1)
      val change = mask ^ previous
      if (change != 0) {
        require(Integer.bitCount(change) == 1)
        val bit = Integer.numberOfTrailingZeros(change)
        val (a, b) = optional(bit)
        if ((mask & change) != 0) compiled.insertFact("edge", Tuple.of(a, b))
        else compiled.retractFact("edge", Tuple.of(a, b))
      }
      val actual = compiled.query("tc")
      val pairs = (for (a <- nodes; b <- nodes if actual.contains(Tuple.of(a, b))) yield (a, b)).toSet
      require(pairs.size == actual.size && pairs == oracle(mask), s"native closure mismatch for mask $mask")
      previous = mask
      mask -> pairs
    }.toVector
  }

  private def pairJson(pair: (Long, Long)): String = s"[${pair._1},${pair._2}]"
  private def pairArray(pairs: Iterable[(Long, Long)]): String =
    pairs.toVector.sorted.map(pairJson).mkString("[", ",", "]")

  def main(args: Array[String]): Unit = {
    require(args.length == 2 && args(1).matches("[0-9a-f]{40}"))
    val captures = capture().sortBy(_._1).map { case (mask, pairs) =>
      s"""{"mask":$mask,"edges":${pairArray(edges(mask))},"reachable":${pairArray(pairs)}}"""
    }.mkString("[", ",", "]")
    val json = s"""{"source_commit":"${args(1)}","mandatory":${pairJson(mandatory)},"optional":${optional.map(pairJson).mkString("[", ",", "]")},"states":$captures}"""
    Files.writeString(Path.of(args(0)), json + "\n")
  }
}
