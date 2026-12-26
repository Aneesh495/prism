package prism.study

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardOpenOption}
import scala.util.control.NonFatal

/** Offline interface to a verified canonical finite-grid certificate. */
object GridStudyCommand {
  def run(args: Vector[String], text: String): Either[String, String] = {
    if (args.isEmpty || (args.head == "inspect" && args.size != 1) ||
        (Set("bound", "witness").contains(args.head) && args.size != 2) ||
        !Set("inspect", "bound", "witness").contains(args.head))
      return Left("expected inspect, bound or witness <comma-separated-orders>")
    GridCertificateCodec.decode(text) match {
      case None => Left("invalid finite-grid certificate")
      case Some(c) =>
        val shape = GridShape(c.widths)
        if (args.head == "inspect") {
          val polynomial = GridPowerPolynomial.convert(GridInterpolation.fromCoefficients(shape, c.coefficients))
          val heading = Vector("degree=" + polynomial.degrees.map(_.mkString(",")).getOrElse("zero"),
            "denominator=" + polynomial.denominator)
          val terms = polynomial.numerators.indices.filter(i => polynomial.numerators(i) != 0).map { i =>
            "term=" + shape.coordinate(i).mkString(",") + ":" + polynomial.numerators(i)
          }
          Right((heading ++ terms).mkString("\n"))
        } else {
          val fields = args(1).split(",", -1).toVector
          if (fields.size != shape.widths.size || !fields.forall(_.matches("[0-7]")))
            return Left("invalid degree bounds")
          val bounds = fields.map(_.toInt)
          if (!bounds.indices.forall(i => bounds(i) < shape.widths(i))) return Left("degree bound outside grid")
          GridDegreeWitness.find(shape, c.observations, bounds) match {
            case None => if (args.head == "witness") Left("degree bound fits; no refutation") else Right("fits=true")
            case Some(w) =>
              if (!GridDegreeWitness.verify(shape, c.observations, w)) Left("internal witness mismatch")
              else if (args.head == "witness") Right(GridDegreeWitnessCodec.encode(c, w))
              else Right(Vector("fits=false", "point=" + w.point.mkString(","),
                "predicted=" + w.predicted, "observed=" + w.observed).mkString("\n"))
          }
        }
    }
  }

  def replay(original: String, detached: String): Either[String, String] =
    GridDegreeWitnessCodec.decode(original, detached) match {
      case Some(_) => Right("verified=true")
      case None => Left("invalid detached degree refutation")
    }
}

object GridStudyMain {
  private def read(path: Path, limit: Int): String = {
    require(Files.isRegularFile(path) && Files.size(path) <= limit, "expected bounded certificate file")
    val reader = Files.newBufferedReader(path, StandardCharsets.UTF_8)
    val buffer = new Array[Char](8192)
    val text = new StringBuilder
    try {
      var n = reader.read(buffer)
      while (n >= 0 && text.length <= limit) {
        text.append(new String(buffer, 0, n))
        n = reader.read(buffer)
      }
    } finally reader.close()
    require(text.length <= limit, "certificate too large")
    text.toString
  }

  def main(args: Array[String]): Unit = {
    val result = try {
      args.toVector match {
        case Vector("inspect", file) =>
          GridStudyCommand.run(Vector("inspect"), read(Path.of(file), 1000000))
        case Vector("bound", file, orders) =>
          GridStudyCommand.run(Vector("bound", orders), read(Path.of(file), 1000000))
        case Vector("witness", file, orders, output) =>
          GridStudyCommand.run(Vector("witness", orders), read(Path.of(file), 1000000)).map { detached =>
            Files.writeString(Path.of(output), detached, StandardCharsets.UTF_8, StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)
            "witness written"
          }
        case Vector("verify", file, detached) =>
          GridStudyCommand.replay(read(Path.of(file), 1000000), read(Path.of(detached), 1024))
        case _ => Left("usage: GridStudyMain inspect FILE | bound FILE ORDERS | witness FILE ORDERS OUTPUT | verify FILE WITNESS")
      }
    } catch {
      case NonFatal(_) => Left("could not access certificate file")
    }
    result match {
      case Right(report) => println(report)
      case Left(error) =>
        Console.err.println(error)
        sys.exit(2)
    }
  }
}
