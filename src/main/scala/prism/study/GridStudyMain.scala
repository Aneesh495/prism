package prism.study

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.util.control.NonFatal

/** Offline interface to a verified canonical finite-grid certificate. */
object GridStudyCommand {
  def run(args: Vector[String], text: String): Either[String, String] = {
    if (args.isEmpty || (args.head == "inspect" && args.size != 1) ||
        (args.head == "bound" && args.size != 2) ||
        !Set("inspect", "bound").contains(args.head))
      return Left("expected inspect or bound <comma-separated-orders>")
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
            case None => Right("fits=true")
            case Some(w) =>
              if (!GridDegreeWitness.verify(shape, c.observations, w)) Left("internal witness mismatch")
              else Right(Vector("fits=false", "point=" + w.point.mkString(","),
                "predicted=" + w.predicted, "observed=" + w.observed).mkString("\n"))
          }
        }
    }
  }
}

object GridStudyMain {
  def main(args: Array[String]): Unit = {
    val result = try {
      if (args.length < 2 || args.length > 3) Left("usage: GridStudyMain inspect FILE | bound FILE ORDERS")
      else {
        val path = Path.of(args(1))
        if (!Files.isRegularFile(path) || Files.size(path) > 1000000) Left("expected bounded certificate file")
        else {
          val reader = Files.newBufferedReader(path, StandardCharsets.UTF_8)
          val buffer = new Array[Char](8192)
          val text = new StringBuilder
          try {
            var n = reader.read(buffer)
            while (n >= 0 && text.length <= 1000000) {
              text.append(new String(buffer, 0, n))
              n = reader.read(buffer)
            }
          } finally reader.close()
          GridStudyCommand.run(Vector(args(0)) ++ args.drop(2), text.toString)
        }
      }
    } catch {
      case NonFatal(_) => Left("could not read certificate")
    }
    result match {
      case Right(report) => println(report)
      case Left(error) =>
        Console.err.println(error)
        sys.exit(2)
    }
  }
}
