package prism.study

import java.nio.charset.StandardCharsets
import java.security.MessageDigest

/** Detached, replayable refutation for a specific finite mathematical grid. */
object GridDegreeWitnessCodec {
  private val Header = "PRISM-GRID-DEGREE-1"
  private def fingerprint(canonical: String): String =
    MessageDigest.getInstance("SHA-256").digest(canonical.getBytes(StandardCharsets.UTF_8))
      .map(b => f"${b & 255}%02x").mkString

  def encode(c: GridCertificate, w: GridDegreeWitness): String = {
    val original = GridCertificateCodec.encode(c)
    require(GridDegreeWitness.verify(GridShape(c.widths), c.observations, w), "invalid degree witness")
    Vector(Header, fingerprint(original), w.bounds.mkString(","), w.point.mkString(","),
      w.predicted.toString, w.observed.toString).mkString("\n") + "\n"
  }

  /** Revalidate original finite certificate and replay by independent Lagrange weights. */
  def decode(original: String, detached: String): Option[GridDegreeWitness] = {
    if (detached.length > 1024 || !detached.endsWith("\n")) return None
    val lines = detached.split("\n", -1)
    if (lines.length != 7 || lines(0) != Header || lines(6) != "" ||
        !lines(1).matches("[0-9a-f]{64}")) return None
    GridCertificateCodec.decode(original).flatMap { c =>
      if (fingerprint(GridCertificateCodec.encode(c)) != lines(1)) None
      else {
        def coordinates(s: String): Option[Vector[Int]] = {
          val fields = s.split(",", -1).toVector
          if (fields.size == c.widths.size && fields.forall(_.matches("[0-7]")))
            Some(fields.map(_.toInt))
          else None
        }
        def integer(s: String): Option[BigInt] =
          if (s.length <= 200 && s.matches("0|-?[1-9][0-9]*")) Some(BigInt(s)) else None
        for {
          bounds <- coordinates(lines(2))
          point <- coordinates(lines(3))
          predicted <- integer(lines(4))
          observed <- integer(lines(5))
          w = GridDegreeWitness(bounds, point, predicted, observed)
          if GridDegreeWitness.verify(GridShape(c.widths), c.observations, w)
        } yield w
      }
    }
  }
}
