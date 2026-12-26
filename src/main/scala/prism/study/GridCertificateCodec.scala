package prism.study

/** Canonical text for detached mathematical certificates. The format is
  * deliberately independent of JSON libraries and production Prism formats.
  */
object GridCertificateCodec {
  private val Header = "PRISM-GRID-1"
  private val MaxChars = 1000000

  def encode(c: GridCertificate): String = {
    require(GridCertificate.verify(c), "cannot encode an invalid certificate")
    val degree = c.degrees.map(_.mkString(",")).getOrElse("zero")
    Vector(Header, c.widths.mkString(","), c.observations.mkString(","),
      c.coefficients.mkString(","), degree, c.nonzeroCount.toString).mkString("\n") + "\n"
  }

  def decode(text: String): Option[GridCertificate] = {
    if (text.length > MaxChars || !text.endsWith("\n")) return None
    val lines = text.split("\n", -1)
    if (lines.length != 7 || lines(0) != Header || lines(6) != "") return None

    def integers(line: String, count: Int, maxDigits: Int): Option[Vector[BigInt]] = {
      val fields = line.split(",", -1)
      if (fields.length != count) None
      else {
        val parsed = fields.map { s =>
          if (s.length > maxDigits || !s.matches("0|-?[1-9][0-9]*")) None
          else Some(BigInt(s))
        }
        if (parsed.forall(_.isDefined)) Some(parsed.map(_.get).toVector)
        else None
      }
    }

    val dimensions = lines(1).split(",", -1).length
    if (dimensions < 1 || dimensions > 4) return None
    val widths = integers(lines(1), dimensions, 1)
      .filter(_.forall(n => n >= 1 && n <= 8)).map(_.map(_.toInt))
    widths.flatMap { w =>
      val size = w.product
      val degrees: Option[Option[Vector[Int]]] = if (lines(4) == "zero") Some(None)
        else integers(lines(4), dimensions, 1)
          .filter(v => v.indices.forall(i => v(i) >= 0 && v(i) < w(i)))
          .map(v => Some(v.map(_.toInt)))
      for {
        observations <- integers(lines(2), size, 79)
        coefficients <- integers(lines(3), size, 92)
        d <- degrees
        nz <- integers(lines(5), 1, 4).map(_.head)
        if nz >= 0 && nz <= size
        c = GridCertificate(w, observations, coefficients, d, nz.toInt)
        if GridCertificate.verify(c)
      } yield c
    }
  }
}
