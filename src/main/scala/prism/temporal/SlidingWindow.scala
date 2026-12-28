package prism.temporal

import prism.core.lattice.Timestamp

final case class TimeWindow(start: Long, end: Long) extends Ordered[TimeWindow] {
  def contains(time: Long): Boolean = time >= start && time < end
  def compare(that: TimeWindow): Int = java.lang.Long.compare(this.start, that.start)
  override def toString: String = s"[$start, $end)"
}

sealed trait WindowDef extends Serializable {
  def assignWindows(time: Long): Seq[TimeWindow]
}

final case class TumblingWindow(duration: Long) extends WindowDef {
  require(duration > 0, "Window duration must be > 0")

  def assignWindows(time: Long): Seq[TimeWindow] = {
    val start = (time / duration) * duration
    Seq(TimeWindow(start, start + duration))
  }
}

final case class SlidingWindow(size: Long, slide: Long) extends WindowDef {
  require(size > 0 && slide > 0, "Size and slide must be > 0")

  def assignWindows(time: Long): Seq[TimeWindow] = {
    // Keep the established epoch-zero window domain. Walk backward over
    // actual grid starts rather than deriving an unaligned first start
    // from size; non-divisible sizes and gaps otherwise lose windows.
    if (time < 0L) return Seq.empty
    val lastStart = time - time % slide
    val windows = collection.mutable.ArrayBuffer[TimeWindow]()
    var start = lastStart
    var done = false
    while (!done && time - start < size) {
      windows += TimeWindow(start, Math.addExact(start, size))
      if (start < slide) done = true
      else start -= slide
    }
    windows.reverse.toSeq
  }
}

final case class SessionWindow(inactivityGap: Long) extends WindowDef {
  require(inactivityGap > 0, "Inactivity gap must be > 0")

  def assignWindows(time: Long): Seq[TimeWindow] = {
    Seq(TimeWindow(time, time + inactivityGap))
  }
}
