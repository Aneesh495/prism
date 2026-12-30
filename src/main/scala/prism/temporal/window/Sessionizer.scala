package prism.temporal.window

import prism.core.data.{Batch, Datum, Delta, Tuple}
import prism.core.lattice.Timestamp
import scala.collection.mutable

final case class Session(
  key: Datum,
  startTime: Long,
  endTime: Long,
  eventCount: Long
)

/**
 * Event-time session window aggregator with inactivity gap timeouts.
 * Dynamically expands and merges session intervals when events arrive.
 */
final class Sessionizer(
  val keyIndex: Int,
  val timestampCol: Int,
  val gapTimeoutMillis: Long
) {
  require(gapTimeoutMillis > 0, "Gap timeout must be strictly positive")

  // Key -> list of active sessions sorted by startTime
  private val sessions = mutable.Map[Datum, mutable.ArrayBuffer[Session]]()
  private var comparisons = 0L
  private[prism] def insertionComparisons: Long = synchronized { comparisons }

  private def extractTime(tup: Tuple): Long = tup(timestampCol) match {
    case Datum.I64(v) => v
    case Datum.F64(v) => v.toLong
    case _ => 0L
  }

  /**
   * Ingests positive event multiplicities and returns the updated sessions for affected keys.
   * Nonpositive deltas are ignored by this insertion-only sessionizer.
   */
  def addEvents(batch: Batch[Tuple, Long]): Map[Datum, Seq[Session]] = synchronized {
    val affectedKeys = mutable.Set[Datum]()

    for (delta <- batch.iterator if delta.weight > 0) {
      val key = delta.data(keyIndex)
      val time = extractTime(delta.data)
      affectedKeys += key

      val keySessions = sessions.getOrElseUpdate(key, mutable.ArrayBuffer())
      insertEvent(keySessions, key, time, delta.weight)
    }

    affectedKeys.map(k => k -> sessions(k).toSeq).toMap
  }

  private def insertEvent(buf: mutable.ArrayBuffer[Session], key: Datum, time: Long, multiplicity: Long): Unit = {
    // Sorted disjoint sessions have monotone start and end coordinates.
    val low = if (time < Long.MinValue + gapTimeoutMillis) Long.MinValue
      else time - gapTimeoutMillis
    val high = if (time > Long.MaxValue - gapTimeoutMillis) Long.MaxValue
      else time + gapTimeoutMillis
    var lo = 0
    var hi = buf.length
    while (lo < hi) {
      val mid = lo + (hi - lo) / 2
      comparisons += 1
      if (buf(mid).endTime < low) lo = mid + 1
      else hi = mid
    }
    val first = lo
    var end = first
    var minStart = time
    var maxEnd = time
    var totalCount = multiplicity
    var scanning = true
    while (end < buf.length && scanning) {
      comparisons += 1
      val session = buf(end)
      if (session.startTime > high) scanning = false
      else {
        minStart = math.min(minStart, session.startTime)
        maxEnd = math.max(maxEnd, session.endTime)
        totalCount = Math.addExact(totalCount, session.eventCount)
        end += 1
      }
    }
    // Complete checked arithmetic before mutation; no whole-buffer sort.
    if (end > first) buf.remove(first, end - first)
    buf.insert(first, Session(key, minStart, maxEnd, totalCount))
  }

  def getSessions(key: Datum): Seq[Session] = synchronized {
    sessions.getOrElse(key, Seq.empty).toSeq
  }

  def activeKeyCount: Int = synchronized { sessions.size }
}
