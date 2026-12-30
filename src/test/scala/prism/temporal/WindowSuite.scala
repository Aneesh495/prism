package prism.temporal

import munit.FunSuite
import prism.core.data.{Batch, Datum, Delta, Tuple}
import prism.core.lattice.Timestamp
import prism.core.semiring.{DiffInt, Tropical}
import prism.core.semiring.DiffInt.diffIntGroup
import prism.temporal.window.{IntervalJoin, SegmentTreeAggregator, Sessionizer}

class WindowSuite extends FunSuite {

  test("SegmentTreeAggregator maintains sliding range sums under DiffInt") {
    val tree = new SegmentTreeAggregator[Long](8)
    // Initialize elements: [10, 20, 30, 40, 50, 0, 0, 0]
    tree.update(0, 10L)
    tree.update(1, 20L)
    tree.update(2, 30L)
    tree.update(3, 40L)
    tree.update(4, 50L)

    assertEquals(tree.query(0, 2), 60L) // 10 + 20 + 30
    assertEquals(tree.query(1, 3), 90L) // 20 + 30 + 40
    assertEquals(tree.total(), 150L)

    // Point update at index 2
    tree.update(2, 5L)
    assertEquals(tree.query(0, 2), 35L) // 10 + 20 + 5
    assertEquals(tree.total(), 125L)
  }

  test("SegmentTreeAggregator maintains sliding minimums under Tropical semiring") {
    import Tropical.tropicalSemiring
    val tree = new SegmentTreeAggregator[Tropical](8)

    tree.update(0, Tropical(5.0))
    tree.update(1, Tropical(2.0))
    tree.update(2, Tropical(8.0))
    tree.update(3, Tropical(1.0))
    tree.update(4, Tropical(9.0))

    // Tropical plus is min: min(5.0, 2.0, 8.0) == 2.0
    assertEquals(tree.query(0, 2), Tropical(2.0))
    // min(2.0, 8.0, 1.0) == 1.0
    assertEquals(tree.query(1, 3), Tropical(1.0))
  }

  test("IntervalJoin pairs events within the temporal interval window") {
    val join = new IntervalJoin[Long](
      keyIndexR = 0,
      keyIndexS = 0,
      timestampColR = 1,
      timestampColS = 1,
      lowerBoundMillis = 50L,
      upperBoundMillis = 100L
    )

    // Left stream: (user1, 1000)
    val batchR = Batch.fromSeq(List(
      Delta(Tuple(Datum.Str("user1"), Datum.I64(1000L)), Timestamp(1L), 1L)
    ))
    val out1 = join.processLeft(batchR)
    assertEquals(out1.length, 0) // No matching S yet

    // Right stream: (user1, 1050) -> falls in [1000 - 50, 1000 + 100] = [950, 1100]
    // and (user1, 1200) -> outside interval
    val batchS = Batch.fromSeq(List(
      Delta(Tuple(Datum.Str("user1"), Datum.I64(1050L)), Timestamp(2L), 1L),
      Delta(Tuple(Datum.Str("user1"), Datum.I64(1200L)), Timestamp(2L), 1L)
    ))
    val out2 = join.processRight(batchS)
    assertEquals(out2.length, 1)
    assertEquals(out2.head.data.arity, 4) // (user1, 1000, user1, 1050)
  }

  test("Sessionizer groups contiguous events and merges on bridging arrivals") {
    val sessionizer = new Sessionizer(keyIndex = 0, timestampCol = 1, gapTimeoutMillis = 100L)

    // Initial batch: events at t=100 and t=150 (within 100ms gap) -> 1 session [100, 150]
    // Event at t=500 -> 2nd session [500, 500]
    val userKey = Datum.Str("alice")
    val batch1 = Batch.fromSeq(List(
      Delta(Tuple(userKey, Datum.I64(100L)), Timestamp(1L), 1L),
      Delta(Tuple(userKey, Datum.I64(150L)), Timestamp(1L), 1L),
      Delta(Tuple(userKey, Datum.I64(500L)), Timestamp(1L), 1L)
    ))

    val res1 = sessionizer.addEvents(batch1)
    val aliceSessions = res1(userKey)
    assertEquals(aliceSessions.length, 2)
    assertEquals(aliceSessions(0).startTime, 100L)
    assertEquals(aliceSessions(0).endTime, 150L)
    assertEquals(aliceSessions(0).eventCount, 2L)
    assertEquals(aliceSessions(1).startTime, 500L)

    // Out of order events arriving later bridging the gap: t=230, t=320, t=420
    val batch2 = Batch.fromSeq(List(
      Delta(Tuple(userKey, Datum.I64(230L)), Timestamp(2L), 1L),
      Delta(Tuple(userKey, Datum.I64(320L)), Timestamp(2L), 1L),
      Delta(Tuple(userKey, Datum.I64(420L)), Timestamp(2L), 1L)
    ))
    sessionizer.addEvents(batch2)
    val mergedSessions = sessionizer.getSessions(userKey)
    // All events are now bridged into one unified session [100, 500]
    assertEquals(mergedSessions.length, 1)
    assertEquals(mergedSessions.head.startTime, 100L)
    assertEquals(mergedSessions.head.endTime, 500L)
    assertEquals(mergedSessions.head.eventCount, 6L)
  }

  test("interval joins keep adjacent signed-boundary timestamps in both arrival orders") {
    val key = Datum.Str("edge")
    def batch(times: Long*) = Batch.fromSeq(times.map(time =>
      Delta(Tuple(key, Datum.I64(time)), Timestamp(1L), 1L)))
    def fresh = new IntervalJoin[Long](0, 0, 1, 1, 10L, 10L)
    for ((center, near, far, outside) <- List(
      (Long.MinValue, Long.MinValue + 10L, Long.MaxValue, Long.MinValue + 11L),
      (Long.MaxValue, Long.MaxValue - 10L, Long.MinValue, Long.MaxValue - 11L))) {
      val leftFirst = fresh
      leftFirst.processLeft(batch(center))
      val rightResult = leftFirst.processRight(batch(near, far, outside))
      assertEquals(rightResult.length, 1)
      assertEquals(rightResult.head.data(3), Datum.I64(near))
      val rightFirst = fresh
      rightFirst.processRight(batch(near, far, outside))
      val leftResult = rightFirst.processLeft(batch(center))
      assertEquals(leftResult.length, 1)
      assertEquals(leftResult.head.data(3), Datum.I64(near))
    }
  }

  test("session boundaries do not wrap across the signed timestamp domain") {
    val key = Datum.Str("edge")
    val sessionizer = new Sessionizer(0, 1, 10L)
    val times = List(Long.MinValue, Long.MaxValue, Long.MinValue + 10L,
      Long.MaxValue - 10L, Long.MinValue + 20L, Long.MaxValue - 20L)
    for (time <- times)
      sessionizer.addEvents(Batch.fromSeq(List(Delta(
        Tuple(key, Datum.I64(time)), Timestamp(1L), 1L))))
    val actual = sessionizer.getSessions(key)
    assertEquals(actual.map(s => (s.startTime, s.endTime, s.eventCount)),
      Seq((Long.MinValue, Long.MinValue + 20L, 3L),
        (Long.MaxValue - 20L, Long.MaxValue, 3L)))
  }
  test("session counts preserve positive differential multiplicity when bridging") {
    val key = Datum.Str("weighted")
    val s = new Sessionizer(0, 1, 10L)
    def event(time: Long, weight: Long) =
      Delta(Tuple(key, Datum.I64(time)), Timestamp(1L), weight)
    s.addEvents(Batch.fromSeq(List(event(10L, 3L), event(30L, 7L))))
    assertEquals(s.getSessions(key).map(_.eventCount), Seq(3L, 7L))
    s.addEvents(Batch.fromSeq(List(event(20L, 4L), event(20L, 0L))))
    val merged = s.getSessions(key)
    assertEquals(merged.map(x => (x.startTime, x.endTime, x.eventCount)), Seq((10L, 30L, 14L)))
  }

  test("session count overflow rejects the event without changing its interval") {
    val key = Datum.Str("count-limit")
    val s = new Sessionizer(0, 1, 10L)
    def event(time: Long, weight: Long) =
      Batch.fromSeq(List(Delta(Tuple(key, Datum.I64(time)), Timestamp(1L), weight)))
    s.addEvents(event(10L, Long.MaxValue))
    val before = s.getSessions(key)
    intercept[ArithmeticException] {
      s.addEvents(event(11L, 1L))
    }
    assertEquals(s.getSessions(key), before)
    assertEquals(before.head.eventCount, Long.MaxValue)
  }

  test("session lower-bound search matches full sorted recomputation on reordered events") {
    val key = Datum.Str("synthetic")
    val random = new scala.util.Random(271)
    val events = Vector.fill(320)((random.nextInt(1500).toLong, random.nextInt(7).toLong + 1L))
    val sessionizer = new Sessionizer(0, 1, 5L)
    var seen = Vector.empty[(Long, Long)]
    for ((time, weight) <- events) {
      seen = seen :+ (time, weight)
      sessionizer.addEvents(Batch.fromSeq(List(Delta(Tuple(key, Datum.I64(time)), Timestamp(1L), weight))))
      val reference = seen.sortBy(_._1).foldLeft(Vector.empty[(Long, Long, Long)]) {
        case (acc, (at, count)) =>
          acc.lastOption match {
            case Some((lo, hi, total)) if BigInt(at) - BigInt(hi) <= 5 =>
              acc.init :+ (lo, at, total + count)
            case _ => acc :+ (at, at, count)
          }
      }
      assertEquals(sessionizer.getSessions(key).map(s => (s.startTime, s.endTime, s.eventCount)), reference)
    }
  }

  test("separated session appends use logarithmic comparisons rather than all previous sessions") {
    val key = Datum.Str("sparse")
    val s = new Sessionizer(0, 1, 2L)
    for (i <- 0 until 1024)
      s.addEvents(Batch.fromSeq(List(Delta(Tuple(key, Datum.I64(i.toLong * 10)), Timestamp(1L), 1L))))
    assertEquals(s.getSessions(key).size, 1024)
    assert(s.insertionComparisons < 12000L)
    assertEquals(s.getSessions(key).map(_.startTime), (0 until 1024).map(_.toLong * 10))
  }
  test("interval join preserves both logical timestamps in either arrival order") {
    val key = Datum.Str("synthetic")
    for (leftTime <- List(10L, 200L, 500L); rightTime <- List(20L, 300L, 600L);
         leftIteration <- List(2L, 9L); rightIteration <- List(3L, 7L)) {
      val left = Batch.fromSeq(List(Delta(
        Tuple(key, Datum.I64(100L)), Timestamp(leftTime, leftIteration), 2L)))
      val right = Batch.fromSeq(List(Delta(
        Tuple(key, Datum.I64(105L)), Timestamp(rightTime, rightIteration), 3L)))
      val expected = Timestamp(math.max(105L, math.max(leftTime, rightTime)),
        math.max(leftIteration, rightIteration))
      val a = new IntervalJoin[Long](0, 0, 1, 1, 10L, 10L)
      assertEquals(a.processLeft(left).length, 0)
      val ar = a.processRight(right)
      val b = new IntervalJoin[Long](0, 0, 1, 1, 10L, 10L)
      assertEquals(b.processRight(right).length, 0)
      val br = b.processLeft(left)
      assertEquals(ar.size, 1)
      assertEquals(br.size, 1)
      assertEquals(ar.head.timestamp, expected)
      assertEquals(br.head.timestamp, expected)
      assertEquals(ar.head.weight, 6L)
      assertEquals(br.head.weight, 6L)
      assertEquals(ar.head.data, br.head.data)
    }
  }

}
