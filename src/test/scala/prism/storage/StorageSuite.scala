package prism.storage

import java.io.File
import java.nio.file.Files
import munit.FunSuite
import prism.core.data.{Datum, Tuple}

class StorageSuite extends FunSuite {

  test("WAL appends and replays mutations with CRC32 integrity verification") {
    val tempDir = Files.createTempDirectory("prism-wal-test").toFile
    val walFile = new File(tempDir, "test.wal")

    val wal = new WAL(walFile)
    val r1 = WalRecord(1L, "edge", Tuple.of(1L, 2L), 1L)
    val r2 = WalRecord(2L, "node", Tuple.of("alice"), 1L)
    val r3 = WalRecord(3L, "edge", Tuple.of(1L, 2L), -1L) // Retraction

    wal.append(r1)
    wal.append(r2)
    wal.append(r3)
    wal.close()

    // Replay in fresh instance
    val walReplay = new WAL(walFile)
    val replayed = walReplay.replay()
    walReplay.close()

    assertEquals(replayed.length, 3)
    assertEquals(replayed(0), r1)
    assertEquals(replayed(1), r2)
    assertEquals(replayed(2), r3)

    // Cleanup
    walFile.delete()
    tempDir.delete()
  }

  // Regression: a crash mid-append used to leave a partial record at the end
  // of the log; every record appended after reopening was then unreadable.
  test("WAL drops a torn final record on reopen so later appends replay") {
    val tempDir = Files.createTempDirectory("prism-wal-torn").toFile
    val walFile = new File(tempDir, "torn.wal")
    val r1 = WalRecord(1L, "edge", Tuple.of(1L, 2L), 1L)
    val r2 = WalRecord(2L, "edge", Tuple.of(2L, 3L), 1L)
    val r3 = WalRecord(3L, "edge", Tuple.of(3L, 4L), 1L)

    val wal = new WAL(walFile)
    wal.append(r1)
    wal.append(r2)
    wal.close()

    // Simulate a crash partway through writing r2
    val raf = new java.io.RandomAccessFile(walFile, "rw")
    raf.setLength(raf.length() - 5)
    raf.close()

    val reopened = new WAL(walFile)
    reopened.append(r3)
    val replayed = reopened.replay()
    reopened.close()

    assertEquals(replayed, Seq(r1, r3))
    walFile.delete()
    tempDir.delete()
  }

  test("WAL rewrites a missing header left by a crash before the first flush") {
    val tempDir = Files.createTempDirectory("prism-wal-empty").toFile
    val walFile = new File(tempDir, "empty.wal")
    Files.write(walFile.toPath, Array[Byte](0x50, 0x52)) // partial header
    val r1 = WalRecord(1L, "node", Tuple.of("alice"), 1L)

    val wal = new WAL(walFile)
    wal.append(r1)
    val replayed = wal.replay()
    wal.close()

    assertEquals(replayed, Seq(r1))
    walFile.delete()
    tempDir.delete()
  }

  test("WAL still reports a complete record with a bad checksum") {
    val tempDir = Files.createTempDirectory("prism-wal-crc").toFile
    val walFile = new File(tempDir, "crc.wal")
    val wal = new WAL(walFile)
    wal.append(WalRecord(1L, "edge", Tuple.of(1L, 2L), 1L))
    wal.close()

    // Flip the last payload byte (part of the weight field)
    val raf = new java.io.RandomAccessFile(walFile, "rw")
    raf.seek(raf.length() - 1)
    val b = raf.read()
    raf.seek(raf.length() - 1)
    raf.write(b ^ 0xff)
    raf.close()
    val lengthBefore = walFile.length()

    val reopened = new WAL(walFile)
    intercept[java.io.IOException](reopened.replay())
    reopened.close()
    assertEquals(walFile.length(), lengthBefore) // not silently truncated
    walFile.delete()
    tempDir.delete()
  }

  test("Snapshot saves and restores relation states accurately") {
    val tempDir = Files.createTempDirectory("prism-snap-test").toFile
    val snapFile = new File(tempDir, "state.snap")

    val relations = Map(
      "users" -> Set(Tuple.of(1L, "Alice"), Tuple.of(2L, "Bob")),
      "roles" -> Set(Tuple.of(1L, "admin"), Tuple.of(2L, "guest"))
    )

    Snapshot.save(snapFile, relations)
    assert(snapFile.exists())

    val loaded = Snapshot.load(snapFile)
    assertEquals(loaded, relations)

    // Cleanup
    snapFile.delete()
    tempDir.delete()
  }

  test("Snapshot bytes are invariant to independent relation and tuple insertion orders") {
    import scala.collection.immutable.{ListMap, ListSet}
    val dir = Files.createTempDirectory("prism-canonical-snap")
    val left = dir.resolve("left.snap")
    val right = dir.resolve("right.snap")
    val changed = dir.resolve("changed.snap")
    // Numeric comparison alone cannot break all ties between typed values.
    val values = Vector(Tuple.of(1L), Tuple.of(1.0), Tuple.of("1"),
      Tuple.of(Datum.tuple(Datum.of(1L), Datum.of("x"))), Tuple.empty)
    val other = Vector(Tuple.of("a"), Tuple.of("b"))
    try {
      for (order <- values.permutations.take(30)) {
        val a: Map[String, Set[Tuple]] = ListMap(
          "z" -> ListSet.from(order), "a" -> ListSet.from(other))
        val b: Map[String, Set[Tuple]] = ListMap(
          "a" -> ListSet.from(other.reverse), "z" -> ListSet.from(order.reverse))
        Snapshot.save(left.toFile, a)
        Snapshot.save(right.toFile, b)
        assert(Files.readAllBytes(left).sameElements(Files.readAllBytes(right)))
        assertEquals(Snapshot.load(left.toFile), a)
        Snapshot.save(changed.toFile, b.updated("z", b("z") + Tuple.of(99L)))
        assert(!Files.readAllBytes(left).sameElements(Files.readAllBytes(changed)))
      }
    } finally {
      Files.deleteIfExists(left)
      Files.deleteIfExists(right)
      Files.deleteIfExists(changed)
      Files.deleteIfExists(dir)
    }
  }

  test("Catalog registers relation schemas and validates metadata") {
    val catalog = new Catalog()
    val schema = catalog.registerRelation(
      "employee",
      List(
        ColumnDef("id", "i64"),
        ColumnDef("name", "str"),
        ColumnDef("salary", "f64")
      )
    )

    assertEquals(schema.arity, 3)
    assertEquals(catalog.hasRelation("employee"), true)
    assertEquals(catalog.hasRelation("department"), false)
    assertEquals(catalog.getSchema("employee").get.columns.head.name, "id")
  }
}
