package sqlitescala.tests

import sqlitescala.*

import java.time.{Instant, LocalDate, LocalDateTime, LocalTime}
import java.util.UUID

/** Every supported type is stored and read back unchanged. */
class TypesSuite extends DbSuite:
  import Ids.UserId

  override def setup(db: Database): Unit = Data.schema.migrate(db)

  def row(id: Int, opt: Boolean): AllTypes = AllTypes(
    id = id,
    s = (-12 * id).toShort,
    l = Long.MinValue + id,
    f = 1.5f * id,
    d = -0.1 * id,
    n = BigDecimal("123456789012345678901234567890.0100") * id,
    b = id % 2 == 0,
    t = s"text 'quoted' ünïcödé 日本 🎉 $id",
    u = UUID.fromString(f"123e4567-e89b-12d3-a456-4266141740$id%02d"),
    date = LocalDate.of(2024, 2, 29).plusDays(id.toLong),
    time = LocalTime.of(13, 45, 30, 123456789),
    ts = LocalDateTime.of(1999, 12, 31, 23, 59, 59, 100000 * id),
    bytes = Array[Byte](0, -1, 127, -128, id.toByte),
    instant = Instant.parse("1969-07-20T20:17:40.123456Z").plusSeconds(id.toLong),
    optInt = Option.when(opt)(id),
    optText = Option.when(opt)(""),
    user = UserId(id.toLong),
    email = Email(s"user$id@example.com"),
    optEmail = Option.when(opt)(Email("x@y")),
    status = if opt then Status.Active else Status.Suspended
  )

  private val noBytes = Array.empty[Byte]

  private def same(a: AllTypes, b: AllTypes): Boolean =
    a.copy(bytes = noBytes) == b.copy(bytes = noBytes) && a.bytes.sameElements(b.bytes)

  test("round trip of every type, through parameters and columns") {
    val rows = List(row(1, opt = true), row(2, opt = false), row(3, opt = true))
    rows.foreach(r => run(db { table[AllTypes].insert(r) }))
    val back = run(db { table[AllTypes].sortBy(_.id) })
    assertEquals(back.size, rows.size)
    back.zip(rows).foreach((a, b) => assert(same(a, b), s"$a\n!=\n$b"))
    rows.foreach { r =>
      val found = run(db {
        table[AllTypes]
          .filter(x =>
            x.u == r.u && x.n == r.n && x.date == r.date && x.ts == r.ts && x.instant == r.instant &&
              x.user == r.user && x.email == r.email && x.status == r.status && x.optEmail == r.optEmail
          )
          .map(_.id)
      })
      assertEquals(found, List(r.id))
    }
  }

  test("BigDecimal is exact and compared by value") {
    val n = BigDecimal("1.50")
    run(db { table[AllTypes].insert(row(10, opt = false).copy(n = n)) })
    assertEquals(run(db { table[AllTypes].filter(_.n == BigDecimal("1.5")).map(_.n).head }), BigDecimal("1.5"))
    assertEquals(run(db { table[AllTypes].filter(_.n == n).map(_.id) }), List(10))
  }

  test("UUID, Instant and temporal toString in SQL match Scala") {
    val r = row(4, opt = true)
    run(db { table[AllTypes].insert(r) })
    assertEquals(
      run(db {
        table[AllTypes].filter(_.id == 4).map(x =>
          (x.u.toString, x.instant.toString, x.ts.toString, x.time.toString)
        ).head
      }),
      (r.u.toString, r.instant.toString, r.ts.toString, r.time.toString)
    )
  }

  test("opaque types and Mapped types in queries") {
    val id = UserId(7L)
    val email = Email("seven@example.com")
    run(db { table[User].insert(User(id, email, Status.Active, Instant.EPOCH)) })
    assertEquals(run(db { table[User].filter(_.email == email).map(u => (u.id, u.status)) }), List((id, Status.Active)))
    assertEquals(run(db { table[User].filter(_.id.value > 6L).map(_.email) }), List(email))
    assertEquals(run(db { table[User].filter(_.status == Status.Active).size }), 1)
  }

  test("CHECK constraints keep values in the range of their Scala type") {
    intercept[SqliteException](database.executeScript("UPDATE all_types SET b = 2"))
    intercept[SqliteException](database.executeScript("UPDATE all_types SET s = 40000"))
    intercept[SqliteException](database.executeScript("UPDATE all_types SET u = X'00'"))
  }

  test("reading a REAL as Long reports the 64-bit overflow") {
    val e = intercept[ArithmeticException](run(db { table[AllTypes].map(x => x.l - 10L).head }))
    assert(e.getMessage.contains("overflowed"), e.getMessage)
  }
