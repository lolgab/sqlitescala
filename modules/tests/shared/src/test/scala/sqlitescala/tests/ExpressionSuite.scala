package sqlitescala.tests

import sqlitescala.*

import java.time.{Instant, LocalDate, LocalDateTime, LocalTime}

final case class Ints(@primaryKey id: Int, a: Int, b: Int)
final case class Longs(@primaryKey id: Int, a: Long, b: Long)
final case class Doubles(@primaryKey id: Int, a: Double, b: Double)
final case class Strings(@primaryKey id: Int, a: String, b: String)
final case class Bools(@primaryKey id: Int, a: Boolean, b: Boolean)
final case class OptInts(@primaryKey id: Int, a: Option[Int], b: Option[Int])
final case class Dates(@primaryKey id: Int, a: LocalDate, n: Int)
final case class DateTimes(@primaryKey id: Int, a: LocalDateTime, n: Int)
final case class Times(@primaryKey id: Int, a: LocalTime, n: Int)
final case class Instants(@primaryKey id: Int, a: Instant, n: Long)

/** Each expression is evaluated by SQLite on rows holding the inputs, and by the platform (JVM, Native, Node.js); the
  * results must be equal.
  */
class ExpressionSuite extends DbSuite:

  override def setup(db: Database): Unit =
    Schema(
      tableDef[Ints],
      tableDef[Longs],
      tableDef[Doubles],
      tableDef[Strings],
      tableDef[Bools],
      tableDef[OptInts],
      tableDef[Dates],
      tableDef[DateTimes],
      tableDef[Times],
      tableDef[Instants]
    ).migrate(db)

  val ints = List(-1000, -7, -1, 0, 1, 2, 3, 10, 999, Int.MaxValue, Int.MinValue)
  val small = List(-7, -1, 0, 1, 2, 3, 10)
  val nonZero = small.filter(_ != 0)
  val longs = List(-5000000000L, -3L, 0L, 7L, 123456789012L)
  val doubles = List(-2.5, -1.0, 0.0, 0.1, 1.5, 2.5, 1234.5678, 1e-3)
  val strings = List("", "a", "Hello World", "  padded  ", "MiXeD case", "it's", "abcabc", "\ttabs\n")
  val unicode = List("ünïcödé", "日本語", "ação")
  val dates =
    List(
      LocalDate.of(2024, 1, 31),
      LocalDate.of(2023, 1, 31),
      LocalDate.of(2024, 2, 29),
      LocalDate.of(2023, 2, 28),
      LocalDate.of(2000, 12, 31),
      LocalDate.of(1970, 1, 1),
      LocalDate.of(1969, 7, 20)
    )
  val times = List(
    LocalTime.of(13, 45, 30),
    LocalTime.of(0, 0),
    LocalTime.of(23, 59, 59, 999999999),
    LocalTime.of(10, 15, 0, 500000000),
    LocalTime.of(6, 7, 8, 123456000),
    LocalTime.of(12, 0, 0, 1000)
  )
  val instants = List(
    Instant.parse("2024-01-31T10:15:30Z"),
    Instant.parse("1970-01-01T00:00:00Z"),
    Instant.parse("1969-12-31T23:59:59.999999Z"),
    Instant.parse("2001-09-09T01:46:40.123Z"),
    Instant.parse("1950-06-15T12:00:00.000250Z")
  )

  def pairs[A, B](xs: List[A], ys: List[B]): List[(A, B)] = for x <- xs; y <- ys yield (x, y)

  private def reload[A](clear: => Sql[Int], rows: List[A], insert: A => Sql[Int]): Unit =
    run(clear)
    rows.foreach(r => run(insert(r)))

  def loadInts(s: List[(Int, Int)]): Unit =
    reload(
      db { table[Ints].delete },
      s.zipWithIndex.map { case ((a, b), i) => Ints(i, a, b) },
      r => db { table[Ints].insert(r) }
    )
  def loadLongs(s: List[(Long, Long)]): Unit =
    reload(
      db { table[Longs].delete },
      s.zipWithIndex.map { case ((a, b), i) => Longs(i, a, b) },
      r => db { table[Longs].insert(r) }
    )
  def loadDoubles(s: List[(Double, Double)]): Unit =
    reload(
      db { table[Doubles].delete },
      s.zipWithIndex.map { case ((a, b), i) => Doubles(i, a, b) },
      r => db { table[Doubles].insert(r) }
    )
  def loadStrings(s: List[(String, String)]): Unit =
    reload(
      db { table[Strings].delete },
      s.zipWithIndex.map { case ((a, b), i) => Strings(i, a, b) },
      r => db { table[Strings].insert(r) }
    )
  def loadBools(s: List[(Boolean, Boolean)]): Unit =
    reload(
      db { table[Bools].delete },
      s.zipWithIndex.map { case ((a, b), i) => Bools(i, a, b) },
      r => db { table[Bools].insert(r) }
    )
  def loadOptInts(s: List[(Option[Int], Option[Int])]): Unit =
    reload(
      db { table[OptInts].delete },
      s.zipWithIndex.map { case ((a, b), i) => OptInts(i, a, b) },
      r => db { table[OptInts].insert(r) }
    )
  def loadDates(s: List[(LocalDate, Int)]): Unit =
    reload(
      db { table[Dates].delete },
      s.zipWithIndex.map { case ((a, b), i) => Dates(i, a, b) },
      r => db { table[Dates].insert(r) }
    )
  def loadDateTimes(s: List[(LocalDateTime, Int)]): Unit =
    reload(
      db { table[DateTimes].delete },
      s.zipWithIndex.map { case ((a, b), i) => DateTimes(i, a, b) },
      r => db { table[DateTimes].insert(r) }
    )
  def loadTimes(s: List[(LocalTime, Int)]): Unit =
    reload(
      db { table[Times].delete },
      s.zipWithIndex.map { case ((a, b), i) => Times(i, a, b) },
      r => db { table[Times].insert(r) }
    )
  def loadInstants(s: List[(Instant, Long)]): Unit =
    reload(
      db { table[Instants].delete },
      s.zipWithIndex.map { case ((a, b), i) => Instants(i, a, b) },
      r => db { table[Instants].insert(r) }
    )

  // The macro expands at each call site, so `f` is translated to SQL there.
  inline def checkInts[R](s: List[(Int, Int)])(inline f: (Int, Int) => R)(using munit.Location): Unit =
    loadInts(s)
    assertEquals(
      run(db { table[Ints].sortBy(_.id).map(r => f(r.a, r.b)) }.asInstanceOf[Sql[List[R]]]),
      s.map((a, b) => f(a, b)),
      s
    )
  inline def checkLongs[R](s: List[(Long, Long)])(inline f: (Long, Long) => R)(using munit.Location): Unit =
    loadLongs(s)
    assertEquals(
      run(db { table[Longs].sortBy(_.id).map(r => f(r.a, r.b)) }.asInstanceOf[Sql[List[R]]]),
      s.map((a, b) => f(a, b)),
      s
    )
  inline def checkDoubles[R](s: List[(Double, Double)])(inline f: (Double, Double) => R)(using munit.Location): Unit =
    loadDoubles(s)
    assertEquals(
      run(db { table[Doubles].sortBy(_.id).map(r => f(r.a, r.b)) }.asInstanceOf[Sql[List[R]]]),
      s.map((a, b) => f(a, b)),
      s
    )
  inline def checkApprox(s: List[(Double, Double)])(inline f: (Double, Double) => Double)(using munit.Location): Unit =
    loadDoubles(s)
    // Inside an inline def the type of db { ... } is not known yet: the cast gives it.
    val got = run(db { table[Doubles].sortBy(_.id).map(r => f(r.a, r.b)) }.asInstanceOf[Sql[List[Double]]])
    got.zip(s).foreach { case (g, (a, b)) => assertEqualsDouble(g, f(a, b), 1e-9, s"($a, $b)") }
  inline def checkStrings[R](s: List[(String, String)])(inline f: (String, String) => R)(using munit.Location): Unit =
    loadStrings(s)
    assertEquals(
      run(db { table[Strings].sortBy(_.id).map(r => f(r.a, r.b)) }.asInstanceOf[Sql[List[R]]]),
      s.map((a, b) => f(a, b)),
      s
    )
  inline def checkBools[R](s: List[(Boolean, Boolean)])(inline f: (Boolean, Boolean) => R)(using munit.Location): Unit =
    loadBools(s)
    assertEquals(
      run(db { table[Bools].sortBy(_.id).map(r => f(r.a, r.b)) }.asInstanceOf[Sql[List[R]]]),
      s.map((a, b) => f(a, b)),
      s
    )
  inline def checkOpts[R](s: List[(Option[Int], Option[Int])])(inline f: (Option[Int], Option[Int]) => R)(using
      munit.Location
  ): Unit =
    loadOptInts(s)
    assertEquals(
      run(db { table[OptInts].sortBy(_.id).map(r => f(r.a, r.b)) }.asInstanceOf[Sql[List[R]]]),
      s.map((a, b) => f(a, b)),
      s
    )
  inline def checkDates[R](s: List[(LocalDate, Int)])(inline f: (LocalDate, Int) => R)(using munit.Location): Unit =
    loadDates(s)
    assertEquals(
      run(db { table[Dates].sortBy(_.id).map(r => f(r.a, r.n)) }.asInstanceOf[Sql[List[R]]]),
      s.map((a, b) => f(a, b)),
      s
    )
  inline def checkDateTimes[R](s: List[(LocalDateTime, Int)])(inline f: (LocalDateTime, Int) => R)(using
      munit.Location
  ): Unit =
    loadDateTimes(s)
    assertEquals(
      run(db { table[DateTimes].sortBy(_.id).map(r => f(r.a, r.n)) }.asInstanceOf[Sql[List[R]]]),
      s.map((a, b) => f(a, b)),
      s
    )
  inline def checkTimes[R](s: List[(LocalTime, Int)])(inline f: (LocalTime, Int) => R)(using munit.Location): Unit =
    loadTimes(s)
    assertEquals(
      run(db { table[Times].sortBy(_.id).map(r => f(r.a, r.n)) }.asInstanceOf[Sql[List[R]]]),
      s.map((a, b) => f(a, b)),
      s
    )
  inline def checkInstants[R](s: List[(Instant, Long)])(inline f: (Instant, Long) => R)(using munit.Location): Unit =
    loadInstants(s)
    assertEquals(
      run(db { table[Instants].sortBy(_.id).map(r => f(r.a, r.n)) }.asInstanceOf[Sql[List[R]]]),
      s.map((a, b) => f(a, b)),
      s
    )

  test("Int arithmetic, including 32-bit overflow of +, - and *") {
    val all = pairs(ints, ints)
    checkInts(all)((a, b) => (a + b, a - b, a * b))
    checkInts(pairs(ints, nonZero))((a, b) => (a / b, a % b, math.floorDiv(a, b), math.floorMod(a, b)))
    checkInts(all)((a, b) => (a max b, a min b, math.max(a, b), math.min(a, b)))
    checkInts(pairs(small, small))((a, _) => (-a, a.abs, math.abs(a), a.sign))
    checkInts(pairs(ints, List(0, 1, 2, 5)))((a, b) => (a & b, a | b, a ^ b, ~a))
    checkInts(pairs(small, List(0, 1, 2, 5)))((a, b) => (a << b, a >> b))
    checkInts(all)((a, b) => (a == b, a != b, a < b, a <= b, a > b, a >= b, a.compare(b)))
    checkInts(pairs(small, small))((a, b) => (a.toLong * 3000000000L, a.toDouble / 4, a / 2 + b * 3 - 1))
  }

  test("Long arithmetic") {
    checkLongs(pairs(longs, longs.filter(_ != 0)))((a, b) => (a + b, a - b, a / b, a % b, a max b, a min b))
    checkLongs(pairs(longs, longs))((a, b) => (a < b, a == b, -a, a.abs))
  }

  test("Double arithmetic") {
    val all = pairs(doubles, doubles)
    checkApprox(all)((a, b) => a + b * 1.25)
    checkApprox(all)((a, b) => a * a - 3 * b)
    checkApprox(pairs(doubles, doubles.filter(_ != 0)))((a, b) => a / b)
    checkApprox(pairs(doubles, doubles.filter(_ != 0)))((a, b) => a % b)
    checkApprox(all)((a, _) => math.sqrt(math.abs(a)))
    checkApprox(all)((a, _) => math.pow(a, 3))
    checkApprox(all)((a, _) => math.floor(a) + math.ceil(a) * 10)
    checkDoubles(all)((a, b) => (math.round(a), a.toInt, a.toLong, a < b, a == b, math.max(a, b), a.abs))
    checkDoubles(all)((a, _) => (math.signum(a), math.min(a, 1.0), (a * 2).round, a.isWhole))
  }

  test("more math functions") {
    val positives = List(0.5, 1.0, 2.0, 10.0, 1234.5678).map(x => (x, 0.0))
    checkApprox(positives)((a, _) => math.cbrt(a) + math.exp(a / 1000) + math.log(a) + math.log10(a))
    checkApprox(pairs(doubles, List(0.0)))((a, _) => math.sin(a) + math.cos(a) + math.atan(a) + math.toRadians(a))
    checkApprox(pairs(doubles, List(0.0)))((a, _) => math.cbrt(a) + math.tanh(a) + math.toDegrees(a))
  }

  test("String functions") {
    val all = pairs(strings, List(""))
    checkStrings(all)((s, _) => (s.length, s.toUpperCase, s.toLowerCase, s.trim, s.isEmpty, s.nonEmpty))
    checkStrings(all)((s, _) => (s.take(3), s.drop(2), s.takeRight(2), s.dropRight(2), s.take(-1), s.takeRight(0)))
    checkStrings(pairs(strings, List("a", "", "ab", " ", "World")))((s, p) =>
      (s.startsWith(p), s.endsWith(p), s.contains(p), s.indexOf(p))
    )
    checkStrings(all)((s, _) => (s.replace("a", "xy"), s * 2, s.repeat(3), s.capitalize, s + "!" + s.length))
    checkStrings(pairs(strings.filter(_.length >= 3), List("")))((s, _) => (s.substring(1), s.substring(1, 3)))
    checkStrings(pairs(strings, List("x")))((s, t) => s"[$s|$t|${s.length}]")
    checkStrings(all)((s, _) =>
      (s.isBlank, s.strip, s.stripLeading, s.stripTrailing, s.equalsIgnoreCase("hello world"))
    )
    checkStrings(pairs(strings, strings))((a, b) => (a == b, a != b, a < b, a + b, a.concat(b)))
    checkStrings(List(("1", ""), ("-42", ""), ("007", "")))((s, _) => (s.toInt, s.toLong, s.toDouble))
  }

  test("String functions on non-ASCII text (within the Basic Multilingual Plane)") {
    checkStrings(pairs(unicode, List("ç", "本")))((s, p) =>
      (s.length, s.take(2), s.drop(1), s.contains(p), s.indexOf(p), s + p)
    )
  }

  test("Boolean logic") {
    val bools = List(true, false)
    checkBools(pairs(bools, bools))((a, b) => (a && b, a || b, !a, a ^ b, a == b, a != b, a.toString))
  }

  test("Option operations") {
    val opts = List(None, Some(-3), Some(0), Some(3), Some(10))
    val all = pairs(opts, opts)
    checkOpts(all)((o, _) => (o.getOrElse(0), o.map(_ + 1), o.isDefined, o.isEmpty, o.contains(3)))
    checkOpts(all)((o, _) => (o.exists(_ > 2), o.forall(_ > 2), o.fold(-1)(_ * 2), o.filter(_ > 0), o.toString))
    checkOpts(all)((a, b) => (a == b, a != b, a.orElse(b)))
    checkOpts(all)((o, _) =>
      (o.flatMap(x => if x > 0 then Some(x * 10) else None), o.filterNot(_ > 0), o.orElse(Some(99)))
    )
  }

  test("conditionals and pattern matching") {
    checkInts(pairs(small, small))((a, _) => if a > 5 then "big" else if a < 0 then "neg" else "small")
    checkInts(pairs(small, small))((a, b) =>
      a match
        case 0 => 100
        case 1 | 2 => 200
        case x if x < 0 => -x + b
        case x => x * 2
    )
    checkOpts(pairs(List(None, Some(1), Some(5)), List(None, Some(2))))((o, p) =>
      (o, p) match
        case (Some(x), Some(y)) if x > y => s"big $x"
        case (Some(x), _) => s"small $x"
        case (None, Some(y)) => s"only $y"
        case (None, None) => "none"
    )
  }

  test("dates") {
    checkDates(pairs(dates, List(1, -1, 13, 0)))((d, n) =>
      (d.plusDays(n), d.minusDays(n * 40), d.plusMonths(n), d.minusMonths(n), d.plusYears(n), d.plusWeeks(n))
    )
    checkDates(dates.map((_, 0)))((d, _) =>
      (d.getYear, d.getMonthValue, d.getDayOfMonth, d.getDayOfYear, d.toEpochDay, d.toString)
    )
    checkDates(dates.map((_, 0)))((d, _) => (d.atStartOfDay, d.atTime(13, 45), LocalDate.ofEpochDay(d.toEpochDay + 1)))
    loadDates(dates.zipWithIndex)
    val rows = run(db {
      table[Dates].flatMap(a => table[Dates].map(b => (a.a, b.a, a.a.isBefore(b.a), a.a.isAfter(b.a), a.a == b.a)))
    })
    assertEquals(
      rows.sortBy(r => (r._1, r._2)),
      (for a <- dates; b <- dates yield (a, b, a.isBefore(b), a.isAfter(b), a == b)).sortBy(r => (r._1, r._2))
    )
    assertEquals(run(db { table[Dates].sortBy(_.a).map(_.a) }), dates.sorted)
  }

  test("date-times and times") {
    val dts = for d <- dates.take(3); t <- times yield d.atTime(t)
    checkDateTimes(pairs(dts, List(1, -30)))((t, n) =>
      (t.plusHours(n), t.minusMinutes(n * 90), t.plusSeconds(n), t.plusDays(n), t.plusMonths(n))
    )
    checkDateTimes(dts.map((_, 0)))((t, _) =>
      (t.toLocalDate, t.toLocalTime, t.getHour, t.getMinute, t.getSecond, t.getYear, t.toString)
    )
    checkTimes(times.map((_, 13)))((t, n) => (t.plusHours(n), t.minusMinutes(n), t.getHour, t.toString))
    loadDateTimes(dts.zipWithIndex)
    assertEquals(run(db { table[DateTimes].sortBy(_.a).map(_.a) }), dts.sorted)
  }

  test("instants") {
    checkInstants(instants.map((_, 90L)))((i, n) =>
      (i.plusSeconds(n), i.minusMillis(n), i.getEpochSecond, i.toEpochMilli, i.toString)
    )
    checkInstants(instants.map(i => (i, i.getEpochSecond)))((i, s) =>
      (Instant.ofEpochSecond(s), Instant.ofEpochMilli(i.toEpochMilli), i.isBefore(Instant.ofEpochSecond(s)))
    )
  }
