package sqlitescala.tests

import sqlitescala.*

object Functions:
  val slug = sqlFunction { (s: String) => s.trim.toLowerCase.replaceAll("[^a-z0-9]+", "-") }
  val reverse = sqlFunction.deterministic { (s: String) => s.reverse }
  val describe = sqlFunction.named("describe_account") { (owner: String, cents: Long, email: Option[String]) =>
    s"$owner: ${cents / 100}.${cents % 100}${email.fold("")(e => s" <$e>")}"
  }
  val emailOf = sqlFunction { (u: Option[String]) => u.map(_.toUpperCase) }
  val domain = sqlFunction { (e: Email) => Email(e.value.dropWhile(_ != '@').drop(1)) }
  val answer = sqlFunction { () => 42 }
  val fails = sqlFunction { (x: Long) => if x > 2 then throw new IllegalArgumentException("too big") else x }
  val product = sqlAggregate(1.0)((acc, x: Double) => acc * x)(identity)
  def medianOf(xs: List[Long]): Option[Long] =
    val s = xs.sorted
    if s.isEmpty then None else Some(s(s.size / 2))
  val median = sqlAggregate(List.empty[Long])((acc, x: Long) => x :: acc)(medianOf)
  val weighted = sqlAggregate((0L, 0L))((acc, p: (Long, Long)) => (acc._1 + p._1 * p._2, acc._2 + p._2)) { (s, w) =>
    if w == 0 then 0L else s / w
  }

/** Scala functions called from SQL. */
class FunctionSuite extends DbSuite:
  import Data.*
  import Functions.*

  override def setup(db: Database): Unit =
    Data.load(db)
    db.register(slug, reverse, describe, emailOf, domain, answer, fails, product, median, weighted)

  test("scalar functions run arbitrary Scala code") {
    assertEquals(
      run(db { table[Account].sortBy(_.id).map(a => slug.call(a.owner + " Smith!")) }),
      accounts.map(a => slug(a.owner + " Smith!"))
    )
    assertEquals(run(db { table[Account].sortBy(_.id).map(a => reverse.call(a.owner)) }), accounts.map(_.owner.reverse))
    assertEquals(
      run(db { table[Account].sortBy(_.id).map(a => describe.call(a.owner, a.balanceCents, a.email)) }),
      accounts.map(a => describe(a.owner, a.balanceCents, a.email))
    )
    assertEquals(
      run(db { table[Account].sortBy(_.id).map(a => emailOf.call(a.email)) }),
      accounts.map(a => emailOf(a.email))
    )
    assertEquals(run(db { answer.call() }), 42)
    assertEquals(run(db { table[Account].filter(a => slug.call(a.owner) == "bob").map(_.id) }), List(2L))
  }

  test("Mapped types as arguments and results") {
    assertEquals(run(db { domain.call(Email("a@b.com")) }), Email("b.com"))
  }

  test("errors thrown by the function become SQLite errors") {
    val e = intercept[SqliteException](run(db { table[Account].map(a => fails.call(a.id)) }))
    assert(e.getMessage.contains("too big"), e.getMessage)
  }

  test("aggregates over a query, over groups, empty input") {
    assertEqualsDouble(run(db { product.call(table[Account].filter(_.id < 4L).map(_.id.toDouble)) }), 6.0, 1e-9)
    assertEqualsDouble(run(db { product.call(table[Account].filter(_.id > 99L).map(_.id.toDouble)) }), 1.0, 1e-9)
    val byOwner = run(db { table[Account].groupBy(_.owner).map((o, g) => (o, median.call(g.map(_.balanceCents)))) })
    val expected = accounts.groupBy(_.owner).map((o, g) => (o, medianOf(g.map(_.balanceCents)))).toList
    assertEquals(byOwner.sortBy(_._1), expected.sortBy(_._1))
    val filtered = run(db {
      table[Account].groupBy(_.owner).map((o, g) =>
        (o, median.call(g.filter(_.balanceCents > 600L).map(_.balanceCents)))
      )
    })
    assertEquals(
      filtered.sortBy(_._1),
      accounts.groupBy(_.owner).map((o, g) =>
        (o, medianOf(g.filter(_.balanceCents > 600).map(_.balanceCents)))
      ).toList.sortBy(_._1)
    )
  }

  test("aggregates with several arguments") {
    val r = run(db { weighted.call(table[Transfer].map(t => (t.amountCents, t.from))) })
    val (s, w) = transfers.foldLeft((0L, 0L))((acc, t) => (acc._1 + t.amountCents * t.from, acc._2 + t.from))
    assertEquals(r, s / w)
  }
