package sqlitescala

import scala.compiletime.testing

final case class Item(@primaryKey @generated id: Long, name: String, priceCents: Long, tag: Option[String])

final case class Line(@primaryKey itemId: Long, @primaryKey position: Int, quantity: Int, done: Boolean)

final case class Priced(@primaryKey id: Long, price: BigDecimal)

final case class BadKey(@primaryKey @generated id: String)

object ItemTriggers:
  final val Limit = 1000000L
  val noHugePrices = trigger[Item].beforeInsert { i =>
    if i.priceCents > Limit then abort("price too high")
  }

/** The generated SQL, checked without a database. */
class SqlSuite extends munit.FunSuite:

  test("queries render to parameterized SQL") {
    val min = 10L
    val q =
      db { table[Item].filter(i => i.priceCents > min && i.tag.isDefined).sortBy(_.name).map(i => (i.id, i.name)) }
    assertEquals(
      q.sql,
      """SELECT t1."id" AS c1, t1."name" AS c2 FROM "item" AS t1 WHERE ((t1."price_cents" > ?) AND (t1."tag" IS NOT NULL)) ORDER BY t1."name" ASC"""
    )
    assertEquals(q.fragment.params.toList, List(Param(min, ScalarKind.I64)))
  }

  test("statements") {
    val item = Item(1, "a", 2, None)
    assertEquals(
      db { table[Item].insert(item) }.sql,
      """INSERT INTO "item" ("name", "price_cents", "tag") VALUES (?, ?, ?)"""
    )
    assertEquals(
      db { table[Item].filter(_.id == 1L).update(i => i.copy(priceCents = i.priceCents * 2)) }.sql,
      """UPDATE "item" SET "price_cents" = ("item"."price_cents" * 2) WHERE ("item"."id" = 1)"""
    )
    assertEquals(
      db { table[Item].filter(_.tag.isEmpty).delete }.sql,
      """DELETE FROM "item" WHERE ("item"."tag" IS NULL)"""
    )
    assertEquals(
      db { table[Item].filter(_.tag.isEmpty).delete.returning(_.id) }.sql,
      """DELETE FROM "item" WHERE ("item"."tag" IS NULL) RETURNING "item"."id" AS c1"""
    )
    assertEquals(
      db { table[Item].insert(item).onConflictUpdate(_.id)((cur, i) => (priceCents = cur.priceCents + i.priceCents)) }
        .sql,
      """INSERT INTO "item" ("name", "price_cents", "tag") VALUES (?, ?, ?) ON CONFLICT ("id") DO UPDATE SET "price_cents" = ("item"."price_cents" + excluded."price_cents")"""
    )
  }

  test("set operations and pagination") {
    assertEquals(
      db { table[Item].map(_.name).intersect(table[Item].map(_.name)) }.sql,
      """SELECT s3.c1 AS c1 FROM (SELECT c1, row_number() OVER (PARTITION BY c1) AS rn FROM (SELECT t1."name" AS c1 FROM "item" AS t1) INTERSECT SELECT c1, row_number() OVER (PARTITION BY c1) AS rn FROM (SELECT t2."name" AS c1 FROM "item" AS t2)) AS s3"""
    )
    assertEquals(
      db { table[Item].sortBy(_.id).drop(2).map(_.id) }.sql,
      """SELECT t1."id" AS c1 FROM "item" AS t1 ORDER BY t1."id" ASC LIMIT -1 OFFSET 2"""
    )
  }

  test("groupBy, leftJoin, correlated subqueries, for-comprehensions, Option and strings") {
    assertEquals(
      db {
        table[Item]
          .groupBy(_.tag)
          .filter((_, g) => g.size > 1)
          .map((tag, g) => (tag, g.map(_.priceCents).sum, g.exists(_.name.startsWith("a"))))
      }.sql,
      """SELECT t1."tag" AS c1, COALESCE(sum(t1."price_cents"), 0) AS c2, COALESCE(max(((substr(t1."name", 1, length('a')) = 'a') IS TRUE)), FALSE) AS c3 FROM "item" AS t1 GROUP BY t1."tag" HAVING (count(*) > 1)"""
    )
    assertEquals(
      db {
        table[Item].leftJoin(table[Line])((i, l) => i.id == l.itemId).map((i, l) => (i.name, l.map(_.quantity)))
      }.sql,
      """SELECT t1."name" AS c1, (CASE WHEN (s3.c1 IS TRUE) THEN s3.c4 END) AS c2 FROM "item" AS t1 LEFT JOIN (SELECT TRUE AS c1, t2."item_id" AS c2, t2."position" AS c3, t2."quantity" AS c4, t2."done" AS c5 FROM "line" AS t2) AS s3 ON (t1."id" = s3.c2)"""
    )
    assertEquals(
      db { table[Item].map(i => (i.id, table[Line].filter(_.itemId == i.id).map(_.quantity).sum)) }.sql,
      """SELECT t1."id" AS c1, (SELECT COALESCE(sum(t2."quantity"), 0) AS c1 FROM "line" AS t2 WHERE (t2."item_id" = t1."id")) AS c2 FROM "item" AS t1"""
    )
    assertEquals(
      db { for i <- table[Item]; l <- table[Line].sortBy(_.position).take(2) yield (i.id, l.position) }.sql,
      """SELECT t1."id" AS c1, s4.c2 AS c2 FROM "item" AS t1 CROSS JOIN (SELECT t3."item_id" AS c1, t3."position" AS c2, t3."quantity" AS c3, t3."done" AS c4 FROM "line" AS t3 ORDER BY t3."position" ASC LIMIT 2) AS s4 ORDER BY s4.c2 ASC"""
    )
    assertEquals(
      db { table[Item].map(i => i.tag.map(_.toUpperCase).getOrElse("-") + s" ${i.priceCents / 100}") }.sql,
      """SELECT (COALESCE((CASE WHEN t1."tag" IS NOT NULL THEN upper(t1."tag") END), '-') || (' ' || CAST((t1."price_cents" / 100) AS TEXT))) AS c1 FROM "item" AS t1"""
    )
  }

  test("tables") {
    assertEquals(
      tableDef[Item].createDdl,
      """CREATE TABLE IF NOT EXISTS "item" (
        |  "id" INTEGER PRIMARY KEY,
        |  "name" TEXT NOT NULL,
        |  "price_cents" INTEGER NOT NULL,
        |  "tag" TEXT
        |) STRICT""".stripMargin
    )
    assertEquals(
      tableDef[Line].createDdl,
      """CREATE TABLE IF NOT EXISTS "line" (
        |  "item_id" INTEGER NOT NULL,
        |  "position" INTEGER NOT NULL CHECK ("position" BETWEEN -2147483648 AND 2147483647),
        |  "quantity" INTEGER NOT NULL CHECK ("quantity" BETWEEN -2147483648 AND 2147483647),
        |  "done" INTEGER NOT NULL CHECK ("done" IN (0, 1)),
        |  PRIMARY KEY ("item_id", "position")
        |) STRICT""".stripMargin
    )
  }

  test("triggers") {
    assertEquals(
      ItemTriggers.noHugePrices.createDdl,
      """CREATE TRIGGER "no_huge_prices" BEFORE INSERT ON "item" FOR EACH ROW WHEN (NEW."price_cents" > 1000000) BEGIN
        |  SELECT RAISE(ABORT, 'price too high');
        |END""".stripMargin
    )
  }

  private inline def errorsOf(inline code: String): String = testing.typeCheckErrors(code).map(_.message).mkString("\n")

  private def assertError(errors: String, expected: String)(using munit.Location): Unit =
    assert(errors.contains(expected), s"expected an error containing '$expected', found:\n$errors")

  test("unsupported code is a compile error with a clear message") {
    assertError(errorsOf("db { table[Item].map(i => i.name.split(\",\")) }"), "sqlFunction")
    assertError(errorsOf("db { table[Item].map(i => i.name.matches(\"a.*\")) }"), "has no SQLite equivalent")
    assertError(errorsOf("db { table[Item].groupBy(_.name) }"), "groupBy must be followed by map")
    assertError(errorsOf("db { table[Item].map(i => i.name.hashCode) }"), "can not be translated to SQL")
  }

  test("BigDecimal arithmetic and ordering are compile errors") {
    assertError(errorsOf("db { table[Priced].map(p => p.price + BigDecimal(1)) }"), "Store amounts as Long")
    assertError(errorsOf("db { table[Priced].sortBy(_.price) }"), "Store amounts as Long")
    assertError(errorsOf("db { table[Priced].filter(_.price > BigDecimal(1)) }"), "Store amounts as Long")
    assertError(errorsOf("db { table[Priced].map(_.price).sum }"), "Store amounts as Long")
    assertEquals(errorsOf("db { table[Priced].filter(_.price == BigDecimal(\"1.50\")) }"), "")
  }

  test("queries SQLite can not express") {
    assertError(
      errorsOf("db { table[Item].flatMap(i => table[Item].filter(_.id > i.id).take(1)) }"),
      "SQLite has no LATERAL joins"
    )
    assertError(
      errorsOf("db { table[Item].map(i => table[Item].filter(_.id > i.id).map(_.tag).headOption) }"),
      ".headOption.flatten"
    )
    assertError(errorsOf("db { table[Item].delete; table[Item].delete }"), "single statement")
  }

  test("statements with wrong fields") {
    assertError(errorsOf("db { table[Item].insertPartial((nme = \"x\")) }"), "has no field 'nme'")
    assertError(errorsOf("db { table[Item].insertPartial((name = Some(\"x\"))) }"), "is optional but column name")
    assertError(errorsOf("db { table[Item].sortBy(_.id).delete }"), "works on a table filtered")
  }

  test("tables and functions with unsupported types") {
    assertError(errorsOf("tableDef[BadKey]"), "SQLite only generates a single integer primary key")
    assertError(errorsOf("val f = sqlFunction { (xs: List[Int]) => xs.size }"), "can not be stored in SQLite")
  }

  test("trigger bodies") {
    assertError(
      errorsOf("def t(limit: Long) = trigger[Item].afterInsert(i => table[Item].filter(_.priceCents > limit).delete)"),
      "defined outside the trigger"
    )
    assertError(
      errorsOf(
        "val t = trigger[Item].afterInsert { i => table[Item].filter(_.id == i.id).delete; if table[Item].size > 1 then abort(\"x\") }"
      ),
      "make the `if` the whole body"
    )
    assertError(errorsOf("val t = trigger[Item].afterInsert(i => abort(i.name))"), "constant message")
    assertError(
      errorsOf("val t = trigger[Item].afterInsert(i => table[Item].insert(i).returning(_.id))"),
      "returning can not be used in a trigger"
    )
  }
