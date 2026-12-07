package sqlitescala.tests

import sqlitescala.*

@tableName("legacy")
final case class Legacy(@primaryKey id: Long, name: String, @unique code: String, score: Option[Double])

/** verify and migrate against existing databases. */
class SchemaSuite extends DbSuite:

  test("migrate creates missing tables once") {
    val schema = Schema(tableDef[Account], tableDef[Transfer])
    assertEquals(schema.migrate(database).size, 2)
    assertEquals(schema.migrate(database), Nil)
    assertEquals(schema.verify(database), Nil)
  }

  test("verify reports differences and migrate never alters columns") {
    database.executeScript(
      """CREATE TABLE legacy (id INTEGER PRIMARY KEY, name VARCHAR(20), code TEXT, score TEXT, extra INT NOT NULL)"""
    )
    val schema = Schema(tableDef[Legacy])
    val problems = schema.verify(database)
    assertEquals(
      problems.toSet,
      Set(
        SchemaProblem.NullableColumn("legacy", "name"),
        SchemaProblem.NullableColumn("legacy", "code"),
        SchemaProblem.MissingUnique("legacy", "code"),
        SchemaProblem.WrongColumnType("legacy", "score", "REAL", "TEXT"),
        SchemaProblem.UnmappedRequiredColumn("legacy", "extra")
      )
    )
    val e = intercept[SchemaMismatchException](schema.migrate(database))
    assertEquals(e.problems.toSet, problems.toSet)
  }

  test("a compatible hand-written table verifies") {
    database.executeScript(
      """DROP TABLE "account"; CREATE TABLE "account" (id INTEGER PRIMARY KEY, owner TEXT NOT NULL, balance_cents BIGINT NOT NULL, email TEXT, note TEXT)"""
    )
    assertEquals(Schema(tableDef[Account]).verify(database), Nil)
  }

  test("migrationScript") {
    val script = Schema(tableDef[Account], WalletTriggers.guardBalance).migrationScript
    assert(script.startsWith("CREATE TABLE IF NOT EXISTS \"account\""), script)
    assert(script.contains("CREATE TRIGGER \"guard_balance\""), script)
  }
