package sqlitescala.tests

import sqlitescala.*

/** A suite with its own in-memory database, opened on first use. */
abstract class DbSuite extends munit.FunSuite:

  /** Creates the tables and data of the suite. */
  def setup(db: Database): Unit = ()

  private var opened = false

  lazy val database: Database =
    val d = Env.open()
    opened = true
    setup(d)
    d

  given Database = database

  override def munitFixtures: Seq[munit.AnyFixture[?]] = Env.fixtures

  override def afterAll(): Unit = if opened then database.close()

  def run[R](sql: Sql[R]): R = sql.run(using database)

  /** Runs `body` and undoes its changes. */
  def rollback[A](body: => A): A =
    database.executeScript("SAVEPOINT test_rollback")
    try body
    finally database.executeScript("ROLLBACK TO test_rollback; RELEASE test_rollback")
