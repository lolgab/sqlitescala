package sqlitescala.tests

import sqlitescala.*

final case class Wallet(@primaryKey @generated id: Long, owner: String, cents: Long, frozen: Boolean)
final case class Movement(@primaryKey @generated id: Long, walletId: Long, delta: Long, reason: String)
final case class Tombstone(@primaryKey walletId: Long, owner: String)
final case class Counter(@primaryKey name: String, value: Long)

object WalletTriggers:
  inline val Frozen = "wallet is frozen"

  /** Logs every balance change. */
  val logMovements = trigger[Wallet].afterUpdateOf(_.cents) { (old, cur) =>
    val delta = cur.cents - old.cents
    table[Movement].insertPartial((walletId = cur.id, delta = delta, reason = if delta > 0L then "credit" else "debit"))
  }

  /** Refuses changes to frozen wallets and negative balances. */
  val guardBalance = trigger[Wallet].named("guard_balance").beforeUpdate { (old, cur) =>
    if old.frozen && cur.cents != old.cents then abort(Frozen)
    if cur.cents < 0L then abort("negative balance")
  }

  /** The WHEN clause can read other tables. */
  val countBig = trigger[Wallet].afterInsert { w =>
    if w.cents > 1000L && table[Wallet].count(_.cents > 1000L) > 1 then
      table[Counter].insert(Counter("big", 0L)).onConflictUpdate(_.name)((c, _) => (value = c.value + 1L))
  }

  val remember = trigger[Wallet].afterDelete { old =>
    table[Tombstone].insert(Tombstone(old.id, old.owner))
    table[Movement].filter(_.walletId == old.id).delete
  }

/** Triggers written in Scala and installed with migrate. */
class TriggerSuite extends DbSuite:
  import WalletTriggers.*

  val schema = Schema(
    tableDef[Wallet],
    tableDef[Movement],
    tableDef[Tombstone],
    tableDef[Counter],
    logMovements,
    guardBalance,
    countBig,
    remember
  )

  override def setup(db: Database): Unit = schema.migrate(db)

  test("the generated DDL") {
    assertEquals(
      guardBalance.createDdl,
      """CREATE TRIGGER "guard_balance" BEFORE UPDATE ON "wallet" FOR EACH ROW BEGIN
        |  SELECT RAISE(ABORT, 'wallet is frozen') WHERE (OLD."frozen" AND (NEW."cents" <> OLD."cents"));
        |  SELECT RAISE(ABORT, 'negative balance') WHERE (NEW."cents" < 0);
        |END""".stripMargin
    )
    assertEquals(logMovements.name, "log_movements")
    assert(logMovements.createDdl.contains("""AFTER UPDATE OF "cents" ON "wallet""""), logMovements.createDdl)
  }

  test("triggers run on insert, update and delete") {
    val id = run(db { table[Wallet].insertPartial((owner = "ann", cents = 100L, frozen = false)).returning(_.id) })
    run(db { table[Wallet].filter(_.id == id).set(w => (cents = w.cents + 50L)) })
    run(db { table[Wallet].filter(_.id == id).set(w => (cents = w.cents - 20L)) })
    run(db { table[Wallet].filter(_.id == id).set(_ => (owner = "anne")) })
    assertEquals(
      run(db { table[Movement].sortBy(_.id).map(m => (m.walletId, m.delta, m.reason)) }),
      List((id, 50L, "credit"), (id, -20L, "debit"))
    )
    val e = intercept[SqliteException](run(db { table[Wallet].filter(_.id == id).set(_ => (cents = -1L)) }))
    assert(e.getMessage.contains("negative balance"), e.getMessage)
    run(db { table[Wallet].filter(_.id == id).set(_ => (frozen = true)) })
    val frozen = intercept[SqliteException](run(db { table[Wallet].filter(_.id == id).set(_ => (cents = 1L)) }))
    assert(frozen.getMessage.contains(Frozen), frozen.getMessage)
    run(db { table[Wallet].filter(_.id == id).delete })
    assertEquals(run(db { table[Tombstone] }), List(Tombstone(id, "anne")))
    assertEquals(run(db { table[Movement].size }), 0)
  }

  test("WHEN clause reading other tables, upsert in a trigger") {
    run(db { table[Wallet].insertPartial((owner = "b", cents = 5000L, frozen = false)) })
    assertEquals(run(db { table[Counter] }), Nil)
    run(db { table[Wallet].insertPartial((owner = "c", cents = 6000L, frozen = false)) })
    run(db { table[Wallet].insertPartial((owner = "d", cents = 7000L, frozen = false)) })
    assertEquals(run(db { table[Counter] }), List(Counter("big", 1L)))
  }

  test("migrate recreates changed triggers and verify reports them") {
    database.executeScript(
      """DROP TRIGGER "guard_balance"; CREATE TRIGGER "guard_balance" BEFORE UPDATE ON "wallet" BEGIN SELECT 1; END"""
    )
    assertEquals(schema.verify(database), List(SchemaProblem.OutdatedTrigger("guard_balance")))
    assertEquals(schema.migrate(database), List(guardBalance.dropDdl, guardBalance.createDdl))
    assertEquals(schema.verify(database), Nil)
  }
