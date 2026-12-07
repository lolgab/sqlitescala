package sqlitescala.tests

import sqlitescala.*
import sqlitescala.tests.generated.*

import java.time.LocalDateTime
import java.util.UUID

/** Case classes generated from a database by TableGenerator (see generated/Tables.scala). */
class GeneratedTablesSuite extends DbSuite:

  private def file(path: String): String = Env.readFile(s"${BuildInfo.baseDirectory}/$path")

  val config = TableGenerator.Config(
    packageName = "sqlitescala.tests.generated",
    classNames = Map("products" -> "Product"),
    columnTypes = Map(
      "products.id" -> "ProductId",
      "order_items.product_id" -> "ProductId",
      "events.at" -> "java.time.LocalDateTime"
    )
  )

  override def setup(db: Database): Unit =
    db.executeScript(file("modules/tests/shared/src/test/resources/generated-schema.sql"))

  test("the committed classes are byte-identical to the generator output") {
    val committed = file("modules/tests/shared/src/test/scala/sqlitescala/tests/generated/Tables.scala")
    assertEquals(TableGenerator.generate(database, config), committed)
    assertEquals(
      TableGenerator.unsupportedColumns(database),
      List("events.score (NUMERIC)", "products.metadata (ANY)")
    )
  }

  test("verify accepts the generated classes") {
    assertEquals(
      Schema(tableDef[Product], tableDef[Customers], tableDef[OrderItems], tableDef[Events]).verify(database),
      Nil
    )
  }

  test("generated keys, defaults, quoted and keyword columns") {
    rollback {
      val pen = run(db {
        table[Product].insertPartial((name = "pen", priceCents = 150L)).returning(p => (p.id, p.stock, p.active))
      })
      assertEquals((pen._2, pen._3), (0, true))
      val book =
        run(db { table[Product].insert(Product(ProductId(0), "book", 1200L, Some("paper"), 3, false)).returning(_.id) })
      assert(book.value > pen._1.value)
      val c = run(db { table[Customers].insertPartial((email = "ann@example.com", `type` = "vip")).returning(_.id) })
      run(db { table[Customers].insertPartial((email = "bob@example.com", displayName = Some("Bob"))) })
      assertEquals(
        run(db { table[Customers].sortBy(_.id).map(c => (c.email, c.`type`, c.displayName)) }),
        List(("ann@example.com", "vip", None), ("bob@example.com", "regular", Some("Bob")))
      )
      assertEquals(run(db { table[Customers].filter(_.id == c).set(c => (`type` = c.`type` + "!")) }), 1)
      val order = UUID.fromString("00000000-0000-4000-8000-000000000001")
      run(db { table[OrderItems].insert(OrderItems(order, 1L, book, 2, Some(0.5))) })
      val joined = run(db {
        table[OrderItems].join(table[Product])((i, p) => i.productId == p.id).map((i, p) =>
          (i.orderId, p.name, i.quantity)
        )
      })
      assertEquals(joined, List((order, "book", 2.toShort)))
      val at = LocalDateTime.of(2024, 5, 6, 7, 8, 9)
      run(db { table[Events].insert(Events(at, None)) })
      assertEquals(run(db { table[Events].map(_.at.plusDays(1)) }), List(at.plusDays(1)))
    }
  }
