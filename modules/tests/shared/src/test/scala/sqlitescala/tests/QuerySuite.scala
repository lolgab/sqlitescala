package sqlitescala.tests

import sqlitescala.*

/** `db { ... }` queries: each result is compared with the same operation on Scala collections. */
class QuerySuite extends DbSuite:
  import Data.*

  override def setup(db: Database): Unit = Data.load(db)

  test("select all rows") {
    assertEquals(run(db { table[Account] }).sortBy(_.id), accounts)
    assertEquals(run(db { table[Transfer].sortBy(_.id) }), transfers)
  }

  test("filter with lifted values and string functions") {
    val min = 1000L
    val prefix = "a"
    val result = run(db { table[Account].filter(a => a.balanceCents > min && a.owner.startsWith(prefix)) })
    assertEquals(result.sortBy(_.id), accounts.filter(a => a.balanceCents > min && a.owner.startsWith(prefix)))
  }

  test("filterNot, map to tuples and case classes") {
    val r = run(db { table[Account].filterNot(_.owner == "alice").map(a => (a.id, a.owner.toUpperCase)) })
    assertEquals(r.sortBy(_._1), accounts.filterNot(_.owner == "alice").map(a => (a.id, a.owner.toUpperCase)))
    val copies = run(db { table[Account].map(a => a.copy(owner = a.owner + "!")) })
    assertEquals(copies.sortBy(_.id), accounts.map(a => a.copy(owner = a.owner + "!")))
  }

  test("named tuples") {
    val r = run(db { table[Account].map(a => (id = a.id, cents = a.balanceCents)).filter(_.cents > 1000L) })
    assertEquals(
      r.map(x => (x.id, x.cents)).sorted,
      accounts.filter(_.balanceCents > 1000).map(a => (a.id, a.balanceCents))
    )
  }

  test("sortBy, reverse ordering, take and drop") {
    val r = run(db {
      table[Account].sortBy(a => (a.owner, a.id))(using Ordering[(String, Long)].reverse).drop(1).take(3).map(_.id)
    })
    val expected =
      accounts.sortBy(a => (a.owner, a.id))(using Ordering[(String, Long)].reverse).drop(1).take(3).map(_.id)
    assertEquals(r, expected)
  }

  test("sortBy with per-key directions and Option keys (None first)") {
    val r = run(db {
      table[Account].sortBy(a => (a.email, a.id))(using
        Ordering.Tuple2(using Ordering[Option[String]], Ordering[Long].reverse)
      ).map(_.id)
    })
    val expected = accounts.sortBy(a => (a.email, a.id))(using
      Ordering.Tuple2(using Ordering[Option[String]], Ordering[Long].reverse)
    ).map(_.id)
    assertEquals(r, expected)
    val desc = run(db { table[Account].sortBy(_.email)(using Ordering[Option[String]].reverse).map(_.email) })
    assertEquals(desc, accounts.map(_.email).sorted(using Ordering[Option[String]].reverse))
  }

  test("successive sortBy calls are stable like Scala") {
    val r = run(db { table[Account].sortBy(_.id).sortBy(_.owner).map(_.id) })
    assertEquals(r, accounts.sortBy(_.id).sortBy(_.owner).map(_.id))
  }

  test("take then filter wraps a subquery; drop without take") {
    val r = run(db { table[Account].sortBy(_.id).take(3).filter(_.balanceCents > 100L).map(_.id) })
    assertEquals(r, accounts.sortBy(_.id).take(3).filter(_.balanceCents > 100).map(_.id))
    val n = 2
    assertEquals(run(db { table[Account].sortBy(_.id).drop(n).map(_.id) }), accounts.drop(n).map(_.id))
    assertEquals(run(db { table[Account].sortBy(_.id).take(-1).map(_.id) }), Nil)
  }

  test("slice") {
    val r = run(db { table[Account].sortBy(_.id).slice(1, 3).map(_.id) })
    assertEquals(r, accounts.sortBy(_.id).slice(1, 3).map(_.id))
  }

  test("distinct") {
    val r = run(db { table[Account].map(_.owner).distinct })
    assertEquals(r.sorted, accounts.map(_.owner).distinct.sorted)
    val sorted = run(db { table[Account].map(_.owner).distinct.sortBy(identity) })
    assertEquals(sorted, accounts.map(_.owner).distinct.sorted)
  }

  test("for comprehension join") {
    val r = run(db {
      for
        a <- table[Account]
        t <- table[Transfer] if t.from == a.id
      yield (a.owner, t.amountCents)
    })
    val expected =
      for
        a <- accounts
        t <- transfers if t.from == a.id
      yield (a.owner, t.amountCents)
    assertEquals(r.sorted, expected.sorted)
  }

  test("flatMap over an independent query with take") {
    val r = run(db { table[Account].flatMap(a => table[Transfer].sortBy(_.id).take(2).map(t => (a.id, t.id))) })
    val expected = accounts.flatMap(a => transfers.take(2).map(t => (a.id, t.id)))
    assertEquals(r.sorted, expected.sorted)
  }

  test("join and leftJoin") {
    val inner = run(db { table[Account].join(table[Transfer])((a, t) => a.id == t.to).map((a, t) => (a.id, t.id)) })
    assertEquals(inner.sorted, (for a <- accounts; t <- transfers if a.id == t.to yield (a.id, t.id)).sorted)

    val left = run(db {
      table[Account].leftJoin(table[Transfer])((a, t) => a.id == t.to).map((a, t) => (a.id, t.map(_.amountCents)))
    })
    val expectedLeft = accounts.flatMap { a =>
      val ts = transfers.filter(_.to == a.id)
      if ts.isEmpty then List((a.id, None)) else ts.map(t => (a.id, Some(t.amountCents)))
    }
    assertEquals(left.sorted, expectedLeft.sorted)
  }

  test("leftJoin returning optional rows") {
    val r =
      run(db { table[Account].leftJoin(table[Transfer].filter(_.amountCents > 500L))((a, t) => a.id == t.from) })
    val expected = accounts.flatMap { a =>
      val ts = transfers.filter(t => t.amountCents > 500 && t.from == a.id)
      if ts.isEmpty then List((a, None)) else ts.map(t => (a, Some(t)))
    }
    assertEquals(r.sortBy(x => (x._1.id, x._2.map(_.id))), expected.sortBy(x => (x._1.id, x._2.map(_.id))))
  }

  test("groupBy with aggregates and having") {
    val r = run(db {
      table[Account]
        .groupBy(_.owner)
        .filter((_, g) => g.size >= 1)
        .map((owner, g) =>
          (owner, g.size, g.map(_.balanceCents).sum, g.map(_.balanceCents).max, g.count(_.email.isDefined))
        )
    })
    val expected = accounts
      .groupBy(_.owner)
      .map((owner, g) =>
        (owner, g.size, g.map(_.balanceCents).sum, g.map(_.balanceCents).max, g.count(_.email.isDefined))
      )
      .toList
    assertEquals(r.sortBy(_._1), expected.sortBy(_._1))
  }

  test("groupBy: exists, forall, contains, distinct size, filtered aggregates") {
    val r = run(db {
      table[Account].groupBy(_.owner).map((o, g) =>
        (
          o,
          g.exists(_.balanceCents > 5000L),
          g.forall(_.email.isDefined),
          g.map(_.balanceCents).contains(500L),
          g.map(_.owner).distinct.size,
          g.filter(_.balanceCents > 1000L).map(_.balanceCents).sum
        )
      )
    })
    val expected = accounts.groupBy(_.owner).map((o, g) =>
      (
        o,
        g.exists(_.balanceCents > 5000L),
        g.forall(_.email.isDefined),
        g.map(_.balanceCents).contains(500L),
        g.map(_.owner).distinct.size,
        g.filter(_.balanceCents > 1000L).map(_.balanceCents).sum
      )
    )
    assertEquals(r.sortBy(_._1), expected.toList.sortBy(_._1))
  }

  test("groupBy then filter on the aggregate") {
    val r = run(db { table[Account].groupBy(_.owner).map((o, g) => (o, g.size)).filter(_._2 > 1) })
    assertEquals(r, accounts.groupBy(_.owner).map((o, g) => (o, g.size)).filter(_._2 > 1).toList)
  }

  test("aggregates") {
    assertEquals(run(db { table[Account].size }), accounts.size)
    assertEquals(run(db { table[Account].map(_.balanceCents).sum }), accounts.map(_.balanceCents).sum)
    assertEquals(run(db { table[Account].map(_.balanceCents).max }), accounts.map(_.balanceCents).max)
    assertEquals(run(db { table[Account].map(_.id).min }), accounts.map(_.id).min)
    assertEquals(run(db { table[Account].filter(_.id > 100L).map(_.balanceCents).maxOption }), None)
    assertEquals(run(db { table[Account].filter(_.id > 100L).map(_.balanceCents).sum }), 0L)
    assertEqualsDouble(
      run(db { table[Account].map(_.id).average }).get,
      accounts.map(_.id).sum.toDouble / accounts.size,
      1e-9
    )
    assertEquals(run(db { table[Account].filter(_.id > 100L).map(_.id).average }), None)
    assertEquals(run(db { table[Account].count(_.email.isEmpty) }), accounts.count(_.email.isEmpty))
  }

  test("exists, forall, contains, isEmpty, nonEmpty") {
    assertEquals(run(db { table[Account].exists(_.owner == "bob") }), true)
    assertEquals(run(db { table[Account].forall(_.balanceCents >= 0L) }), true)
    assertEquals(run(db { table[Account].forall(_.balanceCents > 0L) }), false)
    assertEquals(run(db { table[Account].map(_.owner).contains("dave") }), true)
    assertEquals(run(db { table[Account].filter(_.id < 0L).isEmpty }), true)
    assertEquals(run(db { table[Account].nonEmpty }), true)
  }

  test("correlated subqueries") {
    val r = run(db {
      table[Account].map(a =>
        (
          a.id,
          table[Transfer].count(_.from == a.id),
          table[Transfer].filter(_.to == a.id).map(_.amountCents).sum,
          table[Transfer].filter(_.to == a.id).sortBy(_.id).map(_.note).headOption.flatten
        )
      )
    })
    val expected = accounts.map(a =>
      (
        a.id,
        transfers.count(_.from == a.id),
        transfers.filter(_.to == a.id).map(_.amountCents).sum,
        transfers.filter(_.to == a.id).sortBy(_.id).map(_.note).headOption.flatten
      )
    )
    assertEquals(r.sortBy(_._1), expected)
  }

  test("head, headOption, maxBy, minByOption") {
    assertEquals(run(db { table[Account].sortBy(_.id).head }), accounts.minBy(_.id))
    assertEquals(run(db { table[Account].filter(_.id == 3L).headOption }), accounts.find(_.id == 3))
    assertEquals(run(db { table[Account].filter(_.id == 30L).headOption }), None)
    assertEquals(run(db { table[Account].maxBy(_.balanceCents) }), accounts.maxBy(_.balanceCents))
    assertEquals(run(db { table[Account].filter(_.id > 99L).minByOption(_.balanceCents) }), None)
  }

  test("set operations have multiset semantics") {
    val a = run(db { (table[Account].map(_.owner) ++ table[Account].map(_.owner)) })
    assertEquals(a.sorted, (accounts.map(_.owner) ++ accounts.map(_.owner)).sorted)
    val i = run(db { table[Account].map(_.owner).intersect(table[Account].filter(_.id > 2L).map(_.owner)) })
    assertEquals(i.sorted, accounts.map(_.owner).intersect(accounts.filter(_.id > 2).map(_.owner)).sorted)
    val d = run(db { table[Account].map(_.owner).diff(table[Account].filter(_.id == 1L).map(_.owner)) })
    assertEquals(d.sorted, accounts.map(_.owner).diff(accounts.filter(_.id == 1).map(_.owner)).sorted)
    val twice = run(db {
      (table[Account].map(_.email) ++ table[Account].map(_.email)).intersect(table[Account].map(_.email))
    })
    val emails = accounts.map(_.email)
    assertEquals(twice.sorted, (emails ++ emails).intersect(emails).sorted)
  }

  test("Option operations") {
    val r = run(db {
      table[Account].map(a =>
        (a.id, a.email.getOrElse("none"), a.email.map(_.length), a.email.exists(_.endsWith(".com")), a.email.isDefined)
      )
    })
    val expected = accounts.map(a =>
      (a.id, a.email.getOrElse("none"), a.email.map(_.length), a.email.exists(_.endsWith(".com")), a.email.isDefined)
    )
    assertEquals(r.sortBy(_._1), expected)
  }

  test("if and match expressions") {
    val r = run(db {
      table[Account].map { a =>
        val tier = if a.balanceCents > 5000L then "gold" else if a.balanceCents > 0L then "silver" else "none"
        val mail = a.email match
          case Some(e) if e.startsWith("alice") => "alice-mail"
          case Some(_) => "mail"
          case None => "no-mail"
        (a.id, tier, mail)
      }
    })
    val expected = accounts.map { a =>
      val tier = if a.balanceCents > 5000L then "gold" else if a.balanceCents > 0L then "silver" else "none"
      val mail = a.email match
        case Some(e) if e.startsWith("alice") => "alice-mail"
        case Some(_) => "mail"
        case None => "no-mail"
      (a.id, tier, mail)
    }
    assertEquals(r.sortBy(_._1), expected)
  }

  test("string interpolation and concatenation") {
    val r = run(db { table[Account].map(a => s"${a.owner}#${a.id}: " + a.balanceCents + " " + a.email) })
    assertEquals(r.sorted, accounts.map(a => s"${a.owner}#${a.id}: " + a.balanceCents + " " + a.email).sorted)
  }

  inline def richAccounts(inline min: Long) = table[Account].filter(_.balanceCents >= min)

  test("inline def helpers compose") {
    val r = run(db { richAccounts(2000L).map(_.id) })
    assertEquals(r.sorted, accounts.filter(_.balanceCents >= 2000).map(_.id).sorted)
  }

  test("local vals and defs inside db") {
    val r = run(db {
      val rich = table[Account].filter(_.balanceCents > 5000L)
      def label(a: Account) = a.owner + "!"
      rich.map(label)
    })
    assertEquals(r.sorted, accounts.filter(_.balanceCents > 5000).map(_.owner + "!").sorted)
  }

  test("insert, update, delete counts and returning") {
    rollback {
      val id = run(db { table[Transfer].insert(Transfer(0, 3, 4, 100, None)).returning(_.id) })
      assertEquals(id, transfers.map(_.id).max + 1)
      assertEquals(
        run(db { table[Account].filter(_.owner == "alice").update(a => a.copy(balanceCents = a.balanceCents * 2)) }),
        2
      )
      assertEquals(
        run(db { table[Account].filter(_.owner == "alice").map(_.balanceCents) }).sorted,
        accounts.filter(_.owner == "alice").map(_.balanceCents * 2).sorted
      )
      assertEquals(
        run(db {
          table[Account].filter(
            _.owner == "bob"
          ).set(a => (balanceCents = a.balanceCents + 1)).returning(_.balanceCents)
        }),
        List(2001L)
      )
      assertEquals(run(db { table[Transfer].filter(_.id == id).delete }), 1)
      assertEquals(
        run(db { table[Transfer].filter(_.from == 4L).delete.returning(t => (t.id, t.note)) }).sorted,
        List((4L, None), (5L, Some("snack")))
      )
      val existing = accounts.head
      assertEquals(
        run(db { table[Account].insertPartial((id = existing.id, owner = "x", balanceCents = 0L)).onConflictIgnore }),
        0
      )
      assertEquals(
        run(db {
          table[Account].insertPartial((
            id = existing.id,
            owner = "x",
            balanceCents = 0L
          )).onConflictIgnore.returning(_.id)
        }),
        None
      )
    }
  }

  test("upsert") {
    rollback {
      val row = accounts.head.copy(balanceCents = 1)
      run(db {
        table[Account]
          .insertPartial((id = row.id, owner = row.owner, balanceCents = row.balanceCents))
          .onConflictUpdate(_.id)((cur, ex) => (balanceCents = cur.balanceCents + ex.balanceCents))
      })
      assertEquals(
        run(db { table[Account].filter(_.id == 1L).map(_.balanceCents).head }),
        accounts.head.balanceCents + 1
      )
      val created = run(db {
        table[Account]
          .insertPartial((id = 42L, owner = "zed", balanceCents = 7L))
          .onConflictUpdate(_.id)((cur, ex) => (balanceCents = cur.balanceCents + ex.balanceCents))
          .returning(a => (a.id, a.balanceCents))
      })
      assertEquals(created, (42L, 7L))
    }
  }

  test("parameters are bound, not concatenated") {
    val evil = "x'; DROP TABLE account; --"
    assertEquals(run(db { table[Account].filter(_.owner == evil) }), Nil)
    assertEquals(run(db { table[Account].size }), accounts.size)
  }

  test("like and glob") {
    assertEquals(run(db { table[Account].filter(_.owner.like("A%")).map(_.id) }).sorted, List(1L, 5L))
    assertEquals(run(db { table[Account].filter(_.owner.glob("a*")).map(_.id) }).sorted, List(1L, 5L))
    assertEquals(run(db { table[Account].filter(_.owner.glob("A*")).map(_.id) }), Nil)
  }

  test("call any SQL function") {
    assertEquals(
      run(db { table[Account].filter(_.id == 1L).map(a => call[String]("hex")(a.owner)).head }),
      "616C696365"
    )
  }

  test("conditional queries") {
    val all = true
    val r = run(db { if all then table[Account].map(_.id) else table[Account].filter(_.id < 2L).map(_.id) })
    assertEquals(r.sorted, accounts.map(_.id))
  }

  test("transactions roll back on errors") {
    intercept[IllegalStateException] {
      database.transaction {
        run(db { table[Account].filter(_.id == 1L).set(_ => (owner = "changed")) })
        throw new IllegalStateException("boom")
      }
    }
    assertEquals(run(db { table[Account].filter(_.id == 1L).map(_.owner).head }), "alice")
  }
