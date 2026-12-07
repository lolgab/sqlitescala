# sqlitescala

[![CI](https://github.com/lolgab/sqlitescala/actions/workflows/ci.yml/badge.svg)](https://github.com/lolgab/sqlitescala/actions/workflows/ci.yml)
[![Maven Central](https://img.shields.io/maven-central/v/com.github.lolgab/sqlitescala-core_3)](https://central.sonatype.com/artifact/com.github.lolgab/sqlitescala-core_3)

Write SQLite queries, statements, triggers and SQL functions in plain Scala. Scala 3 macros check them and translate
them to SQL at compile time. It runs on the JVM, Scala Native and Scala.js (Node.js and the browser): SQLite is
embedded, so the same code works everywhere.

```scala
import sqlitescala.*

final case class Account(@primaryKey @generated id: Long, owner: String, balanceCents: Long, email: Option[String])

given Database = Sqlite.open("app.db")
Schema(tableDef[Account]).migrate(summon[Database])

val min = 1000L
val rich: Sql[List[(Long, String)]] =
  db { table[Account].filter(_.balanceCents > min).sortBy(_.owner).map(a => (a.id, a.owner)) }
rich.sql // SELECT t1."id" AS c1, t1."owner" AS c2 FROM "account" AS t1 WHERE (t1."balance_cents" > ?) ORDER BY t1."owner" ASC
rich.run // List[(Long, String)]

val id = db { table[Account].insertPartial((owner = "bob", balanceCents = 0L)).returning(_.id) }.run
db { table[Account].filter(_.id == id).set(a => (balanceCents = a.balanceCents + 100)) }.run
```

Code that can not be translated is a compile error that points at it. Values that do not depend on rows (`min`
above) are computed in Scala and sent as bound parameters.

sqlitescala is the SQLite counterpart of [plscala](https://github.com/lolgab/plscala), which compiles Scala to
PostgreSQL.

## Contents

- [Installation](#installation)
- [Tables](#tables)
- [Generating the case classes from a database](#generating-the-case-classes-from-a-database)
- [Queries: `db { ... }`](#queries-db--)
- [Inserts, upserts, updates and deletes](#inserts-upserts-updates-and-deletes)
- [Scala functions callable from SQL](#scala-functions-callable-from-sql)
- [Triggers](#triggers)
- [Schemas and migrations](#schemas-and-migrations)
- [Running statements](#running-statements)
- [Types](#types)
- [Supported Scala](#supported-scala)
- [Semantics: where SQLite differs from Scala](#semantics-where-sqlite-differs-from-scala)
- [Limitations](#limitations)
- [How it works](#how-it-works)
- [Development](#development)

## Installation

sqlitescala needs Scala 3.9 or newer and SQLite 3.38 or newer, with the math functions (`sqrt`, `pow`, `mod`, ...).

| Platform | Dependency | SQLite |
|---|---|---|
| JVM | `"com.github.lolgab" %% "sqlitescala-driver" % "<version>"` | [sqlite-jdbc](https://github.com/xerial/sqlite-jdbc) 3.54.1.0, with its native library |
| Scala Native | `"com.github.lolgab" %% "sqlitescala-driver" % "<version>"` | The SQLite 3.54 amalgamation, compiled into the binary ([scala-native-sqlite-amalgamation](https://github.com/lolgab/scala-native-sqlite-amalgamation)) |
| Node.js | `"com.github.lolgab" %% "sqlitescala-driver" % "<version>"` | The built-in `node:sqlite` module: Node.js 22.16 or newer |
| Browser (Scala.js) | `"com.github.lolgab" %% "sqlitescala-sqljs" % "<version>"` | [sql.js](https://sql.js.org) (WebAssembly): `npm install sql.js` |
| Any, without a driver | `"com.github.lolgab" %% "sqlitescala-core" % "<version>"` | Bring your own [`Database`](modules/core/src/main/scala/sqlitescala/Database.scala) |

With sbt 1, write `%%%` instead of `%%` for Scala.js and Scala Native.

On Scala Native, enable the math functions when the amalgamation is compiled:

```scala
nativeConfig ~= (_.withCompileOptions(_ :+ "-DSQLITE_ENABLE_MATH_FUNCTIONS"))
```

## Tables

A table is a case class. Names are converted to snake_case; annotations change them:

```scala
@tableName("transfers")
final case class Transfer(
    @primaryKey @generated id: Long,
    @columnName("from_account") from: Long,
    @columnName("to_account") to: Long,
    amountCents: Long,
    note: Option[String]
)
```

- `@primaryKey` on one or several fields;
- `@generated` on a single integer primary key: it becomes `INTEGER PRIMARY KEY`, an alias of the SQLite rowid,
  assigned by the database. Inserts skip it; read it with `returning(_.id)`;
- `@unique` adds a `UNIQUE` constraint;
- `Option[T]` fields are nullable columns.

`tableDef[A]` describes the table and writes its DDL:

```scala
tableDef[Transfer].createDdl
// CREATE TABLE IF NOT EXISTS "transfers" (
//   "id" INTEGER PRIMARY KEY,
//   "from_account" INTEGER NOT NULL,
//   "to_account" INTEGER NOT NULL,
//   "amount_cents" INTEGER NOT NULL,
//   "note" TEXT
// ) STRICT
```

Tables are `STRICT` (SQLite 3.37+): SQLite rejects values of the wrong type. CHECK constraints keep `Boolean`
columns to 0 and 1, `Int` and `Short` columns to their range and `UUID` columns to 16 bytes.

## Generating the case classes from a database

`generateTables` (JVM and Scala Native) reads a database file and writes the annotated case classes:

```
sbt "runMain sqlitescala.generateTables --db app.db --package myapp.db --output src/main/scala/myapp/db/Tables.scala \
  --class products=Product --type products.id=myapp.ProductId --type events.at=java.time.LocalDateTime"
```

- `--class table=Name` chooses a class name (default: the table name in PascalCase);
- `--type table.column=Type` chooses the Scala type of a column: opaque types, types with a `Mapped` instance, dates
  stored as `TEXT` (`Option[...]` is added for nullable columns);
- `--check` exits with status 1 when the file is missing or outdated, without writing it: use it in CI.

`INTEGER` columns become `Long`, `REAL` `Double`, `TEXT` `String` and `BLOB` `Array[Byte]`. The CHECK constraints
written by `tableDef` give back `Boolean`, `Int`, `Short` and `UUID`. `INTEGER PRIMARY KEY` columns are
`@generated`. Columns with `NUMERIC` affinity or without type (`ANY`) are left out and listed. In code,
`TableGenerator.generate(db, config)` returns the same source, for example to check it in a test.

## Queries: `db { ... }`

`db { ... }` compiles its body to one SQL statement. Inside, queries behave like immutable Scala collections:

| Scala | SQL |
|---|---|
| `filter`, `filterNot`, `withFilter`, `if` in for-comprehensions | `WHERE` |
| `map` (to values, tuples, named tuples, case classes) | `SELECT` list |
| `flatMap`, for-comprehensions | `CROSS JOIN` |
| `sortBy` (tuple keys, `Ordering.reverse`, `Ordering.Tuple2(...)`, `Option` keys sorted `None` first) | `ORDER BY` |
| `take`, `drop`, `slice` | `LIMIT`, `OFFSET` |
| `distinct` | `SELECT DISTINCT` |
| `groupBy(k).map((k, rows) => ...)` with `size`, `count`, `sum`, `max`, `min`, `average`, `exists`, `forall`, `contains`, `distinct`, `filter` on the rows | `GROUP BY` with aggregates (`FILTER (WHERE ...)`) |
| `groupBy(...).filter((k, rows) => ...)` | `HAVING` |
| `join(other)((a, b) => ...)`, `leftJoin(other)(...)` (the right side is an `Option`) | `JOIN`, `LEFT JOIN` |
| `++`, `concat`, `intersect`, `diff` (multiset semantics, like Scala) | `UNION ALL`, `INTERSECT`/`EXCEPT` with `row_number()` |
| `size`, `count(p)`, `isEmpty`, `nonEmpty`, `exists`, `forall`, `contains` | `count(*)`, `EXISTS` |
| `sum`, `max`, `min`, `maxOption`, `minOption`, `average` | aggregates |
| `head`, `headOption`, `maxBy`, `minBy`, `maxByOption`, `minByOption` | `ORDER BY ... LIMIT 1` |
| A query inside `map` or `filter` (`table[T].filter(_.a == row.id).size`) | correlated subquery |

The result type follows the body: a `Query[A]` gives `Sql[List[A]]`, `head` or a scalar gives `Sql[A]`,
`headOption` gives `Sql[Option[A]]`.

Expressions support arithmetic, comparisons, `Boolean` logic, `if`/`else`, pattern matching (literals,
alternatives, guards, `Some`/`None`, tuples and case classes), string interpolation, the `Option` API (`map`,
`flatMap`, `getOrElse`, `orElse`, `fold`, `exists`, `forall`, `contains`, `filter`, `isDefined`, ...), `String`
methods, `java.time` arithmetic and accessors, and `math`. Local `val`s and `def`s and your own `inline def`
helpers work too:

```scala
inline def richAccounts(inline min: Long) = table[Account].filter(_.balanceCents >= min)

db {
  for
    a <- richAccounts(1000L)
    t <- table[Transfer] if t.from == a.id
  yield (a.owner, t.amountCents)
}
```

Anything else has an escape hatch: `call[T]("fn")(args*)` calls any SQL function, and
[`sqlFunction`](#scala-functions-callable-from-sql) runs any Scala code. `like` (`LIKE`) and `glob` (`GLOB`) are
extension methods of `String`.

## Inserts, upserts, updates and deletes

```scala
db { table[Account].insert(account) }                                   // Sql[Int]: inserted rows
db { table[Account].insertPartial((owner = "bob", balanceCents = 0L)) } // other columns: generated or NULL
db { table[Account].insert(account).returning(_.id) }                   // Sql[Long]
db { table[Account].insert(account).onConflictIgnore }                  // ON CONFLICT DO NOTHING
db { table[Account].insert(account).onConflictIgnore.returning(_.id) }  // Sql[Option[Long]]

// Upsert: (current row, proposed row) => new values
db {
  table[Stock].insert(s).onConflictUpdate(_.sku)((cur, s) => (quantity = cur.quantity + s.quantity))
}

db { table[Account].filter(_.owner == "bob").update(a => a.copy(balanceCents = a.balanceCents * 2)) } // Sql[Int]
db { table[Account].filter(_.owner == "bob").set(a => (balanceCents = a.balanceCents + 1)) }          // Sql[Int]
db { table[Account].filter(_.email.isEmpty).delete }                                                  // Sql[Int]
db { table[Account].filter(_.email.isEmpty).delete.returning(a => (a.id, a.owner)) }                 // Sql[List[(Long, String)]]
```

`returning` needs SQLite 3.35 or newer.

## Scala functions callable from SQL

SQLite has no server-side language, but it calls functions of the application. `sqlFunction` turns a Scala
function into one:

```scala
val slug = sqlFunction { (s: String) => s.trim.toLowerCase.replaceAll("[^a-z0-9]+", "-") }
val product = sqlAggregate(1.0)((acc, x: Double) => acc * x)(identity)

conn.register(slug, product) // on each connection (conn: Database)

db { table[Post].map(p => slug.call(p.title)) }
db { table[Rate].groupBy(_.year).map((year, rs) => (year, product.call(rs.map(_.factor)))) }
```

- The SQL name is the name of the `val` in snake_case; `sqlFunction.named("name")` chooses it.
- `sqlFunction.deterministic { ... }` marks a function that always returns the same result for the same arguments.
- Parameters and results use the supported [types](#types); an `Option` parameter receives `None` for `NULL`.
- An aggregate is a fold: `sqlAggregate(init)(step)(finish)`. `init` is evaluated for each group; an empty input
  gives `finish(init)`. Several arguments arrive as a tuple: `f.call(q.map(r => (r.a, r.b)))`.
- Exceptions thrown by the function fail the statement with a `SqliteException`.
- Outside SQL, `slug("Hello")` calls the Scala function directly.

Drivers: `org.sqlite.Function` on the JVM, `sqlite3_create_function_v2` on Scala Native, `db.function` and
`db.aggregate` of `node:sqlite`, `create_function` and `create_aggregate` of sql.js.

## Triggers

```scala
val logMovements = trigger[Wallet].afterUpdateOf(_.cents) { (old, cur) =>
  val delta = cur.cents - old.cents
  table[Movement].insertPartial((walletId = cur.id, delta = delta, reason = if delta > 0L then "credit" else "debit"))
}

val guardBalance = trigger[Wallet].named("guard_balance").beforeUpdate { (old, cur) =>
  if old.frozen && cur.cents != old.cents then abort("wallet is frozen")
  if cur.cents < 0L then abort("negative balance")
}
```

```sql
CREATE TRIGGER "guard_balance" BEFORE UPDATE ON "wallet" FOR EACH ROW BEGIN
  SELECT RAISE(ABORT, 'wallet is frozen') WHERE (OLD."frozen" AND (NEW."cents" <> OLD."cents"));
  SELECT RAISE(ABORT, 'negative balance') WHERE (NEW."cents" < 0);
END
```

- Events: `beforeInsert`, `afterInsert` (the new row), `beforeUpdate`, `afterUpdate`, `beforeUpdateOf(columns)`,
  `afterUpdateOf(columns)` (old and new rows), `beforeDelete`, `afterDelete` (the old row).
- The body may contain inserts (and upserts), updates, deletes, `abort("message")`, local `val`s and `if`/`else`.
  A body that is a single `if` becomes the `WHEN` clause, which may read other tables. Other conditions can only
  read the rows of the event, because SQLite evaluates them again for each statement.
- The body runs in SQLite: it can use literal constants (`inline val`, `final val`) and values of objects, which are
  written as literals, but not local variables of the application.
- Install triggers with a `Schema` (below): `migrate` creates missing triggers and recreates changed ones.

## Schemas and migrations

```scala
val schema = Schema(tableDef[Account], tableDef[Transfer], logMovements, guardBalance)

schema.migrate(db)       // creates missing tables and triggers, then verifies; returns the statements it ran
schema.verify(db)        // List[SchemaProblem]: missing tables or columns, wrong types, nullability, keys, ...
schema.migrationScript   // the DDL, for migration tools
```

`migrate` runs in a transaction and never alters or drops columns: when the database differs in ways it can not fix,
it throws `SchemaMismatchException` with the problems. `verify` reads `pragma_table_xinfo`, `pragma_index_list` and
`sqlite_master`, and accepts tables written by hand when their types are compatible (`VARCHAR(80)` for `String`,
`BIGINT` for `Long`).

## Running statements

`Sql[R]` is a value; `sql.run(using db)` runs it and returns `R`. `db.transaction { ... }` runs a block in a
transaction (a savepoint, so transactions nest) and rolls it back when the block throws.

| Platform | Open | Wrap an existing connection |
|---|---|---|
| JVM | `Sqlite.open("app.db")`, `Sqlite.memory()` | `JdbcDatabase(javaSqlConnection)` (sqlite-jdbc; for pools, doobie, Slick) |
| Scala Native | `Sqlite.open("app.db")`, `Sqlite.memory()` | |
| Node.js | `Sqlite.open("app.db")`, `Sqlite.memory()` | |
| Browser | `SqlJs.load().map(sqljs => sqljs.open())` | `SqlJsDatabase(sqlJsDatabase)`; `export()` returns the file |

`Database` is a small interface (`query`, `update`, `executeScript`, `createFunction`, `createAggregate`) over
SQLite storage values: other drivers can implement it.

In the browser, `SqlJs.load(Some(file => s"/assets/$file"))` tells sql.js where `sql-wasm.wasm` is served.

## Types

| Scala | SQLite (`STRICT`) | Notes |
|---|---|---|
| `Short`, `Int`, `Long` | `INTEGER` | `CHECK` keeps `Short` and `Int` in range |
| `Double`, `Float` | `REAL` | `Float` is computed as a double in SQL |
| `Boolean` | `INTEGER` 0/1 | `CHECK (c IN (0, 1))` |
| `String` | `TEXT` | |
| `Array[Byte]` | `BLOB` | |
| `java.util.UUID` | `BLOB` (16 bytes) | most significant byte first |
| `java.time.LocalDate` | `TEXT` `YYYY-MM-DD` | years 0 to 9999 |
| `java.time.LocalTime` | `TEXT` `HH:MM:SS[.fraction]` | fraction without trailing zeros |
| `java.time.LocalDateTime` | `TEXT` `YYYY-MM-DDTHH:MM:SS[.fraction]` | unique text that sorts like the values |
| `java.time.Instant` | `INTEGER` microseconds since the epoch | nanoseconds are truncated |
| `BigDecimal` | `TEXT`, exact, without trailing zeros | equality only: see below |
| `Option[T]` | `NULL` | |
| opaque types | their underlying type | |
| `A` with `given Mapped[A, B]` | the type of `B` | `Mapped.enumByName[E]` stores enums as `TEXT` |

```scala
final case class Email(value: String)
object Email:
  given Mapped[Email, String] = Mapped(Email(_), _.value)
```

`BigDecimal` is stored exactly, but SQLite can not compute with text or order it numerically: arithmetic, ordering,
`sum`, `max`, `min` and `sortBy` on `BigDecimal` are compile errors that suggest storing amounts as `Long` in the
smallest unit (cents). Equality works: `1.50` and `1.5` have the same text.

## Supported Scala

Inside `db { ... }` and triggers: literals; local `val`s and `def`s; `inline def` helpers; tuples, named tuples and
case classes (construction, field access, `copy`); `if`/`else`; `match` with literals, alternatives, guards,
bindings, `Some`/`None`, tuple and case class patterns; `s"..."` and `raw"..."` interpolation.

- Numbers: `+ - * / %`, unary `-`, comparisons, `abs`, `max`, `min`, `sign`, `toInt`, `toLong`, `toDouble`,
  `round`, `floor`, `ceil`, `isWhole`, bitwise `& | ^ ~ << >>` on integers, `math.floorDiv`, `math.floorMod`,
  `math.sqrt`, `pow`, `exp`, `log`, `log10`, `cbrt`, trigonometric functions, `toRadians`, `toDegrees`.
- Strings: `+`, `length`, `isEmpty`, `nonEmpty`, `isBlank`, `toUpperCase`, `toLowerCase`, `trim`, `strip`,
  `stripLeading`, `stripTrailing`, `startsWith`, `endsWith`, `contains`, `indexOf`, `substring`, `take`, `drop`,
  `takeRight`, `dropRight`, `replace`, `*`, `repeat`, `capitalize`, `equalsIgnoreCase`, `toInt`, `toLong`,
  `toDouble`, `toString` of any supported type, `like`, `glob`.
- Dates and times: `plusDays`/`Weeks`/`Months`/`Years`, `plusHours`/`Minutes`/`Seconds` and the `minus` forms,
  `getYear`, `getMonthValue`, `getDayOfMonth`, `getDayOfYear`, `getHour`, `getMinute`, `getSecond`, `toEpochDay`,
  `LocalDate.ofEpochDay`, `toLocalDate`, `toLocalTime`, `atStartOfDay`, `atTime`, `isBefore`, `isAfter`,
  `isEqual`, `LocalDate.of`, `LocalTime.of`, `LocalDateTime.of`; `Instant.plusSeconds`, `plusMillis`,
  `getEpochSecond`, `toEpochMilli`, `Instant.ofEpochSecond`, `Instant.ofEpochMilli`.
- `Option`: see [Queries](#queries-db--). `query.map(_.optionalField).headOption` is ambiguous in SQL (`NULL` means
  both "no row" and `None`): write `.headOption.flatten`.

## Semantics: where SQLite differs from Scala

The translation is faithful where it is cheap; the [semantic tests](modules/tests/shared/src/test/scala/sqlitescala/tests/ExpressionSuite.scala)
compare SQLite with the JVM, Scala Native and Node.js on many inputs. The remaining differences:

- **Integer overflow.** SQLite computes with 64-bit integers. `Int` results are reduced to 32 bits when read, so
  `+`, `-` and `*` agree with Scala (`Int.MaxValue + 1` is `Int.MinValue`), but comparisons and divisions of
  intermediate results that overflow `Int` do not. A `Long` overflow makes SQLite switch to floating point: reading
  such a result throws an `ArithmeticException`, and `sum` fails with "integer overflow".
- **Division by zero** returns `NULL` (Scala throws for integers, and gives infinity or NaN for doubles). Reading it
  into a non-`Option` type fails with a clear message.
- **NaN** does not exist in SQLite (it becomes `NULL`); a NaN literal is a compile error.
- **`%` on doubles** is translated to `mod(a, b)`: SQLite's `%` truncates its operands to integers.
- **Text.** `upper` and `lower` change ASCII letters only. `LIKE` is case-insensitive for ASCII and there is no
  `ILIKE`; `glob` is case-sensitive. `length`, `substr` and `instr` count code points, Scala counts UTF-16 units: they
  agree outside the Basic Multilingual Plane only. Strings sort by UTF-8 bytes (code points). `substring` and
  `take` clamp out-of-range indices instead of throwing. `replace("", x)` returns the string unchanged. `toInt` on
  text that is not a number gives the leading digits or 0 instead of throwing. `trim` removes the code points up to
  U+0020 except NUL.
- **Double to text** (`toString`, interpolation) follows SQLite's format, which differs from Java's for large and
  small exponents and for numbers needing 16 or 17 digits.
- **NULL ordering**: SQLite sorts `NULL` before any value, like Scala sorts `None` before `Some`, in both directions.
- **Equality with `NULL`**: comparisons of optional values use `IS` / `IS NOT`, so `None == None` is true.
- **Dates** are computed with SQLite's date functions. `plusMonths` and `plusYears` clamp the day of month like
  Java (`2024-01-31` plus one month is `2024-02-29`). `LocalDate.now()` inside triggers is the local date of
  SQLite; in `db { ... }` it is computed in Scala.
- **UUID** values sort by their bytes, as unsigned numbers; `UUID.compareTo` compares signed halves.
- **Type affinity.** Tables created by `tableDef` are `STRICT`. Tables written elsewhere may store values of another
  storage class: reading converts integers to doubles and whole doubles to integers, and fails for text in a numeric
  column.
- **`max(a, b)` and `min(a, b)`** become SQLite's scalar `max` and `min`, which return `NULL` when an argument is
  `NULL`.
- **`drop` without `take`** is `LIMIT -1 OFFSET n`.

## Limitations

- `db { ... }` is one statement. Run several statements one after another, in `db.transaction { ... }`.
- SQLite has no `LATERAL` joins: in a `flatMap` (or for-comprehension), a query that depends on the outer row can
  use `filter`, `map` and `sortBy` only; `take`, `drop`, `distinct` and `groupBy` must not depend on it.
- Trigger bodies are limited to DML statements, `abort` (whose message must be a constant, as `RAISE` needs a
  literal) and `if`/`else`.
- sql.js: the `deterministic` flag is ignored, integer arguments of functions are JavaScript numbers (exact up to
  2^53), and functions can not return integers beyond 2^53.
- The generated SQL targets SQLite 3.38; the test suites run on the SQLite versions bundled by the drivers (3.5x).
- No doobie, Slick or cats-effect modules yet: `JdbcDatabase(connection)` runs statements on any sqlite-jdbc
  connection.

## How it works

`db { ... }`, `sqlFunction`, `sqlAggregate`, `trigger` and `tableDef` are macros. The translator walks the typed
Scala tree and maps each value to a *shape*: a scalar SQL expression, a row (case class or tuple) of shapes, an
optional row, or a query. Queries become a small relational IR (select, compound, join), rendered to SQL text with
parameter markers. Sub-expressions that do not depend on rows are lifted: they become `val`s evaluated in Scala, and
their columns become bound parameters. The result row is decoded by a `RowCodec` built at compile time.

## Development

```
sbt --server --batch "jvm/testFull"      # JVM: core, driver, shared suites
sbt --server --batch "js/testFull"       # Node.js (node:sqlite) and sql.js (needs `npm ci`)
sbt --server --batch "native/testFull"   # Scala Native (needs clang)
sbt --server --batch "++3.10.1; jvm/testFull"
```

Every suite runs against in-memory databases: no Docker, no external service. The shared suites
(`modules/tests/shared`) run on the JVM, Scala Native, Node.js and sql.js. After changing the macros, run
`Test/clean`: sbt does not recompile tests when only the macro implementation changes.

`modules/tests/shared/src/test/scala/sqlitescala/tests/generated/Tables.scala` is generated: regenerate it with
`generateTables` (the test prints the expected content) and do not format it.

### Releasing

Push a `v*` tag: the release workflow tests every platform and publishes the Scala 3.9 artifacts to Maven Central with
[sbt-ci-release](https://github.com/sbt/sbt-ci-release). It needs the `PGP_PASSPHRASE`, `PGP_SECRET`,
`SONATYPE_USERNAME` and `SONATYPE_PASSWORD` secrets (a Central Portal user token).

## License

Apache License 2.0.
