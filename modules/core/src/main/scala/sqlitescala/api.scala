package sqlitescala

/** Compiles `body` to one SQL statement.
  *
  * Values computed outside the database (anything that does not depend on rows) are evaluated in Scala and sent as
  * parameters. The result type depends on `body`:
  *   - `Query[A]` gives `Sql[List[A]]`
  *   - `query.head` or a scalar expression gives `Sql[A]`
  *   - `query.headOption` gives `Sql[Option[A]]`
  *   - `insert`, `update`, `set`, `delete` give `Sql[Int]` (affected rows)
  *   - `insert(...).returning(f)` gives `Sql[B]`; `update(...).returning(f)` and `delete.returning(f)` give
  *     `Sql[List[B]]`
  */
transparent inline def db[A](inline body: A): Sql[?] = ${ internal.Macros.db('body) }

/** The table definition (name, columns, keys) derived from the case class `A`. */
inline def tableDef[A]: TableDef[A] = ${ internal.Macros.tableDef[A] }

/** Turns a Scala function into a SQL function, callable inside `db { ... }` and triggers with `f.call(...)`.
  *
  * {{{
  * val slug = sqlFunction { (s: String) => s.trim.toLowerCase.replaceAll("[^a-z0-9]+", "-") }
  * db.register(slug)
  * db { table[Post].map(p => slug.call(p.title)) }
  * }}}
  *
  * The SQL name is the name of the enclosing `val` in snake_case (`slug`); use [[sqlFunction.named]] to choose it. The
  * body is ordinary Scala and runs in the application, called by SQLite. Arguments and results use the supported column
  * types; `Option` parameters receive `None` for SQL `NULL`.
  */
object sqlFunction:
  transparent inline def apply[F](inline f: F): ScalarFunction =
    ${ internal.Macros.sqlFunction('f, '{ "" }, '{ false }) }

  /** A function that always returns the same result for the same arguments, so SQLite may use it in indexes, CHECK
    * constraints and generated columns, and factor out repeated calls.
    */
  transparent inline def deterministic[F](inline f: F): ScalarFunction =
    ${ internal.Macros.sqlFunction('f, '{ "" }, '{ true }) }

  /** Like `sqlFunction { ... }`, with an explicit SQL name. `name` and `deterministic` must be literals. */
  transparent inline def named[F](inline name: String, inline deterministic: Boolean = false)(inline f: F)
      : ScalarFunction =
    ${ internal.Macros.sqlFunction('f, 'name, 'deterministic) }

/** Turns a Scala fold into a SQL aggregate function, callable with `f.call(query)`, also on the rows of a group:
  *
  * {{{
  * val product = sqlAggregate(1.0)((acc, x: Double) => acc * x)(identity)
  * db { table[Rate].groupBy(_.year).map((year, rs) => (year, product.call(rs.map(_.factor)))) }
  * }}}
  *
  * `init` is evaluated once per group; `step` adds a value (a tuple for several arguments), `finish` gives the result.
  * An empty query gives `finish(init)`, like `foldLeft`.
  */
object sqlAggregate:
  transparent inline def apply[S, A, R](inline init: S)(inline step: (S, A) => S)(inline finish: S => R)
      : AggregateFunction =
    ${ internal.Macros.sqlAggregate[S, A, R]('init, 'step, 'finish, '{ "" }, '{ false }) }

  /** Like `sqlAggregate(...)`, with an explicit SQL name. `name` and `deterministic` must be literals. */
  transparent inline def named[S, A, R](inline name: String, inline deterministic: Boolean = false)(inline init: S)(
      inline step: (S, A) => S
  )(inline finish: S => R): AggregateFunction =
    ${ internal.Macros.sqlAggregate[S, A, R]('init, 'step, 'finish, 'name, 'deterministic) }

/** Starts the definition of a trigger on the table of `A`:
  *
  * {{{
  * val auditBalance = trigger[Account].afterUpdate { (old, cur) =>
  *   if old.balanceCents != cur.balanceCents then
  *     table[Audit].insertPartial((accountId = cur.id, delta = cur.balanceCents - old.balanceCents))
  * }
  * }}}
  *
  * The trigger name is the name of the enclosing `val` in snake_case, or the one given with `named`. The body runs in
  * SQLite: it can contain inserts, updates, deletes, `abort("message")`, local vals and `if` without side effects in
  * the condition. A body made of a single `if` becomes the `WHEN` clause.
  */
def trigger[A]: TriggerOn[A, ""] = new TriggerOn[A, ""]

final class TriggerOn[A, N <: String]:
  /** Gives the trigger an explicit name (a literal). */
  def named[M <: String & Singleton](@annotation.unused name: M): TriggerOn[A, M] = new TriggerOn[A, M]

  inline def beforeInsert(inline body: A => Unit): Trigger =
    ${ internal.Macros.trigger[A, N]('body, '{ "BEFORE INSERT" }, '{ () }) }
  inline def afterInsert(inline body: A => Unit): Trigger =
    ${ internal.Macros.trigger[A, N]('body, '{ "AFTER INSERT" }, '{ () }) }

  /** `body(old, new)` */
  inline def beforeUpdate(inline body: (A, A) => Unit): Trigger =
    ${ internal.Macros.trigger[A, N]('body, '{ "BEFORE UPDATE" }, '{ () }) }

  /** `body(old, new)` */
  inline def afterUpdate(inline body: (A, A) => Unit): Trigger =
    ${ internal.Macros.trigger[A, N]('body, '{ "AFTER UPDATE" }, '{ () }) }

  /** Fires only when one of `columns` (a field or a tuple of fields) is updated. `body(old, new)` */
  inline def beforeUpdateOf[C](inline columns: A => C)(inline body: (A, A) => Unit): Trigger =
    ${ internal.Macros.trigger[A, N]('body, '{ "BEFORE UPDATE" }, 'columns) }

  /** Fires only when one of `columns` (a field or a tuple of fields) is updated. `body(old, new)` */
  inline def afterUpdateOf[C](inline columns: A => C)(inline body: (A, A) => Unit): Trigger =
    ${ internal.Macros.trigger[A, N]('body, '{ "AFTER UPDATE" }, 'columns) }

  inline def beforeDelete(inline body: A => Unit): Trigger =
    ${ internal.Macros.trigger[A, N]('body, '{ "BEFORE DELETE" }, '{ () }) }
  inline def afterDelete(inline body: A => Unit): Trigger =
    ${ internal.Macros.trigger[A, N]('body, '{ "AFTER DELETE" }, '{ () }) }
