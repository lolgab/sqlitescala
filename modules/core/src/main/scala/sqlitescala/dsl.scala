package sqlitescala

import scala.annotation.compileTimeOnly

private inline val InSql = "can only be used inside db { ... } or a trigger"

/** The rows of the table mapped by the case class `A` (see [[tableName]], [[columnName]], [[primaryKey]]). The case
  * classes can be written by hand or generated from a database with `sqlitescala.TableGenerator`.
  */
@compileTimeOnly("table[A] " + InSql)
def table[A]: Table[A] = throw new NotImplementedError

/** Calls any SQL function by name, for functionality sqlitescala does not translate itself. `name` must be a literal.
  * The result type `A` must be given explicitly.
  * {{{
  * call[Long]("random")()
  * call[String]("hex")(user.email)
  * }}}
  */
@compileTimeOnly("call " + InSql)
def call[A](name: String)(args: Any*): A = throw new NotImplementedError

/** Inside a trigger, aborts the statement that fired it with `RAISE(ABORT, message)`. `message` must be a literal or a
  * constant.
  */
@compileTimeOnly("abort can only be used inside a trigger")
def abort(message: String): Nothing = throw new NotImplementedError

extension (s: String)
  /** SQL `LIKE`: `%` matches any sequence, `_` one character. Case-insensitive for ASCII letters only. */
  @compileTimeOnly("like " + InSql)
  def like(pattern: String): Boolean = throw new NotImplementedError

  /** SQL `GLOB`: Unix wildcards (`*`, `?`, `[...]`), case-sensitive. */
  @compileTimeOnly("glob " + InSql)
  def glob(pattern: String): Boolean = throw new NotImplementedError

/** A database query. It behaves like an immutable Scala collection: the macros translate the operations to SQL. It can
  * not be evaluated outside `db { ... }` or a trigger.
  */
sealed trait Query[A]:
  private inline val Msg = "Query operations " + InSql

  @compileTimeOnly(Msg) def filter(p: A => Boolean): Query[A]
  @compileTimeOnly(Msg) def filterNot(p: A => Boolean): Query[A]
  @compileTimeOnly(Msg) def withFilter(p: A => Boolean): Query[A]
  @compileTimeOnly(Msg) def map[B](f: A => B): Query[B]
  @compileTimeOnly(Msg) def flatMap[B](f: A => Query[B]): Query[B]
  @compileTimeOnly(Msg) def sortBy[B](f: A => B)(using ord: Ordering[B]): Query[A]
  @compileTimeOnly(Msg) def take(n: Int): Query[A]
  @compileTimeOnly(Msg) def drop(n: Int): Query[A]
  @compileTimeOnly(Msg) def slice(from: Int, until: Int): Query[A]
  @compileTimeOnly(Msg) def distinct: Query[A]

  @compileTimeOnly(Msg) def size: Int
  @compileTimeOnly(Msg) def length: Int
  @compileTimeOnly(Msg) def count(p: A => Boolean): Int
  @compileTimeOnly(Msg) def isEmpty: Boolean
  @compileTimeOnly(Msg) def nonEmpty: Boolean
  @compileTimeOnly(Msg) def exists(p: A => Boolean): Boolean
  @compileTimeOnly(Msg) def forall(p: A => Boolean): Boolean
  @compileTimeOnly(Msg) def contains(elem: A): Boolean
  @compileTimeOnly(Msg) def head: A
  @compileTimeOnly(Msg) def headOption: Option[A]
  @compileTimeOnly(Msg) def sum[B >: A](using num: Numeric[B]): B
  @compileTimeOnly(Msg) def max[B >: A](using ord: Ordering[B]): A
  @compileTimeOnly(Msg) def min[B >: A](using ord: Ordering[B]): A
  @compileTimeOnly(Msg) def maxOption[B >: A](using ord: Ordering[B]): Option[A]
  @compileTimeOnly(Msg) def minOption[B >: A](using ord: Ordering[B]): Option[A]
  @compileTimeOnly(Msg) def maxBy[B](f: A => B)(using ord: Ordering[B]): A
  @compileTimeOnly(Msg) def minBy[B](f: A => B)(using ord: Ordering[B]): A
  @compileTimeOnly(Msg) def maxByOption[B](f: A => B)(using ord: Ordering[B]): Option[A]
  @compileTimeOnly(Msg) def minByOption[B](f: A => B)(using ord: Ordering[B]): Option[A]

  /** The arithmetic mean, `None` for an empty query. */
  @compileTimeOnly(Msg) def average[B >: A](using num: Numeric[B]): Option[Double]

  @compileTimeOnly(Msg) def groupBy[K](f: A => K): Query[(K, Query[A])]
  @compileTimeOnly(Msg) def join[B](other: Query[B])(on: (A, B) => Boolean): Query[(A, B)]
  @compileTimeOnly(Msg) def leftJoin[B](other: Query[B])(on: (A, B) => Boolean): Query[(A, Option[B])]

  /** `UNION ALL` */
  @compileTimeOnly(Msg) def ++(other: Query[A]): Query[A]

  /** `UNION ALL` */
  @compileTimeOnly(Msg) def concat(other: Query[A]): Query[A]

  /** Multiset intersection, like Scala collections: each row is kept as many times as it occurs in both queries. */
  @compileTimeOnly(Msg) def intersect(other: Query[A]): Query[A]

  /** Multiset difference, like Scala collections: each row of `other` removes one occurrence. */
  @compileTimeOnly(Msg) def diff(other: Query[A]): Query[A]

  /** Updates the rows of a filtered table. `f` must be `row => row.copy(field = ..., ...)`. Used as a statement it
    * returns the number of updated rows.
    */
  @compileTimeOnly(Msg) def update(f: A => A): Mutation[A]

  /** Updates some columns of the rows of a filtered table. `f` returns a named tuple of the new values:
    * `table[Account].filter(_.id == 1L).set(a => (balanceCents = a.balanceCents + 1))`. Used as a statement it returns
    * the number of updated rows.
    */
  @compileTimeOnly(Msg) def set[F](f: A => F): Mutation[A]

  /** Deletes the rows of a filtered table. Used as a statement it returns the number of deleted rows. */
  @compileTimeOnly(Msg) def delete: Mutation[A]

/** The rows of a table. */
sealed trait Table[A] extends Query[A]:
  private inline val Msg = "Table operations " + InSql

  @compileTimeOnly(Msg) def insert(row: A): Insert[A]

  /** Inserts a row giving only some columns, as a named tuple; the others get their default (generated keys, NULL):
    * `table[Account].insertPartial((owner = "bob", balanceCents = 0L))`.
    */
  @compileTimeOnly(Msg) def insertPartial[F](fields: F): Insert[A]

/** An `INSERT` statement. Used as a statement it returns the number of inserted rows. */
sealed trait Insert[A]:
  private inline val Msg = "Insert operations " + InSql

  /** `ON CONFLICT DO NOTHING`: a row that violates a unique constraint is skipped. */
  @compileTimeOnly(Msg) def onConflictIgnore: Insert[A]

  /** Upsert: when the row conflicts with an existing one on the unique `target` columns (a field or a tuple of fields),
    * updates the existing row instead. `f(current, proposed)` returns a named tuple of the new values:
    * {{{
    * table[Stock].insert(s).onConflictUpdate(_.sku)((cur, s) => (quantity = cur.quantity + s.quantity))
    * }}}
    */
  @compileTimeOnly(Msg) def onConflictUpdate[K, F](target: A => K)(f: (A, A) => F): Insert[A]

  /** `RETURNING ...`: a value computed from the inserted row, including generated columns. With [[onConflictIgnore]]
    * the result is optional.
    */
  @compileTimeOnly(Msg) def returning[B](f: A => B): B

/** An `UPDATE` or `DELETE` statement. Used as a statement it returns the number of affected rows. */
sealed trait Mutation[A]:
  /** `RETURNING ...`: a value computed from each updated (new values) or deleted row. */
  @compileTimeOnly("returning " + InSql) def returning[B](f: A => B): List[B]
