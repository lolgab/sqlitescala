package sqlitescala

/** A compiled statement, ready to be run on a [[Database]] with `sql.run(using db)`.
  *
  * `R` is the Scala result of running it: `List[A]` for queries, `A` for single values, `Option[A]` for optional
  * values, `Int` (affected rows) for inserts, updates and deletes.
  */
sealed trait Sql[R]:
  def fragment: Fragment

  /** The SQL text with `?` placeholders. */
  def sql: String = fragment.sql

  def map[B](f: R => B): Sql[B] = Sql.Mapped(this, f)

  /** Runs the statement. It does not open a transaction: see [[Database.transaction]]. */
  def run(using db: Database): R = Sql.run(this, db)

  override def toString: String = fragment.toString

object Sql:
  /** Returns every row. */
  final case class Many[A](fragment: Fragment, row: RowCodec[A]) extends Sql[List[A]]

  /** Returns exactly one row; running it fails if the statement returns zero or several rows. */
  final case class Unique[A](fragment: Fragment, row: RowCodec[A]) extends Sql[A]

  /** Returns zero or one row; running it fails if the statement returns several rows. */
  final case class Optional[A](fragment: Fragment, row: RowCodec[A]) extends Sql[Option[A]]

  /** Returns the number of affected rows. */
  final case class Count(fragment: Fragment) extends Sql[Int]

  /** Returns nothing (DDL and other utility statements). */
  final case class Execute(fragment: Fragment) extends Sql[Unit]

  final case class Mapped[A, B](underlying: Sql[A], f: A => B) extends Sql[B]:
    def fragment: Fragment = underlying.fragment

  /** Runs `sql` as is. Use it for DDL or for statements sqlitescala can not express. */
  def execute(sql: String): Sql[Unit] = Execute(Fragment(sql))

  /** Thrown when a [[Unique]] or [[Optional]] statement returns an unexpected number of rows. */
  final class UnexpectedRowCount(val expected: String, val actual: Int, val sql: String)
      extends RuntimeException(s"Expected $expected but the statement returned $actual rows: $sql")

  private def rows[A](db: Database, f: Fragment, codec: RowCodec[A]): List[A] =
    db.query(f.sql, f.storageParams).map(codec.decode)

  def run[R](sql: Sql[R], db: Database): R = sql match
    case Many(f, codec) => rows(db, f, codec)
    case Unique(f, codec) =>
      rows(db, f, codec) match
        case List(a) => a
        case other => throw new UnexpectedRowCount("exactly one row", other.size, f.sql)
    case Optional(f, codec) =>
      rows(db, f, codec) match
        case Nil => None
        case List(a) => Some(a)
        case other => throw new UnexpectedRowCount("at most one row", other.size, f.sql)
    case Count(f) => db.update(f.sql, f.storageParams)
    case Execute(f) =>
      if f.params.isEmpty then db.executeScript(f.sql) else db.update(f.sql, f.storageParams)
      ()
    case Mapped(underlying, fn) => fn(run(underlying, db))
