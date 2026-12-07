package sqlitescala

import org.sqlite.{Function as SqliteFunction, SQLiteConnection}

import java.sql.{Connection, DriverManager, PreparedStatement, ResultSet, SQLException, Types}
import scala.collection.mutable.ListBuffer
import scala.util.control.NonFatal

/** Opens SQLite databases. On the JVM it uses the xerial `sqlite-jdbc` driver. */
object Sqlite:

  /** Opens (or creates) the database file at `path`; `":memory:"` opens a private in-memory database. */
  def open(path: String): JdbcDatabase =
    new JdbcDatabase(DriverManager.getConnection(s"jdbc:sqlite:$path"))

  /** A new private in-memory database. */
  def memory(): JdbcDatabase = open(":memory:")

/** A [[Database]] over a `sqlite-jdbc` connection. Use it to run sqlitescala statements on a connection obtained
  * elsewhere (a pool, doobie, Slick). Transactions started through JDBC (`setAutoCommit(false)`) are respected.
  */
final class JdbcDatabase(val connection: Connection) extends Database:

  private def sqlite: SQLiteConnection =
    try connection.unwrap(classOf[SQLiteConnection])
    catch
      case e: SQLException =>
        throw new IllegalArgumentException("JdbcDatabase needs a connection of the xerial sqlite-jdbc driver", e)

  private def wrap[A](sql: String)(body: => A): A =
    try body
    catch case e: SQLException => throw new SqliteException(s"${e.getMessage}\n  in: $sql", e)

  private def bind(ps: PreparedStatement, params: IArray[Any]): Unit =
    var i = 0
    while i < params.length do
      params(i) match
        case null => ps.setNull(i + 1, Types.NULL)
        case l: Long => ps.setLong(i + 1, l)
        case d: Double => ps.setDouble(i + 1, d)
        case s: String => ps.setString(i + 1, s)
        case b: Array[Byte] => ps.setBytes(i + 1, b)
        case other => throw new IllegalArgumentException(s"Not a SQLite value: $other")
      i += 1

  private def value(rs: ResultSet, index: Int): Any = rs.getObject(index) match
    case null => null
    case i: java.lang.Integer => i.longValue
    case l: java.lang.Long => l.longValue
    case d: java.lang.Double => d.doubleValue
    case f: java.lang.Float => f.doubleValue
    case s: String => s
    case b: Array[Byte] => b
    case other => throw new IllegalStateException(s"Unexpected JDBC value ${other.getClass}")

  def query(sql: String, params: IArray[Any]): List[IArray[Any]] = wrap(sql) {
    val ps = connection.prepareStatement(sql)
    try
      bind(ps, params)
      val rs = ps.executeQuery()
      try
        val n = rs.getMetaData.getColumnCount
        val rows = ListBuffer.empty[IArray[Any]]
        while rs.next() do rows += IArray.tabulate[Any](n)(i => value(rs, i + 1))
        rows.toList
      finally rs.close()
    finally ps.close()
  }

  def update(sql: String, params: IArray[Any]): Int = wrap(sql) {
    val ps = connection.prepareStatement(sql)
    try
      bind(ps, params)
      ps.executeUpdate()
    finally ps.close()
  }

  // DB.exec runs the first statement only; _exec is sqlite3_exec, which runs them all.
  def executeScript(sql: String): Unit = wrap(sql) {
    sqlite.getDatabase._exec(sql)
    ()
  }

  private def flags(deterministic: Boolean): Int = if deterministic then SqliteFunction.FLAG_DETERMINISTIC else 0

  def createFunction(name: String, arity: Int, deterministic: Boolean, impl: IArray[Any] => Any): Unit =
    wrap(name)(SqliteFunction.create(
      connection,
      name,
      new JdbcDatabase.Scalar(name, impl),
      arity,
      flags(deterministic)
    ))

  def createAggregate(name: String, arity: Int, deterministic: Boolean, start: () => Database.Aggregation): Unit =
    wrap(name)(SqliteFunction.create(
      connection,
      name,
      new JdbcDatabase.Aggregate(name, start),
      arity,
      flags(deterministic)
    ))

  def close(): Unit = connection.close()

object JdbcDatabase:
  /** Reads the arguments of an application-defined function through the protected API of sqlite-jdbc. */
  private def readArgs(
      count: Int,
      tpe: Int => Int,
      long: Int => Long,
      double: Int => Double,
      text: Int => String,
      blob: Int => Array[Byte]
  ): IArray[Any] =
    IArray.tabulate[Any](count) { i =>
      tpe(i) match
        case 1 => long(i)
        case 2 => double(i)
        case 3 => text(i)
        case 4 => blob(i)
        case _ => null
    }

  private def write(
      value: Any,
      none: () => Unit,
      long: Long => Unit,
      double: Double => Unit,
      text: String => Unit,
      blob: Array[Byte] => Unit
  ): Unit = value match
    case null => none()
    case l: Long => long(l)
    case d: Double => double(d)
    case s: String => text(s)
    case b: Array[Byte] => blob(b)
    case other => throw new SQLException(s"Not a SQLite value: $other")

  private def guarded(name: String)(body: => Unit): Unit =
    try body
    catch
      case e: SQLException => throw e
      case NonFatal(e) => throw new SQLException(s"$name: ${e.getMessage}", e)

  private final class Scalar(name: String, impl: IArray[Any] => Any) extends SqliteFunction:
    override protected def xFunc(): Unit = guarded(name) {
      val in = readArgs(args(), value_type(_), value_long(_), value_double(_), value_text(_), value_blob(_))
      write(impl(in), () => result(), result(_: Long), result(_: Double), result(_: String), result(_: Array[Byte]))
    }

  /** sqlite-jdbc clones this prototype for each group, so the state is per group. */
  private final class Aggregate(name: String, start: () => Database.Aggregation) extends SqliteFunction.Aggregate:
    private var state: Database.Aggregation | Null = null
    private def current: Database.Aggregation =
      if state == null then state = start()
      state.nn
    override protected def xStep(): Unit = guarded(name) {
      current.step(readArgs(args(), value_type(_), value_long(_), value_double(_), value_text(_), value_blob(_)))
    }
    override protected def xFinal(): Unit = guarded(name) {
      write(
        current.result(),
        () => result(),
        result(_: Long),
        result(_: Double),
        result(_: String),
        result(_: Array[Byte])
      )
    }
    override def clone(): Object =
      val copy = super.clone().asInstanceOf[Aggregate]
      copy.state = null
      copy
