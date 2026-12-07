package sqlitescala

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport
import scala.scalajs.js.typedarray.*
import scala.util.control.NonFatal

/** Facades for `node:sqlite` (Node.js 22.16 or newer). */
private[sqlitescala] object NodeSqlite:
  @js.native
  @JSImport("node:sqlite", "DatabaseSync")
  class DatabaseSync(@annotation.unused path: String, @annotation.unused options: js.Object) extends js.Object:
    def prepare(sql: String): StatementSync = js.native
    def exec(sql: String): Unit = js.native
    def close(): Unit = js.native
    def function(name: String, options: js.Object, fn: js.Function): Unit = js.native
    def aggregate(name: String, options: js.Object): Unit = js.native

  @js.native
  trait StatementSync extends js.Object:
    def all(params: js.Any*): js.Array[js.Any] = js.native
    def run(params: js.Any*): js.Dynamic = js.native
    def setReadBigInts(enabled: Boolean): Unit = js.native
    def setReturnArrays(enabled: Boolean): Unit = js.native

/** Opens SQLite databases. On Node.js it uses the built-in `node:sqlite` module (Node.js 22.16 or newer). */
object Sqlite:

  /** Opens (or creates) the database file at `path`; `":memory:"` opens a private in-memory database. */
  def open(path: String): NodeDatabase =
    try new NodeDatabase(new NodeSqlite.DatabaseSync(path, js.Dynamic.literal()))
    catch case e: js.JavaScriptException => throw new SqliteException(s"Can not open $path: ${e.getMessage}", e)

  /** A new private in-memory database. */
  def memory(): NodeDatabase = open(":memory:")

/** A [[Database]] over a `node:sqlite` `DatabaseSync`. */
final class NodeDatabase(val underlying: NodeSqlite.DatabaseSync) extends Database:

  private def wrap[A](sql: String)(body: => A): A =
    try body
    catch case e: js.JavaScriptException => throw new SqliteException(s"${e.getMessage}\n  in: $sql", e)

  def query(sql: String, params: IArray[Any]): List[IArray[Any]] = wrap(sql) {
    val stmt = underlying.prepare(sql)
    stmt.setReadBigInts(true)
    stmt.setReturnArrays(true)
    stmt.all(params.map(NodeDatabase.toJs).toSeq*).toList.map { row =>
      val values = row.asInstanceOf[js.Array[js.Any]]
      IArray.tabulate[Any](values.length)(i => NodeDatabase.fromJs(values(i)))
    }
  }

  def update(sql: String, params: IArray[Any]): Int = wrap(sql) {
    val stmt = underlying.prepare(sql)
    stmt.setReadBigInts(true)
    val changes = stmt.run(params.map(NodeDatabase.toJs).toSeq*).changes
    NodeDatabase.fromJs(changes.asInstanceOf[js.Any]).asInstanceOf[Long].toInt
  }

  def executeScript(sql: String): Unit = wrap(sql)(underlying.exec(sql))

  private def options(deterministic: Boolean): js.Dynamic =
    js.Dynamic.literal(deterministic = deterministic, useBigIntArguments = true, varargs = false)

  private def guarded[A](name: String)(body: => A): A =
    try body
    catch case NonFatal(e) => throw js.JavaScriptException(js.Error(s"$name: ${e.getMessage}"))

  private def args(values: Seq[js.Any]): IArray[Any] = IArray.from(values.map(NodeDatabase.fromJs))

  def createFunction(name: String, arity: Int, deterministic: Boolean, impl: IArray[Any] => Any): Unit =
    val fn = NodeDatabase.function(arity, values => guarded(name)(NodeDatabase.toJs(impl(args(values)))))
    wrap(name)(underlying.function(name, options(deterministic).asInstanceOf[js.Object], fn))

  def createAggregate(name: String, arity: Int, deterministic: Boolean, start: () => Database.Aggregation): Unit =
    // node:sqlite keeps the accumulator as a JavaScript value: here, the Scala aggregation of the group.
    val opts = options(deterministic)
    opts.start = (() => start().asInstanceOf[js.Any]): js.Function0[js.Any]
    opts.step = NodeDatabase.function(
      arity + 1,
      values =>
        guarded(name) {
          val a = values.head.asInstanceOf[Database.Aggregation]
          a.step(args(values.tail))
          a.asInstanceOf[js.Any]
        }
    )
    opts.result = ((acc: js.Any) =>
      guarded(name)(NodeDatabase.toJs(acc.asInstanceOf[Database.Aggregation].result()))): js.Function1[js.Any, js.Any]
    wrap(name)(underlying.aggregate(name, opts.asInstanceOf[js.Object]))

  def close(): Unit = underlying.close()

object NodeDatabase:

  /** A JavaScript function of `arity` parameters calling `f` with its arguments. */
  private[sqlitescala] def function(arity: Int, f: Seq[js.Any] => js.Any): js.Function = arity match
    case 0 => () => f(Nil)
    case 1 => (a: js.Any) => f(Seq(a))
    case 2 => (a: js.Any, b: js.Any) => f(Seq(a, b))
    case 3 => (a: js.Any, b: js.Any, c: js.Any) => f(Seq(a, b, c))
    case 4 => (a: js.Any, b: js.Any, c: js.Any, d: js.Any) => f(Seq(a, b, c, d))
    case 5 => (a: js.Any, b: js.Any, c: js.Any, d: js.Any, e: js.Any) => f(Seq(a, b, c, d, e))
    case 6 => (a: js.Any, b: js.Any, c: js.Any, d: js.Any, e: js.Any, g: js.Any) => f(Seq(a, b, c, d, e, g))
    case 7 =>
      (a: js.Any, b: js.Any, c: js.Any, d: js.Any, e: js.Any, g: js.Any, h: js.Any) => f(Seq(a, b, c, d, e, g, h))
    case 8 =>
      (a: js.Any, b: js.Any, c: js.Any, d: js.Any, e: js.Any, g: js.Any, h: js.Any, i: js.Any) =>
        f(Seq(a, b, c, d, e, g, h, i))
    case 9 =>
      (a: js.Any, b: js.Any, c: js.Any, d: js.Any, e: js.Any, g: js.Any, h: js.Any, i: js.Any, j: js.Any) =>
        f(Seq(a, b, c, d, e, g, h, i, j))
    case n => throw new IllegalArgumentException(s"Unsupported arity $n")

  /** A storage value as `node:sqlite` binds it: integers as BigInt, blobs as Uint8Array. */
  def toJs(v: Any): js.Any = v match
    case null => null
    case l: Long => js.BigInt(l.toString)
    case d: Double => d
    case s: String => s
    case b: Array[Byte] =>
      val signed = b.toTypedArray
      new Uint8Array(signed.buffer, signed.byteOffset, signed.length)
    case other => throw new IllegalArgumentException(s"Not a SQLite value: $other")

  /** A value read from `node:sqlite` (with BigInt integers) as a storage value. */
  def fromJs(v: js.Any): Any =
    if v == null || js.isUndefined(v) then null
    else
      js.typeOf(v) match
        case "bigint" => v.toString.toLong
        case "number" => v.asInstanceOf[Double]
        case "string" => v.asInstanceOf[String]
        case _ =>
          v match
            case u: Uint8Array => Array.tabulate[Byte](u.length)(i => u(i).toByte)
            case other => throw new IllegalStateException(s"Unexpected value from SQLite: $other")
