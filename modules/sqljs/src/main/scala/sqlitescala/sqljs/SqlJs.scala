package sqlitescala.sqljs

import sqlitescala.{Database, SqliteException}

import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport
import scala.scalajs.js.typedarray.*
import scala.util.control.NonFatal

@js.native
@JSImport("sql.js", JSImport.Default)
private object initSqlJs extends js.Object:
  def apply(config: js.Object): js.Promise[js.Dynamic] = js.native

/** SQLite compiled to WebAssembly by [[https://sql.js.org sql.js]], for the browser (and Node.js).
  *
  * {{{
  * SqlJs.load().map { sqljs =>
  *   given Database = sqljs.open()
  *   ...
  * }
  * }}}
  */
object SqlJs:

  /** Loads and compiles the sql.js WebAssembly module. `locateFile` maps the file name `sql-wasm.wasm` to its URL; by
    * default it is resolved next to the sql.js script (in Node.js, inside `node_modules/sql.js/dist`).
    */
  def load(locateFile: Option[String => String] = None): Future[SqlJs] =
    val config = js.Dynamic.literal(useOldExtensionFunctions = false)
    locateFile.foreach(f => config.locateFile = (name: String) => f(name))
    initSqlJs(config.asInstanceOf[js.Object]).toFuture.map(new SqlJs(_))(using
      scala.scalajs.concurrent.JSExecutionContext.queue
    )

/** The loaded sql.js module. */
final class SqlJs private (module: js.Dynamic):

  /** A new in-memory database. */
  def open(): SqlJsDatabase = new SqlJsDatabase(js.Dynamic.newInstance(module.Database)())

  /** An in-memory database loaded from the bytes of a database file (see [[SqlJsDatabase.export]]). */
  def open(file: Array[Byte]): SqlJsDatabase =
    new SqlJsDatabase(js.Dynamic.newInstance(module.Database)(SqlJsDatabase.toJs(file)))

/** A [[Database]] over a sql.js `Database`.
  *
  * sql.js has three limitations, handled here or documented: it binds integral JavaScript numbers as integers (so
  * `Double` parameters are written `CAST(? AS REAL)`), it passes integer arguments of SQL functions as JavaScript
  * numbers (exact up to 2^53), and functions can not return integers beyond 2^53.
  */
final class SqlJsDatabase(val underlying: js.Dynamic) extends Database:
  import SqlJsDatabase.*

  private def wrap[A](sql: String)(body: => A): A =
    try body
    catch case e: js.JavaScriptException => throw new SqliteException(s"${e.getMessage}\n  in: $sql", e)

  private def prepare(sql: String, params: IArray[Any]): js.Dynamic =
    val stmt = underlying.prepare(realPlaceholders(sql, params))
    stmt.bind(js.Array(params.map(toJs).toSeq*))
    stmt

  def query(sql: String, params: IArray[Any]): List[IArray[Any]] = wrap(sql) {
    val stmt = prepare(sql, params)
    try
      val rows = List.newBuilder[IArray[Any]]
      val options = js.Dynamic.literal(useBigInt = true)
      while stmt.step().asInstanceOf[Boolean] do
        val values = stmt.get(null, options).asInstanceOf[js.Array[js.Any]]
        rows += IArray.tabulate[Any](values.length)(i => fromJs(values(i)))
      rows.result()
    finally stmt.free()
  }

  def update(sql: String, params: IArray[Any]): Int = wrap(sql) {
    val stmt = prepare(sql, params)
    try
      while stmt.step().asInstanceOf[Boolean] do ()
      underlying.getRowsModified().asInstanceOf[Int]
    finally stmt.free()
  }

  def executeScript(sql: String): Unit = wrap(sql)(underlying.exec(sql))

  private def guarded[A](name: String)(body: => A): A =
    try body
    catch case NonFatal(e) => throw js.JavaScriptException(js.Error(s"$name: ${e.getMessage}"))

  private def args(values: Seq[js.Any]): IArray[Any] = IArray.from(values.map(fromJs))

  /** sql.js has no deterministic flag: `deterministic` is ignored. */
  def createFunction(name: String, arity: Int, deterministic: Boolean, impl: IArray[Any] => Any): Unit =
    val fn = function(arity, values => guarded(name)(resultToJs(impl(args(values)))))
    wrap(name)(underlying.create_function(name, fn))

  def createAggregate(name: String, arity: Int, deterministic: Boolean, start: () => Database.Aggregation): Unit =
    val step = function(
      arity + 1,
      values =>
        guarded(name) {
          val a = values.head.asInstanceOf[Database.Aggregation]
          a.step(args(values.tail))
          a.asInstanceOf[js.Any]
        }
    )
    val spec = js.Dynamic.literal(
      init = (() => start().asInstanceOf[js.Any]): js.Function0[js.Any],
      step = step,
      finalize = ((acc: js.Any) =>
        guarded(name)(resultToJs(acc.asInstanceOf[Database.Aggregation].result()))): js.Function1[js.Any, js.Any]
    )
    wrap(name)(underlying.create_aggregate(name, spec))

  /** The database file, for example to store it in the browser. */
  def `export`(): Array[Byte] =
    val bytes = underlying.`export`().asInstanceOf[Uint8Array]
    Array.tabulate[Byte](bytes.length)(i => bytes(i).toByte)

  def close(): Unit = underlying.close()

object SqlJsDatabase:

  /** `sql` with each `?` bound to a `Double` written `CAST(? AS REAL)`, skipping quoted text and identifiers. */
  def realPlaceholders(sql: String, params: IArray[Any]): String =
    if !params.exists(_.isInstanceOf[Double]) then sql
    else
      val sb = new StringBuilder
      var index = 0
      var i = 0
      while i < sql.length do
        val c = sql.charAt(i)
        c match
          case '\'' | '"' | '`' =>
            val close = sql.indexOf(c.toInt, i + 1)
            val end = if close < 0 then sql.length else close + 1
            sb.append(sql.substring(i, end))
            i = end
          case '[' =>
            val close = sql.indexOf(']', i + 1)
            val end = if close < 0 then sql.length else close + 1
            sb.append(sql.substring(i, end))
            i = end
          case '?' =>
            if index < params.length && params(index).isInstanceOf[Double] then sb.append("CAST(? AS REAL)")
            else sb.append('?')
            index += 1
            i += 1
          case _ =>
            sb.append(c)
            i += 1
      sb.toString

  private[sqljs] def function(arity: Int, f: Seq[js.Any] => js.Any): js.Function = arity match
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

  def toJs(v: Any): js.Any = v match
    case null => null
    case l: Long => js.BigInt(l.toString)
    case d: Double => d
    case s: String => s
    case b: Array[Byte] =>
      val signed = b.toTypedArray
      new Uint8Array(signed.buffer, signed.byteOffset, signed.length)
    case other => throw new IllegalArgumentException(s"Not a SQLite value: $other")

  private val MaxSafe = 9007199254740991L

  /** sql.js returns NULL for BigInt function results: integers are returned as numbers. */
  private def resultToJs(v: Any): js.Any = v match
    case l: Long =>
      if l > MaxSafe || l < -MaxSafe then
        throw new ArithmeticException(s"sql.js functions can not return integers beyond 2^53: $l")
      l.toDouble
    case other => toJs(other)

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
            case other => throw new IllegalStateException(s"Unexpected value from sql.js: $other")
