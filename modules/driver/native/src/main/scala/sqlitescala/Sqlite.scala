package sqlitescala

import scala.collection.mutable
import scala.collection.mutable.ListBuffer
import scala.scalanative.unsafe.*
import scala.scalanative.runtime.{fromRawPtr, toRawPtr, Intrinsics}
import scala.util.control.NonFatal

import java.nio.charset.StandardCharsets.UTF_8

/** The parts of the SQLite C API sqlitescala uses. The library itself is the amalgamation bundled by
  * `com.github.lolgab::scala-native-sqlite-amalgamation`.
  */
@extern
private[sqlitescala] object CApi:
  type Db = Ptr[Byte]
  type Stmt = Ptr[Byte]
  type Context = Ptr[Byte]
  type Value = Ptr[Byte]
  type ScalarCallback = CFuncPtr3[Context, CInt, Ptr[Value], Unit]
  type FinalCallback = CFuncPtr1[Context, Unit]

  def sqlite3_open_v2(filename: CString, db: Ptr[Db], flags: CInt, vfs: CString): CInt = extern
  def sqlite3_close_v2(db: Db): CInt = extern
  def sqlite3_errmsg(db: Db): CString = extern
  def sqlite3_errstr(code: CInt): CString = extern
  def sqlite3_prepare_v2(db: Db, sql: CString, nByte: CInt, stmt: Ptr[Stmt], tail: Ptr[CString]): CInt = extern
  def sqlite3_finalize(stmt: Stmt): CInt = extern
  def sqlite3_step(stmt: Stmt): CInt = extern
  def sqlite3_changes(db: Db): CInt = extern
  def sqlite3_bind_null(stmt: Stmt, index: CInt): CInt = extern
  def sqlite3_bind_int64(stmt: Stmt, index: CInt, value: CLongLong): CInt = extern
  def sqlite3_bind_double(stmt: Stmt, index: CInt, value: CDouble): CInt = extern
  def sqlite3_bind_text(stmt: Stmt, index: CInt, value: Ptr[Byte], n: CInt, destructor: Ptr[Byte]): CInt = extern
  def sqlite3_bind_blob(stmt: Stmt, index: CInt, value: Ptr[Byte], n: CInt, destructor: Ptr[Byte]): CInt = extern
  def sqlite3_column_count(stmt: Stmt): CInt = extern
  def sqlite3_column_type(stmt: Stmt, col: CInt): CInt = extern
  def sqlite3_column_int64(stmt: Stmt, col: CInt): CLongLong = extern
  def sqlite3_column_double(stmt: Stmt, col: CInt): CDouble = extern
  def sqlite3_column_text(stmt: Stmt, col: CInt): Ptr[Byte] = extern
  def sqlite3_column_blob(stmt: Stmt, col: CInt): Ptr[Byte] = extern
  def sqlite3_column_bytes(stmt: Stmt, col: CInt): CInt = extern
  def sqlite3_exec(db: Db, sql: CString, callback: Ptr[Byte], arg: Ptr[Byte], errmsg: Ptr[CString]): CInt = extern
  def sqlite3_free(p: Ptr[Byte]): Unit = extern
  def sqlite3_create_function_v2(
      db: Db,
      name: CString,
      nArg: CInt,
      textRep: CInt,
      app: Ptr[Byte],
      xFunc: ScalarCallback,
      xStep: ScalarCallback,
      xFinal: FinalCallback,
      xDestroy: Ptr[Byte]
  ): CInt = extern
  def sqlite3_user_data(ctx: Context): Ptr[Byte] = extern
  def sqlite3_aggregate_context(ctx: Context, nBytes: CInt): Ptr[Byte] = extern
  def sqlite3_value_type(v: Value): CInt = extern
  def sqlite3_value_int64(v: Value): CLongLong = extern
  def sqlite3_value_double(v: Value): CDouble = extern
  def sqlite3_value_text(v: Value): Ptr[Byte] = extern
  def sqlite3_value_blob(v: Value): Ptr[Byte] = extern
  def sqlite3_value_bytes(v: Value): CInt = extern
  def sqlite3_result_null(ctx: Context): Unit = extern
  def sqlite3_result_int64(ctx: Context, v: CLongLong): Unit = extern
  def sqlite3_result_double(ctx: Context, v: CDouble): Unit = extern
  def sqlite3_result_text(ctx: Context, v: Ptr[Byte], n: CInt, destructor: Ptr[Byte]): Unit = extern
  def sqlite3_result_blob(ctx: Context, v: Ptr[Byte], n: CInt, destructor: Ptr[Byte]): Unit = extern
  def sqlite3_result_error(ctx: Context, msg: Ptr[Byte], n: CInt): Unit = extern

/** Opens SQLite databases. On Scala Native it calls the SQLite C library directly. */
object Sqlite:
  private val OpenReadWrite = 0x00000002
  private val OpenCreate = 0x00000004
  private val OpenUri = 0x00000040

  /** Opens (or creates) the database file at `path`; `":memory:"` opens a private in-memory database. */
  def open(path: String): NativeDatabase =
    Zone.acquire { implicit z =>
      val handle = stackalloc[CApi.Db]()
      val rc = CApi.sqlite3_open_v2(toCString(path), handle, OpenReadWrite | OpenCreate | OpenUri, null)
      if rc != 0 then
        val msg =
          if !handle == null then fromCString(CApi.sqlite3_errstr(rc)) else fromCString(CApi.sqlite3_errmsg(!handle))
        if !handle != null then CApi.sqlite3_close_v2(!handle)
        throw new SqliteException(s"Can not open $path: $msg")
      new NativeDatabase(!handle)
    }

  /** A new private in-memory database. */
  def memory(): NativeDatabase = open(":memory:")

/** A [[Database]] over a `sqlite3*` handle. */
final class NativeDatabase private[sqlitescala] (handle: CApi.Db) extends Database:
  import NativeDatabase.*

  private var closed = false

  private def check(rc: Int, sql: String): Unit =
    if rc != Ok && rc != Row && rc != Done then
      throw new SqliteException(s"${fromCString(CApi.sqlite3_errmsg(handle))}\n  in: $sql")

  private def ensureOpen(): Unit = if closed then throw new SqliteException("The database is closed")

  /** Prepares `sql`, binds `params` and calls `body` with the statement, finalizing it afterwards. */
  private def withStatement[A](sql: String, params: IArray[Any])(body: CApi.Stmt => A): A =
    ensureOpen()
    val bytes = sql.getBytes(UTF_8)
    val stmtPtr = stackalloc[CApi.Stmt]()
    val rc = CApi.sqlite3_prepare_v2(handle, bytes.atUnsafe(0), bytes.length, stmtPtr, null)
    check(rc, sql)
    val stmt = !stmtPtr
    if stmt == null then throw new SqliteException(s"Empty statement: $sql")
    try
      var i = 0
      while i < params.length do
        val index = i + 1
        val brc = params(i) match
          case null => CApi.sqlite3_bind_null(stmt, index)
          case l: Long => CApi.sqlite3_bind_int64(stmt, index, l)
          case d: Double => CApi.sqlite3_bind_double(stmt, index, d)
          case s: String =>
            val b = s.getBytes(UTF_8)
            if b.isEmpty then CApi.sqlite3_bind_text(stmt, index, c"", 0, Transient)
            else CApi.sqlite3_bind_text(stmt, index, b.atUnsafe(0), b.length, Transient)
          case b: Array[Byte] =>
            if b.isEmpty then CApi.sqlite3_bind_blob(stmt, index, c"", 0, Transient)
            else CApi.sqlite3_bind_blob(stmt, index, b.atUnsafe(0), b.length, Transient)
          case other => throw new IllegalArgumentException(s"Not a SQLite value: $other")
        check(brc, sql)
        i += 1
      body(stmt)
    finally CApi.sqlite3_finalize(stmt)

  private def column(stmt: CApi.Stmt, i: Int): Any = CApi.sqlite3_column_type(stmt, i) match
    case Integer => CApi.sqlite3_column_int64(stmt, i)
    case Float => CApi.sqlite3_column_double(stmt, i)
    case Text =>
      val p = CApi.sqlite3_column_text(stmt, i)
      new String(bytesOf(p, CApi.sqlite3_column_bytes(stmt, i)), UTF_8)
    case Blob =>
      val p = CApi.sqlite3_column_blob(stmt, i)
      bytesOf(p, CApi.sqlite3_column_bytes(stmt, i))
    case _ => null

  def query(sql: String, params: IArray[Any]): List[IArray[Any]] = withStatement(sql, params) { stmt =>
    val n = CApi.sqlite3_column_count(stmt)
    val rows = ListBuffer.empty[IArray[Any]]
    var rc = CApi.sqlite3_step(stmt)
    while rc == Row do
      rows += IArray.tabulate[Any](n)(i => column(stmt, i))
      rc = CApi.sqlite3_step(stmt)
    check(rc, sql)
    rows.toList
  }

  def update(sql: String, params: IArray[Any]): Int = withStatement(sql, params) { stmt =>
    var rc = CApi.sqlite3_step(stmt)
    while rc == Row do rc = CApi.sqlite3_step(stmt)
    check(rc, sql)
    CApi.sqlite3_changes(handle)
  }

  def executeScript(sql: String): Unit =
    ensureOpen()
    Zone.acquire { implicit z =>
      val err = stackalloc[CString]()
      val rc = CApi.sqlite3_exec(handle, toCString(sql), null, null, err)
      if rc != Ok then
        val msg = if !err != null then fromCString(!err) else fromCString(CApi.sqlite3_errmsg(handle))
        if !err != null then CApi.sqlite3_free(!err)
        throw new SqliteException(s"$msg\n  in: $sql")
    }

  private def flags(deterministic: Boolean): Int = Utf8 | (if deterministic then Deterministic else 0)

  def createFunction(name: String, arity: Int, deterministic: Boolean, impl: IArray[Any] => Any): Unit =
    ensureOpen()
    val id = remember(Registered.Scalar(impl, name))
    Zone.acquire { implicit z =>
      check(
        CApi.sqlite3_create_function_v2(
          handle,
          toCString(name),
          arity,
          flags(deterministic),
          idPtr(id),
          scalarCallback,
          null,
          null,
          null
        ),
        name
      )
    }

  def createAggregate(name: String, arity: Int, deterministic: Boolean, start: () => Database.Aggregation): Unit =
    ensureOpen()
    val id = remember(Registered.Aggregate(start, name))
    Zone.acquire { implicit z =>
      check(
        CApi.sqlite3_create_function_v2(
          handle,
          toCString(name),
          arity,
          flags(deterministic),
          idPtr(id),
          null,
          stepCallback,
          finalCallback,
          null
        ),
        name
      )
    }

  def close(): Unit =
    if !closed then
      closed = true
      CApi.sqlite3_close_v2(handle)

private[sqlitescala] object NativeDatabase:
  val Ok = 0
  val Row = 100
  val Done = 101
  val Integer = 1
  val Float = 2
  val Text = 3
  val Blob = 4
  val Utf8 = 1
  val Deterministic = 0x000000800

  /** `SQLITE_TRANSIENT`: SQLite copies the value before the call returns. */
  val Transient: Ptr[Byte] = fromRawPtr[Byte](Intrinsics.castLongToRawPtr(-1L))

  def bytesOf(p: Ptr[Byte], n: Int): Array[Byte] =
    val out = new Array[Byte](n)
    var i = 0
    while i < n do
      out(i) = p(i)
      i += 1
    out

  enum Registered:
    case Scalar(impl: IArray[Any] => Any, name: String)
    case Aggregate(start: () => Database.Aggregation, name: String)

  // Application-defined functions are C callbacks: they find the Scala function through an id passed as user data.
  private val functions = mutable.LongMap.empty[Registered]
  private val aggregations = mutable.LongMap.empty[Database.Aggregation]
  private var nextId = 0L

  def remember(r: Registered): Long = synchronized {
    nextId += 1
    functions(nextId) = r
    nextId
  }

  def idPtr(id: Long): Ptr[Byte] = fromRawPtr[Byte](Intrinsics.castLongToRawPtr(id))
  private def idOf(p: Ptr[Byte]): Long = Intrinsics.castRawPtrToLong(toRawPtr(p))

  private def args(argc: Int, argv: Ptr[CApi.Value]): IArray[Any] =
    IArray.tabulate[Any](argc) { i =>
      val v = argv(i)
      CApi.sqlite3_value_type(v) match
        case Integer => CApi.sqlite3_value_int64(v)
        case Float => CApi.sqlite3_value_double(v)
        case Text => new String(bytesOf(CApi.sqlite3_value_text(v), CApi.sqlite3_value_bytes(v)), UTF_8)
        case Blob => bytesOf(CApi.sqlite3_value_blob(v), CApi.sqlite3_value_bytes(v))
        case _ => null
    }

  private def result(ctx: CApi.Context, value: Any): Unit = value match
    case null => CApi.sqlite3_result_null(ctx)
    case l: Long => CApi.sqlite3_result_int64(ctx, l)
    case d: Double => CApi.sqlite3_result_double(ctx, d)
    case s: String =>
      val b = s.getBytes(UTF_8)
      if b.isEmpty then CApi.sqlite3_result_text(ctx, c"", 0, Transient)
      else CApi.sqlite3_result_text(ctx, b.atUnsafe(0), b.length, Transient)
    case b: Array[Byte] =>
      if b.isEmpty then CApi.sqlite3_result_blob(ctx, c"", 0, Transient)
      else CApi.sqlite3_result_blob(ctx, b.atUnsafe(0), b.length, Transient)
    case other => error(ctx, s"Not a SQLite value: $other")

  private def error(ctx: CApi.Context, msg: String): Unit =
    val b = msg.getBytes(UTF_8)
    if b.isEmpty then CApi.sqlite3_result_error(ctx, c"error", -1)
    else CApi.sqlite3_result_error(ctx, b.atUnsafe(0), b.length)

  private def guarded(ctx: CApi.Context, name: String)(body: => Unit): Unit =
    try body
    catch case NonFatal(e) => error(ctx, s"$name: ${e.getMessage}")

  private def registered(ctx: CApi.Context): Registered = functions(idOf(CApi.sqlite3_user_data(ctx)))

  /** The aggregation of the current group, created on first use; its id is stored in the aggregate context. */
  private def aggregation(ctx: CApi.Context, create: Boolean): Option[(Long, Database.Aggregation)] =
    val slot = CApi.sqlite3_aggregate_context(ctx, if create then 8 else 0).asInstanceOf[Ptr[Long]]
    if slot == null then None
    else if !slot != 0L then Some((!slot, aggregations(!slot)))
    else
      registered(ctx) match
        case Registered.Aggregate(start, _) =>
          val a = start()
          val id = synchronized {
            nextId += 1
            aggregations(nextId) = a
            nextId
          }
          !slot = id
          Some((id, a))
        case _ => None

  val scalarCallback: CApi.ScalarCallback = (ctx: CApi.Context, argc: CInt, argv: Ptr[CApi.Value]) =>
    registered(ctx) match
      case Registered.Scalar(impl, name) => guarded(ctx, name)(result(ctx, impl(args(argc, argv))))
      case _ => error(ctx, "not a scalar function")

  val stepCallback: CApi.ScalarCallback = (ctx: CApi.Context, argc: CInt, argv: Ptr[CApi.Value]) =>
    val name = registered(ctx) match
      case Registered.Aggregate(_, n) => n
      case Registered.Scalar(_, n) => n
    guarded(ctx, name)(aggregation(ctx, create = true).foreach((_, a) => a.step(args(argc, argv))))

  val finalCallback: CApi.FinalCallback = (ctx: CApi.Context) =>
    registered(ctx) match
      case Registered.Aggregate(start, name) =>
        guarded(ctx, name) {
          aggregation(ctx, create = false) match
            case Some((id, a)) =>
              synchronized(aggregations.remove(id))
              result(ctx, a.result())
            // No row in the group: SQLite did not call step.
            case None => result(ctx, start().result())
        }
      case Registered.Scalar(_, name) => error(ctx, s"$name is not an aggregate")
