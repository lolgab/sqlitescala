package sqlitescala

/** An open SQLite database. Each platform driver implements it: `Sqlite.open(path)` in `sqlitescala-driver` (JVM, Scala
  * Native, Node.js) and `SqlJs.open()` in `sqlitescala-sqljs` (browser).
  *
  * Values cross this interface as SQLite storage values: `null`, `Long`, `Double`, `String` and `Array[Byte]`. A
  * `Database` is not thread-safe: use it from one thread at a time.
  */
trait Database extends AutoCloseable:

  /** Runs one statement with `?` placeholders and returns every row. */
  def query(sql: String, params: IArray[Any]): List[IArray[Any]]

  /** Runs one statement with `?` placeholders that returns no rows, and returns the number of rows it inserted, updated
    * or deleted.
    */
  def update(sql: String, params: IArray[Any]): Int

  /** Runs statements separated by `;`, without parameters. */
  def executeScript(sql: String): Unit

  /** Registers an application-defined scalar function. `impl` receives storage values and returns one. Exceptions it
    * throws become SQLite errors.
    */
  def createFunction(name: String, arity: Int, deterministic: Boolean, impl: IArray[Any] => Any): Unit

  /** Registers an application-defined aggregate function. `start` is called once per group. */
  def createAggregate(name: String, arity: Int, deterministic: Boolean, start: () => Database.Aggregation): Unit

  /** The version of the SQLite library, for example `3.54.0`. */
  def sqliteVersion: String =
    query("SELECT sqlite_version()", IArray.empty[Any]).head(0).asInstanceOf[String]

  /** Runs `body` in a transaction (a savepoint, so transactions nest). It is rolled back when `body` throws. */
  def transaction[A](body: => A): A =
    val name = s"sqlitescala_${Database.savepointCounter.incrementAndGet()}"
    executeScript(s"SAVEPOINT $name")
    var done = false
    try
      val result = body
      executeScript(s"RELEASE $name")
      done = true
      result
    finally if !done then executeScript(s"ROLLBACK TO $name; RELEASE $name")

  /** Registers SQL functions written in Scala (see [[sqlFunction]] and [[sqlAggregate]]) on this connection. */
  def register(functions: UserFunction*): Unit = functions.foreach(_.registerOn(this))

object Database:
  private val savepointCounter = new java.util.concurrent.atomic.AtomicInteger

  /** The state of one application-defined aggregate computation. */
  trait Aggregation:
    def step(args: IArray[Any]): Unit
    def result(): Any

/** An error reported by SQLite (or by a Scala function called from SQL). */
final class SqliteException(message: String, cause: Throwable | Null = null) extends RuntimeException(message, cause)
