package sqlitescala.tests

import sqlitescala.*
import sqlitescala.sqljs.SqlJs

import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("fs", JSImport.Namespace)
private object Fs extends js.Object:
  def readFileSync(path: String, encoding: String): String = js.native

/** The shared suites on sql.js (SQLite compiled to WebAssembly), run by Node.js. */
object Env:
  val platform = "sqljs"
  private var module: SqlJs | Null = null

  private val load = new munit.FutureFixture[Unit]("sql.js"):
    def apply(): Unit = ()
    override def beforeAll(): Future[Unit] =
      if module != null then Future.unit else SqlJs.load().map(m => module = m)

  def fixtures: Seq[munit.AnyFixture[?]] = Seq(load)
  def open(): Database = module.nn.open()
  def readFile(path: String): String = Fs.readFileSync(path, "utf8")
