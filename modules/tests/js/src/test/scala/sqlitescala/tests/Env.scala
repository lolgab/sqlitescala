package sqlitescala.tests

import sqlitescala.*

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("fs", JSImport.Namespace)
private object Fs extends js.Object:
  def readFileSync(path: String, encoding: String): String = js.native

object Env:
  val platform = "node"
  def open(): Database = Sqlite.memory()
  def fixtures: Seq[munit.AnyFixture[?]] = Nil
  def readFile(path: String): String = Fs.readFileSync(path, "utf8")
