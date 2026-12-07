package sqlitescala.tests

import sqlitescala.*

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}

object Env:
  val platform = "native"
  def open(): Database = Sqlite.memory()
  def fixtures: Seq[munit.AnyFixture[?]] = Nil
  def readFile(path: String): String = new String(Files.readAllBytes(Paths.get(path)), StandardCharsets.UTF_8)
