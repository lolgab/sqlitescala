package sqlitescala.tests

import sqlitescala.sqljs.SqlJsDatabase

class PlaceholderSuite extends munit.FunSuite:
  test("Double placeholders are cast to REAL, outside quoted text") {
    assertEquals(
      SqlJsDatabase.realPlaceholders("""INSERT INTO "t?" ("a") VALUES (?, '?', ?)""", IArray[Any](1L, 2.0)),
      """INSERT INTO "t?" ("a") VALUES (?, '?', CAST(? AS REAL))"""
    )
  }
