package sqlitescala

import scala.annotation.StaticAnnotation

/** Sets the table of a case class. Without it the table name is the class name in snake_case. */
final class tableName(val name: String) extends StaticAnnotation

/** Sets the column name of a case class field. Without it the column is the field name in snake_case. */
final class columnName(val name: String) extends StaticAnnotation

/** Marks a field as part of the primary key. Several fields form a composite key. */
final class primaryKey extends StaticAnnotation

/** Adds a `UNIQUE` constraint on the column. */
final class unique extends StaticAnnotation

/** The database generates the value. Only a single integer primary key (`Short`, `Int`, `Long` or an opaque type over
  * them) can be generated: it becomes an `INTEGER PRIMARY KEY` column, an alias of the SQLite `rowid`. Inserts skip it,
  * so read the generated value with `insert(row).returning(_.id)`.
  */
final class generated extends StaticAnnotation
