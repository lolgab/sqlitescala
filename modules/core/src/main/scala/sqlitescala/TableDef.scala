package sqlitescala

final case class ColumnDef(
    name: String,
    kind: ScalarKind,
    nullable: Boolean,
    primaryKey: Boolean,
    unique: Boolean,
    generated: Boolean
):
  /** The SQLite type of the column in `CREATE TABLE ... STRICT`. */
  def sqlType(singlePrimaryKey: Boolean): String =
    // `INTEGER PRIMARY KEY` makes the column an alias of the rowid, generated when not given. A key the application
    // assigns is declared `INT` instead, which keeps it an ordinary column.
    if kind.storage == StorageClass.Integer && singlePrimaryKey && !generated then "INT"
    else kind.storage.sqlName

/** Runtime description of a table mapped from a case class. Obtain one with [[tableDef]]. */
final case class TableDef[A](name: String, columns: List[ColumnDef]):

  def quotedName: String = SqlIdent.quote(name)

  def primaryKey: List[ColumnDef] = columns.filter(_.primaryKey)

  /** `CREATE TABLE IF NOT EXISTS ... STRICT` */
  def createDdl: String =
    val single = primaryKey.size == 1
    val cols = columns.map { c =>
      val q = SqlIdent.quote(c.name)
      val parts = List(
        Some(s"$q ${c.sqlType(single && c.primaryKey)}"),
        Option.when(!c.nullable && !c.generated)("NOT NULL"),
        Option.when(single && c.primaryKey)("PRIMARY KEY"),
        Option.when(c.unique)("UNIQUE"),
        TableDef.check(q, c.kind)
      ).flatten
      "  " + parts.mkString(" ")
    }
    val pkLine =
      if primaryKey.size > 1 then List(s"  PRIMARY KEY (${primaryKey.map(c => SqlIdent.quote(c.name)).mkString(", ")})")
      else Nil
    s"CREATE TABLE IF NOT EXISTS $quotedName (\n${(cols ++ pkLine).mkString(",\n")}\n) STRICT"

  def dropDdl: String = s"DROP TABLE IF EXISTS $quotedName"

object TableDef:
  /** The constraint that keeps a column within the values of its Scala type. */
  def check(quoted: String, kind: ScalarKind): Option[String] = kind match
    case ScalarKind.Bool => Some(s"CHECK ($quoted IN (0, 1))")
    case ScalarKind.I16 => Some(s"CHECK ($quoted BETWEEN -32768 AND 32767)")
    case ScalarKind.I32 => Some(s"CHECK ($quoted BETWEEN -2147483648 AND 2147483647)")
    case ScalarKind.Uuid => Some(s"CHECK (length($quoted) = 16)")
    case _ => None

/** A trigger written in Scala with [[trigger]]. Install it with [[Schema.migrate]] or [[createDdl]]. */
final case class Trigger(name: String, table: String, createDdl: String):
  def dropDdl: String = s"DROP TRIGGER IF EXISTS ${SqlIdent.quote(name)}"
