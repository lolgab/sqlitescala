package sqlitescala

/** The tables and triggers an application expects.
  *
  *   - [[verify]] compares it with the database and returns the differences.
  *   - [[migrate]], in one transaction, creates missing tables, creates missing triggers and recreates changed ones,
  *     then verifies and fails if differences remain. Columns are never altered or dropped automatically.
  *   - [[migrationScript]] gives the DDL as text, for migration tools.
  */
final case class Schema(tables: List[TableDef[?]], triggers: List[Trigger]):
  def ++(other: Schema): Schema = Schema(tables ++ other.tables, triggers ++ other.triggers)

  /** Every statement needed to create the schema in an empty database. */
  def createStatements: List[String] = tables.map(_.createDdl) ++ triggers.map(_.createDdl)

  def migrationScript: String = createStatements.map(_ + ";").mkString("", "\n\n", "\n")

  /** Statements that bring the database described by `catalog` in line with this schema. */
  def migrationPlan(catalog: Schema.Catalog): List[String] =
    val tableStatements = tables.filter(t => catalog.table(t.name).isEmpty).map(_.createDdl)
    val triggerStatements = triggers.flatMap { t =>
      catalog.triggers.find(_.name == t.name) match
        case None => List(t.createDdl)
        case Some(existing) if existing.sql != t.createDdl => List(t.dropDdl, t.createDdl)
        case Some(_) => Nil
    }
    tableStatements ++ triggerStatements

  /** Differences between this schema and the database described by `catalog`. */
  def verify(catalog: Schema.Catalog): List[SchemaProblem] =
    val tableProblems = tables.flatMap { t =>
      catalog.table(t.name) match
        case None => List(SchemaProblem.MissingTable(t.name))
        case Some(actual) =>
          val expectedNames = t.columns.map(_.name).toSet
          val columnProblems = t.columns.flatMap { c =>
            actual.columns.find(_.name.equalsIgnoreCase(c.name)) match
              case None => List(SchemaProblem.MissingColumn(t.name, c.name, c.kind.storage.sqlName))
              case Some(a) =>
                val typeProblem =
                  if Schema.compatible(c.kind.storage, a.declaredType) then Nil
                  else List(SchemaProblem.WrongColumnType(t.name, c.name, c.kind.storage.sqlName, a.declaredType))
                val nullProblem =
                  if !c.nullable && a.nullable && !a.isRowidAlias(actual) then
                    List(SchemaProblem.NullableColumn(t.name, c.name))
                  else Nil
                val uniqueProblem =
                  if c.unique && !actual.uniqueKeys.contains(List(a.name.toLowerCase)) then
                    List(SchemaProblem.MissingUnique(t.name, c.name))
                  else Nil
                typeProblem ++ nullProblem ++ uniqueProblem
          }
          val unmapped = actual.columns
            .filter(a => !expectedNames.exists(_.equalsIgnoreCase(a.name)))
            .filter(a => !a.nullable && !a.hasDefault && !a.generated && !a.isRowidAlias(actual))
            .map(a => SchemaProblem.UnmappedRequiredColumn(t.name, a.name))
          val expectedKey = t.primaryKey.map(_.name.toLowerCase)
          val actualKey = actual.primaryKey.map(_.toLowerCase)
          val keyProblem =
            if expectedKey.nonEmpty && expectedKey.toSet != actualKey.toSet then
              List(SchemaProblem.PrimaryKeyMismatch(t.name, t.primaryKey.map(_.name), actual.primaryKey))
            else Nil
          columnProblems ++ unmapped ++ keyProblem
    }
    val triggerProblems = triggers.flatMap { t =>
      catalog.triggers.find(_.name == t.name) match
        case None => List(SchemaProblem.MissingTrigger(t.name))
        case Some(existing) if existing.sql != t.createDdl => List(SchemaProblem.OutdatedTrigger(t.name))
        case Some(_) => Nil
    }
    tableProblems ++ triggerProblems

  /** Differences between this schema and `db`. */
  def verify(db: Database): List[SchemaProblem] = verify(Schema.Catalog.read(db))

  /** Applies [[migrationPlan]] in a transaction, then verifies; throws [[SchemaMismatchException]] when differences
    * remain. Returns the statements it ran.
    */
  def migrate(db: Database): List[String] =
    db.transaction {
      val plan = migrationPlan(Schema.Catalog.read(db))
      plan.foreach(db.executeScript)
      val problems = verify(db)
      if problems.nonEmpty then throw new SchemaMismatchException(problems)
      plan
    }

object Schema:
  def apply(items: (TableDef[?] | Trigger)*): Schema =
    Schema(
      items.collect { case t: TableDef[?] => t }.toList,
      items.collect { case t: Trigger => t }.toList
    )

  val empty: Schema = Schema(Nil, Nil)

  /** The type affinity of a declared column type (https://sqlite.org/datatype3.html#determination_of_column_affinity).
    */
  def affinity(declaredType: String): String =
    val t = declaredType.toUpperCase
    if t.contains("INT") then "INTEGER"
    else if t.contains("CHAR") || t.contains("CLOB") || t.contains("TEXT") then "TEXT"
    else if t.contains("BLOB") || t.isEmpty then "BLOB"
    else if t.contains("REAL") || t.contains("FLOA") || t.contains("DOUB") then "REAL"
    else "NUMERIC"

  private def compatible(storage: StorageClass, declaredType: String): Boolean =
    (storage, affinity(declaredType)) match
      case (StorageClass.Integer, "INTEGER" | "NUMERIC") => true
      case (StorageClass.Real, "REAL" | "NUMERIC") => true
      case (StorageClass.Text, "TEXT") => true
      case (StorageClass.Blob, "BLOB") => true
      case (StorageClass.Blob, _) => declaredType.equalsIgnoreCase("ANY")
      case _ => false

  final case class CatalogColumn(
      name: String,
      declaredType: String,
      nullable: Boolean,
      hasDefault: Boolean,
      /** A generated (computed) column: inserts can not set it. */
      generated: Boolean,
      /** Position in the primary key, 1-based; 0 when not part of it. */
      primaryKeyIndex: Int
  ):
    /** An `INTEGER PRIMARY KEY` column: an alias of the rowid, never NULL, generated when not given. */
    def isRowidAlias(table: CatalogTable): Boolean =
      primaryKeyIndex == 1 && table.primaryKey.size == 1 && declaredType.equalsIgnoreCase("INTEGER") &&
        !table.withoutRowid

  final case class CatalogTable(
      name: String,
      sql: String,
      columns: List[CatalogColumn],
      /** The columns of each unique index (including UNIQUE constraints), lower case. */
      uniqueKeys: List[List[String]]
  ):
    def primaryKey: List[String] = columns.filter(_.primaryKeyIndex > 0).sortBy(_.primaryKeyIndex).map(_.name)
    def withoutRowid: Boolean = sql.toUpperCase.replaceAll("\\s+", " ").contains("WITHOUT ROWID")

  final case class CatalogTrigger(name: String, table: String, sql: String)

  /** The tables and triggers of a database. */
  final case class Catalog(tables: List[CatalogTable], triggers: List[CatalogTrigger]):
    def table(name: String): Option[CatalogTable] = tables.find(_.name.equalsIgnoreCase(name))

  object Catalog:
    private val text = ScalarKind.Text
    private val int = ScalarKind.I32
    private val bool = ScalarKind.Bool

    private final case class TableRow(name: String, sql: String)
    private final case class ColumnRow(
        table: String,
        name: String,
        tpe: String,
        notNull: Boolean,
        hasDefault: Boolean,
        hidden: Int,
        pk: Int
    )
    private final case class IndexRow(table: String, index: String, column: String)

    val tablesQuery: Sql[List[(String, String)]] = Sql.Many(
      Fragment(
        "SELECT name, sql FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite\\_%' ESCAPE '\\' ORDER BY name"
      ),
      RowCodec.product[TableRow](text, text).map(r => (r.name, r.sql))
    )

    private val columnsQuery: Sql[List[ColumnRow]] = Sql.Many(
      Fragment(
        """SELECT m.name, p.name, p.type, p."notnull", p.dflt_value IS NOT NULL, p.hidden, p.pk
          |FROM sqlite_master AS m JOIN pragma_table_xinfo(m.name) AS p
          |WHERE m.type = 'table' AND m.name NOT LIKE 'sqlite\_%' ESCAPE '\'
          |ORDER BY m.name, p.cid""".stripMargin
      ),
      RowCodec.product[ColumnRow](text, text, text, bool, bool, int, int)
    )

    private val uniqueQuery: Sql[List[IndexRow]] = Sql.Many(
      Fragment(
        """SELECT m.name, il.name, ii.name
          |FROM sqlite_master AS m JOIN pragma_index_list(m.name) AS il JOIN pragma_index_info(il.name) AS ii
          |WHERE m.type = 'table' AND il."unique" AND il.partial = 0
          |ORDER BY m.name, il.name, ii.seqno""".stripMargin
      ),
      RowCodec.product[IndexRow](text, text, text)
    )

    private val triggersQuery: Sql[List[CatalogTrigger]] = Sql.Many(
      Fragment("SELECT name, tbl_name, sql FROM sqlite_master WHERE type = 'trigger' ORDER BY name"),
      RowCodec.product[CatalogTrigger](text, text, text)
    )

    def read(db: Database): Catalog =
      val columns = columnsQuery.run(using db).groupBy(_.table)
      val unique = uniqueQuery.run(using db).groupBy(_.table)
      val tables = tablesQuery.run(using db).map { (name, sql) =>
        CatalogTable(
          name,
          sql,
          columns.getOrElse(name, Nil).map(c =>
            CatalogColumn(c.name, c.tpe, !c.notNull, c.hasDefault, c.hidden >= 2, c.pk)
          ),
          unique.getOrElse(name, Nil).groupBy(_.index).values.map(_.map(_.column.toLowerCase)).toList
        )
      }
      Catalog(tables, triggersQuery.run(using db))

/** A difference between a [[Schema]] and the database. */
enum SchemaProblem:
  case MissingTable(table: String)
  case MissingColumn(table: String, column: String, expectedType: String)
  case WrongColumnType(table: String, column: String, expectedType: String, actualType: String)

  /** The column accepts NULL but the Scala field is not an `Option`. */
  case NullableColumn(table: String, column: String)

  /** A NOT NULL column without default that the case class does not map: inserts would fail. */
  case UnmappedRequiredColumn(table: String, column: String)

  /** The field is `@unique` but no unique index covers exactly this column. */
  case MissingUnique(table: String, column: String)
  case PrimaryKeyMismatch(table: String, expected: List[String], actual: List[String])
  case MissingTrigger(trigger: String)

  /** A trigger with this name exists but its definition differs. */
  case OutdatedTrigger(trigger: String)

  def message: String = this match
    case MissingTable(t) => s"Table $t does not exist"
    case MissingColumn(t, c, e) => s"Column $t.$c ($e) does not exist"
    case WrongColumnType(t, c, e, a) => s"Column $t.$c has type '$a', expected $e"
    case NullableColumn(t, c) => s"Column $t.$c is nullable but its Scala field is not an Option"
    case UnmappedRequiredColumn(t, c) => s"Column $t.$c is NOT NULL without default and not mapped by the case class"
    case MissingUnique(t, c) => s"Column $t.$c is @unique but has no unique index"
    case PrimaryKeyMismatch(t, e, a) =>
      s"Table $t has primary key (${a.mkString(", ")}), expected (${e.mkString(", ")})"
    case MissingTrigger(n) => s"Trigger $n does not exist"
    case OutdatedTrigger(n) => s"Trigger $n differs from its definition"

/** Thrown by `migrate` when the database still differs from the schema after migrating. */
final class SchemaMismatchException(val problems: List[SchemaProblem])
    extends RuntimeException(problems.map(_.message).mkString("Database schema mismatch:\n  ", "\n  ", ""))
