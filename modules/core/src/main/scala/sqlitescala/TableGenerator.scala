package sqlitescala

import java.util.regex.Pattern

/** Generates the case classes of the tables of a SQLite database, ready for `table[...]`.
  *
  * Column types follow the declared type affinity: `INTEGER` columns are `Long`, `REAL` columns `Double`, `TEXT`
  * columns `String` and `BLOB` columns `Array[Byte]`. The CHECK constraints that [[tableDef]] writes narrow them:
  * `IN (0, 1)` gives `Boolean`, the `Int` and `Short` ranges give `Int` and `Short`, `length(c) = 16` on a BLOB gives
  * `UUID`. Columns with `NUMERIC` affinity (or `ANY`) are left out. `INTEGER PRIMARY KEY` columns, aliases of the
  * rowid, are `@generated`.
  *
  * The command line runs on the JVM and Scala Native (`sqlitescala-driver`):
  * {{{
  * sbt "runMain sqlitescala.generateTables --db app.db --package myapp.db --output src/main/scala/myapp/db/Tables.scala"
  * }}}
  */
object TableGenerator:

  /** How to generate the classes. Keys are table names (`--class`) or `table.column` (`--type`). */
  final case class Config(
      packageName: String,
      classNames: Map[String, String] = Map.empty,
      columnTypes: Map[String, String] = Map.empty
  )

  final case class Column(
      name: String,
      declaredType: String,
      nullable: Boolean,
      primaryKey: Boolean,
      generated: Boolean,
      unique: Boolean,
      kind: Option[ScalarKind]
  )

  final case class Table(name: String, columns: List[Column])

  private def checkPattern(column: String, body: String): Pattern =
    val name = Pattern.quote(column)
    Pattern.compile(s"""(?i)CHECK\\s*\\(\\s*(?:"$name"|`$name`|\\[$name\\]|$name)\\s*$body\\s*\\)""")

  private def lengthPattern(column: String): Pattern =
    val name = Pattern.quote(column)
    Pattern.compile(
      s"""(?i)CHECK\\s*\\(\\s*length\\s*\\(\\s*(?:"$name"|`$name`|\\[$name\\]|$name)\\s*\\)\\s*=\\s*16\\s*\\)"""
    )

  /** The kind of a column from its declared type and the CHECK constraints of the table. */
  def kindOf(table: Schema.CatalogTable, column: Schema.CatalogColumn): Option[ScalarKind] =
    def has(p: Pattern) = p.matcher(table.sql).find()
    Schema.affinity(column.declaredType) match
      case "INTEGER" =>
        if has(checkPattern(column.name, "IN\\s*\\(\\s*0\\s*,\\s*1\\s*\\)")) then Some(ScalarKind.Bool)
        else if has(checkPattern(column.name, "BETWEEN\\s+-2147483648\\s+AND\\s+2147483647")) then Some(ScalarKind.I32)
        else if has(checkPattern(column.name, "BETWEEN\\s+-32768\\s+AND\\s+32767")) then Some(ScalarKind.I16)
        else Some(ScalarKind.I64)
      case "REAL" => Some(ScalarKind.F64)
      case "TEXT" => Some(ScalarKind.Text)
      case "BLOB" if column.declaredType.nonEmpty =>
        if has(lengthPattern(column.name)) then Some(ScalarKind.Uuid) else Some(ScalarKind.Blob)
      case _ => None

  /** Reads the tables of `db`. */
  def read(db: Database): List[Table] =
    Schema.Catalog.read(db).tables.map { t =>
      Table(
        t.name,
        t.columns.filterNot(_.generated).map { c =>
          val rowid = c.isRowidAlias(t)
          Column(
            name = c.name,
            declaredType = c.declaredType,
            nullable = c.nullable && !rowid,
            primaryKey = c.primaryKeyIndex > 0,
            generated = rowid,
            unique = t.uniqueKeys.contains(List(c.name.toLowerCase)),
            kind = kindOf(t, c)
          )
        }
      )
    }

  private val keywords = Set(
    "abstract",
    "case",
    "catch",
    "class",
    "def",
    "do",
    "else",
    "enum",
    "export",
    "extends",
    "false",
    "final",
    "finally",
    "for",
    "given",
    "if",
    "implicit",
    "import",
    "lazy",
    "match",
    "new",
    "null",
    "object",
    "override",
    "package",
    "private",
    "protected",
    "return",
    "sealed",
    "super",
    "then",
    "throw",
    "trait",
    "true",
    "try",
    "type",
    "val",
    "var",
    "while",
    "with",
    "yield"
  )

  /** A Scala identifier, backticked when needed. */
  private def ident(name: String): String =
    if name.matches("[A-Za-z][A-Za-z0-9_]*") && !keywords(name) then name
    else if name.contains('`') then throw new IllegalArgumentException(s"Unsupported identifier '$name'")
    else s"`$name`"

  private def quoted(s: String): String = "\"" + s.replace("\\", "\\\\").replace("\"", "\\\"") + "\""

  def scalaType(kind: ScalarKind): String = kind.scalaName

  /** The class of one table, or `None` when no column has a supported type. */
  def renderClass(t: Table, config: Config): Option[String] =
    val (supported, unsupported) = t.columns.partition(_.kind.isDefined)
    if supported.isEmpty then None
    else
      val className = config.classNames.getOrElse(t.name, Naming.pascalCase(t.name))
      val tableAnnotation = Option.when(Naming.snakeCase(className) != t.name)(s"@tableName(${quoted(t.name)})")
      val fields = supported.map { c =>
        val field = Naming.camelCase(c.name)
        val base = config.columnTypes.getOrElse(s"${t.name}.${c.name}", scalaType(c.kind.get))
        val annotations = List(
          Option.when(c.primaryKey)("@primaryKey"),
          Option.when(c.generated)("@generated"),
          Option.when(c.unique && !c.primaryKey)("@unique"),
          Option.when(Naming.snakeCase(field) != c.name)(s"@columnName(${quoted(c.name)})")
        ).flatten
        val tpe = if c.nullable then s"Option[$base]" else base
        s"    ${(annotations :+ s"${ident(field)}: $tpe").mkString(" ")}"
      }
      val notMapped =
        if unsupported.isEmpty then ""
        else
          unsupported
            .map(c => s"${c.name} (${if c.declaredType.isEmpty then "no type" else c.declaredType})")
            .mkString(" Not mapped: ", ", ", ".")
      val doc = s"/** Table `${t.name}`.$notMapped */"
      Some(
        (List(doc) ++ tableAnnotation ++
          List(s"final case class ${ident(className)}(", fields.mkString(",\n"), ")")).mkString("\n")
      )

  /** The source file with the classes of `tables`. */
  def render(tables: List[Table], config: Config): String =
    val classes = tables.sortBy(_.name).flatMap(renderClass(_, config))
    val pkg = if config.packageName.isEmpty then "" else s"package ${config.packageName}\n\n"
    s"""|// Generated by sqlitescala.TableGenerator from the SQLite schema. Do not edit: regenerate it.
        |${pkg}import sqlitescala.*
        |
        |${classes.mkString("\n\n")}
        |""".stripMargin

  /** The source file for the database `db`. */
  def generate(db: Database, config: Config): String = render(read(db), config)

  /** Columns left out of the classes because their type is not supported. */
  def unsupportedColumns(db: Database): List[String] =
    read(db).flatMap(t => t.columns.filter(_.kind.isEmpty).map(c => s"${t.name}.${c.name} (${c.declaredType})"))
