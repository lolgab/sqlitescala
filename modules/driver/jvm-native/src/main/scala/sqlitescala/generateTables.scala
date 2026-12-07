package sqlitescala

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

/** Writes the case classes of the tables of a SQLite database file (see [[TableGenerator]]).
  *
  * {{{
  * sbt "runMain sqlitescala.generateTables --db app.db --package myapp.db --output src/main/scala/myapp/db/Tables.scala"
  * }}}
  *
  * Options, which can be repeated:
  *   - `--class products=Product`: the class name of a table (default: the table name in PascalCase);
  *   - `--type products.id=myapp.ProductId`: the Scala type of a column, for opaque types, types with a `Mapped`
  *     instance and dates stored as TEXT (`Option[...]` is added for nullable columns);
  *   - `--check`: exit with status 1 when the file is missing or outdated, without writing it.
  */
@main def generateTables(args: String*): Unit =
  val options = TableGeneratorCli.parse(args.toList)
  def single(name: String): Option[String] = options.get(name).flatMap(_.lastOption)
  def required(name: String): String = single(name).getOrElse(TableGeneratorCli.usage(s"missing --$name"))
  def pairs(name: String): Map[String, String] =
    options.getOrElse(name, Nil).map { s =>
      s.split("=", 2) match
        case Array(k, v) => k -> v
        case _ => TableGeneratorCli.usage(s"--$name expects key=value, found '$s'")
    }.toMap
  val config = TableGenerator.Config(required("package"), pairs("class"), pairs("type"))
  val output = Paths.get(required("output"))
  val db = Sqlite.open(required("db"))
  try
    TableGenerator.unsupportedColumns(db).foreach(c => System.err.println(s"sqlitescala: not mapped: $c"))
    if options.contains("check") then
      if TableGeneratorCli.isUpToDate(db, output, config) then println(s"$output is up to date")
      else
        System.err.println(s"$output is outdated: regenerate it")
        sys.exit(1)
    else if TableGeneratorCli.write(db, output, config) then println(s"Wrote $output")
    else println(s"$output is up to date")
  finally db.close()

/** File operations of the table generator. */
object TableGeneratorCli:

  /** Writes the file; returns true when it changed. */
  def write(db: Database, output: Path, config: TableGenerator.Config): Boolean =
    val source = TableGenerator.generate(db, config)
    if current(output).contains(source) then false
    else
      Option(output.getParent).foreach(Files.createDirectories(_))
      Files.write(output, source.getBytes(StandardCharsets.UTF_8))
      true

  /** True when `output` contains the classes of `db`. */
  def isUpToDate(db: Database, output: Path, config: TableGenerator.Config): Boolean =
    current(output).contains(TableGenerator.generate(db, config))

  private def current(output: Path): Option[String] =
    if Files.exists(output) then Some(new String(Files.readAllBytes(output), StandardCharsets.UTF_8)) else None

  def parse(args: List[String]): Map[String, List[String]] = args match
    case Nil => Map.empty
    case "--check" :: rest => parse(rest) + ("check" -> Nil)
    case flag :: value :: rest if flag.startsWith("--") =>
      val tail = parse(rest)
      val key = flag.drop(2)
      tail + (key -> (value :: tail.getOrElse(key, Nil)))
    case other :: _ => usage(s"unexpected argument '$other'")

  def usage(error: String): Nothing =
    System.err.println(
      s"""sqlitescala: $error
         |usage: generateTables --db <file> --package <package> --output <file.scala>
         |         [--class table=Name]... [--type table.column=Type]... [--check]""".stripMargin
    )
    sys.exit(2)
