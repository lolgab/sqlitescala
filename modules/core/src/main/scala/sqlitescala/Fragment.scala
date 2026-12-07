package sqlitescala

/** A bound parameter: a Scala value of `kind` (see [[ScalarKind]]), or `null` for SQL `NULL`. */
final case class Param(value: Any, kind: ScalarKind):

  /** The value as SQLite stores it: `null`, `Long`, `Double`, `String` or `Array[Byte]`. */
  def storage: Any = if value == null then null else kind.encode(value)

  override def equals(other: Any): Boolean = other match
    case p: Param =>
      p.kind == kind &&
      ((value, p.value) match
        case (a: Array[Byte], b: Array[Byte]) => a.sameElements(b)
        case (a, b) => a == b)
    case _ => false

  override def hashCode: Int = (
    kind,
    value match
      case a: Array[Byte] => a.toSeq
      case v => v
  ).hashCode

  override def toString: String = s"${Param.literal(storage)}: ${kind.scalaName}"

object Param:
  /** Used by generated code for optional values. */
  def nullable(value: Option[Any], kind: ScalarKind): Param = Param(value.orNull, kind)

  /** A storage value as a SQL literal. */
  def literal(storage: Any): String = storage match
    case null => "NULL"
    case l: Long => l.toString
    case d: Double =>
      if d.isNaN then "NULL"
      else if d.isPosInfinity then "9e999"
      else if d.isNegInfinity then "-9e999"
      else d.toString
    case s: String =>
      if s.contains('\u0000') then throw new IllegalArgumentException("SQL text literals can not contain NUL")
      "'" + s.replace("'", "''") + "'"
    case b: Array[Byte] => b.map(x => f"${x & 0xff}%02x").mkString("X'", "", "'")
    case other => throw new IllegalArgumentException(s"Not a SQLite value: $other")

/** SQL text interleaved with parameters: `parts.length == params.length + 1`. */
final class Fragment(val parts: IArray[String], val params: IArray[Param]):
  require(parts.length == params.length + 1, "Fragment parts and params are misaligned")

  /** Renders the SQL, writing each parameter with `placeholder(index)` (1-based). */
  def render(placeholder: Int => String): String =
    val sb = new StringBuilder(parts(0))
    var i = 0
    while i < params.length do
      sb.append(placeholder(i + 1))
      sb.append(parts(i + 1))
      i += 1
    sb.toString

  /** The SQL with `?` placeholders. */
  def sql: String = render(_ => "?")

  /** The parameters as SQLite storage values, in placeholder order. */
  def storageParams: IArray[Any] = params.map(_.storage)

  /** SQL with every parameter written as a literal. */
  def inlined: String = render(i => Param.literal(params(i - 1).storage))

  override def equals(other: Any): Boolean = other match
    case f: Fragment => parts.sameElements(f.parts) && params.sameElements(f.params)
    case _ => false

  override def hashCode: Int = (parts.toSeq, params.toSeq).hashCode

  override def toString: String =
    if params.isEmpty then sql
    else s"$sql -- ${params.zipWithIndex.map((p, i) => s"?${i + 1} = $p").mkString(", ")}"

object Fragment:
  def apply(sql: String): Fragment = new Fragment(IArray(sql), IArray.empty)
  def apply(parts: IArray[String], params: IArray[Param]): Fragment = new Fragment(parts, params)

/** Quoting of SQL identifiers. */
object SqlIdent:
  def quote(name: String): String = "\"" + name.replace("\"", "\"\"") + "\""
