package sqlitescala

import java.time.{Instant, LocalDate, LocalDateTime, LocalTime}
import java.util.UUID

/** The storage classes of SQLite that sqlitescala uses. */
enum StorageClass(val sqlName: String):
  case Integer extends StorageClass("INTEGER")
  case Real extends StorageClass("REAL")
  case Text extends StorageClass("TEXT")
  case Blob extends StorageClass("BLOB")

/** The Scala scalar types sqlitescala knows how to store in SQLite, and their representation.
  *
  * Every Scala value that reaches the database is converted to one of these kinds. Drivers only see SQLite storage
  * values: `null`, `Long`, `Double`, `String` and `Array[Byte]` ([[encode]] and [[decode]] convert them).
  */
enum ScalarKind(val storage: StorageClass, val scalaName: String):
  /** `Short`, stored as `INTEGER`. */
  case I16 extends ScalarKind(StorageClass.Integer, "Short")

  /** `Int`, stored as `INTEGER`. */
  case I32 extends ScalarKind(StorageClass.Integer, "Int")

  /** `Long`, stored as `INTEGER`. */
  case I64 extends ScalarKind(StorageClass.Integer, "Long")

  /** `Float`, stored as `REAL` (a double). */
  case F32 extends ScalarKind(StorageClass.Real, "Float")

  /** `Double`, stored as `REAL`. */
  case F64 extends ScalarKind(StorageClass.Real, "Double")

  /** `Boolean`, stored as `INTEGER` 0 or 1. */
  case Bool extends ScalarKind(StorageClass.Integer, "Boolean")

  /** `String`, stored as `TEXT`. */
  case Text extends ScalarKind(StorageClass.Text, "String")

  /** `scala.math.BigDecimal`, stored exactly as `TEXT` in plain notation without trailing zeros (`1.50` is `'1.5'`).
    * SQL can test it for equality, but not compute with it or order it.
    */
  case Decimal extends ScalarKind(StorageClass.Text, "BigDecimal")

  /** `java.util.UUID`, stored as a 16-byte `BLOB` (most significant byte first). */
  case Uuid extends ScalarKind(StorageClass.Blob, "java.util.UUID")

  /** `java.time.LocalDate`, stored as `TEXT` `YYYY-MM-DD`. */
  case Date extends ScalarKind(StorageClass.Text, "java.time.LocalDate")

  /** `java.time.LocalTime`, stored as `TEXT` `HH:MM:SS[.fraction]`, the fraction without trailing zeros. */
  case Time extends ScalarKind(StorageClass.Text, "java.time.LocalTime")

  /** `java.time.LocalDateTime`, stored as `TEXT` `YYYY-MM-DDTHH:MM:SS[.fraction]`, the fraction without trailing zeros.
    * The representation is unique and sorts like the values.
    */
  case DateTime extends ScalarKind(StorageClass.Text, "java.time.LocalDateTime")

  /** `java.time.Instant`, stored as `INTEGER` microseconds since 1970-01-01T00:00:00Z. Nanoseconds are truncated. */
  case Timestamp extends ScalarKind(StorageClass.Integer, "java.time.Instant")

  /** `Array[Byte]`, stored as `BLOB`. */
  case Blob extends ScalarKind(StorageClass.Blob, "Array[Byte]")

  /** The SQLite storage value of `value`, a non-null value of this kind. */
  def encode(value: Any): Any = this match
    case I16 => value.asInstanceOf[Short].toLong
    case I32 => value.asInstanceOf[Int].toLong
    case I64 => value.asInstanceOf[Long]
    case F32 => value.asInstanceOf[Float].toDouble
    case F64 => value.asInstanceOf[Double]
    case Bool => if value.asInstanceOf[Boolean] then 1L else 0L
    case Text => value.asInstanceOf[String]
    case Decimal => ScalarKind.decimalText(value.asInstanceOf[BigDecimal])
    case Uuid => ScalarKind.uuidBytes(value.asInstanceOf[UUID])
    case Date => ScalarKind.dateText(value.asInstanceOf[LocalDate])
    case Time => ScalarKind.timeText(value.asInstanceOf[LocalTime])
    case DateTime =>
      val dt = value.asInstanceOf[LocalDateTime]
      ScalarKind.dateText(dt.toLocalDate) + "T" + ScalarKind.timeText(dt.toLocalTime)
    case Timestamp => ScalarKind.instantMicros(value.asInstanceOf[Instant])
    case Blob => value.asInstanceOf[Array[Byte]]

  /** The Scala value of a non-null SQLite storage value. */
  def decode(raw: Any): Any = this match
    case I16 => ScalarKind.integer(raw, this).toShort
    case I32 => ScalarKind.integer(raw, this).toInt
    case I64 => ScalarKind.integer(raw, this)
    case F32 => ScalarKind.real(raw, this).toFloat
    case F64 => ScalarKind.real(raw, this)
    case Bool => ScalarKind.integer(raw, this) != 0L
    case Text => ScalarKind.text(raw, this)
    case Decimal => BigDecimal(ScalarKind.text(raw, this))
    case Uuid => ScalarKind.uuidOf(ScalarKind.bytes(raw, this))
    case Date => LocalDate.parse(ScalarKind.text(raw, this))
    case Time => LocalTime.parse(ScalarKind.text(raw, this))
    case DateTime => LocalDateTime.parse(ScalarKind.text(raw, this).replace(' ', 'T'))
    case Timestamp =>
      val micros = ScalarKind.integer(raw, this)
      Instant.ofEpochSecond(Math.floorDiv(micros, 1000000L), Math.floorMod(micros, 1000000L) * 1000L)
    case Blob => ScalarKind.bytes(raw, this)

object ScalarKind:

  /** Plain notation without trailing zeros: the unique text of a decimal value. */
  def decimalText(d: BigDecimal): String =
    if d.signum == 0 then "0" else d.bigDecimal.stripTrailingZeros.toPlainString

  def uuidBytes(u: UUID): Array[Byte] =
    val out = new Array[Byte](16)
    var i = 0
    while i < 8 do
      out(i) = (u.getMostSignificantBits >>> (56 - 8 * i)).toByte
      out(i + 8) = (u.getLeastSignificantBits >>> (56 - 8 * i)).toByte
      i += 1
    out

  def uuidOf(b: Array[Byte]): UUID =
    if b.length != 16 then throw new IllegalArgumentException(s"A UUID needs 16 bytes, found ${b.length}")
    var msb = 0L
    var lsb = 0L
    var i = 0
    while i < 8 do
      msb = (msb << 8) | (b(i) & 0xff)
      lsb = (lsb << 8) | (b(i + 8) & 0xff)
      i += 1
    new UUID(msb, lsb)

  def dateText(d: LocalDate): String =
    val y = d.getYear
    if y < 0 || y > 9999 then throw new IllegalArgumentException(s"SQLite dates must be between years 0 and 9999: $d")
    d.toString

  private def two(i: Int): String = if i < 10 then "0" + i else i.toString

  /** `HH:MM:SS`, then the fraction of second without trailing zeros. */
  def timeText(t: LocalTime): String =
    val base = s"${two(t.getHour)}:${two(t.getMinute)}:${two(t.getSecond)}"
    val nano = t.getNano
    if nano == 0 then base
    else
      val digits = (1000000000 + nano).toString.drop(1)
      base + "." + digits.reverse.dropWhile(_ == '0').reverse

  def instantMicros(i: Instant): Long =
    Math.addExact(Math.multiplyExact(i.getEpochSecond, 1000000L), (i.getNano / 1000).toLong)

  private def mismatch(raw: Any, kind: ScalarKind): Nothing =
    val shown = raw match
      case b: Array[Byte] => s"a BLOB of ${b.length} bytes"
      case s: String => s"the TEXT '$s'"
      case d: Double => s"the REAL $d"
      case l: Long => s"the INTEGER $l"
      case other => String.valueOf(other)
    throw new IllegalArgumentException(s"Can not read $shown as ${kind.scalaName}")

  private[sqlitescala] def integer(raw: Any, kind: ScalarKind): Long = raw match
    case l: Long => l
    case i: Int => i.toLong
    case d: Double =>
      // -2^63 is excluded: it is also what an overflowing negative result rounds to.
      if d.isWhole && d > -9.223372036854776e18 && d < 9.223372036854776e18 then d.toLong
      else
        throw new ArithmeticException(
          s"SQLite returned the REAL $d for a ${kind.scalaName}: the integer computation overflowed 64 bits, " +
            "and SQLite continued with floating point numbers"
        )
    case other => mismatch(other, kind)

  private[sqlitescala] def real(raw: Any, kind: ScalarKind): Double = raw match
    case d: Double => d
    case l: Long => l.toDouble
    case i: Int => i.toDouble
    case other => mismatch(other, kind)

  private[sqlitescala] def text(raw: Any, kind: ScalarKind): String = raw match
    case s: String => s
    case other => mismatch(other, kind)

  private[sqlitescala] def bytes(raw: Any, kind: ScalarKind): Array[Byte] = raw match
    case b: Array[Byte] => b
    case other => mismatch(other, kind)
