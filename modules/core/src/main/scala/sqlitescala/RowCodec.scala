package sqlitescala

import scala.deriving.Mirror

/** A column the drivers read: its kind and whether it may be `NULL`. */
final case class Column(kind: ScalarKind, nullable: Boolean)

/** How to assemble a Scala value from the columns of one row. */
enum RowPlan:
  /** Column `index` (0-based). When `nullable` the result is an `Option`. `fromDb` converts the decoded value of a
    * [[Mapped]] type; it is `null` when no conversion is needed.
    */
  case Value(index: Int, nullable: Boolean, fromDb: (Any => Any) | Null)

  /** A case class. */
  case Product(mirror: Mirror.Product, fields: IArray[RowPlan])

  /** A tuple or named tuple (any arity). */
  case Tuple(fields: IArray[RowPlan])

  /** Applies `f` to the value decoded by `inner`. */
  case Transform(inner: RowPlan, f: Any => Any)

  /** An optional case class or tuple, present when the boolean column `flagIndex` is true. */
  case OptionalRow(flagIndex: Int, inner: RowPlan)

  /** The unit value; reads nothing. */
  case UnitValue

/** Decodes a row made of `columns` into an `A`. */
final case class RowCodec[A](columns: IArray[Column], plan: RowPlan):

  /** `values(i)` is the SQLite storage value of `columns(i)`: `null`, `Long`, `Double`, `String` or `Array[Byte]`. */
  def decode(values: IArray[Any]): A =
    if values.length < columns.length then
      throw new IllegalArgumentException(s"Expected ${columns.length} columns, found ${values.length}")
    RowCodec.run(plan, columns, values).asInstanceOf[A]

  def map[B](f: A => B): RowCodec[B] =
    RowCodec(columns, RowPlan.Transform(plan, f.asInstanceOf[Any => Any]))

object RowCodec:
  val unit: RowCodec[Unit] = RowCodec(IArray.empty, RowPlan.UnitValue)

  def single[A](kind: ScalarKind, nullable: Boolean = false): RowCodec[A] =
    RowCodec(IArray(Column(kind, nullable)), RowPlan.Value(0, nullable, null))

  /** A case class whose fields are the columns, in order, none of them nullable. */
  def product[A](kinds: ScalarKind*)(using m: Mirror.ProductOf[A]): RowCodec[A] =
    RowCodec(
      IArray.from(kinds.map(Column(_, nullable = false))),
      RowPlan.Product(m, IArray.from(kinds.indices.map(i => RowPlan.Value(i, nullable = false, null))))
    )

  private def run(plan: RowPlan, columns: IArray[Column], values: IArray[Any]): Any = plan match
    case RowPlan.Value(index, nullable, fromDb) =>
      val raw = values(index)
      if raw == null then
        if nullable then None
        else
          throw new NullPointerException(
            s"Column ${index + 1} is NULL but its Scala type is not an Option. Use Option[...] or headOption if the " +
              "value can be missing (SQLite also returns NULL for a division by zero)."
          )
      else
        val decoded = columns(index).kind.decode(raw)
        val value = if fromDb == null then decoded else fromDb.nn(decoded)
        if nullable then Some(value) else value
    case RowPlan.Product(mirror, fields) =>
      mirror.fromProduct(scala.Tuple.fromArray(Array.tabulate[Object](fields.length)(i =>
        run(fields(i), columns, values).asInstanceOf[Object]
      )))
    case RowPlan.Transform(inner, f) => f(run(inner, columns, values))
    case RowPlan.Tuple(fields) =>
      scala.Tuple.fromArray(Array.tabulate[Object](fields.length)(i =>
        run(fields(i), columns, values).asInstanceOf[Object]
      ))
    case RowPlan.OptionalRow(flagIndex, inner) =>
      values(flagIndex) match
        case null => None
        case flag if ScalarKind.integer(flag, ScalarKind.Bool) != 0L => Some(run(inner, columns, values))
        case _ => None
    case RowPlan.UnitValue => ()
