package sqlitescala.tests

import sqlitescala.*

import java.time.{Instant, LocalDate, LocalDateTime, LocalTime}
import java.util.UUID

final case class Account(@primaryKey @generated id: Long, owner: String, balanceCents: Long, email: Option[String])

@tableName("transfers")
final case class Transfer(
    @primaryKey @generated id: Long,
    @columnName("from_account") from: Long,
    @columnName("to_account") to: Long,
    amountCents: Long,
    note: Option[String]
)

object Ids:
  opaque type UserId = Long
  object UserId:
    def apply(l: Long): UserId = l
  extension (u: UserId) inline def value: Long = u

import Ids.UserId

final case class Email(value: String)
object Email:
  given Mapped[Email, String] = Mapped(Email(_), _.value)

enum Status:
  case Active, Suspended

object Status:
  given Mapped[Status, String] = Mapped.enumByName[Status]

final case class User(@primaryKey id: UserId, @unique email: Email, status: Status, createdAt: Instant)

final case class AllTypes(
    @primaryKey id: Int,
    s: Short,
    l: Long,
    f: Float,
    d: Double,
    n: BigDecimal,
    b: Boolean,
    t: String,
    u: UUID,
    date: LocalDate,
    time: LocalTime,
    ts: LocalDateTime,
    bytes: Array[Byte],
    instant: Instant,
    optInt: Option[Int],
    optText: Option[String],
    user: UserId,
    email: Email,
    optEmail: Option[Email],
    status: Status
)

/** Test data shared by the suites. */
object Data:
  val accounts: List[Account] = List(
    Account(1, "alice", 10050, Some("alice@example.com")),
    Account(2, "bob", 2000, None),
    Account(3, "carol", 0, Some("carol@example.com")),
    Account(4, "dave", 7525, None),
    Account(5, "alice", 500, Some("alice2@example.com"))
  )

  val transfers: List[Transfer] = List(
    Transfer(1, 1, 2, 1000, Some("rent")),
    Transfer(2, 1, 3, 550, None),
    Transfer(3, 2, 1, 100, Some("coffee")),
    Transfer(4, 4, 1, 3000, None),
    Transfer(5, 4, 2, 225, Some("snack"))
  )

  val schema: Schema = Schema(tableDef[Account], tableDef[Transfer], tableDef[User], tableDef[AllTypes])

  def load(conn: Database): Unit =
    given Database = conn
    schema.migrate(conn)
    accounts.foreach(a => db { table[Account].insert(a) }.run)
    transfers.foreach(t => db { table[Transfer].insert(t) }.run)
