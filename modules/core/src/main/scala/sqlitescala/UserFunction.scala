package sqlitescala

import scala.annotation.compileTimeOnly

/** A SQL function implemented in Scala, created with [[sqlFunction]] or [[sqlAggregate]].
  *
  * Register it on each connection with `db.register(f)` (SQLite keeps application-defined functions per connection),
  * then call it inside `db { ... }` with `f.call(...)`. Outside SQL, `f(...)` calls the Scala function directly.
  */
sealed abstract class UserFunction(val name: String, val arity: Int, val deterministic: Boolean):
  /** The SQL name, as a singleton type, so that macros can call this function. */
  type Name <: String

  private[sqlitescala] def registerOn(db: Database): Unit

  override def toString: String = s"UserFunction($name/$arity)"

/** A scalar SQL function implemented in Scala. `impl` converts SQLite storage values. */
sealed abstract class ScalarFunction(name: String, arity: Int, deterministic: Boolean, impl: IArray[Any] => Any)
    extends UserFunction(name, arity, deterministic):
  private[sqlitescala] def registerOn(db: Database): Unit = db.createFunction(name, arity, deterministic, impl)

/** An aggregate SQL function implemented in Scala. */
sealed abstract class AggregateFunction(
    name: String,
    arity: Int,
    deterministic: Boolean,
    start: () => Database.Aggregation
) extends UserFunction(name, arity, deterministic):
  private[sqlitescala] def registerOn(db: Database): Unit = db.createAggregate(name, arity, deterministic, start)

private inline val CallMsg = "call can only be used inside db { ... } or a trigger"

final class ScalarFunction0[R](
    name: String,
    deterministic: Boolean,
    f: () => R,
    impl: IArray[Any] => Any
) extends ScalarFunction(name, 0, deterministic, impl):
  def apply(): R = f()
  @compileTimeOnly(CallMsg) def call(): R = throw new NotImplementedError

final class ScalarFunction1[A1, R](
    name: String,
    deterministic: Boolean,
    f: A1 => R,
    impl: IArray[Any] => Any
) extends ScalarFunction(name, 1, deterministic, impl):
  def apply(a1: A1): R = f(a1)
  @compileTimeOnly(CallMsg) def call(a1: A1): R = throw new NotImplementedError

final class ScalarFunction2[A1, A2, R](
    name: String,
    deterministic: Boolean,
    f: (A1, A2) => R,
    impl: IArray[Any] => Any
) extends ScalarFunction(name, 2, deterministic, impl):
  def apply(a1: A1, a2: A2): R = f(a1, a2)
  @compileTimeOnly(CallMsg) def call(a1: A1, a2: A2): R = throw new NotImplementedError

final class ScalarFunction3[A1, A2, A3, R](
    name: String,
    deterministic: Boolean,
    f: (A1, A2, A3) => R,
    impl: IArray[Any] => Any
) extends ScalarFunction(name, 3, deterministic, impl):
  def apply(a1: A1, a2: A2, a3: A3): R = f(a1, a2, a3)
  @compileTimeOnly(CallMsg) def call(a1: A1, a2: A2, a3: A3): R = throw new NotImplementedError

final class ScalarFunction4[A1, A2, A3, A4, R](
    name: String,
    deterministic: Boolean,
    f: (A1, A2, A3, A4) => R,
    impl: IArray[Any] => Any
) extends ScalarFunction(name, 4, deterministic, impl):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4): R = f(a1, a2, a3, a4)
  @compileTimeOnly(CallMsg) def call(a1: A1, a2: A2, a3: A3, a4: A4): R = throw new NotImplementedError

final class ScalarFunction5[A1, A2, A3, A4, A5, R](
    name: String,
    deterministic: Boolean,
    f: (A1, A2, A3, A4, A5) => R,
    impl: IArray[Any] => Any
) extends ScalarFunction(name, 5, deterministic, impl):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5): R = f(a1, a2, a3, a4, a5)
  @compileTimeOnly(CallMsg) def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5): R = throw new NotImplementedError

final class ScalarFunction6[A1, A2, A3, A4, A5, A6, R](
    name: String,
    deterministic: Boolean,
    f: (A1, A2, A3, A4, A5, A6) => R,
    impl: IArray[Any] => Any
) extends ScalarFunction(name, 6, deterministic, impl):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6): R = f(a1, a2, a3, a4, a5, a6)
  @compileTimeOnly(CallMsg) def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6): R = throw new NotImplementedError

final class ScalarFunction7[A1, A2, A3, A4, A5, A6, A7, R](
    name: String,
    deterministic: Boolean,
    f: (A1, A2, A3, A4, A5, A6, A7) => R,
    impl: IArray[Any] => Any
) extends ScalarFunction(name, 7, deterministic, impl):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7): R = f(a1, a2, a3, a4, a5, a6, a7)
  @compileTimeOnly(CallMsg) def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7): R =
    throw new NotImplementedError

final class ScalarFunction8[A1, A2, A3, A4, A5, A6, A7, A8, R](
    name: String,
    deterministic: Boolean,
    f: (A1, A2, A3, A4, A5, A6, A7, A8) => R,
    impl: IArray[Any] => Any
) extends ScalarFunction(name, 8, deterministic, impl):
  def apply(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8): R = f(a1, a2, a3, a4, a5, a6, a7, a8)
  @compileTimeOnly(CallMsg) def call(a1: A1, a2: A2, a3: A3, a4: A4, a5: A5, a6: A6, a7: A7, a8: A8): R =
    throw new NotImplementedError

/** An aggregate SQL function implemented in Scala. `A` is the argument; a tuple for several arguments. */
final class UserAggregate[A, R](name: String, deterministic: Boolean, arity: Int, start: () => Database.Aggregation)
    extends AggregateFunction(name, arity, deterministic, start):
  /** The aggregate of the values of `query`, or of the rows of a group inside `groupBy(...).map`. For several
    * arguments, `query` returns tuples.
    */
  @compileTimeOnly(CallMsg) def call(query: Query[A]): R = throw new NotImplementedError
