package sqlitescala.internal

import sqlitescala.*

import scala.collection.mutable.ListBuffer

/** Translates Scala expressions and queries to SQL expressions and selects. */
private[sqlitescala] trait Translate extends Ir:
  import q.reflect.*
  import SExpr.*
  import Shape.*

  // ---------------------------------------------------------------------------------------------
  // Context

  enum Mode:
    /** `db { ... }`: values that do not depend on rows are evaluated in Scala and sent as parameters. */
    case Client

    /** Triggers: everything runs in the database; only constants can be captured. */
    case Server

  def mode: Mode

  enum Binding:
    case Value(shape: Shape)

    /** Re-translated at each use (pure values and queries). */
    case Lazy(rhs: Term, env: Env)

    /** A local `def`, inlined at each call. */
    case Def(params: List[Symbol], body: Term, env: Env)

  type Env = Map[Symbol, Binding]

  /** Symbols defined inside the translated code: lambda parameters, local vals and defs. */
  var localSymbols: Set[Symbol] = Set.empty

  /** Values evaluated in Scala (client mode). */
  val liftedRoots = ListBuffer.empty[Term]

  /** Parameters: (root index, field path, type). */
  val params = ListBuffer.empty[(Int, List[String], ScalarInfo)]

  private var inlineDepth = 0

  // ---------------------------------------------------------------------------------------------
  // Types

  def isQueryType(t: TypeRepr): Boolean =
    val n = normalize(t)
    !(n =:= TypeRepr.of[Nothing]) && n <:< TypeRepr.of[Query[?]]

  def queryElem(t: TypeRepr): TypeRepr =
    normalize(t).baseType(TypeRepr.of[Query[?]].typeSymbol).typeArgs.head

  def infoOf(t: Term): ScalarInfo = scalarInfoOrFail(t.tpe, t)

  lazy val intInfo: ScalarInfo = ScalarInfo(ScalarKind.I32, false, TypeRepr.of[Int], None)
  lazy val longInfo: ScalarInfo = ScalarInfo(ScalarKind.I64, false, TypeRepr.of[Long], None)
  lazy val doubleInfo: ScalarInfo = ScalarInfo(ScalarKind.F64, false, TypeRepr.of[Double], None)
  lazy val textInfo: ScalarInfo = ScalarInfo(ScalarKind.Text, false, TypeRepr.of[String], None)

  /** The shape of a value of type `t` made of NULLs (for `None` of rows). */
  def nullShape(t: TypeRepr, at: Tree): Shape =
    scalarInfo(t) match
      case Some(info) => Scalar(Text("NULL"), info)
      case None =>
        optionArg(t) match
          case Some(inner) if isRowType(inner) => OptRow(FalseE, nullShape(inner, at), normalize(inner))
          case _ if isRowType(t) => Row(normalize(t), rowFields(t).map((_, n, ft) => n -> nullShape(ft, at)))
          case _ => fail(s"Unsupported type ${t.show}", at)

  /** Gives `s` the type `t` when `s` is an untyped `None`. */
  def coerce(s: Shape, t: TypeRepr, at: Tree): Shape = s match
    case NullValue =>
      val n = normalize(t)
      if n <:< TypeRepr.of[None.type] then NullValue else nullShape(n, at)
    case other => other

  // ---------------------------------------------------------------------------------------------
  // Lifting (client mode)

  private def isConstant(t: Term): Boolean = normalizeConst(t.tpe).isDefined

  private def normalizeConst(t: TypeRepr): Option[Constant] = t.widenTermRefByName.dealias match
    case ConstantType(c) => Some(c)
    case _ => None

  /** True when `t` reads rows or locals of the translated code, defined outside `t` itself. */
  def referencesLocalOrDsl(t: Tree): Boolean =
    val inner = collection.mutable.Set.empty[Symbol]
    val defs = new TreeTraverser:
      override def traverseTree(tree: Tree)(owner: Symbol): Unit =
        tree match
          case d: Definition => inner += d.symbol
          case _ => ()
        super.traverseTree(tree)(owner)
    defs.traverseTree(t)(Symbol.spliceOwner)
    var found = false
    val acc = new TreeTraverser:
      override def traverseTree(tree: Tree)(owner: Symbol): Unit =
        if !found then
          tree match
            case i: Ident if (localSymbols.contains(i.symbol) && !inner.contains(i.symbol)) || isDslSymbol(i.symbol) =>
              found = true
            case s: Select if isDslSymbol(s.symbol) => found = true
            case _ => super.traverseTree(tree)(owner)
    acc.traverseTree(t)(Symbol.spliceOwner)
    found

  def liftableType(t: TypeRepr): Boolean =
    scalarInfo(t).isDefined || (isRowType(t) && rowFields(t).forall((_, _, ft) => liftableType(ft)))

  def canLift(t: Term): Boolean =
    !isConstant(t) && !isLiteralConversion(t) && liftableType(t.tpe) && !referencesLocalOrDsl(t) && !isUnitLike(t) &&
      (mode == Mode.Client || isStablePath(t))

  private def isLiteral(t: Term): Boolean = t match
    case Literal(_) => true
    case _ => false

  /** `BigDecimal(2)`, `BigDecimal("1.5")`, `Some(1)`: written inline. */
  private def isLiteralConversion(t: Term): Boolean = stripTyped(t) match
    case Apply(fn, List(arg)) if isLiteral(stripTyped(arg)) =>
      val n = fn.symbol.fullName
      n == "scala.math.BigDecimal$.apply" || n.startsWith("scala.math.BigDecimal$.") && n.endsWith("2bigDecimal") ||
      n == "scala.Some$.apply" || n == "scala.Option$.apply"
    case _ => false

  /** An immutable value reachable from a static path (object members, enum cases). Triggers may capture these: they are
    * written as literals in the trigger body.
    */
  def isStablePath(t: Term): Boolean =
    // Owners may still be completing (for example a def without result type that encloses the
    // macro call); reading their flags then raises a cyclic reference: such paths are not stable.
    try stablePath(t)
    catch case scala.util.control.NonFatal(_) => false

  private def stablePath(t: Term): Boolean = t match
    case i: Ident if i.symbol.flags.is(Flags.Param) => false
    case Inlined(_, Nil, e) => isStablePath(e)
    case Typed(e, _) => isStablePath(e)
    case i: Ident =>
      val s = i.symbol
      !localSymbols.contains(s) && s.isTerm && !s.flags.is(Flags.Mutable) && !s.isDefDef &&
      (s.flags.is(Flags.Module) || s.maybeOwner.flags.is(Flags.Module) || s.maybeOwner.isPackageDef)
    case sel @ Select(qual, _) =>
      val s = sel.symbol
      s.isTerm && !s.flags.is(Flags.Mutable) && !(s.isDefDef && s.paramSymss.exists(_.nonEmpty)) &&
      (qual match
        case _: This => s.maybeOwner.flags.is(Flags.Module)
        case other => isStablePath(other) || other.symbol.isPackageDef)
    case _ => false

  private def isUnitLike(t: Term): Boolean = normalize(t.tpe) =:= TypeRepr.of[Unit]

  def lift(t: Term): Shape =
    val root = liftedRoots.size
    liftedRoots += t
    def go(tpe: TypeRepr, path: List[String]): Shape = scalarInfo(tpe) match
      case Some(info) =>
        val i = params.size
        params += ((root, path, info))
        Scalar(P(i), info)
      case None =>
        val named = isNamedTupleType(tpe)
        Row(
          normalize(tpe),
          rowFields(tpe).zipWithIndex.map { case ((_, n, ft), i) => n -> go(ft, path :+ (if named then s"#$i" else n)) }
        )
    go(t.tpe, Nil)

  // ---------------------------------------------------------------------------------------------
  // Literals

  def literal(c: Constant, at: Tree): Shape = c match
    case IntConstant(v) => Scalar(intLit(v.toLong), intInfo)
    case LongConstant(v) => Scalar(intLit(v), longInfo)
    case ShortConstant(v) => Scalar(intLit(v.toLong), scalarInfo(TypeRepr.of[Short]).get)
    case ByteConstant(v) => Scalar(intLit(v.toLong), intInfo)
    case DoubleConstant(v) => Scalar(realLit(v), doubleInfo)
    case FloatConstant(v) => Scalar(realLit(v.toDouble), scalarInfo(TypeRepr.of[Float]).get)
    case BooleanConstant(v) => Scalar(if v then TrueE else FalseE, boolInfo)
    case StringConstant(v) => Scalar(Text(quoteString(v)), textInfo)
    case CharConstant(v) => Scalar(Text(quoteString(v.toString)), textInfo)
    case UnitConstant() => UnitValue
    case NullConstant() => NullValue
    case other => fail(s"Unsupported literal $other", at)

  def intLit(v: Long): SExpr = Text(if v < 0 then s"($v)" else v.toString)

  /** A REAL literal: SQLite has no NaN (it becomes NULL); infinities overflow. */
  def realLit(v: Double): SExpr =
    if v.isNaN then fail("SQLite has no NaN: a NaN value is stored as NULL", null)
    else if v.isPosInfinity then Text("9e999")
    else if v.isNegInfinity then Text("(-9e999)")
    else
      val s = v.toString
      Text(if v < 0 then s"($s)" else s)

  // ---------------------------------------------------------------------------------------------
  // Lambdas

  def lambda(t: Term, arity: Int): (List[Symbol], Term) = stripTyped(t) match
    case Lambda(params, body) if params.size == arity => (params.map(_.symbol), body)
    case Inlined(_, bindings, e) if bindings.isEmpty => lambda(e, arity)
    case Block(List(DefDef(_, List(TermParamClause(ps)), _, Some(body))), Closure(_, _)) if ps.size == arity =>
      (ps.map(_.symbol), body)
    case other =>
      fail(s"Expected a function literal here (like x => ...), found: ${show(other)}", t)

  def applyLambda(fn: Term, args: List[Shape], env: Env): Shape =
    val (syms, body) = lambda(fn, args.size)
    localSymbols ++= syms
    te(body, env ++ syms.zip(args.map(Binding.Value(_))))

  def applyLambdaQuery(fn: Term, args: List[Shape], env: Env): SelectQ =
    val (syms, body) = lambda(fn, args.size)
    localSymbols ++= syms
    tq(body, env ++ syms.zip(args.map(Binding.Value(_))))

  // ---------------------------------------------------------------------------------------------
  // Blocks and bindings

  def bindDefinitions(defs: List[Statement], env: Env): Env =
    defs.foldLeft(env) { (e, d) =>
      d match
        case v: ValDef =>
          localSymbols += v.symbol
          if v.symbol.flags.is(Flags.Mutable) then
            fail("var is not supported: use val", v)
          v.rhs match
            case Some(rhs) => e + (v.symbol -> Binding.Lazy(rhs, e))
            case None => fail("Uninitialized val", v)
        case d: DefDef =>
          localSymbols += d.symbol
          val ps = d.termParamss.flatMap(_.params).map(_.symbol)
          d.rhs match
            case Some(rhs) => e + (d.symbol -> Binding.Def(ps, rhs, e))
            case None => fail("Abstract local def", d)
        case _: Import => e
        case _: TypeDef => e
        case other: Term => fail(s"Statements are only supported in trigger bodies: ${show(other)}", other)
        case other => fail(s"Unsupported definition: ${show(other)}", other)
    }

  /** Expands a call to a user `inline def` (the macro sees it before the compiler inlines it). */
  def expandInline(t: Term, env: Env): Option[(Term, Env)] = stripTyped(t) match
    case CallOf(call)
        if call.sym.isDefDef && call.sym.flags.is(Flags.Inline) && !isDslSymbol(call.sym) &&
          !call.sym.fullName.startsWith("scala.") =>
      call.sym.tree match
        case DefDef(_, paramss, _, Some(rhs)) =>
          val params = paramss.collect { case TermParamClause(ps) => ps }.flatten
          val args = call.argss.flatten
          if params.size != args.size then None
          else
            localSymbols ++= params.map(_.symbol)
            Some((rhs, env ++ params.map(_.symbol).zip(args.map(a => Binding.Lazy(a, env)))))
        case _ => None
    case _ => None

  def withInline[A](t: Term, env: Env)(body: (Term, Env) => A): Option[A] =
    expandInline(t, env).map { (rhs, env2) =>
      inlineDepth += 1
      if inlineDepth > 64 then fail("Inlining too deep (recursive inline def?)", t)
      try body(rhs, env2)
      finally inlineDepth -= 1
    }

  /** Local vals whose value is computed in Scala: lifted once, whatever the number of uses. */
  private val liftedVals = collection.mutable.Map.empty[Symbol, Shape]

  def resolve(sym: Symbol, env: Env, at: Tree): Shape = env(sym) match
    case Binding.Value(s) => s
    case Binding.Lazy(rhs, e) =>
      if canLift(rhs) then liftedVals.getOrElseUpdate(sym, lift(rhs))
      else te(rhs, e)
    case Binding.Def(_, _, _) => fail("A local def must be applied", at)

  // ---------------------------------------------------------------------------------------------
  // Expressions

  def scalar(s: Shape, at: Tree): (SExpr, ScalarInfo) = s match
    case Scalar(e, info) => (e, info)
    case NullValue => (Text("NULL"), textInfo.asNullable)
    case other => fail(s"Expected a single value, found ${shapeDesc(other)}", at)

  def sexpr(t: Term, env: Env): SExpr = scalar(te(t, env), t)._1

  def bool(t: Term, env: Env): SExpr = sexpr(t, env)

  /** Translates a value. */
  def te(t: Term, env: Env): Shape =
    if canLift(t) then withNames(lift(t), stripTyped(t))
    else coerce(teRaw(t, env), t.tpe, t)

  /** The field names of a named tuple construction `(a = x, b = y)`. */
  private def namedTupleNames(t: Term): Option[List[String]] = t match
    case Inlined(Some(Apply(TypeApply(Apply(TypeApply(Select(q, "build"), List(namesTpt)), Nil), _), _)), _, _)
        if isNamedTupleModule(q) =>
      Some(tupleElems(namesTpt.tpe).map {
        case ConstantType(StringConstant(n)) => n
        case other => fail(s"Unexpected named tuple name ${other.show}", t)
      })
    case _ => None

  /** Gives the fields of `s` the names of the named tuple `t`, if it is one. */
  private def withNames(s: Shape, t: Term): Shape = (s, namedTupleNames(t)) match
    case (Row(_, fields), Some(names)) if names.size == fields.size =>
      Row(namedTupleType(names, fields.map(f => normalize(shapeType(f._2)))), names.zip(fields.map(_._2)))
    case _ => s

  private def teRaw(t: Term, env: Env): Shape = t match
    // Named tuple construction and field access are inline methods. Their expansion is translated, not the call:
    // when the code was copied by an enclosing inline method, the call still refers to the original symbols.
    case Inlined(Some(call: Term), bindings, expansion) if isNamedTupleCall(call) =>
      withNames(te(expansion, bindDefinitions(bindings, env)), t)
    case Inlined(_, bindings, expansion) =>
      inlineDepth += 1
      if inlineDepth > 64 then fail("Inlining too deep (recursive inline def?)", t)
      try te(expansion, bindDefinitions(bindings, env))
      finally inlineDepth -= 1
    case Typed(e, _) => te(e, env)
    case NamedArg(_, e) => te(e, env)
    case Block(Nil, e) => te(e, env)
    case Block(stats, e) => te(e, bindDefinitions(stats, env))
    case Literal(c) => literal(c, t)
    case _ if isConstant(t) && !env.contains(t.symbol) => literal(normalizeConst(t.tpe).get, t)
    case i: Ident if env.contains(i.symbol) => resolve(i.symbol, env, t)
    case If(c, a, b) => ifExpr(c, a, b, t, env)
    case Match(sel, cases) => matchExpr(sel, cases, t, env)
    case _ if expandInline(t, env).isDefined =>
      withInline(t, env)(te).get
    case _ if isQueryType(t.tpe) => Q(tq(t, env))
    case _ if isNoneRef(t) => NullValue
    case CallOf(call) => translateCall(call, t, env)
    case i: Ident => unsupported(Call(None, i.symbol, i.name, Nil, Nil), i)
    case other => fail(s"Can not translate to SQL: ${show(other)}", other)

  private def isNamedTupleModule(q: Term): Boolean = q.symbol.fullName == "scala.NamedTuple"

  /** The Scala type of a value shape. */
  def shapeType(s: Shape): TypeRepr = s match
    case Scalar(_, info) => info.scalaType
    case Row(t, _) => t
    case OptRow(_, _, t) => TypeRepr.of[Option].appliedTo(t)
    case _ => TypeRepr.of[Any]

  private def isNamedTupleCall(call: Term): Boolean = call match
    case Apply(Apply(TypeApply(Select(q, "apply"), _), List(_)), List(_)) => isNamedTupleModule(q)
    case Apply(TypeApply(Apply(TypeApply(Select(q, "build"), List(_)), Nil), _), List(_)) => isNamedTupleModule(q)
    case Apply(TypeApply(Select(q, "toTuple"), _), List(_)) => isNamedTupleModule(q)
    case _ => false

  /** Field access (`row.name` is `NamedTuple.apply(row)(i)`) and construction (`(a = x, b = y)` is
    * `NamedTuple.build[("a", "b")]()((x, y))`) of named tuples.
    */
  def namedTupleOp(call: Term, env: Env): Option[Shape] = call match
    case Apply(Apply(TypeApply(Select(q, "apply"), _), List(x)), List(idx)) if isNamedTupleModule(q) =>
      (te(x, env), stripTyped(idx)) match
        case (Row(_, fields), Literal(IntConstant(i))) => Some(fields(i)._2)
        case (other, _) => fail(s"Unsupported named tuple access on ${shapeDesc(other)}", call)
    case Apply(TypeApply(Apply(TypeApply(Select(q, "build"), List(namesTpt)), Nil), _), List(tuple))
        if isNamedTupleModule(q) =>
      val names = tupleElems(namesTpt.tpe).map {
        case ConstantType(StringConstant(n)) => n
        case other => fail(s"Unexpected named tuple name ${other.show}", call)
      }
      te(tuple, env) match
        case Row(_, fields) if fields.size == names.size =>
          val types = tupleElems(tuple.tpe).map(normalize)
          Some(Row(namedTupleType(names, types), names.zip(fields.map(_._2))))
        case other => fail(s"Unsupported named tuple value ${shapeDesc(other)}", call)
    case _ => None

  private def isNoneRef(t: Term): Boolean = t match
    case _: Ident | _: SelectQ => t.symbol.fullName == "scala.None" || t.symbol.fullName == "scala.None$"
    case _ => false

  def ifExpr(c: Term, a: Term, b: Term, t: Term, env: Env): Shape =
    val cond = bool(c, env)
    conditionalShape(List(cond -> te(a, env)), Some(te(b, env)), t)

  /** Combines conditional branches into CASE expressions, field by field for rows. */
  def conditionalShape(cases: List[(SExpr, Shape)], otherwise: Option[Shape], t: Term): Shape =
    val all = cases.map(_._2) ++ otherwise.toList
    val tpe = normalize(t.tpe)
    def caseExpr(exprs: List[SExpr], other: Option[SExpr]): SExpr =
      val whens = cases.map(_._1).zip(exprs).map((c, e) => sx(" WHEN ", c, " THEN ", e))
      Cat(Text("(CASE") :: whens ::: other.map(o => sx(" ELSE ", o)).toList ::: List(Text(" END)")))
    val nonNull = all.filterNot(_ == NullValue)
    nonNull.headOption match
      case None => NullValue
      case Some(_: Scalar) | Some(UnitValue) if scalarInfo(tpe).isDefined || nonNull.forall(_.isInstanceOf[Scalar]) =>
        val info = scalarInfo(tpe).getOrElse(nonNull.collectFirst { case Scalar(_, i) => i }.get)
        def ex(s: Shape): SExpr = s match
          case NullValue => Text("NULL")
          case other => scalar(other, t)._1
        Scalar(caseExpr(cases.map(c => ex(c._2)), otherwise.map(ex)), info)
      case Some(UnitValue) => UnitValue
      case Some(Row(rt, fields)) =>
        Row(
          rt,
          fields.map { (name, _) =>
            def field(s: Shape): Shape = s match
              case Row(_, fs) => fs.find(_._1 == name).get._2
              case other => fail(s"Branches have different shapes: ${shapeDesc(other)}", t)
            name -> conditionalShape(cases.map((c, s) => c -> field(s)), otherwise.map(field), t)
          }
        )
      case Some(OptRow(_, inner, rt)) =>
        def asOpt(s: Shape): Shape = s match
          case o: OptRow => o
          case NullValue => OptRow(FalseE, nullShape(rt, t), rt)
          case other => fail(s"Branches have different shapes: ${shapeDesc(other)}", t)
        val opts = cases.map((c, s) => c -> asOpt(s).asInstanceOf[OptRow])
        val other = otherwise.map(asOpt(_).asInstanceOf[OptRow])
        val present = caseExpr(opts.map(o => presentExpr(o._2.present)), other.map(o => presentExpr(o.present)))
        val innerT = Typed(Literal(NullConstant()), Inferred(rt))
        OptRow(present, conditionalShape(opts.map((c, o) => c -> o.inner), other.map(_.inner), innerT), rt)
      case Some(other) => fail(s"Conditional values of type ${shapeDesc(other)} are not supported", t)

  // ---------------------------------------------------------------------------------------------
  // Pattern matching

  def matchExpr(selector: Term, cases: List[CaseDef], t: Term, env: Env): Shape =
    val sel = te(selector, env)
    val translated = cases.map { cd =>
      val (cond, binds) = pattern(cd.pattern, sel, selector.tpe, env)
      val env2 = env ++ binds
      val guard = cd.guard.map(g => bool(g, env2))
      val fullCond = (cond.toList ++ guard.toList) match
        case Nil => TrueE
        case cs => and(cs)
      fullCond -> te(cd.rhs, env2)
    }
    // A last case that always matches becomes the ELSE branch.
    translated.lastOption match
      case Some((TrueE, last)) if translated.size == 1 => last
      case Some((TrueE, last)) => conditionalShape(translated.init, Some(last), t)
      case _ => conditionalShape(translated, None, t)

  /** Returns the condition (None when always true) and the bound variables. */
  def pattern(p: Tree, s: Shape, tpe: TypeRepr, env: Env): (Option[SExpr], List[(Symbol, Binding)]) = p match
    case Wildcard() => (None, Nil)
    case Bind(_, inner) =>
      localSymbols += p.symbol
      val (c, b) = pattern(inner, s, tpe, env)
      (c, (p.symbol -> Binding.Value(s)) :: b)
    case Literal(c) => (Some(equality(s, literal(c, p), negate = false, p)), Nil)
    case Alternatives(ps) =>
      val conds = ps.map(pattern(_, s, tpe, env))
      if conds.exists(_._2.nonEmpty) then fail("Alternatives can not bind variables", p)
      if conds.exists(_._1.isEmpty) then (None, Nil)
      else
        (
          Some(Cat(Text("(") ::
            conds.flatMap(_._1).zipWithIndex.flatMap((c, i) => if i == 0 then List(c) else List(Text(" OR "), c)) :::
            List(Text(")")))),
          Nil
        )
    case TypedOrTest(inner, tpt) =>
      inner match
        case Unapply(_, _, _) => pattern(inner, s, tpe, env)
        case _ if normalize(tpe) <:< normalize(tpt.tpe) => pattern(inner, s, tpe, env)
        case _ => fail(s"Type tests are not supported in SQL patterns: ${show(p)}", p)
    case Unapply(fun, _, subs) =>
      val owner = fun.symbol.maybeOwner
      if owner.fullName == "scala.Some$" || owner.fullName == "scala.Some" then
        val sub = subs.head
        s match
          case Scalar(e, info) =>
            val (c, b) = pattern(sub, Scalar(e, info.nonNull), info.valueType, env)
            (Some(and(sx("(", e, " IS NOT NULL)") :: c.toList)), b)
          case OptRow(present, inner, rt) =>
            val (c, b) = pattern(sub, inner, rt, env)
            (Some(and(presentExpr(present) :: c.toList)), b)
          case NullValue => (Some(FalseE), Nil)
          case other => fail(s"Can not match Some(...) on ${shapeDesc(other)}", p)
      else
        s match
          case Row(rt, fields) if fields.size == subs.size =>
            val results = subs.zip(fields).zip(rowFields(rt)).map { case ((sp, (_, fs)), (_, _, ft)) =>
              pattern(sp, fs, ft, env)
            }
            val conds = results.flatMap(_._1)
            (if conds.isEmpty then None else Some(and(conds)), results.flatMap(_._2))
          case other => fail(s"Unsupported pattern ${show(p)} for ${shapeDesc(other)}", p)
    case i: Ident if i.symbol.fullName == "scala.None" || i.symbol.fullName == "scala.None$" =>
      (Some(isNone(s, p)), Nil)
    case term: Term =>
      (Some(equality(s, te(term, env), negate = false, p)), Nil)
    case other => fail(s"Unsupported pattern: ${show(other)}", other)

  def isNone(s: Shape, at: Tree): SExpr = s match
    case Scalar(e, _) => sx("(", e, " IS NULL)")
    case OptRow(present, _, _) => sx("(NOT ", presentExpr(present), ")")
    case NullValue => TrueE
    case other => fail(s"Can not compare ${shapeDesc(other)} with None", at)

  // ---------------------------------------------------------------------------------------------
  // Equality

  def equality(a: Shape, b: Shape, negate: Boolean, at: Tree): SExpr =
    (a, b) match
      case (Scalar(x, xi), Scalar(y, yi)) if negate =>
        return if xi.nullable || yi.nullable then sx("(", x, " IS NOT ", y, ")")
        else sx("(", x, " <> ", y, ")")
      case _ => ()
    val e = (a, b) match
      case (NullValue, NullValue) => TrueE
      case (NullValue, other) => isNone(other, at)
      case (other, NullValue) => isNone(other, at)
      case (Scalar(x, xi), Scalar(y, yi)) =>
        if xi.nullable || yi.nullable then sx("(", x, " IS ", y, ")")
        else sx("(", x, " = ", y, ")")
      case (Row(_, xs), Row(_, ys)) if xs.size == ys.size =>
        and(xs.zip(ys).map((x, y) => equality(x._2, y._2, negate = false, at)))
      case (OptRow(px, x, _), OptRow(py, y, _)) =>
        sx(
          "((NOT ",
          presentExpr(px),
          " AND NOT ",
          presentExpr(py),
          ") OR (",
          presentExpr(px),
          " AND ",
          presentExpr(py),
          " AND ",
          equality(x, y, false, at),
          "))"
        )
      case (x, y) => fail(s"Can not compare ${shapeDesc(x)} with ${shapeDesc(y)}", at)
    if negate then sx("(NOT ", e, ")") else e

  // ---------------------------------------------------------------------------------------------
  // Calls

  private def ownerName(sym: Symbol): String = sym.maybeOwner.fullName

  /** Standard library extension methods (`x.max(y)` is `Int.max(x)(y)` in recent versions) are translated like the
    * equivalent member call.
    */
  def normalizeExtension(call: Call): Call =
    if call.sym.flags.is(Flags.ExtensionMethod) && call.sym.fullName.startsWith("scala.") &&
      call.argss.headOption.exists(_.size == 1)
    then
      Call(Some(call.argss.head.head), call.sym, call.name, call.targs, call.argss.tail)
    else call

  def translateCall(call0: Call, t: Term, env: Env): Shape =
    namedTupleOp(t, env) match
      case Some(shape) => shape
      case None => translateCall1(call0, t, env)

  private def translateCall1(call0: Call, t: Term, env: Env): Shape =
    val call = normalizeExtension(call0)
    val args = call.argss.flatten
    call.recv match
      // Local def application
      case None if env.get(call.sym).exists(_.isInstanceOf[Binding.Def]) =>
        val Binding.Def(ps, body, defEnv) = env(call.sym): @unchecked
        if ps.size != args.size then fail("Local def called with a different number of arguments", t)
        inlineDepth += 1
        if inlineDepth > 64 then fail("Recursive local defs are not supported", t)
        try te(
            body,
            defEnv ++ env.filter((k, _) => !defEnv.contains(k)) ++ ps.zip(args.map(a => Binding.Value(te(a, env))))
          )
        finally inlineDepth -= 1
      case _ =>
        constructorCall(call, t, env)
          .orElse(dslCall(call, t, env))
          .orElse(staticCall(call, t, env))
          .orElse(call.recv.flatMap(r => memberCall(r, call, t, env)))
          .getOrElse(unsupported(call, t))

  /** `Account(...)`, `new Account(...)`, `(a, b)`: a row built field by field. */
  private def constructorCall(call: Call, t: Term, env: Env): Option[Shape] =
    val isCtor = call.name == "<init>" ||
      (call.name == "apply" && call.recv.exists(r => r.symbol.flags.is(Flags.Module)))
    if !isCtor || optionArg(t.tpe).isDefined || !isRowType(t.tpe) then None
    else
      val args = call.argss.headOption.getOrElse(Nil)
      val fields = rowFields(t.tpe)
      if fields.size != args.size then None
      else Some(Row(normalize(t.tpe), fields.zip(args).map { case ((_, n, ft), a) => n -> coerce(te(a, env), ft, a) }))

  private def unsupported(call: Call, t: Term): Nothing =
    call.recv match
      case None if call.argss.isEmpty && !(call.sym.isDefDef && call.sym.paramSymss.exists(_.nonEmpty)) =>
        if mode == Mode.Server then
          fail(
            s"`${call.name}` is defined outside the trigger. A trigger runs in SQLite and can only use the rows of " +
              "its event, literal constants (inline val / final val) and values computed in its body.",
            t
          )
        else fail(s"`${call.name}` can not be sent to the database (type ${t.tpe.widen.show})", t)
      case _ =>
        val where = if call.sym.isNoSymbol then call.name else s"${call.sym.owner.name}.${call.name}"
        fail(
          s"`$where` can not be translated to SQL. Supported operations are listed in the sqlitescala documentation; " +
            "for your own helpers use `inline def`; for any other Scala code write a sqlFunction and call it with " +
            ".call(...); for other SQL functions use call[T](\"name\")(args).",
          t
        )

  /** sqlitescala DSL calls that produce values. */
  private def dslCall(call: Call, t: Term, env: Env): Option[Shape] =
    if !isDslSymbol(call.sym) then None
    else
      val args = call.argss.flatten
      (call.recv, call.name) match
        case (Some(r), "call") if normalize(r.tpe) <:< TypeRepr.of[UserAggregate[?, ?]] =>
          Some(aggregateCall(r, args.head, t, env))
        case (Some(r), "call") if normalize(r.tpe) <:< TypeRepr.of[ScalarFunction] =>
          val name = SqlIdent.quote(sqlFunctionName(r))
          Some(Scalar(sx(name, "(", commaSep(args.map(a => scalar(te(a, env), a)._1)), ")"), infoOf(t)))
        case (_, "call") =>
          val fnName = args.headOption.map(stripTyped) match
            case Some(Literal(StringConstant(n))) => n
            case _ => fail("call needs a literal function name", t)
          val callArgs = args.drop(1).flatMap(varargs).map(a => sexpr(a, env))
          Some(Scalar(sx(functionName(fnName), "(", commaSep(callArgs), ")"), infoOf(t)))
        case (_, "like") | (_, "glob") =>
          val (s, p) = call.recv match
            case Some(r) if args.size == 1 => (stripConversion(r), args.head)
            case _ => (args.head, args(1))
          val op = if call.name == "like" then " LIKE " else " GLOB "
          Some(Scalar(sx("(", sexpr(s, env), op, sexpr(p, env), ")"), boolInfo))
        case (Some(r), _) if isQueryType(r.tpe) => Some(queryValue(r, call, t, env))
        case (_, "abort") => fail("abort can only be used as a statement in a trigger body", t)
        case _ => None

  /** Quotes a function name unless it is a plain identifier. */
  def functionName(n: String): String =
    if n.matches("[A-Za-z_][A-Za-z0-9_]*") then n else SqlIdent.quote(n)

  /** The SQL name of a [[UserFunction]] value, read from its `Name` type member. */
  def sqlFunctionName(recv: Term): String =
    val tpe = recv.tpe.widenTermRefByName
    def fromRefinement(t: TypeRepr): Option[String] = t match
      case Refinement(parent, "Name", TypeBounds(_, hi)) =>
        hi.dealias match
          case ConstantType(StringConstant(n)) => Some(n)
          case _ => fromRefinement(parent)
      case Refinement(parent, _, _) => fromRefinement(parent)
      case AndType(a, b) => fromRefinement(a).orElse(fromRefinement(b))
      case _ => None
    def viaSelect(t: TypeRepr): Option[String] =
      val sym = TypeRepr.of[UserFunction].typeSymbol.typeMember("Name")
      t.select(sym).dealias.simplified match
        case ConstantType(StringConstant(n)) => Some(n)
        case _ => None
    fromRefinement(tpe.widen)
      .orElse(fromRefinement(tpe))
      .orElse(viaSelect(tpe.widen))
      .getOrElse(
        fail(
          "Can not find the SQL name of this function. Define it as `val f = sqlFunction { ... }` without a type " +
            "ascription, so that its type keeps the name.",
          recv
        )
      )

  /** `f.call(query)` of an aggregate function: over the rows of a group, or as a subquery. */
  private def aggregateCall(recv: Term, arg: Term, t: Term, env: Env): Shape =
    val name = SqlIdent.quote(sqlFunctionName(recv))
    val info = infoOf(t)
    groupOf(arg, env) match
      case Some((_, elem, filters, mapped, distinct)) =>
        val cols = flatten(mapped.getOrElse(elem), t).map(_._1)
        if distinct && cols.size != 1 then fail("distinct aggregates take a single argument", t)
        val filterClause = if filters.isEmpty then Text("") else sx(" FILTER (WHERE ", and(filters), ")")
        Scalar(sx(name, "(", if distinct then "DISTINCT " else "", commaSep(cols), ")", filterClause), info)
      case None =>
        val b = aggregateBase(tq(arg, env), t)
        val cols = flatten(b.shape, t).map(_._1)
        Scalar(subquery(b.copy(shape = Scalar(sx(name, "(", commaSep(cols), ")"), info))), info)

  /** Removes implicit conversions such as `intWrapper`, `augmentString`. */
  def stripConversion(t: Term): Term = stripTyped(t) match
    case Apply(fn, List(arg)) if isWrapper(fn.symbol) => stripConversion(arg)
    case Apply(Apply(fn, List(arg)), _) if isWrapper(fn.symbol) => stripConversion(arg)
    case Apply(TypeApply(fn, _), List(arg)) if isWrapper(fn.symbol) => stripConversion(arg)
    case Apply(Apply(TypeApply(fn, _), List(arg)), _) if isWrapper(fn.symbol) => stripConversion(arg)
    case other => other

  private def isWrapper(sym: Symbol): Boolean =
    val n = sym.fullName
    n.endsWith("Wrapper") && n.startsWith("scala.") ||
    n.endsWith(".augmentString") || n.endsWith(".orderingToOrdered") || n.endsWith(".infixOrderingOps") ||
    n.endsWith(".infixNumericOps") || n.endsWith(".mkOrderingOps") || n.endsWith(".mkNumericOps") ||
    n.endsWith(".infixIntegralOps") || n.endsWith(".infixFractionalOps")

  private val integralKinds = Set(ScalarKind.I16, ScalarKind.I32, ScalarKind.I64)
  private val floatKinds = Set(ScalarKind.F32, ScalarKind.F64)
  private val numericKinds = integralKinds ++ floatKinds + ScalarKind.Decimal

  private def bin(op: String, a: SExpr, b: SExpr): SExpr = sx("(", a, s" $op ", b, ")")
  private def fnCall(name: String, args: SExpr*): SExpr = sx(name, "(", commaSep(args.toList), ")")
  def castReal(e: SExpr): SExpr = sx("CAST(", e, " AS REAL)")
  def castInteger(e: SExpr): SExpr = sx("CAST(", e, " AS INTEGER)")
  private def castText(e: SExpr): SExpr = sx("CAST(", e, " AS TEXT)")

  /** The `strftime` field `fmt` of a date or time text, as an integer. */
  private def field(fmt: String, e: SExpr): SExpr = castInteger(sx(s"strftime('$fmt', ", e, ")"))

  def decimalError(at: Tree): Nothing =
    fail(
      "BigDecimal is stored as TEXT in SQLite, which can compare it for equality but can not compute with it or " +
        "order it exactly. Store amounts as Long in the smallest unit (for example cents), or compute in Scala.",
      at
    )

  /** Characters removed by `String.trim`: every code point up to U+0020 (except NUL). */
  private val trimChars: String = (1 to 32).mkString("char(", ", ", ")")

  /** Characters removed by `String.strip` (`Character.isWhitespace`). */
  private val whitespaceChars: String =
    (List(9, 10, 11, 12, 13, 28, 29, 30, 31, 32, 5760) ++ (8192 to 8198) ++ (8200 to 8202) ++
      List(8232, 8233, 8287, 12288)).mkString("char(", ", ", ")")

  private def floorDiv(a: SExpr, b: SExpr): SExpr =
    sx("((", a, " - ", floorMod(a, b), ") / ", b, ")")

  private def floorMod(a: SExpr, b: SExpr): SExpr = sx("(((", a, " % ", b, ") + ", b, ") % ", b, ")")

  /** Calls on objects: math, Option, java.time factories, StringContext, ... */
  private def staticCall(call: Call, t: Term, env: Env): Option[Shape] =
    val owner = ownerName(call.sym)
    val args = call.argss.flatten
    def a(i: Int): SExpr = sexpr(args(i), env)
    def result(e: SExpr): Shape = Scalar(e, infoOf(t))
    def fn(name: String): Shape = result(fnCall(name, args.map(x => sexpr(x, env))*))
    (owner, call.name) match
      case ("scala.Some$" | "scala.Option$", "apply") =>
        Some(te(args.head, env) match
          case Scalar(e, info) => Scalar(e, info.asNullable)
          case Row(rt, fs) => OptRow(TrueE, Row(rt, fs), rt)
          case NullValue => NullValue
          case other => fail(s"Can not wrap ${shapeDesc(other)} in Some", t))
      case ("scala.Option$", "empty") => Some(NullValue)
      case ("scala.Predef$", "identity") => Some(te(args.head, env))
      // Implicit numeric widening: Int.int2long, Int.int2double, Long.long2double, ...
      case ("scala.Short$" | "scala.Int$" | "scala.Long$" | "scala.Float$" | "scala.Char$" | "scala.Byte$", n)
          if n.matches("[a-z]+2(short|int|long|float|double)") && args.size == 1 =>
        val (e, info) = scalar(te(args.head, env), args.head)
        val toReal = n.endsWith("2float") || n.endsWith("2double")
        Some(Scalar(if toReal && integralKinds(info.kind) then castReal(e) else e, infoOf(t)))
      case ("scala.math.BigDecimal$", n) if n == "apply" || n.endsWith("2bigDecimal") =>
        Some(decimalOf(args.head, t, env))
      case ("scala.math.package$" | "java.lang.Math", n) =>
        val info = infoOf(t)
        def integral = integralKinds(info.kind)
        n match
          case "abs" => Some(fn("abs"))
          case "max" => Some(fn("max"))
          case "min" => Some(fn("min"))
          case "pow" => Some(fn("pow"))
          case "sqrt" | "exp" | "floor" | "ceil" | "sin" | "cos" | "tan" | "asin" | "acos" | "atan" | "atan2" |
              "sinh" | "cosh" | "tanh" | "log10" =>
            Some(fn(n))
          case "cbrt" => Some(result(sx(
              "(CASE WHEN ",
              a(0),
              " < 0 THEN -pow(-",
              a(0),
              ", 1.0 / 3) ELSE pow(",
              a(0),
              ", 1.0 / 3) END)"
            )))
          case "signum" => Some(result(castReal(fnCall("sign", a(0)))))
          case "log" => Some(fn("ln"))
          case "toRadians" => Some(fn("radians"))
          case "toDegrees" => Some(fn("degrees"))
          case "round" => Some(result(castInteger(fnCall("floor", sx(a(0), " + 0.5")))))
          case "floorDiv" if integral => Some(result(floorDiv(a(0), a(1))))
          case "floorMod" if integral => Some(result(floorMod(a(0), a(1))))
          case _ => None
      case ("scala.StringContext", "s" | "raw") =>
        call.recv.map(stripTyped) match
          case Some(Apply(_, List(partsArg))) =>
            val parts = varargs(partsArg).map {
              case Literal(StringConstant(s)) => s
              case other => fail("Unsupported string interpolation", other)
            }
            val values = args.flatMap(varargs).map(v => toText(te(v, env), v))
            val pieces = parts.zipAll(values, "", Text("''")).flatMap { (p, v) =>
              val processed = if call.name == "s" then StringContext.processEscapes(p) else p
              List(Text(quoteString(processed)), v)
            }
            val nonEmpty = pieces.dropRight(1).filterNot(_ == Text("''"))
            Some(Scalar(
              if nonEmpty.isEmpty then Text("''")
              else
                sx(
                  "(",
                  Cat(nonEmpty.zipWithIndex.flatMap((e, i) => if i == 0 then List(e) else List(Text(" || "), e))),
                  ")"
                )
              ,
              textInfo
            ))
          case _ => None
      case ("java.time.LocalDate$", "now") => Some(result(Text("date('now', 'localtime')")))
      case ("java.time.LocalDateTime$", "now") =>
        Some(result(canonicalFraction(Text("strftime('%Y-%m-%dT%H:%M:%f', 'now', 'localtime')"))))
      case ("java.time.LocalTime$", "now") =>
        Some(result(canonicalFraction(Text("strftime('%H:%M:%f', 'now', 'localtime')"))))
      case ("java.time.Instant$", "now") =>
        Some(result(Text("(CAST(round((julianday('now') - 2440587.5) * 86400000.0) AS INTEGER) * 1000)")))
      case ("java.time.LocalDate$", "of") if args.size == 3 =>
        Some(result(fnCall("printf", Text("'%04d-%02d-%02d'"), a(0), a(1), a(2))))
      case ("java.time.LocalDate$", "ofEpochDay") => Some(result(fnCall("date", sx("(", a(0), " + 2440587.5)"))))
      case ("java.time.LocalTime$", "of") if args.size >= 2 && args.size <= 3 =>
        val secs = if args.size == 3 then a(2) else Text("0")
        Some(result(fnCall("printf", Text("'%02d:%02d:%02d'"), a(0), a(1), secs)))
      case ("java.time.LocalDateTime$", "of")
          if args.size >= 5 && args.size <= 6 && normalize(args.head.tpe) =:= TypeRepr.of[Int] &&
            normalize(args(1).tpe) =:= TypeRepr.of[Int] =>
        val secs = if args.size == 6 then a(5) else Text("0")
        Some(result(fnCall("printf", Text("'%04d-%02d-%02dT%02d:%02d:%02d'"), a(0), a(1), a(2), a(3), a(4), secs)))
      case ("java.time.Instant$", "ofEpochSecond") if args.size == 1 => Some(result(sx("(", a(0), " * 1000000)")))
      case ("java.time.Instant$", "ofEpochMilli") => Some(result(sx("(", a(0), " * 1000)")))
      case ("java.lang.String", "valueOf") if args.size == 1 =>
        Some(Scalar(toText(te(args.head, env), args.head), textInfo))
      case _ => None

  /** `BigDecimal(x)` inside SQL: literals and integers have an exact text form. */
  private def decimalOf(arg: Term, t: Term, env: Env): Shape =
    val info = infoOf(t)
    stripTyped(arg) match
      case Literal(c) =>
        val text = c match
          case StringConstant(s) => ScalarKind.decimalText(BigDecimal(s))
          case IntConstant(v) => ScalarKind.decimalText(BigDecimal(v))
          case LongConstant(v) => ScalarKind.decimalText(BigDecimal(v))
          case DoubleConstant(v) => ScalarKind.decimalText(BigDecimal(v))
          case other => fail(s"Unsupported BigDecimal literal $other", arg)
        Scalar(Text(quoteString(text)), info)
      case _ =>
        te(arg, env) match
          case Scalar(e, i) if integralKinds(i.kind) && !i.nullable => Scalar(castText(e), info)
          case _ => fail("Inside SQL, BigDecimal(...) needs a literal or an integer value", arg)

  /** `rtrim` of the zeros of a fixed three-digit fraction, and of the dot when nothing is left. */
  private def canonicalFraction(e: SExpr): SExpr = sx("rtrim(rtrim(", e, ", '0'), '.')")

  /** `HH:MM:SS[.fraction]` as `LocalTime.toString` writes it. */
  private def javaTimeText(tp: SExpr): SExpr =
    sx(
      "(CASE WHEN length(",
      tp,
      ") = 8 THEN (CASE WHEN substr(",
      tp,
      ", 7, 2) = '00' THEN substr(",
      tp,
      ", 1, 5) ELSE ",
      tp,
      " END) ELSE substr(",
      tp,
      ", 1, 9) || substr(substr(",
      tp,
      ", 10) || '00000000', 1, ((length(",
      tp,
      ") - 7) / 3) * 3) END)"
    )

  /** Converts a value to text like Scala's `toString`. */
  def toText(s: Shape, at: Tree): SExpr = s match
    case Scalar(e, info) if info.nullable =>
      sx("(CASE WHEN ", e, " IS NULL THEN 'None' ELSE 'Some(' || ", toText(Scalar(e, info.nonNull), at), " || ')' END)")
    case Scalar(e, info) =>
      info.kind match
        case ScalarKind.Text | ScalarKind.Date | ScalarKind.Decimal => e
        case ScalarKind.I16 | ScalarKind.I32 | ScalarKind.I64 | ScalarKind.F32 | ScalarKind.F64 => castText(e)
        case ScalarKind.Bool => sx("(CASE WHEN ", e, " THEN 'true' ELSE 'false' END)")
        case ScalarKind.Time => javaTimeText(e)
        case ScalarKind.DateTime => sx("(substr(", e, ", 1, 11) || ", javaTimeText(sx("substr(", e, ", 12)")), ")")
        case ScalarKind.Uuid =>
          val h = sx("hex(", e, ")")
          sx(
            "lower(substr(",
            h,
            ", 1, 8) || '-' || substr(",
            h,
            ", 9, 4) || '-' || substr(",
            h,
            ", 13, 4) || '-' || substr(",
            h,
            ", 17, 4) || '-' || substr(",
            h,
            ", 21))"
          )
        case ScalarKind.Timestamp =>
          val secs = floorDiv(e, Text("1000000"))
          val micros = floorMod(e, Text("1000000"))
          sx(
            "(strftime('%Y-%m-%dT%H:%M:%S', ",
            secs,
            ", 'unixepoch') || (CASE WHEN ",
            micros,
            " = 0 THEN '' WHEN ",
            micros,
            " % 1000 = 0 THEN printf('.%03d', ",
            micros,
            " / 1000) ELSE printf('.%06d', ",
            micros,
            ") END) || 'Z')"
          )
        case ScalarKind.Blob => fail("Can not convert Array[Byte] to a string in SQL", at)
    case other => fail(s"Can not convert ${shapeDesc(other)} to a string in SQL", at)

  /** Calls on a value: operators, methods of String, Option, java.time, rows, ... */
  private def memberCall(recv0: Term, call: Call, t: Term, env: Env): Option[Shape] =
    val recv = stripConversion(recv0)
    val name = call.name
    val args = call.argss.flatten
    if isQueryType(recv.tpe) then Some(queryValue(recv, call, t, env))
    else if name == "flatten" then
      stripTyped(recv) match
        case CallOf(c) if c.name == "headOption" && isDslSymbol(c.sym) && c.recv.exists(r => isQueryType(r.tpe)) =>
          Some(queryValue(c.recv.get, c.copy(name = "headOption.flatten"), t, env))
        case _ => None
    else
      val rs = te(recv, env)
      rs match
        case Row(rt, fields) => rowMember(rt, fields, call, t, env)
        case o: OptRow => optRowMember(o, call, t, env)
        case Group(_, elem) => Some(groupValue(elem, Nil, None, distinct = false, call, t, env))
        case NullValue =>
          name match
            case "isEmpty" => Some(Scalar(TrueE, boolInfo))
            case "isDefined" | "nonEmpty" => Some(Scalar(FalseE, boolInfo))
            case "getOrElse" | "orElse" => Some(te(args.head, env))
            case "==" | "equals" => Some(Scalar(equality(NullValue, te(args.head, env), false, t), boolInfo))
            case "!=" => Some(Scalar(equality(NullValue, te(args.head, env), true, t), boolInfo))
            case _ => None
        case Scalar(e, info) => scalarMember(e, info, call, t, env)
        case UnitValue => None
        case other => fail(s"Unsupported call ${name} on ${shapeDesc(other)}", t)

  private def rowMember(
      rt: TypeRepr,
      fields: List[(String, Shape)],
      call: Call,
      t: Term,
      env: Env
  ): Option[Shape] =
    val args = call.argss.flatten
    fields.find(_._1 == call.name) match
      case Some((_, s)) if args.isEmpty => Some(s)
      case _ =>
        call.name match
          case "copy" if args.size == fields.size =>
            // The typer passes every field in order, keeping the names of the given ones.
            val values = args.map {
              case NamedArg(_, v) => v
              case v => v
            }
            Some(Row(
              rt,
              fields.zip(values).zipWithIndex.map { case (((n, _), v), i) =>
                n -> coerce(te(v, env), rowFields(rt)(i)._3, v)
              }
            ))
          case "copy" =>
            val named = args.collect { case NamedArg(n, v) => n -> v }.toMap
            val positional = args.filter {
              case NamedArg(_, _) => false
              case _ => true
            }
            Some(Row(
              rt,
              fields.zipWithIndex.map { case ((n, orig), i) =>
                named.get(n) match
                  case Some(v) => n -> coerce(te(v, env), rowFields(rt)(i)._3, v)
                  case None if i < positional.size =>
                    n -> coerce(te(positional(i), env), rowFields(rt)(i)._3, positional(i))
                  case None => n -> orig
              }
            ))
          case n if n.startsWith("copy$default$") =>
            val i = n.stripPrefix("copy$default$").toInt - 1
            Some(fields(i)._2)
          case "==" | "equals" => Some(Scalar(equality(Row(rt, fields), te(args.head, env), false, t), boolInfo))
          case "!=" => Some(Scalar(equality(Row(rt, fields), te(args.head, env), true, t), boolInfo))
          // Element `i` of a tuple, as in the expansion of a named tuple field access.
          case "apply" | "productElement" if args.size == 1 =>
            stripTyped(args.head) match
              case Literal(IntConstant(i)) if i >= 0 && i < fields.size => Some(fields(i)._2)
              case _ => None
          case _ => None

  private def optRowMember(o: OptRow, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    val present = presentExpr(o.present)
    call.name match
      case "isDefined" | "nonEmpty" => Some(Scalar(present, boolInfo))
      case "isEmpty" => Some(Scalar(sx("(NOT ", present, ")"), boolInfo))
      case "get" => Some(o.inner)
      case "map" =>
        applyLambda(args.head, List(o.inner), env) match
          case Scalar(e, info) => Some(Scalar(sx("(CASE WHEN ", present, " THEN ", e, " END)"), info.asNullable))
          case r: Row => Some(OptRow(o.present, r, r.tpe))
          case OptRow(p2, inner, rt) => Some(OptRow(sx("(", present, " AND ", presentExpr(p2), ")"), inner, rt))
          case NullValue => Some(NullValue)
          case other => fail(s"Unsupported result ${shapeDesc(other)}", t)
      case "flatMap" =>
        applyLambda(args.head, List(o.inner), env) match
          case Scalar(e, info) => Some(Scalar(sx("(CASE WHEN ", present, " THEN ", e, " END)"), info.asNullable))
          case OptRow(p2, inner, rt) => Some(OptRow(sx("(", present, " AND ", presentExpr(p2), ")"), inner, rt))
          case NullValue => Some(NullValue)
          case other => fail(s"Unsupported result ${shapeDesc(other)}", t)
      case "exists" =>
        val c = scalar(applyLambda(args.head, List(o.inner), env), t)._1
        Some(Scalar(sx("(CASE WHEN ", present, " THEN ", c, " ELSE FALSE END)"), boolInfo))
      case "forall" =>
        val c = scalar(applyLambda(args.head, List(o.inner), env), t)._1
        Some(Scalar(sx("(CASE WHEN ", present, " THEN ", c, " ELSE TRUE END)"), boolInfo))
      case "fold" =>
        val ifEmpty = te(call.argss.head.head, env)
        val f = applyLambda(call.argss(1).head, List(o.inner), env)
        Some(conditionalShape(List(present -> f), Some(ifEmpty), t))
      case "getOrElse" =>
        Some(conditionalShape(List(present -> o.inner), Some(te(args.head, env)), t))
      case "==" | "equals" => Some(Scalar(equality(o, te(args.head, env), false, t), boolInfo))
      case "!=" => Some(Scalar(equality(o, te(args.head, env), true, t), boolInfo))
      case _ => None

  private def scalarMember(e: SExpr, info: ScalarInfo, call: Call, t: Term, env: Env): Option[Shape] =
    val name = call.name
    val args = call.argss.flatten
    def arg(i: Int): SExpr = sexpr(args(i), env)
    val kind = info.kind
    if info.nullable then optionMember(e, info, call, t, env)
    else
      name match
        // Equality and ordering on any scalar type
        case "==" | "equals" | "eq" if args.size == 1 =>
          Some(Scalar(equality(Scalar(e, info), te(args.head, env), negate = false, t), boolInfo))
        case "!=" | "ne" if args.size == 1 =>
          Some(Scalar(equality(Scalar(e, info), te(args.head, env), negate = true, t), boolInfo))
        case "<" | "<=" | ">" | ">=" | "isBefore" | "isAfter" | "compare" | "compareTo" if kind == ScalarKind.Decimal =>
          decimalError(t)
        case "<" | "<=" | ">" | ">=" if args.size == 1 => Some(Scalar(bin(name, e, arg(0)), boolInfo))
        case "isBefore" => Some(Scalar(bin("<", e, arg(0)), boolInfo))
        case "isAfter" => Some(Scalar(bin(">", e, arg(0)), boolInfo))
        case "isEqual" => Some(Scalar(bin("=", e, arg(0)), boolInfo))
        case "compare" | "compareTo" if args.size == 1 && numericKinds(kind) =>
          Some(Scalar(
            sx("(CASE WHEN ", e, " < ", arg(0), " THEN -1 WHEN ", e, " > ", arg(0), " THEN 1 ELSE 0 END)"),
            intInfo
          ))
        case "toString" if args.isEmpty => Some(Scalar(toText(Scalar(e, info), t), textInfo))
        case _ if kind == ScalarKind.Bool => boolMember(e, call, env)
        case _ if kind == ScalarKind.Decimal =>
          if Set(
              "+",
              "-",
              "*",
              "/",
              "%",
              "unary_-",
              "abs",
              "max",
              "min",
              "setScale",
              "toDouble",
              "toLong",
              "toInt",
              "pow",
              "signum",
              "sign"
            )(name)
          then decimalError(t)
          else None
        case _ if numericKinds(kind) => numericMember(e, info, call, t, env)
        case _ if kind == ScalarKind.Text => stringMember(e, call, t, env)
        case _ if Set(ScalarKind.Date, ScalarKind.DateTime, ScalarKind.Time)(kind) =>
          temporalMember(e, info, call, t, env)
        case _ if kind == ScalarKind.Timestamp => instantMember(e, call, t, env)
        case _ => None

  private def boolMember(e: SExpr, call: Call, env: Env): Option[Shape] =
    val args = call.argss.flatten
    def arg(i: Int) = sexpr(args(i), env)
    call.name match
      case "&&" | "&" => Some(Scalar(bin("AND", e, arg(0)), boolInfo))
      case "||" | "|" => Some(Scalar(bin("OR", e, arg(0)), boolInfo))
      case "^" => Some(Scalar(bin("<>", e, arg(0)), boolInfo))
      case "unary_!" => Some(Scalar(sx("(NOT ", e, ")"), boolInfo))
      case _ => None

  private def numericMember(e: SExpr, info: ScalarInfo, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    def arg(i: Int) = sexpr(args(i), env)
    lazy val ri = infoOf(t)
    def res(x: SExpr) = Scalar(x, ri)
    val integral = integralKinds(info.kind)
    call.name match
      case "+" | "-" | "*" if args.size == 1 =>
        if normalize(args.head.tpe) =:= TypeRepr.of[String] then
          Some(Scalar(sx("(", toText(Scalar(e, info), t), " || ", arg(0), ")"), textInfo))
        else Some(res(bin(call.name, e, arg(0))))
      case "/" if args.size == 1 => Some(res(bin("/", e, arg(0))))
      case "%" if args.size == 1 =>
        if integral && integralKinds(ri.kind) then Some(res(bin("%", e, arg(0))))
        else Some(res(fnCall("mod", e, arg(0))))
      case "unary_-" => Some(res(sx("(-", e, ")")))
      case "unary_+" => Some(res(e))
      case "unary_~" if integral => Some(res(sx("(~", e, ")")))
      case "&" if integral => Some(res(bin("&", e, arg(0))))
      case "|" if integral => Some(res(bin("|", e, arg(0))))
      case "^" if integral => Some(res(sx("((", e, " | ", arg(0), ") - (", e, " & ", arg(0), "))")))
      case "<<" if integral => Some(res(bin("<<", e, arg(0))))
      case ">>" if integral => Some(res(bin(">>", e, arg(0))))
      case "abs" => Some(res(fnCall("abs", e)))
      case "max" if args.size == 1 => Some(res(fnCall("max", e, arg(0))))
      case "min" if args.size == 1 => Some(res(fnCall("min", e, arg(0))))
      case "sign" | "signum" =>
        if integralKinds(ri.kind) then Some(res(fnCall("sign", e))) else Some(res(castReal(fnCall("sign", e))))
      case "toInt" | "toLong" | "toShort" => Some(res(if integral then e else castInteger(e)))
      case "toDouble" | "toFloat" => Some(res(if integral then castReal(e) else e))
      case "round" if args.isEmpty && !integral => Some(res(castInteger(fnCall("floor", sx(e, " + 0.5")))))
      case "floor" if !integral => Some(res(fnCall("floor", e)))
      case "ceil" if !integral => Some(res(fnCall("ceil", e)))
      case "isWhole" if !integral => Some(Scalar(sx("(", e, " = trunc(", e, "))"), boolInfo))
      case _ => None

  private def stringMember(e: SExpr, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    def arg(i: Int) = sexpr(args(i), env)
    lazy val ri = infoOf(t)
    def res(x: SExpr) = Scalar(x, ri)
    def b(x: SExpr) = Scalar(x, boolInfo)
    def nonNeg(x: SExpr) = fnCall("max", x, Text("0"))
    def isText(a: Term) = normalize(a.tpe) <:< TypeRepr.of[CharSequence] || normalize(a.tpe) =:= TypeRepr.of[Char]
    call.name match
      case "+" | "concat" if args.size == 1 =>
        Some(Scalar(sx("(", e, " || ", toText(te(args.head, env), args.head), ")"), textInfo))
      case "length" | "size" => Some(Scalar(fnCall("length", e), intInfo))
      case "isEmpty" => Some(b(sx("(", e, " = '')")))
      case "nonEmpty" => Some(b(sx("(", e, " <> '')")))
      case "isBlank" => Some(b(sx("(trim(", e, s", $whitespaceChars) = '')")))
      case "toUpperCase" if args.isEmpty => Some(res(fnCall("upper", e)))
      case "toLowerCase" if args.isEmpty => Some(res(fnCall("lower", e)))
      case "trim" => Some(res(sx("trim(", e, s", $trimChars)")))
      case "strip" => Some(res(sx("trim(", e, s", $whitespaceChars)")))
      case "stripLeading" => Some(res(sx("ltrim(", e, s", $whitespaceChars)")))
      case "stripTrailing" => Some(res(sx("rtrim(", e, s", $whitespaceChars)")))
      case "startsWith" if args.size == 1 => Some(b(sx("(substr(", e, ", 1, length(", arg(0), ")) = ", arg(0), ")")))
      case "endsWith" if args.size == 1 =>
        Some(b(sx("(length(", arg(0), ") = 0 OR substr(", e, ", -length(", arg(0), ")) = ", arg(0), ")")))
      case "contains" if args.size == 1 && isText(args.head) => Some(b(sx("(instr(", e, ", ", arg(0), ") > 0)")))
      case "indexOf" if args.size == 1 && isText(args.head) =>
        Some(Scalar(
          sx("(instr(", e, ", ", arg(0), ") - 1)"),
          intInfo
        ))
      case "substring" if args.size == 1 => Some(res(sx("substr(", e, ", ", arg(0), " + 1)")))
      case "substring" if args.size == 2 =>
        Some(res(sx("substr(", e, ", ", arg(0), " + 1, ", arg(1), " - ", arg(0), ")")))
      case "take" => Some(res(sx("substr(", e, ", 1, ", nonNeg(arg(0)), ")")))
      case "drop" => Some(res(sx("substr(", e, ", ", nonNeg(arg(0)), " + 1)")))
      case "takeRight" => Some(res(sx("(CASE WHEN ", arg(0), " <= 0 THEN '' ELSE substr(", e, ", -", arg(0), ") END)")))
      case "dropRight" => Some(res(sx("substr(", e, ", 1, ", nonNeg(sx("length(", e, ") - ", nonNeg(arg(0)))), ")")))
      case "replace" if args.size == 2 && isText(args.head) => Some(res(fnCall("replace", e, arg(0), arg(1))))
      case "*" | "repeat" if args.size == 1 =>
        Some(res(sx("replace(hex(zeroblob(", nonNeg(arg(0)), ")), '00', ", e, ")")))
      case "capitalize" => Some(res(sx("(upper(substr(", e, ", 1, 1)) || substr(", e, ", 2))")))
      case "equalsIgnoreCase" => Some(b(sx("(", e, " = ", arg(0), " COLLATE NOCASE)")))
      case "toInt" | "toLong" | "toShort" => Some(res(castInteger(e)))
      case "toDouble" | "toFloat" => Some(res(castReal(e)))
      case "reverse" | "matches" | "replaceAll" | "replaceFirst" | "split" | "format" =>
        fail(
          s"String.${call.name} has no SQLite equivalent. Write it as a sqlFunction and call it with .call(...).",
          t
        )
      case _ => None

  /** Java's `plusMonths`: the day of month is clamped to the length of the target month. */
  private def plusMonths(d: SExpr, n: SExpr): SExpr =
    val start = sx("date(", d, ", 'start of month', (", n, ") || ' months')")
    // `||` binds tighter than `+` and `*` in SQLite: the arithmetic needs parentheses.
    val lastDay = field("%d", sx("date(", d, ", 'start of month', ((", n, ") + 1) || ' months', '-1 days')"))
    sx("date(", start, ", (min(", field("%d", d), ", ", lastDay, ") - 1) || ' days')")

  private def temporalMember(e: SExpr, info: ScalarInfo, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    def arg(i: Int) = sexpr(args(i), env)
    lazy val ri = infoOf(t)
    def res(x: SExpr) = Scalar(x, ri)
    def int(x: SExpr) = Scalar(x, infoOf(t))
    val kind = info.kind
    // The date part of a date or date-time, and the rest of the text (time and fraction).
    def withDate(f: SExpr => SExpr): SExpr = kind match
      case ScalarKind.Date => f(e)
      case _ => sx("(", f(sx("substr(", e, ", 1, 10)")), " || substr(", e, ", 11))")
    // Adds a time modifier, keeping the fraction of second as it is.
    def withTime(n: SExpr, unit: String): SExpr = kind match
      case ScalarKind.Time =>
        sx("(strftime('%H:%M:%S', substr(", e, ", 1, 8), (", n, s") || ' $unit') || substr(", e, ", 9))")
      case _ =>
        sx("(strftime('%Y-%m-%dT%H:%M:%S', substr(", e, ", 1, 19), (", n, s") || ' $unit') || substr(", e, ", 20))")
    def amount(negate: Boolean): SExpr = if negate then sx("-(", arg(0), ")") else arg(0)
    call.name match
      case n if (n.startsWith("plus") || n.startsWith("minus")) && args.size == 1 =>
        val negate = n.startsWith("minus")
        n.stripPrefix("plus").stripPrefix("minus") match
          case "Days" if kind != ScalarKind.Time =>
            Some(res(withDate(d =>
              sx(
                "date(",
                d,
                ", (",
                amount(negate),
                ") || ' days')"
              )
            )))
          case "Weeks" if kind != ScalarKind.Time =>
            Some(res(withDate(d => sx("date(", d, ", ((", amount(negate), ") * 7) || ' days')"))))
          case "Months" if kind != ScalarKind.Time => Some(res(withDate(d => plusMonths(d, amount(negate)))))
          case "Years" if kind != ScalarKind.Time =>
            Some(res(withDate(d => plusMonths(d, sx("(", amount(negate), ") * 12")))))
          case "Hours" if kind != ScalarKind.Date => Some(res(withTime(amount(negate), "hours")))
          case "Minutes" if kind != ScalarKind.Date => Some(res(withTime(amount(negate), "minutes")))
          case "Seconds" if kind != ScalarKind.Date => Some(res(withTime(amount(negate), "seconds")))
          case _ => None
      case "getYear" if kind != ScalarKind.Time => Some(int(field("%Y", e)))
      case "getMonthValue" if kind != ScalarKind.Time => Some(int(field("%m", e)))
      case "getDayOfMonth" if kind != ScalarKind.Time => Some(int(field("%d", e)))
      case "getDayOfYear" if kind != ScalarKind.Time => Some(int(field("%j", e)))
      case "getHour" if kind != ScalarKind.Date => Some(int(field("%H", e)))
      case "getMinute" if kind != ScalarKind.Date => Some(int(field("%M", e)))
      case "getSecond" if kind != ScalarKind.Date => Some(int(field("%S", e)))
      case "toLocalDate" if kind == ScalarKind.DateTime => Some(res(sx("substr(", e, ", 1, 10)")))
      case "toLocalTime" if kind == ScalarKind.DateTime => Some(res(sx("substr(", e, ", 12)")))
      case "atStartOfDay" if kind == ScalarKind.Date && args.isEmpty => Some(res(sx("(", e, " || 'T00:00:00')")))
      case "atTime" if kind == ScalarKind.Date && args.size >= 2 && args.size <= 3 =>
        val secs = if args.size == 3 then arg(2) else Text("0")
        Some(res(sx("(", e, " || ", fnCall("printf", Text("'T%02d:%02d:%02d'"), arg(0), arg(1), secs), ")")))
      case "toEpochDay" if kind == ScalarKind.Date =>
        Some(Scalar(
          castInteger(sx("julianday(", e, ") - 2440587.5")),
          longInfo
        ))
      case _ => None

  /** `Instant`: microseconds since the epoch. */
  private def instantMember(e: SExpr, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    def arg(i: Int) = sexpr(args(i), env)
    def res(x: SExpr) = Scalar(x, infoOf(t))
    def shift(factor: String, negate: Boolean) =
      res(sx("(", e, if negate then " - " else " + ", arg(0), s" * $factor)"))
    call.name match
      case "plusSeconds" => Some(shift("1000000", false))
      case "minusSeconds" => Some(shift("1000000", true))
      case "plusMillis" => Some(shift("1000", false))
      case "minusMillis" => Some(shift("1000", true))
      case "getEpochSecond" => Some(Scalar(floorDiv(e, Text("1000000")), longInfo))
      case "toEpochMilli" => Some(Scalar(floorDiv(e, Text("1000")), longInfo))
      case _ => None

  private def optionMember(e: SExpr, info: ScalarInfo, call: Call, t: Term, env: Env): Option[Shape] =
    val args = call.argss.flatten
    val inner = Scalar(e, info.nonNull)
    def b(x: SExpr) = Scalar(x, boolInfo)
    call.name match
      case "isDefined" | "nonEmpty" => Some(b(sx("(", e, " IS NOT NULL)")))
      case "isEmpty" => Some(b(sx("(", e, " IS NULL)")))
      case "get" => Some(inner)
      case "getOrElse" | "orElse" =>
        val (d, _) = scalar(te(args.head, env), args.head)
        Some(Scalar(sx("COALESCE(", e, ", ", d, ")"), infoOf(t)))
      case "contains" =>
        Some(b(sx("COALESCE(", e, " = ", sexpr(args.head, env), ", FALSE)")))
      case "map" | "flatMap" =>
        val (r, ri) = scalar(applyLambda(args.head, List(inner), env), t)
        Some(Scalar(sx("(CASE WHEN ", e, " IS NOT NULL THEN ", r, " END)"), ri.asNullable))
      case "filter" | "filterNot" =>
        val (r, _) = scalar(applyLambda(args.head, List(inner), env), t)
        val cond = if call.name == "filter" then r else sx("(NOT ", r, ")")
        Some(Scalar(sx("(CASE WHEN ", e, " IS NOT NULL AND ", cond, " THEN ", e, " END)"), info))
      case "exists" =>
        val (r, _) = scalar(applyLambda(args.head, List(inner), env), t)
        Some(b(sx("(CASE WHEN ", e, " IS NOT NULL THEN ", r, " ELSE FALSE END)")))
      case "forall" =>
        val (r, _) = scalar(applyLambda(args.head, List(inner), env), t)
        Some(b(sx("(CASE WHEN ", e, " IS NOT NULL THEN ", r, " ELSE TRUE END)")))
      case "fold" =>
        val ifEmpty = te(call.argss.head.head, env)
        val f = applyLambda(call.argss(1).head, List(inner), env)
        Some(conditionalShape(List(sx("(", e, " IS NULL)") -> ifEmpty), Some(f), t))
      case "==" | "equals" => Some(b(equality(Scalar(e, info), te(args.head, env), false, t)))
      case "!=" => Some(b(equality(Scalar(e, info), te(args.head, env), true, t)))
      case "toString" => Some(Scalar(toText(Scalar(e, info), t), textInfo))
      case _ => None

  // ---------------------------------------------------------------------------------------------
  // Queries

  def tableSelect(tpe: TypeRepr, at: Tree): SelectQ = tableSelectOf(tableMeta(tpe, at))

  /** When true, the next table gets its own name as alias: UPDATE and DELETE can not alias their table. */
  var targetAlias: Boolean = false

  def tableSelectOf(meta: TableMeta): SelectQ =
    val alias =
      if targetAlias then
        targetAlias = false
        meta.quoted
      else fresh("t")
    SelectQ(from = List(From.Tbl(meta, alias)), shape = tableShape(meta, alias))

  def tableShape(meta: TableMeta, alias: String): Shape =
    Row(meta.tpe, meta.columns.map(c => c.field -> Scalar(Text(s"$alias.${SqlIdent.quote(c.name)}"), c.info)))

  /** The columns of a table in a statement that modifies it: SQLite does not allow aliases there. */
  def targetShape(meta: TableMeta): Shape = tableShape(meta, meta.quoted)

  /** Translates a query. */
  def tq(t: Term, env: Env): SelectQ = t match
    case Inlined(_, bindings, expansion) =>
      inlineDepth += 1
      if inlineDepth > 64 then fail("Inlining too deep", t)
      try tq(expansion, bindDefinitions(bindings, env))
      finally inlineDepth -= 1
    case Typed(e, _) => tq(e, env)
    case Block(Nil, e) => tq(e, env)
    case Block(stats, e) => tq(e, bindDefinitions(stats, env))
    case i: Ident if env.contains(i.symbol) =>
      env(i.symbol) match
        case Binding.Lazy(rhs, e) => tq(rhs, e)
        case Binding.Value(Q(sel)) => sel
        case Binding.Value(Group(_, _)) =>
          fail("Only aggregates (size, sum, max, ...) can be computed on the rows of a group", t)
        case _ => fail("Not a query", t)
    case If(c, a, b) =>
      val cond = bool(c, env)
      val left = tq(a, env)
      val right = tq(b, env)
      val l = (if left.isSimple then left else wrap(left, t))
      val r = (if right.isSimple then right else wrap(right, t))
      wrap(Compound("UNION ALL", l.copy(where = l.where :+ cond), r.copy(where = r.where :+ sx("(NOT ", cond, ")"))), t)
    case _ if expandInline(t, env).isDefined =>
      withInline(t, env)(tq).get
    case CallOf(call) if call.name == "table" && isDslSymbol(call.sym) && call.targs.size == 1 =>
      tableSelect(call.targs.head, t)
    case CallOf(call) if call.recv.exists(r => isQueryType(r.tpe)) =>
      querySelect(call.recv.get, call, t, env)
    case _ if fieldOf(t, env).isDefined =>
      fieldOf(t, env).get match
        case Q(sel) => sel
        case Group(_, _) => fail("Only aggregates (size, sum, max, ...) can be computed on the rows of a group", t)
        case other => fail(s"Expected a query, found ${shapeDesc(other)}", t)
    case other => fail(s"Unsupported query: ${show(other)}", other)

  /** `row.field` where `row` is a translated value (for example `pair._2`). */
  def fieldOf(t: Term, env: Env): Option[Shape] = stripTyped(t) match
    case sel @ Select(qual, name) if !isDslSymbol(sel.symbol) && !isQueryType(qual.tpe) && isRowType(qual.tpe) =>
      te(qual, env) match
        case Row(_, fields) => fields.find(_._1 == name).map(_._2)
        case _ => None
    case _ => None

  /** The table of a query that must be a plain `table[...]` (for inserts). */
  def plainTable(t: Term, env: Env): TableMeta =
    tq(t, env) match
      case SelectQ(List(From.Tbl(meta, _)), Nil, None, Nil, _, Nil, None, None, false, false) => meta
      case _ => fail("insert works on table[...] directly", t)

  /** A shape of type `t` with placeholder expressions, to be remapped. */
  def protoShape(t: TypeRepr, at: Tree): Shape =
    scalarInfo(t) match
      case Some(info) => Scalar(Text("?"), info)
      case None if isRowType(t) => Row(normalize(t), rowFields(t).map((_, n, ft) => n -> protoShape(ft, at)))
      case None =>
        optionArg(t) match
          case Some(inner) if isRowType(inner) => OptRow(Text("?"), protoShape(inner, at), normalize(inner))
          case _ if normalize(t) =:= TypeRepr.of[Unit] => UnitValue
          case _ => fail(s"Unsupported result type ${t.show}", at)

  private def simplify(s: SelectQ, at: Tree): SelectQ = if s.isSimple && !s.pendingGroup then s else wrap(s, at)

  /** Query operations returning a query. */
  def querySelect(recv: Term, call: Call, t: Term, env: Env): SelectQ =
    val args = call.argss.flatten
    def s0 = tq(recv, env)
    call.name match
      case "filter" | "withFilter" | "filterNot" =>
        val s = s0
        val negate = call.name == "filterNot"
        if s.pendingGroup then
          val c = scalar(applyLambda(args.head, List(s.shape), env), t)._1
          s.copy(having = s.having :+ (if negate then sx("(NOT ", c, ")") else c))
        else
          val base = if s.isSimple then s else wrap(s, t)
          val c = scalar(applyLambda(args.head, List(base.shape), env), t)._1
          base.copy(where = base.where :+ (if negate then sx("(NOT ", c, ")") else c))
      case "map" =>
        val s = s0
        val base = if s.distinct then wrap(s, t) else s
        val shape = applyLambda(args.head, List(base.shape), env)
        base.copy(shape = coerce(shape, queryElem(t.tpe), t), pendingGroup = false)
      case "flatMap" =>
        val outer = simplify(s0, t)
        val (syms, body) = lambda(args.head, 1)
        localSymbols ++= syms
        val innerEnv = env + (syms.head -> Binding.Value(outer.shape))
        val inner = tq(body, innerEnv)
        if inner.isSimple && !inner.pendingGroup && inner.from.nonEmpty then
          SelectQ(
            from = outer.from ++ inner.from,
            where = outer.where ++ inner.where,
            shape = inner.shape,
            orderBy = outer.orderBy ++ inner.orderBy
          )
        else
          val innerSql = SExpr.Sub(inner)
          if fromAliases(outer.from).exists(a => mentionsAlias(innerSql, a)) then
            peelOps(body) match
              case Some((base, ops)) if !mentionsSymbol(base, syms.head) =>
                // `outer.flatMap(a => q.filter(...).map(...))` with an independent `q`: join `q`, then apply the
                // operations that read `a` on the joined rows.
                val (item, shape, order) = asFromItem(tq(base, innerEnv), t)
                val joined = SelectQ(
                  from = outer.from :+ item,
                  where = outer.where,
                  shape = shape,
                  orderBy = outer.orderBy ++ order
                )
                return ops.foldLeft(joined) { case (cur, (op, opTerm)) =>
                  val f = op.argss.head.head
                  def cond = scalar(applyLambda(f, List(cur.shape), innerEnv), t)._1
                  op.name match
                    case "map" =>
                      cur.copy(shape = coerce(applyLambda(f, List(cur.shape), innerEnv), queryElem(opTerm.tpe), t))
                    case "filterNot" => cur.copy(where = cur.where :+ sx("(NOT ", cond, ")"))
                    case _ => cur.copy(where = cur.where :+ cond)
                }
              case _ => ()
            fail(
              "SQLite has no LATERAL joins: a flatMap (or for-comprehension generator) whose query depends on the " +
                "outer row can only use filter, map and sortBy on tables. Move take/drop/distinct/groupBy outside, " +
                "or use a correlated subquery value (size, sum, head, ...) instead.",
              t
            )
          val (item, shape, order) = asFromItem(inner, t)
          SelectQ(from = outer.from :+ item, where = outer.where, shape = shape, orderBy = outer.orderBy ++ order)
      case "sortBy" =>
        val s0v = s0
        val s = if s0v.limit.isDefined || s0v.offset.isDefined || s0v.pendingGroup then wrap(s0v, t) else s0v
        val keyShape = applyLambda(call.argss.head.head, List(s.shape), env)
        val keys = flatten(keyShape, t)
        val ordArg = call.argss.lift(1).flatMap(_.headOption)
        val dirs = ordArg.map(orderingDirections(_, keys.size)).getOrElse(List.fill(keys.size)(false))
        keys.foreach((_, info) => if info.kind == ScalarKind.Decimal then decimalError(t))
        val newKeys = keys.zip(dirs).map { case ((e, _), desc) => OrderKey(e, desc) }
        if s.distinct then
          val projected = flatten(s.shape, t).map(c => render(c._1).text)
          if !newKeys.forall(k => projected.contains(render(k.e).text)) then
            fail(
              "A distinct query can only be sorted by values it returns: map to the sort key first, or sort before distinct",
              t
            )
        s.copy(orderBy = newKeys ++ s.orderBy)
      case "take" =>
        val s = noPendingGroup(s0, t)
        val n = nonNegative(args.head, env)
        s.copy(limit = Some(s.limit.fold(n)(l => sx("min(", l, ", ", n, ")"))))
      case "drop" =>
        val s = noPendingGroup(s0, t)
        val n = nonNegative(args.head, env)
        s.copy(
          offset = Some(s.offset.fold(n)(o => sx("(", o, " + ", n, ")"))),
          limit = s.limit.map(l => sx("max(", l, " - ", n, ", 0)"))
        )
      case "slice" =>
        val s = noPendingGroup(s0, t)
        val from = nonNegative(args.head, env)
        val until = sexpr(args(1), env)
        val count = sx("max(", until, " - ", from, ", 0)")
        val withOffset = s.copy(
          offset = Some(s.offset.fold(from)(o => sx("(", o, " + ", from, ")"))),
          limit = s.limit.map(l => sx("max(", l, " - ", from, ", 0)"))
        )
        withOffset.copy(limit = Some(withOffset.limit.fold(count)(l => sx("min(", l, ", ", count, ")"))))
      case "distinct" =>
        val s = s0
        val base = if s.limit.isDefined || s.offset.isDefined || s.pendingGroup then wrap(s, t) else s
        val projected = flatten(base.shape, t).map(c => render(c._1).text)
        val keptOrder =
          if base.orderBy.forall(k => projected.contains(render(k.e).text)) then base.orderBy
          else fail("distinct after sortBy on a key that is not returned: sort after distinct", t)
        base.copy(distinct = true, orderBy = keptOrder)
      case "groupBy" =>
        val s = simplify(s0, t)
        val key = applyLambda(args.head, List(s.shape), env)
        val keyExprs = flatten(key, t).map(_._1)
        val pairType = queryElem(t.tpe)
        SelectQ(
          from = s.from,
          where = s.where,
          groupBy = Some(keyExprs),
          shape = Row(pairType, List("_1" -> key, "_2" -> Group(s, s.shape))),
          pendingGroup = true
        )
      case "join" | "leftJoin" =>
        val left = simplify(s0, t)
        val right = tq(call.argss.head.head, env)
        val onFn = call.argss(1).head
        val pairType = queryElem(t.tpe)
        if call.name == "join" then
          right.from match
            case List(tbl: From.Tbl) if right.isSimple && right.orderBy.isEmpty =>
              val on = scalar(applyLambda(onFn, List(left.shape, right.shape), env), t)._1
              left.copy(
                from = left.from :+ From.Join("JOIN", tbl, and(right.where :+ on)),
                shape = Row(pairType, List("_1" -> left.shape, "_2" -> right.shape))
              )
            case _ =>
              val (item, rshape, _) = asFromItem(right.copy(orderBy = Nil), t)
              val on = scalar(applyLambda(onFn, List(left.shape, rshape), env), t)._1
              left.copy(
                from = left.from :+ From.Join("JOIN", item, on),
                shape = Row(pairType, List("_1" -> left.shape, "_2" -> rshape))
              )
        else
          val flagged = right.copy(
            orderBy = Nil,
            shape = Row(TypeRepr.of[Unit], List("p" -> Scalar(TrueE, boolInfo), "v" -> right.shape))
          )
          val (item, flaggedShape, _) = asFromItem(flagged, t)
          val (present, rshape) = flaggedShape match
            case Row(_, List(("p", Scalar(p, _)), ("v", v))) => (p, v)
            case _ => fail("internal error in leftJoin", t)
          val on = scalar(applyLambda(onFn, List(left.shape, rshape), env), t)._1
          val rowType = normalize(queryElem(call.argss.head.head.tpe))
          val optional = optionalOf(present, rshape, rowType, t)
          left.copy(
            from = left.from :+ From.Join("LEFT JOIN", item, on),
            shape = Row(pairType, List("_1" -> left.shape, "_2" -> optional))
          )
      case "++" | "concat" | "intersect" | "diff" =>
        val op = call.name match
          case "intersect" => "INTERSECT"
          case "diff" => "EXCEPT"
          case _ => "UNION ALL"
        val l = s0
        val r = tq(args.head, env)
        wrap(
          Compound(
            op,
            l.copy(orderBy = if l.limit.isDefined then l.orderBy else Nil),
            r.copy(orderBy = if r.limit.isDefined then r.orderBy else Nil)
          ),
          t
        )
      case "maxBy" | "minBy" | "maxByOption" | "minByOption" | "head" | "headOption" | "max" | "min" | "maxOption" | "minOption" =>
        fail(s"${call.name} returns a single value, not a query", t)
      case other => fail(s"Query.$other is not supported here", t)

  /** Wraps a row (or scalar) shape coming from the nullable side of a left join. */
  private def optionalOf(present: SExpr, s: Shape, rowType: TypeRepr, at: Tree): Shape = s match
    case Scalar(e, info) => Scalar(e, info.asNullable)
    case r: Row => OptRow(present, r, rowType)
    case other => fail(s"leftJoin on ${shapeDesc(other)} is not supported", at)

  private def noPendingGroup(s: SelectQ, at: Tree): SelectQ =
    if s.pendingGroup then fail("groupBy must be followed by map", at) else s

  private def nonNegative(t: Term, env: Env): SExpr = stripTyped(t) match
    case Literal(IntConstant(v)) if v >= 0 => Text(v.toString)
    case _ => sx("max(", sexpr(t, env), ", 0)")

  /** Directions (true = descending) of an `Ordering` argument for `n` keys. */
  def orderingDirections(ord: Term, n: Int): List[Boolean] =
    def go(o: Term): List[Boolean] = stripTyped(o) match
      case Inlined(_, _, e) => go(e)
      case Select(inner, "reverse") => go(inner).map(!_)
      case Apply(Select(inner, "reverse"), Nil) => go(inner).map(!_)
      case CallOf(c)
          if c.name.startsWith("Tuple") && c.sym.maybeOwner.fullName.startsWith("scala.math.Ordering") &&
            c.argss.nonEmpty =>
        c.argss.last.flatMap(go)
      case CallOf(c) if c.name == "Tuple" + n => c.argss.lastOption.toList.flatten.flatMap(go)
      case _ => List(false)
    val dirs = go(ord)
    if dirs.size == n then dirs
    else if dirs.size == 1 then List.fill(n)(dirs.head)
    else List.fill(n)(false)

  // ---------------------------------------------------------------------------------------------
  // Query values: aggregates and single elements

  def aggregateBase(s: SelectQ, at: Tree): SelectQ =
    val base = if s.isSimple && !s.pendingGroup then s else wrap(s, at)
    base.copy(orderBy = Nil)

  def subquery(sel: SelectQ): SExpr = SExpr.Sub(sel)

  /** Splits `q.filter(...).map(...)` into `q` and the trailing map/filter operations, in order. */
  private def peelOps(t: Term): Option[(Term, List[(Call, Term)])] = stripTyped(t) match
    case term @ CallOf(c)
        if Set("map", "filter", "withFilter", "filterNot")(c.name) && isDslSymbol(c.sym) &&
          c.recv.exists(r => isQueryType(r.tpe)) =>
      val (base, ops) = peelOps(c.recv.get).getOrElse((c.recv.get, Nil))
      Some((base, ops :+ (c, term)))
    case _ => None

  /** True when `t` refers to `sym`. */
  def mentionsSymbol(t: Tree, sym: Symbol): Boolean =
    var found = false
    val acc = new TreeTraverser:
      override def traverseTree(tree: Tree)(owner: Symbol): Unit =
        if !found then
          tree match
            case i: Ident if i.symbol == sym => found = true
            case _ => super.traverseTree(tree)(owner)
    acc.traverseTree(t)(Symbol.spliceOwner)
    found

  /** The aliases of the FROM items of a select. */
  def fromAliases(from: List[From]): List[String] = from.flatMap {
    case From.Tbl(_, a) => List(a)
    case From.Sub(_, a) => List(a)
    case From.Join(_, inner, _) => fromAliases(List(inner))
  }

  def queryValue(recv: Term, call: Call, t: Term, env: Env): Shape =
    val args = call.argss.flatten
    // Aggregates over the rows of a group
    groupOf(recv, env) match
      case Some((_, elem, filters, mapped, distinct)) =>
        return groupValue(elem, filters, mapped, distinct, call, t, env)
      case None => ()
    def s = tq(recv, env)
    def single(sel: SelectQ): Shape =
      val limited = sel.copy(limit = Some(sel.limit.fold[SExpr](Text("1"))(l => sx("min(", l, ", 1)"))))
      flatten(limited.shape, t) match
        case List((_, info)) => Scalar(subquery(limited), info)
        case _ =>
          fail(
            s"${call.name} of a query returning several columns can only be used at the top level of db { ... }",
            t
          )
    call.name match
      case "size" | "length" =>
        val b = aggregateBase(s, t)
        Scalar(subquery(b.copy(shape = Scalar(Text("count(*)"), intInfo))), intInfo)
      case "count" =>
        val b = aggregateBase(s, t)
        val c = scalar(applyLambda(args.head, List(b.shape), env), t)._1
        Scalar(subquery(b.copy(where = b.where :+ c, shape = Scalar(Text("count(*)"), intInfo))), intInfo)
      case "isEmpty" | "nonEmpty" =>
        val b = aggregateBase(s, t)
        val ex = sx("EXISTS ", subquery(b.copy(shape = Scalar(Text("1"), intInfo))))
        Scalar(if call.name == "isEmpty" then sx("(NOT ", ex, ")") else ex, boolInfo)
      case "exists" | "forall" =>
        val b = aggregateBase(s, t)
        val c = scalar(applyLambda(args.head, List(b.shape), env), t)._1
        if call.name == "exists" then
          Scalar(sx("EXISTS ", subquery(b.copy(where = b.where :+ c, shape = Scalar(Text("1"), intInfo)))), boolInfo)
        else
          Scalar(
            sx(
              "(NOT EXISTS ",
              subquery(b.copy(where = b.where :+ sx("(NOT ", c, ")"), shape = Scalar(Text("1"), intInfo))),
              ")"
            ),
            boolInfo
          )
      case "contains" =>
        val b = aggregateBase(s, t)
        val c = equality(b.shape, te(args.head, env), negate = false, t)
        Scalar(sx("EXISTS ", subquery(b.copy(where = b.where :+ c, shape = Scalar(Text("1"), intInfo)))), boolInfo)
      case "sum" =>
        val b = aggregateBase(s, t)
        val (e, info) = scalar(b.shape, t)
        if info.kind == ScalarKind.Decimal then decimalError(t)
        Scalar(subquery(b.copy(shape = Scalar(sx("COALESCE(sum(", e, "), 0)"), info))), info.nonNull)
      case "max" | "min" | "maxOption" | "minOption" =>
        val b = aggregateBase(s, t)
        b.shape match
          case Scalar(e, info) =>
            if info.kind == ScalarKind.Decimal then decimalError(t)
            val fn = if call.name.startsWith("max") then "max" else "min"
            val ri = if call.name.endsWith("Option") then info.asNullable else info
            Scalar(subquery(b.copy(shape = Scalar(sx(fn, "(", e, ")"), ri))), ri)
          case _ =>
            fail(s"${call.name} of rows: use maxBy/minBy, or use it at the top level of db { ... }", t)
      case "average" =>
        val b = aggregateBase(s, t)
        val (e, info) = scalar(b.shape, t)
        if info.kind == ScalarKind.Decimal then decimalError(t)
        val ri = doubleInfo.asNullable
        Scalar(subquery(b.copy(shape = Scalar(sx("avg(", e, ")"), ri))), ri)
      case "head" | "headOption" | "headOption.flatten" =>
        single(s) match
          case Scalar(e, info) if call.name == "headOption" =>
            if info.nullable then nestedOption(t)
            Scalar(e, info.asNullable)
          case other => other
      case "maxBy" | "minBy" | "maxByOption" | "minByOption" =>
        val sorted = sortedForBy(recv, call, t, env)
        single(sorted) match
          case Scalar(e, info) if call.name.endsWith("Option") =>
            if info.nullable then nestedOption(t)
            Scalar(e, info.asNullable)
          case other => other
      case "update" | "set" | "delete" =>
        fail(s"${call.name} is a statement: use it at the top level of db { ... } or in a trigger body", t)
      case _ => Q(querySelect(recv, call, t, env))

  private def nestedOption(at: Tree): Nothing =
    fail(
      "This query returns Option values: inside SQL, NULL means both \"no row\" and \"None\", so the result can " +
        "not be an Option[Option[...]]. Use .headOption.flatten, or filter out the None values first.",
      at
    )

  /** `maxBy(f)` is `sortBy(f).reverse.head`. */
  def sortedForBy(recv: Term, call: Call, t: Term, env: Env): SelectQ =
    val s0 = tq(recv, env)
    val s = if s0.isSimple then s0 else wrap(s0, t)
    val keys = flatten(applyLambda(call.argss.head.head, List(s.shape), env), t)
    keys.foreach((_, info) => if info.kind == ScalarKind.Decimal then decimalError(t))
    val ordArg = call.argss.lift(1).flatMap(_.headOption)
    val base = ordArg.map(orderingDirections(_, keys.size)).getOrElse(List.fill(keys.size)(false))
    val desc = if call.name.startsWith("max") then base.map(!_) else base
    s.copy(orderBy = keys.zip(desc).map { case ((e, _), d) => OrderKey(e, d) })

  /** Recognizes `g`, `g.filter(...)`, `g.map(...)`, `g.distinct` over a group. */
  def groupOf(t: Term, env: Env): Option[(SelectQ, Shape, List[SExpr], Option[Shape], Boolean)] =
    stripTyped(t) match
      case i: Ident if env.contains(i.symbol) =>
        env(i.symbol) match
          case Binding.Value(Group(src, elem)) => Some((src, elem, Nil, None, false))
          case Binding.Lazy(rhs, e) => groupOf(rhs, e)
          case _ => None
      case other if fieldOf(other, env).isDefined =>
        fieldOf(other, env) match
          case Some(Group(src, elem)) => Some((src, elem, Nil, None, false))
          case _ => None
      case CallOf(c) if c.recv.isDefined && isDslSymbol(c.sym) =>
        groupOf(c.recv.get, env).map { (src, elem, filters, mapped, distinct) =>
          val current = mapped.getOrElse(elem)
          c.name match
            case "filter" | "withFilter" =>
              if mapped.isDefined then fail("filter after map on a group is not supported: filter first", t)
              (src, elem, filters :+ scalar(applyLambda(c.argss.head.head, List(elem), env), t)._1, None, distinct)
            case "filterNot" =>
              (
                src,
                elem,
                filters :+ sx("(NOT ", scalar(applyLambda(c.argss.head.head, List(elem), env), t)._1, ")"),
                None,
                distinct
              )
            case "map" => (src, elem, filters, Some(applyLambda(c.argss.head.head, List(current), env)), distinct)
            case "distinct" => (src, elem, filters, mapped, true)
            case other => fail(s"$other is not supported on the rows of a group", t)
        }
      case _ => None

  def groupValue(
      elem: Shape,
      filters: List[SExpr],
      mapped: Option[Shape],
      distinct: Boolean,
      call: Call,
      t: Term,
      env: Env
  ): Shape =
    val args = call.argss.flatten
    val current = mapped.getOrElse(elem)
    val filterClause = if filters.isEmpty then Text("") else sx(" FILTER (WHERE ", and(filters), ")")
    val dist = if distinct then "DISTINCT " else ""
    def valueExpr: (SExpr, ScalarInfo) = scalar(current, t)
    def numericValue: (SExpr, ScalarInfo) =
      val v = valueExpr
      if v._2.kind == ScalarKind.Decimal then decimalError(t)
      v
    def agg(fn: String, e: SExpr): SExpr = sx(fn, "(", dist, e, ")", filterClause)
    // The boolean aggregates of SQLite: max and min of 0/1 (NULL counts as false).
    def truth(c: SExpr): SExpr = sx("(", c, " IS TRUE)")
    call.name match
      case "size" | "length" =>
        if distinct then Scalar(agg("count", valueExpr._1), intInfo)
        else Scalar(sx("count(*)", filterClause), intInfo)
      case "count" =>
        val c = scalar(applyLambda(args.head, List(elem), env), t)._1
        Scalar(sx("count(*) FILTER (WHERE ", and(filters :+ c), ")"), intInfo)
      case "sum" =>
        val (e, info) = numericValue
        Scalar(sx("COALESCE(", agg("sum", e), ", 0)"), info.nonNull)
      case "max" | "min" | "maxOption" | "minOption" =>
        val (e, info) = numericValue
        val fn = if call.name.startsWith("max") then "max" else "min"
        Scalar(agg(fn, e), if call.name.endsWith("Option") then info.asNullable else info)
      case "average" =>
        val (e, _) = numericValue
        Scalar(agg("avg", e), doubleInfo.asNullable)
      case "exists" =>
        val c = scalar(applyLambda(args.head, List(current), env), t)._1
        Scalar(sx("COALESCE(", sx("max(", truth(c), ")", filterClause), ", FALSE)"), boolInfo)
      case "forall" =>
        val c = scalar(applyLambda(args.head, List(current), env), t)._1
        Scalar(sx("COALESCE(", sx("min(", truth(c), ")", filterClause), ", TRUE)"), boolInfo)
      case "isEmpty" => Scalar(sx("(count(*)", filterClause, " = 0)"), boolInfo)
      case "nonEmpty" => Scalar(sx("(count(*)", filterClause, " > 0)"), boolInfo)
      case "contains" =>
        val c = equality(current, te(args.head, env), negate = false, t)
        Scalar(sx("COALESCE(", sx("max(", truth(c), ")", filterClause), ", FALSE)"), boolInfo)
      case other => fail(
          s"$other is not supported on the rows of a group (use size, sum, max, min, average, exists, forall, count)",
          t
        )
