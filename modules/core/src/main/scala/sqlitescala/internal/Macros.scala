package sqlitescala.internal

import sqlitescala.*

import scala.deriving.Mirror
import scala.quoted.*

private[sqlitescala] object Macros:

  def db[A: Type](body: Expr[A])(using Quotes): Expr[Sql[?]] =
    val tr = new Translator(quotes, client = true)
    tr.guard(tr.compileDb(body.asInstanceOf[Expr[Any]]))

  def tableDef[A: Type](using Quotes): Expr[TableDef[A]] =
    val tr = new Translator(quotes, client = true)
    tr.guard(tr.tableDefExpr[A])

  def sqlFunction[F: Type](f: Expr[F], name: Expr[String], deterministic: Expr[Boolean])(using
      Quotes
  ): Expr[ScalarFunction] =
    val tr = new Translator(quotes, client = true)
    tr.guard(tr.compileSqlFunction(f.asInstanceOf[Expr[Any]], name, deterministic))

  def sqlAggregate[S: Type, A: Type, R: Type](
      init: Expr[S],
      step: Expr[(S, A) => S],
      finish: Expr[S => R],
      name: Expr[String],
      deterministic: Expr[Boolean]
  )(using Quotes): Expr[AggregateFunction] =
    val tr = new Translator(quotes, client = true)
    tr.guard(tr.compileAggregate[S, A, R](init, step, finish, name, deterministic))

  def trigger[A: Type, N: Type](body: Expr[Any], event: Expr[String], columns: Expr[Any])(using
      Quotes
  ): Expr[Trigger] =
    val tr = new Translator(quotes, client = false)
    tr.guard(tr.compileTrigger[A, N](body, event, columns))

private[sqlitescala] final class Translator(val q: Quotes, client: Boolean) extends Statements:
  import q.reflect.*
  import SExpr.*
  import Shape.*

  val mode: Mode = if client then Mode.Client else Mode.Server

  /** Reports translation errors as compile errors at the right position. */
  def guard[T](body: => T): T =
    try body
    catch
      case e: TranslationError =>
        e.pos match
          case Some(p) => report.errorAndAbort(e.msg, p)
          case None => report.errorAndAbort(e.msg)

  private def collectLocals(t: Tree): Unit =
    val acc = new TreeTraverser:
      override def traverseTree(tree: Tree)(owner: Symbol): Unit =
        tree match
          case d: Definition => localSymbols += d.symbol
          case b: Bind => localSymbols += b.symbol
          case _ => ()
        super.traverseTree(tree)(owner)
    acc.traverseTree(t)(Symbol.spliceOwner)

  // ---------------------------------------------------------------------------------------------
  // Runtime values

  def kindExpr(k: ScalarKind): Expr[ScalarKind] = '{ ScalarKind.fromOrdinal(${ Expr(k.ordinal) }) }

  private def baseTypeOf(m: Term): TypeRepr =
    m.tpe.widen.baseType(TypeRepr.of[Mapped[Any, Any]].typeSymbol).typeArgs(1)

  def paramExpr(v: Term, info: ScalarInfo): Expr[Param] =
    val kind = kindExpr(info.kind)
    info.mapped match
      case None =>
        if info.nullable then '{ Param.nullable(${ v.asExprOf[Option[Any]] }, $kind) }
        else '{ Param(${ v.asExprOf[Any] }, $kind) }
      case Some(m) =>
        info.valueType.asType match
          case '[t] =>
            baseTypeOf(m).asType match
              case '[b] =>
                val mapped = m.asExprOf[Mapped[t, b]]
                if info.nullable then '{ Param.nullable(${ v.asExprOf[Option[t]] }.map(x => $mapped.to(x)), $kind) }
                else '{ Param($mapped.to(${ v.asExprOf[t] }), $kind) }

  def fromDbExpr(info: ScalarInfo): Expr[(Any => Any) | Null] =
    info.mapped match
      case None => '{ null }
      case Some(m) =>
        info.valueType.asType match
          case '[t] =>
            baseTypeOf(m).asType match
              case '[b] =>
                val mapped = m.asExprOf[Mapped[t, b]]
                '{ ((x: Any) => $mapped.from(x.asInstanceOf[b])): (Any => Any) }

  def toDbExpr(info: ScalarInfo): Expr[(Any => Any) | Null] =
    info.mapped match
      case None => '{ null }
      case Some(m) =>
        info.valueType.asType match
          case '[t] =>
            baseTypeOf(m).asType match
              case '[b] =>
                val mapped = m.asExprOf[Mapped[t, b]]
                '{ ((x: Any) => $mapped.to(x.asInstanceOf[t])): (Any => Any) }

  def planExpr(s: Shape, next: () => Int, at: Tree): Expr[RowPlan] = s match
    case Scalar(_, info) =>
      val i = next()
      '{ RowPlan.Value(${ Expr(i) }, ${ Expr(info.nullable) }, ${ fromDbExpr(info) }) }
    case Row(t, fields) if isTupleType(t) || isNamedTupleType(t) =>
      val fs = fields.map(f => planExpr(f._2, next, at))
      '{ RowPlan.Tuple(IArray(${ Varargs(fs) }*)) }
    case Row(t, fields) =>
      val mirror = t.asType match
        case '[tt] =>
          Expr.summon[Mirror.ProductOf[tt]].getOrElse(fail(s"No Mirror for ${t.show}", at))
      val fs = fields.map(f => planExpr(f._2, next, at))
      '{ RowPlan.Product($mirror, IArray(${ Varargs(fs) }*)) }
    case OptRow(_, inner, _) =>
      val flag = next()
      '{ RowPlan.OptionalRow(${ Expr(flag) }, ${ planExpr(inner, next, at) }) }
    case UnitValue => '{ RowPlan.UnitValue }
    case other => flatten(other, at); '{ RowPlan.UnitValue }

  def codecExpr[A: Type](s: Shape, at: Tree): Expr[RowCodec[A]] =
    val cols = flatten(s, at).map((_, info) => '{ Column(${ kindExpr(info.kind) }, true) })
    var i = -1
    val plan = planExpr(
      s,
      () =>
        i += 1; i
      ,
      at
    )
    '{ RowCodec[A](IArray(${ Varargs(cols) }*), $plan) }

  /** Builds the fragment from the lifted values, bound to local vals. */
  def fragmentExpr(r: Rendered, roots: Int => Term): Expr[Fragment] =
    val paramExprs = r.params.map { i =>
      val (root, path, info) = params(i)
      val (value, _) = path.foldLeft((roots(root), liftedRoots(root).tpe.widen)) { case ((acc, tpe), field) =>
        if field.startsWith("#") then
          // Named tuples have no field members: read the element of the underlying tuple.
          val index = field.drop(1).toInt
          val elemType = rowFields(tpe)(index)._3
          elemType.asType match
            case '[e] =>
              (
                '{
                  ${ acc.asExprOf[Any] }.asInstanceOf[Product].productElement(${ Expr(index) }).asInstanceOf[e]
                }.asTerm,
                elemType
              )
        else
          val selected = Select.unique(acc, field)
          (selected, selected.tpe.widen)
      }
      paramExpr(value, info)
    }
    '{ Fragment(IArray(${ Varargs(r.parts.map(Expr(_))) }*), IArray(${ Varargs(paramExprs) }*)) }

  def withRoots[T: Type](build: (Int => Term) => Expr[T]): Expr[T] =
    if liftedRoots.isEmpty then build(_ => failNoPos("internal error: no lifted value"))
    else
      val syms = liftedRoots.toList.zipWithIndex.map { (r, i) =>
        Symbol.newVal(Symbol.spliceOwner, s"sqlitescala$$arg$i", r.tpe.widen, Flags.EmptyFlags, Symbol.noSymbol)
      }
      val defs = liftedRoots.toList.zip(syms).map((r, s) => ValDef(s, Some(r.changeOwner(s))))
      val body = build(i => Ref(syms(i)))
      Block(defs, body.asTerm).asExprOf[T]

  // ---------------------------------------------------------------------------------------------
  // db { ... }

  def compileDb(bodyExpr: Expr[Any]): Expr[Sql[?]] =
    val body = bodyExpr.asTerm
    collectLocals(body)
    def returning(sql: SExpr, shape: Shape, tpe: TypeRepr, optional: Boolean): Expr[Sql[?]] =
      val r = render(sql)
      normalize(tpe).asType match
        case '[a] =>
          if optional then
            withRoots[Sql[Option[a]]](roots =>
              '{ Sql.Optional[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](shape, body) }) }
            )
          else
            withRoots[Sql[a]](roots => '{ Sql.Unique[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](shape, body) }) })
    topLevel(body, Map.empty) match
      case Top.Rows(sel) =>
        val r = renderTopSql(sel, body)
        queryElem(body.tpe).asType match
          case '[a] =>
            withRoots[Sql[List[a]]](roots =>
              '{ Sql.Many[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](sel.shape, body) }) }
            )
      case Top.One(sel, optional) =>
        val r = renderTopSql(sel, body)
        val tpe = if optional then optionArg(body.tpe).getOrElse(body.tpe) else body.tpe
        val shape =
          if optional then
            sel.shape match
              case Scalar(e, info) => Scalar(e, info.nonNull)
              case other => other
          else sel.shape
        normalize(tpe).asType match
          case '[a] =>
            if optional then
              withRoots[Sql[Option[a]]](roots =>
                '{ Sql.Optional[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](shape, body) }) }
              )
            else
              withRoots[Sql[a]](roots =>
                '{ Sql.Unique[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](shape, body) }) }
              )
      case Top.Count(sql) =>
        val r = render(sql)
        withRoots[Sql[Int]](roots => '{ Sql.Count(${ fragmentExpr(r, roots) }) })
      case Top.Returning(sql, shape, optional) => returning(sql, shape, body.tpe, optional)
      case Top.ReturningMany(sql, shape) =>
        val r = render(sql)
        val elem = normalize(body.tpe).baseType(TypeRepr.of[List[?]].typeSymbol).typeArgs.head
        elem.asType match
          case '[a] =>
            withRoots[Sql[List[a]]](roots =>
              '{ Sql.Many[a](${ fragmentExpr(r, roots) }, ${ codecExpr[a](shape, body) }) }
            )

  // ---------------------------------------------------------------------------------------------
  // tableDef[A]

  def tableDefExpr[A: Type]: Expr[TableDef[A]] =
    val meta = tableMeta(TypeRepr.of[A], TypeTree.of[Any])
    val cols = meta.columns.map { c =>
      '{
        ColumnDef(
          ${ Expr(c.name) },
          ${ kindExpr(c.info.kind) },
          ${ Expr(c.info.nullable) },
          ${ Expr(c.primaryKey) },
          ${ Expr(c.unique) },
          ${ Expr(c.generated) }
        )
      }
    }
    '{ TableDef[A](${ Expr(meta.name) }, List(${ Varargs(cols) }*)) }

  // ---------------------------------------------------------------------------------------------
  // Names

  /** The name of the `val` the macro is assigned to, in snake_case. */
  private def nameFromOwner(what: String, at: Tree): String =
    var s = Symbol.spliceOwner
    // Only names are read: the type of the enclosing val is being inferred, so its flags and
    // info can not be accessed without a cyclic reference.
    while !s.isNoSymbol && (s.name.contains("$") || s.name == "macro" || s.name.startsWith("<")) do
      s = s.maybeOwner
    if s.isNoSymbol || s.isClassDef || s.isPackageDef then
      fail(s"Can not infer the name of the $what: define it as `val name = ...` or give the name explicitly", at)
    snakeCase(s.name)

  private def literalName(name: Expr[String], what: String): String =
    stripTyped(name.asTerm) match
      case Literal(StringConstant(n)) => n
      case other => fail(s"The name of a $what must be a literal", other)

  private def literalBoolean(b: Expr[Boolean]): Boolean =
    stripTyped(b.asTerm) match
      case Literal(BooleanConstant(v)) => v
      // The default value of the parameter.
      case CallOf(c) if c.name.contains("$default$") => false
      case other => fail("deterministic must be a literal true or false", other)

  /** `tpe` refined with `type Name = name`, so that `f.call(...)` finds the SQL name in the type. */
  private def refinedWithName(tpe: TypeRepr, name: String): TypeRepr =
    val nameType = ConstantType(StringConstant(name))
    Refinement(tpe, "Name", TypeBounds(nameType, nameType))

  // ---------------------------------------------------------------------------------------------
  // sqlFunction / sqlAggregate

  private def decoderExpr(info: ScalarInfo, name: String, index: Int): Expr[Any => Any] =
    '{ (raw: Any) =>
      FunctionRuntime.decodeArg(
        raw,
        ${ kindExpr(info.kind) },
        ${ Expr(info.nullable) },
        ${ fromDbExpr(info) },
        ${ Expr(name) },
        ${ Expr(index) }
      )
    }

  private def encoderExpr(info: ScalarInfo): Expr[Any => Any] =
    '{ (v: Any) =>
      FunctionRuntime.encodeResult(v, ${ kindExpr(info.kind) }, ${ Expr(info.nullable) }, ${ toDbExpr(info) })
    }

  def compileSqlFunction(f: Expr[Any], nameExpr: Expr[String], det: Expr[Boolean]): Expr[ScalarFunction] =
    val term = f.asTerm
    val explicit = literalName(nameExpr, "SQL function")
    val name = if explicit.nonEmpty then explicit else nameFromOwner("SQL function", term)
    val deterministic = literalBoolean(det)
    val fnType = normalize(term.tpe)
    val arity = (0 to 8).find(n => fnType.typeSymbol == defn.FunctionClass(n)).getOrElse(
      fail("sqlFunction needs a function with at most 8 parameters, like (s: String) => ...", term)
    )
    val argTypes = fnType.typeArgs.init.map(normalize)
    val resultType = normalize(fnType.typeArgs.last)
    val argInfos = argTypes.map(t => scalarInfoOrFail(t, term))
    val resultInfo = scalarInfoOrFail(resultType, term)
    val decoders = argInfos.zipWithIndex.map((info, i) => decoderExpr(info, name, i))
    val cls = Symbol.requiredClass(s"sqlitescala.ScalarFunction$arity")
    val typeArgs = argTypes :+ resultType
    val applied = cls.typeRef.appliedTo(typeArgs)
    (fnType.asType, refinedWithName(applied, name).asType) match
      case ('[ft], '[rt]) =>
        '{
          val fn: ft = $f.asInstanceOf[ft]
          ${
            New(Inferred(applied))
              .select(cls.primaryConstructor)
              .appliedToTypes(typeArgs)
              .appliedToArgs(List(
                Expr(name).asTerm,
                Expr(deterministic).asTerm,
                '{ fn }.asTerm,
                '{ FunctionRuntime.scalar(fn, IArray(${ Varargs(decoders) }*), ${ encoderExpr(resultInfo) }) }.asTerm
              ))
              .asExpr
          }.asInstanceOf[rt]
        }.asExprOf[ScalarFunction]
      case _ => fail("internal error: unexpected function type", term)

  def compileAggregate[S: Type, A: Type, R: Type](
      init: Expr[S],
      step: Expr[(S, A) => S],
      finish: Expr[S => R],
      nameExpr: Expr[String],
      det: Expr[Boolean]
  ): Expr[AggregateFunction] =
    val at = step.asTerm
    val explicit = literalName(nameExpr, "SQL aggregate")
    val name = if explicit.nonEmpty then explicit else nameFromOwner("SQL aggregate", at)
    val deterministic = literalBoolean(det)
    val argType = normalize(TypeRepr.of[A])
    val tuple = isTupleType(argType)
    val elemTypes = if tuple then tupleElems(argType) else List(argType)
    if elemTypes.isEmpty || elemTypes.size > 8 then fail("An aggregate takes between 1 and 8 arguments", at)
    val decoders = elemTypes.zipWithIndex.map((t, i) => decoderExpr(scalarInfoOrFail(t, at), name, i))
    val resultInfo = scalarInfoOrFail(TypeRepr.of[R], at)
    val start = '{
      FunctionRuntime.aggregation(
        () => $init,
        $step.asInstanceOf[(Any, Any) => Any],
        $finish.asInstanceOf[Any => Any],
        IArray(${ Varargs(decoders) }*),
        ${ Expr(tuple) },
        ${ encoderExpr(resultInfo) }
      )
    }
    refinedWithName(TypeRepr.of[UserAggregate[A, R]], name).asType match
      case '[rt] =>
        '{
          new UserAggregate[A, R](${ Expr(name) }, ${ Expr(deterministic) }, ${ Expr(elemTypes.size) }, $start)
            .asInstanceOf[rt]
        }.asExprOf[AggregateFunction]

  // ---------------------------------------------------------------------------------------------
  // trigger

  def compileTrigger[A: Type, N: Type](bodyExpr: Expr[Any], eventExpr: Expr[String], columnsExpr: Expr[Any])
      : Expr[Trigger] =
    val body = bodyExpr.asTerm
    val meta = tableMeta(TypeRepr.of[A], body)
    val name = TypeRepr.of[N].dealias match
      case ConstantType(StringConstant(n)) if n.nonEmpty => n
      case _ => nameFromOwner("trigger", body)
    val event = literalName(eventExpr, "trigger event")
    collectLocals(body)
    val rows = if event.endsWith("UPDATE") then List("OLD", "NEW")
    else if event.endsWith("INSERT") then List("NEW")
    else List("OLD")
    val (syms, lambdaBody) = lambda(body, rows.size)
    localSymbols ++= syms
    val env: Env = syms.zip(rows).map((s, r) => s -> Binding.Value(tableShape(meta, r))).toMap
    val columns = stripTyped(columnsExpr.asTerm) match
      case Literal(UnitConstant()) => Nil
      case cols => triggerColumns(meta, cols, Map.empty)
    val (when, stmts) = triggerBody(lambdaBody, env)
    if stmts.isEmpty then fail("A trigger needs at least one statement", body)
    val of = if columns.isEmpty then "" else columns.map(SqlIdent.quote).mkString(" OF ", ", ", "")
    val whenSql = when.map(w => sx(" WHEN ", w)).getOrElse(Text(""))
    val ddl = sx(
      s"CREATE TRIGGER ${SqlIdent.quote(name)} $event$of ON ${meta.quoted} FOR EACH ROW",
      whenSql,
      " BEGIN\n",
      Cat(stmts.map(s => sx("  ", s, ";\n"))),
      "END"
    )
    val rendered = render(ddl)
    if rendered.params.isEmpty then '{ Trigger(${ Expr(name) }, ${ Expr(meta.name) }, ${ Expr(rendered.parts.head) }) }
    else
      withRoots[Trigger](roots =>
        '{ Trigger(${ Expr(name) }, ${ Expr(meta.name) }, ${ fragmentExpr(rendered, roots) }.inlined) }
      )
