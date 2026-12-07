package sqlitescala.internal

import sqlitescala.*

/** DML statements, top-level `db` statements and trigger bodies. */
private[sqlitescala] trait Statements extends Translate:
  import q.reflect.*
  import SExpr.*
  import Shape.*

  // ---------------------------------------------------------------------------------------------
  // DML

  /** A statement. `returning` is the shape of its RETURNING clause; `many` when it returns one row per affected row,
    * `optional` when the single row may be missing (ON CONFLICT DO NOTHING).
    */
  final case class Dml(sql: SExpr, returning: Option[Shape], optional: Boolean, many: Boolean)

  private def isTableType(t: TypeRepr): Boolean = normalize(t) <:< TypeRepr.of[Table[?]]
  private def isInsertType(t: TypeRepr): Boolean = normalize(t) <:< TypeRepr.of[Insert[?]]
  private def isMutationType(t: TypeRepr): Boolean = normalize(t) <:< TypeRepr.of[Mutation[?]]

  private final case class InsertParts(
      meta: TableMeta,
      row: Shape,
      partial: Boolean,
      conflict: Option[SExpr]
  )

  private def insertParts(t: Term, env: Env): InsertParts = stripTyped(t) match
    case Inlined(_, bindings, e) => insertParts(e, bindDefinitions(bindings, env))
    case CallOf(c) if c.name == "onConflictIgnore" =>
      val p = insertParts(c.recv.get, env)
      if p.conflict.isDefined then fail("Only one onConflict clause is allowed", t)
      p.copy(conflict = Some(Text(" ON CONFLICT DO NOTHING")))
    case CallOf(c) if c.name == "onConflictUpdate" =>
      val p = insertParts(c.recv.get, env)
      if p.conflict.isDefined then fail("Only one onConflict clause is allowed", t)
      val current = targetShape(p.meta)
      val target = columnsOf(p.meta, applyLambda(c.argss.head.head, List(current), env), "onConflictUpdate", t)
      val excluded = tableShape(p.meta, "excluded")
      val fields = applyLambda(c.argss(1).head, List(current, excluded), env) match
        case Row(_, fs) => fs
        case other =>
          fail(
            s"onConflictUpdate must return a named tuple, like (cur, row) => (field = value); found ${shapeDesc(other)}",
            t
          )
      val sets = namedColumns(p.meta, fields, "onConflictUpdate", t).map { (col, f) =>
        sx(SqlIdent.quote(col.name), " = ", scalar(f._2, t)._1)
      }
      val clause = sx(
        " ON CONFLICT (",
        target.map(c => SqlIdent.quote(c.name)).mkString(", "),
        ") DO UPDATE SET ",
        commaSep(sets)
      )
      p.copy(conflict = Some(clause))
    case CallOf(c) if (c.name == "insert" || c.name == "insertPartial") && c.recv.exists(r => isTableType(r.tpe)) =>
      val meta = plainTable(c.recv.get, env)
      InsertParts(meta, te(c.argss.head.head, env), c.name == "insertPartial", None)
    case other => fail(s"Unsupported insert: ${show(other)}", other)

  /** The columns of `meta` selected by `shape` (a field or a tuple of fields of the row). */
  private def columnsOf(meta: TableMeta, shape: Shape, op: String, at: Tree): List[ColMeta] =
    val byExpr = flatten(targetShape(meta), at).map(c => render(c._1).text).zip(meta.columns).toMap
    flatten(shape, at).map((e, _) =>
      byExpr.getOrElse(render(e).text, fail(s"$op needs fields of the row, like _.id or r => (r.a, r.b)", at))
    )

  /** The INSERT statement; `guard`, when present, inserts only when it holds (INSERT ... SELECT ... WHERE). */
  private def renderInsert(p: InsertParts, guard: List[SExpr], at: Tree): SExpr =
    val fields = p.row match
      case Row(_, fs) => fs
      case other => fail(s"insert needs a ${p.meta.tpe.show} value, found ${shapeDesc(other)}", at)
    val cols =
      if p.partial then namedColumns(p.meta, fields, "insertPartial", at)
      else p.meta.columns.zip(fields).filterNot(_._1.generated)
    val names = cols.map(c => Text(SqlIdent.quote(c._1.name)))
    val values = cols.map((_, f) => scalar(f._2, at)._1)
    val source =
      if guard.isEmpty then sx(") VALUES (", commaSep(values), ")")
      else sx(") SELECT ", commaSep(values), " WHERE ", and(guard))
    sx(s"INSERT INTO ${p.meta.quoted} (", commaSep(names), source, p.conflict.getOrElse(Text("")))

  /** Matches the fields of a named tuple to the columns of `meta`, by field name. */
  private def namedColumns(
      meta: TableMeta,
      fields: List[(String, Shape)],
      op: String,
      at: Tree
  ): List[(ColMeta, (String, Shape))] =
    if fields.isEmpty then fail(s"$op needs at least one field", at)
    fields.map { (name, shape) =>
      meta.columns.find(_.field == name) match
        case None =>
          fail(
            s"$op: ${meta.name} has no field '$name' (fields: ${meta.columns.map(_.field).mkString(", ")}). Use a named tuple like (field = value)",
            at
          )
        case Some(col) =>
          shape match
            case Scalar(_, info) if info.kind != col.info.kind =>
              fail(
                s"$op: field '$name' has type ${info.scalaType.show} but column ${col.name} stores ${col.info.scalaType.show}",
                at
              )
            case Scalar(_, info) if info.nullable && !col.info.nullable =>
              fail(s"$op: field '$name' is optional but column ${col.name} is NOT NULL", at)
            case _ => ()
          col -> (name, shape)
    }

  private def tableTarget(s: SelectQ, op: String, at: Tree): TableMeta = s.from match
    case List(From.Tbl(meta, alias)) if s.isSimple && !s.pendingGroup && s.orderBy.isEmpty =>
      val expected = flatten(tableShape(meta, alias), at).map(c => render(c._1).text)
      val actual = flatten(s.shape, at).map(c => render(c._1).text)
      if expected != actual then fail(s"$op works on table rows: call it before map", at)
      meta
    case _ =>
      fail(
        s"$op works on a table filtered with filter/withFilter (no joins, sortBy, take, drop, distinct or groupBy)",
        at
      )

  /** The table query `t` translated with the table name as alias, as UPDATE and DELETE need. */
  private def targetQuery(t: Term, env: Env): SelectQ =
    targetAlias = true
    try tq(t, env)
    finally targetAlias = false

  /** UPDATE or DELETE: the statement and the table it modifies. `guard` conditions are added to its WHERE. */
  private def mutation(t: Term, env: Env, guard: List[SExpr]): Option[(SExpr, TableMeta)] = stripTyped(t) match
    case Inlined(_, bindings, e) => mutation(e, bindDefinitions(bindings, env), guard)
    case CallOf(c) if c.name == "update" && c.recv.exists(r => isQueryType(r.tpe)) && isDslSymbol(c.sym) =>
      val s = targetQuery(c.recv.get, env)
      val meta = tableTarget(s, "update", t)
      val updated = applyLambda(c.argss.head.head, List(s.shape), env)
      val newFields = updated match
        case Row(_, fs) => fs
        case other =>
          fail(s"update must return a ${meta.tpe.show}, for example row => row.copy(...); found ${shapeDesc(other)}", t)
      val sets = meta.columns.zip(newFields).flatMap { (c, f) =>
        val e = scalar(f._2, t)._1
        if render(e).text == s"${meta.quoted}.${SqlIdent.quote(c.name)}" then Nil
        else List(sx(SqlIdent.quote(c.name), " = ", e))
      }
      val setClause =
        if sets.isEmpty then
          List(Text(s"${SqlIdent.quote(meta.columns.head.name)} = ${SqlIdent.quote(meta.columns.head.name)}"))
        else sets
      Some((sx(s"UPDATE ${meta.quoted} SET ", commaSep(setClause), where(s.where ++ guard)), meta))
    case CallOf(c) if c.name == "set" && c.recv.exists(r => isQueryType(r.tpe)) && isDslSymbol(c.sym) =>
      val s = targetQuery(c.recv.get, env)
      val meta = tableTarget(s, "set", t)
      val fields = applyLambda(c.argss.head.head, List(s.shape), env) match
        case Row(_, fs) => fs
        case other => fail(s"set must return a named tuple, like row => (field = value); found ${shapeDesc(other)}", t)
      val sets = namedColumns(meta, fields, "set", t).map { (col, f) =>
        sx(SqlIdent.quote(col.name), " = ", scalar(f._2, t)._1)
      }
      Some((sx(s"UPDATE ${meta.quoted} SET ", commaSep(sets), where(s.where ++ guard)), meta))
    case CallOf(c) if c.name == "delete" && c.recv.exists(r => isQueryType(r.tpe)) && isDslSymbol(c.sym) =>
      val s = targetQuery(c.recv.get, env)
      val meta = tableTarget(s, "delete", t)
      Some((sx(s"DELETE FROM ${meta.quoted}", where(s.where ++ guard)), meta))
    case _ => None

  private def where(conds: List[SExpr]): SExpr = if conds.isEmpty then Text("") else sx(" WHERE ", and(conds))

  private def returningClause(shape: Shape, at: Tree): SExpr =
    val cols = flatten(shape, at).map(_._1)
    sx(" RETURNING ", commaSep(cols.zipWithIndex.map((e, i) => sx(e, s" AS c${i + 1}"))))

  /** Recognizes insert, update, set, delete (optionally with returning). */
  def dml(t: Term, env: Env): Option[Dml] = stripTyped(t) match
    case _ if expandInline(t, env).isDefined =>
      withInline(t, env)(dml).flatten
    case Inlined(_, bindings, e) => dml(e, bindDefinitions(bindings, env))
    case Block(stats, e) if stats.forall(isDefinition) && dmlLike(e) => dml(e, bindDefinitions(stats, env))
    case CallOf(c) if c.name == "returning" && c.recv.exists(r => isInsertType(r.tpe)) =>
      val p = insertParts(c.recv.get, env)
      val shape = applyLambda(c.argss.head.head, List(targetShape(p.meta)), env)
      val ignore = p.conflict.exists(e => render(e).text == " ON CONFLICT DO NOTHING")
      Some(Dml(sx(renderInsert(p, Nil, t), returningClause(shape, t)), Some(shape), ignore, many = false))
    case CallOf(c) if c.name == "returning" && c.recv.exists(r => isMutationType(r.tpe)) =>
      mutation(c.recv.get, env, Nil).map { (sql, meta) =>
        val shape = applyLambda(c.argss.head.head, List(targetShape(meta)), env)
        Dml(sx(sql, returningClause(shape, t)), Some(shape), optional = false, many = true)
      }
    case _ if isInsertType(t.tpe) && dmlLike(t) =>
      Some(Dml(renderInsert(insertParts(t, env), Nil, t), None, false, false))
    case _ => mutation(t, env, Nil).map((sql, _) => Dml(sql, None, false, false))

  private def dmlLike(t: Term): Boolean = stripTyped(t) match
    case CallOf(c) =>
      Set("returning", "insert", "insertPartial", "onConflictIgnore", "onConflictUpdate", "update", "set", "delete")
        .contains(c.name) && isDslSymbol(c.sym)
    case _ => false

  def isDefinition(t: Tree): Boolean = t match
    case _: Definition => true
    case _ => false

  // ---------------------------------------------------------------------------------------------
  // Top-level db { ... }

  enum Top:
    case Rows(sel: SelectQ)
    case One(sel: SelectQ, optional: Boolean)
    case Count(sql: SExpr)
    case Returning(sql: SExpr, shape: Shape, optional: Boolean)
    case ReturningMany(sql: SExpr, shape: Shape)

  def topLevel(t: Term, env: Env): Top =
    dml(t, env) match
      case Some(Dml(sql, None, _, _)) => Top.Count(sql)
      case Some(Dml(sql, Some(s), _, true)) => Top.ReturningMany(sql, s)
      case Some(Dml(sql, Some(s), opt, false)) => Top.Returning(sql, s, opt)
      case None =>
        stripTyped(t) match
          case Inlined(_, bindings, e) => topLevel(e, bindDefinitions(bindings, env))
          case Block(stats, e) =>
            if !stats.forall(isDefinition) then
              fail("db { ... } compiles to a single statement: run several statements one after the other", t)
            topLevel(e, bindDefinitions(stats, env))
          case _ if isQueryType(t.tpe) => Top.Rows(tq(t, env))
          case CallOf(c) if c.recv.exists(r => isQueryType(r.tpe)) && isDslSymbol(c.sym) && singleOps(c.name) =>
            val recv = c.recv.get
            val sel = c.name match
              case "head" | "headOption" => tq(recv, env)
              case _ => sortedForBy(recv, c, t, env)
            val limited = sel.copy(limit = Some(sel.limit.fold[SExpr](Text("1"))(l => sx("min(", l, ", 1)"))))
            Top.One(limited, optional = c.name.endsWith("Option"))
          case _ =>
            te(t, env) match
              case Scalar(SExpr.Sub(sel: SelectQ), info) if sel.from.nonEmpty =>
                sel.shape match
                  case Scalar(e, _) => Top.One(sel.copy(shape = Scalar(e, info)), optional = false)
                  case _ => Top.One(SelectQ(shape = Scalar(SExpr.Sub(sel), info)), optional = false)
              case s => Top.One(SelectQ(shape = s), optional = false)

  private val singleOps = Set("head", "headOption", "maxBy", "minBy", "maxByOption", "minByOption")

  // ---------------------------------------------------------------------------------------------
  // Triggers

  /** The `WHEN` condition (if any) and the statements of a trigger body. */
  def triggerBody(body: Term, env: Env): (Option[SExpr], List[SExpr]) =
    // Definitions before a single `if` without else: the `if` becomes the WHEN clause.
    def peel(t: Term, env: Env): (Term, Env) = t match
      case Inlined(_, bindings, e) if bindings.forall(isDefinition) => peel(e, bindDefinitions(bindings, env))
      case Typed(e, _) => peel(e, env)
      case Block(stats, e) if stats.forall(isDefinition) => peel(e, bindDefinitions(stats, env))
      case other => (other, env)
    peel(body, env) match
      case (If(c, a, Literal(UnitConstant())), env2) =>
        (Some(bool(c, env2)), triggerStatements(a, env2, Nil))
      case (other, env2) => (None, triggerStatements(other, env2, Nil))

  private def hasSubquery(e: SExpr): Boolean = e match
    case SExpr.Sub(_) => true
    case Cat(items) => items.exists(hasSubquery)
    case _ => false

  /** The statements of a trigger body; each runs only when the `guard` conditions hold. */
  def triggerStatements(t: Term, env: Env, guard: List[SExpr]): List[SExpr] = t match
    case Inlined(_, bindings, e) =>
      val (stmts, env2) = triggerSequence(bindings, env, guard)
      stmts ++ triggerStatements(e, env2, guard)
    case Typed(e, _) => triggerStatements(e, env, guard)
    case Block(stats, e) =>
      val (stmts, env2) = triggerSequence(stats, env, guard)
      stmts ++ triggerStatements(e, env2, guard)
    case Literal(UnitConstant()) => Nil
    case If(c, a, b) =>
      val cond = bool(c, env)
      if hasSubquery(cond) then
        fail(
          "Inside a trigger body, conditions can only read the rows of the event (old, new) and constants: each " +
            "statement re-evaluates them after the previous ones ran. To test other tables, make the `if` the whole " +
            "body: it becomes the WHEN clause of the trigger.",
          c
        )
      triggerStatements(a, env, guard :+ cond) ++ triggerStatements(b, env, guard :+ sx("(NOT ", cond, ")"))
    case _ if expandInline(t, env).isDefined =>
      withInline(t, env)((rhs, env2) => triggerStatements(rhs, env2, guard)).get
    case CallOf(c) if isDslSymbol(c.sym) && c.name == "abort" =>
      val msg = scalar(te(c.argss.head.head, env), c.argss.head.head)._1
      val text = render(msg)
      val constant = (text.params.isEmpty && text.parts.head.matches("(?s)'.*'")) ||
        (text.params.size == 1 && text.parts.forall(_.isEmpty))
      if !constant then
        fail(
          "abort needs a constant message (a literal, an inline val or a val of an object): SQLite's RAISE " +
            "only accepts a string literal",
          c.argss.head.head
        )
      List(sx("SELECT RAISE(ABORT, ", msg, ")", where(guard)))
    case CallOf(c) if c.name == "returning" && isDslSymbol(c.sym) =>
      fail("returning can not be used in a trigger", t)
    case _ if isInsertType(t.tpe) && dmlLike(t) => List(renderInsert(insertParts(t, env), guard, t))
    case _ if isMutationType(t.tpe) =>
      mutation(t, env, guard) match
        case Some((sql, _)) => List(sql)
        case None => fail(s"Unsupported statement in a trigger: ${show(t)}", t)
    case Match(_, _) => fail("Use if/else in trigger bodies: match is only supported in expressions", t)
    case _ =>
      fail(
        s"A trigger body can contain inserts, updates, deletes, abort(...), local vals and if/else: ${show(t)}",
        t
      )

  private def triggerSequence(stats: List[Tree], env: Env, guard: List[SExpr]): (List[SExpr], Env) =
    stats.foldLeft((List.empty[SExpr], env)) { case ((acc, e), stat) =>
      stat match
        case d: Definition => (acc, bindDefinitions(List(d), e))
        case term: Term => (acc ++ triggerStatements(term, e, guard), e)
        case other => fail(s"Unsupported statement in a trigger: ${show(other)}", other)
    }

  /** The column names selected by `columns` (a field or a tuple of fields of a row of `meta`). */
  def triggerColumns(meta: TableMeta, columns: Term, env: Env): List[String] =
    columnsOf(meta, applyLambda(columns, List(targetShape(meta)), env), "afterUpdateOf", columns).map(_.name)
