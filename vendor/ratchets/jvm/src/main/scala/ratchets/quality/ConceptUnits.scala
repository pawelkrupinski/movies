package ratchets.quality

import java.nio.charset.StandardCharsets
import java.nio.file.Paths
import java.security.MessageDigest
import scala.collection.mutable.ArrayBuffer
import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax

/** THE SCALA FRONT END of the concept measure (python/ratchets/concept_units.py documents a unit and its normalised shape; the
  * Python gate `concept_gate` groups the units): every method of a production Scala source as a concept unit, its shape read
  * from the scalameta tree (the Scala 3 dialect every measure here parses with).
  *
  * ratchets.quality.ConceptUnits --root <repository> --out <units.json> [<source relative to root>...]
  *
  * reads the sources named, or by default every production source ([[QualityReport.productionSources]]: each top-level module's
  * `src/main/scala`, the measure rules' excluded modules left out), and writes one JSON object:
  * `sources` (`{sha256, path}` for each source: the gate works out the production sources itself and refuses a file whose
  * sources differ from them or changed since), `unread` (each source that did not
  * parse or nested too deeply, with why: the gate's exit 2 naming it) and `units`, rows of the JS reader's shape
  * `{file, name, start, end, shape, lines, bound, literals, statements, logic}`. Exit 0 whatever was unread: the gate judges.
  *
  * As the Python and JS front ends read a unit:
  *
  *   - UNITS: every `def` with a body, and every `val` / `var` whose right side is a lambda (`x => ...`, `{ case ... }`, `_.f`),
  *     qualified by its owners (`Owner.method`, `outer.inner`). A nested def is a unit of its own and, inside its holder, part of
  *     its holder's shape; a lambda passed as an argument is part of its holder only. A class body's own statements (field
  *     initialisers, constructor code) are no unit: compiler-made case-class members (`copy`, `apply`, `equals`) have no source
  *     and are never read.
  *   - BOUND names are placeholders `$0`, `$1`, ... by first appearance: parameters (implicit and `using` ones too), `val` /
  *     `var` / pattern / for-comprehension / `case` binders, nested defs, classes and objects, type parameters. Free and member
  *     names stay as written: a ZIO or Quill DSL call (`ZIO.attempt`, `quote`, `query`, `lift`, `run`) is a global or a member
  *     and carries the concept.
  *   - LITERALS are their kind (`<str>` also for an interpolation's text parts, its prefix `s` / `sql` kept; `<num>`, `<bool>`,
  *     `<null>`, `<unit>`), their texts kept in `literals`.
  *   - LEFT OUT: imports and exports, modifiers and annotations, declared types (parameter, result and ascribed types), the
  *     unit's own name. KEPT types: a call's type arguments (`query[Client]`, `as[Reply]`: which table or decoding is the
  *     concept), a `new`'s class and a type pattern's type (`case e: Timeout`), as their names.
  *   - CANONICAL: named arguments by name, after the positional ones; the two operands of a lone `==` / `!=` / `eq` / `ne` /
  *     `===` / `=!=`. A for-comprehension is NOT desugared into its `flatMap` / `map` chain: the two forms of one concept are two
  *     shapes (a desugaring through `withFilter` and value definitions would guess at the compiler's).
  *   - STATEMENTS: an expression body counts 1, a block each of its statements, nested blocks theirs too, and each `case` arm and
  *     for-comprehension step one (an expression-oriented method is no one-line delegation when it decides or steps).
  *   - LOGIC: an `if`, a `match`, a `try`, a loop, a for-comprehension, a partial function, a unary operator or a symbolic infix
  *     operator other than `->` (a pair in a table of calls is no computation).
  */
object ConceptUnits {

  /** One unit, as the Python reader (concept_scala.py) reads it. */
  final case class ConceptUnit(
      file: String,
      name: String,
      start: Int,
      end: Int,
      shape: Seq[String],
      lines: Seq[Int],
      bound: Seq[String],
      literals: Seq[String],
      statements: Int,
      logic: Boolean)

  private val Usage = "ratchets.quality.ConceptUnits --root <repository> --out <units.json> [<source>...]"
  private val Symmetric = Set("==", "!=", "eq", "ne", "===", "=!=")
  private val NoComputation = Set("->", "→")

  def main(args: Array[String]): Unit = {
    val (flags, named) = split(args.toSeq)
    val options = QualityReport.options(flags.toArray, Seq("--root", "--out"), Usage)
    val started = System.nanoTime
    val root = Paths.get(options("--root"))
    val sources =
      if (named.isEmpty) QualityReport.productionSources(root, QualityReport.measureRules(root))
      else named.map(path => QualityReport.read(root, root.resolve(path)))
    val read = QualityReport.inParallel(sources)(source => source -> unitsOf(source.path, source.text))
    val units = read.flatMap(_._2.toOption.toSeq.flatten)
    val unread = read.collect { case (source, Left(why)) => source.path -> why }
    QualityReport.write(options("--out"), Seq(json(sources, unread, units)))
    println(
      s"concept units: ${units.size} units of ${sources.size} sources, ${unread.size} unread, " +
        s"${(System.nanoTime - started) / 1000000} ms")
    unread.foreach((path, why) => println(s"unread: $path: $why"))
  }

  /** The `--flag value` pairs, then the sources named after them. */
  private def split(args: Seq[String]): (Seq[String], Seq[String]) = {
    val flagged = args.grouped(2).takeWhile(_.headOption.exists(_.startsWith("--"))).toSeq.flatten
    (flagged, args.drop(flagged.size))
  }

  /** The units of one source, or why it could not be read (it does not parse, or nests past the stack). */
  def unitsOf(path: String, text: String): Either[String, Seq[ConceptUnit]] =
    try MethodMeasures.parse(path, text).map(source => collect(path, source, ""))
    catch { case _: StackOverflowError => Left(s"$path: nests too deeply to read") }

  private def collect(path: String, tree: Tree, prefix: String): Seq[ConceptUnit] = tree match {
    case d: Defn.Def =>
      val parameters = d.paramClauseGroups.flatMap(_.paramClauses).flatMap(_.values)
      unitOf(path, prefix + d.name.value, d, d.name, parameters, Seq(d.body)) +: collect(path, d.body, s"$prefix${d.name.value}.")
    case v: Defn.Val if lambdaOf(v.rhs).isDefined => valUnit(path, prefix, v, v.pats, v.rhs)
    case v: Defn.Var if lambdaOf(v.body).isDefined => valUnit(path, prefix, v, v.pats, v.body)
    case owner: (Defn.Class | Defn.Trait | Defn.Object | Defn.Enum) =>
      owner.children.flatMap(collect(path, _, s"$prefix${owner.name.value}."))
    case instance: Defn.Given =>
      val name = if (instance.name.value.nonEmpty) instance.name.value else "given"
      instance.children.flatMap(collect(path, _, s"$prefix$name."))
    case other => other.children.flatMap(collect(path, _, prefix))
  }

  /** A lambda's parameters and body (a partial function: its cases, no parameter); none when `rhs` is no lambda. */
  private def lambdaOf(rhs: Term): Option[(Seq[Term.Param], Tree)] = rhs match {
    case f: Term.Function           => Some((f.paramClause.values, f.body))
    case f: Term.ContextFunction    => Some((f.paramClause.values, f.body))
    case f: Term.AnonymousFunction  => Some((Nil, f.body))
    case f: Term.PartialFunction    => Some((Nil, f))
    case _                          => None
  }

  private def valUnit(path: String, prefix: String, holder: Defn, pats: Seq[Pat], rhs: Term): Seq[ConceptUnit] =
    (pats, lambdaOf(rhs)) match {
      case (Seq(Pat.Var(name)), Some((parameters, body))) =>
        unitOf(path, prefix + name.value, holder, name, parameters, Seq(body)) +: collect(path, rhs, s"$prefix${name.value}.")
      case _ => collect(path, rhs, prefix)
    }

  private def unitOf(path: String, qualified: String, holder: Tree, own: Name, parameters: Seq[Term.Param], body: Seq[Tree]) = {
    val shaper = new Shaper(boundNames(holder, own))
    parameters.foreach(p => shaper.name(p.name.value))
    parameters.flatMap(_.default).foreach(shaper.walk)
    body.foreach(shaper.walk)
    ConceptUnit(
      file = path,
      name = qualified,
      start = own.pos.startLine + 1,
      end = holder.pos.endLine + 1,
      shape = shaper.tokens.map(_._1).toSeq,
      lines = shaper.tokens.map(_._2).toSeq,
      bound = shaper.order.toSeq,
      literals = shaper.literals.toSeq,
      statements = body.map(statements).sum,
      logic = body.exists(holdsLogic)
    )
  }

  /** The names a unit binds anywhere in it: parameters, pattern and value binders, nested definitions, type parameters (not its
    * own name: a recursive call reads as written, as the Python front end reads one). */
  private def boundNames(holder: Tree, own: Name): Set[String] = {
    def names(tree: Tree): Seq[String] = (tree match {
      case p: Term.Param                                                   => Seq(p.name.value)
      case p: Type.Param                                                   => Seq(p.name.value)
      case p: Pat.Var                                                      => Seq(p.name.value)
      case d: Defn.Def if d.name ne own                                    => Seq(d.name.value)
      case d: (Defn.Class | Defn.Trait | Defn.Object | Defn.Enum)          => Seq(d.name.value)
      case _                                                               => Nil
    }) ++ tree.children.flatMap(names)
    names(holder).filter(_.nonEmpty).toSet
  }

  private def statements(tree: Tree): Int = {
    def nested(t: Tree): Int = (t match {
      case b: Term.Block                       => b.stats.size
      case _: Case | _: Enumerator.Generator   => 1
      case _                                   => 0
    }) + t.children.map(nested).sum
    (tree match { case _: Term.Block => 0; case _ => 1 }) + nested(tree)
  }

  private def holdsLogic(tree: Tree): Boolean = (tree match {
    case _: Term.If | _: Term.Match | _: Term.Try | _: Term.TryWithHandler | _: Term.While | _: Term.Do | _: Term.For |
        _: Term.ForYield | _: Term.PartialFunction | _: Term.ApplyUnary =>
      true
    case infix: Term.ApplyInfix => symbolic(infix.op.value) && !NoComputation(infix.op.value)
    case _                      => false
  }) || tree.children.exists(holdsLogic)

  private def symbolic(operator: String): Boolean = operator.forall(c => !c.isLetterOrDigit && c != '_')

  /** One unit's shape, walked once: the tokens with their lines, the bound names in order of appearance, the literal texts. */
  private final class Shaper(bound: Set[String]) {
    val order: ArrayBuffer[String] = ArrayBuffer.empty
    val literals: ArrayBuffer[String] = ArrayBuffer.empty
    val tokens: ArrayBuffer[(String, Int)] = ArrayBuffer.empty

    def name(text: String): String =
      if (!bound(text)) text
      else {
        if (!order.contains(text)) order += text
        "$" + order.indexOf(text)
      }

    private def emit(token: String, at: Tree): Unit = tokens += token -> (at.pos.startLine + 1)

    private def literal(lit: Lit): String = {
      literals += lit.syntax
      lit match {
        case _: Lit.String | _: Lit.Char | _: Lit.Symbol                                              => "<str>"
        case _: Lit.Boolean                                                                           => "<bool>"
        case _: Lit.Null                                                                              => "<null>"
        case _: Lit.Unit                                                                              => "<unit>"
        case _: Lit.Int | _: Lit.Long | _: Lit.Double | _: Lit.Float | _: Lit.Byte | _: Lit.Short     => "<num>"
        case _                                                                                        => "<lit>"
      }
    }

    /** A type kept as its names (a call's type argument, a `new`'s class, a type pattern's type), bound ones placeholders. */
    private def typeNames(tpe: Tree): Unit = tpe match {
      case n: Type.Name => emit(name(n.value), n)
      case other        => other.children.foreach(typeNames)
    }

    /** A node's shape with every bound name one placeholder: an order two renamed copies agree on. */
    private def anonymous(tree: Tree): String = {
      val shaper = new Shaper(bound)
      shaper.walk(tree)
      shaper.tokens.map((token, _) => if (token.startsWith("$")) "$" else token).mkString(" ")
    }

    private def argument(tree: Tree): Unit = tree match {
      case assign: Term.Assign =>
        assign.lhs match {
          case n: Term.Name =>
            emit("Term.Assign", assign)
            emit(s"${n.value}=", n)
            walk(assign.rhs)
          case _ => walk(assign)
        }
      case other => walk(other)
    }

    private def named(tree: Tree): Option[String] = tree match {
      case Term.Assign(n: Term.Name, _) => Some(n.value)
      case _                            => None
    }

    def walk(tree: Tree): Unit = tree match {
      // a literal first: scalameta's Lit is a Type too (a literal type), and a literal term is no declared type
      case lit: Lit                                                       => emit(literal(lit), lit)
      case _: Type | _: Mod | _: Import | _: Export | _: Type.ParamClause => ()
      case n: Term.Name                                                   => emit(name(n.value), n)
      case binder: Pat.Var                                                => emit(name(binder.name.value), binder)
      case other                                                          => structure(other)
    }

    /** A node whose parts are walked their own way: a member after its value, operands in a canonical order, kept types. */
    private def structure(tree: Tree): Unit = tree match {
      case select: Term.Select =>
        emit("Term.Select", select)
        walk(select.qual)
        emit("." + select.name.value, select.name)
      case infix: Term.ApplyInfix =>
        emit("Term.ApplyInfix", infix)
        val operands = Seq(infix.lhs) ++ infix.argClause.values
        val ordered = if (Symmetric(infix.op.value) && operands.size == 2) operands.sortBy(anonymous) else operands
        emit(infix.op.value, infix.op)
        ordered.foreach(walk)
      case apply: Term.ApplyType =>
        emit("Term.ApplyType", apply)
        walk(apply.fun)
        apply.targClause.values.foreach(typeNames)
      case init: Init =>
        emit("Init", init)
        typeNames(init.tpe)
        init.argClauses.foreach(walk)
      case typed: Pat.Typed =>
        emit("Pat.Typed", typed)
        walk(typed.lhs)
        typeNames(typed.rhs)
      case other => composite(other)
    }

    /** An interpolation, an argument list (named arguments by name), a clause wrapper (its children only), any other node. */
    private def composite(tree: Tree): Unit = tree match {
      case interpolation: Term.Interpolate =>
        emit("Term.Interpolate", interpolation)
        emit(interpolation.prefix.value, interpolation.prefix)
        interpolation.parts.zipAll(interpolation.args.map(Some(_)), Lit.String(""), None).foreach { (part, arg) =>
          emit(literal(part), part)
          arg.foreach(walk)
        }
      case clause: Term.ArgClause =>
        val (keywords, positional) = clause.values.partition(named(_).isDefined)
        (positional ++ keywords.sortBy(named(_).getOrElse(""))).foreach(argument)
      case wrapper: (Term.ParamClause | Member.ParamClauseGroup | Term.EnumeratorsBlock | Term.CasesBlock | Template.Body) =>
        wrapper.children.foreach(walk)
      case other =>
        emit(other.productPrefix, other)
        other.children.foreach(walk)
    }
  }

  /** A JSON string. */
  private def text(s: String): String = {
    val out = new StringBuilder("\"")
    s.foreach {
      case '"'          => out ++= "\\\""
      case '\\'         => out ++= "\\\\"
      case c if c < ' ' => out ++= f"\\u${c.toInt}%04x"
      case c            => out += c
    }
    out.append('"').toString
  }

  private def texts(values: Seq[String]): String = values.map(text).mkString("[", ",", "]")

  private def unitJson(u: ConceptUnit): String =
    s"""{"file":${text(u.file)},"name":${text(u.name)},"start":${u.start},"end":${u.end},"shape":${texts(u.shape)},""" +
      s""""lines":${u.lines.mkString("[", ",", "]")},"bound":${texts(u.bound)},"literals":${texts(u.literals)},""" +
      s""""statements":${u.statements},"logic":${u.logic}}"""

  private def json(sources: Seq[QualityReport.SourceFile], unread: Seq[(String, String)], units: Seq[ConceptUnit]) = {
    // the digest before the path: a path naming an `Api...` file just before a hex digest reads as a credential to gitleaks
    val digests = sources.map(s => s"""{"sha256":${text(sha256(s.text))},"path":${text(s.path)}}""").mkString("[", ",", "]")
    val whys = unread.map((path, why) => s"${text(path)}:${text(why)}").mkString("{", ",", "}")
    s"""{"sources":$digests,"unread":$whys,"units":${units.map(unitJson).mkString("[", ",", "]")}}"""
  }

  /** The SHA-256 of a source's UTF-8 bytes, hex: what the gate recomputes from the checkout. */
  def sha256(text: String): String =
    MessageDigest.getInstance("SHA-256").digest(text.getBytes(StandardCharsets.UTF_8)).map(b => f"${b & 0xff}%02x").mkString
}
