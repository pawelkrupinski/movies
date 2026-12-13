package quality

import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.transversers.XtensionCollectionLikeUI

/**
 * THE HAND-PARSED JSON (the owner, 2026-12-13: "I want all json to be mapped to classes and then used"; CLAUDE.md, "JSON is
 * decoded into classes"): JSON read by hand -- walked field by field, matched on its node types -- instead of decoded
 * into a case class by play-json and used as that value. Read from a source's scalameta tree (no types: by the syntax),
 * per source, each instance one finding:
 *
 *  - a LOOKUP: `js \ "x"`, `js \\ "x"`, `js \ 0` (and the method form `js.\("x")`), each operator once -- unless its
 *    path is rooted at `__` or `JsPath`: `(__ \ "x").read[Int]` builds a `Reads`, the mapping itself;
 *  - a NODE MATCH: a pattern `JsObject(...)`, `JsArray(...)`, `JsString(...)`, `JsNumber(...)`, `JsBoolean(...)`, or a
 *    typed pattern `x: JsObject` (and the other four, `JsValue`), outside a `Reads` (below);
 *  - a RAW DECODE: `.as[T]`, `.asOpt[T]`, `.validate[T]`, `.validateOpt[T]` whose `T` names a raw node type (`JsValue`,
 *    `JsObject`, `JsArray`, `JsString`, `JsNumber`, `JsBoolean`, `JsLookupResult`, also inside `Seq[...]` / `Map[...]`),
 *    outside a `Reads`: the way into a `.fields` / `.value` walk, counted here because `.fields` and `.value` themselves
 *    are not JSON by their syntax (an opaque id's `.value`, a log line's `fields`);
 *  - a PARSE: `Json.parse(...)` not decoded at once (`Json.parse(s).as[Foo]` / `.asOpt` / `.validate` into a non-node type).
 *
 * INSIDE A `Reads` -- an argument of `Reads(...)`, `Reads[T](...)`, `Reads.xxx(...)`, `Format(...)`, `OFormat(...)`, an
 * anonymous `new Reads[T] { ... }` / `Format` / `OFormat`, or a `def reads` -- a node match or raw decode is a lenient
 * scalar `Reads` (a number sent as a string) and does not count; a lookup there still counts (use `(__ \ "x")`).
 * Writes (`Json.obj`, `JsObject(...)` built) are out of scope: only reading is measured.
 */
object HandJson {

  private val Lookups   = Set("\\", "\\\\")
  private val PathRoots = Set("__", "JsPath")
  private val NodeTypes = Set("JsValue", "JsObject", "JsArray", "JsString", "JsNumber", "JsBoolean", "JsLookupResult")
  private val NodeExtractors = Set("JsObject", "JsArray", "JsString", "JsNumber", "JsBoolean")
  private val Decodes   = Set("as", "asOpt", "validate", "validateOpt")
  private val ReadsTypes = Set("Reads", "Format", "OFormat")

  /** Every hand-parsed JSON instance of a source, in source order. */
  def of(tree: Tree): Seq[Safety.Finding] = tree.collect {
    case op: Term.ApplyInfix if Lookups(op.op.value) && !rooted(op.lhs) => found(op, s"lookup ${op.op.value}")
    case a: Term.Apply if lookupCall(a)                                  => found(a, "lookup \\")
    case p: Pat.Extract if NodeExtractors(simple(p.fun)) && !inReads(p) => found(p, s"node match ${simple(p.fun)}")
    case p: Pat.Typed if NodeTypes(typeName(p.rhs)) && !inReads(p)      => found(p, s"node match ${typeName(p.rhs)}")
    case t: Term.ApplyType if rawDecode(t) && !inReads(t)                => found(t, s"raw decode ${t.syntax.take(60)}")
    case a: Term.Apply if parse(a) && !decodedAtOnce(a)                  => found(a, "parse kept as a JsValue")
  }.flatten.sortBy(_.line)

  /** The `hand-json` rows: limit 0, and a source's count. */
  def rows(handJson: Map[String, Seq[Safety.Finding]]): Seq[String] = SafetyRows.perSource("hand-json", handJson)

  /** One line an instance: why its row counts (scripts/ratchet-explain). */
  def explained(handJson: Map[String, Seq[Safety.Finding]]): Seq[String] = SafetyRows.perSourceExplained("hand-json", handJson)

  private def found(at: Tree, what: String): Seq[Safety.Finding] = Seq(Safety.Finding(at.pos.startLine + 1, what))

  /** Whether a lookup's left side is a path built from `__` / `JsPath` (a `Reads`' path, never a value's field). */
  private def rooted(lhs: Term): Boolean = lhs match {
    case Term.Name(name)                         => PathRoots(name)
    case op: Term.ApplyInfix if Lookups(op.op.value) => rooted(op.lhs)
    case a: Term.Apply                           => lookupCallOn(a).exists(rooted)
    case _                                       => false
  }

  private def lookupCallOn(a: Term.Apply): Option[Term] = a.fun match {
    case s: Term.Select if Lookups(s.name.value) => Some(s.qual)
    case _                                       => None
  }

  private def lookupCall(a: Term.Apply): Boolean = lookupCallOn(a).exists(!rooted(_))

  private def simple(t: Tree): String = t match {
    case Term.Name(name)                 => name
    case Term.Select(_, Term.Name(name)) => name
    case Type.Name(name)                 => name
    case Type.Select(_, Type.Name(name)) => name
    case _                               => ""
  }

  private def typeName(t: Type): String = simple(t)

  /** Whether a type names a raw node type, itself or as a type argument (`Seq[JsValue]`, `Map[String, JsValue]`). */
  private def rawType(t: Type): Boolean = NodeTypes(typeName(t)) || (t match {
    case a: Type.Apply => a.argClause.values.exists(rawType)
    case _             => false
  })

  private def rawDecode(t: Term.ApplyType): Boolean = t.fun match {
    case s: Term.Select if Decodes(s.name.value) => t.targClause.values.exists(rawType)
    case _                                       => false
  }

  private def parse(a: Term.Apply): Boolean = a.fun match {
    case Term.Select(Term.Name("Json"), Term.Name("parse")) => true
    case _                                                   => false
  }

  /** `Json.parse(s).as[Foo]`: the parse's parent selects a decode, applied to a non-node type. */
  private def decodedAtOnce(a: Term.Apply): Boolean = a.parent.exists {
    case s: Term.Select if (s.qual eq a) && Decodes(s.name.value) => s.parent.exists {
      case t: Term.ApplyType => !t.targClause.values.exists(rawType)
      case _                 => false
    }
    case _ => false
  }

  /** Whether a tree lies in a `Reads` (or `Format`) being defined: see the object's comment. */
  private def inReads(t: Tree): Boolean = Iterator.iterate(t.parent)(_.flatMap(_.parent)).takeWhile(_.nonEmpty).flatten.exists {
    case a: Term.Apply      => readsFun(a.fun)
    case n: Term.NewAnonymous => n.templ.inits.exists(i => ReadsTypes(readsTypeName(i.tpe)))
    case d: Defn.Def        => d.name.value == "reads"
    case _                  => false
  }

  private def readsFun(fun: Term): Boolean = fun match {
    case Term.Name(name)                         => ReadsTypes(name)
    case t: Term.ApplyType                       => readsFun(t.fun)
    case Term.Select(Term.Name(name), _)         => ReadsTypes(name)
    case _                                       => false
  }

  private def readsTypeName(t: Type): String = t match {
    case a: Type.Apply => typeName(a.tpe)
    case other         => typeName(other)
  }
}
