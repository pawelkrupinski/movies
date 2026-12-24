package ratchets.quality

import ratchets.config.Knowledge.JsonNames

import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.transversers.XtensionCollectionLikeUI

/** THE HAND-PARSED JSON (opt-in: a profile naming `json-lookup` rows, `play-json`; none, no rows): JSON read by hand --
  * walked field by field, matched on its node types -- instead of decoded into a case class and used as that value.
  * Read from a source's scalameta tree (no types: by the syntax), per source, each instance one finding; the names are
  * the profile's ([[JsonNames]], here with play-json's):
  *
  *   - a LOOKUP: `js \ "x"`, `js \\ "x"`, `js \ 0` (and the method form `js.\("x")`), each operator once -- unless its
  *     path is rooted at a path root (`__`, `JsPath`): `(__ \ "x").read[Int]` builds a decoder, the mapping itself;
  *   - a NODE MATCH: a pattern `JsObject(...)` (a node extractor), or a typed pattern `x: JsObject` (a node type), outside
  *     a decoder (below);
  *   - a RAW DECODE: a decode (`.as[T]`, `.asOpt[T]`, `.validate[T]`) whose `T` names a node type (also inside `Seq[...]` /
  *     `Map[...]`), outside a decoder: the way into a hand walk of the node;
  *   - a PARSE (`Json.parse(...)`) not decoded at once into a non-node type.
  *
  * INSIDE A DECODER -- an argument of `Reads(...)`, `Reads[T](...)`, `Reads.xxx(...)` (a decoder type), an anonymous
  * `new Reads[T] { ... }`, or a `def reads` (a decoder method) -- a node match or raw decode is a lenient scalar decoder (a
  * number sent as a string) and does not count; a lookup there still counts (use a path). Writing JSON is out of scope.
  */
object HandJson {

  /** Every hand-parsed JSON instance of a source, in source order; none when the names enable no measure. */
  def of(tree: Tree, names: JsonNames): Seq[Safety.Finding] =
    if (!names.enabled) Nil else new Reader(names).of(tree)

  /** The `hand-json` rows: limit 0, and a source's count; none when the measure is off. */
  def rows(handJson: Map[String, Seq[Safety.Finding]], names: JsonNames): Seq[String] =
    if (!names.enabled) Nil else SafetyRows.perSource("hand-json", handJson)

  /** One line an instance: why its row counts (bin/ratchet-explain). */
  def explained(handJson: Map[String, Seq[Safety.Finding]]): Seq[String] =
    SafetyRows.perSourceExplained("hand-json", handJson)

  final private class Reader(names: JsonNames) {

    def of(tree: Tree): Seq[Safety.Finding] = tree.collect(Function.unlift(finding)).sortBy(_.line)

    /** The finding a node is, one kind of hand-walked JSON per node kind. */
    private def finding(node: Tree): Option[Safety.Finding] = node match {
      case op: Term.ApplyInfix => infixLookup(op)
      case a: Term.Apply       => lookupFinding(a).orElse(parseFinding(a))
      case p: Pat.Extract      => nodeMatch(p, simple(p.fun), names.nodeExtractors)
      case p: Pat.Typed        => nodeMatch(p, simple(p.rhs), names.nodeTypes)
      case t: Term.ApplyType   => rawDecodeFinding(t)
      case _                   => None
    }

    private def found(at: Tree, what: String): Option[Safety.Finding] =
      Some(Safety.Finding(at.pos.startLine + 1, what))

    private def infixLookup(op: Term.ApplyInfix): Option[Safety.Finding] =
      if (names.lookups(op.op.value) && !rooted(op.lhs)) found(op, s"lookup ${op.op.value}") else None

    private def lookupFinding(a: Term.Apply): Option[Safety.Finding] =
      if (lookupCall(a)) found(a, "lookup \\") else None

    private def parseFinding(a: Term.Apply): Option[Safety.Finding] =
      if (parse(a) && !decodedAtOnce(a)) found(a, "parse kept as a node") else None

    /** A pattern whose `name` is one of the node `known` names, outside a decoder. */
    private def nodeMatch(pattern: Tree, name: String, known: String => Boolean): Option[Safety.Finding] =
      if (known(name) && !inDecoder(pattern)) found(pattern, s"node match $name") else None

    private def rawDecodeFinding(t: Term.ApplyType): Option[Safety.Finding] =
      if (rawDecode(t) && !inDecoder(t)) found(t, s"raw decode ${t.syntax.take(60)}") else None

    /** Whether a lookup's left side is a path built from a path root (a decoder's path, never a value's field). */
    private def rooted(lhs: Term): Boolean = lhs match {
      case Term.Name(name)                                 => names.pathRoots(name)
      case op: Term.ApplyInfix if names.lookups(op.op.value) => rooted(op.lhs)
      case a: Term.Apply                                   => lookupCallOn(a).exists(rooted)
      case _                                               => false
    }

    private def lookupCallOn(a: Term.Apply): Option[Term] = a.fun match {
      case s: Term.Select if names.lookups(s.name.value) => Some(s.qual)
      case _                                             => None
    }

    private def lookupCall(a: Term.Apply): Boolean = lookupCallOn(a).exists(!rooted(_))

    private def simple(t: Tree): String = t match {
      case Term.Name(name)                 => name
      case Term.Select(_, Term.Name(name)) => name
      case Type.Name(name)                 => name
      case Type.Select(_, Type.Name(name)) => name
      case _                               => ""
    }

    /** Whether a type names a node type, itself or as a type argument (`Seq[JsValue]`, `Map[String, JsValue]`). */
    private def rawType(t: Type): Boolean = names.nodeTypes(simple(t)) || (t match {
      case a: Type.Apply => a.argClause.values.exists(rawType)
      case _             => false
    })

    private def rawDecode(t: Term.ApplyType): Boolean = t.fun match {
      case s: Term.Select if names.decodes(s.name.value) => t.targClause.values.exists(rawType)
      case _                                             => false
    }

    private def parse(a: Term.Apply): Boolean = a.fun match {
      case Term.Select(Term.Name(owner), Term.Name(method)) => names.parses((owner, method))
      case _                                                => false
    }

    /** `Json.parse(s).as[Foo]`: the parse's parent selects a decode, applied to a non-node type. */
    private def decodedAtOnce(a: Term.Apply): Boolean = a.parent.exists {
      case s: Term.Select if (s.qual eq a) && names.decodes(s.name.value) =>
        s.parent.exists {
          case t: Term.ApplyType => !t.targClause.values.exists(rawType)
          case _                 => false
        }
      case _ => false
    }

    /** Whether a tree lies in a decoder being defined: see the object's comment. */
    private def inDecoder(t: Tree): Boolean =
      Iterator.iterate(t.parent)(_.flatMap(_.parent)).takeWhile(_.nonEmpty).flatten.exists {
        case a: Term.Apply        => decoderFun(a.fun)
        case n: Term.NewAnonymous => n.templ.inits.exists(i => names.decoderTypes(decoderTypeName(i.tpe)))
        case d: Defn.Def          => names.decoderMethods(d.name.value)
        case _                    => false
      }

    private def decoderFun(fun: Term): Boolean = fun match {
      case Term.Name(name)                 => names.decoderTypes(name)
      case t: Term.ApplyType               => decoderFun(t.fun)
      case Term.Select(Term.Name(name), _) => names.decoderTypes(name)
      case _                               => false
    }

    private def decoderTypeName(t: Type): String = t match {
      case a: Type.Apply => simple(a.tpe)
      case other         => simple(other)
    }
  }
}
