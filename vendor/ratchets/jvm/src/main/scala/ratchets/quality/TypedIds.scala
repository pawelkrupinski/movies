package ratchets.quality

import ratchets.config.MeasureRules
import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.transversers.XtensionCollectionLikeUI

/** THE STRING IDS (2026-12-10; ported from the earlier tool's TypedIds and corrected for a typed codebase, see "Not
  * counted"): a parameter or a field naming the id of a domain entity -- `walletId`, `transactionId`, `clientIds` --
  * whose declared type is a bare `String`, `Int` or `Long`, or a collection of one (`Seq`, `Set`, `List`, `Vector`,
  * `Option`, `Iterable`, `IndexedSeq`, a repeated `String*`), so a wallet id and a transaction id are silently
  * swappable. Read from a source's scalameta tree, per source:
  *
  *   - an ID NAME ends in `Id` or `Ids` after a lower-case letter or digit (`walletId`, `txIds`; `id`, `uuid` and
  *     `valid` do not), or is one of the measure rules' `id-name` rows (exact names, a slug that names an entity);
  *   - a PARAMETER is any typed one -- a def's or an abstract def's, a class constructor's, a lambda's -- except an
  *     `override` def's, whose signature is its supertype's, counted there;
  *   - a FIELD is a typed `val` or `var` (abstract or not), except an `override` one.
  *
  * Typed by the declaration only: `val walletId = row.id` names no type and does not count (its source does).
  *
  * NOT COUNTED (the shapes a hand-classified sample of 40 hits, 2026-12-10, showed are not a typing choice of the
  * code: each has a test pair in TypedIdsTest, the shape that must not count and its twin that must):
  *
  *   - a WIRE shape: a field of a case class sitting in an endpoints module, package or file, named `...View`,
  *     `...Request` or `...Response`, or given a derived circe, Tapir or PureConfig codec in its own source
  *     ([[serialised]]) -- the field is the wire's (or a JSON column's) text, and the types of the service behind it
  *     convert at the boundary.
  *   - a DATABASE ROW shape: a field of a case class named `...Row` or `...Record`, whose column types mirror the
  *     table.
  *   - a CONFIGURATION shape: a field of a case class named `...Config`, `...Settings` or `...Configuration`.
  *   - a PROCESS identity: `instanceId`, which instance holds a lease, not an entity's id.
  *
  * What stays counted is a service, repository or domain method and class taking an id as a bare string.
  */
object TypedIds {

  private val Bare = Set("String", "Int", "Long")
  private val Collections = Set("Seq", "Set", "List", "Vector", "Option", "Iterable", "IndexedSeq")
  private val IdSuffix = "[a-z][A-Za-z0-9]*[a-z0-9]Ids?".r

  /** Whether a parameter's or field's name names an entity's id. */
  def isIdName(name: String): Boolean = IdSuffix.matches(name)

  /** Whether a declared type is a bare String / Int / Long, or a collection (or repetition) of one. */
  def isBare(t: Type): Boolean = t match {
    case Type.Name(name)                          => Bare(name)
    case Type.Select(_, Type.Name(name))          => Bare(name)
    case Type.Repeated(inner)                     => isBare(inner)
    case Type.Apply.After_4_6_0(collection, args) =>
      args.values match {
        case List(one) => Collections(simpleName(collection)) && isBare(one)
        case _         => false
      }
    case _ => false
  }

  private def simpleName(t: Type): String = t match {
    case Type.Name(name)                 => name
    case Type.Select(_, Type.Name(name)) => name
    case _                               => ""
  }

  private val ShapeSuffixes = Seq("Row", "Record", "Config", "Settings", "Configuration", "View", "Request", "Response")

  /** Whether a case class is named for a shape that mirrors something outside the code: a database row (`...Row`,
    * `...Record`), a configuration (`...Config`, `...Settings`), a wire view, request or response.
    */
  def shapeName(name: String): Boolean = ShapeSuffixes.exists(name.endsWith)

  private val CodecTypes = Set("Codec", "Encoder", "Decoder", "Schema", "ConfigReader", "ConfigWriter")

  /** The classes the source gives a derived serialisation: `derives`, `deriveCodec[X]` and its siblings,
    * `Schema.derived[X]`, and a `Codec[X]`-like value or given whose body derives it. Their fields are text on the
    * wire, in a JSON column or in a configuration file.
    */
  def serialised(tree: Tree): Set[String] = {
    tree
      .collect {
        case c: Defn.Class if c.templ.derives.nonEmpty                               => Seq(c.name.value)
        case t: Term.ApplyType if applied(t.fun).exists(f => f.startsWith("derive")) =>
          t.targClause.values.flatMap(named)
        case v: Defn.Val        => derivedFor(v.decltpe, v).toSeq
        case d: Defn.Def        => derivedFor(d.decltpe, d).toSeq
        case g: Defn.GivenAlias => derivedFor(Some(g.decltpe), g).toSeq
      }
      .flatten
      .toSet
  }

  private def named(t: Type): Option[String] = t match {
    case Type.Name(n)                 => Some(n)
    case Type.Select(_, Type.Name(n)) => Some(n)
    case _                            => None
  }

  private def derivedFor(decltpe: Option[Type], whole: Tree): Option[String] = decltpe match {
    case Some(Type.Apply.After_4_6_0(wrapper, args))
        if named(wrapper).exists(CodecTypes) && whole.syntax.contains("deriv") =>
      args.values.headOption.flatMap(named)
    case _ => None
  }

  private def applied(t: Term): Option[String] = t match {
    case Term.Name(n)      => Some(n)
    case Term.Select(_, n) => Some(n.value)
    case _                 => None
  }

  /** The class whose primary constructor declares a parameter, if any. */
  private def constructorOf(p: Term.Param): Option[Defn.Class] =
    p.parent.flatMap(_.parent).flatMap(_.parent).collect { case c: Defn.Class => c }

  private def notAChoiceOfTheCode(
      p: Term.Param,
      path: String,
      serialisedClasses: Set[String],
      rules: MeasureRules): Boolean =
    constructorOf(p).exists { c =>
      c.mods.exists(_.is[Mod.Case]) &&
      (rules.isWireSource(path) || shapeName(c.name.value) || serialisedClasses(c.name.value))
    }

  /** The finding for `name: tpe` declared at `at`, when it is a bare type for an id's name. */
  private def idFinding(name: String, tpe: Type, at: Tree, rules: MeasureRules): Seq[Safety.Finding] =
    if ((isIdName(name) || rules.idNames(name)) && !rules.notEntityIdNames(name) && isBare(tpe))
      Seq(Safety.Finding(at.pos.startLine + 1, s"$name: ${tpe.syntax}"))
    else Nil

  private def variables(pats: Seq[Pat]): Seq[String] = pats.collect { case v: Pat.Var => v.name.value }

  /** Every string id a source declares, in source order. */
  def of(path: String, tree: Tree, rules: MeasureRules): Seq[Safety.Finding] = {
    val serialisedClasses = serialised(tree)
    def found(name: String, tpe: Type, at: Tree): Seq[Safety.Finding] = idFinding(name, tpe, at, rules)
    tree
      .collect {
        case p: Term.Param
            if !overriding(p.mods) && !overrides(p) && !notAChoiceOfTheCode(p, path, serialisedClasses, rules) =>
          p.decltpe.toSeq.flatMap(found(p.name.value, _, p))
        case v: (Defn.Val | Defn.Var) if !overriding(v.mods) =>
          v.decltpe.toSeq.flatMap(t => variables(v.pats).flatMap(found(_, t, v)))
        case v: (Decl.Val | Decl.Var) if !overriding(v.mods) => variables(v.pats).flatMap(found(_, v.decltpe, v))
      }
      .flatten
      .sortBy(_.line)
  }

  /** The `string-id` rows: limit 0, and a source's count. */
  def rows(stringIds: Map[String, Seq[Safety.Finding]]): Seq[String] =
    "limit\tstring-id\t0" +: stringIds.toSeq.filter(_._2.nonEmpty).sortBy(_._1).map { (path, found) =>
      s"string-id\t$path\t${found.size}"
    }

  /** One line an instance: why its row counts (bin/ratchet-explain). */
  def explained(stringIds: Map[String, Seq[Safety.Finding]]): Seq[String] =
    stringIds.toSeq
      .sortBy(_._1)
      .flatMap((path, found) => found.map(f => s"string-id\t$path\tfinding\t$path:${f.line}\t${f.what}"))

  private def overriding(mods: Seq[Mod]): Boolean = mods.exists(_.is[Mod.Override])

  /** Whether a parameter is an `override` def's: the def owning its clause (through its clause group) overrides. */
  private def overrides(p: Term.Param): Boolean =
    Iterator
      .iterate(p.parent)(_.flatMap(_.parent))
      .take(4)
      .flatten
      .collectFirst {
        case d: Defn.Def                                          => overriding(d.mods)
        case _: Term.Function | _: Defn.Class | _: Ctor.Secondary => false
      }
      .getOrElse(false)
}
