package quality

import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.transversers.XtensionCollectionLikeUI

/**
 * THE STRING IDS (the owner, 2026-12-09: "add ratchets and start fixing the code"; CLAUDE.md, "Typed ids, not strings"):
 * a parameter or a field naming the id of a domain entity -- `filmId`, `tmdbId`, `cinemaIds`, `citySlug`, ... -- whose
 * declared type is a bare `String`, `Int` or `Long`, or a collection of one (`Seq`, `Set`, `List`, `Vector`, `Option`,
 * `Iterable`, `IndexedSeq`, a repeated `String*`), so a film id and a venue id are silently swappable. Read from a
 * source's scalameta tree, per source:
 *
 *  - an ID NAME ends in `Id` or `Ids` after a lower-case letter or digit (`filmId`, `tmdbIds`; `id`, `uuid` and `valid`
 *    do not), or is one of [[SlugNames]], the slugs that are ids of a `City` or a venue;
 *  - a PARAMETER is any typed one -- a def's or an abstract def's, a class constructor's, a lambda's -- except an
 *    `override` def's, whose signature is its supertype's, counted there;
 *  - a FIELD is a typed `val` or `var` (abstract or not), except an `override` one.
 *
 * Typed by the declaration only: `val filmId = row.id` names no type and does not count (its source does).
 */
object TypedIds {

  /** The ids that are slugs: a `City`'s and a venue's (exact names). */
  val SlugNames: Set[String] = Set("citySlug", "citySlugs", "venueSlug", "venueSlugs", "cinemaSlug", "cinemaSlugs")

  private val Bare = Set("String", "Int", "Long")
  private val Collections = Set("Seq", "Set", "List", "Vector", "Option", "Iterable", "IndexedSeq")
  private val IdSuffix = "[a-z][A-Za-z0-9]*[a-z0-9]Ids?".r

  /** Whether a parameter's or field's name names an entity's id. */
  def isIdName(name: String): Boolean = SlugNames(name) || IdSuffix.matches(name)

  /** Whether a declared type is a bare String / Int / Long, or a collection (or repetition) of one. */
  def isBare(t: Type): Boolean = t match {
    case Type.Name(name)                                  => Bare(name)
    case Type.Select(_, Type.Name(name))                  => Bare(name)
    case Type.Repeated(inner)                             => isBare(inner)
    case Type.Apply.After_4_6_0(collection, args)         => args.values match {
      case List(one) => Collections(simpleName(collection)) && isBare(one)
      case _         => false
    }
    case _                                                => false
  }

  private def simpleName(t: Type): String = t match {
    case Type.Name(name)                 => name
    case Type.Select(_, Type.Name(name)) => name
    case _                               => ""
  }

  /** Every string id a source declares, in source order. */
  def of(tree: Tree): Seq[Safety.Finding] = {
    def found(name: String, tpe: Type, at: Tree): Seq[Safety.Finding] =
      if (isIdName(name) && isBare(tpe)) Seq(Safety.Finding(at.pos.startLine + 1, s"$name: ${tpe.syntax}")) else Nil
    def names(pats: Seq[Pat]): Seq[String] = pats.collect { case v: Pat.Var => v.name.value }
    tree.collect {
      case p: Term.Param if !overriding(p.mods) && !overrides(p) => p.decltpe.toSeq.flatMap(found(p.name.value, _, p))
      case v: Defn.Val if !overriding(v.mods) => v.decltpe.toSeq.flatMap(t => names(v.pats).flatMap(found(_, t, v)))
      case v: Defn.Var if !overriding(v.mods) => v.decltpe.toSeq.flatMap(t => names(v.pats).flatMap(found(_, t, v)))
      case v: Decl.Val if !overriding(v.mods) => names(v.pats).flatMap(found(_, v.decltpe, v))
      case v: Decl.Var if !overriding(v.mods) => names(v.pats).flatMap(found(_, v.decltpe, v))
    }.flatten.sortBy(_.line)
  }

  /** The `string-id` rows: limit 0, and a source's count. */
  def rows(stringIds: Map[String, Seq[Safety.Finding]]): Seq[String] =
    "limit\tstring-id\t0" +: stringIds.toSeq.filter(_._2.nonEmpty).sortBy(_._1).map { case (path, found) => s"string-id\t$path\t${found.size}" }

  /** One line an instance: why its row counts (scripts/ratchet-explain). */
  def explained(stringIds: Map[String, Seq[Safety.Finding]]): Seq[String] =
    stringIds.toSeq.sortBy(_._1).flatMap { case (path, found) => found.map(f => s"string-id\t$path\tfinding\t$path:${f.line}\t${f.what}") }

  private def overriding(mods: Seq[Mod]): Boolean = mods.exists(_.is[Mod.Override])

  /** Whether a parameter is an `override` def's: the def owning its clause (through its clause group) overrides. */
  private def overrides(p: Term.Param): Boolean =
    Iterator.iterate(p.parent)(_.flatMap(_.parent)).take(4).flatten.collectFirst {
      case d: Defn.Def => overriding(d.mods)
      case _: Term.Function | _: Defn.Class | _: Ctor.Secondary => false
    }.getOrElse(false)
}
