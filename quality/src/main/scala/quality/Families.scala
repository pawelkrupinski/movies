package quality

import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.tokens.Token

/**
 * A FAMILY OF IMPLEMENTATIONS, REVIEWED AS ONE (the owner, 2026-12-14: "whenever a class is complex enough, its implementations
 * are messy and smelly and numerous etc (come up with the right rule)"; CLAUDE.md, "A family of implementations is reviewed as
 * one"). The HttpFetch family had ~70 implementations holding 5 failure classifiers, ~6 request journals, 4 gap leaves and 4
 * outcome memories, and every file passed every per-file measure: the smell lives in the FAMILY, so it is measured there.
 *
 * A FAMILY is an open abstraction -- a trait or abstract class, not sealed, declaring at least one abstract member -- and every
 * type reaching it through `extends` / `with`, read from the sources of every module's `src/{main,test,it,page}` and the kits
 * ([[Families.sources]]). Its MEMBERS are the concrete ones: classes, objects and anonymous instances (`new T { ... }`), spec-local
 * stubs included; its BASES the abstract ones in between (a forwarding class, a narrowed trait). A sub-abstraction is folded into
 * the family of the topmost abstraction it reaches, so one family is one row. A parent's name is resolved as the compiler would
 * see it from the source (its package, its imports, a unique simple name); a name that stays ambiguous is no edge. Read from the
 * sources rather than the class files because every measure below reads the members' bodies.
 *
 * A family is measured when it has `family-min` members (test/resources/design-rules.tsv), or `family-min-cloned` when two of
 * them share a clone. Its components:
 *
 *   members     its concrete implementations, production and test
 *   clones      CPD over the family's members only, at [[CloneTokens]] tokens (lower than the global 50): every group spanning
 *               two members or more, counted by the members it spans less one
 *   concepts    a helper (a def that overrides nothing the family declares, of [[HelperTokens]] tokens or more) whose
 *               normalised name ([[normalised]]) is in two members or more with similar bodies (token-bigram Jaccard at least
 *               [[Similar]]): the members holding a copy, less one, summed over the names -- a fifth `isOverload`, a third
 *               `fileFor`
 *   bypass      members wrapping another member (a constructor parameter, or an abstract member, of the family's type) that
 *               extend the bare abstraction while the family has a FORWARDING BASE (an abstract base that wraps one)
 *   over-limit  the members' methods past the method limits (cognitive, cyclomatic, method-lines: QualityReport.MethodLimits)
 *   drift       test members (a spec's stub, a testkit fake) sharing a clone or a concept with a production member: a fake
 *               re-implementing the real logic
 *
 *   SCORE = 3 x drift + 2 x (clones + concepts + bypass) + over-limit + members / 10   (integer division)
 *
 * Drift weighs most (tests pass while the real code is broken), then the copies and the bypasses (the concept written twice),
 * then the over-limit methods (already held one by one), and the number of members a little (numerous is a smell, a cheap one).
 * A family whose score passes the `family-score` limit is a `family <root FQN>` row of test/resources/scala-family-baseline.tsv
 * with a `family-<component>` row for each smell component, every one frozen and only falling (scripts/ci/quality_ratchet.py's
 * `family` ratchet).
 */
object Families {

  /** The shortest token run counted as a clone between two members of one family: lower than the global 50, a family's members
   *  being small and alike by design. */
  val CloneTokens = 30

  /** A helper shorter than this (in tokens) is an accessor or a constant, no concept. */
  val HelperTokens = 15

  /** Two helper bodies are one concept when their token-bigram sets overlap this much (Jaccard). */
  val Similar = 0.5

  /** The limits, as test/resources/design-rules.tsv holds them (`limit<TAB>family-...<TAB><value><TAB>scala`). */
  final case class Limits(minimum: Int, minimumCloned: Int, score: Int)
  object Limits {
    val Default: Limits = Limits(5, 3, 10)

    /** The design rules table's family limits, the defaults for any it lacks. */
    def of(rulesTable: Seq[String]): Limits = {
      val limits = rulesTable.map(_.split('\t')).collect { case Array("limit", kind, value, _*) => kind -> value }.toMap
      def read(kind: String, default: Int): Int = limits.get(kind).flatMap(_.toIntOption).getOrElse(default)
      Limits(read("family-min", Default.minimum), read("family-min-cloned", Default.minimumCloned), read("family-score", Default.score))
    }
  }

  /** A source to read: its repository path, text and whether it ships. */
  final case class Source(path: String, text: String, production: Boolean)

  /** What a type definition is. */
  enum Shape {
    case Trait, AbstractClass, ConcreteClass, ObjectDef, Anonymous

    def isAbstract: Boolean = this == Trait || this == AbstractClass
  }

  /** A helper def of a type: its name, line and body tokens. */
  final case class Helper(name: String, line: Int, tokens: Seq[String])

  /** One method of a type past a method limit: its name, line and what it passes. */
  final case class OverLimit(name: String, line: Int, what: String)

  /** Whether a type is open to implementations: a sealed hierarchy or a case class is a closed data shape, not a family. */
  enum Openness { case Open, Closed }

  /** A type definition read from a source: a named class, trait or object, or an anonymous instance. `id` is its fully
   *  qualified name (`<path>:<line>` for an anonymous instance); `parents` and `wrapped` the type names it extends and wraps
   *  (constructor parameters and abstract members), as written; `scope` its package and enclosing types, `imports` what the
   *  source imports (`a.b.C`, `a.b.*`). */
  final case class TypeDef(id: String, name: String, scope: Seq[String], path: String, startLine: Int, endLine: Int, shape: Shape,
                           openness: Openness, production: Boolean, parents: Seq[String], wrapped: Seq[String], abstractMembers: Int,
                           declared: Set[String], helpers: Seq[Helper], overLimit: Seq[OverLimit], imports: Seq[String], defs: Int) {
    def where: String = s"$path:$startLine"
  }

  // ── reading a source ──

  /** The type definitions of a source, or why it could not be parsed. */
  def read(source: Source): Either[String, Seq[TypeDef]] =
    MethodMeasures.parse(source.path, source.text).map(tree => typesOf(source, tree))

  /** The type definitions of a parsed source. */
  def typesOf(source: Source, tree: Tree): Seq[TypeDef] = {
    val methods = MethodMeasures.methods(tree)
    val found = Seq.newBuilder[TypeDef]
    def visit(t: Tree, pkg: Seq[String], owners: Seq[String], imports: Seq[String]): Unit = t match {
      case p: Pkg =>
        val inner = pkg ++ p.ref.syntax.split('.').toSeq
        p.body.stats.foldLeft(imports)((seen, stat) => { visit(stat, inner, owners, seen ++ importsOf(stat)); seen ++ importsOf(stat) })
      case c: Defn.Class =>
        val shape = if (c.mods.exists(_.is[Mod.Abstract])) Shape.AbstractClass else Shape.ConcreteClass
        val closed = c.mods.exists(m => m.is[Mod.Case] || m.is[Mod.Sealed])
        found += typeDef(source, c.name.value, pkg, owners, c, shape, closed, c.templ, constructorTypes(c.ctor.paramClauses), imports, methods)
        visitTemplate(c.templ, pkg, owners :+ c.name.value, imports)
      case tr: Defn.Trait =>
        found += typeDef(source, tr.name.value, pkg, owners, tr, Shape.Trait, tr.mods.exists(_.is[Mod.Sealed]), tr.templ,
          constructorTypes(tr.ctor.paramClauses), imports, methods)
        visitTemplate(tr.templ, pkg, owners :+ tr.name.value, imports)
      case o: Defn.Object =>
        found += typeDef(source, o.name.value, pkg, owners, o, Shape.ObjectDef, o.mods.exists(_.is[Mod.Case]), o.templ, Nil, imports, methods)
        visitTemplate(o.templ, pkg, owners :+ o.name.value, imports)
      case n: Term.NewAnonymous =>
        found += typeDef(source, "", pkg, owners, n, Shape.Anonymous, false, n.templ, Nil, imports, methods)
        visitTemplate(n.templ, pkg, owners, imports)
      case e: Defn.Enum => e.templ.children.foreach(visit(_, pkg, owners :+ e.name.value, imports))
      case other        => other.children.foreach(visit(_, pkg, owners, imports))
    }
    def visitTemplate(templ: Template, pkg: Seq[String], owners: Seq[String], imports: Seq[String]): Unit =
      templ.body.stats.foldLeft(imports)((seen, stat) => { visit(stat, pkg, owners, seen ++ importsOf(stat)); seen ++ importsOf(stat) })
    visit(tree, Nil, Nil, Nil)
    found.result()
  }

  private def typeDef(source: Source, name: String, pkg: Seq[String], owners: Seq[String], at: Tree, shape: Shape, closed: Boolean,
                      templ: Template, constructed: Seq[String], imports: Seq[String], methods: Seq[MethodMeasures.Method]): TypeDef = {
    val start = at.pos.startLine + 1
    val end = at.pos.endLine + 1
    val stats = templ.body.stats
    val abstractDecls = stats.collect {
      case d: Decl.Def => d.name.value -> d.decltpe
      case d: Decl.Val => d.pats.headOption.map(_.syntax).getOrElse("") -> d.decltpe
    }
    val declared = stats.collect {
      case d: Decl.Def => d.name.value
      case d: Defn.Def => d.name.value
      case d: Decl.Val => d.pats.map(_.syntax).mkString
      case d: Defn.Val => d.pats.map(_.syntax).mkString
    }.toSet
    val helpers = stats.collect {
      case d: Defn.Def if !d.mods.exists(_.is[Mod.Override]) => Helper(d.name.value, d.pos.startLine + 1, tokensOf(d.body))
    }
    val inside = methods.filter(m => m.startLine > start && m.endLine <= end && m.owner.split('.').lastOption.contains(name) || (name.isEmpty && m.startLine > start && m.endLine <= end))
    val over = inside.flatMap(m => passed(m).map(what => OverLimit(m.name, m.startLine, what)))
    val id = if (name.isEmpty) s"${source.path}:$start" else (pkg ++ owners :+ name).mkString(".")
    TypeDef(id, name, pkg ++ owners, source.path, start, end, shape, if (closed) Openness.Closed else Openness.Open, source.production,
      templ.inits.map(i => typeName(i.tpe)), constructed ++ abstractDecls.map { case (_, t) => typeName(t) }, abstractDecls.size, declared,
      helpers, over, imports, stats.count(_.is[Defn.Def]))
  }

  /** What a method passes of the method limits, said as `cognitive 14`; none when it passes none. */
  private def passed(m: MethodMeasures.Method): Seq[String] =
    QualityReport.MethodLimits.flatMap { case (kind, limit) =>
      val value = kind match {
        case "cognitive"    => m.cognitive
        case "cyclomatic"   => m.cyclomatic
        case "method-lines" => m.lines
        case _              => 0
      }
      if (value > limit) Seq(s"$kind $value") else Nil
    }

  private def constructorTypes(clauses: Seq[Term.ParamClause]): Seq[String] =
    clauses.flatMap(_.values).flatMap(_.decltpe).map(typeName)

  /** A type's name as written, its arguments dropped (`HttpFetch`, `tools.HttpFetch`, `Store` of `Store[K]`). */
  private def typeName(t: Type): String = t match {
    case a: Type.Apply     => typeName(a.tpe)
    case a: Type.ByName    => typeName(a.tpe)
    case a: Type.Annotate  => typeName(a.tpe)
    case other             => other.syntax
  }

  /** What an import statement brings in: `a.b.C` a name, `a.b.*` a package's every name. */
  private def importsOf(stat: Tree): Seq[String] = stat match {
    case i: Import => i.importers.flatMap { importer =>
      val ref = importer.ref.syntax
      importer.importees.collect {
        case n: Importee.Name     => s"$ref.${n.name.value}"
        case _: Importee.Wildcard => s"$ref.*"
        case r: Importee.Rename   => s"$ref.${r.name.value}"
      }
    }
    case _ => Nil
  }

  /** A body's tokens, whitespace and comments left out. */
  private def tokensOf(body: Tree): Seq[String] =
    body.tokens.filterNot(t => t.is[Token.Whitespace] || t.is[Token.Comment]).map(_.text).toSeq

  // ── the families ──

  /** A family: its root abstraction, its bases (abstract types between), and its members (concrete). */
  final case class Family(root: TypeDef, bases: Seq[TypeDef], members: Seq[TypeDef], contract: Set[String])

  /** Where a name resolves among the named types, from a type's scope and imports: the one candidate, or none. */
  final class Resolver(types: Seq[TypeDef]) {
    private val named = types.filter(t => t.name.nonEmpty && t.shape != Shape.ObjectDef) // an object is never extended: a companion is no candidate
    private val bySimple: Map[String, Seq[TypeDef]] = named.groupBy(_.name)

    def resolve(written: String, from: TypeDef): Option[TypeDef] = {
      val simple = written.split('.').last
      val candidates = bySimple.getOrElse(simple, Nil).filter(c => c.id == written || c.id.endsWith(s".$written"))
      candidates match {
        case Seq(one) => Some(one)
        case Nil      => None
        case many     => narrowed(written, from, many)
      }
    }

    /** Among several candidates: the one in the type's own scope (innermost first), else the one its source imports. */
    private def narrowed(written: String, from: TypeDef, many: Seq[TypeDef]): Option[TypeDef] = {
      val head = written.split('.').head
      val scoped = from.scope.indices.reverse.iterator.map(n => from.scope.take(n + 1).mkString("."))
        .map(prefix => many.filter(_.id == s"$prefix.$written")).find(_.nonEmpty)
      val imported = many.filter(c => from.imports.exists(i => c.id == i.stripSuffix(s".$head") + s".$written" && i.endsWith(s".$head") ||
        i.endsWith(".*") && c.id == s"${i.stripSuffix(".*")}.$written"))
      scoped.orElse(Some(imported).filter(_.nonEmpty)) match {
        case Some(Seq(one)) => Some(one)
        case _              => None
      }
    }
  }

  /** Every family among the types: each open abstraction declaring an abstract member that reaches no other such abstraction
   *  (a sub-abstraction folds into the topmost one's family), with every type reaching it. */
  def families(types: Seq[TypeDef]): Seq[Family] = {
    val resolver = new Resolver(types)
    val parents: Map[TypeDef, Seq[TypeDef]] = types.map(t => t -> t.parents.flatMap(resolver.resolve(_, t)).filterNot(_ == t)).toMap
    val children: Map[TypeDef, Seq[TypeDef]] = parents.toSeq.flatMap { case (child, ps) => ps.map(_ -> child) }.groupMap(_._1)(_._2)
    def isRoot(t: TypeDef): Boolean = t.shape.isAbstract && t.openness == Openness.Open && t.abstractMembers > 0
    def ancestors(t: TypeDef): Set[TypeDef] = {
      @annotation.tailrec def walk(frontier: List[TypeDef], seen: Set[TypeDef]): Set[TypeDef] = frontier match {
        case Nil => seen
        case next :: rest =>
          val up = parents.getOrElse(next, Nil).filterNot(seen)
          walk(up.toList ::: rest, seen ++ up)
      }
      walk(List(t), Set.empty)
    }
    def descendants(t: TypeDef): Seq[TypeDef] = {
      @annotation.tailrec def walk(frontier: List[TypeDef], seen: Set[TypeDef]): Set[TypeDef] = frontier match {
        case Nil => seen
        case next :: rest =>
          val down = children.getOrElse(next, Nil).filterNot(seen)
          walk(down.toList ::: rest, seen ++ down)
      }
      walk(List(t), Set.empty).toSeq.sortBy(d => (d.path, d.startLine))
    }
    val all = types.filter(t => isRoot(t) && !ancestors(t).exists(isRoot)).map { root =>
      val below = descendants(root)
      val bases = below.filter(_.shape.isAbstract)
      // what the family declares: the root's, its bases' and every type above them (a member implementing an abstract def needs no `override`)
      val contract = (root +: bases).flatMap(b => ancestors(b) + b).flatMap(_.declared).toSet
      Family(root, bases, below.filterNot(_.shape.isAbstract), contract)
    }.filterNot(isRegistry).sortBy(_.root.id)
    folded(all)
  }

  /** A REGISTRY is no family: most of its members (`RegistryShare`) hold no def -- a venue roster's objects, a source's cases --
   *  values listed under one type, not implementations of a behaviour. */
  def isRegistry(f: Family): Boolean =
    f.members.nonEmpty && f.members.count(_.defs == 0) >= RegistryShare * f.members.size

  /** The share of def-less members making a family a registry. */
  val RegistryShare = 0.8

  /** The share of a family's members another family must hold to be the same family. */
  val SameMembers = 0.9

  /** One family under several roots -- the task queue implementing TaskConsumer, TaskProducer and TaskQueueMonitor alike -- is
   *  one family: a family is folded into another (the larger, ties by root) holding at least [[SameMembers]] of its members
   *  while it holds as many of the other's; the root folded is kept as one of its bases. */
  private def folded(all: Seq[Family]): Seq[Family] = {
    def ids(f: Family): Set[String] = f.members.map(_.id).toSet
    def same(a: Family, b: Family): Boolean = {
      val (x, y) = (ids(a), ids(b))
      val shared = (x & y).size
      x.nonEmpty && y.nonEmpty && shared >= SameMembers * x.size && shared >= SameMembers * y.size
    }
    val order = all.sortBy(f => (-f.members.size, f.root.id))
    order.foldLeft(Vector.empty[Family]) { (kept, f) =>
      kept.indexWhere(same(_, f)) match {
        case -1 => kept :+ f
        case at =>
          val into = kept(at)
          val known = (into.bases ++ into.members).toSet
          kept.updated(at, into.copy(bases = into.bases ++ (f.root +: f.bases).filterNot(known), members = into.members ++ f.members.filterNot(known),
            contract = into.contract ++ f.contract))
      }
    }.sortBy(_.root.id)
  }

  // ── measuring a family ──

  /** One clone group between members: its tokens and the members it spans (each `id`, with the lines of its copy). */
  final case class SharedClone(tokens: Int, copies: Seq[(TypeDef, Int, Int)]) {
    def members: Seq[TypeDef] = copies.map(_._1).distinct
  }

  /** One concept written in several members: its normalised name and each member's helper. */
  final case class Concept(name: String, copies: Seq[(TypeDef, Helper)]) {
    def members: Seq[TypeDef] = copies.map(_._1).distinct
  }

  /** A family's measure: each component, what lies behind it, and the score. */
  final case class Health(family: Family, clones: Seq[SharedClone], concepts: Seq[Concept], bypassing: Seq[TypeDef],
                          forwardingBases: Seq[TypeDef], overLimit: Seq[(TypeDef, OverLimit)], drifting: Seq[(TypeDef, TypeDef, String)]) {
    def members: Int = family.members.size
    def production: Int = family.members.count(_.production)
    def cloneCount: Int = clones.map(_.members.size - 1).sum
    def conceptCount: Int = concepts.map(_.members.size - 1).sum
    def drift: Int = drifting.map(_._1).distinct.size

    /** The components that are smells, by row kind: each frozen and only falling. */
    def components: Seq[(String, Int)] = Seq("family-clones" -> cloneCount, "family-concepts" -> conceptCount,
      "family-bypass" -> bypassing.size, "family-over-limit" -> overLimit.size, "family-drift" -> drift)

    /** 3 x drift + 2 x (clones + concepts + bypass) + over-limit + members / 10. */
    def score: Int = 3 * drift + 2 * (cloneCount + conceptCount + bypassing.size) + overLimit.size + members / 10
  }

  /** The family's measure. `clonesOf` finds the clone groups among the members' texts (`id -> text`, every other line blank). */
  def health(family: Family, sources: Map[String, String], clonesOf: Seq[(String, String)] => Seq[Clones.Group]): Health = {
    val types = family.bases ++ family.members
    // CPD reads a `.scala` name only: each type's text goes in as `<n>.scala`, read back by its number
    val read = types.filterNot(nestedInAnother(_, types)).flatMap(t => sources.get(t.path).map(text => t -> spanned(text, t.startLine, t.endLine)))
    val byName = read.zipWithIndex.map { case ((t, _), n) => s"$n.scala" -> t }.toMap
    val clones = clonesOf(read.zipWithIndex.map { case ((_, text), n) => s"$n.scala" -> text })
      .map(g => SharedClone(g.tokens, g.copies.map(c => (byName(c.path), c.startLine, c.endLine)))).filter(_.members.size > 1)
    val concepts = conceptsOf(types, family.contract)
    val forwarding = family.bases.filter(b => wraps(b, family))
    val forwarded = forwarding.flatMap(b => descendantsWithin(b, family)).toSet
    val bypassing = if (forwarding.isEmpty) Nil else family.members.filter(m => wraps(m, family) && !forwarded(m))
    val over = family.members.flatMap(m => m.overLimit.map(m -> _))
    val drifting = driftOf(clones, concepts)
    Health(family, clones, concepts, bypassing, forwarding, over, drifting)
  }

  /** A type inside another of the family (an anonymous stub inside a member) is read as part of it, never twice. */
  private def nestedInAnother(t: TypeDef, types: Seq[TypeDef]): Boolean =
    types.exists(o => o != t && o.path == t.path && o.startLine <= t.startLine && t.endLine <= o.endLine && (o.startLine, o.endLine) != (t.startLine, t.endLine))

  /** The text's lines from `start` to `end`, every line before them blank (so a clone's lines are the source's). */
  private def spanned(text: String, start: Int, end: Int): String = {
    val lines = text.split("\n", -1)
    (Seq.fill(start - 1)("") ++ lines.slice(start - 1, end)).mkString("\n")
  }

  /** Whether a type wraps another of the family: a constructor parameter or an abstract member of a family type. */
  private def wraps(t: TypeDef, family: Family): Boolean = {
    val names = (family.root +: family.bases).flatMap(b => Seq(b.name, b.id)).toSet
    t.wrapped.exists(w => names(w) || names(w.split('.').last))
  }

  /** The family's types reaching `base` (itself included), by their written parents' names. */
  private def descendantsWithin(base: TypeDef, family: Family): Seq[TypeDef] = {
    val all = family.bases ++ family.members
    @annotation.tailrec def walk(frontier: Set[String], found: Set[TypeDef]): Set[TypeDef] = {
      val next = all.filter(t => !found(t) && t.parents.exists(p => frontier(p) || frontier(p.split('.').last)))
      if (next.isEmpty) found else walk(frontier ++ next.flatMap(t => Seq(t.name, t.id)).filter(_.nonEmpty), found ++ next)
    }
    walk(Set(base.name, base.id), Set(base)).toSeq
  }

  /** A helper's normalised name: lowercase letters and digits only (`isOverload`, `is_overload` and `IsOverload` are one). */
  def normalised(name: String): String = name.toLowerCase(java.util.Locale.ROOT).filter(_.isLetterOrDigit)

  /** The concepts written in two members or more: a helper of a name the contract does not declare, long enough, its body
   *  similar to another member's helper of that name. */
  def conceptsOf(types: Seq[TypeDef], contract: Set[String]): Seq[Concept] = {
    val helpers = for {
      t <- types
      h <- t.helpers if h.tokens.size >= HelperTokens && !contract(h.name)
    } yield (normalised(h.name), t, h)
    helpers.groupBy(_._1).toSeq.sortBy(_._1).flatMap { case (name, all) =>
      val similar = all.filter { case (_, t, h) => all.exists { case (_, o, g) => o != t && similarity(h.tokens, g.tokens) >= Similar } }
      if (similar.map(_._2).distinct.size > 1) Some(Concept(name, similar.map { case (_, t, h) => (t, h) })) else None
    }
  }

  /** Jaccard similarity of two token sequences' bigram sets. */
  def similarity(a: Seq[String], b: Seq[String]): Double = {
    def bigrams(s: Seq[String]): Set[(String, String)] = s.zip(s.drop(1)).toSet
    val (x, y) = (bigrams(a), bigrams(b))
    val union = (x ++ y).size
    if (union == 0) 0.0 else (x & y).size.toDouble / union
  }

  /** Each test member sharing a clone or a concept with a production member: (the test member, the production one, how). */
  private def driftOf(clones: Seq[SharedClone], concepts: Seq[Concept]): Seq[(TypeDef, TypeDef, String)] = {
    def pairs(members: Seq[TypeDef], how: String): Seq[(TypeDef, TypeDef, String)] =
      for { t <- members if !t.production; p <- members if p.production } yield (t, p, how)
    (clones.flatMap(c => pairs(c.members, s"clone of ${c.tokens} tokens")) ++ concepts.flatMap(c => pairs(c.members, s"concept ${c.name}")))
      .distinctBy(d => (d._1.id, d._2.id))
  }

  /** Whether a family is measured: `family-min` members, or `family-min-cloned` when two of them share a clone. */
  def measured(h: Health, limits: Limits): Boolean =
    h.members >= limits.minimum || (h.members >= limits.minimumCloned && h.clones.nonEmpty)

  // ── the rows, the report and the explanation ──

  /** The limit rows, then each family past the score limit: its score, and each smell component with a value. */
  def rows(healths: Seq[Health], limits: Limits): Seq[String] =
    Seq(s"limit\tfamily\t${limits.score}") ++ Seq("family-clones", "family-concepts", "family-bypass", "family-over-limit", "family-drift")
      .map(kind => s"limit\t$kind\t0") ++
      past(healths, limits).flatMap { h =>
        s"family\t${h.family.root.id}\t${h.score}" +: h.components.filter(_._2 > 0).map { case (kind, v) => s"$kind\t${h.family.root.id}\t$v" }
      }

  /** The measured families past the score limit, by root. */
  def past(healths: Seq[Health], limits: Limits): Seq[Health] =
    healths.filter(h => measured(h, limits) && h.score > limits.score).sortBy(_.family.root.id)

  /** The measured families, worst first: the work list. */
  def ranked(healths: Seq[Health], limits: Limits): Seq[Health] =
    healths.filter(measured(_, limits)).sortBy(h => (-h.score, h.family.root.id))

  /** The top families with their components (`scripts/family-report`). */
  def report(healths: Seq[Health], limits: Limits, shown: Int = 10): Seq[String] = {
    val all = ranked(healths, limits)
    Seq("", "## Families of implementations", "",
      s"${all.size} families of ${limits.minimum}+ members (${limits.minimumCloned}+ when two share a clone); ${past(healths, limits).size} past the score limit ${limits.score}.",
      "Score = 3 x drift + 2 x (clones + concepts + bypass) + over-limit + members / 10.", "",
      "| family | score | members (prod/test) | clones | concepts | bypass | over-limit | drift | worst |", "|---|---|---|---|---|---|---|---|---|") ++
      all.take(shown).map { h =>
        s"| `${h.family.root.id}` | ${h.score} | ${h.members} (${h.production}/${h.members - h.production}) | ${h.cloneCount} | ${h.conceptCount} | " +
          s"${h.bypassing.size} | ${h.overLimit.size} | ${h.drift} | ${worst(h)} |"
      }
  }

  /** The family's worst findings, said briefly: the repeated concepts' names first, then the clones and the drifting fakes. */
  def worst(h: Health): String = {
    val concepts = h.concepts.sortBy(c => -c.members.size).take(4).map(c => s"${c.name} x${c.members.size}")
    val drift = h.drifting.map(_._1.name).filter(_.nonEmpty).distinct.take(2).map(n => s"fake $n")
    val bypass = h.bypassing.take(2).map(b => s"bypass ${if (b.name.isEmpty) b.where else b.name}")
    (concepts ++ drift ++ bypass).mkString(", ")
  }

  /** One `family<TAB><root><TAB><what><TAB><where><TAB><detail>` line for each finding behind a measured family's row
   *  (scripts/ratchet-explain family <root>). */
  def explained(healths: Seq[Health], limits: Limits): Seq[String] =
    ranked(healths, limits).flatMap { h =>
      val key = h.family.root.id
      def line(what: String, where: String, detail: String) = s"family\t$key\t$what\t$where\t$detail"
      def label(t: TypeDef) = if (t.name.isEmpty) s"new ${t.parents.mkString(" with ")}" else t.id
      Seq(line("score", h.family.root.where, s"${h.score}: ${h.members} members (${h.production} production), clones ${h.cloneCount}, " +
        s"concepts ${h.conceptCount}, bypass ${h.bypassing.size}, over-limit ${h.overLimit.size}, drift ${h.drift}")) ++
        h.family.bases.map(b => line(if (h.forwardingBases.contains(b)) "forwarding-base" else "base", b.where, b.id)) ++
        h.family.members.map(m => line("member", m.where, s"${label(m)} (${if (m.production) "production" else "test"})")) ++
        h.clones.map(c => line("clone", c.copies.map { case (t, from, to) => s"${t.path}:$from-$to" }.mkString(" "), s"${c.tokens} tokens over ${c.members.size} members")) ++
        h.concepts.map(c => line("concept", c.copies.map { case (t, helper) => s"${t.path}:${helper.line}" }.mkString(" "), s"${c.name} in ${c.members.size} members")) ++
        h.bypassing.map(b => line("bypass", b.where, s"${label(b)} wraps the family's type but extends ${b.parents.mkString(", ")}, not ${h.forwardingBases.map(_.name).mkString(" / ")}")) ++
        h.overLimit.map { case (t, o) => line("over-limit", s"${t.path}:${o.line}", s"${label(t)}.${o.name}: ${o.what}") } ++
        h.drifting.map { case (t, p, how) => line("drift", t.where, s"${label(t)} (test) and ${label(p)} (production): $how") }
    }

  /** Every source a family is read from: the deployed modules' production Scala, then the test trees and the kits'. */
  def sources(root: java.nio.file.Path): Seq[Source] =
    QualityReport.productionSources(root).map(s => Source(s.path, s.text, production = true)) ++ testSources(root)

  /** The test trees' and the kits' Scala, as family sources. */
  def testSources(root: java.nio.file.Path): Seq[Source] =
    TestClones.testSources(root).map(s => Source(s.path, s.text, production = false))

  /** The production sources already parsed (QualityReport.measureAll's trees), read as family sources without a second parse. */
  def productionRead(sources: Seq[QualityReport.SourceFile], trees: Map[String, Tree]): Seq[(Source, Either[String, Seq[TypeDef]])] =
    sources.map { s =>
      val source = Source(s.path, s.text, production = true)
      source -> trees.get(s.path).map(tree => typesOf(source, tree)).toRight(s"${s.path}: not parsed")
    }

  /** Each source read, on a pool of one thread a core. */
  def readAll(sources: Seq[Source]): Seq[(Source, Either[String, Seq[TypeDef]])] = {
    val pool = java.util.concurrent.Executors.newFixedThreadPool(Runtime.getRuntime.availableProcessors)
    try sources.map(s => pool.submit(() => s -> read(s))).map(_.get)
    finally pool.shutdown()
  }

  /** `quality/runMain quality.Families --root <repository> [--rows <out>] [--report <markdown out>] [--explain <out>] [--top N]`:
   *  the families measured alone (scripts/family-report). */
  def main(args: Array[String]): Unit = {
    val options = args.grouped(2).collect { case Array(k, v) => k -> v }.toMap
    require(args.length % 2 == 0 && options.contains("--root"),
      "quality.Families --root <repository> [--rows <out>] [--report <markdown out>] [--explain <out>] [--top N]")
    val started = System.nanoTime
    val root = java.nio.file.Paths.get(options("--root"))
    val limits = Limits.of(lines(root.resolve("test/resources/design-rules.tsv")))
    val (healths, unread) = measure(sources(root), readAll)
    options.get("--rows").foreach(write(_, rows(healths, limits)))
    options.get("--explain").foreach(write(_, explained(healths, limits)))
    val shown = options.get("--top").flatMap(_.toIntOption).getOrElse(10)
    options.get("--report").foreach(write(_, report(healths, limits, shown)))
    println(s"families: ${healths.size} abstractions, ${ranked(healths, limits).size} families measured, ${past(healths, limits).size} past ${limits.score}, " +
      s"${unread.size} sources unread, ${(System.nanoTime - started) / 1000000} ms")
  }

  private def lines(p: java.nio.file.Path): Seq[String] =
    if (java.nio.file.Files.exists(p)) scala.jdk.CollectionConverters.ListHasAsScala(java.nio.file.Files.readAllLines(p)).asScala.toSeq else Nil

  private def write(path: String, out: Seq[String]): Unit =
    java.nio.file.Files.write(java.nio.file.Paths.get(path), out.mkString("", "\n", "\n").getBytes(java.nio.charset.StandardCharsets.UTF_8))

  /** Every family of the sources measured; the sources scalameta cannot read are left out and named. */
  def measure(sources: Seq[Source], parse: Seq[Source] => Seq[(Source, Either[String, Seq[TypeDef]])]): (Seq[Health], Seq[String]) =
    measureWith(parse(sources))

  /** Every family of the sources read, measured. */
  def measureWith(read: Seq[(Source, Either[String, Seq[TypeDef]])]*): (Seq[Health], Seq[String]) = {
    val all = read.flatten
    val types = all.flatMap(_._2.toOption.toSeq.flatten)
    val texts = all.map { case (s, _) => s.path -> s.text }.toMap
    (families(types).map(f => health(f, texts, Clones.of(_, CloneTokens))), all.collect { case (_, Left(error)) => error })
  }
}
