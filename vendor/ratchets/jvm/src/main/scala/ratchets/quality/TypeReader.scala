package ratchets.quality

import ratchets.quality.FamilyTypes.{Helper, Openness, Origin, OverLimit, Shape, Source, TypeDef}
import scala.meta.*
import scala.meta.classifiers.XtensionClassifiable
import scala.meta.prettyprinters.XtensionSyntax
import scala.meta.tokens.Token

/** THE TYPE DEFINITIONS OF ONE PARSED SOURCE (what [[FamilyTypes.typesOf]] returns): each class, trait, object, given and
  * anonymous instance with its package, enclosing types, the imports seen before it, its members and its over-limit
  * methods. A reader is used once: it holds the definitions found so far.
  */
private[quality] final class TypeReader(source: Source, methods: Seq[MethodMeasures.Method]) {
  import TypeReader.*

  private val found = Vector.newBuilder[TypeDef]

  def typesOf(tree: Tree): Seq[TypeDef] = {
    visit(tree, Context(Vector(), Vector(), Vector()))
    found.result()
  }

  // the declaration added in `context`, then the statements of its template visited inside it (an unnamed one is no owner)
  private def add(declaration: Declaration, context: Context): Unit = {
    found += typeDef(source, declaration, context, methods)
    visitStats(declaration.templ.body.stats, if (declaration.name.isEmpty) context else context.inside(declaration.name))
  }

  private def visitStats(stats: Seq[Stat], context: Context): Unit =
    val _ = stats.foldLeft(context.imports) { (seen, stat) =>
      val now = seen ++ importsOf(stat)
      visit(stat, context.copy(imports = now))
      now
    }

  private def visit(t: Tree, context: Context): Unit = t match {
    case p: Pkg         => visitStats(p.body.stats, context.copy(pkg = context.pkg ++ p.ref.syntax.split('.')))
    case e: Defn.Enum   => e.templ.children.foreach(visit(_, context.inside(e.name.value)))
    case other: Tree    =>
      declarationOf(other) match {
        case Some(declaration) => add(declaration, context)
        case None              => other.children.foreach(visit(_, context))
      }
  }
}

private[quality] object TypeReader {

  /** Where a definition sits: its package, enclosing types and the imports seen before it. */
  final private case class Context(pkg: Vector[String], owners: Vector[String], imports: Vector[String]) {
    def inside(owner: String): Context = copy(owners = owners :+ owner)
  }

  /** A type definition as the tree gives it: its name, tree, shape, openness, template and the types its constructor takes. */
  final private case class Declaration(
      name: String,
      at: Tree,
      shape: Shape,
      openness: Openness,
      templ: Template,
      constructed: Seq[String])

  private def opennessOf(closed: Boolean): Openness = if (closed) Openness.Closed else Openness.Open

  /** The definition a tree is, none for any other tree. */
  private def declarationOf(t: Tree): Option[Declaration] = t match {
    case c: Defn.Class =>
      val shape = if (c.mods.exists(_.is[Mod.Abstract])) Shape.AbstractClass else Shape.ConcreteClass
      val closed = c.mods.exists(m => m.is[Mod.Case] || m.is[Mod.Sealed])
      Some(Declaration(c.name.value, c, shape, opennessOf(closed), c.templ, constructorTypes(c.ctor.paramClauses)))
    case declared: Defn.Trait =>
      val closed = declared.mods.exists(_.is[Mod.Sealed])
      Some(
        Declaration(
          declared.name.value,
          declared,
          Shape.Trait,
          opennessOf(closed),
          declared.templ,
          constructorTypes(declared.ctor.paramClauses)))
    case o: Defn.Object =>
      Some(Declaration(o.name.value, o, Shape.ObjectDef, opennessOf(o.mods.exists(_.is[Mod.Case])), o.templ, Nil))
    // `given Name: T with { ... }` is an object implementing T; an unnamed one is read as an anonymous instance
    case g: Defn.Given            => Some(Declaration(g.name.value, g, Shape.ObjectDef, Openness.Open, g.templ, Nil))
    case n: Term.NewAnonymous     => Some(Declaration("", n, Shape.Anonymous, Openness.Open, n.templ, Nil))
    case _: Tree                  => None
  }

  private def typeDef(
      source: Source,
      declaration: Declaration,
      context: Context,
      methods: Seq[MethodMeasures.Method]
  ): TypeDef = {
    val Declaration(name, at, shape, openness, templ, constructed) = declaration
    val start = at.pos.startLine + 1
    val end = at.pos.endLine + 1
    val stats = templ.body.stats
    val abstractTypes = abstractMembers(stats)
    val scope = context.pkg ++ context.owners
    TypeDef(
      id = if (name.isEmpty) s"${source.path}:$start" else (scope :+ name).mkString("."),
      name = name,
      scope = scope,
      path = source.path,
      startLine = start,
      endLine = end,
      shape = shape,
      openness = openness,
      origin = if (source.production) Origin.Production else Origin.Test,
      parents = templ.inits.map(i => typeName(i.tpe)),
      wrapped = constructed ++ abstractTypes.map(typeName),
      abstractMembers = abstractTypes.size,
      declared = declaredNames(stats),
      helpers = helpersOf(stats),
      overLimit = overLimit(methods, name, start, end),
      imports = context.imports,
      defs = stats.count(_.is[Defn.Def]),
      logic = FamilyTypes.logicPlaces(templ),
      pointBlocks = if (source.production) Nil else FamilyTypes.pointBlocks(templ)
    )
  }

  /** The types of the abstract members (`def` and `val` without a body) a template declares. */
  private def abstractMembers(stats: Seq[Stat]): Seq[Type] = stats.collect {
    case d: Decl.Def => d.decltpe
    case d: Decl.Val => d.decltpe
  }

  /** The names a template declares, abstract or not. */
  private def declaredNames(stats: Seq[Stat]): Set[String] = stats.collect {
    case d: Decl.Def => d.name.value
    case d: Defn.Def => d.name.value
    case d: Decl.Val => d.pats.map(_.syntax).mkString
    case d: Defn.Val => d.pats.map(_.syntax).mkString
  }.toSet

  /** The defs of a template that override nothing: what a family's concepts are read from. */
  private def helpersOf(stats: Seq[Stat]): Seq[Helper] = stats.collect {
    case d: Defn.Def if !d.mods.exists(_.is[Mod.Override]) =>
      Helper(d.name.value, d.pos.startLine + 1, d.pos.endLine + 1, tokensOf(d.body))
  }

  /** The methods inside the definition spanning lines `start` to `end` (the anonymous one's own, by name) that pass a limit. */
  private def overLimit(methods: Seq[MethodMeasures.Method], name: String, start: Int, end: Int): Seq[OverLimit] =
    methods
      .filter(m => m.startLine > start && m.endLine <= end && (name.isEmpty || m.owner.split('.').lastOption.contains(name)))
      .flatMap(m => passed(m).map(what => OverLimit(m.name, m.startLine, what)))

  /** The method limits a family member's method is held to: the complexity and length ones, not inner-defs. */
  private val MemberLimits: Seq[(String, MethodMeasures.Method => Int)] =
    Seq("cognitive" -> (_.cognitive), "cyclomatic" -> (_.cyclomatic), "method-lines" -> (_.lines))

  /** What a method passes of the method limits, said as `cognitive 14`; none when it passes none. */
  private def passed(m: MethodMeasures.Method): Seq[String] =
    MemberLimits.flatMap { (kind, value) =>
      QualityReport.MethodLimits.toMap.get(kind) match {
        case Some(limit) if value(m) > limit => Seq(s"$kind ${value(m)}")
        case Some(_) | None                  => Nil
      }
    }

  private def constructorTypes(clauses: Seq[Term.ParamClause]): Seq[String] =
    clauses.flatMap(_.values).flatMap(_.decltpe).map(typeName)

  /** A type's name as written, its arguments dropped (`Sender`, `wallet.Sender`, `Store` of `Store[K]`). */
  private def typeName(t: Type): String = t match {
    case a: Type.Apply    => typeName(a.tpe)
    case a: Type.ByName   => typeName(a.tpe)
    case a: Type.Annotate => typeName(a.tpe)
    case other            => other.syntax
  }

  /** What an import statement brings in: `a.b.C` a name, `a.b.*` a package's every name. */
  private def importsOf(stat: Tree): Seq[String] = stat match {
    case i: Import =>
      i.importers.flatMap { importer =>
        val ref = importer.ref.syntax
        importer.importees.collect {
          case n: Importee.Name     => s"$ref.${n.name.value}"
          case _: Importee.Wildcard => s"$ref.*"
          case r: Importee.Rename   => s"$ref.${r.name.value}"
        }
      }
    case _: Tree => Nil
  }

  /** A body's tokens, whitespace and comments left out. */
  private def tokensOf(body: Tree): Seq[String] =
    body.tokens.filterNot(t => t.is[Token.Whitespace] || t.is[Token.Comment]).map(_.text).toSeq
}
