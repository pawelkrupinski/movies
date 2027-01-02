package ratchets.quality

import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax

/** THE `implicit-use` KIND (opt-in: the measure rules' `opt-in<TAB>implicit-use` row): what the compiler passes, adds or
  * converts unseen in code of the repository's own, where an ordinary parameter, a value named at the call or an
  * `extension` should be. One hit per [[Form]] written, in any main or test Scala source.
  *
  * A type is ALLOWED when its last name, type arguments and qualifier ignored, is in [[Allowed]] or in a consumer's
  * `implicit-allowed` row: a clause holding only such types, a bound of one and a context function over only such types do
  * not count. A `given` (or implicit definition) of `CanEqual` or of a JSON codec is allowed in every form, its own
  * clauses and bounds included. A lambda's `implicit request =>` is no clause of the repository's.
  */
object ImplicitUses {

  import SourceHits.Hit

  enum Form derives CanEqual {
    case ParameterClause, ContextBound, OrderingGiven, Conversion, ContextFunction, ImplicitClass
  }

  final case class Found(form: Form, hit: Hit) derives CanEqual

  val Kind: String = "implicit-use"

  /** Type classes of reading and writing a value, by the names play-json, circe and others share. */
  private val Codecs = Set("Format", "OFormat", "Reads", "Writes", "OWrites", "Encoder", "Decoder", "Codec")

  /** The language's own types (evidence, reflection, macros), those common libraries demand, and the codecs. */
  val Allowed: Set[String] = Codecs ++ Set(
    "ExecutionContext", "ExecutionContextExecutor", "ClassTag", "TypeTest", "ValueOf", "NotGiven", "=:=", "<:<",
    "ProductOf", "SumOf", "Of", "CanEqual", "Quotes", "Type",
    "Position", "Prettifier", "Materializer", "Request", "RequestHeader", "Messages")

  /** What a given of these types is for: the compiler has to find it. */
  private val GivenByDesign = Codecs + "CanEqual"

  /** The hits of `sources` (path -> text), in path and line order, `allowed` the consumer's allowed type names; a source
    * scalameta cannot parse fails, naming it.
    */
  def of(sources: Seq[(String, String)], allowed: Set[String]): Seq[Found] = {
    val reading = new Reading(Allowed ++ allowed)
    SourceHits.in(Kind, sources) { (path, tree) =>
      reading.all(tree).map((form, at, written) => Found(form, Hit(path, at.pos.startLine + 1, oneLine(written)))).sortBy(_.hit.line)
    }
  }

  /** One line a hit for bin/ratchet-explain, naming the remedy of its form. */
  def explained(found: Seq[Found]): Seq[String] =
    found.flatMap(each => SourceHits.remedied(Kind, Seq(each.hit), remedy(each.form)))

  private def remedy(form: Form): String = form match {
    case Form.ParameterClause => "pass the value as an ordinary parameter"
    case Form.ContextBound    => "take an ordinary parameter of that type (`order: Ordering[A]`)"
    case Form.OrderingGiven   => "keep the order a plain val and name it at the sort"
    case Form.Conversion      => "call the conversion by name"
    case Form.ContextFunction => "take a plain function of the value"
    case Form.ImplicitClass   => "write the methods as an `extension`"
  }

  private def oneLine(written: String): String = written.replaceAll("\\s+", " ")

  /** A form, the node it is written at and how it is written. */
  private type Written = (Form, Tree, String)

  /** One run's reading, over the allowed type names. */
  private class Reading(allowed: Set[String]) {

    def all(tree: Tree): Seq[Written] = here(tree) ++ tree.children.flatMap(all)

    private def here(tree: Tree): Seq[Written] = tree match {
      case clause: Term.ParamClause       => parameterClause(clause).toSeq
      case parameter: Type.Param          => bounds(parameter)
      case function: Type.ContextFunction =>
        Option.unless(function.paramClause.values.forall(isAllowed))((Form.ContextFunction, function, function.syntax)).toSeq
      case lambda: Term.ContextFunction   =>
        Option.unless(lambda.paramClause.values.forall(_.decltpe.exists(isAllowed)))(
          (Form.ContextFunction, lambda, s"${lambda.paramClause.syntax} ?=>")).toSeq
      case definition: Stat               => defined(definition)
      case _                              => Nil
    }

    /** A `using` or `implicit` clause of a definition, and any clause of a given: the newer syntax writes no `using`. */
    private def parameterClause(clause: Term.ParamClause): Option[Written] = {
      val owner = ownerOf(clause)
      val passedUnseen = owner.exists(isGiven) || (clause.mod.nonEmpty && !isLambdas(clause))
      Option.when(passedUnseen && !owner.exists(isGivenByDesign) && !clause.values.forall(_.decltpe.exists(isAllowed)))(
        (Form.ParameterClause, clause, clause.syntax))
    }

    private def bounds(parameter: Type.Param): Seq[Written] =
      if (ownerOf(parameter).exists(isGivenByDesign)) Nil
      else parameter.bounds.context.map {
        case named: Type.BoundsAlias => named.bounds
        case bound                   => bound
      }.filterNot(isAllowed).map(bound => (Form.ContextBound, bound, s"${parameter.name.syntax}: ${bound.syntax}"))

    /** An `implicit class`, an Ordering or Conversion that is given, and an `implicit def` of one explicit parameter. */
    private def defined(definition: Stat): Seq[Written] = definition match {
      case chosen: Defn.Class if isImplicit(chosen.mods) =>
        Seq((Form.ImplicitClass, chosen, s"implicit class ${chosen.name.value}"))
      case other =>
        val types = givenTypes(other)
        val declared = types.flatMap(tpe => nameOf(tpe).collect {
          case "Ordering"   => (Form.OrderingGiven, other, s"given ${tpe.syntax}")
          case "Conversion" => (Form.Conversion, other, s"given ${tpe.syntax}")
        })
        if (declared.nonEmpty || isGivenByDesign(other)) declared else conversion(other).toSeq
    }

    private def conversion(definition: Stat): Option[Written] = definition match {
      case method: Defn.Def if isImplicit(method.mods) =>
        val explicit = method.paramClauseGroups.flatMap(_.paramClauses).filter(_.mod.isEmpty)
        Option.when(explicit.map(_.values.size) == Seq(1))((Form.Conversion, method, s"implicit def ${method.name.value}"))
      case _                                           => None
    }

    /** The types a `given`, or an implicit definition standing for one, is declared to be; none of any other tree. */
    private def givenTypes(tree: Tree): Seq[Type] = tree match {
      case given_ : Defn.GivenAlias                    => Seq(given_.decltpe)
      case given_ : Decl.Given                         => Seq(given_.decltpe)
      case given_ : Defn.Given                         => given_.templ.inits.map(_.tpe)
      case value: Defn.Val if isImplicit(value.mods)   => value.decltpe.toSeq
      case method: Defn.Def if isImplicit(method.mods) => method.decltpe.toSeq
      case chosen: Defn.Object if isImplicit(chosen.mods) => chosen.templ.inits.map(_.tpe)
      case _                                           => Nil
    }

    private def isGivenByDesign(tree: Tree): Boolean = givenTypes(tree).exists(nameOf(_).exists(GivenByDesign))

    private def isGiven(tree: Tree): Boolean = tree match {
      case _: Defn.Given | _: Defn.GivenAlias | _: Decl.Given => true
      case _                                                  => false
    }

    private def isImplicit(mods: List[Mod]): Boolean = mods.exists {
      case _: Mod.Implicit => true
      case _               => false
    }

    private def isLambdas(clause: Term.ParamClause): Boolean = clause.parent.exists {
      case _: Term.Function | _: Term.ContextFunction => true
      case _                                          => false
    }

    /** The definition a clause or a type parameter belongs to. */
    private def ownerOf(tree: Tree): Option[Tree] = tree.parent.flatMap {
      case between @ (_: Member.ParamClauseGroup | _: Type.ParamClause | _: Ctor.Primary) => ownerOf(between)
      case owner                                                                          => Some(owner)
    }

    private def isAllowed(tpe: Type): Boolean = nameOf(tpe).exists(allowed)

    /** A type's last name: `Tag` of `izumi.Tag[A]`, `=:=` of `A =:= B`. */
    private def nameOf(tpe: Type): Option[String] = tpe match {
      case name: Type.Name        => Some(name.value)
      case select: Type.Select    => Some(select.name.value)
      case project: Type.Project  => Some(project.name.value)
      case applied: Type.Apply    => nameOf(applied.tpe)
      case infix: Type.ApplyInfix => Some(infix.op.value)
      case byName: Type.ByName    => nameOf(byName.tpe)
      case typed: Type.TypedParam => nameOf(typed.typ)
      case refined: Type.Refine   => refined.tpe.flatMap(nameOf)
      case _                      => None
    }
  }
}
