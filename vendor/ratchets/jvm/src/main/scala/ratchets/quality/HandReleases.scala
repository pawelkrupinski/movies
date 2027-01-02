package ratchets.quality

import scala.annotation.tailrec
import scala.meta.*
import scala.meta.prettyprinters.XtensionSyntax

/** THE `hand-release` KIND (opt-in: the measure rules' `opt-in<TAB>hand-release` row): a `finally` that releases a
  * resource the method itself bound, where a closure owning the release (`Using.resource`, `Using.Manager`, a `withX`
  * loan built on them) should. One hit a `finally`, in any main or test Scala source, braces or indentation.
  *
  * A release is a member named in [[Releases]], selected in the `finally`. Its receiver counts by the name it starts
  * from (`r.server.stop()` is r's), followed through what only passes a value on: `Option(r)`, `Seq(r, s)`, a lambda's or
  * `for`'s or `case`'s binding (back to what is walked) and a `val` of the `finally` itself. That name must be a `val` or
  * `var` of a statement before the `try`, in a block of the same method (an anonymous class's body, a test's `new
  * Fixture`, is such a block), or a lambda's, `case`'s or `for`'s binding over what a call in the same expression made
  * (`Option(open()).foreach { r => ... }`). A parameter, a binding over a value already there, a field and an outer
  * method's value have their owner elsewhere and do not count.
  *
  * A hand-written loan (`val r = open(); try use(r) finally r.close()` in a method taking `use`) counts too:
  * `Using.resource` is that loan. One that cannot use it is a dated row of the exception table.
  *
  * Not seen: a release through a helper (`stop(server)`, `IOUtils.closeQuietly(s)`) or under another name (`cancel`,
  * `release`), and a release outside a `finally`. The rule reads no types, so a `stop` of something that is no resource
  * (a timer's sample) counts.
  */
object HandReleases {

  import SourceHits.Hit

  val Kind: String = "hand-release"

  private val Releases =
    Set("close", "shutdown", "shutdownNow", "terminate", "stop", "unbind", "disconnect", "destroy")

  /** Calls that hand their arguments on, so a release of what they hold is a release of the arguments. */
  private val Holders = Set("Option", "Some", "Seq", "List", "Vector", "Set", "Array", "Iterable")

  private val Remedy = "let a closure own the release (Using.resource, Using.Manager, or a loan built on them)"

  /** The hits of `sources` (path -> text), in path and line order; a source scalameta cannot parse fails, naming it. */
  def of(sources: Seq[(String, String)]): Seq[Hit] = SourceHits.in(Kind, sources)(hitsIn)

  /** One line a `finally` for bin/ratchet-explain, naming the remedy. */
  def explained(hits: Seq[Hit]): Seq[String] = SourceHits.remedied(Kind, hits, Remedy)

  private def hitsIn(path: String, tree: Tree): Seq[Hit] =
    outermostTries(tree).flatMap { attempt =>
      attempt.finallyp
        .flatMap(block => releases(block).find(release => isOwn(release.qual, block)))
        .map(release => Hit(path, release.pos.startLine + 1, s"${release.qual.syntax}.${release.name.value}"))
    }.sortBy(_.line)

  /** Every `try`, those inside another's `finally` left out: they are that `finally`'s releases. */
  private def outermostTries(tree: Tree): Seq[Term.Try] = tree match {
    case attempt: Term.Try =>
      attempt +: attempt.children.filterNot(child => attempt.finallyp.exists(_ eq child)).flatMap(outermostTries)
    case _                 => tree.children.flatMap(outermostTries)
  }

  private def releases(tree: Tree): Seq[Term.Select] = {
    val inner = tree.children.flatMap(releases)
    tree match {
      case select @ Term.Select(_, Term.Name(name)) if Releases(name) => select +: inner
      case _                                                          => inner
    }
  }

  /** What bound a name. */
  private enum Binding {
    /** A `val` or `var` statement, with what it was given. */
    case Value(given_ : Tree)
    /** A lambda's, `case`'s or `for`'s binding, with what it walks or takes apart, when that is in view. */
    case Over(source: Option[Tree])
    /** A parameter, a field, a `def`: owned elsewhere. */
    case Elsewhere
  }

  /** A name's binding, and whether the binding is inside the `finally` that releases it. */
  final private case class Bound(binding: Binding, inFinally: Boolean)

  /** Whether the value `term` starts from is one the method made and `block`, the `finally`, releases by hand. */
  private def isOwn(term: Tree, block: Tree): Boolean =
    starts(term).exists {
      case name: Term.Name => lookUp(name.value, name, block).exists(isOwnName(_, block))
      case placeholder     => lineage(placeholder).collectFirst { case function: Term.AnonymousFunction => function }
          .flatMap(walked).exists(isOwn(_, block))
    }

  /** A binding inside the `finally` only passes a value on, so what it was bound to is asked again; outside it, a `val` is
    * the method's own, and a lambda's or `case`'s binding is when a call there made what it binds.
    */
  private def isOwnName(found: Bound, block: Tree): Boolean = found.binding match {
    case Binding.Value(value) => !found.inFinally || isOwn(value, block)
    case Binding.Over(source) => source.exists(over => if (found.inFinally) isOwn(over, block) else isMade(over))
    case Binding.Elsewhere    => false
  }

  /** The names and placeholders a receiver's value starts from: `r` of `r.server`, `r` and `s` of `Seq(r, s)`. */
  private def starts(term: Tree): Seq[Tree] = term match {
    case _: Term.Name | _: Term.Placeholder => Seq(term)
    case Term.Select(qualifier, _)          => starts(qualifier)
    case Term.ApplyType.After_4_6_0(fun, _) => starts(fun)
    case Term.Apply.After_4_6_0(fun, clause) =>
      fun match {
        case Term.Name(holder) if Holders(holder) => clause.values.flatMap(starts)
        case _                                    => starts(fun)
      }
    case _                                  => Nil
  }

  /** `tree` and every node around it, nearest first. */
  private def lineage(tree: Tree): LazyList[Tree] = tree #:: tree.parent.fold(LazyList.empty[Tree])(lineage)

  /** Lexical scope: the nearest binding of `name` outwards from `at`, up to its method's or its class's edge. */
  private def lookUp(name: String, at: Tree, block: Tree): Option[Bound] = {
    val around = lineage(at)
    around.zip(around.drop(1)).flatMap { (child, scope) =>
      bindingIn(scope, child, name).map(Bound(_, lineage(scope).exists(_ eq block)))
    }.headOption
  }

  /** What `scope` binds `name` to for its child `at`; None when the name comes from further out. */
  private def bindingIn(scope: Tree, at: Tree, name: String): Option[Binding] = scope match {
    case block: Term.Block   => earlier(block.stats, at, name)
    // the body of an anonymous class (a test's `new Fixture`) is a block of its method; a named class's values are fields
    case body: Template.Body => if (anonymous(body)) earlier(body.stats, at, name) else Some(Binding.Elsewhere)
    case _: Defn.Def         => Some(Binding.Elsewhere) // its parameters are its caller's, and nothing outside it is its own
    case _                   => boundOver(scope, name)
  }

  /** The binding of `name` by a lambda, a `case` or a `for`. */
  private def boundOver(scope: Tree, name: String): Option[Binding] = scope match {
    case function: Term.Function if function.paramClause.values.exists(_.name.value == name) =>
      Some(Binding.Over(walked(function)))
    case chosen: Case if bound(chosen.pat).contains(name) => Some(Binding.Over(matched(chosen)))
    case loop: Term.For      => generated(loop.enumsBlock.enums, name)
    case loop: Term.ForYield => generated(loop.enumsBlock.enums, name)
    case _                   => None
  }

  private def anonymous(body: Template.Body): Boolean =
    body.parent.flatMap(_.parent).exists {
      case _: Term.NewAnonymous => true
      case _                    => false
    }

  /** The nearest statement before `at` that binds `name`. */
  private def earlier(statements: List[Tree], at: Tree, name: String): Option[Binding] =
    statements.takeWhile(!_.eq(at)).reverse.collectFirst {
      case value: Defn.Val if value.pats.exists(bound(_).contains(name))       => Binding.Value(value.rhs)
      case variable: Defn.Var if variable.pats.exists(bound(_).contains(name)) => Binding.Value(variable.body)
      case method: Defn.Def if method.name.value == name                       => Binding.Elsewhere
    }

  private def generated(enumerators: List[Enumerator], name: String): Option[Binding] =
    enumerators.collectFirst {
      case generator: Enumerator.Generator if bound(generator.pat).contains(name) => Binding.Over(Some(generator.rhs))
    }

  /** What the call `function` is an argument of walks: `xs` of `xs.foreach(function)`. */
  @tailrec private def walked(function: Tree): Option[Tree] =
    function.parent match {
      case Some(block: Term.Block)         => walked(block) // `foreach { x => ... }`
      case Some(arguments: Term.ArgClause) =>
        arguments.parent.collect { case apply: Term.Apply => apply.fun }.collect { case Term.Select(over, _) => over }
      case _                               => None
    }

  /** What a `case` takes apart: its `match`'s value, or what its partial function is applied over. */
  private def matched(chosen: Case): Option[Tree] =
    lineage(chosen).collectFirst {
      case choice: Term.Match             => Some(choice.expr)
      case function: Term.PartialFunction => walked(function)
    }.flatten

  /** The names a pattern binds. */
  private def bound(pattern: Tree): Seq[String] = pattern match {
    case variable: Pat.Var => Seq(variable.name.value)
    case _                 => pattern.children.flatMap(bound)
  }

  /** Whether the expression makes a value: a `new`, or a call that is more than a holder around what was already there. */
  private def isMade(source: Tree): Boolean = source match {
    case _: Term.New | _: Term.NewAnonymous => true
    case Term.Apply.After_4_6_0(Term.Name(holder), clause) if Holders(holder) => clause.values.exists(isMade)
    case _: Term.Apply                      => true
    case _                                  => source.children.exists(isMade)
  }
}
