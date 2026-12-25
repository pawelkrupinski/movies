package ratchets.quality

import scala.meta.*
import scala.util.chaining.*
import scala.meta.prettyprinters.XtensionSyntax

/** THE QUERIES IN A LOOP (`loop-query`, an N+1 heuristic read from the source alone): a call on a repository value
  * inside the lambda of a combinator that visits a collection's elements one by one.
  *
  *   - a repository value: a name ending `Repo`, `Repository` or `Dao` (`userRepo.find(id)`, `this.orderDao.save(x)`), or a
  *     val, var or parameter the same source declares with a type ending that way (`users: UserRepo`);
  *   - a loop: the lambda (or partial function) given to `foreach`, `foreachZIO`, `foreachPar`, `foreachParN`,
  *     `traverse`, `traverse_`, `parTraverse`, `mapAsync`, `ZIO.foreach*`, `Future.traverse`, or to `map`, `flatMap`,
  *     `collect`, `filter`, `exists` or `forall` when the receiver is spelled as a collection (`.toList`, `.toSeq`,
  *     `.toVector`, `.toSet`, `.zipWithIndex`, `.grouped(...)`, `.iterator`, `.view`, `.keys`, `.values`).
  *
  * Not a loop: a receiver (or, for `ZIO.foreach(x)(f)` and `Future.traverse(x)(f)`, the first argument) that is visibly
  * a single value: `Option(...)`, `Some(...)`, `None`, `Left`/`Right`, `Try(...)`, `.headOption`, `.lastOption`,
  * `.toOption`, `.find(...)`, `.collectFirst(...)`, `.lift(...)`, a one-argument `.get(...)` (a Map's), `Option.when`,
  * `ZIO.succeed`/`attempt`/`fromOption`/`fromEither`/`fromTry`, such a value passed through `map`, `filter`,
  * `flatMap`, `orElse`, `collect` or `flatten`, or a name every `val` of which in the enclosing method has such an
  * initializer (`val owner = users.headOption; owner.foreach(u => orderRepo.forUser(u))`).
  *
  * False positives: a name that only looks like
  * a repository (`serviceRepo` holding a cache) counts; a repository call made once for a batch inside a loop's lambda
  * still counts; an Option reached through a method call, a parameter or a field (its type is not in the source: `def f(o: Option[Id]) = o.foreach(...)`
  * still counts, as does a `foreach` over a ZIO or Either held in a parameter). False negatives (from the single-value rule):
  * a `.get(x)` or `.find(x)` on a user type that returns many rows, and a name reassigned from a collection in a way the
  * method's vals do not show. Others: a `map` or `flatMap` on a collection held in a variable (its type is not in the source), a `for`
  * comprehension (over a collection or a monad: the source cannot tell, and treating every one as a loop would count
  * `for { a <- repo.find(x); b <- repo.get(a) } yield b`), a repository reached through a type another file declares,
  * a recursion, and a call made by a method the lambda calls. The measure counts sites a reviewer should look at, not
  * proven N+1 queries; a consumer exempts the ones that are not.
  */
object LoopQueries {

  private val Loops =
    Set("foreach", "foreachZIO", "foreachPar", "foreachParN", "foreach_", "traverse", "traverse_", "parTraverse", "mapAsync")
  private val CollectionCombinators = Set("map", "flatMap", "collect", "filter", "exists", "forall")
  private val CollectionReceivers =
    Set("toList", "toSeq", "toVector", "toSet", "zipWithIndex", "grouped", "iterator", "view", "keys", "values")
  private val RepositoryNames = Seq("Repo", "Repository", "Dao")

  /** Every repository call inside a loop's lambda of a source, each once, in line order. */
  def of(tree: Tree): Seq[Safety.Finding] = {
    val repositories = declaredRepositories(tree)
    val nodes = SourceRules.code(tree)
    nodes.flatMap(node => loopBody(node).filterNot(_ => isSingleValued(node))).flatMap(SourceRules.code).collect {
      case call @ Term.Apply.After_4_6_0(Term.Select(receiver, _), _) if isRepository(receiver, repositories) =>
        (call.pos.start, Safety.Finding(SourceRules.lineOf(call), s"${call.fun.syntax}(...) in a loop"))
    }.distinctBy(_._1).map(_._2)
  }

  private def isRepositoryName(name: String): Boolean = RepositoryNames.exists(name.endsWith)

  private def isRepository(receiver: Term, declared: Set[String]): Boolean =
    SourceRules.lastName(receiver).exists(name => isRepositoryName(name) || declared(name))

  /** The names this source declares with a repository type. */
  private def declaredRepositories(tree: Tree): Set[String] =
    SourceRules.code(tree).flatMap {
      case p: Term.Param if p.decltpe.exists(isRepositoryType) => Seq(p.name.value)
      case v: Defn.Val if v.decltpe.exists(isRepositoryType)   => v.pats.collect { case Pat.Var(name) => name.value }
      case v: Defn.Var if v.decltpe.exists(isRepositoryType)   => v.pats.collect { case Pat.Var(name) => name.value }
      case _                                                   => Nil
    }.toSet

  private def isRepositoryType(tpe: Type): Boolean = isRepositoryName(SourceRules.baseName(tpe))

  private val OptionMethods = Set("headOption", "lastOption", "toOption", "find", "collectFirst", "lift", "minOption", "maxOption", "reduceOption", "toRight", "toLeft", "toEither", "toTry")
  private val SingleValueConstructors = Set("Option", "Some", "None", "Left", "Right", "Try", "Success", "Failure")
  private val SingleValueEffects = Set("succeed", "attempt", "fromOption", "fromEither", "fromTry", "when")
  private val SingleValuePassThrough = Set("map", "filter", "filterNot", "flatMap", "orElse", "collect", "flatten")

  /** A loop call whose subject (the receiver, or the first argument list of a curried `ZIO.foreach(x)(f)`) is visibly one value at most. */
  private def isSingleValued(node: Tree): Boolean = {
    val subject = node match {
      case Term.Apply.After_4_6_0(Term.Apply.After_4_6_0(Term.Select(_, _), first), _) => first.values.headOption
      case Term.Apply.After_4_6_0(Term.Select(receiver, _), _)                         => Some(receiver)
      case _                                                                            => None
    }
    subject.exists(isSingleValue(_, node))
  }

  private def isSingleValue(term: Term, site: Tree): Boolean = term match {
    case Term.Name(name) if name == "None"                                  => true
    case Term.Name(name)                                                    => valsNamed(name, site).pipe(vals => vals.nonEmpty && vals.forall(isSingleValue(_, site)))
    case Term.Select(_, Term.Name(name)) if OptionMethods(name)             => true
    case Term.Apply.After_4_6_0(fun, arguments)                             => isSingleValueCall(fun, arguments.values)
    case Term.ApplyType.After_4_6_0(fun, _)                                 => isSingleValue(fun, site)
    case _                                                                  => false
  }

  private def isSingleValueCall(fun: Term, arguments: Seq[Term]): Boolean = fun match {
    case Term.Name(name)                                            => SingleValueConstructors(name)
    case Term.ApplyType.After_4_6_0(inner, _)                       => isSingleValueCall(inner, arguments)
    case Term.Select(Term.Name("Option" | "ZIO"), Term.Name(name)) => SingleValueEffects(name)
    case Term.Select(Term.Name("Some" | "Right" | "Left" | "Try"), _) => true
    case Term.Select(inner, Term.Name(name))                        => isSingleValueMethod(inner, name, arguments.size)
    case _                                                          => false
  }

  /** `x.name(...)` with this many arguments: an Option-returning method, a Map's one-argument `get`, or a pass-through over a single value. */
  private def isSingleValueMethod(inner: Term, name: String, argumentCount: Int): Boolean =
    OptionMethods(name) || (name == "get" && argumentCount == 1) || (SingleValuePassThrough(name) && isSingleValue(inner, inner))

  /** The initializers of every val of this name in the method (or source) around a site. */
  private def valsNamed(name: String, site: Tree): Seq[Term] = {
    val ancestors = Iterator.iterate[Option[Tree]](Some(site))(_.flatMap(_.parent)).takeWhile(_.nonEmpty).flatten.toList
    val scope = ancestors.collectFirst { case d: Defn.Def => d }.getOrElse(site)
    SourceRules.code(scope).collect { case v: Defn.Val if v.pats.exists { case Pat.Var(n) => n.value == name; case _ => false } => v.rhs }
  }

  /** The lambda bodies a loop combinator of this node runs. */
  private def loopBody(node: Tree): Seq[Tree] = node match {
    case Term.Apply.After_4_6_0(fun, arguments) if isLoop(fun) => arguments.values.flatMap(lambdaBody)
    case Term.Apply.After_4_6_0(Term.Apply.After_4_6_0(fun, _), arguments) if isLoop(fun) =>
      arguments.values.flatMap(lambdaBody)
    case _ => Nil
  }

  private def isLoop(fun: Term): Boolean = fun match {
    case Term.Select(_, Term.Name(name)) if Loops(name) => true
    case Term.Select(receiver, Term.Name(name)) if CollectionCombinators(name) => isCollection(receiver)
    case _ => false
  }

  private def isCollection(receiver: Term): Boolean = receiver match {
    case Term.Select(_, Term.Name(name))                                   => CollectionReceivers(name)
    case Term.Apply.After_4_6_0(Term.Select(_, Term.Name(name)), _)        => CollectionReceivers(name)
    case _                                                                 => false
  }

  private def lambdaBody(argument: Term): Seq[Tree] = argument match {
    case f: Term.Function            => Seq(f.body)
    case f: Term.AnonymousFunction   => Seq(f.body)
    case f: Term.PartialFunction     => f.cases.map(_.body)
    case Term.Block(stats)           => stats.collect { case t: Term => t }.flatMap(lambdaBody)
    case _                           => Nil
  }
}
