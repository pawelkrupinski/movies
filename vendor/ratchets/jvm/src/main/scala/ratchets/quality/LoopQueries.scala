package ratchets.quality

import scala.meta.*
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
  * False positives: a `foreach` or `traverse` over an Option or a single value is no loop; a name that only looks like
  * a repository (`serviceRepo` holding a cache) counts; a repository call made once for a batch inside a loop's lambda
  * still counts. False negatives: a `map` or `flatMap` on a collection held in a variable (its type is not in the source), a `for`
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
    nodes.flatMap(loopBody).flatMap(SourceRules.code).collect {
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
