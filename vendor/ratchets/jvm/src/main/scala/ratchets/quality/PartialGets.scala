package ratchets.quality

import java.nio.file.Path

import scala.quoted.Quotes

/** The `.get` of a value that may be empty, read from the compiled code. [[PartialCalls]] reads source text, which
  * carries no types: it counts every `x.get` with no argument list, so a lookup passed on eta-expanded (`new Cache(store.get)`,
  * `process(repo.get)`, where `get` takes a key) looks the same as an Option's `get`. The compiler tells them apart:
  * an eta-expanded `get` is a lambda calling `get(key)` WITH an argument, while an Option's is a selection with no
  * argument list on a receiver whose STATIC type is a partial holder.
  *
  * A HIT is a selection `get` with no term parameters on a receiver whose static type derives from `scala.Option`
  * (`Some` included), `scala.util.Try`, a `scala.util.Either` left or right projection (deprecated, so unfixtured) or `java.util.Optional`.
  *
  * HOW IT FILTERS: a source `.get` row stands only where this pass hits its path and line. A source the pass has no
  * TASTy for (no `--tasty-inputs`, a source not compiled into the given directories, a path the compiler recorded
  * differently) keeps every row: the filter fails closed, never open.
  */
object PartialGets {

  /** The holders whose `get` throws when there is nothing: matched by the full name (a module's `$` dropped) of one of the receiver type's base classes. The projections are deprecated, so no fixture compiles one without a suppression: their names are unverified against the compiler. */
  val Holders: Set[String] =
    Set("scala.Option", "scala.util.Try", "scala.util.Either.LeftProjection", "scala.util.Either.RightProjection", "java.util.Optional")

  private val What = ".get"

  /** What the pass read: the sources it has a compilation unit for, and the lines of them where a partial `get` stands. */
  final case class Reading(sources: Set[String], hits: Set[(String, Int)]) derives CanEqual {

    /** Whether a source `.get` row at `path`:`line` stands: the pass hit it, or has no TASTy for the source. */
    def confirms(path: String, line: Int): Boolean = !sources(path) || hits((path, line))

    /** The findings with each unconfirmed `.get` dropped; every other finding, and every finding of an unread source, stays. */
    def filter(findings: Map[String, Seq[Safety.Finding]]): Map[String, Seq[Safety.Finding]] =
      findings.map((path, found) => path -> found.filter(f => f.what != What || confirms(path, f.line)))

    def ++(other: Reading): Reading = Reading(sources ++ other.sources, hits ++ other.hits)
  }

  val Empty: Reading = Reading(Set.empty, Set.empty)

  /** What one compilation unit's TASTy holds; [[TastyRules]] reads it beside the other rules in one pass. */
  private[quality] def read(using quotes: Quotes)(root: Path, unit: quotes.reflect.Tree): Reading = {
    import quotes.reflect.*
    val unitSource = unit.pos.sourceFile.path
    val path = ListAppends.relative(root, unitSource)
    val found = Set.newBuilder[(String, Int)]
    val traverser = new TreeTraverser {
      override def traverseTree(tree: Tree)(owner: Symbol): Unit = {
        tree match {
          case select @ Select(receiver, "get") if partial(select, receiver) && tree.pos.sourceFile.path == unitSource =>
            found += path -> (tree.pos.startLine + 1)
          case _ => ()
        }
        super.traverseTree(tree)(owner)
      }
    }
    traverser.traverseTree(unit)(Symbol.spliceOwner)
    Reading(Set(path), found.result())
  }

  /** A `get` that takes no term arguments, on a partial holder. */
  private def partial(using quotes: Quotes)(select: quotes.reflect.Select, receiver: quotes.reflect.Term): Boolean = {
    import quotes.reflect.*
    val receiverType = receiver.tpe.widen.dealias
    !(receiverType =:= TypeRepr.of[Nothing]) && !(receiverType =:= TypeRepr.of[Null]) &&
    select.symbol.paramSymss.flatten.forall(_.isTypeParam) &&
    receiverType.baseClasses.exists(c => Holders(c.fullName.replace("$", "")))
  }
}
