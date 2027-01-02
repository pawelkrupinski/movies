package ratchets.quality

import scala.collection.mutable

/** THE `pass-through` KINDS (opt-in: the measure rules' `opt-in<TAB>pass-through` row): a value a method takes only to hand
  * it on, unread, to the next method, and that one to the next, until a method deep down reads it. The chain's methods
  * carry a parameter they have no use for. Read from the compiled code of every module at once (a chain crosses modules),
  * over production sources. A FORWARDING FRAME is a method's parameter whose every use is an argument to another method
  * of the repository; a READING FRAME is one the body reads (a member called on it, a library call, a constructor). A
  * chain starts at a forwarding frame no other forwarding frame hands its value to, and follows the longest way down.
  *
  *   - `pass-through-type`: a TYPE more methods pass on than read: forwarding frames minus reading frames at least
  *     [[Limits.typeScore]], with a forward ratio of at least [[Limits.typeRatio]]. One row a type, its forwarding frames
  *     the count. Its chains are not counted again by the other two kinds.
  *   - `pass-through-context`: a `using` (or context-bound) parameter, or a clock value (`java.time.Instant`,
  *     `LocalDate`), passed through [[Limits.contextFrames]] or more forwarding frames. Passing today's date down is the
  *     read-once rule at work: cut the chain by computing what the deep method needs near the root and passing that,
  *     never by reading the clock again further down.
  *   - `pass-through-chain`: any other value passed through [[Limits.chainFrames]] or more forwarding frames that do
  *     work of their own. A thin wrapper (its body one call, no branch) does not count, nor a frame whose other
  *     parameters it does not use (the value is then the operation's own subject, not a value carried beside it).
  *
  * A chain both chain kinds catch counts once, as context. One row a source (the head's), one hit a chain.
  */
object PassThroughs {

  val Kind: String = "pass-through"
  val TypeKind: String = "pass-through-type"
  val ContextKind: String = "pass-through-context"
  val ChainKind: String = "pass-through-chain"

  /** The clock values the context kind holds as tightly as a `using` parameter. */
  val ClockTypes: Set[String] = Set("java.time.Instant", "java.time.LocalDate")

  /** Where each kind starts counting (read by hand on two applications, 2027-01-02: a type scoring 20 or more with a ratio
    * of 0.6 was a real tramp on one and the other's one such type was not; chains of four working frames were real on
    * both far more often than shorter ones).
    */
  final case class Limits(typeScore: Int, typeRatio: Double, contextFrames: Int, chainFrames: Int) derives CanEqual

  object Limits {
    val Default: Limits = Limits(typeScore = 20, typeRatio = 0.6, contextFrames = 2, chainFrames = 4)
  }

  /** How a parameter is passed: written at each call, or by the compiler (`using`, `implicit`, a context bound). */
  private[quality] enum Passing derives CanEqual {
    case Explicit
    case Context
  }

  /** A method with a body or without: `calls` and `branches` tell a thin wrapper. */
  private[quality] final case class Method(
      key: String,
      path: String,
      line: Int,
      name: String,
      shape: Shape,
      calls: Int,
      branches: Int)

  /** What kind of method it is, for the measure: only a plain one with a body can be a frame. */
  private[quality] enum Shape derives CanEqual {
    case Plain
    case Abstract
    case Override
    case Constructor
  }

  /** A term parameter, by its method's key and its position over every clause. */
  private[quality] final case class Parameter(method: String, index: Int, name: String, shown: String, typeName: String, passing: Passing)

  /** One use of a parameter: handed to a method as its `index`th argument, or read. */
  private[quality] enum Use derives CanEqual {
    case Forward(callee: String, index: Int)
    case Read
  }

  private[quality] final case class Used(method: String, index: Int, use: Use)

  /** What the compiled code says, module by module; the measure reads every module's together. */
  private[quality] final case class Facts(methods: Vector[Method], parameters: Vector[Parameter], uses: Vector[Used]) {
    def ++(more: Facts): Facts = Facts(methods ++ more.methods, parameters ++ more.parameters, uses ++ more.uses)
  }

  private[quality] object Facts {
    val Empty: Facts = Facts(Vector.empty, Vector.empty, Vector.empty)
  }

  /** A type's frames over the production sources (at least one forwarding): the per-type report, ranked by `score`. */
  final case class Ranked(shown: String, forwarding: Int, reading: Int, firstPath: String, firstLine: Int) {
    def score: Int = forwarding - reading

    def ratio: Double = forwarding.toDouble / (forwarding + reading)
  }

  /** One chain a kind counts, at its head's source line. */
  final case class Chain(kind: String, path: String, line: Int, what: String)

  /** The kinds' findings: the types found, the chains counted, and every type ranked (the report). */
  final case class Measured(types: Seq[Ranked], chains: Seq[Chain], ranked: Seq[Ranked])

  private final case class Node(method: String, index: Int) derives CanEqual

  /** The findings over `production` sources. */
  private[quality] def measure(facts: Facts, production: Set[String], limits: Limits): Measured = {
    val graph = new Graph(facts, production)
    val ranked = graph.ranked
    val found = ranked.filter(r => r.score >= limits.typeScore && r.ratio >= limits.typeRatio)
    val foundTypes = found.map(_.shown).toSet
    val chains = graph.heads.flatMap { head =>
      val frames = graph.longestFrom(head)
      val parameter = graph.parameters(head)
      Option.unless(foundTypes(parameter.shown))(kindOf(graph, parameter, frames, limits)).flatten.map { kind =>
        val method = graph.methods(head.method)
        Chain(kind, method.path, method.line, described(graph, parameter, frames, kind))
      }
    }
    Measured(found, chains, ranked)
  }

  private def kindOf(graph: Graph, parameter: Parameter, frames: Vector[Node], limits: Limits): Option[String] =
    if ((parameter.passing == Passing.Context || ClockTypes(parameter.typeName)) && frames.size >= limits.contextFrames)
      Some(ContextKind)
    else Option.when(frames.count(graph.working) >= limits.chainFrames)(ChainKind)

  private def described(graph: Graph, parameter: Parameter, frames: Vector[Node], kind: String): String = {
    val names = frames.map(frame => graph.methods(frame.method).name).mkString(" -> ")
    val remedy =
      if (kind == ContextKind)
        "compute what the deep method needs near the root and pass that (never read the clock again further down), or hold it where it is read"
      else "hold it in the object that reads it, or pass what the deep method needs where it is known"
    s"${parameter.name}: ${parameter.shown}: passed on unread through ${frames.size} methods ($names): $remedy"
  }

  /** The forwarding frames over the production sources and what hands to what. */
  private final class Graph(facts: Facts, production: Set[String]) {
    val methods: Map[String, Method] = facts.methods.map(method => method.key -> method).toMap
    val parameters: Map[Node, Parameter] = facts.parameters.map(p => Node(p.method, p.index) -> p).toMap
    private val uses: Map[Node, Vector[Use]] = facts.uses.groupBy(u => Node(u.method, u.index)).map((node, us) => node -> us.map(_.use))
    private val usedIndexes: Map[String, Set[Int]] = uses.keys.groupBy(_.method).map((method, nodes) => method -> nodes.map(_.index).toSet)

    private def held(node: Node): Boolean = methods.get(node.method).exists(m => production(m.path))

    /** A parameter's callees, when every use hands it on to a repository method's parameter (other than itself). */
    private def own(node: Node): Vector[Use] = uses.getOrElse(node, Vector.empty).filterNot {
      case Use.Forward(callee, index) => Node(callee, index) == node
      case Use.Read                   => false
    }

    private def forwardedTo(node: Node): Option[Vector[Node]] = {
      val own = this.own(node)
      val targets = own.collect { case Use.Forward(callee, index) if parameters.contains(Node(callee, index)) => Node(callee, index) }
      Option.when(targets.size == own.size)(targets.distinct.sortBy(n => (n.method, n.index)))
    }

    private def plain(node: Node): Boolean = methods.get(node.method).exists(_.shape == Shape.Plain)

    private val statuses: Map[Node, Option[Vector[Node]]] =
      parameters.keys.filter(node => plain(node) && held(node) && own(node).nonEmpty).map(node => node -> forwardedTo(node)).toMap

    /** Every forwarding frame of the production sources and the frames it hands to. */
    private val forwards: Map[Node, Vector[Node]] = statuses.collect { case (node, Some(targets)) => node -> targets }

    private val next: Map[Node, Vector[Node]] =
      forwards.map((node, targets) => node -> targets.filter(forwards.contains))

    val heads: Seq[Node] = {
      val handedTo = next.values.flatten.toSet
      forwards.keys.filterNot(handedTo).toSeq.sortBy(node => (methods(node.method).path, methods(node.method).line, node.index))
    }

    /** A frame doing work of its own: its method is no thin wrapper, and uses another of its parameters. */
    def working(node: Node): Boolean = {
      val method = methods(node.method)
      val thin = method.calls <= 1 && method.branches == 0
      // a frame's own parameter is used, so its method is always in usedIndexes
      !thin && usedIndexes(node.method).exists(_ != node.index)
    }

    private val longest = mutable.HashMap.empty[Node, Vector[Node]]

    /** The longest way down from `node`, each frame once (a cycle ends it). Memoised over one measure, one thread. */
    def longestFrom(node: Node): Vector[Node] = down(node, Set.empty)

    private def down(node: Node, onTheWay: Set[Node]): Vector[Node] =
      longest.getOrElse(node, {
        // every frame has its row in `next`, if an empty one
        val below = next(node).filterNot(onTheWay).map(down(_, onTheWay + node))
        val way = node +: below.filterNot(_.contains(node)).maxByOption(_.size).getOrElse(Vector.empty)
        longest(node) = way
        way
      })

    /** Every type's forwarding and reading frames, by score, then by name. */
    def ranked: Seq[Ranked] = {
      val byType = statuses.toSeq.groupBy((node, _) => parameters(node).shown)
      byType.toSeq.flatMap { (shown, nodes) =>
        val forwarding = nodes.collect { case (node, Some(_)) => node }
        Option.when(forwarding.nonEmpty) {
          val first = forwarding.map(node => methods(node.method)).minBy(m => (m.path, m.line))
          Ranked(shown, forwarding.size, nodes.size - forwarding.size, first.path, first.line)
        }
      }.sortBy(r => (-r.score, r.shown))
    }
  }

  /** The kinds' rows: the floor's count, the three limits, a row a found type (its forwarding frames), then a row a
    * source holding a chain (its count), kind by kind.
    */
  def rows(measured: Measured, tastyFiles: Int): Seq[String] = {
    def perSource(kind: String) =
      measured.chains.filter(_.kind == kind).groupBy(_.path).toSeq.sortBy(_._1).map((path, chains) => s"$kind\t$path\t${chains.size}")
    Seq(
      s"scanned\t$Kind-tasty-files\t$tastyFiles",
      s"limit\t$TypeKind\t0",
      s"limit\t$ContextKind\t0",
      s"limit\t$ChainKind\t0") ++
      measured.types.map(found => s"$TypeKind\t${found.shown}\t${found.forwarding}") ++ perSource(ContextKind) ++ perSource(ChainKind)
  }

  /** One line a finding, what bin/ratchet-explain reads. */
  def explained(measured: Measured): Seq[String] =
    measured.types.map { found =>
      s"$TypeKind\t${found.shown}\tfinding\t${found.firstPath}:${found.firstLine}\t${found.shown}: passed on unread by " +
        s"${found.forwarding} methods, read by ${found.reading}: hold it in the objects that read it, or pass what they need"
    } ++ measured.chains.map(chain => s"${chain.kind}\t${chain.path}\tfinding\t${chain.path}:${chain.line}\t${chain.what}")

  /** The per-type report: every type more methods pass on than read, ranked. */
  def report(measured: Measured, limits: Limits): Seq[String] = {
    val shown = measured.ranked.filter(_.score > 0)
    if (shown.isEmpty) Nil
    else
      Seq(
        "",
        "## Pass-through by type",
        "",
        s"Production parameter types by forwarding frames minus reading frames; a type at ${limits.typeScore}+ with a forward " +
          s"ratio of ${limits.typeRatio}+ is a `$TypeKind` finding.",
        "",
        "| type | forwarding | reading | forwarding minus reading | forward ratio |",
        "|---|---:|---:|---:|---:|") ++
        shown.map(r => s"| `${r.shown}` | ${r.forwarding} | ${r.reading} | ${r.score} | ${String.format(java.util.Locale.ROOT, "%.2f", r.ratio)} |")
  }
}
