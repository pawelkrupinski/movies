package ratchets.quality

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*
import scala.meta.*
import scala.meta.transversers.XtensionCollectionLikeUI

import ratchets.config.MeasureRules
import ratchets.quality.QualityReport.SourceFile

/**
 * THE PORTS' DECORATORS (opt-in: a consumer's `quality/baselines/port-rules.tsv`; none, no rows): a PORT is a trait whose
 * implementations stack as a chain -- its cross-cutting concerns (pacing, retries, a journal) are decorators over a
 * forwarding base. Each is registered by a `port` row ([[Port]]), and the row brings these rules. Read from a source's
 * scalameta tree (no types: by the syntax, a parent or type by its simple name), per source:
 *
 *   port-bare-impl        a class, object, trait or anonymous instance whose parents name the port's trait (or a variant
 *                         of it) and not its FORWARDING BASE: a wrapper over the bare trait drops the members it does not
 *                         override. The port's own types, its named TRANSPORTS (what performs the IO) and its named pure
 *                         FAKES are none.
 *   private-transport     a transport built by hand (one of the port's transport constructors, `HttpClient.newBuilder`)
 *                         outside a type named a transport of it: a client takes the port injected.
 *   port-subclass-client  a type named `...Client` whose parents name the port's trait, a variant or its base: a client
 *                         holds the port, it is no link of the chain.
 *
 * Measured over the production sources and every test tree that may hold a link of a chain -- each module's
 * `src/test`, `src/it` and `src/fixtures` Scala and the test kits (`test-kit-module` rows); a source naming none of a
 * port's types or constructors is not parsed. Each kind is limit 0.
 */
object PortDecorators {

  val Kinds: Seq[String] = Seq("port-bare-impl", "private-transport", "port-subclass-client")

  /** The trees measured beside the production sources: a module's test code and fixtures. */
  val TestTrees: Seq[String] = Seq("src/test/scala", "src/it/scala", "src/fixtures/scala")

  /** A registered port: its trait first, then its variants; its forwarding base; the types performing its IO; its pure fakes;
   *  the calls building a transport (`HttpClient.newBuilder`: a qualifier's simple name, then the method). */
  final case class Port(traits: Seq[String], base: String, transports: Set[String], fakes: Set[String], constructors: Seq[(String, String)]) {
    def name: String = traits.headOption.getOrElse(base)
    /** The names a source must mention to be measured for this port. */
    def words: Seq[String] = traits ++ constructors.map(_._1) :+ base
    private[quality] def own: Set[String] = traits.toSet + base
  }

  /** The port table, under the repository root (absent: no port, no rows). */
  val DeclaredPath: String = "quality/baselines/port-rules.tsv"

  /** The `port` rows of the port table:
   *  `port<TAB><trait> <variant>...<TAB><base><TAB><transport>...<TAB><fake>...<TAB><Type.constructor>...<TAB><why>`. */
  def registry(designRules: Seq[String]): Seq[Port] =
    designRules.filterNot(_.startsWith("#")).map(_.split("\t", -1).toSeq).collect {
      case Seq("port", traits, base, transports, fakes, constructors, _*) =>
        Port(words(traits), base.trim, words(transports).toSet, words(fakes).toSet, words(constructors).map { c =>
          val dot = c.lastIndexOf('.')
          require(dot > 0, s"port-rules.tsv: a port's transport constructor is `<Type>.<method>`: $c")
          c.take(dot) -> c.drop(dot + 1)
        })
    }

  private def words(cell: String): Seq[String] = cell.trim.split("\\s+").toSeq.filter(_.nonEmpty)

  /** Every source measured: the production ones and the test trees', the measures' fixtures aside. Sorted by path. */
  def sources(root: Path, rules: MeasureRules): Seq[SourceFile] = {
    val listed = Files.list(root)
    val modules = try listed.iterator.asScala.filter(Files.isDirectory(_)).toList finally listed.close()
    val trees = modules.flatMap(m => TestTrees.map(m.resolve(_))) ++
      rules.testKitModules.map(k => root.resolve(k).resolve("src/main/scala"))
    val tests = trees.distinct.filter(Files.isDirectory(_)).flatMap { tree =>
      val walk = Files.walk(tree)
      try walk.iterator.asScala.filter(p => Files.isRegularFile(p) && p.toString.endsWith(".scala")).toList
      finally walk.close()
    }.map(p => SourceFile(root.relativize(p).toString, new String(Files.readAllBytes(p), StandardCharsets.UTF_8)))
    (QualityReport.productionSources(root, rules) ++ tests).distinctBy(_.path).sortBy(_.path)
  }

  /** The registered ports of the port table under `root`; none when it is absent. */
  def declared(root: Path): Seq[Port] = {
    val file = root.resolve(DeclaredPath)
    if (!Files.isRegularFile(file)) Nil
    else registry(new String(Files.readAllBytes(file), StandardCharsets.UTF_8).linesIterator.toSeq)
  }

  /** Each source's findings by kind: (kind, path) -> findings; a source mentioning no port's word is not parsed, and one
   *  scalameta cannot read fails the measure, naming it (a source left out would be a hole in the ratchet). */
  def measure(sources: Seq[SourceFile], ports: Seq[Port]): Map[String, Map[String, Seq[Safety.Finding]]] = {
    val words = ports.flatMap(_.words).distinct
    val read = sources.filter(s => words.exists(s.text.contains)).map(s => s.path -> MethodMeasures.parse(s.path, s.text))
    val errors = read.collect { case (_, Left(error)) => error }
    if (errors.nonEmpty) throw new IllegalStateException(s"ports: cannot parse ${errors.size} source(s):\n${errors.mkString("\n")}")
    val found = read.collect { case (path, Right(tree)) => path -> of(tree, ports) }
    Kinds.map(kind => kind -> found.map { case (path, byKind) => path -> byKind.getOrElse(kind, Nil) }.filter(_._2.nonEmpty).toMap).toMap
  }

  /** One tree's findings, by kind, in source order. */
  def of(tree: Tree, ports: Seq[Port]): Map[String, Seq[Safety.Finding]] = {
    val found = tree.collect {
      case t: Template => ports.flatMap(port => templateFindings(t, port))
      case s @ Term.Select(qualifier, Term.Name(method)) =>
        ports.flatMap(port => port.constructors.collect {
          case (tpe, m) if m == method && simple(qualifier) == tpe && !insideTransport(s, port) =>
            "private-transport" -> Safety.Finding(line(s), s"$tpe.$m outside ${port.name}'s transports")
        })
    }.flatten
    found.groupBy(_._1).map { case (kind, each) => kind -> each.map(_._2).sortBy(_.line) }
  }

  private def templateFindings(t: Template, port: Port): Seq[(String, Safety.Finding)] = {
    val parents = t.inits.map(i => typeName(i.tpe))
    val owner   = ownerName(t)
    val ofPort  = parents.exists(port.traits.contains)
    val bare    = ofPort && !parents.contains(port.base) && !owner.exists(o => port.own(o) || port.transports(o) || port.fakes(o))
    val client  = (ofPort || parents.contains(port.base)) && owner.exists(_.endsWith("Client"))
    val named   = owner.getOrElse("an anonymous instance")
    Seq(
      Option.when(bare)("port-bare-impl" -> Safety.Finding(line(t), s"$named extends ${port.name}, not ${port.base}")),
      Option.when(client)("port-subclass-client" -> Safety.Finding(line(t), s"$named subclasses ${port.name}: inject it"))).flatten
  }

  /** The name of the type a template defines; None for an anonymous instance (`new HttpFetch { ... }`). */
  private def ownerName(t: Template): Option[String] = t.parent.collect {
    case c: Defn.Class  => c.name.value
    case o: Defn.Object => o.name.value
    case r: Defn.Trait  => r.name.value
  }

  /** Whether a tree lies inside a type named one of the port's transports. */
  private def insideTransport(t: Tree, port: Port): Boolean =
    Iterator.iterate(t.parent)(_.flatMap(_.parent)).takeWhile(_.nonEmpty).flatten.exists {
      case c: Defn.Class  => port.transports(c.name.value)
      case o: Defn.Object => port.transports(o.name.value)
      case r: Defn.Trait  => port.transports(r.name.value)
      case _              => false
    }

  private def line(t: Tree): Int = t.pos.startLine + 1

  private def simple(t: Term): String = t match {
    case Term.Name(name)                 => name
    case Term.Select(_, Term.Name(name)) => name
    case _                               => ""
  }

  private def typeName(t: Type): String = t match {
    case Type.Name(name)                 => name
    case Type.Select(_, Type.Name(name)) => name
    case a: Type.Apply                   => typeName(a.tpe)
    case _                               => ""
  }

  /** The rows: each kind's limit 0, then one row a source and kind with any instance (its count). */
  def rows(found: Map[String, Map[String, Seq[Safety.Finding]]]): Seq[String] =
    Kinds.flatMap(kind => SafetyRows.perSource(kind, found.getOrElse(kind, Map.empty)))

  /** One line an instance: why its row counts (bin/ratchet-explain). */
  def explained(found: Map[String, Map[String, Seq[Safety.Finding]]]): Seq[String] =
    Kinds.flatMap(kind => SafetyRows.perSourceExplained(kind, found.getOrElse(kind, Map.empty)))
}
