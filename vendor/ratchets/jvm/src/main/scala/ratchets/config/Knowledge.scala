package ratchets.config

import java.nio.charset.StandardCharsets
import scala.io.Source

/** What the measures know about the libraries a repository uses, read from data and never from code: the always-on
  * `jdk` profile (the JDK and Scala standard library) and each framework profile a consumer enables with a `profile` row
  * of its `measure-rules.tsv` (`profile<TAB>zio,quill<TAB>why`). A profile is one resource file,
  * `ratchets/profiles/<name>.tsv`, of `kind<TAB>value[<TAB>value]` rows:
  *
  *   - `stateful <prefix>` a library type whose instance is state or a door to the world: a field of one is state;
  *   - `parent <prefix>` a library trait a class takes state or the world from by extending it (a logger mixin);
  *   - `effect-call <prefix>` a call (`owner#method`; a prefix ending in `.` or `#` names a package or a class) that
  *     reaches the world on its own;
  *   - `log-call <prefix>` a logging, metrics or error-reporting call: an effect, never the one that makes a method mixed;
  *   - `client-call <prefix>` a vendor SDK's service call, each of which makes a request;
  *   - `driver-run <owner> <methods>` the calls of a driver that run a request: `owner` is a package prefix when it ends in
  *     `.`, a glob over the class name when it holds a `*` (any run of characters; an object's trailing `$` is ignored:
  *     `com.mongodb.*MongoCollection`), else one class; `methods` are comma separated, a trailing `*` makes a name prefix,
  *     and a name or prefix led by `-` is left out (`*,-get*,-name`: every call but the getters and `name`);
  *   - `dynamic-run <prefix>` a dynamic statement's run, IO the effect sites do not see yet;
  *   - `route-builder <prefix>` a package whose `toRoute*` / `serverLogic*` calls turn a request handler into a route;
  *   - `environment-touch <prefix>` a call that loads configuration from the environment;
  *   - `sql-quote <name>` / `sql-lift <name>` the functions whose argument is SQL, and the one lifting a value out of it;
  *   - `endpoint-name <name>` / `endpoint-suffix <suffix>` the names of endpoint definitions, whose `.get` is no Option's,
  *     and `endpoint-qualifier <name>` the name a selection of an `endpoint-name` must be qualified by (`config.endpoint` is
  *     a field, `tapir.endpoint` the definition);
  *   - `request-builder <name>` a name starting an HTTP request, whose `.get` is a verb;
  *   - `higher-order <name>` a call a lookup's `get` is handed to as a function (`ids.mapZIO(repo.get)`);
  *   - the hand-parsed JSON measure's names (quality.HandJson; it runs only when a profile names a `json-lookup`):
  *     `json-lookup <operator>` a lookup of a JSON value's field (`\`), `json-path-root <name>` the root of a path a
  *     decoder is built from (whose lookups are the mapping itself), `json-node-type <type>` a raw JSON node type,
  *     `json-node-extractor <name>` a node pattern, `json-decode <method>` a decode into a type, `json-decoder-type <type>`
  *     a decoder being defined (a node match or raw decode inside one is a lenient scalar decoder),
  *     `json-decoder-method <name>` a method defining one, `json-parse <Object.method>` a parse of text into a node.
  *
  * A repository that enables no profile gets the JDK's knowledge alone: nothing here names a consumer or a framework.
  * An unknown profile, an unknown row kind or a row of the wrong shape is an error naming the file and line.
  */
final case class Knowledge(
    profiles: Seq[String],
    statefulTypes: Seq[String],
    collaboratorParents: Seq[String],
    effectCalls: Seq[String],
    logCalls: Seq[String],
    clientCalls: Seq[String],
    driverRuns: Seq[Knowledge.DriverRun],
    dynamicRuns: Seq[String],
    routeBuilders: Seq[String],
    environmentTouches: Seq[String],
    sql: Knowledge.SqlNames,
    endpoints: Knowledge.EndpointNames,
    requestBuilders: Set[String],
    higherOrder: Set[String],
    json: Knowledge.JsonNames = Knowledge.JsonNames.Empty) {

  /** The owners whose requests only [[driverRuns]] count as IO. */
  def driverOwners: Seq[String] = driverRuns.map(_.owner)

  /** Whether a driver call (`owner#method`) runs a request. */
  def isDriverRun(call: String): Boolean = {
    val hash = call.indexOf('#')
    hash >= 0 && {
      val owner = call.substring(0, hash)
      val name = call.substring(hash + 1).stripSuffix("()")
      driverRuns.exists(_.runs(owner, name))
    }
  }

  /** The knowledge of this and `other` together (profiles in this order, then the other's). */
  def ++(other: Knowledge): Knowledge = Knowledge(
    (profiles ++ other.profiles).distinct,
    statefulTypes ++ other.statefulTypes,
    collaboratorParents ++ other.collaboratorParents,
    effectCalls ++ other.effectCalls,
    logCalls ++ other.logCalls,
    clientCalls ++ other.clientCalls,
    driverRuns ++ other.driverRuns,
    dynamicRuns ++ other.dynamicRuns,
    routeBuilders ++ other.routeBuilders,
    environmentTouches ++ other.environmentTouches,
    Knowledge.SqlNames(sql.quote ++ other.sql.quote, sql.lift ++ other.sql.lift),
    Knowledge.EndpointNames(
      endpoints.names ++ other.endpoints.names,
      endpoints.suffixes ++ other.endpoints.suffixes,
      endpoints.qualifiers ++ other.endpoints.qualifiers),
    requestBuilders ++ other.requestBuilders,
    higherOrder ++ other.higherOrder,
    json ++ other.json)
}

object Knowledge {

  /** A driver's request-running calls: `owner` (a package prefix ending in `.`, a glob holding a `*`, else one class) and
    * its method names (a trailing `*` a prefix; one led by `-` left out of the rest).
    */
  final case class DriverRun(owner: String, methods: Seq[String]) {
    private val (excluded, included) = methods.partition(_.startsWith("-"))
    private lazy val ownerGlob: java.util.regex.Pattern =
      java.util.regex.Pattern.compile(owner.split("\\*", -1).map(java.util.regex.Pattern.quote).mkString(".*"))
    private def named(patterns: Seq[String], name: String): Boolean =
      patterns.exists(m => if (m.endsWith("*")) name.startsWith(m.dropRight(1)) else name == m)
    private def owns(callOwner: String): Boolean =
      if (owner.contains("*")) ownerGlob.matcher(callOwner.stripSuffix("$")).matches
      else if (owner.endsWith(".")) callOwner.startsWith(owner)
      else callOwner == owner
    def runs(callOwner: String, name: String): Boolean =
      owns(callOwner) && named(included, name) && !named(excluded.map(_.drop(1)), name)
  }

  final case class SqlNames(quote: Set[String], lift: Set[String])

  /** The hand-parsed JSON measure's names ([[Knowledge]]'s `json-*` rows); none, no measure. */
  final case class JsonNames(
      lookups: Set[String],
      pathRoots: Set[String],
      nodeTypes: Set[String],
      nodeExtractors: Set[String],
      decodes: Set[String],
      decoderTypes: Set[String],
      decoderMethods: Set[String],
      parses: Set[(String, String)]) {
    def enabled: Boolean = lookups.nonEmpty
    def ++(other: JsonNames): JsonNames = JsonNames(
      lookups ++ other.lookups,
      pathRoots ++ other.pathRoots,
      nodeTypes ++ other.nodeTypes,
      nodeExtractors ++ other.nodeExtractors,
      decodes ++ other.decodes,
      decoderTypes ++ other.decoderTypes,
      decoderMethods ++ other.decoderMethods,
      parses ++ other.parses)
  }

  object JsonNames {
    val Empty: JsonNames = JsonNames(Set.empty, Set.empty, Set.empty, Set.empty, Set.empty, Set.empty, Set.empty, Set.empty)
  }

  final case class EndpointNames(names: Set[String], suffixes: Seq[String], qualifiers: Set[String]) {
    def matches(name: String): Boolean = names(name) || suffixes.exists(name.endsWith)
  }

  /** The always-on profile. */
  val AlwaysOn: String = "jdk"

  private val Kinds =
    Set(
      "stateful", "parent", "effect-call", "log-call", "client-call", "driver-run", "dynamic-run", "route-builder",
      "environment-touch", "sql-quote", "sql-lift", "endpoint-name", "endpoint-suffix", "endpoint-qualifier", "request-builder", "higher-order",
      "json-lookup", "json-path-root", "json-node-type", "json-node-extractor", "json-decode", "json-decoder-type",
      "json-decoder-method", "json-parse")

  private def resource(name: String): Seq[String] = {
    val path = s"/ratchets/profiles/$name.tsv"
    val stream = Option(getClass.getResourceAsStream(path)).getOrElse(
      throw new IllegalArgumentException(s"measure-rules.tsv: unknown profile `$name` (no resource $path)"))
    val source = Source.fromInputStream(stream, StandardCharsets.UTF_8.name)
    try source.getLines().toList
    finally source.close()
  }

  /** The knowledge of the profiles `names` and the always-on one; an unknown name is an error. */
  def of(names: Seq[String]): Knowledge =
    (AlwaysOn +: names.filterNot(_ == AlwaysOn)).distinct.map(profile).reduceOption(_ ++ _).getOrElse(profile(AlwaysOn))

  /** What no profile adds: the JDK's alone. */
  lazy val Base: Knowledge = of(Nil)

  /** One profile's file read. */
  def profile(name: String): Knowledge = parse(name, resource(name))

  def parse(name: String, lines: Seq[String]): Knowledge = {
    val rows = lines.zipWithIndex.filterNot { case (l, _) => l.trim.isEmpty || l.startsWith("#") }.map { case (l, i) =>
      checkedRow(name, l, i + 1)
    }
    def values(kind: String): Seq[String] = rows.collect { case r if r.headOption.contains(kind) => r(1) }
    Knowledge(
      Seq(name),
      values("stateful"),
      values("parent"),
      values("effect-call"),
      values("log-call"),
      values("client-call"),
      rows.collect { case r if r.headOption.contains("driver-run") => DriverRun(r(1), r(2).split(',').toSeq) },
      values("dynamic-run"),
      values("route-builder"),
      values("environment-touch"),
      SqlNames(values("sql-quote").toSet, values("sql-lift").toSet),
      EndpointNames(values("endpoint-name").toSet, values("endpoint-suffix"), values("endpoint-qualifier").toSet),
      values("request-builder").toSet,
      values("higher-order").toSet,
      JsonNames(
        values("json-lookup").toSet,
        values("json-path-root").toSet,
        values("json-node-type").toSet,
        values("json-node-extractor").toSet,
        values("json-decode").toSet,
        values("json-decoder-type").toSet,
        values("json-decoder-method").toSet,
        values("json-parse").map(call => parseCall(name, call)).toSet
      ))
  }

  /** One profile row split into its fields; an unknown kind or a row of the wrong width is an error naming the line. */
  private def checkedRow(name: String, line: String, number: Int): Seq[String] = {
    val row = line.split("\t", -1).toSeq
    val kind = row.headOption.getOrElse("")
    if (!Kinds(kind)) throw new IllegalArgumentException(s"profile $name line $number: unknown row kind `$kind`")
    val width = if (kind == "driver-run") 3 else 2
    if (row.size != width || row.drop(1).exists(_.trim.isEmpty))
      throw new IllegalArgumentException(s"profile $name line $number: expected $width tab-separated fields in `${line.trim}`")
    row
  }

  /** A `json-parse` value `<Object>.<method>` as its two halves. */
  private def parseCall(name: String, call: String): (String, String) = {
    val dot = call.lastIndexOf('.')
    if (dot <= 0) throw new IllegalArgumentException(s"profile $name: a `json-parse` row is `<Object>.<method>`, not `$call`")
    call.take(dot) -> call.drop(dot + 1)
  }
}
