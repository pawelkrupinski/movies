package quality

/**
 * THE SAFETY ROWS ([[Safety]]'s findings, as scripts/ci/quality_ratchet.py's `safety` ratchet holds them to
 * test/resources/scala-safety-baseline.tsv):
 *
 *   swallowed-error    <path>:<Owner.method>       the errors the method swallows; limit 0
 *   partial-call       <path>                      the source's partial or unsafe calls; limit 0
 *   boolean-parameter  <path>:<Owner.method|.this> the Boolean parameters switching a def's or constructor's behaviour; limit 0
 *   parameters         <path>:<Owner.method|.this> its explicit parameters, past the limit 6
 *
 * and `explained`: one `<kind><TAB><key><TAB>finding<TAB><path>:<line><TAB><what>` line for each instance counted
 * (scripts/ratchet-explain reads them).
 */
object SafetyRows {

  val Limits: Seq[(String, Int)] = Seq("swallowed-error" -> 0, "partial-call" -> 0, "boolean-parameter" -> 0, "parameters" -> 6)
  private val ParameterLimit = 6

  /** One key's instances of one kind, and its value: how many (`parameters`: the parameters it takes). */
  final case class Counted(kind: String, key: String, path: String, found: Seq[Safety.Finding], value: Int)

  /** Every key with an instance of a kind, by kind and key. */
  def counted(m: QualityReport.Measurement): Seq[Counted] = {
    val methods = m.methods.values.flatten.toSeq
    val constructors = m.constructors.toSeq.flatMap { case (path, cs) => cs.map { case (key, c) => (path, key, c) } }
    def pathOf(key: String): String = key.takeWhile(_ != ':')
    def each(kind: String, key: String, path: String, found: Seq[Safety.Finding]) = Counted(kind, key, path, found, found.size)
    def parameters(key: String, path: String, line: Int, n: Int) =
      Counted("parameters", key, path, if (n > ParameterLimit) Seq(Safety.Finding(line, s"$n parameters")) else Nil, n)
    val all =
      methods.map(x => each("swallowed-error", x.key, pathOf(x.key), x.method.swallowed)) ++
        m.partialCalls.toSeq.map { case (path, found) => each("partial-call", path, path, found) } ++
        methods.map(x => each("boolean-parameter", x.key, pathOf(x.key), x.method.signature.booleans)) ++
        constructors.map { case (path, key, c) => each("boolean-parameter", key, path, c.signature.booleans) } ++
        methods.map(x => parameters(x.key, pathOf(x.key), x.method.startLine, x.method.signature.parameters)) ++
        constructors.map { case (path, key, c) => parameters(key, path, c.line, c.signature.parameters) }
    all.filter(_.found.nonEmpty).sortBy(c => (c.kind, c.key))
  }

  /** The limit rows, then a row for every key with an instance. */
  def rows(m: QualityReport.Measurement): Seq[String] =
    Limits.map { case (kind, limit) => s"limit\t$kind\t$limit" } ++ counted(m).map(c => s"${c.kind}\t${c.key}\t${c.value}")

  /** One line an instance: why its row counts (scripts/ratchet-explain). */
  def explained(m: QualityReport.Measurement): Seq[String] =
    counted(m).flatMap(c => c.found.map(f => s"${c.kind}\t${c.key}\tfinding\t${c.path}:${f.line}\t${f.what}"))

  /** A per-source kind's rows (string-id, hand-json): its limit 0, then each source with an instance and how many. */
  def perSource(kind: String, found: Map[String, Seq[Safety.Finding]]): Seq[String] =
    s"limit\t$kind\t0" +: found.toSeq.filter(_._2.nonEmpty).sortBy(_._1).map { case (path, each) => s"$kind\t$path\t${each.size}" }

  /** A per-source kind's instances, one line each: why its row counts (scripts/ratchet-explain). */
  def perSourceExplained(kind: String, found: Map[String, Seq[Safety.Finding]]): Seq[String] =
    found.toSeq.sortBy(_._1).flatMap { case (path, each) => each.map(f => s"$kind\t$path\tfinding\t$path:${f.line}\t${f.what}") }
}
