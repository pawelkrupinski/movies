package ratchets.bytecode

/** A captured [[ExemptionSlack.Subject]] as text (`sbt "couplingExemptionSlack <markdown out> <capture dir>"` writes
  * one `<class>.tsv` per class read, plus the route interpreter's class file as `EndpointInterpreter.tsv`), so
  * ExemptionSlackSpec replays real classes as they were at a commit -- classes later cut or deleted included. A capture
  * holds exactly what ExemptionSlack reads: the targets, each binary name that maps to one, the hands-out pairs, the
  * required seams, the held fan-outs the sum reads, and the class files' fields and methods with their uses and calls
  * narrowed to the binary names that map (nothing else of them is read).
  *
  * Lines are tab-separated, a set space-separated (binary names, descriptors and method names hold no space):
  * `subject <class> <frozen | exemption KIND>`, `target <t>`, `required <t> <why>`, `maps <binary> <t>`, `hands-out
  * <provider> <collaborator>`, `fan-out <class> <targets>`, then per class file `class <name>`, its `field <name>
  * <static> <final> <types>` and `method <name> <descriptor> <private> <uses> <calls>` lines.
  */
object ExemptionSlackCapture {

  private def set(xs: Iterable[String]): String = xs.toSeq.sorted.mkString(" ")
  private def unset(s: String): Set[String] = s.split(" ").filter(_.nonEmpty).toSet

  /** `compiled` as `class`/`field`/`method` lines, each name kept only when `keep` holds for it (a call by its owner).
    */
  def compiledLines(compiled: Seq[ClassReferences.Compiled], keep: String => Boolean): Seq[String] =
    compiled.sortBy(_.name).flatMap { c =>
      s"class\t${c.name}" +:
        (c.shape.fields.map(f => s"field\t${f.name}\t${f.isStatic}\t${f.isFinal}\t${set(f.types.filter(keep))}") ++
          c.shape.methods.map(m =>
            Seq(
              "method",
              m.name,
              m.descriptor,
              m.isPrivate.toString,
              set(m.uses.filter(keep)),
              set(m.calls.filter(call => keep(call.takeWhile(_ != '#'))))).mkString("\t")))
    }

  /** The class files the `class`/`field`/`method` lines of `lines` describe (other lines ignored). */
  def readCompiled(lines: Seq[String]): Seq[ClassReferences.Compiled] = {
    val out = Seq.newBuilder[ClassReferences.Compiled]
    var current: Option[(String, Vector[ClassReferences.Field], Vector[ClassReferences.Method])] = None
    def flush(): Unit = current.foreach { case (name, fields, methods) =>
      out += ClassReferences.Compiled(
        name,
        methods.flatMap(_.uses).toSet,
        ClassReferences.Shape.empty.copy(fields = fields, methods = methods))
    }
    lines.map(_.split("\t", -1).toSeq).foreach {
      case Seq("class", name)                     => flush(); current = Some((name, Vector.empty, Vector.empty))
      case Seq("field", name, static, fin, types) =>
        current = current.map(c =>
          c.copy(_2 = c._2 :+ ClassReferences.Field(name, static.toBoolean, fin.toBoolean, unset(types).toSeq.sorted)))
      case Seq("method", name, descriptor, priv, uses, calls) =>
        current = current.map(c =>
          c.copy(_3 = c._3 :+ ClassReferences.Method(name, descriptor, priv.toBoolean, unset(uses), unset(calls))))
      case _ => ()
    }
    flush()
    out.result()
  }

  /** `s` as lines. */
  def write(s: ExemptionSlack.Subject): Seq[String] = {
    val source = s.source match {
      case ExemptionSlack.Frozen         => "frozen"
      case ExemptionSlack.Exempted(kind) => s"exemption $kind"
    }
    Seq(s"subject\t${s.cls}\t$source") ++
      s.targets.toSeq.sorted.map(t => s"target\t$t") ++
      s.required.toSeq.sorted.map { case (t, why) => s"required\t$t\t$why" } ++
      s.targetOf.toSeq.sorted.map { case (b, t) => s"maps\t$b\t$t" } ++
      s.handsOut.toSeq.sorted.map { case (p, c) => s"hands-out\t$p\t$c" } ++
      s.fanOuts.toSeq.sortBy(_._1).map { case (c, ts) => s"fan-out\t$c\t${set(ts)}" } ++
      compiledLines(s.compiled, s.targetOf.contains)
  }

  /** The subject `lines` hold; refuses (IllegalArgumentException) lines with no `subject` line. */
  def read(lines: Seq[String]): ExemptionSlack.Subject = {
    val rows = lines.map(_.split("\t", -1).toSeq)
    val (cls, source) = rows
      .collectFirst {
        case Seq("subject", c, "frozen") => c -> (ExemptionSlack.Frozen: ExemptionSlack.Source)
        case Seq("subject", c, kind) if kind.startsWith("exemption ") =>
          c -> (ExemptionSlack.Exempted(kind.stripPrefix("exemption ")): ExemptionSlack.Source)
      }
      .getOrElse(throw new IllegalArgumentException("no subject line: not an exemption slack capture"))
    ExemptionSlack.Subject(
      cls,
      source,
      rows.collect { case Seq("target", t) => t }.toSet,
      readCompiled(lines),
      rows.collect { case Seq("maps", b, t) => b -> t }.toMap,
      rows.collect { case Seq("hands-out", p, c) => p -> c }.toSet,
      rows.collect { case Seq("required", t, why) => t -> why }.toMap,
      rows.collect { case Seq("fan-out", c, ts) => c -> unset(ts) }.toMap
    )
  }
}
