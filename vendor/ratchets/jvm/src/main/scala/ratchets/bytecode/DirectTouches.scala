package ratchets.bytecode

import ratchets.bytecode.MixedEffects.{Rules, Source}

/** THE DIRECT TOUCHES of the `effect` rule ([[MixedEffects]]'s sources, read for the clock, a process or the
  * environment).
  */
object DirectTouches {

  /** THE `effect` RULE's touches (the design lint's `effect`, for Scala): the clock, a process or the environment
    * touched directly -- no injected handle -- outside an adapter or composition root. `kind`: `clock` (a no-argument
    * `java.time` `now()`, `System.currentTimeMillis`, the system `java.time.Clock` made), `process` (`ProcessBuilder`,
    * `Runtime.exec`, `scala.sys.process`) or `environment` (`System.getenv` / `getProperty`, `sys.env`, `sys.props`,
    * `scala.util.Properties`' env and prop readers, a configuration loaded from the environment: `ConfigFactory.load`,
    * PureConfig's `ConfigSource.default`). `java.time.Instant.now(clock)` reads an injected clock: no touch. A
    * monotonic `System.nanoTime` times a duration: no touch.
    */
  final case class Touch(path: String, line: Int, kind: String, call: String) {
    def row: String = s"$path\t$line\t$kind\t$call"
  }

  /** Every direct touch outside the adapters and composition roots, one a source line and kind. */
  def touches(sources: Seq[Source], rules: Rules): Seq[Touch] = {
    val shaped = MixedEffects.shapedAdapters(sources, rules)
    (for {
      s <- sources if !rules.isAdapter(s.path) && !rules.isRoot(s.path)
      c <- s.classes if !shaped(MixedEffects.topOf(c.name))
      m <- c.shape.methods
      (call, line) <- m.sites if line > 0
      kind <- rules.judge.touchOf(call)
    } yield Touch(s.path, line, kind, call.stripSuffix("()")))
      .groupBy(t => (t.path, t.line, t.kind))
      .values
      .map(_.minBy(_.call))
      .toSeq
      .sortBy(t => (t.path, t.line, t.kind))
  }
}
