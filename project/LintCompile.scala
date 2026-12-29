import sbt._
import sbt.Keys._
import wartremover.WartRemover
import wartremover.Wart

/**
 * THE QUALITY COMPILE: every module's MAIN sources compiled once more, in a configuration of their own (`lint`, classes
 * in `<module>/target/scala-<version>/lint-classes`, its own Zinc state, both incremental), under WartRemover's warts and
 * the Scala 3 warning flags, every finding a WARNING -- the shared ratchets library's Scala warnings gate (its README,
 * "Scala warnings"), whose export, `<module> / Lint / ratchetsWarnings`, writes what this compile reported, as Zinc
 * recorded it, to `target/ratchets/<module>.lint.warnings.tsv`. Every module but `quality` (the vendored library itself,
 * which disables this plugin).
 *
 * NOTHING ELSE CHANGES. The normal `Compile` / `Test` / `it` / `page` compiles keep their options exactly: -Werror, the
 * `-Wconf` silences, no WartRemover. sbt-wartremover adds its compiler plugin to every module's `libraryDependencies`
 * (and sbt then puts `-Xplugin:` on every compile); that entry is taken off here and the plugin jar resolved in a hidden
 * configuration of its own, `wartremover-plugin`, which only the `lint` compile names. (The library's worked wiring sets
 * `Lint / compile / wartremoverWarnings` and leaves the plugin loaded, inert, in every compile; this one never loads it
 * there. The warnings are the same.)
 *
 * What the `lint` compile changes against `Compile`'s options: no -Werror; no `-Wconf` silence of the unused-value and
 * discarded-value warnings (the normal build keeps -Wnonunit-statement / -Wvalue-discard on only for ScanOutcome,
 * ReadOutcome and GuardedWrite); no cap on the warnings reported (-Xmaxwarns); -Wunused:all, -Wvalue-discard,
 * -Wnonunit-statement and -Wsafe-init named again (the normal build has them already, so `distinct` keeps one copy);
 * the warts below as `only-warn-traverser`s. The other `-Wconf` rules (Twirl views, Play's router, the play-json
 * ArrowAssoc deprecation) still apply. Its sources are Compile's own, generated ones included (Twirl, the router). Test
 * sources are not linted: -Wsafe-init crashes on them (project/MainSourceInitChecks.scala).
 */
object LintCompile extends AutoPlugin {
  override def trigger = allRequirements
  override def requires = WartRemover

  val Lint = config("lint").extend(Compile).hide
  private val WartPlugin = config("wartremover-plugin").hide

  // the library's worked wiring's warts but the duplicates of another check (the owner: a duplicate check is skipped):
  // NonUnitStatements (reports nothing under Scala 3, duplicates -Wnonunit-statement), Null and AsInstanceOf (the
  // partial-call rule, 2026-12-25 "3a") and DefaultArguments (the default-boolean and default-collaborator source rules,
  // which count only a Boolean or a collaborator default, 2026-12-25 "2a")
  val warts: Seq[Wart] = Seq(
    Wart.OptionPartial, Wart.IterableOps, Wart.TryPartial, Wart.Var, Wart.Return, Wart.Throw,
    Wart.IsInstanceOf, Wart.StringPlusAny, Wart.Any,
    Wart.ToString, Wart.PlatformDefault, Wart.Equals)

  /** Scala 3's multiversal-equality switch: a module compiled with it refuses every `==` / `!=` / `match` between types
   * with no `CanEqual`, so its normal compile (-Werror) already holds what `Wart.Equals` only warns about. */
  val StrictEquality = "-language:strictEquality"
  val SourceFuture   = "-source:future"
  val ExplicitNulls  = "-Yexplicit-nulls"

  /** The warts a module is linted with: `Wart.Equals` only while its normal compile is not strict (the owner's 1a,
   * 2026-12-25: strictEquality replaces the wart, module by module). */
  def wartsFor(compileOptions: Seq[String]): Seq[Wart] =
    if (compileOptions.contains(StrictEquality)) warts.filterNot(_ == Wart.Equals) else warts

  private val lints = Seq("-Wunused:all", "-Wvalue-discard", "-Wnonunit-statement", "-Wsafe-init")

  // the build.sbt rule silencing every unused / discarded value but ScanOutcome, ReadOutcome and GuardedWrite
  private def silencesValueWarnings(option: String): Boolean =
    option.startsWith("-Wconf:") && option.contains("unused value") && option.endsWith(":silent")

  private def isWartremoverPlugin(module: ModuleID): Boolean =
    module.organization == "org.wartremover" && module.configurations.exists(_.startsWith("plugin"))

  /** The library's warnings export of the `lint` compile (`<module> / Lint / ratchetsWarnings`). */
  private def warningsExport: Seq[Setting[?]] = ratchets.build.RatchetsExport.warningsIn(Lint)

  override def projectConfigurations: Seq[Configuration] = Seq(Lint, WartPlugin)

  override def projectSettings: Seq[Setting[?]] =
    inConfig(Lint)(Defaults.configSettings) ++ Seq(
      libraryDependencies := libraryDependencies.value.filterNot(isWartremoverPlugin) :+
        ("org.wartremover" % "wartremover" % Wart.PluginVersion).cross(CrossVersion.full).intransitive() % WartPlugin,
      Lint / sources := (Compile / sources).value,
      Lint / dependencyClasspath := (Compile / dependencyClasspath).value,
      Lint / scalacOptions := {
        val pluginJars = update.value.select(configurationFilter(WartPlugin.name))
        val kept = (Compile / scalacOptions).value.filterNot(option => option == "-Werror" || silencesValueWarnings(option))
        (kept ++ lints).distinct ++ Seq("-Xmaxwarns", "1000000") ++
          pluginJars.map(jar => s"-Xplugin:${jar.getAbsolutePath}") ++
          wartsFor((Compile / scalacOptions).value).map(wart => s"-P:wartremover:only-warn-traverser:${wart.clazz}")
      },
    ) ++ warningsExport
}
