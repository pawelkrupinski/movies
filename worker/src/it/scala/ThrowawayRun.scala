package integration

import tools.{CommandLine, IntegrationMongoTarget}

/** What a corpus tool of this layer resolves from its command line before it seeds anything: the process configuration, the harness
 *  on it, the fixture root (`--fixtures`, else the harness's) and the throwaway Mongo it may seed -- `purpose` says what the tool
 *  seeds it with, in the refusal when `MONGODB_URI` names none. */
final case class ThrowawayRun(configuration: settings.ProcessConfiguration, harness: settings.HarnessConfiguration,
                              root: settings.FixtureRoot, target: IntegrationMongoTarget)

object ThrowawayRun {
  def resolve(arguments: CommandLine.Arguments, purpose: String): ThrowawayRun = {
    val configuration = settings.ProcessConfiguration.resolve()
    val harness       = new settings.HarnessConfiguration(configuration.env)
    val root          = arguments.path("fixtures").map(settings.FixtureRoot(_)).getOrElse(harness.fixtureRoot)
    val target        = IntegrationMongoTarget.from(configuration).getOrElse(arguments.fail(s"MONGODB_URI names no throwaway Mongo to $purpose"))
    target.requireThrowaway()
    ThrowawayRun(configuration, harness, root, target)
  }
}
