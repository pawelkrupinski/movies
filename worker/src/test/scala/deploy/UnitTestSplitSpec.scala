package deploy

import testsupport.SourceTrees
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/**
 * ci.yml spreads the unit and integration specs over several rows, because one runner running a whole layer's
 * suites on its four cores was the build's long pole. A row per selection makes a spec easy to drop in the halfway
 * state — a module added to `testUnitNoE2e` (what a local run and the order-independence suite use) but to no
 * row, a worker row named in ci.yml that build.sbt does not filter for, a module without the filter running its
 * suites on every row — and its specs would stop gating deploys, or run twice, unnoticed. Every split selects
 * through build.sbt's `rowSettings`, whose `rest` row is everything the other rows do not select.
 */
class UnitTestSplitSpec extends AnyFlatSpec with Matchers {
  private lazy val ciYml    = RepoFile.read(".github/workflows/ci.yml")
  private lazy val testJob  = RepoFile.jobs(ciYml)("test")
  private lazy val itJob    = RepoFile.jobs(ciYml)("integration-test")
  private lazy val buildSbt = RepoFile.read("build.sbt")

  private def tasks(alias: String): Set[String] =
    RepoFile.commandAlias(alias).stripPrefix("all ").split("\\s+").filter(_.nonEmpty).toSet

  /** The row names a `rowSettings(variable, …)` call in build.sbt selects explicitly, plus its catch-all `rest`; the worker's
   *  rows are the `workerRows` list that call and `rowForks` share. */
  private def rowsOf(variable: String): Set[String] = {
    val anchor = if variable == "WORKER_ROW" then "lazy val workerRows" else s"""rowSettings("$variable""""
    val at     = buildSbt.indexOf(anchor)
    withClue(s"build.sbt has no `$anchor`: ")(at should be >= 0)
    val call = buildSbt.substring(at).split("\n\n").head   // the call runs to the next blank line
    """"(\w+)"\s*->""".r.findAllMatchIn(call).map(_.group(1)).toSet + "rest"
  }

  /** The rows' commands: each worker row runs the worker's unit tests (filtered), one of them beside other modules. */
  private val WorkerCommands = Set("testUnitWorker", "testUnitWorkerAndWeb")

  "ci.yml's unit rows" should "run every module testUnitNoE2e runs, each on one row but the filtered worker" in {
    val rows = RepoFile.matrixRows(testJob)
    rows.map(_("cmd")).toSet shouldBe WorkerCommands + "testUnitRest"
    WorkerCommands.foreach(alias => withClue(alias)(tasks(alias) should contain("worker/Test/test")))
    val others = WorkerCommands.toSeq.map(tasks(_) - "worker/Test/test") :+ tasks("testUnitRest")
    thePoint {
      others.flatten should contain theSameElementsAs others.flatten.distinct  // no module on two rows
      others.flatten.toSet + "worker/Test/test" shouldBe tasks("testUnitNoE2e")
      RepoFile.withoutComments(testJob) should include("run: sbt ${{ matrix.cmd }}")
    }
  }

  they should "give every worker row a filter build.sbt knows, each exactly once, the catch-all among them" in {
    val workerRows = RepoFile.matrixRows(testJob).filter(row => WorkerCommands(row("cmd"))).map(_("suites"))
    workerRows should contain theSameElementsAs rowsOf("WORKER_ROW").toSeq
    testJob should include("WORKER_ROW: ${{ matrix.suites }}")
    // Only the worker carries the filter: the rest row runs no worker suite and sets none.
    RepoFile.matrixRows(testJob).filter(_("cmd") == "testUnitRest").flatMap(_.get("suites")) shouldBe empty
    """\.settings\([^)]*workerRowSettings""".r.findAllIn(buildSbt).size shouldBe 1
    // …and on the worker project: on another, the worker rows would each run every worker suite.
    val worker = buildSbt.substring(buildSbt.indexOf("lazy val worker = "))
    thePoint {
      worker.take(worker.indexOf("\nlazy val ", 1)) should include("workerRowSettings)")
    }
  }

  /** A run with no row selected (a local `worker/test`, ci-sbt's whole `testUnit`) used to put every worker suite in ONE
   *  2 GB fork: the heavy identity suites' working sets together filled it (live 1.95 GB, a Full GC every 0.6 s; in CI the
   *  fork died of OutOfMemoryError and sbt waited on it for 2 h, runs 47674000217 and 47703085708). Each row is a fork of its own
   *  there, as it is a runner's on CI. */
  they should "fork each worker row's suites in a JVM of their own unless one row is selected" in {
    val worker = buildSbt.substring(buildSbt.indexOf("lazy val workerRowSettings"))
    worker.take(worker.indexOf("\n\n")) should include("rowForks(\"WORKER_ROW\", Test, workerRows)")
    val forks = buildSbt.substring(buildSbt.indexOf("def rowForks"))
    forks should include("if (namedRows(variable).size == 1) Nil")
    thePoint {
      forks.take(forks.indexOf("\n\n")) should (include("testGrouping") and include("Tests.SubProcess((config / forkOptions).value)"))
    }
  }

  /** Order independence runs the same rows in two halves, several to a leg, each row still a fork of its own: a row neither
   *  half names would never meet another order, one both name would run twice. */
  they should "be split whole between order-independence's two scala halves" in {
    val scala  = RepoFile.withoutComments(RepoFile.jobs(RepoFile.read(".github/workflows/order-independence.yml"))("scala"))
    val halves = """rows=(\S+) suites=(\w+)""".r.findAllMatchIn(scala).map(half => half.group(2) -> half.group(1).split(",").toSeq).toMap
    thePoint {
      halves.keySet shouldBe Set("testUnitWorker", "testUnitNoE2e")
      halves.values.flatten.toSeq should contain theSameElementsAs rowsOf("WORKER_ROW").toSeq
      scala should include("WORKER_ROW:      ${{ steps.order.outputs.rows }}")
    }
  }

  /** The deploy specs that read the gitops manifests are worker specs in the catch-all row; checking them out on
   *  another row would leave them reading nothing. */
  they should "check the gitops manifests out on the row that runs the worker's deploy specs" in {
    val lines = testJob.linesIterator.toVector
    val at    = lines.indexWhere(_.contains("/pawelkrupinski/movies-gitops"))
    lines.slice(at - 3, at).mkString("\n") should include("if: matrix.shard == 'worker'")
    RepoFile.matrixRows(testJob).find(_("shard") == "worker").map(_("suites")) shouldBe Some("rest")
  }

  /** The heavy rows select their suites by name: a renamed or moved suite would leave its row running nothing while the
   *  suite itself ran nowhere -- every unit row excludes it. */
  they should "name heavy suites that exist, each on one heavy row" in {
    val block  = buildSbt.substring(buildSbt.indexOf("lazy val HeavyRows"), buildSbt.indexOf("lazy val HeavySuites"))
    val names  = """"([a-z]+(?:\.[a-z]+)*\.[A-Z]\w+Spec)"""".r.findAllMatchIn(block).map(_.group(1)).toSeq
    names should not be empty
    names shouldBe names.distinct
    // a suite class of the worker's tests (a part may share its spec's file: FamilyIndexCompletenessPart<k>Spec)
    names.foreach(name => withClue(name)(scala.util.Try(Class.forName(name)).map(_.getName) shouldBe scala.util.Success(name)))
    """"(heavy\d)"\s*->\s*Set\(""".r.findAllMatchIn(block).map(_.group(1)).toSet shouldBe
      RepoFile.matrixRows(testJob).flatMap(_.get("suites")).filter(_.startsWith("heavy")).toSet
  }

  /** The drift slices run as IdentityDriftSlicesSpec.ShardCount suites, one a row: a shard no row selects runs its
   *  slices nowhere, and two on one row put the long pole back. */
  they should "run each drift-slice shard on its own row" in {
    val shards = (1 until scripts.IdentityDriftSlicesSpec.ShardCount).map(i => s"scripts.IdentityDriftSlicesShard${i}Spec")
    shards.foreach(name => withClue(name)(RepoFile.exists(s"worker/src/test/scala/${name.replace('.', '/')}.scala") shouldBe true))
    val heavy = buildSbt.substring(buildSbt.indexOf("lazy val HeavyRows"), buildSbt.indexOf("lazy val HeavySuites"))
    val rest  = buildSbt.substring(buildSbt.indexOf("lazy val WorkerRestSuites"), buildSbt.indexOf("lazy val workerRowSettings"))
    val heavyRows = """"(heavy\d)"\s*->""".r.findAllMatchIn(heavy).map(_.group(1)).toSeq
    val rowOf = shards.map(name => name -> heavyRows.find { row =>
      val at = heavy.indexOf(s""""$row"""")
      heavy.substring(at, heavy.indexOf(")", at)).contains(s""""$name"""")
    }.orElse(Option.when(rest.contains(s""""$name""""))("rest"))).toMap
    thePoint {
      rowOf.values.toSeq.foreach(_ should not be empty)
      // shard 0 rides the identity row by its `scripts.` prefix; the others each on a row of their own
      (rowOf.values.flatten.toSeq :+ "identity") shouldBe (rowOf.values.flatten.toSeq :+ "identity").distinct
    }
  }

  /** The identity row runs in two (2026-11-17, `test (worker-identity)` the last job of 83 of 94 Main runs), the parts in
   *  two rows since 2026-12-30: `identity2` and `identity3` name the real-family specs' parts outright, so a part SliceParts
   *  adds, or one renamed, would fall back to `identity` silently and the long pole would grow back. Every part the specs
   *  define is named on exactly one of them, and each name is a suite. */
  they should "run every real-family spec part on identity2 or identity3, by the parts SliceParts defines" in {
    def named(set: String): Seq[String] = {
      val at = buildSbt.indexOf(s"lazy val $set: Set[String] = Set(")
      withClue(s"build.sbt has no `$set`: ")(at should be >= 0)
      """"(services\.identity\.\w+Spec)"""".r.findAllMatchIn(buildSbt.substring(at, buildSbt.indexOf(")", at))).map(_.group(1)).toSeq
    }
    val second = named("IdentitySecondRowSuites")
    val third  = named("IdentityThirdRowSuites")
    val parts  = (1 to services.identity.SliceParts.Count).flatMap(k =>
      Seq(s"services.identity.PopulationMonotonicityPart${k}Spec", s"services.identity.ReadSetClosurePart${k}Spec"))
    parts.foreach(name => withClue(name)(Class.forName(name).getName shouldBe name))
    RepoFile.matrixRows(testJob).find(_("shard") == "worker-identity-2").map(_("suites")) shouldBe Some("identity2")
    RepoFile.matrixRows(testJob).find(_("shard") == "worker-identity-3").map(_("suites")) shouldBe Some("identity3")
    thePoint {
      second.intersect(third) shouldBe empty
      // the family convergence walk's second half rides identity2 (2026-12-31); its first half stays on `identity` by prefix
      (second ++ third) should contain theSameElementsAs (parts :+ "services.identity.FamilyConvergenceSlicesPart2Spec")
    }
  }

  /** FamilyIndexCompleteness runs in SliceParts' parts (2026-12-30: as one class, 538-1,127 s, `test (heavy2)`'s floor):
   *  every part is a heavy suite, so none lands on `identity` by its prefix and puts the long pole back there. */
  they should "run every family-index completeness part on a heavy row" in {
    val heavy = buildSbt.substring(buildSbt.indexOf("lazy val HeavyRows"), buildSbt.indexOf("lazy val HeavySuites"))
    val parts = (1 to services.identity.SliceParts.Count).map(k => s"services.identity.FamilyIndexCompletenessPart${k}Spec")
    parts.foreach(name => withClue(name)(Class.forName(name).getName shouldBe name))
    thePoint {
      parts.foreach(name => withClue(name)(heavy should include(s""""$name"""")))
    }
  }

  /** The many-threaded walks (the family-index completeness parts, the family convergence walk, the drift shards) slow each
   *  other far past their seconds alone: rows holding three ran 13-15.5 min where two ran 7-10 (Main 52890603537,
   *  52896614546). No row names more than two. */
  they should "name at most two many-threaded walks on any one row" in {
    val heavy = buildSbt.substring(buildSbt.indexOf("lazy val HeavyRows"), buildSbt.indexOf("lazy val HeavySuites"))
    val rest  = buildSbt.substring(buildSbt.indexOf("lazy val WorkerRestSuites"), buildSbt.indexOf("lazy val workerRowSettings"))
    val Walk  = """"((?:services\.identity\.FamilyIndexCompletenessPart\d|services\.identity\.FamilyConvergenceSlices|scripts\.IdentityDriftSlicesShard\d)Spec)"""".r
    val rows  = """"(heavy\d)"\s*->""".r.findAllMatchIn(heavy).map { m =>
      m.group(1) -> heavy.substring(m.start, heavy.indexOf(")", m.start))
    }.toSeq :+ ("worker" -> rest.substring(0, rest.indexOf(")")))
    thePoint {
      rows.foreach { case (row, names) => withClue(row)(Walk.findAllMatchIn(names).size should be <= 2) }
    }
  }

  /** The identity row carries drift shard 0 and the family convergence walk (2026-12-31: 13.2 min at 2,837 busy cpu-s on Main
   *  52912645660, the pole), so its next heaviest suites ride the lighter shard rows by name: dropped from HeavyRows, either
   *  would fall back onto `identity` by its prefix. */
  they should "run the drift model and the scoped projection equivalence on a heavy row, off identity" in {
    val heavy = buildSbt.substring(buildSbt.indexOf("lazy val HeavyRows"), buildSbt.indexOf("lazy val HeavySuites"))
    val moved = Seq("scripts.IdentityDriftModelSpec", "services.identity.ScopedProjectionEquivalenceSpec")
    moved.foreach(name => withClue(name)(Class.forName(name).getName shouldBe name))
    thePoint {
      moved.foreach(name => withClue(name)(heavy should include(s""""$name"""")))
    }
  }

  "ci.yml's integration rows" should "be build.sbt's IT_ROW filters, each running all of itAll" in {
    RepoFile.matrixRows(itJob).map(_("row")) should contain theSameElementsAs rowsOf("IT_ROW").toSeq
    itJob should include("IT_ROW: ${{ matrix.row }}")
    RepoFile.withoutComments(itJob) should include("run: sbt itAll")
    // Every integration module carries the filter: a module without it would run its suites on both rows.
    """\.settings\(itReportSettings, itRowSettings[,)]""".r.findAllIn(buildSbt).size shouldBe
      """\.settings\(itReportSettings""".r.findAllIn(buildSbt).size
  }

  they should "name integration suites that exist, so the identity row cannot run nothing" in {
    val Named = """"(integration\.\w+)"""".r
    val block = buildSbt.substring(buildSbt.indexOf("lazy val IdentityIntegrationSuites"))
    val names = Named.findAllMatchIn(block.takeWhile(_ != ')')).map(_.group(1)).toSeq
    names should not be empty
    names.foreach { name =>
      withClue(name)(SourceTrees("worker/src/it/scala").file(s"${name.stripPrefix("integration.")}.scala").toFile.exists shouldBe true)
    }
  }
}
