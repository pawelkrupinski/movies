package deploy

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/**
 * Locks each country's convergence leg to ITS OWN rows. (No row runs the ~100-film sample since
 * 2026-10-14; a red leg's auto-bisect still replays it, so each row names its own country's.)
 *
 * `needs:` in GitHub Actions joins JOBS, not matrix legs — so a shared job a `convergence` matrix waited on
 * (once the `sample` job) held every country's leg behind the slowest. One reusable workflow, called once per
 * country, holds a country's rows as ONE job with a matrix. That is only correct while two things hold, and
 * neither is visible at a glance in the YAML:
 *
 *   - the caller's matrix pairs each country's full alias with the SAME country's sample alias — the one its
 *     red leg's bisect replays; a mis-paired row would bisect Germany's red over Poland's sample;
 *   - the called file declares no `concurrency:` of its own. All three calls
 *     live in one run, so a group named there would be shared and the legs would
 *     cancel each other. The lane belongs to the caller. (See
 *     [[ConvergenceConcurrencyConfigSpec]].)
 */
class ConvergenceLegWiringSpec extends AnyFlatSpec with Matchers {
  private lazy val caller   = RepoFile.read(".github/workflows/identity-model-convergence.yml")
  /** Every verdict caller of the leg. The United States ran from a build of its own
   *  (`us-convergence.yml`) until its legs went hermetic; since 2026-09-30 it is a row of
   *  the shared caller, so every rule below reads that one file. */
  private lazy val callers  = Seq(caller)
  private lazy val leg      = RepoFile.read(".github/workflows/country-convergence-leg.yml")
  private lazy val build    = RepoFile.read("build.sbt")

  /**
   * The caller's matrix rows: country → (full alias, the sample alias its bisect replays).
   *
   * Each `- { … }` row is read as an unordered set of `key: value` pairs rather than
   * matched positionally — a spec that hard-codes the field order fails loudly on a
   * harmless reshuffle and says "no countries found", which reads as a structural
   * break when nothing structural changed.
   */
  private def matrixRows(yaml: String): Seq[Map[String, String]] = RepoFile.matrixRows(yaml)

  private lazy val rows: Seq[Map[String, String]] = callers.flatMap(matrixRows)

  private lazy val countries: Map[String, (String, String)] =
    rows.map(fields => fields("country") -> (fields("cmd"), fields("sample"))).toMap

  /** Every (job ceiling, step ceilings inside it) budget the legs actually run on, labelled.
   *
   *  The numbers used to be literals inside the leg's two job blocks. They are per-COUNTRY
   *  now — the United States carries larger ceilings than the others — which means the
   *  pairs live in the caller's matrix, with the leg's `default:`s standing in for a
   *  caller that says nothing. Both sources are checked, because a gap that closes in
   *  either place cancels a leg just as dead.
   *
   *  The step is the suite's: no row runs a sample, so each row's ceiling has to clear its suite's plus setup and
   *  the publishes. */
  private def budgetPairs: Seq[(String, Int, Int)] = {
    val defaults = Seq(
      ("leg default (full)",  defaultOf("job-timeout-minutes"),       defaultOf("suite-timeout-minutes")),
      ("leg default (order)", defaultOf("order-job-timeout-minutes"), defaultOf("order-suite-timeout-minutes")))
    val perCountry = rows.flatMap { fields =>
      val country = fields("country")
      Seq((s"$country full", fields("job").toInt, fields("suite").toInt)) ++
        // Only the country that splits its order-independence replay out declares these.
        fields.get("order-job").map(job => (s"$country order", job.toInt, fields("order-suite").toInt))
    }
    defaults ++ perCountry
  }

  /** The `default:` under one of the leg's `workflow_call` inputs. */
  private def defaultOf(input: String): Int =
    s"$input:[\\s\\S]*?default:\\s*(\\d+)".r.findFirstMatchIn(leg)
      .getOrElse(fail(s"no default declared for input `$input` in the leg workflow"))
      .group(1).toInt

  /** The leg's job ids in file order — every one of which GitHub renders, for every
   *  country that calls this file, whether or not it has anything to do. */
  private lazy val legJobs: Seq[String] =
    leg.linesIterator.dropWhile(_.trim != "jobs:")
      .collect { case line if """^ {4}([\w-]+):\s*$""".r.matches(line) => line.trim.dropRight(1) }
      .toSeq

  /** The leg with its commentary stripped — for rules about what the workflow DOES, which
   *  a comment explaining why it no longer does it would otherwise fail. */
  private lazy val legDirectives: String =
    leg.linesIterator.filterNot(_.trim.startsWith("#")).mkString("\n")

  /** The one composite action that publishes the tree. */
  private val PublishAction = "uses: ./.github/actions/convergence-publish"

  /** And every job that RUNS a suite renders its findings through one, for the same
   *  reason: the report is a filter over stdout deciding what counts as narration, and a
   *  second copy that fell behind would quietly stop rendering the phase timings that are
   *  the only way to read a leg while it is still running. */
  private val FindingsAction = "uses: ./.github/actions/convergence-findings"

  /** The countries that run their order-independence replay as a row of its own rather
   *  than inside the full leg, as country → that row's sbt alias. */
  private lazy val splitOrder: Map[String, String] =
    rows.flatMap(fields => fields.get("order").map(fields("country") -> _)).toMap

  /** The ScalaTest tag the split filters on, spelled once. */
  private val OrderTag = "services.movies.OrderIndependence"

  /** The spec an alias' `testOnly` names, before any `--` runner flags. */
  private def specOf(aliasBody: String): String = aliasBody.split(" -- ").head

  /** Derived from the MODEL, not from a hard-coded list.
   *
   *  A hard-coded triple is green the day a fourth country is added and silently leaves
   *  it with no convergence cover at all — which is exactly what happened: the United
   *  States shipped a full `Country.all` entry, a `kinowo_us` database, 5,031 venues and
   *  a running worker, and no leg here ever asked whether its pipeline converged. */
  "the convergence caller" should "run every country through the single-country leg workflow" in {
    thePoint {
      rows.map(_("code")).toSet shouldBe Country.all.map(_.code).toSet
      callers.foreach(_ should include("uses: ./.github/workflows/country-convergence-leg.yml"))
    }
  }

  /** Once, from the shared caller: the US ran from a build of its own until its legs went
   *  hermetic, and a second US row or a revived second caller would run the country twice
   *  per push, each holding 10g and three runners. */
  it should "run the United States once, from the shared caller" in {
    thePoint {
      matrixRows(caller).map(_("code")).count(_ == "us") shouldBe 1
      RepoFile.exists(".github/workflows/us-convergence.yml") shouldBe false
    }
  }

  // The recorder's CREDENTIAL (`mongo-ci-read.nix`'s read grant per country database) is rendered from
  // infra/nix/files/country-databases.json, generated from `Country.all`: MongoGrantsListSpec.

  /** The leg's INPUT, pinned in the same breath as the leg.
   *
   *  A convergence leg with no recorded corpus is not a failing leg — it is a leg that
   *  falls back to a generated corpus and reports nonsense (the UK's `tmdbId 0` run,
   *  which cost eleven runs and a wrong diagnosis). The recorder's matrix and the
   *  convergence caller's matrix have to name the same countries, so neither can gain a
   *  country the other doesn't. */
  it should "record a corpus for every country it then replays" in {
    val recorder = RepoFile.read(".github/workflows/record-scrape-fixtures.yml")
    thePoint {
      matrixRows(recorder).map(_("code")).toSet shouldBe Country.all.map(_.code).toSet
    }
  }

  it should "hold no sample job of its own, which every country would then wait on" in {
    // The regression this whole split exists to prevent: a `sample` job here is by
    // construction shared, so the only safe place for one is inside the per-country
    // workflow.
    thePoint {
      callers.foreach(_.linesIterator.map(_.trim).toList should not contain "sample:")
    }
  }

  it should "let one country's failure stop only that country" in {
    thePoint {
      callers.foreach(RepoFile.block(_, "strategy") should include("fail-fast: false"))
    }
  }

  it should "name each country's own sample for the bisect its red leg requests" in {
    thePoint {
      countries.foreach { case (country, (command, sample)) =>
        // A full row whose order-independence replay (or next-day test) runs in a row of its own is the same country's suite.
        withClue(s"$country: ") { sample shouldBe s"${command.stripSuffix("WithoutOrder").stripSuffix("WithoutNextDay")}Sample" }
      }
    }
  }

  it should "name only aliases the build actually defines" in {
    thePoint {
      countries.values.flatMap { case (command, sample) => Seq(command, sample) }.foreach { alias =>
        withClue(s"$alias: ") { build should include("addCommandAlias(\"" + alias + "\"") }
      }
    }
  }

  /** The bisect replays the sample alias per commit to find the one that turned a leg red; the corpus-shape specs judge
   *  the RECORDING's shape, which the takes row already judges base against head, so on the sample's sbt line they only
   *  cost every bisect step their run and could stop it on a finding the recording brought. */
  it should "replay only the sample's suite in the bisect, never the corpus-shape specs" in {
    thePoint {
      countries.values.map(_._2).foreach { sample =>
        val definition = build.linesIterator.find(_.startsWith("addCommandAlias(\"" + sample + "\"")).getOrElse(fail(s"no $sample alias"))
        withClue(s"$sample: ") {
          definition should include("\"e2e/Test/testOnly services.movies.")
          definition should not include "corpusShape"
          definition should not include "CinemaSlotInvariantsSpec"
        }
      }
    }
  }

  /** The suite step, in every row but the takes check's. */
  private val SuiteStep  = "Run the ${{ inputs.country }} ${{ matrix.phase }} suite"

  /** The suite step's logic, a script since 2026-11-28 (scripts/ci/run_convergence_suite_test.py holds its behaviour);
   *  the drift step's, and the fill's, likewise. */
  private lazy val suiteScript = RepoFile.read("scripts/ci/run_convergence_suite.py")
  private lazy val driftScript = RepoFile.read("scripts/ci/run_drift_row.py")
  private lazy val fillScript  = RepoFile.read("scripts/ci/run_fill_gaps.py")

  /** No row runs the ~100-film sample (2026-10-14): it replays a slice of the corpus the suite replays in full, so it
   *  only ever failed sooner. The suite runs in every row but the identity takes check's. */
  "the single-country leg workflow" should "run no sample in any row, and the suite in every row but the takes check's" in {
    val convergence = RepoFile.block(leg, "convergence")
    thePoint {
      convergence should not include "sample ahead of the suite"
      RepoFile.withoutComments(convergence) should not include "steps.sample"
      RepoFile.step(convergence, SuiteStep).linesIterator.map(_.trim).filter(_.startsWith("if:")).toSeq shouldBe
        Seq("if: \"!startsWith(matrix.phase, 'takes')\"")
    }
  }

  /** The suite runs under the memory guard (scripts/ci/memory-guard.sh). A US order row's runner starved 49 minutes
   *  into its suite: "The hosted runner lost communication with the server", the step's 30-minute timeout never firing
   *  and the job's whole log lost (Identity model convergence #1262; US rows peak at 12-14 GB of the runner's 16 with
   *  a 10g heap). The guard ends the suite's process tree before the machine runs out, and the step fails naming why. */
  it should "run the suite under the memory guard, and fail naming the guard's reason" in {
    val suite = RepoFile.withoutComments(RepoFile.step(RepoFile.block(leg, "convergence"), SuiteStep))
    thePoint {
      suite should include("python3 scripts/ci/run_convergence_suite.py")
      suiteScript should include("""start_guard([os.path.join(HERE, "memory-guard.sh"), str(sbt.pid), reason, LOG]""")
      suiteScript should include("suite = sbt.wait()")
      suiteScript should include("if guarded:")
      suiteScript should include("::error::")
      suiteScript.indexOf("start_guard([") should be < suiteScript.indexOf("suite = sbt.wait()")
    }
  }

  /** What every leg keeps of the sample it no longer runs: the corpus-shape specs over the recorded corpus
   *  (`CinemaSlotInvariantsSpec`, `SearchQueryMarkersSpec`), which the convergence suite itself does not assert. A
   *  HERMETIC leg's takes row runs them at the base and the head and fails only on a finding the head made
   *  (`identity-takes-check.sh`); a RECORDING runs them ahead of its suite and only reports -- its findings are the
   *  recording's (the Identity findings report's). Never on the suite's own sbt line: there a finding the recording
   *  brought stopped the suite before its boot (run 38625654132, UK and DE). */
  it should "judge the corpus shape in the takes row, report a recording's, and never run it on the suite's sbt line" in {
    val convergence = RepoFile.block(leg, "convergence")
    RepoFile.step(convergence, SuiteStep) should not include "shape-command"
    val report = RepoFile.step(convergence, "Report the recording's corpus-shape findings")
    thePoint {
      report should include("if: inputs.mode == 'record' && matrix.phase == 'convergence' && inputs.shape-command != ''")
      report should include("""sbt -J-Xmx${{ inputs.heap }} "${jvm[@]}" "${{ inputs.shape-command }}" > corpus-shape.log 2>&1 || true""")
      convergence.indexOf("Report the recording's corpus-shape findings") should be < convergence.indexOf(s"name: $SuiteStep")
      RepoFile.step(convergence, "Check which listings the code moved to another film") should include(
        "SHAPE_COMMAND: ${{ inputs.shape-command }}")
      callers.foreach(_ should include("shape-command:"))
      rows.foreach { row =>
        val shape = row.getOrElse("shape", fail(s"${row("country")} names no `shape` alias, so its corpus-shape specs run nowhere"))
        build should include("addCommandAlias(\"" + shape + "\",")
        build should include(s"""corpusShape("${row("code")}")""")
      }
    }
  }

  /** The separate `sample` job cost every hermetic leg a second checkout and
   *  convergence-setup (~1 minute) ahead of the full leg, and one more runner per country
   *  per push. */
  /** A takes-drift row's job ceiling clears its drift step's own, once and replayed twice (`drift-twice`): under the
   *  order rows' 55 minutes the step's 75 never fired, and a daily row replaying each seed twice was cancelled with no
   *  verdict. */
  it should "give a takes-drift row a job ceiling above its drift step's, replayed once or twice" in {
    // the A/A passes (`takes-drift-aa-pass0|1`, scripts/ci/harness_aa.py) replay once each, side by side: the once ceiling
    val job  = """startsWith\(matrix\.phase, 'takes-drift'\) && \(inputs\.drift-twice && (\d+) \|\| (\d+)\)""".r
      .findFirstMatchIn(RepoFile.block(leg, "convergence")).getOrElse(fail("no takes-drift job ceiling"))
    val step = """timeout-minutes: \$\{\{ inputs\.drift-twice && (\d+) \|\| (\d+) \}\}""".r
      .findFirstMatchIn(leg).getOrElse(fail("no drift step ceiling"))
    thePoint {
      Seq(1, 2).foreach(i => job.group(i).toInt should be >= step.group(i).toInt + 10)
    }
  }

  // Since 2026-11-09 the leg holds the rows alone: the order comparison reads the one-pass rows' corpora from its caller's
  // jobs (OrderCompareWiringSpec), so no row waits on another and no job of the leg is ever created to be skipped.
  it should "hold no sample job and no other job, so no `needs:` edge" in {
    thePoint {
      legJobs shouldBe Seq("convergence")
      legDirectives should not include "needs:"
      legDirectives should not include "needs.sample"
    }
  }

  it should "leave the concurrency lane to the caller, so its three calls don't cancel each other" in {
    thePoint {
      leg.linesIterator.map(_.trim).toList should not contain "concurrency:"
    }
  }

  it should "keep EVERY job's ceiling clear of the sample and suite steps it wraps" in {
    // A job that hits `timeout-minutes` is CANCELLED, and a cancelled job runs its
    // `always()` publish steps only inside a short grace window — so a leg that
    // overruns discards the very capture that would have made the next run fast
    // enough not to overrun. The gap between the two numbers is what pays for setup
    // and the publishes; raising the step without the job reintroduces exactly that.
    //
    // The rule was written for the full leg and applied only there, and the sample —
    // which had no step ceiling at all, so it could only ever be cancelled — is the
    // job that then spent ten consecutive runs discarding its own progress. The sample
    // now runs inside every row's job, so its ceiling counts against every row's.
    thePoint {
      budgetPairs.foreach { case (label, ceiling, steps) =>
        withClue(s"$label: job $ceiling, sample + suite steps $steps: ") {
          ceiling should be > steps
          ceiling - steps should be >= 10
        }
      }
    }
  }

  /** GitHub cancels a hosted job at 360 minutes whatever `timeout-minutes` says, so a
   *  budget above that is not a longer leg — it is the same cancellation with the guard
   *  that was supposed to prevent it silently disarmed. */
  /** The heap every leg's sbt JVM runs on, labelled — one entry per caller row.
   *
   *  Read from the CALLERS, because that is where the number that actually binds lives.
   *  The leg's `default:` is what a caller silently inherits, and inheriting it is how
   *  the ceiling stopped being anybody's decision in the first place. */
  private def heaps: Seq[(String, String)] =
    rows.map(fields => (fields("country"), fields.getOrElse("heap",
      fail(s"${fields("country")} declares no `heap` — its leg would inherit a ceiling nobody chose"))))

  private def heapGigabytes(value: String): Int =
    "^(\\d+)g$".r.findFirstMatchIn(value)
      .getOrElse(fail(s"heap `$value` is not an -Xmx value in whole gigabytes"))
      .group(1).toInt

  /** The ceiling that killed the United States' leg twice on 2026-09-01.
   *
   *  Nothing was passing `-Xmx` at all: `.jvmopts` names `-Xmx4g` for the unforked local
   *  `testUnit`, the leg's sbt launcher reads that file, and a 16 GB runner's JVM would
   *  have landed on the same 4g by default anyway — so every leg ran on a number nobody
   *  had chosen for it. A convergence leg holds the whole country resident at once, and
   *  the US leg spent its last 45 seconds above 70% GC and exited 3 on
   *  `-XX:+ExitOnOutOfMemoryError` before ScalaTest reported a single assertion. A budget
   *  in minutes buys nothing when the heap runs out first, and a timeout rule that never
   *  looked at the heap said the leg was comfortably inside its 315. */
  it should "run every leg on a heap its caller chose, passed to sbt rather than inherited" in {
    thePoint {
      heaps.foreach { case (country, heap) =>
        withClue(s"$country: ")(heapGigabytes(heap) should be >= 4)
      }
      withClue("neither sbt invocation may fall back to `.jvmopts`' 4g: ") {
        leg.linesIterator.filter(_.trim.startsWith("sbt ")).toList.foreach(
          _ should include("-J-Xmx${{ inputs.heap }}"))
      }
    }
  }

  /** The US is the country the knob exists for, so a US row that drifts back to the warm
   *  countries' 4g is the regression this rule is here to catch — and it would read as a
   *  timeout, not as a heap, every time. */
  it should "give the United States more heap than the warm countries" in {
    val us   = heapGigabytes(heaps.toMap.apply("united-states"))
    val warm = heaps.filterNot(_._1 == "united-states").map { case (_, heap) => heapGigabytes(heap) }
    thePoint {
      warm.foreach(gigabytes => us should be > gigabytes)
    }
  }

  it should "keep every budget under the platform's own 360-minute ceiling" in {
    thePoint {
      budgetPairs.foreach { case (label, ceiling, _) =>
        withClue(s"$label: ")(ceiling should be <= 360)
      }
    }
  }

  /** The check-run that told us 4,381 tests had passed on a leg that ran none of them.
   *
   *  Every module writes its JUnit XML into the one root-level `target/test-reports/unit/`
   *  (build.sbt's `unitReportSettings`), and the leg's sbt cache used to restore the root
   *  `target/` whole, falling through to the key `ci.yml`'s unit job saves. So a leg began
   *  with a report directory full of specs from another workflow, and the publish step
   *  globs that directory. The United States' leg died on an OOM before ScalaTest reported
   *  a result, and its check-run went green naming `CinemaScraperCatalogSpec`.
   *
   *  Both halves are load-bearing and neither works alone: a cache that leaves the root
   *  `target/` behind without `require_tests` turns the lie into a shrug, and
   *  `require_tests` over a restored directory still reports somebody else's passes. */
  it should "report only the tests THIS leg ran, and admit it when there are none" in {
    RepoFile.read(".github/actions/convergence-setup/action.yml") should include("uses: ./.github/actions/sbt-target-cache")
    val cachePaths = RepoFile.read(".github/actions/sbt-target-cache/action.yml").linesIterator
      .dropWhile(_.trim != "path: |").drop(1).map(_.trim).takeWhile(_.nonEmpty).takeWhile(!_.contains(":")).toSeq
    thePoint {
      withClue("the cache must carry the module classes and NOT the root target, which holds another job's test reports: ") {
        cachePaths should (contain("*/target/scala-*") and not contain "target")
      }
      withClue("a leg that produced no report must fail the check rather than skip it: ") {
        RepoFile.block(leg, "convergence") should include("require_tests: true")
      }
    }
  }

  // The gate REPLAYS a fixture tree, and every recorded response in it expires after `EnrichmentFreshness.Ttl`
  // (5 days): a tree only refreshed by a row that could only run once it was fresh deadlocked Germany for ten runs from
  // 2026-08-09. The convergence row's publish runs `always()`, so a recording's tree is published red or green.
  it should "publish a recording's tree whatever its suite said" in {
    val convergence = RepoFile.block(leg, "convergence")
    thePoint {
      convergence should include(s"$PublishAction\n              if: always()")
      RepoFile.positionOf(convergence, s"- name: $SuiteStep") should be < RepoFile.positionOf(convergence, "id: publish\n")
    }
  }

  it should "keep the capture when tar reports the tree changing under it" in {
    // The publish runs on `always()`, so its most valuable case is a leg that just
    // ran out of time — and the runner reaps that leg's JVM in its POST-job phase,
    // well after this step. `RecordingHttpFetch` is therefore still writing into the
    // tree being read; GNU tar prints "file changed as we read it" and exits 1, a
    // warning status beside a complete archive. Under `set -e` that failed the step
    // and discarded the whole capture — the exact trap the publish exists to close,
    // and it cost Germany's first full leg in a week its entire corpus capture.
    val packer = RepoFile.read(".github/scripts/pack-enrichment-tree.sh")
    // tar's OWN status, out of the pipe into the compressor — and the compressor's graded apart.
    thePoint {
      packer should include("statuses=(\"${PIPESTATUS[@]}\")")
      packer should include("packed=${statuses[0]}")
      packer should include("""if [ "$compressed" -ne 0 ]""")
      withClue("tar's warning status (1) must not fail the step; 2+ still must: ") {
        packer should include("""if [ "$packed" -gt 1 ]""")
      }
      withClue("the publish must pack through that script, not a copy of it: ") {
        RepoFile.read(".github/actions/convergence-publish/action.yml") should
          include(".github/scripts/pack-enrichment-tree.sh")
      }
    }
  }

  it should "let the sample write the release it now publishes to" in {
    // `contents: read` was right while the sample only consumed the tree. It publishes
    // now (a recording's tree), and a permission short of
    // `write` fails that step and nothing else — the suite still passes, and the loop
    // above quietly stays open.
    thePoint {
      RepoFile.block(RepoFile.block(leg, "convergence"), "permissions") should include("contents: write")
    }
  }

  /**
   * The United States' order-independence replay, split out of the full leg.
   *
   * The full leg boots the corpus in 167 minutes; the three concurrent whole-corpus
   * replays cost ~1.5x a boot again (the UK's measured ratio — 2,586s of replays behind
   * a 1,676s boot — applied to a 10,027s one). Together that is 5.5 hours in a job
   * GitHub cancels at 6, and every US leg to that point had died inside the replays'
   * own guard having diverged on nothing.
   *
   * The split is only real if BOTH aliases hold up their end: the full leg must EXCLUDE
   * the tag, and the order leg must run exactly it. An alias that drops one of the two
   * flags is silent — the full leg quietly goes back to five and a half hours, or the
   * claim stops being checked on this country at all.
   */
  "the order-independence split" should "run the tagged test in the order leg and nowhere else in the full one" in {
    thePoint {
      splitOrder should not be empty
      splitOrder.foreach { case (country, orderAlias) =>
        val fullAlias = countries(country)._1
        val full  = RepoFile.commandAlias(fullAlias)
        val order = RepoFile.commandAlias(orderAlias)
        withClue(s"$country full leg ($fullAlias) = `$full`: ") {
          full should include(s"-l $OrderTag")
          full should not include s"-n $OrderTag"
        }
        withClue(s"$country order leg ($orderAlias) = `$order`: ") {
          order should include(s"-n $OrderTag")
          order should not include s"-l $OrderTag"
        }
        withClue(s"$country's two legs must run the same spec: ") {
          specOf(order) shouldBe specOf(full)
        }
      }
    }
  }

  /** The tag has to exist as a ScalaTest `Tag` whose name matches the one the aliases
   *  filter on. A typo either side is not an error — `-l` on a name nothing carries
   *  excludes nothing, and `-n` on one selects nothing and reports a green run of zero
   *  tests, which `require_tests` catches only because the leg writes no XML at all. */
  it should "filter on a tag the e2e module actually defines" in {
    thePoint {
      RepoFile.read("e2e/src/test/scala/services/movies/OrderIndependence.scala") should
        include("""Tag("services.movies.OrderIndependence")""")
    }
  }

  /**
   * The split costs the countries that DON'T split nothing at all.
   *
   * "A job that exists only sometimes" is not something GitHub can express: a job
   * carrying `if: inputs.order-command != ''` is still a job, rendered and skipped in
   * every run and posted as a skipped check-run on every commit. Four warm countries
   * times every push was four `order-independence` entries that meant nothing, on the
   * page where the ones that do mean something are read.
   *
   * So the second run is a matrix ROW, not a job. A country that folds
   * order-independence into its standard run expands to one row and renders nothing
   * extra; the United States expands to two.
   */
  // Since 2026-11-09 the comparison of a split country's one-pass rows is its caller's job, not the leg's (OrderCompareWiringSpec).
  "the order-independence split" should "render nothing for a country that folds it into the standard run" in {
    thePoint {
      withClue("a second job would be rendered, skipped, in every caller that has no order rows: ") {
        legJobs shouldBe Seq("convergence")
      }
      legDirectives should not include "if: inputs.order-command"
      RepoFile.block(leg, "convergence") should include(
        """phase: ${{ fromJson(inputs.phases || inputs.drift-only && '["takes-drift"]' || inputs.takes-only && '["takes","takes-base"]' || format('["convergence"{0}{1}{2}{3}]', inputs.order-command != '' && (inputs.order-split && """ +
          """(inputs.order-one-phase && ',"order-independence-p01-pass0","order-independence-p01-pass1"' || """ +
          """',"order-independence-p01-pass0","order-independence-p01-pass1","order-independence-p12-pass1","order-independence-p12-pass2"') || ',"order-independence"') || '', """ +
          """inputs.next-day-command != '' && ',"next-day"' || '', inputs.mode == 'hermetic' && inputs.takes-row && ',"takes","takes-base","takes-drift"' || '', """ +
          """inputs.mode == 'hermetic' && inputs.takes-row && inputs.harness-aa && ',"takes-drift-aa-pass0","takes-drift-aa-pass1","takes-aa"' || '')) }}""")
      // IN 20 RUNNERS (scripts/ci/convergence_slots.py): main's caller hands the rows longest first and the leg's share
      RepoFile.block(leg, "convergence") should include("max-parallel: ${{ inputs.max-parallel }}")
    }
  }

  /** THE INCREMENTAL = WHOLE GATE, A ROW OF ITS OWN (2026-10-26): the takes row ran the takes check and then both drift
   *  seeds, 30-55 minutes on main (runs 2683-2809) against a 55-minute ceiling. The seeds replay in a `takes-drift` row
   *  beside the check, a takes-only measurement running none. FIXED SEEDS IN ROTATING GROUPS (the owner, 2026-11-04 and
   *  2026-12-03): the row replays its country's seed group (scripts/ci/drift_seeds.py), names it in a step, and a red
   *  names its seed. */
  "the incremental = whole gate" should "replay a seed group in a row of its own, never in the takes check's row" in {
    val drift = RepoFile.step(leg, "Check that the incremental state ends where a whole resolve does")
    thePoint {
      drift should include("if: ${{ !cancelled() && inputs.mode == 'hermetic' && startsWith(matrix.phase, 'takes-drift') }}")
      drift should include("DRIFT_PINS: ${{ format('{0},{1}', inputs.drift-seed-1, inputs.drift-seed-2) }}")
      drift should include("DRIFT_GROUP: ${{ inputs.drift-group }}")
      withClue("the row names its group in a step's name, as drift_seeds.py STEP_GROUP reads it: ")(
        leg should include("- name: Name the drift row's seeds (seed group ${{ inputs.drift-explore != '' && 'explore' || " +
          "(inputs.drift-seed-1 != '' || inputs.drift-seed-2 != '') && 'pinned' || startsWith(matrix.phase, 'takes-drift-aa') && '1' || " +
          "inputs.drift-group || 'all' }})"))
      drift should include("python3 scripts/ci/run_drift_row.py")
      driftScript should include(""""1" if aa_pass else env.get("DRIFT_GROUP", "")""")
      driftScript should include("""os.path.join(HERE, "drift_seeds.py"), "seeds", "--cc", code, "--group"""")
      withClue("the harness's A/A row (review 2026-11-06 P5): the head twice against itself, judged as the harness's fault: ") {
        drift should include("DRIFT_TWICE: ${{ inputs.drift-twice }}")
        driftScript should include("""{"DRIFT_BASE": env["GITHUB_SHA"], "DRIFT_STORE": ""}""")
        driftScript should include("""os.path.join(HERE, "harness_aa.py"), "judge"""")
      }
      withClue("the explorer's rows replay random seeds off the gate, never the gate's: ")(
        driftScript should include("""os.path.join(HERE, "drift_explorer.py"), "pick", "--cc", code, "--count"""")
      )
      withClue("a red names its seed, in the ::error ci-why reads and the leg's commit status: ") {
        driftScript should include("::error title=identity drift ({code}, seed {seed})::")
        driftScript should include(""""leg-verdict-why"""")
      }
      leg should include("name: identity-drift-${{ inputs.code }}-${{ matrix.phase }}")
      RepoFile.read("scripts/ci/identity_drift_check.py") should include("""return env["DRIFT_SEED_LIST"].replace(",", " ").split()""")
    }
  }

  /** OFF MAIN, ONE SPLIT ORDER ROW (scripts/ci/order-phases.sh, 2026-10-23): only when the preflight positively says
   *  `one` -- main, any order code changed, any read it cannot make, and the step failing outright all leave both rows. */
  "the split order rows" should "drop p12 only when the preflight clears the ref, both everywhere else" in {
    val suite = RepoFile.read(".github/workflows/identity-model-convergence.yml")
    thePoint {
      RepoFile.block(leg, "order-one-phase") should include("default: false")
      suite should include("order-one-phase:               ${{ needs.preflight.outputs.order-phases == 'one' }}")
      suite should include("order-phases: ${{ steps.order.outputs.phases || 'both' }}")
      RepoFile.step(suite, "Which order-independence rows can this ref move?") should include(
        """scripts/ci/order-phases.sh "$GITHUB_REF" "$GITHUB_SHA"""")
      RepoFile.read("scripts/ci/order_phases.py") should include("""if ref == "refs/heads/main":""")
    }
  }

  /** THE TAKES SKIP GATE (scripts/ci/takes_skip_gate.py): SHADOW by default everywhere -- every takes row runs in full and
   *  holds the gate's answer against it -- until takes-skip-shadow-report.sh says it may be enforced; and one full run of
   *  main a day whatever the mode (convergence-daily.yml). */
  "the takes skip gate" should "be in shadow by default, reach the takes step, and run main in full daily" in {
    // the takes rows are Identity takes' (2026-11-08); convergence takes the input only to hand it on (dispatch_takes.py)
    val suite = RepoFile.read(".github/workflows/identity-takes.yml")
    RepoFile.block(leg, "takes-skip") should include("default: shadow")
    RepoFile.block(suite, "takes-skip") should include("default: shadow")
    RepoFile.block(RepoFile.read(".github/workflows/identity-model-convergence.yml"), "takes-skip") should include("default: shadow")
    RepoFile.read("scripts/ci/dispatch_takes.py") should include("takes-skip")
    suite should include("takes-skip:                    ${{ needs.preflight.outputs.takes-skip }}")
    suite should include("takes-skip: ${{ steps.legs.outputs.takes-skip }}")
    RepoFile.read("scripts/ci/convergence_reuse.py") should include(""""takes-skip": ("INPUT_TAKES_SKIP", "shadow"),""")
    RepoFile.step(leg, "Check which listings the code moved to another film") should include("TAKES_SKIP_MODE: ${{ inputs.takes-skip }}")
    val daily = RepoFile.read(".github/workflows/convergence-daily.yml")
    thePoint {
      daily should include("cron:")
      daily should include("gh workflow run identity-model-convergence.yml --ref main -f takes-skip=shadow")
    }
  }

  /** scripts/identity-measure's whole-corpus measurement (scripts/identity_measure_cli_dispatch.py dispatches it): a takes-only dispatch expands every leg to its `takes` row and
   *  its `takes-base` row, and the takes row uploads the check's own output -- both sides' takes and the verdict -- for the
   *  tool to classify. */
  "a takes-only dispatch" should "run only the takes rows, the takes row uploading the check's output" in {
    RepoFile.read(".github/workflows/identity-takes.yml") should include(
      "takes-only:                    ${{ needs.preflight.outputs.takes-only == 'true' }}")
    RepoFile.block(leg, "takes-only") should include("default: false")
    val suite = RepoFile.block(leg, "convergence")
    thePoint {
      suite should include("name: identity-takes-${{ inputs.code }}")
      suite should include("path: ${{ runner.temp }}/identity-takes/")
      RepoFile.read("scripts/identity_measure_cli_dispatch.py") should include("takes-only=true")
    }
  }

  /** The base's side on a runner of its own (identity-takes-check.sh's THE BASE ROW): the takes row ran it after its
   *  head's session, 5.5 of run 38735006233's 13.8-minute US row. The base row stores it; the takes row waits for it.
   *  Main's suite too (2026-11-02): the rotating fills change the base's key every run, so main's takes row resolved the
   *  base after its head, 159-252 s of a 12-15 minute UK or US row. */
  it should "resolve the base in a takes-base row of its own, the takes row waiting for it" in {
    val suite = RepoFile.block(leg, "convergence")
    val base  = RepoFile.step(suite, "Store the base's side for the takes row")
    base should include("if: ${{ !cancelled() && inputs.mode == 'hermetic' && matrix.phase == 'takes-base' }}")
    base should include("TAKES_SIDE: base")
    base should not include "statuses/"
    val takes = RepoFile.step(suite, "Check which listings the code moved to another film")
    thePoint {
      takes should include("TAKES_SIDE: head")
      takes should include("TAKES_BASE_JOB: takes-base (${{ inputs.country }})")
    }
  }

  /** A country whose single order row ran past the 10-minute target splits it into two comparisons of two
   *  passes, overlapping on pass 1: a pass is only compared with the others in its comparison, so 0 = 1 and
   *  1 = 2 are what hold all three to one corpus. ONE PASS PER ROW (2026-11-02): each comparison's two passes replay
   *  in rows of their own (pass 1 in both, as when they shared a row), each read off its phase, writing its corpus
   *  out; the callers' `order-independence-p01|p12` jobs read the two back and run the order test. */
  it should "split an over-budget order row into one-pass rows and two overlapping comparisons" in {
    val suite = RepoFile.block(leg, "convergence")
    thePoint {
      suite should include("""KINOWO_CONVERGENCE_ORDER_PASSES: ${{ endsWith(matrix.phase, '-pass0') && '0' || """ +
        """endsWith(matrix.phase, '-pass1') && '1' || endsWith(matrix.phase, '-pass2') && '2' || '' }}""")
      suite should include("""KINOWO_CONVERGENCE_ORDER_PASS_OUT: ${{ contains(matrix.phase, '-pass') && format('{0}/order-pass', runner.temp) || '' }}""")
      RepoFile.step(suite, "Upload the order pass's corpus for the comparison") should include(
        "name: order-pass-${{ inputs.code }}-${{ matrix.phase }}")
      RepoFile.block(leg, "order-split") should include("default: false")
    }
  }

  /** THE DRIFT HARNESS'S A/A, ONE REPLAY A ROW (2026-11-06): the `takes-drift-aa` row replayed the head's row-1 seeds twice
   *  in turn, 35-69 minutes for Germany -- the run's critical path whenever a push changed the harness. Each replay is a
   *  row of its own now (`takes-drift-aa-pass0`, `-pass1`, side by side, the head against itself, storing nothing), and
   *  Identity takes' `takes-drift-aa` job compares their TSVs under the row's old name (`takes-drift-aa (<country>)`), red
   *  only when the two differ: the harness's own fault (harness_aa.py judge). */
  it should "replay the drift harness's A/A passes in rows of their own, compared by Identity takes' own job" in {
    thePoint {
      RepoFile.read("scripts/ci/identity_drift_check.py") should include("scripts/ci/drift-replays-compare.sh")
      legDirectives should not include "Compare the drift harness's two A/A passes"
    }
  }

  /** The United States' convergence row ran 11.4 minutes with no replays in it; its next-day test, which reads only
   *  the booted corpus, runs on a boot of its own in a `next-day` row. Excluded from the convergence row by the same
   *  tag that selects it, so the test runs exactly once. */
  it should "run the United States' next-day test in a row of its own, and nowhere else in that leg" in {
    val convergence = RepoFile.read(".github/workflows/identity-model-convergence.yml")
    val rows = RepoFile.matrixRows(convergence)
    rows.filter(_.contains("next-day")).flatMap(_.get("code")) shouldBe Seq("us")
    val us = rows.find(_.get("code").contains("us")).get
    thePoint {
      RepoFile.commandAlias(us("cmd")) should include("-l services.movies.NextDay")
      RepoFile.commandAlias(us("next-day")) should endWith("-n services.movies.NextDay")
      convergence should include("next-day-command:              ${{ matrix.next-day || '' }}")
      RepoFile.block(leg, "convergence") should include(
        "matrix.phase == 'next-day' && inputs.next-day-command || inputs.order-command")
    }
  }

  // Poland too since 2026-11-02: its three replays beside the boot kept the row on all four cores, 8.7-10.6 minutes on
  // hosted runners, past the 8-minute row target (docs/investigations/2026-11-01-twenty-runners.md section 9).
  // And Spain since 2026-11-08 (owner: "make it the same as the rest"): a country folding its order replay into its boot
  // created `order-compare` skipped, its `name:` template rendered raw (`${{ matrix.phase }}`) in the run graph.
  it should "split every country's order replay" in {
    val convergence = RepoFile.read(".github/workflows/identity-model-convergence.yml")
    val split = RepoFile.matrixRows(convergence).filter(_.get("order-split").contains("true")).flatMap(_.get("code")).toSet
    thePoint {
      split shouldBe Set("pl", "de", "uk", "es", "us")
      RepoFile.matrixRows(convergence).filter(_.get("code").contains("es")).flatMap(_.get("order")) shouldBe Seq("convergenceSpainOrder")
      convergence should include("order-split:                   ${{ matrix.order-split == true }}")
    }
  }

  /**
   * The matrix carries the PHASE and nothing else.
   *
   * The first cut had the sample plan whole rows — alias, both budgets and a publish
   * flag — and publish them as a JSON output the full run expanded. It worked, and it
   * moved four numbers out of the `workflow_call` inputs, where every other budget in
   * this file is declared with a default and a description and is read by the rules
   * above. A phase-only matrix keeps them there: the row picks its alias and its
   * ceilings off the same inputs the caller already passes.
   */
  it should "carry only the phase in its matrix, and pick the rest off the leg's inputs" in {
    val block = RepoFile.block(leg, "convergence")
    thePoint {
      block should include("name: ${{ matrix.phase }} (${{ inputs.country }})")
      // The MATRIX is planned off the inputs alone — never off another job's outputs.
      RepoFile.block(block, "strategy") should not include "needs."
    }
  }

  /** Both rows carry their OWN budgets — the caller's `order-job`/`order-suite` — and a
   *  row that fell back to the full leg's would be the 135/120 that cancelled the US
   *  leg before its heap was raised. */
  it should "run the replay row on its own alias and its own budgets" in {
    val block = RepoFile.block(leg, "convergence")
    // Each as the fallback of the row's own expression: `inputs.order-command` alone also
    // matches the phase matrix's `inputs.order-command != ''`, which stays when the alias goes.
    thePoint {
      Seq("inputs.command || matrix.phase == 'next-day' && inputs.next-day-command || inputs.order-command }}",
          "inputs.job-timeout-minutes || inputs.order-job-timeout-minutes }}",
          "inputs.suite-timeout-minutes || inputs.order-suite-timeout-minutes }}").foreach { input =>
        withClue(s"$input: the replay row would fall back to the full leg's: ") {
          block should include(input)
        }
      }
    }
  }

  /** Side by side, not behind the full leg: chaining a 4-hour row to a 3-hour one is the
   *  6-hour cancellation the split exists to escape -- and one row's failure must not cancel
   *  the other's answer. */
  it should "run its rows side by side, none cancelling another" in {
    thePoint {
      RepoFile.block(leg, "convergence") should include("fail-fast: false")
    }
  }

  /** ONE writer to the rolling release per leg.
   *
   *  The full run's two rows run concurrently and finish into the same
   *  `enrichment-<code>.tar.gz`, and `gh release upload --clobber` is a last-writer-wins
   *  overwrite of a 428 MB asset — two in flight is how the next run restores a
   *  truncated tree. The replay row has nothing to publish anyway: its replays share the
   *  preloaded cache, and the leg that recorded that cache measured 4 live fills across
   *  the whole run. */
  it should "leave the publish to the row that is not racing another for it" in {
    thePoint {
      RepoFile.block(leg, "convergence") should
        include(s"$PublishAction\n              if: always() && matrix.phase == 'convergence'\n")
    }
  }

  /**
   * Every job in the leg checks the repo out and restores the fixture tree from the
   * rolling release, and both of those read `contents`.
   *
   * Naming a `permissions:` block sets every scope it OMITS to `none` — it is a
   * replacement, not an addition — so a job that lists `checks: write` and forgets
   * `contents` has not inherited read, it has revoked it, and `actions/checkout` fails
   * on the first step with a 403 that reads as a token problem rather than a config one.
   */
  it should "grant every job the contents read its checkout and fixture restore need" in {
    thePoint {
      legJobs.foreach { job =>
        withClue(s"$job: ") {
          RepoFile.block(leg, job) should include regex """\bcontents:\s*(read|write)\b"""
        }
      }
    }
  }

  it should "render every suite job's findings through the one report" in {
    thePoint {
      RepoFile.block(leg, "convergence") should include(FindingsAction)
    }
  }

  /** A country that names an order row must name its budgets too, and vice versa — a
   *  half-declared row inherits the warm countries' 135/120 for a job that needs hours,
   *  which is the exact shape that cancelled the US leg before its heap was raised. */
  it should "declare a budget for every order row, and an order row for every budget" in {
    // A row with no order row carries `order: ''` and its own job / suite budgets as the order ones (its takes rows
    // run on them) rather than omitting the keys. So "declares an
    // order row" means a non-empty `order`, and a row without one may only repeat its own budgets.
    def declared(fields: Map[String, String], key: String) =
      fields.get(key).exists(v => v.nonEmpty && v != "''")
    thePoint {
      rows.foreach { fields =>
        withClue(s"${fields("country")}: ") {
          if (declared(fields, "order")) {
            fields.contains("order-job") shouldBe true
            fields.contains("order-suite") shouldBe true
          } else {
            fields.get("order-job").forall(_ == fields("job")) shouldBe true
            fields.get("order-suite").forall(_ == fields("suite")) shouldBe true
          }
        }
      }
    }
  }

  /** The enrichment tree is zstd since the packer moved off gzip, but the release still holds gzip
   *  pairs pinned before that (and the scrape corpus is gzip) — so every reader fetches the tree by
   *  a `.tar.*` glob and unpacks by the archive's magic (`unpack-fixture-archive.sh`, which inflates
   *  gzip through pigz). One `tar -xzf` left anywhere fails on the first zstd tree it meets. */
  "the convergence setup" should "fetch the tree by either compressor's name and unpack it by its magic" in {
    val setup  = RepoFile.read(".github/actions/convergence-setup/action.yml")
    RepoFile.step(setup, "Unpack whichever fixtures are present") should include(".github/scripts/convergence-setup.sh unpack")
    val unpack = RepoFile.pythonFunction(".github/scripts/convergence_setup_unpack.py", "unpack")
    thePoint {
      unpack should include("""setup.run_or_exit([os.path.join(HERE, "unpack-fixture-archive.sh"), archive])""")
      unpack should not include "tar -xzf"
      RepoFile.pythonFunction(".github/scripts/convergence_setup.py", "recording_pair") should include(
        """"KINOWO_CONVERGENCE_TREE_ASSET", f"enrichment-{code}.tar.*"""")
      setup should not include "enrichment-${{ inputs.code }}.tar.gz"
      RepoFile.read(".github/scripts/unpack-fixture-archive.sh") should include("command -v pigz")
    }
  }

  it should "leave no reader of the tree assuming gzip" in {
    // hard-clusters.sh reads a recording through scripts/identity-tools's recording, i.e. identity-fetch-recording.sh
    thePoint {
      RepoFile.read("scripts/hard-clusters.sh") should include("scripts/identity-tools recording")
      // the decorations relearn reads one through identity-fetch-recording.sh itself
      RepoFile.read(".github/workflows/identity-decorations.yml") should include("scripts/identity-fetch-recording.sh")
      Seq("scripts/identity_fetch_recording.py", "scripts/restore_country_corpus.py").foreach { file =>
        val text = RepoFile.read(file)
        withClue(s"$file: ")(text should include("unpack-fixture-archive.sh"))
        withClue(s"$file still names a gzip tree: ")(text should not include regex("""enrichment-\$[^ ]*\.tar\.gz"""))
      }
    }
  }

  it should "publish the tree as zstd, retire the gzip working asset, and prune pinned pairs of either kind" in {
    RepoFile.read(".github/actions/convergence-publish/action.yml") should include(
      "enrichment-upload/enrichment-${{ inputs.code }}.tar.zst")
    val publish = RepoFile.read(".github/scripts/convergence_publish.py")
    val tree = RepoFile.pythonFunction(".github/scripts/convergence_publish.py", "tree")
    thePoint {
      tree should include("""archive = f"enrichment-upload/enrichment-{code}.tar.zst"""")
      tree should include("""pinned = f"enrichment-{code}-{run}.tar.zst"""")
      tree should include("""legacy = f"enrichment-{code}.tar.gz"""")
      tree should include("""self.release("delete-asset", tag, legacy, "-y")""")
      publish should include("""rf"^enrichment-{code}-[0-9]+\.tar\.(gz|zst)$"""")
    }
  }

  /** The leg's MongoDB starts in the BACKGROUND (~20 s of image pull, boot and election that the JDK,
   *  caches and fixture unpack overlap), so setup must end by waiting for it and failing as the start
   *  would have — or the suite would run against a server that is not up yet. */
  it should "start MongoDB in the background and wait for it before it ends" in {
    val setup = RepoFile.read(".github/actions/convergence-setup/action.yml")
    val steps = setup.linesIterator.map(_.trim).filter(_.startsWith("- name:")).toSeq
    // pulled by the shared action (CiPinnedImageSpec), which starts it in the background under `mongo-start`
    val start = RepoFile.step(setup, "Start MongoDB (single-node replica set, for change streams)")
    thePoint {
      start should include("uses: ./.github/actions/pull-pinned-image")
      start should include("background: mongo-start")
      start should include("\"$GITHUB_WORKSPACE\"/scripts/ci/start-mongo-replset.sh")
      steps.last shouldBe "- name: Wait for MongoDB, started in the background above"
      RepoFile.step(setup, "Wait for MongoDB, started in the background above") should include(
        "scripts/ci/in-background.sh wait mongo-start 240")
    }
  }

  /** The leg's setup action, and where each of its steps comes in it. */
  private object LegSetup {
    val setup: String = RepoFile.read(".github/actions/convergence-setup/action.yml")
    private val steps = setup.linesIterator.map(_.trim).filter(_.startsWith("- ")).toSeq
    def at(fragment: String): Int = RepoFile.positionOf(steps, fragment)
  }

  /** The enrichment tree's download and unpack (13-19 s, run 37105119296) overlap the JDK, sbt
   *  and build-cache restores rather than queueing behind them — unpacked OUTSIDE the workspace,
   *  because those restores' keys glob it and 130k tree files would cost them more than the
   *  overlap saves — and are waited for, and moved in, before anything reads the tree. */
  it should "fetch the enrichment tree in the background, outside the workspace, before the JDK and caches" in {
    import LegSetup.{at, setup}
    RepoFile.step(setup, "Fetch the enrichment tree in the background") should include(
      "scripts/ci/in-background.sh start tree-restore \"$GITHUB_WORKSPACE\"/.github/scripts/restore-enrichment-tree.sh " +
        "\"${{ inputs.code }}\" \"${{ inputs.mode }}\" \"$RUNNER_TEMP/tree-stage\"")
    withClue("the pair it fetches is resolved first: ")(at("Resolve the recorded pair") should be < at("Fetch the enrichment tree"))
    at("Fetch the enrichment tree") should be < at("./.github/actions/setup-jdk")
    RepoFile.step(setup, "Unpack whichever fixtures are present") should include(".github/scripts/convergence-setup.sh unpack")
    val unpack = RepoFile.pythonFunction(".github/scripts/convergence_setup_unpack.py", "unpack")
    thePoint {
      unpack should include(""""scripts/ci/in-background.sh"), "wait",""")
      unpack should include(""""tree-stage/test/resources/fixtures"""")
    }
  }

  /** The scrape corpus's download (9 s, 35 at p90: 2026-10-23) overlaps the JDK, sbt and build-cache restores too. Its
   *  provenance goes to a GITHUB_ENV of its own -- a background write to the step's would be lost when the step ends --
   *  and the restore step hands it on with the download's exit, so a corpus that is gone still ends the leg. */
  it should "fetch the scrape corpus in the background, before the JDK and caches, and hand its provenance on" in {
    import LegSetup.{at, setup}
    val start = RepoFile.step(setup, "Fetch the recorded scrape corpus in the background")
    start should include("GITHUB_ENV=\"$RUNNER_TEMP/corpus-restore.env\" \"$GITHUB_WORKSPACE\"/scripts/ci/in-background.sh start corpus-restore")
    start should include(".github/scripts/convergence-setup.sh corpus \"${{ inputs.code }}\"")
    withClue("the pair it fetches is resolved first: ")(at("Resolve the recorded pair") should be < at("Fetch the recorded scrape corpus"))
    at("Fetch the recorded scrape corpus") should be < at("./.github/actions/setup-jdk")
    val restore = RepoFile.step(setup, "Restore the recorded scrape corpus")
    thePoint {
      restore should include("in-background.sh wait corpus-restore 1200 || code=$?")
      restore should include("cat \"$RUNNER_TEMP/corpus-restore.env\" >> \"$GITHUB_ENV\"")
      restore should include("exit \"$code\"")
      withClue("its verdict is collected before anything reads the corpus: ")(
        at("Restore the recorded scrape corpus") should be < at("Unpack whichever fixtures are present"))
    }
  }

  /** The prod-Mongo tunnel's `socat` is not on the runner image, and installing it inside the
   *  tunnel step was 9-17 s of every recording's critical path (run 37105119296). Setup starts it
   *  at the top of a RECORDING job, beside the JDK and caches, and the tunnel waits for the rest —
   *  falling back to installing it itself, so a chore that never ran costs seconds, not the leg. */
  it should "install a recording's socat in the background, and have the tunnel wait for it" in {
    val setup  = RepoFile.read(".github/actions/convergence-setup/action.yml")
    val socat  = RepoFile.step(setup, "Install socat for the prod-Mongo tunnel, in the background")
    socat should include("if: inputs.mode == 'record'\n")
    socat should include("scripts/ci/in-background.sh start socat-install \"$GITHUB_WORKSPACE\"/scripts/ci/install-apt-package.sh socat")
    val steps = setup.linesIterator.map(_.trim).filter(_.startsWith("- ")).toSeq
    withClue("started before the JDK and caches it is meant to overlap: ") {
      RepoFile.positionOf(steps, "Install socat") should be < RepoFile.positionOf(steps, "./.github/actions/setup-jdk")
    }
    val tunnel = RepoFile.read("scripts/ci/wait_for_mongo_tunnel.py")
    val waits  = tunnel.indexOf("\"in-background.sh\"), \"wait\", \"socat-install\"")
    thePoint {
      withClue("the tunnel waits for the background install: ")(waits should be >= 0)
      withClue("...and still installs socat itself when that never ran or failed: ") {
        tunnel.indexOf("\"install-apt-package.sh\"), \"socat\"") should be > waits
      }
    }
  }

  /** A recording leg's identity lookup sweep is minutes of live lookups; untimed, it read as a
   *  silent gap between `reloadReadModel` and `boot complete`, and nobody could tell whether a
   *  change to it helped (recording 37063331034). */
  "a convergence leg" should "time its identity lookup sweep as a phase of its own" in {
    thePoint {
      RepoFile.read("e2e/src/test/scala/services/movies/CountryConvergenceBehaviour.scala") should include(
        """step("identityLookupSweep")(IdentityLookupSweep.over(""")
    }
  }

  /** A hermetic verdict leg re-ran the sweep whenever its tree carried a recording's mark: a second
   *  whole-corpus resolve beside the boot, 60-90 s of every row (run 37522262304), proving the tree
   *  answers lookups no claim of the leg rests on. It runs only when asked for now, and the identity
   *  lane never asks; the recordings, which keep the tree complete, do. */
  it should "run the identity lookup sweep only when asked for, never because the tree is marked" in {
    thePoint {
      RepoFile.read("e2e/src/test/scala/services/movies/CountryConvergenceBehaviour.scala") should include(
        "Option.when(IdentityLookupSweep.enabledIn(harness))")
      RepoFile.read(".github/workflows/identity-model-convergence.yml") should not include "identity-lookups:"
      RepoFile.read("worker/src/fixtures/scala/tools/IdentityLookupSweep.scala") should not include "def runsIn"
    }
  }

  /** Under `pipefail`, a `| head -N` that closes the pipe early fails the writer before it with
   *  SIGPIPE: Spain's green recording leg failed its findings step (exit 4) once its report passed
   *  150 lines (run 37096642753). The report must keep its first lines by READING to the end. */
  "the convergence findings report" should "never cut its summary with an early-closing head" in {
    RepoFile.read(".github/actions/convergence-findings/action.yml") should include(
      ".github/scripts/convergence-findings-summary.sh \"$TITLE\" \"$LOG\" >> \"$GITHUB_STEP_SUMMARY\"")
    val commands = RepoFile.withoutComments(RepoFile.read(".github/scripts/convergence-findings-summary.sh"))
    thePoint {
      commands should not include regex ("""\|\s*head\s+-[0-9]+""")
      commands should include("sed -n 's/^\\[info\\] //; 1,150p'")
    }
  }

  /** A red leg names its films in `target/convergence-diagnostics` (`tools.ConvergenceDiagnostics`); the report puts
   *  their summaries on the run page and uploads the full lists under a per-job artifact name it prints. */
  it should "put the suite's diagnostics on the summary page and upload them as a per-job artifact" in {
    val action = RepoFile.read(".github/actions/convergence-findings/action.yml")
    thePoint {
      action should include ("""then cat "$summary" >> "$GITHUB_STEP_SUMMARY"; fi""")
      action should include ("name: convergence-diagnostics-${{ inputs.name }}")
      action should include ("path: target/convergence-diagnostics/")
      action should include ("uploaded as artifact convergence-diagnostics-${{ inputs.name }}")
      RepoFile.block(leg, "convergence") should include ("name:  ${{ inputs.code }}-${{ matrix.phase }}")
      tools.ConvergenceDiagnostics.Directory.toString shouldBe "target/convergence-diagnostics"
    }
  }

  /** Hosted runners differ in CPU model, and the same leg on the same pair cost ~50% more CPU on one
   *  job than another (37150307201 vs 37153677455); the setup names the CPU so a slow leg can be told
   *  from a slow machine. */
  "a convergence leg's setup" should "name the runner's CPU before anything else" in {
    val setup = RepoFile.read(".github/actions/convergence-setup/action.yml")
    val steps = setup.linesIterator.map(_.trim).filter(_.startsWith("- name:")).toList
    thePoint {
      steps.headOption shouldBe Some("- name: Name the runner's CPU")
      setup should include("grep -m1 'model name' /proc/cpuinfo")
    }
  }

  "every sbt run of a leg" should "sample the runner's whole CPU beside it, so a phase's idle cores can be named" in {
    // The phase log carries the JVM's CPU alone; mongod, I/O wait and an idle runner look the same there.
    val lines = leg.linesIterator.toVector
    val runs  = lines.indices.filter(i => lines(i).trim.stripPrefix("( ").startsWith("sbt -J-Xmx"))
    runs should not be empty
    // The `run:` block holding each sbt line, up to that line.
    val blocks = runs.map(i => lines.slice(lines.lastIndexWhere(_.trim == "run: |", i), i).mkString("\n"))
    thePoint {
      all(blocks) should include ("scripts/ci/cpu-sampler.sh 15 &")
      // ...and the suite names which collections Mongo's share of it goes to, sampled before its databases drop.
      suiteScript should include ("""cpu-sampler.sh"), "15"]""")
      suiteScript should include ("""mongo-top.sh"), "start"]""")
      suiteScript should include ("""mongo-top.sh"), "report"]""")
      // ...on a red suite too: under the step's `bash -e`, a failing `sbt | tee` ended the script before them. The
      // pipeline runs in the background, under the memory guard, and its failure is the `wait`'s.
      suiteScript should include ("TeedProcess")
      suiteScript should include ("LOG = \"convergence.log\"")
      suiteScript should include ("suite = sbt.wait()")
      RepoFile.positionOf(suiteScript, """mongo-top.sh"), "report"]""") should be < RepoFile.positionOf(suiteScript, "        return suite\n")
    }
  }

  // A runner may abandon a step at its timeout without ending it. Run #1880's germany row: the fill's sbt, past
  // its 5 minutes, compiled on beside the suite's into one target/, and the suite failed on a member both had.
  it should "have the build to itself: no JVM a timed-out step left behind compiles beside it or under the cache save" in {
    RepoFile.positionOf(suiteScript, "\"stop-stray-sbt.sh\"") should be < RepoFile.positionOf(suiteScript, "start_suite(suite_command(env)")
    // ...the fill ends its own sbt inside its step, before the runner gives up on it.
    val fill        = RepoFile.step(leg, "Fill the gaps the last leg listed, before the suite")
    val stepSeconds = """timeout-minutes:\s*(\d+)""".r.findFirstMatchIn(fill).map(_.group(1).toInt * 60)
    fillScript should include("STEP_SECONDS = 280")
    fillScript should include("started + STEP_SECONDS - int(clock())")
    stepSeconds.getOrElse(fail("the fill step names no timeout-minutes")) should be > 280
    // ...and nothing writes target/ while a cache save reads it: the takes row's own save, and the job-end one.
    RepoFile.step(leg, "Did the takes check compile worker's test and it classes?") should include(
      "scripts/ci/stop-stray-sbt.sh")
    val end = RepoFile.step(leg, "End any JVM a timed-out step left running")
    thePoint {
      end should include("if: always()")
      end should include("run: scripts/ci/stop-stray-sbt.sh")
    }
  }

  "a profiled dispatch" should "record a JFR profile of the suite and upload it, and only when asked" in {
    thePoint {
      caller should include ("profile:                       ${{ needs.preflight.outputs.profile == 'true' }}")
      leg should include ("PROFILE:          ${{ inputs.profile }}")
      suiteScript should include ("""env.get("PROFILE") == "true"""")
      suiteScript should include ("-J-XX:StartFlightRecording=filename=convergence.jfr")
      leg should include ("if: always() && inputs.profile && !startsWith(matrix.phase, 'takes')")
      // a takes or drift row: every JVM its check starts, through JDK_JAVA_OPTIONS
      leg should include ("python3 scripts/ci/run_drift_row.py \"${{ inputs.code }}\" \"${{ inputs.profile }}\"")
      driftScript should include ("JFR = os.path.join(HERE, \"jfr-every-jvm.sh\")")
      driftScript should include ("if profile == \"true\"")
      leg should include ("if: always() && inputs.profile && startsWith(matrix.phase, 'takes')")
      RepoFile.read("scripts/ci/jfr-every-jvm.sh") should include ("-XX:StartFlightRecording=filename=${RUNNER_TEMP:-/tmp}/jfr/%p.jfr")
      // A hand-dispatched JVM setting reaches every sbt run through the environment, never interpolated into the script.
      caller should include ("jvm-options:                   ${{ needs.preflight.outputs.jvm-options }}")
      // Every sbt run of the leg: the suite, the pre-suite fill, a recording's corpus capture and its corpus-shape report,
      // (the order comparison's, in .github/actions/order-compare, reads its own).
      leg.linesIterator.count(_.trim == "JVM_OPTIONS:      ${{ inputs.jvm-options }}") shouldBe 4
      leg.linesIterator.count(_.trim == "read -ra jvm <<< \"$JVM_OPTIONS\"") shouldBe 2 // the suite and the fill read it in their scripts
      suiteScript should include ("env.get(\"JVM_OPTIONS\", \"\").split()")
      fillScript should include ("env.get(\"JVM_OPTIONS\", \"\").split()")
      RepoFile.withoutComments(leg).linesIterator.filter(_.trim.startsWith("sbt ")).foreach { line =>
        withClue(s"$line: ")(line should include ("\"${jvm[@]}\""))
      }
      // ...and a hand-dispatched runner label reaches every leg, x64 unless asked.
      caller should include ("runner:                        ${{ needs.preflight.outputs.runner }}")
      caller should include ("runner: ${{ inputs.runner || (vars.MOVIES_CI_RUNNERS == 'self-hosted' && github.ref != 'refs/heads/main' && 'movies-measure') || 'ubuntu-22.04' }}")
      // (but a recording's consumer rows, which take the lane below their convergence row when the caller names one:
      // Record scrape fixtures #198, SelfHostedRunnersSpec "a recording's consumer rows")
      leg should include ("runs-on: ${{ (inputs.mode == 'record' && matrix.phase != 'convergence' && inputs.consumer-runner) || inputs.runner }}")
      // Main's kick passes no inputs, so every push-dispatched run stays unprofiled.
      RepoFile.read(".github/workflows/main.yml") should not include ("-f profile")
    }
  }
}
