package deploy

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/**
 * Every hermetic convergence leg publishes what its tree lacked, and the next run's convergence row fetches
 * it before its suite: the suite's refetch list goes up beside the pinned pair, the next leg's convergence
 * row fetches it for ~90 s, publishes what it got as a fill every later leg replays, and lays it over its
 * own tree (docs/design/convergence-fixture-fill.md). A longer fill is the hand-dispatched
 * `Convergence fill`. Each rule below is one way that loop silently stops, or starts costing a verdict
 * its hermeticity or its bisect's reproducibility.
 */
class ConvergenceFillWiringSpec extends AnyFlatSpec with Matchers {
  private lazy val leg     = RepoFile.read(".github/workflows/country-convergence-leg.yml")
  private lazy val setup   = RepoFile.read(".github/actions/convergence-setup/action.yml")
  private lazy val publish = RepoFile.read(".github/actions/convergence-publish/action.yml")
  private lazy val lane    = RepoFile.read(".github/workflows/identity-model-convergence.yml")
  private lazy val fill    = RepoFile.read(".github/actions/convergence-fill/action.yml")
  private lazy val manual  = RepoFile.read(".github/workflows/convergence-fill.yml")
  private lazy val rows    = RepoFile.jobs(leg)("convergence")

  private val FillStep  = "Fill the gaps the last leg listed, before the suite"
  private val SuiteStep = "Run the ${{ inputs.country }} ${{ matrix.phase }} suite"
  private val MainOnly  = "github.ref == 'refs/heads/main'"

  private lazy val fillStep = RepoFile.step(leg, FillStep)
  // The step's logic, a script since 2026-11-28 (scripts/ci/run_fill_gaps_test.py holds its behaviour).
  private lazy val fillScript = RepoFile.read("scripts/ci/run_fill_gaps.py")

  "a hermetic convergence row" should "publish the gaps its tree could not answer, for the next leg's rows" in {
    thePoint {
      rows should include(
        "refetch-list: ${{ inputs.mode == 'hermetic' && format('target/enrichment-{0}.refetch.tsv', inputs.code) || '' }}")
      // ...the file the suite writes it to.
      tools.MissingFixtures.refetchListOf(java.nio.file.Paths.get("test/resources/fixtures/enrichment-us")).toString shouldBe
        "target/enrichment-us.refetch.tsv"
    }
  }

  // The fill before the suite: what the previous run listed is replayed by this run's suite, not the run after next.
  // In the CONVERGENCE row alone — three rows asking one list was the same paid egress three times a run; the other
  // rows replay what is published.
  "a hermetic convergence row" should "fetch the previous leg's gaps after setup and before its suite, alone of the rows" in {
    // A named recording (a verify run, identity-measure --recording) is replayed bare: nothing fetched over it.
    fillStep should include("if: inputs.mode == 'hermetic' && matrix.phase == 'convergence' && inputs.corpus-run == ''\n")
    fillStep should include("scripts/ci/run_fill_gaps.py")
    fillScript should include("\"gaps\"")
    fillScript should include("scripts.FillMissingFixtures")
    val at = RepoFile.positionOf(rows, s"- name: $FillStep")
    thePoint {
      RepoFile.positionOf(rows, "uses: ./.github/actions/convergence-setup") should be < at
      at should be < RepoFile.positionOf(rows, s"- name: $SuiteStep")
    }
  }

  it should "stop starting requests within 90 seconds of the step's start, and never fail the row" in {
    val seconds = """FILL_SECONDS:\s*(\d+)""".r.findFirstMatchIn(fillStep).map(_.group(1).toInt)
    thePoint {
      seconds.getOrElse(fail("the fill step names no FILL_SECONDS")) should be <= 90
      fillScript should include("until = started + int(env.get(\"FILL_SECONDS\")")
      fillScript should include("{until} fill-upload-source/refused.tsv\"")
      fillStep should include("continue-on-error: true")
      """timeout-minutes:\s*(\d+)""".r.findFirstMatchIn(fillStep).map(_.group(1).toInt).getOrElse(99) should be <= 5
    }
  }

  it should "skip what its restored tree holds, and write down what it was refused" in {
    thePoint {
      fillScript should include("test/resources/fixtures")
      fillScript should include("{listing} {fixtures} ")
      fillScript should include("{out}/test/resources/fixtures {until} fill-upload-source/refused.tsv")
      fillScript should include("[FILL, \"pack\", out, \"fill-upload-source/fill.tar.zst\"]")
      withClue("nothing is laid over the tree before it is published: ")(fillStep should not include "cp -a")
    }
  }

  // The pair a bisect replays must be the tree that decided the verdict: on main the fill is replayed only once it is
  // published under the name the bisect request carries.
  it should "publish its fill before laying it over the tree its suite replays" in {
    val publishFill = rows.substring(RepoFile.positionOf(rows, "id: publish-fill"))
    publishFill should include("if: inputs.mode == 'hermetic' && matrix.phase == 'convergence' && inputs.corpus-run == ''\n")
    publishFill should include("fill-archive: fill-upload-source/fill.tar.zst")
    publishFill should include("fill-row:     convergence")
    publishFill should include("refused-list: fill-upload-source/refused.tsv")
    val lay = RepoFile.step(leg, "Lay the fill over the tree the suite replays")
    thePoint {
      lay should include("PUBLISHED: ${{ steps.publish-fill.outputs.fill-asset }}")
      lay should include("""if [ "$ON_MAIN" = true ] && [ -z "$PUBLISHED" ]; then""")
      lay should include("""cp -a "$fetched/." "$GITHUB_WORKSPACE/test/resources/fixtures/"""")
      RepoFile.positionOf(rows, s"- name: $FillStep") should be < RepoFile.positionOf(rows, "id: publish-fill")
      RepoFile.positionOf(rows, "id: publish-fill") should be < RepoFile.positionOf(rows, "- name: Lay the fill over the tree the suite replays")
      RepoFile.positionOf(rows, "- name: Lay the fill over the tree the suite replays") should be < RepoFile.positionOf(rows, s"- name: $SuiteStep")
    }
  }

  // The suite is still hermetic: no fetching step after the fill, and nothing of the fill in the suite.
  it should "keep the suite itself off the network" in {
    thePoint {
      RepoFile.step(leg, SuiteStep) should include("KINOWO_CONVERGENCE_HERMETIC: ${{ inputs.mode == 'hermetic' }}")
      RepoFile.withoutComments(leg).linesIterator.count(_.contains("scripts.FillMissingFixtures")) shouldBe 0
      fillScript.linesIterator.count(_.contains("runMain scripts.FillMissingFixtures {code}")) shouldBe 1
    }
  }

  // A TMDB gap is listed with its key masked; the fill signs it again (`FillCredentials`) — the key in the step
  // that fetches, never in the ones that pack or publish what it fetched.
  it should "hold TMDB's key in the fetching step, and not in the publishes of what it fetched" in {
    thePoint {
      fillStep should include("TMDB_API_KEY:     ${{ secrets.TMDB_API_KEY }}")
      publish should not include "TMDB_API_KEY"
      rows.linesIterator.dropWhile(!_.contains("id: publish")).take(25).mkString("\n") should not include "TMDB"
    }
  }

  // A request the origin refuses CI's own address (Cineworld's 403s) is asked again through the residential proxy
  // (`MissingFixtureFill.route`): its credentials, like TMDB's key, in the fetching step alone.
  // The fill runs inside sbt's JVM, which reads the tunnel-auth policy once: set at the JVM's start, so nothing sbt
  // touched first can have read the JDK's default, which answers every proxied request 407 (run 37677032787).
  it should "start the fill's JVM with Basic allowed on the proxy's tunnels" in {
    val option = "-J" + tools.ProxyTunnelAuthentication.BasicAllowed.jvmOption
    thePoint {
      fillScript should include(option)
      RepoFile.step(fill, "Fetch them until the fill's minutes run out") should include(s"$option \"worker/Fixtures/runMain")
    }
  }

  it should "hold the residential proxy's credentials in the fetching steps alone" in {
    thePoint {
      Seq("DECODO_PROXY_USER", "DECODO_PROXY_PASS").foreach { name =>
        fillStep should include(s"$name: $${{ secrets.$name }}")
        publish should not include name
        withClue("the fill, and a recording's suite (ArchiveReplayWiring.recordingProxy): ") {
          RepoFile.withoutComments(leg).linesIterator.count(_.contains(s"secrets.$name")) shouldBe 2
        }
      }
    }
  }

  // Record scrape fixtures 38355584482: a recording asked Cineworld's detail API from the runner alone, every read 403'd,
  // and the UK identity capture refused the country. A recording asks the origin's refusals again through the proxy,
  // as the fill does — so its suite holds the credentials when recording, and never when hermetic.
  "a recording's suite" should "hold the residential proxy's credentials, and allow its tunnels' Basic auth" in {
    val option = "-J" + tools.ProxyTunnelAuthentication.BasicAllowed.jvmOption
    thePoint {
      Seq(SuiteStep).map(RepoFile.step(leg, _)).foreach { step =>
        Seq("DECODO_PROXY_USER", "DECODO_PROXY_PASS").foreach { name =>
          step should include(s"$name: $${{ inputs.mode == 'record' && secrets.$name || '' }}")
        }
        (step + RepoFile.read("scripts/ci/run_convergence_suite.py")) should include(option)
      }
    }
  }

  // A re-run of a failed job is a new ATTEMPT of the same run: without it in the name, its upload failed as "already
  // exists" and the row's fill was missing from the pair its suite replayed.
  it should "publish what it fetched under a name of its own run attempt, and no other row a fill at all" in {
    rows should not include "publish-row-fill"
    RepoFile.withoutComments(rows).linesIterator.count(_.contains("fill-archive:")) shouldBe 1
    val named = RepoFile.step(publish, "Publish what this leg's fill fetched")
    thePoint {
      named should include("$GITHUB_RUN_ID-$GITHUB_RUN_ATTEMPT${ROW:+-$ROW}.tar.zst")
      named should include("""echo "asset=$named" >> "$GITHUB_OUTPUT"""")
    }
  }

  // A bisect replays the pair the request names: without the row's own fill it would replay a tree the
  // verdict was never decided on.
  it should "carry its own fill in the pair its bisect request replays" in {
    thePoint {
      rows should include(
        "pair:           ${{ format('{0} {1}', steps.setup.outputs.hermetic-pair, steps.publish-fill.outputs.fill-asset) }}")
      publish should include("value: ${{ steps.fill.outputs.asset }}")
      RepoFile.positionOf(rows, "id: publish-fill") should be < RepoFile.positionOf(rows, "uses: ./.github/actions/convergence-bisect-request")
      RepoFile.read(".github/actions/convergence-bisect-request/action.yml") should include("""--arg pair "${words[*]}"""")
    }
  }

  "the identity lane" should "run no fill job of its own any more" in {
    thePoint {
      RepoFile.jobs(lane).keySet should not contain "fill"
      // The preflight checks out the fill script only to LIST the fills a reuse's pair names (convergence_reuse.py).
      RepoFile.withoutComments(lane).linesIterator.filterNot(_.trim == ".github/scripts/convergence-fill.sh")
        .mkString("\n") should not include "convergence-fill"
    }
  }

  "the manual fill" should "be dispatched by hand only, per country, through the fill action" in {
    val on = RepoFile.block(manual, "on")
    on should include("workflow_dispatch:")
    Seq("push:", "schedule:", "workflow_run:", "workflow_call:", "pull_request").foreach(t => on should not include t)
    on should include("default: pl,de,uk,es,us")
    """(?s)minutes:.*?default:\s*(\d+)""".r.findFirstMatchIn(on).map(_.group(1).toInt) shouldBe Some(7)
    val job = RepoFile.jobs(manual)("fill")
    thePoint {
      job should include("code: ${{ fromJson(needs.countries.outputs.codes) }}")
      job should include("uses: ./.github/actions/convergence-fill")
      job should include("tmdb-api-key: ${{ secrets.TMDB_API_KEY }}")
      job should include("proxy-user: ${{ secrets.DECODO_PROXY_USER }}")
      job should include("proxy-pass: ${{ secrets.DECODO_PROXY_PASS }}")
      withClue("its own run id names its fill, so it never writes a row's name: ")(fill should not include "fill-row:")
    }
  }

  "the fill action" should "stop starting requests at its minute, with TMDB's key in the fetching step alone" in {
    thePoint {
      fill should include("""echo "FILL_UNTIL=$(( $(date +%s) + ${{ inputs.minutes }} * 60 ))" >> "$GITHUB_ENV"""")
      RepoFile.step(fill, "Fetch them until the fill's minutes run out") should include("$FILL_UNTIL")
      RepoFile.step(fill, "Fetch them until the fill's minutes run out") should include("TMDB_API_KEY:     ${{ inputs.tmdb-api-key }}")
      fill.linesIterator.count(_.contains("inputs.tmdb-api-key")) shouldBe 1
      RepoFile.step(fill, "Fetch them until the fill's minutes run out") should include("DECODO_PROXY_USER: ${{ inputs.proxy-user }}")
      RepoFile.step(fill, "Fetch them until the fill's minutes run out") should include("DECODO_PROXY_PASS: ${{ inputs.proxy-pass }}")
      Seq("inputs.proxy-user", "inputs.proxy-pass").foreach(i => fill.linesIterator.count(_.contains(i)) shouldBe 1)
    }
  }

  it should "replay nothing and compile only the fixtures, without becoming the build cache's entry" in {
    thePoint {
      fill should include("replay: 'false'")
      setup should include("restore-only: ${{ inputs.replay != 'true' || startsWith(github.ref, 'refs/heads/measure/') }}")
      Seq("Start MongoDB (single-node replica set, for change streams)", "Fetch the enrichment tree in the background",
          "Restore the recorded scrape corpus", "Unpack whichever fixtures are present", "Wait for MongoDB, started in the background above")
        .foreach(name => withClue(s"$name: ")(RepoFile.step(setup, name) should include("if: inputs.replay == 'true'")))
    }
  }

  it should "publish what it fetched through the gated action, as a fill of the pair" in {
    thePoint {
      fill should include("uses: ./.github/actions/convergence-publish")
      fill should include("fill-archive: fill-upload-source/fill.tar.zst")
    }
  }

  // A `--clobber` deletes the asset before re-uploading it: a leg restoring in that moment finds nothing.
  "a fill and its lists" should "go up from main only, under a name nobody else writes" in {
    thePoint {
      Seq("Publish the gaps this leg's tree could not answer", "Publish what this leg's fill fetched",
          "Publish the gaps this leg's fill was refused").foreach { name =>
        val step = RepoFile.step(publish, name)
        withClue(s"$name: ") {
          step should include(MainOnly)
          step should include("inputs.mode == 'hermetic'")
          step should include("$KINOWO_CONVERGENCE_PIN_CORPUS_RUN-$GITHUB_RUN_ID-$GITHUB_RUN_ATTEMPT")
          RepoFile.withoutComments(step) should not include "--clobber"
          withClue("a publish that fails must not turn the verdict red: ")(RepoFile.withoutComments(step) should not include "|| exit 1")
        }
      }
    }
  }

  "a hermetic leg's pair" should "name its fills once, at setup, and carry them to a bisect" in {
    RepoFile.step(setup, "Resolve the recorded pair to replay") should include(".github/scripts/convergence-setup.sh pair")
    val resolve = RepoFile.pythonFunction(".github/scripts/convergence_setup.py", "pair")
    thePoint {
      RepoFile.pythonFunction(".github/scripts/convergence_setup.py", "pair_parts") should include("pair.split(None, 3)")
      resolve should include("""[FILL, "fills", code, corpus]""")
      resolve should include("pair = pair_line(corpus, recorded, tree, fills)")
      RepoFile.pythonFunction(".github/scripts/convergence_setup.py", "pair_line") should include("""f"{corpus} {recorded} {tree}" + (f" {fills}" if fills else "")""")
      RepoFile.pythonFunction(".github/scripts/convergence_setup.py", "leg_exports") should include("""("KINOWO_CONVERGENCE_FILL_ASSETS", fills)""")
      RepoFile.read(".github/scripts/restore_enrichment_tree.py") should include(
        """[os.path.join(HERE, "convergence-fill.sh"), "unpack", self.stage, *fills]""")
    }
  }

  "a new pin" should "prune the fills — a row's and a re-run's included — and lists of the pairs it prunes" in {
    thePoint {
      RepoFile.read(".github/scripts/convergence_publish_pin.py") should include("self.publish.prune_pairs(code)")
      RepoFile.read(".github/scripts/convergence_publish.py") should include(
        """rf"^(fill|refetch|refused)-{code}-[0-9]+-[0-9]+(-[0-9]+)?(-[a-z][a-z-]*)?\.(tar\.zst|tsv)$"""")
    }
  }
}
