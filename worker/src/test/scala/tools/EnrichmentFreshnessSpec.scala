package tools

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.file.attribute.FileTime
import java.nio.file.{Files, Path}
import scala.concurrent.duration._
import tools.ThePoint.thePoint

/**
 * Ageing the RECORDED responses, which nothing used to age at all.
 *
 * `RecordingHttpFetch` writes a file and no one has ever removed one, so a Tomatometer
 * or an IMDb rating captured once was replayed indefinitely — the suite would go on
 * asserting last month's numbers while looking entirely healthy.
 */
class EnrichmentFreshnessSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private def withTree(body: Path => Unit): Unit = {
    val root = tempDirectory("enrichment-freshness-spec")
    try body(root)
    finally Seq(root, EnrichmentFreshness.shelfOf(root)).filter(Files.exists(_)).foreach(
      Files.walk(_).sorted(java.util.Comparator.reverseOrder()).forEach(path => Files.deleteIfExists(path)))
  }

  private def write(root: Path, relative: String, ageInDays: Int): Path = {
    val path = root.resolve(relative)
    Files.createDirectories(path.getParent)
    Files.writeString(path, "recorded")
    Files.setLastModifiedTime(path,
      FileTime.fromMillis(System.currentTimeMillis() - ageInDays.days.toMillis))
    path
  }

  "enrichment freshness" should "delete a response older than the TTL and keep a newer one" in {
    withTree { root =>
      val stale = write(root, "www.rottentomatoes.com/m/old.content", ageInDays = 9)
      val fresh = write(root, "www.rottentomatoes.com/m/new.content", ageInDays = 1)

      thePoint {
        EnrichmentFreshness.prune(root) shouldBe 1

        Files.exists(stale) shouldBe false
        Files.exists(fresh) shouldBe true
      }
    }
  }

  // The verdict cache carries `fetchedAt` inside each entry and is expired on read by
  // the store, which is more accurate than an mtime — an entry rewritten in place would
  // otherwise look freshly fetched when it wasn't.
  it should "leave the remembered-answer cache to expire itself" in {
    withTree { root =>
      val cached = write(root, s"${FileEnrichmentCacheStore.CacheDirectoryName}/ab/cd/old.entry", ageInDays = 30)

      thePoint {
        EnrichmentFreshness.prune(root) shouldBe 0

        Files.exists(cached) shouldBe true
      }
    }
  }

  // Ages deliberately skip the TTL itself. A file written at exactly `now - Ttl` sits on
  // the boundary, and `prune` samples its own clock a few milliseconds later — so under
  // load the floor moves past it and the file expires, which is how this test failed
  // once in a full run and passed on its own.
  it should "expire gradually, so a tree recorded over days doesn't go cold all at once" in {
    thePoint {
      withTree { root =>
        // Within half the TTL nothing expires; past the TTL everything does.
        val fresh = Seq(1, 2)
        val stale = Seq(6, 7, 8)
        (fresh ++ stale).foreach(day => write(root, s"host/day-$day.json", ageInDays = day))

        EnrichmentFreshness.prune(root) shouldBe stale.size

        fresh.foreach(day => Files.exists(root.resolve(s"host/day-$day.json")) shouldBe true)
        stale.foreach(day => Files.exists(root.resolve(s"host/day-$day.json")) shouldBe false)
      }
    }
  }

  /** The US tree was recorded almost whole by one leg, so every file shared one mtime and
   *  the whole tree crossed the TTL in the same run: 2026-09-23 09:22 pruned 27,359
   *  recorded responses to 3,534, and the next leg started cold. Each file's lifetime is
   *  spread over the second half of the TTL, keyed by its path, so a tree recorded at
   *  one instant expires over two and a half days and re-records in the same staggered
   *  way. */
  it should "spread a tree recorded in ONE leg over several runs rather than expiring it together" in {
    withTree { root =>
      val files = (1 to 200).map(n => write(root, s"host/film-$n.json", ageInDays = 4))

      val removed = EnrichmentFreshness.prune(root)

      thePoint {
        withClue(s"$removed of ${files.size} files recorded at the same instant expired together: ") {
          removed should be > 0
          removed should be < files.size
        }
      }
    }
  }

  it should "give a file the same lifetime on every run, so a replay stays reproducible" in {
    val path = java.nio.file.Paths.get("host/film.json")
    thePoint {
      EnrichmentFreshness.lifetimeOf(path) shouldBe EnrichmentFreshness.lifetimeOf(java.nio.file.Paths.get("host/film.json"))
      EnrichmentFreshness.lifetimeOf(path) should (be >= EnrichmentFreshness.Ttl / 2 and be <= EnrichmentFreshness.Ttl)
    }
  }

  it should "do nothing at all when there is no tree yet" in {
    withTree { root =>
      thePoint {
        EnrichmentFreshness.prune(root.resolve("never-recorded")) shouldBe 0
      }
    }
  }

  it should "hold the TTL in one place for the cache and the recorded responses alike" in {
    thePoint {
      EnrichmentFreshness.Ttl shouldBe 5.days
      withClue("the verdict cache must not age at a different rate from the responses: ") {
        FileEnrichmentCacheStore.Ttl shouldBe EnrichmentFreshness.Ttl
      }
    }
  }
}
