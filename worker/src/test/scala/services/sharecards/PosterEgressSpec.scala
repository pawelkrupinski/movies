package services.sharecards

import tools.ScratchDirectories
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.HttpStatusException

import java.nio.file.{Files, Path}

/** Posters on a host that refuses our datacenter IP go through the egress its scrapes already use.
 *  Multikino's Cloudflare 403s the k3s worker on every poster (checked 2026-09-24) while its
 *  scrapes read the same site through the residential proxy. */
class PosterEgressSpec extends AnyFlatSpec with Matchers with ScratchDirectories {

  private val refused = new PosterDownload { def fetch(url: String): Either[String, Path] = Left(PosterFailure.Http4xx) }

  private final class Egress(answer: String => Array[Byte], val asked: scala.collection.mutable.ListBuffer[String] = scala.collection.mutable.ListBuffer.empty[String])
      extends clients.tools.BytesByUrlHttpFetch(url => { asked += url; answer(url) })

  private val poster = Array[Byte](-1, -40, -1, 0, 1, 2, 3)

  "A poster on a host with its own egress" should "be fetched through that egress, and any other directly" in {
    val egress   = new Egress(_ => poster)
    val download = PosterDownload.routed(refused, Map("www.multikino.pl" -> new EgressPosterDownload(egress)))
    val file     = download.fetch("https://www.multikino.pl/-/media/multikino/images/x.jpg")
    file.map(Files.readAllBytes(_).toSeq) shouldBe Right(poster.toSeq)
    file.foreach(Files.deleteIfExists)
    egress.asked.toSeq shouldBe Seq("https://www.multikino.pl/-/media/multikino/images/x.jpg")
    download.fetch("https://cdn.example/poster.jpg") shouldBe Left(PosterFailure.Http4xx)
    egress.asked should have size 1
  }

  it should "fetch a poster on a subdomain of an egress host through that host's egress" in {
    val egress   = new Egress(_ => poster)
    val download = PosterDownload.routed(refused, Map("biletyna.pl" -> new EgressPosterDownload(egress)))
    val file     = download.fetch("https://iframe22.biletyna.pl/file/get/id/349716/w/260")
    file.map(Files.readAllBytes(_).toSeq) shouldBe Right(poster.toSeq)
    file.foreach(Files.deleteIfExists)
    egress.asked.toSeq shouldBe Seq("https://iframe22.biletyna.pl/file/get/id/349716/w/260")
    download.fetch("https://notbiletyna.pl/x.jpg") shouldBe Left(PosterFailure.Http4xx)
    download.fetch("https://pl/x.jpg") shouldBe Left(PosterFailure.Http4xx)
  }

  it should "report the egress's failures with the reasons a direct download gives" in {
    def via(answer: String => Array[Byte]) = new EgressPosterDownload(new Egress(answer), maxBytes = 4).fetch("https://www.multikino.pl/x.jpg")
    via(_ => throw new HttpStatusException(403, "GET", "u", None)) shouldBe Left(PosterFailure.Http4xx)
    via(_ => throw new HttpStatusException(503, "GET", "u", None)) shouldBe Left(PosterFailure.Http5xx)
    via(_ => throw new HttpStatusException(302, "GET", "u", None)) shouldBe Left(PosterFailure.HttpOther)
    via(_ => throw new java.net.http.HttpTimeoutException("slow")) shouldBe Left(PosterFailure.Timeout)
    via(_ => throw new java.io.IOException("reset")) shouldBe Left(PosterFailure.Network)
    via(_ => Array.emptyByteArray) shouldBe Left(PosterFailure.EmptyBody)
    via(_ => poster) shouldBe Left(PosterFailure.TooLarge)
  }

  // A PAID route pays for every failure too: a Multikino poster that 403s through the proxy used
  // to fall back to Zyte, and the daily posterless backfill asked for it again every day. A failure on
  // that route is remembered — a refusal (4xx) for two weeks, anything else for three days —
  // and answered from the memory until then, without the request. The memory is files in the
  // share-card directory, so a restart (a deploy a day) does not forget it.
  "A poster route that remembers failures" should "not ask again for a failed poster until the memory expires, and forget it on success" in {
    val dir   = tempDirectory("failed-posters-")
    val clock = new tools.MutableClock(java.time.Instant.parse("2026-09-24T12:00:00Z"))
    var answer: Either[String, Path] = Left(PosterFailure.Http4xx)
    var asked = 0
    val paid  = new PosterDownload { def fetch(url: String): Either[String, Path] = { asked += 1; answer } }
    def route = new RememberedFailurePosterDownload(paid, dir, clock)          // a new one per call: as after a restart

    route.fetch("https://www.multikino.pl/a.jpg") shouldBe Left(PosterFailure.Http4xx)
    route.fetch("https://www.multikino.pl/a.jpg") shouldBe Left(PosterFailure.Http4xx)
    asked shouldBe 1
    route.fetch("https://www.multikino.pl/b.jpg")                              // another poster is its own
    asked shouldBe 2

    clock.advanceSeconds(RememberedFailurePosterDownload.RefusedFor.toSeconds + 1)
    val ok = Files.write(tempFile("poster-", ".img"), poster)
    answer = Right(ok)
    route.fetch("https://www.multikino.pl/a.jpg") shouldBe Right(ok)           // expired: asked, and it works
    asked shouldBe 3
    answer = Left(PosterFailure.Timeout)
    route.fetch("https://www.multikino.pl/a.jpg") shouldBe Left(PosterFailure.Timeout)   // success forgot the old one
    asked shouldBe 4
    clock.advanceSeconds(RememberedFailurePosterDownload.FailedFor.toSeconds - 60)
    route.fetch("https://www.multikino.pl/a.jpg") shouldBe Left(PosterFailure.Timeout)
    asked shouldBe 4                                                            // a transient failure: three days
  }

  // ERROR: a failure not remembered sends the next try back to the paid route, the cost this class caps.
  it should "log at ERROR a failure it could not remember, and still answer with it" in {
    val dir   = tempFile("failed-posters-blocker-", ".txt").resolve("memory") // under a regular file: it cannot be made
    val paid  = new PosterDownload { def fetch(url: String): Either[String, Path] = Left(PosterFailure.Timeout) }
    val route = new RememberedFailurePosterDownload(paid, dir, new tools.MutableClock(java.time.Instant.parse("2026-09-24T12:00:00Z")))
    val errors = tools.LogCapture.errorsThisThread(classOf[RememberedFailurePosterDownload].getName) {
      route.fetch("https://www.multikino.pl/a.jpg") shouldBe Left(PosterFailure.Timeout)
    }
    errors should have size 1
    errors.head should startWith (s"Poster failure memory: https://www.multikino.pl/a.jpg (${PosterFailure.Timeout}) not remembered in $dir, the paid route will be asked again: ")
  }

  // A memory that cannot be read is not "nothing remembered": asking the paid route on the strength of it is the cost
  // this class exists to cap, so the poster fails this time and the paid route is not asked.
  it should "fail a poster whose memory cannot be read, without asking the paid route" in {
    val dir = tempDirectory("failed-posters-unreadable-")
    var asked = 0
    val paid  = new PosterDownload { def fetch(url: String): Either[String, Path] = { asked += 1; Left(PosterFailure.Timeout) } }
    val route = new RememberedFailurePosterDownload(paid, dir, new tools.MutableClock(java.time.Instant.parse("2026-09-24T12:00:00Z")))
    val readable = java.nio.file.attribute.PosixFilePermissions.fromString("rwx------")
    Files.setPosixFilePermissions(dir, java.nio.file.attribute.PosixFilePermissions.fromString("---------"))
    try route.fetch("https://www.multikino.pl/a.jpg") shouldBe Left(PosterFailure.Network)
    finally Files.setPosixFilePermissions(dir, readable)
    asked shouldBe 0
  }
}
