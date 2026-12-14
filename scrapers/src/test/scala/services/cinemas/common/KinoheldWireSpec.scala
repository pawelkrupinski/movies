package services.cinemas.common

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.io.File

/** The kinoheld wire DTOs: the recorded answers decode, an absent or oddly typed field still decodes. */
class KinoheldWireSpec extends AnyFlatSpec with Matchers {

  private val Dir = "test/resources/fixtures/kinoheld/next-live.kinoheld.de"
  private val Bodies = Option(new File(Dir).list()).toSeq.flatMap(_.toSeq).sorted.map(name => FixtureFile.read(s"$Dir/$name"))
  private val Programmes = Bodies.filter(_.contains("\"programShows\""))

  "the DTOs" should "decode the recorded programmes" in {
    Programmes should not be empty
    Programmes.foreach { body =>
      val program = KinoheldWire.program(body).get
      program.shows.get should not be empty
    }
    Programmes.flatMap(KinoheldWire.program(_).get.shows.get).flatMap(_.movie).flatMap(_.title) should not be empty
  }

  it should "decode a show and a film with every field absent, and read the programme's absence as none" in {
    val program = KinoheldWire.program("""{"data":{"programShows":{"data":[{},{"movie":{}},{"movie":"x"}]}}}""").get
    program.hasMorePages shouldBe false
    program.shows.get.map(_.name) shouldBe Seq(None, None, None)
    KinoheldWire.program("""{"data":{"programShows":[]}}""") shouldBe None
    KinoheldWire.program("""{"errors":[]}""") shouldBe None
  }

  it should "read a field of another type as absent" in {
    val show = KinoheldWire.program(
      """{"data":{"programShows":{"paginatorInfo":{"hasMorePages":"yes"},"data":[{"name":4,"flags":[1,{"category":"A","code":2}],"movie":{"id":3,"productionYear":2026,"genres":{},"trailers":[{"url":" u "},5]}}]}}}""").get
    show.hasMorePages shouldBe false
    val first = show.shows.get.head
    first.name shouldBe None
    first.flags shouldBe Seq(KinoheldWire.Flag(None, None), KinoheldWire.Flag(Some("A"), None))
    first.movie.get.productionYear shouldBe None
    first.movie.get.genres shouldBe Nil
    first.movie.get.trailers.flatMap(_.url) shouldBe Seq("u")
  }
}
