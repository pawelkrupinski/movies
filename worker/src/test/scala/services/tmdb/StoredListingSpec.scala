package services.tmdb

import org.bson.BsonDocument
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** A stored listing that no longer decodes is left out, said out loud: the store then holds less than it was given. */
class StoredListingSpec extends AnyFlatSpec with Matchers {

  // WorkerErrorLogRate counts this line: a listing the identity stores cannot read back is data someone must look at.
  "a stored listing that does not decode" should "be left out and logged at ERROR naming its store" in {
    var decoded: Option[services.identity.measures.Listing] = None
    val lines = _root_.tools.LogCapture.errorsThisThread(StoredListing.getClass.getName.stripSuffix("$")) {
      decoded = StoredListing.decoded(new BsonDocument(), "identity_retained")
    }
    thePoint {
      decoded shouldBe None
      lines.map(_.takeWhile(_ != ',')) shouldBe Seq("identity_retained: a stored listing no longer decodes")
    }
  }
}
